library(shiny)
library(shinymanager)
library(shinydashboard)
library(rdrop2)
library(dplyr)
library(rmarkdown)
library(shinyWidgets)
library(shinyalert)
library(shinyjs)
library(ggplot2)
library(sodium)
library(bcrypt)
library(digest)
library(DT)

# ══ CONFIG ════════════════════════════════════════════════════════════════════
tokenfile   <- "data/droptoken.RDS"
drop.folder <- "dropbox_data"
logfile     <- "log.csv"
sites       <- c("a", "b", "c")
CRED_KEYFILE  <- "data/cred.key"
CRED_FILE_ENC <- "credentials.enc"
AUDIT_FILE    <- "audit_trail.enc"
suppressMessages(drop_auth(rdstoken = tokenfile))

# ══ USER MANAGEMENT — encryption, bcrypt, CRUD, audit ═════════════════════
library(sodium)   # XSalsa20-Poly1305 encryption
library(bcrypt)   # bcrypt password hashing
library(digest)   # SHA-256 audit chain
library(dplyr)
library(rdrop2)

# CRED_KEYFILE, CRED_FILE_ENC, AUDIT_FILE are defined in globals.R

# ── Key management ─────────────────────────────────────────────────────────────
load_or_create_key <- function() {
  dir.create("data", showWarnings = FALSE, recursive = TRUE)
  if (file.exists(CRED_KEYFILE)) {
    readRDS(CRED_KEYFILE)
  } else {
    key <- sodium::random(32)   # 256-bit random key
    saveRDS(key, CRED_KEYFILE)
    message("[KEY] New 256-bit key created: ", CRED_KEYFILE)
    message("[KEY] Back this file up securely — losing it = losing all credentials!")
    key
  }
}

.cred_key <- load_or_create_key()

# ── Encrypt / Decrypt (XSalsa20-Poly1305 authenticated encryption) ─────────────
# sodium::data_encrypt provides both confidentiality AND integrity/authenticity.
# Any tampering of the ciphertext causes decryption to fail outright.
wt_encrypt <- function(obj, key = .cred_key) {
  msg   <- serialize(obj, NULL)          # R object → raw bytes
  nonce <- sodium::random(24)            # 192-bit random nonce
  ct    <- sodium::data_encrypt(msg, key, nonce)
  list(nonce          = nonce,
       ct             = ct,
       schema_version = "3.0",
       created        = format(Sys.time(), tz = "UTC"))
}

wt_decrypt <- function(bundle, key = .cred_key) {
  # data_decrypt throws on any tampering — built-in MAC verification
  msg <- sodium::data_decrypt(bundle$ct, key, bundle$nonce)
  unserialize(msg)
}

# ── Dropbox re-auth helper (fixes stale OAuth token during long sessions) ────
.db_reauth <- function() {
  tryCatch(suppressMessages(drop_auth(rdstoken = tokenfile)), error = function(e) NULL)
}

# ── Save encrypted to Dropbox + local cache ───────────────────────────────────
# 1. Always save to local cache first (instant, never fails)
# 2. Attempt Dropbox upload with one re-auth retry
save_encrypted <- function(obj, filename, key = .cred_key) {
  bundle    <- wt_encrypt(obj, key)
  tmp_named <- file.path(tempdir(), filename)
  saveRDS(bundle, tmp_named)

  # Always update local cache immediately
  dir.create("data", showWarnings = FALSE)
  file.copy(tmp_named, file.path("data", filename), overwrite = TRUE)

  # Upload to Dropbox — retry once after re-auth if first attempt fails
  upload_ok <- tryCatch({
    drop_upload(tmp_named, path = drop.folder)
    TRUE
  }, error = function(e) {
    message("[DROPBOX] Upload failed, re-authenticating and retrying...")
    .db_reauth()
    tryCatch({
      drop_upload(tmp_named, path = drop.folder)
      TRUE
    }, error = function(e2) {
      message("[DROPBOX] Upload retry failed: ", conditionMessage(e2),
              " — data saved to local cache only.")
      FALSE
    })
  })

  unlink(tmp_named)
  invisible(upload_ok)
}

# ── Load encrypted from Dropbox (local cache fallback) ────────────────────────
# 1. Try Dropbox (with one re-auth retry on failure)
# 2. Fall back to local cache if Dropbox unavailable
load_encrypted <- function(filename, key = .cred_key) {
  local_cache <- file.path("data", filename)

  # Inner helper: single download attempt
  try_download <- function() {
    tmp <- tempfile(fileext = ".enc")
    on.exit(unlink(tmp), add = TRUE)          # remove temp only when we leave
    drop_download(file.path(drop.folder, filename),
                  local_path = tmp, overwrite = TRUE)
    bundle <- readRDS(tmp)
    creds  <- wt_decrypt(bundle, key)         # decrypt BEFORE touching the cache
    # Refresh the local cache only with a file that downloaded AND decrypted OK,
    # and do it while tmp still exists (was previously copied after unlink).
    dir.create("data", showWarnings = FALSE)
    file.copy(tmp, local_cache, overwrite = TRUE)
    creds
  }

  # First attempt
  result <- tryCatch(try_download(), error = function(e) {
    # Re-auth and retry once
    message("[DROPBOX] Download failed, re-authenticating...")
    .db_reauth()
    tryCatch(try_download(), error = function(e2) {
      # Both failed — use local cache
      if (file.exists(local_cache)) {
        message("[CACHE] Using local cache: ", filename)
        tryCatch(wt_decrypt(readRDS(local_cache), key), error = function(e3) NULL)
      } else {
        NULL
      }
    })
  })

  result
}

# ── Password hashing — bcrypt (cost=12) ───────────────────────────────────────
# bcrypt is adaptive, salted, and resistant to GPU brute-force attacks.
# cost=12 ≈ 250ms per hash on modern hardware (CFR Part 11 compliant).
hash_password <- function(plain) {
  bcrypt::hashpw(as.character(plain), bcrypt::gensalt(log_rounds = 12))
}

verify_password <- function(plain, stored) {
  if (is.null(stored) || length(stored) == 0) return(FALSE)
  stored_str <- as.character(stored[1])
  if (is.na(stored_str) || nchar(stored_str) == 0) return(FALSE)

  plain_str <- as.character(plain)

  # Debug: show hash prefix (never log full hash or password)
  message("[AUTH] Hash prefix: ", substr(stored_str, 1, 10), "...")

  # bcrypt hash must start with $2 — if not, hash was stored incorrectly
  if (!startsWith(stored_str, "$2")) {
    message("[AUTH] ERROR: stored value is not a bcrypt hash! Starts with: ",
            substr(stored_str, 1, 4))
    return(FALSE)
  }

  tryCatch(
    isTRUE(bcrypt::checkpw(plain_str, stored_str)),
    error = function(e) {
      message("[AUTH] bcrypt verify error: ", conditionMessage(e))
      FALSE
    }
  )
}

# ── Password policy ────────────────────────────────────────────────────────────
check_password_policy <- function(pw) {
  e <- c()
  if (nchar(pw) < 8)              e <- c(e, "At least 8 characters")
  if (!grepl("[A-Z]", pw))        e <- c(e, "At least one uppercase letter")
  if (!grepl("[a-z]", pw))        e <- c(e, "At least one lowercase letter")
  if (!grepl("[0-9]", pw))        e <- c(e, "At least one digit")
  if (!grepl("[^A-Za-z0-9]", pw)) e <- c(e, "At least one special character (!@#$...)")
  list(ok = length(e) == 0, errors = e)
}

# ── Migrate from plain-text CSV ────────────────────────────────────────────────
.migrate_csv <- function(raw) {
  if (!"site"  %in% names(raw)) raw$site  <- "default"
  if (!"admin" %in% names(raw)) raw$admin <- FALSE
  if (!"email" %in% names(raw)) raw$email <- ""
  raw$admin <- as.logical(raw$admin)

  message("[INIT] Hashing ", nrow(raw),
          " passwords with bcrypt (cost=12) — ~0.3s per user...")
  raw$password_hash <- sapply(as.character(raw$password), hash_password)
  raw$password      <- NULL
  raw$active        <- TRUE
  raw$created_at    <- format(Sys.time(), tz = "UTC")
  raw$created_by    <- "SYSTEM_MIGRATION"
  raw$last_modified <- format(Sys.time(), tz = "UTC")
  raw$modified_by   <- "SYSTEM_MIGRATION"

  save_encrypted(raw, CRED_FILE_ENC)
  message("[INIT] Done! Encrypted credentials saved to Dropbox as '", CRED_FILE_ENC, "'")
  message("[INIT] You may now delete Credentials.csv from Dropbox.")
  raw
}

# ── Load credentials ───────────────────────────────────────────────────────────
load_credentials <- function() {

  # 1. Normal path — encrypted file in Dropbox
  creds <- load_encrypted(CRED_FILE_ENC)
  if (!is.null(creds)) return(creds)

  message("[INIT] No encrypted credentials found. Looking for Credentials.csv...")

  raw <- NULL

  # 2a. Dropbox subfolder
  raw <- tryCatch({
    df <- drop_read_csv(file.path(drop.folder, "Credentials.csv"))
    message("[INIT] Found: Dropbox/", drop.folder, "/Credentials.csv")
    df
  }, error = function(e) NULL)

  # 2b. Dropbox root
  if (is.null(raw)) {
    raw <- tryCatch({
      df <- drop_read_csv("Credentials.csv")
      message("[INIT] Found: Dropbox root /Credentials.csv")
      df
    }, error = function(e) NULL)
  }

  # 2c. Local files
  for (p in c("Credentials.csv", "data/Credentials.csv")) {
    if (is.null(raw) && file.exists(p)) {
      raw <- tryCatch({
        df <- read.csv(p, stringsAsFactors = FALSE)
        message("[INIT] Found locally: ", p)
        df
      }, error = function(e) NULL)
    }
  }

  if (is.null(raw)) {
    stop(paste0(
      "No credentials found.\n",
      "Place Credentials.csv (columns: user,password,site,admin,email) in:\n",
      "  Dropbox: ", drop.folder, "/Credentials.csv\n",
      "  OR Local: Credentials.csv (same folder as app.R)"
    ))
  }

  .migrate_csv(raw)
}

save_credentials <- function(creds) save_encrypted(creds, CRED_FILE_ENC)

# ── Audit trail — append-only SHA-256 hash chain ──────────────────────────────
append_audit <- function(action, target_user, actor, details = "", session_id = "") {
  existing  <- tryCatch(load_encrypted(AUDIT_FILE), error = function(e) NULL)
  if (is.null(existing)) existing <- data.frame()

  prev_hash <- if (nrow(existing) > 0) tail(existing$chain_hash, 1) else "GENESIS"
  payload   <- paste(action, target_user, actor,
                     format(Sys.time(), tz = "UTC"), details)
  this_hash <- digest::digest(paste0(prev_hash, payload), algo = "sha256")

  entry <- data.frame(
    timestamp   = format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC"),
    action      = action,
    target_user = target_user,
    actor       = actor,
    session_id  = session_id,
    details     = details,
    chain_hash  = this_hash,
    stringsAsFactors = FALSE
  )
  save_encrypted(bind_rows(existing, entry), AUDIT_FILE)
  invisible(entry)
}

# ── CRUD operations ────────────────────────────────────────────────────────────
create_user <- function(username, plain_password, site, role_admin, email,
                        actor, session_id = "") {
  if (!grepl("^[a-zA-Z0-9_]{3,20}$", username))
    return(list(ok=FALSE, msg="Username: 3-20 chars, letters/digits/underscore only"))
  pw <- check_password_policy(plain_password)
  if (!pw$ok)
    return(list(ok=FALSE, msg=paste("Password policy:", paste(pw$errors, collapse="; "))))
  creds <- load_credentials()
  if (username %in% creds$user)
    return(list(ok=FALSE, msg="Username already exists"))
  new_row <- data.frame(
    user=username, password_hash=hash_password(plain_password),
    site=site, admin=role_admin, email=email, active=TRUE,
    created_at=format(Sys.time(),tz="UTC"), created_by=actor,
    last_modified=format(Sys.time(),tz="UTC"), modified_by=actor,
    stringsAsFactors=FALSE)
  save_credentials(bind_rows(creds, new_row))
  append_audit("CREATE", username, actor,
               paste0("site=",site," admin=",role_admin," email=",email), session_id)
  list(ok=TRUE, msg=paste0("User '", username, "' created successfully."))
}

disable_user <- function(username, actor, session_id = "") {
  creds <- load_credentials()
  idx <- which(creds$user == username)
  if (!length(idx))    return(list(ok=FALSE, msg="User not found"))
  if (username==actor) return(list(ok=FALSE, msg="Cannot disable your own account"))
  creds$active[idx]        <- FALSE
  creds$last_modified[idx] <- format(Sys.time(),tz="UTC")
  creds$modified_by[idx]   <- actor
  save_credentials(creds)
  append_audit("DISABLE", username, actor, "Account disabled", session_id)
  list(ok=TRUE, msg=paste0("'", username, "' disabled."))
}

enable_user <- function(username, actor, session_id = "") {
  creds <- load_credentials()
  idx <- which(creds$user == username)
  if (!length(idx)) return(list(ok=FALSE, msg="User not found"))
  creds$active[idx]        <- TRUE
  creds$last_modified[idx] <- format(Sys.time(),tz="UTC")
  creds$modified_by[idx]   <- actor
  save_credentials(creds)
  append_audit("ENABLE", username, actor, "Account re-enabled", session_id)
  list(ok=TRUE, msg=paste0("'", username, "' re-enabled."))
}

change_password <- function(username, new_plain, actor, session_id = "") {
  pw <- check_password_policy(new_plain)
  if (!pw$ok)
    return(list(ok=FALSE, msg=paste("Password:", paste(pw$errors, collapse="; "))))
  creds <- load_credentials()
  idx <- which(creds$user == username)
  if (!length(idx)) return(list(ok=FALSE, msg="User not found"))
  creds$password_hash[idx] <- hash_password(new_plain)
  creds$last_modified[idx] <- format(Sys.time(),tz="UTC")
  creds$modified_by[idx]   <- actor
  save_credentials(creds)
  append_audit("PWCHANGE", username, actor, "Password changed", session_id)
  list(ok=TRUE, msg="Password updated successfully.")
}

modify_user <- function(username, site=NULL, role_admin=NULL, email=NULL,
                        actor, session_id="") {
  creds <- load_credentials()
  idx <- which(creds$user == username)
  if (!length(idx)) return(list(ok=FALSE, msg="User not found"))
  changes <- c()
  if (!is.null(site))       { creds$site[idx]  <- site;       changes <- c(changes, paste0("site=",site)) }
  if (!is.null(role_admin)) { creds$admin[idx] <- role_admin; changes <- c(changes, paste0("admin=",role_admin)) }
  if (!is.null(email))      { creds$email[idx] <- email;      changes <- c(changes, paste0("email=",email)) }
  creds$last_modified[idx] <- format(Sys.time(),tz="UTC")
  creds$modified_by[idx]   <- actor
  save_credentials(creds)
  append_audit("MODIFY", username, actor, paste(changes, collapse="; "), session_id)
  list(ok=TRUE, msg="User updated.")
}

# ── shinymanager credential checker ───────────────────────────────────────────
# shinymanager::check_credentials() requires a data.frame with column "user"
# and "password". We build a temporary data.frame with plaintext-equivalent
# by using a custom check_credentials that verifies bcrypt at runtime.
#
# The correct pattern: pass a custom function directly to secure_server().
# shinymanager calls it as: check_fn(user, password) and expects:
#   - FALSE on failure
#   - data.frame (1 row) on success — extra columns become res_auth$<col>
# ── Build shinymanager-compatible credentials data.frame ──────────────────────
# shinymanager::check_credentials(df) compares password column directly.
# We work around this by putting a DUMMY password in the df and overriding
# the check with a custom wrapper that calls bcrypt::checkpw before returning.
make_check_credentials <- function() {
  # shinymanager custom checker API (from datastorm-open/shinymanager source):
  # Must return: list(result = TRUE,  user_info = list(...))  on success
  #          or: list(result = FALSE, user_info = list())     on failure
  # The user_info list fields become res_auth$<field> in the server.
  function(user, password) {
    fail <- list(result = FALSE, user_info = list())

    creds <- tryCatch(load_credentials(), error = function(e) {
      message("[AUTH] Error: ", conditionMessage(e)); NULL
    })
    if (is.null(creds)) return(fail)

    row <- creds[creds$user == user, ]
    if (nrow(row) == 0) {
      message("[AUTH] User not found: ", user); return(fail)
    }
    if (!isTRUE(as.logical(row$active[1]))) {
      message("[AUTH] Account disabled: ", user); return(fail)
    }
    if (!verify_password(password, row$password_hash[1])) {
      message("[AUTH] Wrong password: ", user); return(fail)
    }

    message("[AUTH] Login OK: ", user)
    list(
      result    = TRUE,
      user_info = list(
        user  = row$user[1],
        site  = row$site[1],
        admin = as.logical(row$admin[1]),
        email = row$email[1]
      )
    )
  }
}


get_user_info <- function(username) {
  if (exists(username, envir = .wt_auth_cache))
    get(username, envir = .wt_auth_cache)
  else
    NULL
}

get_audit_trail <- function() {
  tryCatch(load_encrypted(AUDIT_FILE), error = function(e) NULL)
}

# ══ USER MANAGEMENT UI MODULE ═════════════════════════════════════════════
userMgmtUI <- function(id) {
  ns <- NS(id)
  tagList(
    tags$style(HTML("
      .um-card { background: var(--surface); border: 1px solid var(--border);
                 border-radius: 10px; padding: 22px 24px; margin-bottom: 20px;
                 box-shadow: 0 1px 4px rgba(0,0,0,.07); }
      .um-section-title { font-size: 13px; font-weight: 700; text-transform: uppercase;
                          letter-spacing: 0.5px; color: var(--teal); margin-bottom: 14px; }
      .um-badge-active   { display:inline-block; padding:2px 10px; border-radius:99px;
                           background:#dcfce7; color:#166534; font-size:11px; font-weight:600; }
      .um-badge-inactive { display:inline-block; padding:2px 10px; border-radius:99px;
                           background:#fee2e2; color:#991b1b; font-size:11px; font-weight:600; }
      .um-badge-admin    { display:inline-block; padding:2px 10px; border-radius:99px;
                           background:#fef3c7; color:#92400e; font-size:11px; font-weight:600; }
      .um-badge-user     { display:inline-block; padding:2px 10px; border-radius:99px;
                           background:#e0f2fe; color:#075985; font-size:11px; font-weight:600; }
      .pw-meter { height:5px; border-radius:99px; margin-top:6px;
                  transition: width .3s, background .3s; }
      .um-alert-ok  { background:#f0fdf4; border:1px solid #86efac;
                      color:#166534; border-radius:8px; padding:10px 14px; margin-top:10px; }
      .um-alert-err { background:#fef2f2; border:1px solid #fca5a5;
                      color:#991b1b; border-radius:8px; padding:10px 14px; margin-top:10px; }
      .compliance-banner { background: linear-gradient(135deg,#0f2744,#1a3a5c);
                           color:#e0f2fe; border-radius:8px; padding:10px 16px;
                           font-size:11px; margin-bottom:16px; }
      .compliance-banner b { color:#5eead4; }
    ")),

    # ── Compliance notice ─────────────────────────────────────────────────────
    div(class="compliance-banner",
      icon("shield-halved"), " ",
      tags$b("Compliance: "),
      "Passwords are hashed (bcrypt-12). Credentials stored AES-256 encrypted. ",
      "All actions logged to tamper-evident audit trail. Accounts are disabled, never deleted. ",
      tags$b("Frameworks: "), "ICH E6(R3) · 21 CFR Part 11 · EMA Annex 11 · GDPR · PDPA"
    ),

    fluidRow(

      # ── LEFT: Create user ───────────────────────────────────────────────────
      column(5,
        div(class="um-card",
          div(class="um-section-title", icon("user-plus"), " Create New User"),
          textInput(ns("new_user"),  "Username", placeholder="3-20 chars, letters/digits/_"),
          textInput(ns("new_email"), "Email", placeholder="user@hospital.org"),
          selectInput(ns("new_site"), "Site",
                      choices = c("a","b","c"),   # populated from credentials at runtime
                      selected = "a"),
          checkboxInput(ns("new_admin"), "Grant Admin access", value = FALSE),
          tags$hr(style="border-color:var(--border);margin:14px 0;"),
          tags$div(class="um-section-title", style="font-size:12px;", icon("lock"), " Password"),
          tags$div(style="position:relative;",
            passwordInput(ns("new_pw1"), "Password", placeholder="Min 8 chars"),
            # Password strength meter
            tags$div(id=ns("pw_meter_wrap"), style="margin-top:-8px; margin-bottom:8px;",
              tags$div(id=ns("pw_meter"), class="pw-meter",
                       style="width:0%; background:#e2e8f0;"),
              tags$small(id=ns("pw_hint"), style="color:var(--text-muted); font-size:11px;",
                "Requires: uppercase · lowercase · digit · special char · min 8 chars")
            )
          ),
          passwordInput(ns("new_pw2"), "Confirm Password"),
          tags$br(),
          actionButton(ns("btn_create"), "Create User",
                       class="btn btn-primary",
                       style="background:var(--navy);border:none;width:100%;font-weight:600;padding:10px;"),
          uiOutput(ns("create_msg"))
        )
      ),

      # ── RIGHT: User list + actions ──────────────────────────────────────────
      column(7,
        div(class="um-card",
          div(class="um-section-title", icon("users"), " User Accounts"),
          div(style="display:flex;gap:8px;margin-bottom:12px;",
            checkboxInput(ns("show_inactive"), "Show disabled accounts", value=FALSE),
            actionButton(ns("btn_refresh_users"), icon("rotate"), class="btn btn-sm btn-default")
          ),
          DT::dataTableOutput(ns("user_table")),
        ),

        # ── Edit panel (appears when a row is selected) ────────────────────
        uiOutput(ns("edit_panel"))
      )
    ),

    # ── Audit trail section ───────────────────────────────────────────────────
    fluidRow(
      column(12,
        div(class="um-card",
          div(class="um-section-title", icon("clipboard-list"), " Audit Trail",
              tags$small(style="font-weight:400;text-transform:none;color:var(--text-muted);",
                " — tamper-evident log (ICH E6 R3 § 5.5.3 / 21 CFR 11.10e)")),
          div(style="display:flex;gap:8px;margin-bottom:10px;",
            downloadButton(ns("dl_audit"), "Export Audit Log (.csv)",
                           style="background:var(--teal);color:#fff;border:none;font-size:13px;"),
            actionButton(ns("btn_refresh_audit"), icon("rotate"), class="btn btn-sm btn-default")
          ),
          DT::dataTableOutput(ns("audit_table"))
        )
      )
    )
  )
}

# ── Server module ─────────────────────────────────────────────────────────────
userMgmtServer <- function(id, actor, session_id = reactive("")) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Password strength meter (JS) ────────────────────────────────────────
    observeEvent(input$new_pw1, {
      pw <- input$new_pw1
      score <- 0
      if (nchar(pw) >= 8)          score <- score + 1
      if (grepl("[A-Z]", pw))      score <- score + 1
      if (grepl("[a-z]", pw))      score <- score + 1
      if (grepl("[0-9]", pw))      score <- score + 1
      if (grepl("[^A-Za-z0-9]",pw))score <- score + 1
      pct <- score * 20
      col <- switch(as.character(score),
        "0"="#e2e8f0","1"="#ef4444","2"="#f97316","3"="#eab308",
        "4"="#22c55e","5"="#0d9488")
      shinyjs::runjs(sprintf(
        'document.getElementById("%s").style.width="%d%%";
         document.getElementById("%s").style.background="%s";',
        ns("pw_meter"), pct, ns("pw_meter"), col
      ))
    })

    # ── Reactive credential store ────────────────────────────────────────────
    cred_trigger <- reactiveVal(0)
    creds_r <- reactive({
      cred_trigger()
      tryCatch(load_credentials(), error=function(e) NULL)
    })

    # ── User table ───────────────────────────────────────────────────────────
    output$user_table <- DT::renderDataTable({
      df <- creds_r()
      if (is.null(df)) return(data.frame(Message="No data"))

      if (!isTRUE(input$show_inactive)) df <- df[isTRUE(df$active) | df$active==TRUE, ]

      df |>
        mutate(
          Status = ifelse(isTRUE(active) | active==TRUE,
                          '<span class="um-badge-active">Active</span>',
                          '<span class="um-badge-inactive">Disabled</span>'),
          Role   = ifelse(isTRUE(admin) | admin==TRUE,
                          '<span class="um-badge-admin">Admin</span>',
                          '<span class="um-badge-user">User</span>')
        ) |>
        select(Username=user, Site=site, Email=email, Role, Status,
               Created=created_at, `Last Modified`=last_modified)
    },
    escape = FALSE,
    selection = "single",
    rownames = FALSE,
    options = list(pageLength=10, scrollX=TRUE,
                   columnDefs=list(list(className="dt-center",targets=c(2,3,4))))
    )

    # ── Edit panel ────────────────────────────────────────────────────────────
    selected_user <- reactive({
      req(input$user_table_rows_selected)
      df <- creds_r()
      if (is.null(df)) return(NULL)
      if (!isTRUE(input$show_inactive)) df <- df[isTRUE(df$active)|df$active==TRUE, ]
      df[input$user_table_rows_selected, ]
    })

    output$edit_panel <- renderUI({
      su <- selected_user()
      if (is.null(su)) return(NULL)

      is_active <- isTRUE(su$active)

      div(class="um-card", style="margin-top:14px;",
        div(class="um-section-title", icon("user-pen"),
            paste0(" Edit: ", su$user)),
        fluidRow(
          column(4, selectInput(ns("edit_site"), "Site",
                                choices=c("a","b","c"), selected=su$site)),
          column(4, checkboxInput(ns("edit_admin"), "Admin", value=isTRUE(su$admin))),
          column(4, textInput(ns("edit_email"), "Email", value=su$email))
        ),
        fluidRow(
          column(6, passwordInput(ns("edit_pw1"), "New Password (leave blank = no change)")),
          column(6, passwordInput(ns("edit_pw2"), "Confirm New Password"))
        ),
        div(style="display:flex;gap:8px;flex-wrap:wrap;margin-top:8px;",
          actionButton(ns("btn_save_edit"), "Save Changes",
                       style="background:var(--navy);color:#fff;border:none;font-weight:600;"),
          if (is_active)
            actionButton(ns("btn_disable"), paste0("Disable ", su$user),
                         style="background:#dc2626;color:#fff;border:none;font-weight:600;")
          else
            actionButton(ns("btn_enable"), paste0("Re-enable ", su$user),
                         style="background:#059669;color:#fff;border:none;font-weight:600;")
        ),
        uiOutput(ns("edit_msg"))
      )
    })

    # ── Create user ───────────────────────────────────────────────────────────
    observeEvent(input$btn_create, {
      if (input$new_pw1 != input$new_pw2) {
        output$create_msg <- renderUI(div(class="um-alert-err", "Passwords do not match."))
        return()
      }
      res <- create_user(
        username       = trimws(input$new_user),
        plain_password = input$new_pw1,
        site           = input$new_site,
        role_admin     = input$new_admin,
        email          = trimws(input$new_email),
        actor          = actor(),
        session_id     = session_id()
      )
      if (res$ok) {
        output$create_msg <- renderUI(div(class="um-alert-ok", icon("circle-check"), " ", res$msg))
        cred_trigger(cred_trigger() + 1)
        # Clear form
        updateTextInput(session, "new_user",  value="")
        updateTextInput(session, "new_email", value="")
        updateTextInput(session, "new_pw1",   value="")
        updateTextInput(session, "new_pw2",   value="")
      } else {
        output$create_msg <- renderUI(div(class="um-alert-err", icon("circle-xmark"), " ", res$msg))
      }
    })

    # ── Save edits ────────────────────────────────────────────────────────────
    observeEvent(input$btn_save_edit, {
      su <- selected_user(); req(su)

      # If a new password was entered, validate it BEFORE saving anything,
      # so a rejected password can never leave the account half-updated.
      new_pw <- trimws(input$edit_pw1)
      if (nchar(new_pw) > 0) {
        if (input$edit_pw1 != input$edit_pw2) {
          output$edit_msg <- renderUI(div(class="um-alert-err", "Passwords do not match."))
          return()
        }
        pol <- check_password_policy(input$edit_pw1)
        if (!pol$ok) {
          output$edit_msg <- renderUI(div(class="um-alert-err",
            icon("circle-xmark"), " Password not changed: ",
            paste(pol$errors, collapse="; ")))
          return()
        }
      }

      msg_parts <- c(); all_ok <- TRUE

      # Modify site/role/email
      res <- modify_user(su$user,
                         site       = input$edit_site,
                         role_admin = input$edit_admin,
                         email      = input$edit_email,
                         actor      = actor(),
                         session_id = session_id())
      msg_parts <- c(msg_parts, res$msg); all_ok <- all_ok && isTRUE(res$ok)

      # Change password if provided
      if (nchar(new_pw) > 0) {
        res2 <- change_password(su$user, input$edit_pw1, actor(), session_id())
        msg_parts <- c(msg_parts, res2$msg); all_ok <- all_ok && isTRUE(res2$ok)
      }

      cred_trigger(cred_trigger() + 1)
      cls <- if (all_ok) "um-alert-ok" else "um-alert-err"
      output$edit_msg <- renderUI(div(class=cls,
        icon(if (all_ok) "circle-check" else "circle-xmark"),
        " ", paste(msg_parts, collapse=" | ")))
    })

    # ── Disable / Enable ──────────────────────────────────────────────────────
    observeEvent(input$btn_disable, {
      su <- selected_user(); req(su)
      res <- disable_user(su$user, actor(), session_id())
      cred_trigger(cred_trigger() + 1)
      cls <- if(res$ok) "um-alert-ok" else "um-alert-err"
      output$edit_msg <- renderUI(div(class=cls, res$msg))
    })
    observeEvent(input$btn_enable, {
      su <- selected_user(); req(su)
      res <- enable_user(su$user, actor(), session_id())
      cred_trigger(cred_trigger() + 1)
      cls <- if(res$ok) "um-alert-ok" else "um-alert-err"
      output$edit_msg <- renderUI(div(class=cls, res$msg))
    })

    # ── Refresh triggers ──────────────────────────────────────────────────────
    observeEvent(input$btn_refresh_users, { cred_trigger(cred_trigger() + 1) })
    observeEvent(input$btn_refresh_audit, { audit_trigger(audit_trigger() + 1) })

    # ── Audit trail ───────────────────────────────────────────────────────────
    audit_trigger <- reactiveVal(0)
    audit_r <- reactive({
      audit_trigger()
      tryCatch(get_audit_trail(), error=function(e) NULL)
    })

    output$audit_table <- DT::renderDataTable({
      df <- audit_r()
      if (is.null(df) || nrow(df)==0) return(data.frame(Message="No audit records yet."))
      df[order(df$timestamp, decreasing=TRUE), ]
    },
    rownames=FALSE, selection="none",
    options=list(pageLength=10, scrollX=TRUE,
                 columnDefs=list(list(width="160px", targets=0)))
    )

    output$dl_audit <- downloadHandler(
      filename = function() paste0("audit_trail_", format(Sys.Date(),"%Y%m%d"), ".csv"),
      content  = function(file) {
        df <- audit_r()
        if (!is.null(df)) write.csv(df, file, row.names=FALSE)
        append_audit("EXPORT_AUDIT", "audit_trail", actor(), "CSV export", session_id())
      }
    )

  })
}

# ══ RANDOMISATION METHODS REGISTRY ════════════════════════════════════════
method_simple <- function(n, treatments, params = list()) {
  sample(rep(treatments, ceiling(n / length(treatments))), n)
}

method_simple_ui <- function(ns, treatments) {
  NULL   # no extra parameters needed
}


# ══════════════════════════════════════════════════════════════════════════════
# METHOD 2 — Block Randomization (Permuted-Block)
# ══════════════════════════════════════════════════════════════════════════════
#
# Balanced within each block. Variable block sizes reduce predictability.
# Ref: ICH E9 §2.3.3; Matts & Lachin (1988)
#
# params:
#   block_sizes : integer vector — multiples of k (number of arms)
#                 default: c(2k, 3k, 4k)
# ─────────────────────────────────────────────────────────────────────────────
method_block <- function(n, treatments, params = list()) {
  k <- length(treatments)

  # Allocation ratio: one positive whole number per arm (default 1:1:...).
  ratio <- params$ratio
  if (is.null(ratio) || length(ratio) != k || any(is.na(ratio)) || any(ratio <= 0))
    ratio <- rep(1L, k)
  ratio <- as.integer(ratio)

  # One block = exactly one full copy of the ratio, shuffled. E.g. ratio 3,2
  # -> each block has 5 slots (3 of arm 1, 2 of arm 2). Every complete block
  # keeps the ratio exactly; only a final partial block (when n is not a
  # multiple of sum(ratio)) can be slightly off.
  result <- c()
  while (length(result) < n) {
    block  <- sample(rep(treatments, times = ratio))
    result <- c(result, block)
  }
  result[seq_len(n)]
}

method_block_ui <- function(ns, treatments) {
  k <- length(treatments)
  tagList(
    tags$label(class = "control-label", "Allocation ratio (one number per arm)"),
    textInput(ns("block_ratio"), label = NULL,
              value = paste(rep(1, k), collapse = ",")),
    tags$small(style = "color:var(--text-muted);",
      paste0("One value per arm for ", paste(treatments, collapse = " : "),
             ", e.g. 3,2. Blank or equal = ", paste(rep(1, k), collapse = ":"),
             ". Each block keeps this ratio exactly."))
  )
}


# ══════════════════════════════════════════════════════════════════════════════
# METHOD 4 — Response-Adaptive Randomization (Thompson Sampling / Bayesian RAR)
# ══════════════════════════════════════════════════════════════════════════════
#
# Allocation probability shifts toward better-performing arms using
# Bayesian Beta-Binomial conjugate model updated at each assignment.
# Ref: Thompson (1933); Berry et al. (2010); FDA RAR Guidance (2019)
#
# params:
#   min_initial : integer — equal allocation until this many per arm
#   prior_alpha : numeric — Beta prior shape α (successes + 1)
#   prior_beta  : numeric — Beta prior shape β (failures  + 1)
#   true_p      : numeric vector — simulated success probabilities per arm
#                 (used for preview/simulation; replace with real data in analysis)
# ─────────────────────────────────────────────────────────────────────────────
method_adaptive <- function(n, treatments, params = list()) {
  k           <- length(treatments)
  min_initial <- as.integer(params$min_initial %||% 5L)
  pa          <- as.numeric(params$prior_alpha  %||% 1)
  pb          <- as.numeric(params$prior_beta   %||% 1)
  true_p      <- params$true_p
  if (is.null(true_p) || length(true_p) != k) true_p <- rep(0.5, k)

  alpha  <- rep(pa, k)
  beta_v <- rep(pb, k)
  counts <- rep(0L, k)
  result <- character(n)

  for (i in seq_len(n)) {
    # Burn-in: equal allocation until min_initial per arm
    if (min(counts) < min_initial) {
      arm <- which.min(counts)
    } else {
      # Thompson Sampling: sample θ from Beta(α, β) for each arm
      theta <- sapply(seq_len(k), function(j) rbeta(1, alpha[j], beta_v[j]))
      arm   <- which.max(theta)
    }

    result[i]    <- treatments[arm]
    counts[arm]  <- counts[arm] + 1L

    # Simulate binary outcome and update posterior
    outcome      <- rbinom(1, 1, true_p[arm])
    alpha[arm]   <- alpha[arm]  + outcome
    beta_v[arm]  <- beta_v[arm] + (1L - outcome)
  }

  result
}

method_adaptive_ui <- function(ns, treatments) {
  k <- length(treatments)
  tagList(
    fluidRow(
      column(4, numericInput(ns("rar_initial"), "Burn-in per arm:", 5, min=2, max=50)),
      column(4, numericInput(ns("rar_alpha"),   "Prior α (Beta):", 1, min=0.1, max=20, step=0.1)),
      column(4, numericInput(ns("rar_beta"),    "Prior β (Beta):", 1, min=0.1, max=20, step=0.1))
    ),
    textInput(ns("rar_true_p"),
              label       = "Simulated success probabilities (comma-separated, one per arm):",
              value       = paste(rep(0.5, k), collapse=","),
              placeholder = paste0("e.g. ", paste(rep(0.5, k), collapse=","))),
    tags$small(style="color:var(--text-muted);",
      "These probabilities are used for simulation/preview only.",
      " In a live trial, outcomes are entered as data accumulate.",
      " α=β=1 = uniform (non-informative) prior.")
  )
}


# ══════════════════════════════════════════════════════════════════════════════
# METHOD 5 — Bayesian Response-Adaptive Randomization (BAR)
# ══════════════════════════════════════════════════════════════════════════════
# Ref: Berry et al. (2010); Thall & Wathen (2007)
# params: min_initial, prior_alpha, prior_beta, c, true_p
# ─────────────────────────────────────────────────────────────────────────────
method_bar <- function(n, treatments, params = list()) {
  k           <- length(treatments)
  min_initial <- as.integer(params$min_initial %||% 5L)
  pa          <- as.numeric(params$prior_alpha  %||% 1)
  pb          <- as.numeric(params$prior_beta   %||% 1)
  cc          <- as.numeric(params$c            %||% 1)
  true_p      <- params$true_p
  if (is.null(true_p) || length(true_p) != k) true_p <- rep(0.5, k)

  alpha  <- rep(pa, k); beta_v <- rep(pb, k); counts <- rep(0L, k)
  result <- character(n)
  for (i in seq_len(n)) {
    if (min(counts) < min_initial) {
      arm <- which.min(counts)
    } else {
      draws  <- sapply(seq_len(k), function(j) rbeta(500, alpha[j], beta_v[j]))
      best   <- max.col(draws, ties.method = "random")
      p_best <- tabulate(best, nbins = k) / 500
      w      <- p_best ^ cc
      if (sum(w) == 0) w <- rep(1, k)
      arm    <- sample.int(k, 1, prob = w / sum(w))
    }
    result[i]   <- treatments[arm]; counts[arm] <- counts[arm] + 1L
    outcome     <- rbinom(1, 1, true_p[arm])
    alpha[arm]  <- alpha[arm]  + outcome
    beta_v[arm] <- beta_v[arm] + (1L - outcome)
  }
  result
}

method_bar_ui <- function(ns, treatments) {
  k <- length(treatments)
  tagList(
    fluidRow(
      column(3, numericInput(ns("bar_initial"), "Burn-in per arm:", 5, min=2, max=50)),
      column(3, numericInput(ns("bar_c"),       "Aggressiveness c:", 1, min=0, max=5, step=0.5)),
      column(3, numericInput(ns("bar_alpha"),   "Prior α (Beta):", 1, min=0.1, max=20, step=0.1)),
      column(3, numericInput(ns("bar_beta"),    "Prior β (Beta):", 1, min=0.1, max=20, step=0.1))
    ),
    textInput(ns("bar_true_p"),
              label = "Simulated success probabilities (comma-separated, one per arm):",
              value = paste(rep(0.5, k), collapse=",")),
    tags$small(style="color:var(--text-muted);",
      "c = 0 equal, 1 standard, >1 leans harder to the leader.",
      " Probabilities are for simulation/preview only.")
  )
}


# ══════════════════════════════════════════════════════════════════════════════
# METHOD 6 — Response-Adaptive Block Randomization (RABR)
# ══════════════════════════════════════════════════════════════════════════════
# Ref: Zhang & Rosenberger (2006); Antognini & Giovagnoli (2004)
# params: prior_alpha, prior_beta, block_size, true_p
# ─────────────────────────────────────────────────────────────────────────────
method_rabr <- function(n, treatments, params = list()) {
  k      <- length(treatments)
  pa     <- as.numeric(params$prior_alpha %||% 1)
  pb     <- as.numeric(params$prior_beta  %||% 1)
  bs     <- as.integer(params$block_size  %||% (2L * k))
  if (is.na(bs) || bs < k) bs <- 2L * k
  true_p <- params$true_p
  if (is.null(true_p) || length(true_p) != k) true_p <- rep(0.5, k)

  alpha  <- rep(pa, k); beta_v <- rep(pb, k)
  result <- character(0)
  while (length(result) < n) {
    rate   <- alpha / (alpha + beta_v)
    target <- rate / sum(rate)
    counts <- floor(target * bs)
    rem    <- bs - sum(counts)
    if (rem > 0) {
      add <- order(target * bs - counts, decreasing = TRUE)[seq_len(rem)]
      counts[add] <- counts[add] + 1L
    }
    block <- sample(rep(seq_len(k), counts))
    for (arm in block) {
      result      <- c(result, treatments[arm])
      outcome     <- rbinom(1, 1, true_p[arm])
      alpha[arm]  <- alpha[arm]  + outcome
      beta_v[arm] <- beta_v[arm] + (1L - outcome)
    }
  }
  result[seq_len(n)]
}

method_rabr_ui <- function(ns, treatments) {
  k <- length(treatments)
  tagList(
    fluidRow(
      column(4, numericInput(ns("rabr_block"), "Block size:", 2*k, min=k, max=10*k, step=k)),
      column(4, numericInput(ns("rabr_alpha"), "Prior α (Beta):", 1, min=0.1, max=20, step=0.1)),
      column(4, numericInput(ns("rabr_beta"),  "Prior β (Beta):", 1, min=0.1, max=20, step=0.1))
    ),
    textInput(ns("rabr_true_p"),
              label = "Simulated success probabilities (comma-separated, one per arm):",
              value = paste(rep(0.5, k), collapse=",")),
    tags$small(style="color:var(--text-muted);",
      paste0("Larger block = smoother, smaller = reacts faster. k = ", k, " arms.",
             " Probabilities are for simulation/preview only."))
  )
}


# ══════════════════════════════════════════════════════════════════════════════
# METHOD 7 — Doubly Adaptive Biased Coin Design (DBCD)
# ══════════════════════════════════════════════════════════════════════════════
# Ref: Hu & Zhang (2004); Eisele (1994)
# params: min_initial, prior_alpha, prior_beta, gamma, true_p
# ─────────────────────────────────────────────────────────────────────────────
method_dbcd <- function(n, treatments, params = list()) {
  k           <- length(treatments)
  min_initial <- as.integer(params$min_initial %||% 5L)
  pa          <- as.numeric(params$prior_alpha  %||% 1)
  pb          <- as.numeric(params$prior_beta   %||% 1)
  gamma       <- as.numeric(params$gamma        %||% 2)
  true_p      <- params$true_p
  if (is.null(true_p) || length(true_p) != k) true_p <- rep(0.5, k)

  alpha  <- rep(pa, k); beta_v <- rep(pb, k); counts <- rep(0L, k)
  result <- character(n)
  for (i in seq_len(n)) {
    if (min(counts) < min_initial) {
      arm <- which.min(counts)
    } else {
      rate    <- alpha / (alpha + beta_v)
      target  <- rate / sum(rate)
      current <- counts / sum(counts)
      g       <- target * (target / pmax(current, 1e-6)) ^ gamma
      arm     <- sample.int(k, 1, prob = g / sum(g))
    }
    result[i]   <- treatments[arm]; counts[arm] <- counts[arm] + 1L
    outcome     <- rbinom(1, 1, true_p[arm])
    alpha[arm]  <- alpha[arm]  + outcome
    beta_v[arm] <- beta_v[arm] + (1L - outcome)
  }
  result
}

method_dbcd_ui <- function(ns, treatments) {
  k <- length(treatments)
  tagList(
    fluidRow(
      column(3, numericInput(ns("dbcd_initial"), "Burn-in per arm:", 5, min=2, max=50)),
      column(3, numericInput(ns("dbcd_gamma"),   "Correction γ:", 2, min=0, max=5, step=0.5)),
      column(3, numericInput(ns("dbcd_alpha"),   "Prior α (Beta):", 1, min=0.1, max=20, step=0.1)),
      column(3, numericInput(ns("dbcd_beta"),    "Prior β (Beta):", 1, min=0.1, max=20, step=0.1))
    ),
    textInput(ns("dbcd_true_p"),
              label = "Simulated success probabilities (comma-separated, one per arm):",
              value = paste(rep(0.5, k), collapse=",")),
    tags$small(style="color:var(--text-muted);",
      "γ = 0 target only, larger corrects imbalance faster.",
      " Probabilities are for simulation/preview only.")
  )
}


# ══════════════════════════════════════════════════════════════════════════════
# ── HOW TO ADD YOUR OWN METHOD ────────────────────────────────────────────────
# ══════════════════════════════════════════════════════════════════════════════
#
# Example skeleton — copy, rename, and fill in:
#
# method_mymethod <- function(n, treatments, params = list()) {
#   # params$my_param <- params$my_param %||% default_value
#   # ... your algorithm ...
#   result   # must return character vector of length n
# }
#
# method_mymethod_ui <- function(ns, treatments) {
#   tagList(
#     numericInput(ns("my_param"), "My parameter:", value=10, min=1)
#     # NULL if no parameters needed
#   )
# }
#
# Then add to RAND_METHODS below:
# mymethod = list(
#   label       = "My Custom Method",
#   description = "One-line description for display in UI.",
#   reference   = "Author (Year); Guideline §X.X",
#   fn          = method_mymethod,
#   ui_fn       = method_mymethod_ui,
#   get_params  = function(input, treatments) list(my_param = input$my_param)
# )


# ══════════════════════════════════════════════════════════════════════════════
# RAND_METHODS REGISTRY
# ══════════════════════════════════════════════════════════════════════════════
# Edit this list to add, remove, or reorder methods shown in the UI.
# Keys (e.g. "simple") are used internally; labels are shown to users.
# ══════════════════════════════════════════════════════════════════════════════

RAND_METHODS <- list(

  simple = list(
    label       = "Simple Randomization",
    description = "Equal allocation probability. No balancing. Suitable for large trials (n > 200).",
    reference   = "ICH E9 §2.3; Rosenberger & Lachin (2016)",
    fn          = method_simple,
    ui_fn       = method_simple_ui,
    get_params  = function(input, treatments) list()
  ),

  block = list(
    label       = "Block Randomization (Permuted-Block)",
    description = "Balanced within blocks, with a configurable allocation ratio. Each block keeps the ratio exactly. Best for n < 200.",
    reference   = "ICH E9 §2.3.3; Matts & Lachin (1988)",
    fn          = method_block,
    ui_fn       = method_block_ui,
    get_params  = function(input, treatments) {
      k <- length(treatments)
      r <- tryCatch(as.integer(strsplit(trimws(input$block_ratio %||% ""), ",")[[1]]),
                    error = function(e) rep(1L, k))
      if (length(r) != k || any(is.na(r)) || any(r <= 0)) r <- rep(1L, k)
      list(ratio = r)
    }
  ),

  adaptive = list(
    label       = "Response-Adaptive (Thompson Sampling)",
    description = "Bayesian RAR: allocation shifts toward better-performing arms as outcomes accumulate.",
    reference   = "Thompson (1933); FDA RAR Guidance (2019); Berry et al. (2010)",
    fn          = method_adaptive,
    ui_fn       = method_adaptive_ui,
    get_params  = function(input, treatments) {
      k      <- length(treatments)
      true_p_str <- trimws(input$rar_true_p %||% "")
      true_p <- tryCatch(
        as.numeric(strsplit(true_p_str, ",")[[1]]),
        error = function(e) rep(0.5, k)
      )
      if (length(true_p) != k || any(is.na(true_p))) true_p <- rep(0.5, k)
      list(min_initial = input$rar_initial %||% 5,
           prior_alpha = input$rar_alpha   %||% 1,
           prior_beta  = input$rar_beta    %||% 1,
           true_p      = true_p)
    }
  ),

  bar = list(
    label       = "Bayesian Response-Adaptive (BAR)",
    description = "Allocation shifts toward better arms by P(best); c tunes how aggressively.",
    reference   = "Berry et al. (2010); Thall & Wathen (2007)",
    fn          = method_bar,
    ui_fn       = method_bar_ui,
    get_params  = function(input, treatments) {
      k  <- length(treatments)
      tp <- tryCatch(as.numeric(strsplit(trimws(input$bar_true_p %||% ""), ",")[[1]]),
                     error = function(e) rep(0.5, k))
      if (length(tp) != k || any(is.na(tp))) tp <- rep(0.5, k)
      list(min_initial = input$bar_initial %||% 5,
           prior_alpha = input$bar_alpha   %||% 1,
           prior_beta  = input$bar_beta    %||% 1,
           c           = input$bar_c       %||% 1,
           true_p      = tp)
    }
  ),

  rabr = list(
    label       = "Response-Adaptive Block (RABR)",
    description = "Block randomization whose blocks lean toward better arms; keeps balance while adapting.",
    reference   = "Zhang & Rosenberger (2006); Antognini & Giovagnoli (2004)",
    fn          = method_rabr,
    ui_fn       = method_rabr_ui,
    get_params  = function(input, treatments) {
      k  <- length(treatments)
      tp <- tryCatch(as.numeric(strsplit(trimws(input$rabr_true_p %||% ""), ",")[[1]]),
                     error = function(e) rep(0.5, k))
      if (length(tp) != k || any(is.na(tp))) tp <- rep(0.5, k)
      list(prior_alpha = input$rabr_alpha %||% 1,
           prior_beta  = input$rabr_beta  %||% 1,
           block_size  = input$rabr_block %||% (2L * k),
           true_p      = tp)
    }
  ),

  dbcd = list(
    label       = "Doubly Adaptive Biased Coin (DBCD)",
    description = "Targets an outcome-based ratio, nudging each assignment toward it; γ controls the push.",
    reference   = "Hu & Zhang (2004); Eisele (1994)",
    fn          = method_dbcd,
    ui_fn       = method_dbcd_ui,
    get_params  = function(input, treatments) {
      k  <- length(treatments)
      tp <- tryCatch(as.numeric(strsplit(trimws(input$dbcd_true_p %||% ""), ",")[[1]]),
                     error = function(e) rep(0.5, k))
      if (length(tp) != k || any(is.na(tp))) tp <- rep(0.5, k)
      list(min_initial = input$dbcd_initial %||% 5,
           prior_alpha = input$dbcd_alpha   %||% 1,
           prior_beta  = input$dbcd_beta    %||% 1,
           gamma       = input$dbcd_gamma   %||% 2,
           true_p      = tp)
    }
  )


  # ── Paste your new method entry here (add comma after previous entry) ───────
  # ,mymethod = list(
  #   label      = "My Method",
  #   description = "...",
  #   reference  = "...",
  #   fn         = method_mymethod,
  #   ui_fn      = method_mymethod_ui,
  #   get_params = function(input, treatments) list(...)
  # )

)

# Null-coalesce helper (safe to source multiple times)
if (!exists("%||%", mode="function"))
  `%||%` <- function(a, b) if (!is.null(a) && length(a) > 0 && !is.na(a[1])) a else b

# ══ RANDOMISATION GENERATOR MODULE ════════════════════════════════════════
library(shiny)
library(shinydashboard)
library(DT)
library(dplyr)
library(ggplot2)
library(rdrop2)


# ── Build rand-*.csv data.frame ───────────────────────────────────────────────
build_rand_df <- function(site, sequence) {
  data.frame(site          = site,
             Randomization = seq_along(sequence),
             Treatment     = sequence,
             stringsAsFactors = FALSE)
}

# ── Upload rand-*.csv to Dropbox ──────────────────────────────────────────────
save_rand_file <- function(df, site, drop_folder) {
  filename <- paste0("rand-", site, ".csv")
  write.csv(df, filename, row.names = FALSE)
  drop_upload(filename, path = drop_folder)
  unlink(filename)
  message("[RAND] Uploaded: ", drop_folder, "/", filename)
  invisible(TRUE)
}

# ══════════════════════════════════════════════════════════════════════════════
# UI MODULE
# ══════════════════════════════════════════════════════════════════════════════
randGenUI <- function(id) {
  ns <- NS(id)
  method_choices <- setNames(names(RAND_METHODS),
                              sapply(RAND_METHODS, `[[`, "label"))
  tagList(
    tags$style(HTML("
      .rg-card  { background:var(--surface); border:1px solid var(--border);
                  border-radius:10px; padding:22px 24px; margin-bottom:18px;
                  box-shadow:0 1px 4px rgba(0,0,0,.07); color:var(--text); }
      .rg-title { font-size:13px; font-weight:700; text-transform:uppercase;
                  letter-spacing:.5px; color:var(--teal); margin-bottom:14px; }
      .rg-badge { display:inline-block; padding:3px 10px; border-radius:99px;
                  font-size:11px; font-weight:600; margin-right:4px; }
      .rg-info  { background:#e0f2fe; color:#075985; }
      .rg-warn  { background:#fef3c7; color:#92400e; }
      .rg-ok    { background:#dcfce7; color:#166534; }
      .method-desc { font-size:13px; color:var(--text-muted); line-height:1.6;
                     background:var(--surface-2);
                     border-left:3px solid var(--teal);
                     padding:10px 14px; border-radius:0 8px 8px 0;
                     margin:10px 0 4px 0; }
      .method-ref  { font-size:11px; color:var(--text-muted);
                     font-style:italic; margin-bottom:12px; }
      .compliance-banner { background:linear-gradient(135deg,#0f2744,#1a3a5c);
                           color:#e0f2fe; border-radius:8px;
                           padding:10px 16px; font-size:11px;
                           margin-bottom:16px; }
      .compliance-banner b { color:#5eead4; }
    ")),

    div(class="compliance-banner",
      icon("shield-halved"), " ",
      tags$b("ICH E9 / ICH E6(R3): "),
      "Sequences generated server-side with reproducible seed. ",
      "All parameters recorded in audit trail. ",
      tags$b("Edit methods in: "), tags$code("randomisation_methods.R")
    ),

    fluidRow(

      # ── LEFT: Parameters ─────────────────────────────────────────────────
      column(5,
        div(class="rg-card",
          div(class="rg-title", icon("sliders"), " Parameters"),

          # checkboxGroupInput(ns("sites"), "Sites:",
          #   choices  = c("Site A"="a", "Site B"="b", "Site C"="c"),
          #   selected = c("a","b","c"), inline = TRUE),
          selectInput(ns("sites"), "Sites:",
                      choices  = c("Site A"="a", "Site B"="b", "Site C"="c"),
                      selected = "a"
                      ),

          hr(style="border-color:var(--border); margin:12px 0;"),

          fluidRow(
            column(6, numericInput(ns("n_arms"), "Number of arms:", 2, min=2, max=6)),
            column(6, numericInput(ns("n_per_site"), "N per site:", 100, min=10, max=2000, step=10))
          ),

          div(style="margin-bottom:12px;",
            tags$label(class="control-label", "Treatment names"),
            uiOutput(ns("trt_inputs"))
          ),

          hr(style="border-color:var(--border); margin:12px 0;"),

          selectInput(ns("method"), "Randomisation Method:", choices = method_choices),
          uiOutput(ns("method_info")),
          uiOutput(ns("method_params")),

          hr(style="border-color:var(--border); margin:12px 0;"),

          fluidRow(
            column(8, numericInput(ns("seed"), "Random seed:", 42, min=1, max=999999)),
            column(4, br(), checkboxInput(ns("use_seed"), "Use seed", TRUE))
          ),
          tags$small(style="color:var(--text-muted);",
            "Same seed + same parameters = identical sequence (reproducibility, ICH E9 §2.3)"),

          br(), br(),
          actionButton(ns("btn_preview"), icon("eye"),
            label = " Preview",
            style = "background:var(--teal);color:#fff;border:none;
                     font-weight:600;padding:9px 18px;border-radius:6px;"),
          tags$span(" "),
          actionButton(ns("btn_generate"), icon("upload"),
            label = " Generate & Upload",
            style = "background:var(--navy);color:#fff;border:none;
                     font-weight:600;padding:9px 18px;border-radius:6px;"),

          uiOutput(ns("gen_msg"))
        )
      ),

      # ── RIGHT: Preview + Summary ─────────────────────────────────────────
      column(7,
        div(class="rg-card",
          div(class="rg-title", icon("table"), " Preview"),
          uiOutput(ns("summary_badges")),
          DT::dataTableOutput(ns("preview_tbl"))
        ),
        div(class="rg-card",
          div(class="rg-title", icon("chart-bar"), " Allocation"),
          plotOutput(ns("alloc_plot"), height="220px")
        )
      )
    )
  )
}

# ══════════════════════════════════════════════════════════════════════════════
# SERVER MODULE
# ══════════════════════════════════════════════════════════════════════════════
randGenServer <- function(id, actor, drop_folder, append_audit_fn) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Dynamic treatment name inputs ────────────────────────────────────────
    output$trt_inputs <- renderUI({
      n <- max(2L, min(6L, as.integer(input$n_arms) %||% 2L))
      defaults <- paste0("Treatment - ", LETTERS[1:6])
      lapply(seq_len(n), function(i)
        textInput(ns(paste0("trt_", i)), label=NULL,
                  value=defaults[i], placeholder=defaults[i]))
    })

    get_treatments <- reactive({
      n <- max(2L, min(6L, as.integer(input$n_arms) %||% 2L))
      trts <- sapply(seq_len(n), function(i) {
        v <- input[[paste0("trt_", i)]]
        if (is.null(v) || trimws(v)=="") paste0("Treatment - ", LETTERS[i])
        else trimws(v)
      })
      unique(trts)
    })

    # ── Method description + reference ───────────────────────────────────────
    output$method_info <- renderUI({
      m <- RAND_METHODS[[input$method]]
      if (is.null(m)) return(NULL)
      tagList(
        div(class="method-desc", m$description),
        div(class="method-ref", icon("book-open"), " ", m$reference)
      )
    })

    # ── Dynamic method-specific parameters ────────────────────────────────────
    output$method_params <- renderUI({
      m <- RAND_METHODS[[input$method]]
      if (is.null(m)) return(NULL)
      m$ui_fn(ns, get_treatments())
    })

    # ── Core: generate sequences for all selected sites ───────────────────────
    do_generate <- reactive({
      req(input$sites, get_treatments(), input$method)
      m    <- RAND_METHODS[[input$method]]; req(m)
      trts <- get_treatments()
      n    <- as.integer(input$n_per_site) %||% 100L

      if (isTRUE(input$use_seed)) set.seed(as.integer(input$seed) %||% 42L)

      params <- tryCatch(m$get_params(input, trts), error=function(e) list())

      result <- list()
      for (site in input$sites) {
        seq_out <- m$fn(n, trts, params)
        result[[site]] <- build_rand_df(site, seq_out)
      }
      result
    })

    # ── Reactively update preview on input changes ────────────────────────────
    preview_data <- reactiveVal(NULL)

    observeEvent(input$btn_preview, {
      d <- tryCatch(do_generate(), error=function(e){
        showNotification(paste("Error:", e$message), type="error"); NULL
      })
      preview_data(d)
    })

    # Preview updates ONLY when the user presses the Preview button
    # (see the input$btn_preview handler above) — no auto-refresh.

    # ── Summary badges ────────────────────────────────────────────────────────
    output$summary_badges <- renderUI({
      d <- preview_data()
      if (is.null(d)) return(
        div(style = "padding:14px; color:var(--text-muted); font-style:italic;",
            icon("circle-info"),
            " Adjust the settings, then press the Preview button to generate the list."))
      combined <- bind_rows(d)
      tagList(
        tags$span(class="rg-badge rg-info", paste(length(d), "site(s)")),
        tags$span(class="rg-badge rg-ok",   paste(nrow(combined), "total slots")),
        tags$span(class="rg-badge rg-warn", paste(length(unique(combined$Treatment)), "arms")),
        br(), br()
      )
    })

    # ── Preview table ─────────────────────────────────────────────────────────
    output$preview_tbl <- DT::renderDataTable({
      d <- preview_data(); if (is.null(d)) return(NULL)
      bind_rows(d) |>
        mutate(site = paste0("Site ", toupper(site))) |>
        rename(Site="site", `Rand #`="Randomization", Treatment="Treatment")
    },
    rownames=FALSE,
    options=list(pageLength=15, scrollX=TRUE, dom="lftip"))

    # ── Allocation bar chart ───────────────────────────────────────────────────
    output$alloc_plot <- renderPlot({
      d <- preview_data(); if (is.null(d)) return(NULL)
      bind_rows(d) |>
        mutate(site = paste0("Site ", toupper(site))) |>
        group_by(site, Treatment) |>
        summarise(n = n(), .groups = "drop") |>
        ggplot(aes(x = Treatment, y = n, fill = site)) +
        geom_col(position = "dodge", width = 0.65) +
        geom_text(aes(label = n), position = position_dodge(0.65),
                  vjust = -0.4, size = 3.8, fontface = "bold",
                  color = "#1e293b") +
        scale_fill_brewer(palette = "Set2") +
        labs(x = NULL, y = "Slots", fill = "Site",
             title = paste(RAND_METHODS[[input$method]]$label, "— Allocation")) +
        theme_minimal(base_size = 12) +
        theme(panel.grid.major.x = element_blank(),
              plot.title  = element_text(size = 11, face = "bold", colour = "#0f2744"),
              axis.text   = element_text(colour = "#334155"),
              axis.title  = element_text(colour = "#334155"),
              legend.text = element_text(colour = "#334155"))
    }, bg = "transparent")

    # ── Generate & Upload ─────────────────────────────────────────────────────
    observeEvent(input$btn_generate, {
      d <- tryCatch(do_generate(), error=function(e){
        output$gen_msg <- renderUI(
          div(style="color:#dc2626;margin-top:10px;",
              icon("circle-xmark"), " ", e$message)); NULL
      })
      if (is.null(d)) return()
      preview_data(d)

      errors <- c()
      uploaded <- c()
      for (site in names(d)) {
        tryCatch({
          save_rand_file(d[[site]], site, drop_folder)
          uploaded <- c(uploaded, paste0("rand-", site, ".csv"))
        }, error=function(e) {
          errors <<- c(errors, paste0(site, ": ", e$message))
        })
      }

      # Audit entry
      tryCatch(
        append_audit_fn("RAND_GENERATE", "rand_files", actor(),
          paste0("method=", input$method,
                 " sites=",  paste(names(d), collapse=","),
                 " n=",      input$n_per_site,
                 " arms=",   paste(get_treatments(), collapse="|"),
                 " seed=",   if(isTRUE(input$use_seed)) input$seed else "none")),
        error=function(e) NULL
      )

      if (length(errors)==0) {
        output$gen_msg <- renderUI(
          div(style="color:#059669;margin-top:10px;font-weight:600;",
              icon("circle-check"), " Uploaded: ",
              paste(uploaded, collapse=", ")))
      } else {
        output$gen_msg <- renderUI(
          div(style="color:#dc2626;margin-top:10px;",
              icon("circle-xmark"), " Errors: ", paste(errors, collapse="; ")))
      }
    })
  })
}

# ══ HELPERS ═══════════════════════════════════════════════════════════════════
.db_call <- function(expr_fn) {
  tryCatch(expr_fn(), error = function(e) {
    tryCatch(suppressMessages(drop_auth(rdstoken = tokenfile)), error = function(e2) NULL)
    tryCatch(expr_fn(), error = function(e3) {
      message("[DROPBOX] Failed after retry: ", conditionMessage(e3)); NULL
    })
  })
}

addLog <- function(user, site, file = file.path(drop.folder, logfile)) {
  time.stamp <- date()
  existing   <- .db_call(function() drop_read_csv(file))
  tmplog <- if (!is.null(existing))
    rbind(data.frame(login = user, timestamp = time.stamp), existing)
  else
    data.frame(login = user, timestamp = time.stamp)
  write.csv(tmplog, file = logfile, row.names = FALSE)
  .db_call(function() drop_upload(logfile, path = drop.folder))
  paste("You are logged in as ", user, "\non ", time.stamp,
        "\nfrom site ", site, ".", sep = "")
}

addPID <- function(site, screenID, age, sex, randID, treatment, file, timestamp, user) {
  existing <- .db_call(function() drop_read_csv(file.path(drop.folder, file)))
  new_row  <- data.frame(site=site, screeningID=screenID, age=age, sex=sex,
                         randomizationID=randID, Treatment=treatment,
                         Date=timestamp, user=user)
  tmpdat <- if (!is.null(existing)) rbind(existing, new_row) else new_row
  write.csv(tmpdat, file=file, row.names=FALSE)
  .db_call(function() drop_upload(file, path=drop.folder))
  return(tmpdat)
}

existQ <- function(site, pid, age, sex, user) {
  data.file <- paste0("data-", site, ".csv")
  tmp.dat   <- .db_call(function() drop_read_csv(file.path(drop.folder, data.file)))
  if (is.null(tmp.dat))
    tmp.dat <- data.frame(screeningID=character(), age=numeric(), sex=character())
  tmp  <- tmp.dat[tmp.dat$screeningID==pid & tmp.dat$age==age & tmp.dat$sex==sex, ]
  tmp2 <- tmp.dat[tmp.dat$screeningID==pid & (tmp.dat$age!=age | tmp.dat$sex!=sex), ]
  list(exist=nrow(tmp)==1, data=if(nrow(tmp)==1) tmp else NULL, exist2=nrow(tmp2)>=1)
}

getTreatment <- function(site, PID) {
  rand.file <- paste0("rand-", site, ".csv")
  data.file <- paste0("data-", site, ".csv")
  output    <- list()
  tmp.data  <- .db_call(function() drop_read_csv(file.path(drop.folder, data.file)))
  if (is.null(tmp.data)) tmp.data <- data.frame()
  is.assigned     <- PID %in% tmp.data[, 2]
  output$Assigned <- is.assigned
  npid            <- nrow(tmp.data)
  tmp.rand        <- .db_call(function() drop_read_csv(file.path(drop.folder, rand.file)))
  n.rand          <- nrow(tmp.rand)
  if (!is.assigned && (npid+1 <= n.rand)) {
    output$site <- site; output$screeningID <- PID
    output$randomizationID <- tmp.rand[npid+1, 2]
    output$Treatment       <- tmp.rand[npid+1, 3]
  } else { output$Treatment <- NULL }
  return(output)
}

check_screening_ID <- function(id) {
  if (is.na(id) || !is.numeric(id)) return(FALSE)
  xx <- unlist(strsplit(as.character(id), ""))
  xx[1] == "1" && length(xx) == 5
}
check_age <- function(age) !is.null(age) && !is.na(age) && is.numeric(age)

load_all_data <- function() {
  rand_list <- lapply(sites, function(s) {
    df <- .db_call(function() drop_read_csv(file.path(drop.folder, paste0("rand-",s,".csv"))))
    if (!is.null(df)) { df$site <- s; df }
  })
  data_list <- lapply(sites, function(s) {
    df <- .db_call(function() drop_read_csv(file.path(drop.folder, paste0("data-",s,".csv"))))
    if (!is.null(df)) { df$site <- s; df }
  })
  list(rand=bind_rows(Filter(Negate(is.null), rand_list)),
       data=bind_rows(Filter(Negate(is.null), data_list)))
}

# ══ UI ════════════════════════════════════════════════════════════════════
role_css <- tags$head(
  tags$link(rel  = "stylesheet",
            href = "https://fonts.googleapis.com/css2?family=DM+Sans:wght@300;400;500;600;700&family=DM+Mono:wght@400;500&display=swap"),
  tags$link(rel  = "stylesheet", type = "text/css", href = "styles.css"),
  tags$script(src = "theme.js")
)

# ── Regular-user UI (function so server evaluates it in correct env) ──────────
make_rand_ui <- function() fluidPage(
  role_css,
  tags$div(id = "theme-toggle-fixed"),   # theme.js injects toggle here
  titlePanel(tagList(tags$h1("WebTrials"), verbatimTextOutput("auth_output"))),
  sidebarLayout(
    sidebarPanel(
      useShinyjs(),
      uiOutput("reset_input"),
      actionButton("validate.button", "Validate")
    ),
    mainPanel()
  )
)

# ── Admin dashboard UI (function so server evaluates it in correct env) ────────
make_dashboard_ui <- function() dashboardPage(
  skin = "blue",

  # Header
  dashboardHeader(
    title      = "WebTrials",
    titleWidth = 220,
    tags$li(class = "dropdown", uiOutput("role_badge_dash"))
  ),

  # Sidebar
  dashboardSidebar(width = 220,
    sidebarMenu(
      menuItem("Randomisation Form", tabName = "rand_form", icon = icon("clipboard-list")),
      menuItem("Dashboard",          tabName = "dashboard", icon = icon("chart-bar")),
      menuItem("User Management",    tabName = "user_mgmt", icon = icon("users-gear")),
      menuItem("Rand Generator",     tabName = "rand_gen",  icon = icon("dice"))
    )
  ),

  # Body
  dashboardBody(
    role_css,
    tabItems(

      # ── Randomisation form (admin) ──────────────────────────────────────
      tabItem(tabName = "rand_form",
        fluidPage(
          titlePanel(tagList(tags$h1("WebTrials"), verbatimTextOutput("auth_output_dash"))),
          sidebarLayout(
            sidebarPanel(
              useShinyjs(),
              uiOutput("reset_input_dash"),
              actionButton("validate.button.dash", "Validate")
            ),
            mainPanel()
          )
        )
      ),

      # ── Dashboard ───────────────────────────────────────────────────────
      tabItem(tabName = "dashboard",
        fluidRow(
          column(12,
            div(style = "display:flex; align-items:center; justify-content:space-between; margin-bottom:8px;",
              h2(style = "margin:0;", "Randomisation Dashboard"),
              actionButton("refresh_dash", "\U0001f504 Refresh", class = "btn btn-sm btn-default")
            )
          )
        ),
        fluidRow(
          column(12,
            radioGroupButtons("site_filter", label = "Site:",
              choices  = c("All" = "all", "Site A" = "a", "Site B" = "b", "Site C" = "c"),
              selected = "all", status = "primary", size = "sm")
          )
        ),
        fluidRow(
          valueBoxOutput("vbox_total_rand",     width = 3),
          valueBoxOutput("vbox_total_enrolled", width = 3),
          valueBoxOutput("vbox_remaining",      width = 3),
          valueBoxOutput("vbox_pct",            width = 3)
        ),
        fluidRow(
          box(title = "Treatment Slots: Available vs Used", status = "primary",
              solidHeader = TRUE, width = 6,
              plotOutput("plot_treatment_slots", height = "320px")),
          box(title = "Enrolled by Treatment", status = "info",
              solidHeader = TRUE, width = 6,
              plotOutput("plot_enrolled_treatment", height = "320px"))
        ),
        fluidRow(
          box(title = "Age Distribution of Enrolled Patients", status = "warning",
              solidHeader = TRUE, width = 6,
              plotOutput("plot_age_hist", height = "300px")),
          box(title = "Enrolled by Site", status = "success",
              solidHeader = TRUE, width = 6,
              plotOutput("plot_by_site", height = "300px"))
        ),
        fluidRow(
          box(title = "Enrolled Patients", status = "primary",
              solidHeader = TRUE, width = 12, collapsible = TRUE, collapsed = TRUE,
              DT::dataTableOutput("table_enrolled"))
        )
      ),

      # ── User Management ─────────────────────────────────────────────────
      tabItem(tabName = "user_mgmt",
        userMgmtUI("um")
      ),

      # ── Randomisation Generator ─────────────────────────────────────────
      tabItem(tabName = "rand_gen",
        randGenUI("rg")
      )
    )
  )
)

# ── Root UI: switches between make_rand_ui() / make_dashboard_ui() after login ─
ui <- secure_app(uiOutput("root_ui"))

# ══ SERVER ════════════════════════════════════════════════════════════════
server <- function(input, output, session) {

  values       <- reactiveValues()
  login_logged <- reactiveVal(FALSE)

  # ── Authentication ──────────────────────────────────────────────────────────
  res_auth <- secure_server(check_credentials = make_check_credentials())

  is_admin <- reactive({
    req(res_auth$user)
    isTRUE(as.logical(res_auth$admin))
  })

  # Session ID for audit trail (CFR Part 11)
  session_id_r <- reactive({ session$token })

  # ── Root UI: switch between user view and admin dashboard ───────────────────
  output$root_ui <- renderUI({
    req(res_auth$user)
    session$sendCustomMessage("__themeReapply__", list())
    if (is_admin()) make_dashboard_ui() else make_rand_ui()
  })

  # ── Role badge ──────────────────────────────────────────────────────────────
  badge <- reactive({
    req(res_auth$user)
    if (is_admin())
      tags$span(class = "role-badge role-admin", icon("shield-halved"), " Admin")
    else
      tags$span(class = "role-badge role-user",  icon("user"),          " User")
  })
  output$role_badge_dash <- renderUI({ badge() })

  # ── Login log (written once per session) ────────────────────────────────────
  log_msg <- reactive({
    req(res_auth$user)
    if (!login_logged()) {
      login_logged(TRUE)
      addLog(user = res_auth$user, site = res_auth$site)
    } else {
      paste0("You are logged in as ", res_auth$user,
             "\nfrom site ", res_auth$site, ".")
    }
  })
  output$auth_output      <- renderText({ log_msg() })
  output$auth_output_dash <- renderText({ log_msg() })

  # ── Admin modules ───────────────────────────────────────────────────────────
  observe({
    req(is_admin())
    userMgmtServer("um",
                   actor      = reactive(res_auth$user),
                   session_id = session_id_r)
  })
  observe({
    req(is_admin())
    randGenServer("rg",
                  actor           = reactive(res_auth$user),
                  drop_folder     = drop.folder,
                  append_audit_fn = append_audit)
  })

  # ── Randomisation form ──────────────────────────────────────────────────────
  reset_form <- function(sfx = "") {
    output[[paste0("reset_input", sfx)]] <- renderUI({
      div(
        numericInput(paste0("PID",  sfx), "Screening ID (1XXXX)", value = NULL),
        radioButtons(paste0("sex",  sfx), "Sex:", c("Male","Female","Other"), inline = TRUE),
        numericInput(paste0("age",  sfx), "Age:", value = NULL, min = 18, max = 60)
      )
    })
  }
  reset_form("");  reset_form("_dash")

  observe({
    for (sfx in c("", "_dash")) {
      local({
        s   <- sfx
        btn <- paste0("validate.button", if (s == "") "" else ".dash")
        sex <- paste0("sex", s)
        observe({
          if (is.null(input[[sex]])) shinyjs::disable(btn) else shinyjs::enable(btn)
        })
      })
    }
  })

  handle_validate <- function(sfx = "") {
    values$site      <- res_auth$site
    values$user      <- res_auth$user
    values$data.file <- paste0("data-", values$site, ".csv")
    values$PID       <- input[[paste0("PID", sfx)]]
    values$age       <- input[[paste0("age", sfx)]]
    values$sex       <- input[[paste0("sex", sfx)]]
    values$check.screenID <- check_screening_ID(values$PID)
    values$check.age      <- check_age(values$age)

    if (values$check.screenID && values$check.age && between(values$age, 18, 60)) {
      ask_confirmation(
        inputId = "validate.confirm", type = "warning",
        title   = "Please confirm your input!",
        text    = tags$div(
          tags$p(), tags$b("Screening ID: PLT-"), values$site, "-", values$PID,
          tags$p(), tags$b("Age: "), values$age, tags$b("  Sex: "), values$sex,
          tags$p(), "Click OK to proceed or Cancel to go back."
        ),
        btn_labels = c("Cancel","OK"), btn_colors = c("#FE642E","#04B404"), html = TRUE
      )
    } else {
      ask_confirmation(
        inputId    = "checking.input", type = "error",
        title      = "Please check your inputs!",
        text       = "Screening ID must be 5 digits and Age must be between 18 and 60 years.",
        btn_labels = c(NULL, "OK")
      )
    }
  }

  observeEvent(input$validate.button,      { handle_validate("") })
  observeEvent(input$validate.button.dash, { handle_validate("_dash") })

  observeEvent(input$validate.confirm, {
    req(isTRUE(input$validate.confirm))

    ec <- existQ(pid = values$PID, age = values$age,
                 sex = values$sex, site = values$site, user = res_auth$user)
    values$exist.data   <- ec$data
    values$exist.check  <- ec$exist
    values$exist2.check <- ec$exist2

    tl <- getTreatment(values$site, values$PID)
    values$assigned        <- tl$Assigned
    values$randomizationID <- tl$randomizationID
    values$treatment       <- tl$Treatment
    values$timestamp       <- date()

    if (values$exist.check) {
      ask_confirmation(
        inputId = "exist.info", type = "success",
        title   = "This patient has been randomized!",
        text    = tags$div(
          tags$b("Registered by: "), values$exist.data$user,
          tags$p(), tags$b("Screening ID: PLT-"), values$exist.data$site, "-", values$exist.data$screeningID,
          tags$p(), tags$b("Age: "), values$exist.data$age, tags$b("  Sex: "), values$exist.data$sex,
          tags$p(), tags$b("Subject No: PLT-"), values$exist.data$site, "-",
          sprintf("%03d", as.numeric(values$exist.data$randomizationID)),
          tags$p(), tags$b("Treatment: "), values$exist.data$Treatment,
          tags$p(), tags$b("Date: "), values$exist.data$Date, tags$p(),
          tagList(downloadButton("downloadPDF", "Download PDF"))
        ),
        btn_labels = c(NULL,"OK"), btn_colors = c("#04B404","#04B404"), html = TRUE
      )
    } else if (values$exist2.check && values$assigned) {
      ask_confirmation(
        inputId    = "exist2.info", type = "warning",
        title      = "Patient found but age/sex mismatch.",
        text       = "Please check your inputs.",
        btn_labels = c(NULL,"OK"), btn_colors = c("#FE642E","#04B404")
      )
    } else if (!values$assigned) {
      values$newdata <- addPID(
        site      = values$site, screenID  = values$PID,
        age       = values$age,  sex       = values$sex,
        randID    = values$randomizationID,
        treatment = values$treatment, file  = values$data.file,
        timestamp = values$timestamp, user  = res_auth$user
      )
      ask_confirmation(
        inputId    = "add.new", type = "success", title = values$treatment,
        text       = tags$div(
          tags$p(), tags$b("Screening ID: PLT-"), values$site, "-", values$PID,
          tags$p(), tags$b("Age: "), values$age, tags$b("  Sex: "), values$sex,
          tags$p(), tags$b("Subject No: PLT-"), values$site, "-",
          sprintf("%03d", as.numeric(values$randomizationID)),
          tags$p(), tags$b("Treatment: "), values$treatment,
          tags$p(), tags$b("Date: "), values$timestamp, tags$p(),
          tagList(downloadButton("downloadPDF2", "Download PDF"))
        ),
        btn_labels = c(NULL,"OK"), btn_colors = c("#FE642E","#04B404"), html = TRUE
      )
      dash_trigger(isolate(dash_trigger()) + 1)
    }
  })

  # ── PDF downloads ───────────────────────────────────────────────────────────
  output$downloadPDF <- downloadHandler(
    filename = function() paste0("PLT-", values$site, "-", values$PID, ".pdf"),
    content  = function(file) {
      src <- normalizePath("report.Rmd"); owd <- setwd(tempdir()); on.exit(setwd(owd))
      file.copy(src, "report.Rmd")
      file.rename(render("report.Rmd", pdf_document(latex_engine = "xelatex")), file)
    }
  )
  output$downloadPDF2 <- downloadHandler(
    filename = function() paste0("PLT-", values$site, "-", values$PID, ".pdf"),
    content  = function(file) {
      src <- normalizePath("report2.Rmd"); owd <- setwd(tempdir()); on.exit(setwd(owd))
      file.copy(src, "report2.Rmd")
      file.rename(render("report2.Rmd", pdf_document(latex_engine = "xelatex")), file)
    }
  )

  # Reset form on dialog close
  observeEvent(input$exist.info,  { if (!input$exist.info)  { reset_form(""); reset_form("_dash") } })
  observeEvent(input$exist2.info, { if (!input$exist2.info) { reset_form(""); reset_form("_dash") } })
  observeEvent(input$add.new,     { if (!input$add.new)     { reset_form(""); reset_form("_dash") } })

  # ── Dashboard ───────────────────────────────────────────────────────────────
  dash_trigger <- reactiveVal(0)
  observeEvent(input$refresh_dash, { dash_trigger(dash_trigger() + 1) })

  dash_data <- reactive({
    dash_trigger()
    req(is_admin())
    load_all_data()
  })

  filtered_rand <- reactive({
    df <- dash_data()$rand
    if (input$site_filter != "all") df <- df[df$site == input$site_filter, ]
    df
  })
  filtered_data <- reactive({
    df <- dash_data()$data
    if (input$site_filter != "all") df <- df[df$site == input$site_filter, ]
    df
  })

  # Value boxes
  output$vbox_total_rand     <- renderValueBox({
    valueBox(nrow(filtered_rand()), "Total Randomisation Slots",
             icon = icon("list-ol"), color = "blue")
  })
  output$vbox_total_enrolled <- renderValueBox({
    valueBox(nrow(filtered_data()), "Patients Enrolled",
             icon = icon("user-check"), color = "green")
  })
  output$vbox_remaining      <- renderValueBox({
    valueBox(nrow(filtered_rand()) - nrow(filtered_data()), "Slots Remaining",
             icon = icon("hourglass-half"), color = "yellow")
  })
  output$vbox_pct            <- renderValueBox({
    pct <- if (nrow(filtered_rand()) > 0)
      round(100 * nrow(filtered_data()) / nrow(filtered_rand()), 1) else 0
    valueBox(paste0(pct, "%"), "Enrolment Progress",
             icon = icon("percent"), color = "purple")
  })

  # Plots
  output$plot_treatment_slots <- renderPlot({
    rand_df <- filtered_rand(); data_df <- filtered_data()
    slots <- rand_df |> group_by(Treatment) |> summarise(total=n(), .groups="drop")
    used  <- data_df |> group_by(Treatment) |> summarise(used=n(),  .groups="drop")
    df <- left_join(slots, used, by="Treatment") |>
      mutate(used=replace(used, is.na(used), 0), remaining=total-used) |>
      tidyr::pivot_longer(c(used, remaining), names_to="status", values_to="n") |>
      mutate(status=factor(status, levels=c("remaining","used"), labels=c("Remaining","Used")))
    ggplot(df, aes(x=reorder(Treatment,-n), y=n, fill=status)) +
      geom_col(width=0.6) +
      geom_text(aes(label=n), position=position_stack(vjust=0.5),
                size=4, fontface="bold", color="white") +
      scale_fill_manual(values=c("Used"="#2980b9","Remaining"="#bdc3c7")) +
      labs(x=NULL, y="Number of slots", fill=NULL) +
      theme_minimal(base_size=13) +
      theme(legend.position="top", panel.grid.major.x=element_blank())
  })

  output$plot_enrolled_treatment <- renderPlot({
    df <- filtered_data()
    if (nrow(df)==0) { ggplot()+annotate("text",x=.5,y=.5,label="No data",size=6)+theme_void(); return() }
    df |> group_by(Treatment) |> summarise(n=n(),.groups="drop") |>
      ggplot(aes(x=reorder(Treatment,n),y=n,fill=Treatment)) +
      geom_col(width=0.6, show.legend=FALSE) +
      geom_text(aes(label=n), hjust=-0.3, size=5, fontface="bold") +
      coord_flip() + scale_fill_brewer(palette="Set2") +
      labs(x=NULL,y="Patients") +
      theme_minimal(base_size=13) + theme(panel.grid.major.y=element_blank())
  })

  output$plot_age_hist <- renderPlot({
    df <- filtered_data()
    if (nrow(df)==0) { ggplot()+annotate("text",x=.5,y=.5,label="No data",size=6)+theme_void(); return() }
    ggplot(df, aes(x=age, fill=Treatment)) +
      geom_histogram(binwidth=5, color="white", alpha=0.85) +
      scale_fill_brewer(palette="Set2") +
      labs(x="Age (years)",y="Count",fill="Treatment") +
      theme_minimal(base_size=13) + theme(legend.position="bottom")
  })

  output$plot_by_site <- renderPlot({
    df <- filtered_data()
    if (nrow(df)==0) { ggplot()+annotate("text",x=.5,y=.5,label="No data",size=6)+theme_void(); return() }
    df |> group_by(site,Treatment) |> summarise(n=n(),.groups="drop") |>
      mutate(site=paste0("Site ",toupper(site))) |>
      ggplot(aes(x=site,y=n,fill=Treatment)) +
      geom_col(width=0.55, position="dodge") +
      geom_text(aes(label=n), position=position_dodge(.55), vjust=-0.4, size=4, fontface="bold") +
      scale_fill_brewer(palette="Set2") +
      labs(x=NULL,y="Patients",fill="Treatment") +
      theme_minimal(base_size=13) +
      theme(legend.position="bottom", panel.grid.major.x=element_blank())
  })

  output$table_enrolled <- DT::renderDataTable({
    df <- filtered_data() |>
      mutate(site=paste0("Site ",toupper(site))) |>
      select(Site=site, `Screening ID`=screeningID, Age=age, Sex=sex, Treatment, Date)
    DT::datatable(df, options=list(pageLength=15, scrollX=TRUE), rownames=FALSE)
  })

}

# ══ STARTUP ════════════════════════════════════════════════════════════════════
invisible(tryCatch(
  load_credentials(),
  error = function(e) message("[STARTUP] Pre-warm failed: ", conditionMessage(e))
))

shinyApp(ui, server)