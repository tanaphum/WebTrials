# ============================================================
# R/slot.R
# Pure slot-assignment logic, extracted from getTreatment() so it
# can be unit-tested and reasoned about in isolation.
#
# next_slot(rand_df, enrolled_df):
#   rand_df     : the rand-*.csv list (cols: site, Randomization, Treatment)
#   enrolled_df : the data-*.csv enrolment table (one row per enrolled)
#   -> list(assigned, randomizationID, treatment)
#      assigned = FALSE when slots are exhausted (no NA treatment leaks out)
#
# can_overwrite(enrolled_df):
#   TRUE only when no patient has been enrolled for the site yet.
# ============================================================

next_slot <- function(rand_df, enrolled_df) {
  n_rand <- if (is.null(rand_df))     0L else nrow(rand_df)
  npid   <- if (is.null(enrolled_df)) 0L else nrow(enrolled_df)

  if (npid + 1L <= n_rand) {
    row <- rand_df[npid + 1L, ]
    list(assigned        = TRUE,
         randomizationID = row$Randomization,
         treatment       = row$Treatment)
  } else {
    list(assigned = FALSE, randomizationID = NULL, treatment = NULL)
  }
}

can_overwrite <- function(enrolled_df) {
  is.null(enrolled_df) || nrow(enrolled_df) == 0L
}
