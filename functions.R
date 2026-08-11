data_extract <- function(Dataset) {
   file_list_ALL <- drop_dir(Dataset)$name
   data <- do.call(rbind,
                   lapply(paste0(Dataset, "/", file_list_ALL[grepl("data-", file_list_ALL)]) , drop_read_csv))
  
  data$Date <- gsub("  ", " ", data$Date)
  data$Rand_date <- paste(
    str_split_fixed(data$Date, " ", 5)[, 2],
    str_pad(str_split_fixed(data$Date, " ", 5)[, 3], 2, pad = "0"),
    str_split_fixed(data$Date, " ", 5)[, 5],
    sep = "-"
  )
  data$Rand_date <- as.Date(data$Rand_date, format = "%b-%d-%Y")
  data$floor_date <-
    floor_date(data$Rand_date, "weeks", week_start = 1)
  
  data <- data[!(is.na(data$Treatment) & is.na(data$user)), ]
  data$count <- 1
  
  today <- Sys.Date()
  data$diff_date <-  today - data$Rand_date
  data$date_gr <- "Past 7 days"
  data$date_gr[data$diff_date > 7] <- "Past 14 days"
  data$date_gr[data$diff_date > 14] <- "Past 28 days"
  data$date_gr[data$diff_date > 28] <- "Past 120 days"
  
  data$date_gr <- as.factor(data$date_gr)
  data$date_gr <-
    factor(data$date_gr,
           levels = c("Past 7 days", "Past 14 days",
                      "Past 28 days", "Past 120 days"))
  data$Treatment <- as.factor(data$Treatment)
  Trts <- levels(data$Treatment)
  data$Treatment <-
    factor(data$Treatment, levels = c(Trts[Trts != "No study drug"], "No study drug"))
  
  data$site[data$site == "TH1"] <- "TH01"
  data$site[data$site == "BR3"] <- "BR03"
  
  data$site[data$site == "TH01"] <- "Thailand"
  data$site[data$site == "BR03"] <- "Brazil"
  data$site[data$site == "PK01"] <- "Pakistan"
  data$site[data$site == "LA08"] <- "Laos"
  
  data$study <- Dataset
  
  return(data)
}
######################################################################################################
read_last_n_rows <- function(path, row_num){
  data <- drop_read_csv(path)
  last_20_rows <- tail(data, row_num)
  return(last_20_rows)
}



data_extract_rand <- function(Dataset) {
  file_list_ALL <- drop_dir(Dataset)$name
  
  file_paths <- paste0(Dataset, "/", file_list_ALL[grepl("rand-", file_list_ALL)])
  
  data <- do.call(rbind, lapply(file_paths, read_last_n_rows, row_num = 20))
  
  data <- data[!data$site %in% c("TH58", "TH57"),]
  
  data$site[data$site %in% c("TH1", "TH01")] <- "Thailand"
  data$site[data$site %in% c("BR3", "BR03")] <- "Brazil"
  data$site[data$site %in% c("LA08")] <- "Laos"
  data$site[data$site %in% c("PK01")] <- "Pakistan"
  
  tab <- table(data$site, data$Treatment)
  tab[tab>0] <- 1
  tab <- as.data.frame(tab)
  colnames(tab) <- c("Site", "Trt", "Active")
  
  return(tab[tab$Active == 1,])
  

}
######################################################################################################
plot_summary_by_sites <- function(data, active_dat, Site){
  Lab <- Site
  
  if(!Site %in% c("Thailand", "Brazil", "Pakistan", "Laos")){Site <-  c("Thailand", "Brazil", "Pakistan", "Laos"); Lab <- "All sites"}
  
  counts <- data %>% 
    filter(site %in% Site) %>%
    group_by(Treatment, date_gr)%>%
    summarise(count=n()) %>%
    as.data.frame()
  
  
  counts$Active <- "Inactive"
  counts <- complete(counts, Treatment, date_gr, fill = list(count = 0)) %>% as.data.frame()
  counts$Active[counts$Treatment %in% unique(active_dat$Trt[active_dat$Site %in% Site])] <- "Active"
  
  
  counts <- counts %>% 
    group_by(Treatment) %>% #by group
    fill(Active) %>% #default direction down
    fill(Active, .direction = "up") %>%
    as.data.frame()
  
  counts$Active[is.na(counts$Active)] <- "Inactive"
  
  Active_list <- unique(counts[,c("Treatment", "Active")])
  
  Active_list$Treatment <- factor(Active_list$Treatment, levels = levels(data$Treatment))
  Active_list <- as.data.frame(tidyr::complete(Active_list, Treatment))
  Active_list$Active[is.na(Active_list$Active)] <- "Inactive"
  Active_list <- Active_list[order(Active_list$Active),]
  
  levls_active <- as.character(Active_list$Treatment)
  
  counts$Treatment <- factor(counts$Treatment, levels = rev(c( "No study drug", levls_active[!levls_active == "No study drug"])))
  
  levls <- levels(counts$Treatment)
  
  levls[levls == "Nirmatrelvir + Ritonavir + Molnupiravir"] <- "Paxlovid + Molnupiravir"
  levls[levls == "Nirmatrelvir + Ritonavir"] <- "Paxlovid"
  
  levels(counts$Treatment) <- levls

  counts <- as.data.frame(tidyr::complete(counts, Treatment))
  counts <- complete(counts, Treatment, date_gr, fill = list(count = 0)) %>% as.data.frame()
  
  if(any(is.na(counts$date_gr))) {counts <- counts[-which(is.na(counts$date_gr)),]}
  
  counts_all <- aggregate(list("count"  = counts$count), by = list("Treatment" = counts$Treatment, "Active" = counts$Active), sum) 
  counts_all <- as.data.frame(tidyr::complete(counts_all, Treatment))
  counts_all$Active[is.na(counts_all$Active)] <- "Inactive"
  counts_all$count[is.na(counts_all$count)] <- 0
  
  
  max <- max(counts_all$count)
  scales_y <- scale_y_continuous(limits = c(0, 1.2 * max))
  counts_all$col <- "black"
  counts_all$col[counts_all$Active == "Active"] <- "#BE3144"
  
  counts_all$face <- "plain"
  counts_all$face[counts_all$Active == "Active"] <- "bold"
  
  active_col <- (counts_all$col)
  active_face <- (counts_all$face)

  G <- ggplot(counts, aes(x = Treatment, y = count, fill = date_gr)) +
    geom_text(data = counts_all, aes(label = count, fill = NULL, y = count), hjust = -0.5, size = 5) +
    geom_hline(yintercept = 0, linetype = "dashed") +
    geom_bar(stat="identity", col = "#352F44", linewidth = 0.1, alpha = 0.85) +
   #facet_wrap(.~site, scales = "free") +
    coord_flip() +
    theme_bw() +
    scale_fill_manual(values = c("#A03C78", "#ED8E7C", "#CDF3A2", "#93D9A3"), name = "") +
    guides(fill = guide_legend(nrow = 2, byrow = T)) +
    theme(axis.title = element_text(size = 15, face = "bold"),
          strip.text = element_text(size = 15, face = "bold"),
          axis.text.y = ggtext::element_markdown(size = 12, color = active_col, face = active_face),
          axis.text.x = element_text(size = 12),
          legend.text=element_text(size=10),
          plot.title = element_text(size = 15, face = "bold"),
         # plot.margin = unit(c(-0.5,0,0,0),"cm") , 
         legend.position='bottom', 
         legend.justification='left',
         legend.direction='horizontal') +
    ylab("Recruitments") +
    xlab("")  +
    facetted_pos_scales(y = scales_y) +
    ggtitle(Lab)
  
  G
  
  outputs <- list("counts" = counts,
                  "counts_all" = counts_all,
                  "graph" = G)
  
  return(outputs)
  
  
}
######################################################################################################
hover_barplot_text <- function(table, y, country, active_dat){
  
  summary <- plot_summary_by_sites(table,active_dat, country)
  total_randomisation <- sum(summary$counts$count)
  
  if (is.null(y)) {
    return(
      HTML("Total randomisation: <code>", total_randomisation, " </code>",
           "<br><br> Move the cursor over barchart for more details.")
    )
  }
  
  else {
    lvls <- levels(plot_summary_by_sites(table, active_dat, country)$counts$Treatment)
    name <- lvls[round(y)]
    
    trt_counts <- sum(summary$counts_all$count[summary$counts_all$Treatment == name])
    day_7 <- summary$counts$count[summary$counts$Treatment == name & summary$counts$date_gr == "Past 7 days"]
    day_14 <- summary$counts$count[summary$counts$Treatment == name & summary$counts$date_gr == "Past 14 days"]
    day_28 <- summary$counts$count[summary$counts$Treatment == name & summary$counts$date_gr == "Past 28 days"]
    day_120 <- summary$counts$count[summary$counts$Treatment == name & summary$counts$date_gr == "Past 120 days"]
    
    return(
    HTML("Total ", "<code>", name, "</code> for ", country, "<code>:", trt_counts, "</code><br>",
         "Past 7 days: <code>", day_7, "</code>", "     Past 14 days: <code>", day_14, "</code><br>",
         "Past 28 days: <code>", day_28, "</code>", "     Past 120 days: <code>", day_120, "</code>")
    )
  }
}

######################################################################################################
plot_timeline <- function(data, active_dat, Site){
  Lab <- Site
  
  if(!Site %in% c("Thailand", "Brazil", "Pakistan", "Laos")){Site <-  c("Thailand", "Brazil", "Pakistan", "Laos"); Lab <- "All sites"}
  
  data <- data %>% 
    filter(site %in% Site) %>%   
    as.data.frame()
  
  #counts <- complete(counts, Treatment, date_gr, fill = list(count = 0)) %>% as.data.frame()
  
  
  active_dat <- active_dat[active_dat$Site %in% Site,]
  
  data$Rand_date <- as.Date(data$Rand_date)
  
  today <- Sys.Date()
  if(data$study[1] == "PLATCOV"){ starting_date <- as.Date("2021-9-01"); start_year <- as.Date("2022-01-01")} else { 
                               starting_date <- as.Date("2023-01-01"); start_year <- as.Date("2023-01-01")}
  
  
  data$Active <- "Inactive"
  data <- complete(data, Treatment, fill = list(count = 0)) %>% as.data.frame()
  data$Active[data$Treatment %in% unique(active_dat$Trt)] <- "Active"
  
  Active_list <- unique(data[,c("Treatment", "Active")])
  Active_list$Active[is.na(Active_list$Active)] <- "Inactive"
  
  
  Active_list$Treatment <- factor(Active_list$Treatment, levels = levels(data$Treatment))
  Active_list <- as.data.frame(tidyr::complete(Active_list, Treatment))
  Active_list$Active[is.na(Active_list$Active)] <- "Inactive"
  Active_list <- Active_list[order(Active_list$Active),]
  
  levls_active <- as.character(Active_list$Treatment)
  
  data$Treatment <- factor(data$Treatment, levels = rev(c( "No study drug", levls_active[!levls_active == "No study drug"])))
  
  levls <- levels(data$Treatment)
  
  levls[levls == "Nirmatrelvir + Ritonavir + Molnupiravir"] <- "Paxlovid + Molnupiravir"
  levls[levls == "Nirmatrelvir + Ritonavir"] <- "Paxlovid"
  
  levels(data$Treatment) <- levls
  
  data$col <- "black"
  data$col[data$Active == "Active"] <- "#BE3144"
  
  data$face <- "plain"
  data$face[data$Active == "Active"] <- "bold"
  data$Active[is.na(data$Active)] <- "Inactive"
  
  
  active_col <- (data$col)
  active_face <- (data$face)
  
  date_summary <- data %>% 
    group_by(Treatment) %>% 
    summarize(min = min(Rand_date),
              max = max(Rand_date)) %>%
    as.data.frame()
  
  
  G <- ggplot(data = data, aes(x=Rand_date, y = Treatment, col = Active)) +
    geom_point(size = 3.5, alpha = 0.5) +
    theme_bw() +
    xlab("") +
    ylab("") +
    #facet_grid(Active ~ ., scales = "free_y") +
    geom_vline(xintercept = seq.Date(start_year, today, "12 months"),
               col = "red", linetype = "dashed") +
    scale_x_date(date_labels =  "%b %y", breaks = seq.Date(starting_date, today, "4 months"),
                 limits = c(starting_date, today))+
    theme(axis.title = element_text(size = 15, face = "bold"),
          strip.text = element_text(size = 15, face = "bold"),
          axis.text = ggtext::element_markdown(size = 12),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1),
          legend.text=element_text(size=10),
          plot.title = element_text(size = 15, face = "bold"),
          legend.position='bottom') +
    ggtitle(Lab) +
    scale_y_discrete(drop = F) +
    scale_color_manual(values = c("#BE3144", "black"), name = "")
  

  G
 
  
  outputs <- list("date_summary" = date_summary,
                  "graph" = G)

}
######################################################################################################
hover_timeline_text <- function(table, y, country, active_dat){
  
  summary <- plot_timeline(table,active_dat, country)
  
  if (is.null(y)) {
    return(
      HTML("<br>Move the cursor over the plot for more details.<br>")
    )
  }
  
  else {
    lvls <- levels(summary$date_summary$Treatment)
    name <- lvls[round(y)]
    
    
    date_min <- as.character(summary$date_summary$min[summary$date_summary$Treatment == name])
    date_max <- as.character(summary$date_summary$max[summary$date_summary$Treatment == name])
    
    return(
      HTML("Randomisation date of ", "<code>", name, "</code> for ", country, "<br>",
           "Start date: <code>", date_min, "</code>", "     Latest date: <code>", date_max, "</code>")
    )
  }
}
######################################################################################################
plot_cumsum <- function(data, active_dat, Site){
  Lab <- Site
  
  if(!Site %in% c("Thailand", "Brazil", "Pakistan", "Laos")){Site <-  c("Thailand", "Brazil", "Pakistan", "Laos"); Lab <- "All sites"}
  
  today <- Sys.Date()
  if(data$study[1] == "PLATCOV"){ starting_date <- as.Date("2021-9-01"); start_year <- as.Date("2022-01-01")} else { 
    starting_date <- as.Date("2023-01-01"); start_year <- as.Date("2023-01-01")}
  
  
  data <- data %>% 
    filter(site %in% Site) %>%   
    as.data.frame()
  
  
  data <- data[order(data$Rand_date),]
  data$count <- 1
  
  
  data2 <- aggregate(list("count" =data$count), by = list("Rand_date" = data$Rand_date), FUN = sum)
  data2$cumsum <- cumsum(data2$count)
  data2 <- rbind(data.frame("Rand_date" = min(data2$Rand_date) -1, "count" = 0, "cumsum" = 0 ),
                 data2)
  
  G <- ggplot(data2, aes(x = Rand_date, y = cumsum(count))) +
    geom_line(linewidth = 1.25) +
    theme_bw() +
    xlab("") +
    ylab("Cumulative recruitment") +
    geom_vline(xintercept = seq.Date(start_year, today, "12 months"),
               col = "red", linetype = "dashed") +
    scale_x_date(date_labels =  "%b %y", breaks = seq.Date(starting_date, today, "4 months"),
                 limits = c(starting_date, today))+
    geom_hline(yintercept = 0, linetype = "dashed") +
    theme(axis.title = element_text(size = 15, face = "bold"),
          strip.text = element_text(size = 15, face = "bold"),
          axis.text = ggtext::element_markdown(size = 12),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1),
          legend.text=element_text(size=10),
          plot.title = element_text(size = 15, face = "bold"),
          legend.position='bottom') +
    ggtitle(Lab) 
  
  outputs <- list("graph" = G)
  
  
}
######################################################################################################

plot_recruitment_bar <- function(data, active_dat, Site){
  Lab <- Site
  
  if(!Site %in% c("Thailand", "Brazil", "Pakistan", "Laos")){Site <-  c("Thailand", "Brazil", "Pakistan", "Laos"); Lab <- "All sites"}
  
  today <- Sys.Date()
  if(data$study[1] == "PLATCOV"){ starting_date <- as.Date("2021-9-01"); start_year <- as.Date("2022-01-01")} else { 
    starting_date <- as.Date("2023-01-01"); start_year <- as.Date("2024-01-01")}
  
  
  data <- data %>% 
    filter(site %in% Site) %>%   
    as.data.frame()
  
  
  data <- data[order(data$Rand_date),]
  data$count <- 1
  
  
  data$month_year <- data$Rand_date
  day(data$month_year) <- 1
  
  data2 <- aggregate(list("count" =data$count), by = list("month_year" = data$month_year ), FUN = sum)
  
  
  
  G <- ggplot(data = data) + 
    geom_bar(aes(x = month_year), fill = "#3559E0") + 
    scale_x_date(date_breaks = "1 month", 
                 labels = date_format("%b-%y")) +
    theme_bw() +
    xlab("") +
    ylab("Recruitment counts")  +
    theme(axis.text.x = element_text(angle = 90, vjust = .5)) + 
    geom_vline(xintercept = seq.Date(start_year, today, "12 months"),
               col = "red", linetype = "dashed") +
    geom_hline(yintercept = 0, linetype = "dashed") +
    geom_text(data = data2, aes(x = month_year,label = count, fill = NULL, y = count), vjust = -1, size = 3) +
    ylim(0, 140) +
    theme(axis.title = element_text(size = 15, face = "bold"),
          strip.text = element_text(size = 15, face = "bold"),
          axis.text = ggtext::element_markdown(size = 12),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1),
          legend.text=element_text(size=10),
          plot.title = element_text(size = 15, face = "bold"),
          legend.position='bottom') +
    ggtitle("Number of recruitments by month") 
  
  outputs <- list("graph" = G)
  
}


