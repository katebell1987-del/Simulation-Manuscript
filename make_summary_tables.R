#### Script to make summary tables of Beta estimates and 95% CI ####

# Thu May 14 16:17:53 2026 ------------------------------

# load libraries
library(dplyr)
library(knitr)
library(kableExtra)
library(tibble)

# set working directory
setwd("~/Dropbox/UNR_Research/Simulation_Model/netlogo_katemod/version2/updated_weather_24/March25/")

################################################################## COUNT DATA MIN EFFECT  ##########################################################################

# read in True betas weather strength and get mean and sd detection = 1
experiment<-"update2"
true_beta_files <- list.files(pattern = paste0("^TPC[0-9]_",experiment,"_[1-9]_detectionprob_1_modelsummary_\\.csv"), full.names = TRUE)
true_betas <- lapply(true_beta_files, read.csv)

# function to convert update index to min_effect
filename_to_mineffect <- function(filename) {
  # extract the update number (e.g., "_1_")
  idx <- as.numeric(sub(".*_(\\d)_detectionprob.*", "\\1", basename(filename)))
  # map 1:7 to 0.2, 0.3, ..., 0.8
  0.1 * idx + 0.1
}

true_beta_summary <- lapply(true_beta_files, function(f) {
  df <- read.csv(f)
  data.frame(
    mean_beta  = mean(df[, 12], na.rm = TRUE),
    sd_beta    = sd(df[, 12], na.rm = TRUE),
    TPC        = sub("TPC([0-9]+).*", "\\1", basename(f)),
    min_effect = filename_to_mineffect(f)
  )
})

true_beta_df <- do.call(rbind, true_beta_summary)
print(head(true_beta_df))


# Read in experiment files weather strength count data detection 0.1
experiment<-"update2"
files <- list.files(pattern = paste0("^TPC[1-9]_",experiment,"_[1-9]_modelsummary_.csv"), full.names = TRUE)
dat <- lapply(files, read.csv)
scenario <- vector("list", length = 28)

# set up df for plotting scatter plot
shape_map <- c("Daily DP" = 21, "Daily Count" = 21,
               "Biweekly DP" = 22, "Biweekly Count" = 22,
               "Monthly DP" = 23, "Monthly Count" = 23,
               "Annual DP" = 24, "Annual Count" = 24)

# Loop through each scenario
for (j in 1:28) {
  # Combine relevant columns from the data
  scenario[[j]] <- data.frame(
    Beta = c(dat[[j]][, 3], dat[[j]][, 11], dat[[j]][, 5], dat[[j]][, 13], dat[[j]][, 7], dat[[j]][, 15], dat[[j]][, 9], dat[[j]][, 17]),
    Survey = rep(c("Daily DP", "Daily Count","Biweekly DP", "Biweekly Count", "Monthly DP", "Monthly Count", "Annual DP", "Annual Count"),each=nrow(dat[[j]])),
    exp = rep(j, times = nrow(dat[[j]])),
    Freq = rep(c("Daily", "Daily","Biweekly", "Biweekly", "Monthly", "Monthly", "Annual", "Annual"),each=nrow(dat[[j]])),
    Metric = rep(c("Temporal Occupancy", "Count","Temporal Occupancy", "Count", "Temporal Occupancy", "Count", "Temporal Occupancy", "Count"),each=nrow(dat[[j]]))
  )
  scenario[[j]]$pch <- scenario[[j]]$pch <- shape_map[scenario[[j]]$Survey]
}

scenario_plot <- do.call(rbind, scenario)
scenario_plot$Survey <- factor(scenario_plot$Survey, 
                               levels = c("Daily DP","Daily Count", "Biweekly DP", "Biweekly Count", "Monthly DP", "Monthly Count", "Annual DP", "Annual Count"))
scenario_plot$Freq<-factor(scenario_plot$Freq,
                           levels = c("Daily","Biweekly","Monthly","Annual"))
scenario_plot$TPC<-factor(c(rep(1,1680),rep(2,1680),rep(3,1680),rep(4,1680)))
min_effect<-c(rep(0.2,240),rep(0.3,240),rep(0.4,240),rep(0.5,240),rep(0.6,240),rep(0.7,240),rep(0.8,240)) # reps * survey type
scenario_plot$min_effect<-rep(min_effect,4)


# Summarize beta estimates by scenario
summary_stats <- scenario_plot %>%
  filter(Metric == "Count") %>%
  group_by(Freq, Metric, TPC, Survey, min_effect) %>%
  summarise(
    mean_beta = mean(Beta, na.rm = TRUE),
    sd_beta = sd(Beta, na.rm = TRUE),
    lower = quantile(Beta, 0.025, na.rm = TRUE),
    upper = quantile(Beta, 0.975, na.rm = TRUE),
    .groups = "drop"
  )


summary_stats$min_effect <- round(summary_stats$min_effect, 8)
true_beta_df$min_effect <- round(true_beta_df$min_effect, 8)
# Merge with your summary statistics
summary_stats <- summary_stats %>%
  left_join(true_beta_df, by = c("TPC", "min_effect"))


# You now have access to `mean_beta.y` as the "true" value
# Rename to keep clear
names(summary_stats)[names(summary_stats) == "mean_beta.y"] <- "reference_beta"
names(summary_stats)[names(summary_stats) == "mean_beta.x"] <- "mean_beta"
names(summary_stats)[names(summary_stats) == "sd_beta.x"] <- "sd_beta"

# Create formatted table
latex_table <- summary_stats %>%
  select(TPC, min_effect, Freq,
         mean_beta, sd_beta,
         lower, upper,
         reference_beta) %>%
  mutate(
    across(c(mean_beta, sd_beta, lower, upper, reference_beta),
           ~ round(.x, 3))
  ) %>%
  arrange(TPC, min_effect, Freq)

# Convert to LaTeX
tab<-kable(
  latex_table,
  format = "latex",
  booktabs = TRUE,
  linesep = c("", "", "", "\\midrule"),
  longtable = TRUE,
  caption = "Summary statistics of estimated beta values across survey frequencies and minimum effect sizes for count data. Observation probability during surveys was set to 0.1. Reference beta refers to our best estimate of beta which is daily surveys with observation probability of 1.",
  col.names = c(
    "TPC",
    "Min. Effect",
    "Frequency",
    "Mean $\\beta$",
    "SD",
    "2.5\\%",
    "97.5\\%",
    "Reference $\\beta$"
  ),
  escape = FALSE
) %>%
  kable_styling(
    latex_options = c("hold_position", "repeat_header"),
    font_size = 10
  )

# Add thicker separator after each TPC block
tab <- tab %>%
  row_spec(28, extra_latex_after = "\\midrule\\midrule") %>%
  row_spec(56, extra_latex_after = "\\midrule\\midrule") %>%
  row_spec(84, extra_latex_after = "\\midrule\\midrule")

tab

################################################################## TO DATA MIN EFFECT  ##########################################################################

# read in True betas weather strength and get mean and sd
experiment<-"update2"
true_beta_files <- list.files(pattern = paste0("^TPC[0-9]_",experiment,"_[0-9]_detectionprob_0.1_modelsummary_\\.csv"), full.names = TRUE)
true_betas<-lapply(true_beta_files, read.csv)
# function to convert update index to min_effect
filename_to_mineffect <- function(filename) {
  # extract the update number (e.g., "_1_")
  idx <- as.numeric(sub(".*_(\\d)_detectionprob.*", "\\1", basename(filename)))
  # map 1:7 to 0.2, 0.3, ..., 0.8
  0.1 * idx + 0.1
}

true_beta_summary <- lapply(true_beta_files, function(f) {
  df <- read.csv(f)
  data.frame(
    mean_beta  = mean(df[, 4], na.rm = TRUE),
    sd_beta    = sd(df[, 4], na.rm = TRUE),
    TPC        = sub("TPC([0-9]+).*", "\\1", basename(f)),
    min_effect = filename_to_mineffect(f)
  )
})


true_beta_df <- do.call(rbind, true_beta_summary)
print(head(true_beta_df))

# Read in experiment files weather strength
experiment<-"update2"
files <- list.files(pattern = paste0("^TPC[1-9]_",experiment,"_[1-9]_modelsummary_.csv"), full.names = TRUE)
dat <- lapply(files, read.csv)
scenario <- vector("list", length = 28)

# set up df for plotting scatter plot
shape_map <- c("Daily DP" = 21, "Daily Count" = 21,
               "Biweekly DP" = 22, "Biweekly Count" = 22,
               "Monthly DP" = 23, "Monthly Count" = 23,
               "Annual DP" = 24, "Annual Count" = 24)

# Loop through each scenario
for (j in 1:28) {
  # Combine relevant columns from the data
  scenario[[j]] <- data.frame(
    Beta = c(dat[[j]][, 3], dat[[j]][, 11], dat[[j]][, 5], dat[[j]][, 13], dat[[j]][, 7], dat[[j]][, 15], dat[[j]][, 9], dat[[j]][, 17]),
    Survey = rep(c("Daily DP", "Daily Count","Biweekly DP", "Biweekly Count", "Monthly DP", "Monthly Count", "Annual DP", "Annual Count"),each=nrow(dat[[j]])),
    exp = rep(j, times = nrow(dat[[j]])),
    Freq = rep(c("Daily", "Daily","Biweekly", "Biweekly", "Monthly", "Monthly", "Annual", "Annual"),each=nrow(dat[[j]])),
    Metric = rep(c("Temporal Occupancy", "Count","Temporal Occupancy", "Count", "Temporal Occupancy", "Count", "Temporal Occupancy", "Count"),each=nrow(dat[[j]]))
  )
  scenario[[j]]$pch <- scenario[[j]]$pch <- shape_map[scenario[[j]]$Survey]
}

scenario_plot <- do.call(rbind, scenario)
scenario_plot$Survey <- factor(scenario_plot$Survey, 
                               levels = c("Daily DP","Daily Count", "Biweekly DP", "Biweekly Count", "Monthly DP", "Monthly Count", "Annual DP", "Annual Count"))

scenario_plot$Freq<-factor(scenario_plot$Freq,
                           levels = c("Daily","Biweekly","Monthly","Annual"))
scenario_plot$TPC<-factor(c(rep(1,1680),rep(2,1680),rep(3,1680),rep(4,1680)))
min_effect<-c(rep(0.2,240),rep(0.3,240),rep(0.4,240),rep(0.5,240),rep(0.6,240),rep(0.7,240),rep(0.8,240)) # reps * survey type
scenario_plot$min_effect<-rep(min_effect,4)


# Summarize beta estimates by scenario
summary_stats <- scenario_plot %>%
  filter(Metric == "Temporal Occupancy") %>%
  group_by(Freq, Metric, TPC, Survey, min_effect) %>%
  summarise(
    mean_beta = mean(Beta, na.rm = TRUE),
    sd_beta = sd(Beta, na.rm = TRUE),
    lower = quantile(Beta, 0.025, na.rm = TRUE),
    upper = quantile(Beta, 0.975, na.rm = TRUE),
    .groups = "drop"
  )

summary_stats$min_effect <- round(summary_stats$min_effect, 8)
true_beta_df$min_effect <- round(true_beta_df$min_effect, 8)

# Merge with your summary statistics
summary_stats <- left_join(summary_stats, true_beta_df, by = c("TPC","min_effect"))


# You now have access to `mean_beta.y` as the "true" value
# Rename to keep clear
names(summary_stats)[names(summary_stats) == "mean_beta.y"] <- "reference_beta"
names(summary_stats)[names(summary_stats) == "mean_beta.x"] <- "mean_beta"
names(summary_stats)[names(summary_stats) == "sd_beta.x"] <- "sd_beta"

# Create formatted table
latex_table <- summary_stats %>%
  select(TPC, min_effect, Freq,
         mean_beta, sd_beta,
         lower, upper,
         reference_beta) %>%
  mutate(
    across(c(mean_beta, sd_beta, lower, upper, reference_beta),
           ~ round(.x, 3))
  ) %>%
  arrange(TPC, min_effect, Freq)

# Convert to LaTeX
tab1<-kable(
  latex_table,
  format = "latex",
  booktabs = TRUE,
  linesep = c("", "", "", "\\midrule"),
  longtable = TRUE,
  caption = "Summary statistics of estimated beta values across survey frequencies and minimum effect sizes for temporal occupancy data. Observation probability during surveys was set to 0.1. Reference beta refers to our best estimate of beta which is daily surveys with observation probability of 0.1.",
  col.names = c(
    "TPC",
    "Min. Effect",
    "Frequency",
    "Mean $\\beta$",
    "SD",
    "2.5\\%",
    "97.5\\%",
    "Reference $\\beta$"
  ),
  escape = FALSE
) %>%
  kable_styling(
    latex_options = c("hold_position", "repeat_header"),
    font_size = 10
  )

# Add thicker separator after each TPC block
tab1 <- tab1 %>%
  row_spec(28, extra_latex_after = "\\midrule\\midrule") %>%
  row_spec(56, extra_latex_after = "\\midrule\\midrule") %>%
  row_spec(84, extra_latex_after = "\\midrule\\midrule")

tab1

################################################################## COUNT DATA EXP  ####################################################################
# read in True betas weather strength and get mean and sd
experiment<-"update2_1" # min survival 0.2 - strong weather effect, detection = 1 for count data
true_beta_files <- list.files(pattern = paste0("^TPC[0-9]_",experiment,"_detectionprob_1_modelsummary_\\.csv"), full.names = TRUE)
true_betas<-lapply(true_beta_files, read.csv)
true_beta_summary <- lapply(seq_along(true_betas), function(i) {
  df <- true_betas[[i]]
  data.frame(
    mean_beta = mean(df[, 12], na.rm = TRUE),
    sd_beta   = sd(df[, 12], na.rm = TRUE),
    TPC       = factor(i)
  )
})

true_beta_df <- do.call(rbind, true_beta_summary)
print(head(true_beta_df))

################################################################## COUNT DATA OBSERVATION PROB  ####################################################################
# List all relevant CSV files
experiment<-"update2_1"
files <- list.files(pattern = paste0("^TPC[1-9]_",experiment,"_detectionprob_0.[0-9]+_modelsummary_.csv"), full.names = TRUE)
files1 <- list.files(pattern = paste0("^TPC[1-9]_",experiment,"_detectionprob_1_modelsummary_.csv"), full.names = TRUE)
files <- c(files,files1)
files <- sort(files) # 0.01, 0.05, 0.1, 0.25, 0.5, 1 
# Load and read data from CSV files
dat <- lapply(files, read.csv)

# Initialize a list to hold scenarios
scenario <- vector("list", length = 24)

# assign pch 
shape_map <- c("Daily DP" = 21, "Daily Count" = 21,
               "Biweekly DP" = 22, "Biweekly Count" = 22,
               "Monthly DP" = 23, "Monthly Count" = 23,
               "Annual DP" = 24, "Annual Count" = 24)

# Loop through each scenario
for (j in 1:24) {
  # Combine relevant columns from the data
  scenario[[j]] <- data.frame(
    Beta = c(dat[[j]][, 4], dat[[j]][, 12], dat[[j]][, 6], dat[[j]][, 14], dat[[j]][, 8], dat[[j]][, 16], dat[[j]][, 10], dat[[j]][, 18]),
    Survey = rep(c("Daily DP", "Daily Count","Biweekly DP", "Biweekly Count", "Monthly DP", "Monthly Count", "Annual DP", "Annual Count"),each=nrow(dat[[j]])),
    exp = rep(j, times = nrow(dat[[j]])),
    Freq = rep(c("Daily", "Daily","Biweekly", "Biweekly", "Monthly", "Monthly", "Annual", "Annual"),each=nrow(dat[[j]])),
    Metric = rep(c("Temporal Occupancy", "Count","Temporal Occupancy", "Count", "Temporal Occupancy", "Count", "Temporal Occupancy", "Count"),each=nrow(dat[[j]]))
  )
  scenario[[j]]$pch <- scenario[[j]]$pch <- shape_map[scenario[[j]]$Survey]
}

# Combine all scenarios into a single data frame
scenario_plot <- do.call(rbind, scenario)

# Convert Survey column to a factor with specified levels
scenario_plot$Survey <- factor(scenario_plot$Survey, 
                               levels = c("Daily DP","Daily Count", "Biweekly DP", "Biweekly Count", "Monthly DP", "Monthly Count", "Annual DP", "Annual Count"))
scenario_plot$Freq<-factor(scenario_plot$Freq,
                           levels = c("Daily","Biweekly","Monthly","Annual"))
scenario_plot$TPC<-factor(c(rep(1,1440),rep(2,1440),rep(3,1440),rep(4,1440)))
detection_prob<-c(rep(0.01,240),rep(0.05,240),rep(0.1,240),rep(0.25,240),rep(0.5,240),rep(1,240)) # reps * survey type
scenario_plot$detection_prob<-rep(detection_prob,4)
scenario_plot$detection_prob<-as.factor(scenario_plot$detection_prob)

# Summarize beta estimates by scenario
summary_stats <- scenario_plot %>%
  filter(Metric == "Count") %>%
  group_by(Freq, Metric, TPC, Survey, detection_prob) %>%
  summarise(
    mean_beta = mean(Beta, na.rm = TRUE),
    sd_beta = sd(Beta, na.rm = TRUE),
    lower = quantile(Beta, 0.025, na.rm = TRUE),
    upper = quantile(Beta, 0.975, na.rm = TRUE),
    .groups = "drop"
  )


# Merge with your summary statistics
summary_stats <- left_join(summary_stats, true_beta_df, by = c("TPC"))

# You now have access to `mean_beta.y` as the "true" value
# Rename to keep clear
names(summary_stats)[names(summary_stats) == "mean_beta.y"] <- "reference_beta"
names(summary_stats)[names(summary_stats) == "mean_beta.x"] <- "mean_beta"
names(summary_stats)[names(summary_stats) == "sd_beta.x"] <- "sd_beta"

# Create formatted table
latex_table <- summary_stats %>%
  select(TPC, detection_prob, Freq,
         mean_beta, sd_beta,
         lower, upper,
         reference_beta) %>%
  mutate(
    across(c(mean_beta, sd_beta, lower, upper, reference_beta),
           ~ round(.x, 3))
  ) %>%
  arrange(TPC, detection_prob, Freq)

# Convert to LaTeX
tab2<-kable(
  latex_table,
  format = "latex",
  booktabs = TRUE,
  linesep = c("", "", "", "\\midrule"),
  longtable = TRUE,
  caption = "Summary statistics of estimated beta values across survey frequencies and observation probabilities for count data. Reference beta refers to our best estimate of beta which is daily surveys with observation probability of 1.",
  col.names = c(
    "TPC",
    "Observation Probability",
    "Frequency",
    "Mean $\\beta$",
    "SD",
    "2.5\\%",
    "97.5\\%",
    "Reference $\\beta$"
  ),
  escape = FALSE
) %>%
  kable_styling(
    latex_options = c("hold_position", "repeat_header"),
    font_size = 10
  )

# Add thicker separator after each TPC block
tab2 <- tab2 %>%
  row_spec(24, extra_latex_after = "\\midrule\\midrule") %>%
  row_spec(48, extra_latex_after = "\\midrule\\midrule") %>%
  row_spec(72, extra_latex_after = "\\midrule\\midrule")

tab2

################################################################## COUNT DATA OBSERVATION PROB YEAR  ##############################################################
# List all relevant CSV files
experiment<-"update2_1"
files <- list.files(pattern = paste0("^TPC[1-9]_",experiment,"_detectionprob_set[1-9]_modelsummary.csv"), full.names = TRUE) 
# Load and read data from CSV files
dat <- lapply(files, read.csv)

# Initialize a list to hold scenarios
scenario <- vector("list", length = 24)

# assign pch 
shape_map <- c("Daily DP" = 21, "Daily Count" = 21,
               "Biweekly DP" = 22, "Biweekly Count" = 22,
               "Monthly DP" = 23, "Monthly Count" = 23,
               "Annual DP" = 24, "Annual Count" = 24)

# Loop through each scenario
for (j in 1:24) {
  # Combine relevant columns from the data
  scenario[[j]] <- data.frame(
    Beta = c(dat[[j]][, 4], dat[[j]][, 12], dat[[j]][, 6], dat[[j]][, 14], dat[[j]][, 8], dat[[j]][, 16], dat[[j]][, 10], dat[[j]][, 18]),
    Survey = rep(c("Daily DP", "Daily Count","Biweekly DP", "Biweekly Count", "Monthly DP", "Monthly Count", "Annual DP", "Annual Count"),each=nrow(dat[[j]])),
    exp = rep(j, times = nrow(dat[[j]])),
    Freq = rep(c("Daily", "Daily","Biweekly", "Biweekly", "Monthly", "Monthly", "Annual", "Annual"),each=nrow(dat[[j]])),
    Metric = rep(c("Temporal Occupancy", "Count","Temporal Occupancy", "Count", "Temporal Occupancy", "Count", "Temporal Occupancy", "Count"),each=nrow(dat[[j]]))
  )
  scenario[[j]]$pch <- scenario[[j]]$pch <- shape_map[scenario[[j]]$Survey]
}


# Combine all scenarios into a single data frame
scenario_plot <- do.call(rbind, scenario)

# Convert Survey column to a factor with specified levels
scenario_plot$Survey <- factor(scenario_plot$Survey, 
                               levels = c("Daily DP","Daily Count", "Biweekly DP", "Biweekly Count", "Monthly DP", "Monthly Count", "Annual DP", "Annual Count"))
scenario_plot$Freq<-factor(scenario_plot$Freq,
                           levels = c("Daily","Biweekly","Monthly","Annual"))
scenario_plot$TPC<-factor(c(rep(1,1440),rep(2,1440),rep(3,1440),rep(4,1440)))
detection_set<-c(rep("set1",240),rep("set2",240),rep("set3",240),rep("set4",240),rep("set5",240),rep("set6",240)) # reps * survey type
scenario_plot$detection_set<-rep(detection_set,4)
scenario_plot$detection_set<-as.factor(scenario_plot$detection_set)

# set1<-runif(40,min=0.01,max=0.25)
# set2<-runif(40,min=0.01,max=0.5)
# set3<-runif(40,min=0.01,max=1)
# set4<-runif(40,min=0.5,max=1)
# set5<-runif(40,min=0.1,max=1)
# set6<-runif(40,min=0.25,max=0.5)

det_labels <- c(
  "0.01 - 0.25",                # set1
  "0.01 - 0.5",                # set2
  "0.01 - 1",                  # set3
  "0.5 - 1",                  # set4
  "0.1 - 1",                       # set5
  "0.25 - 0.5"                        # set6
)
names(det_labels) <- levels(scenario_plot$detection_set)


# Summarize beta estimates by scenario
summary_stats <- scenario_plot %>%
  filter(Metric == "Count") %>%
  group_by(Freq, Metric, TPC, Survey, detection_set) %>%
  summarise(
    mean_beta = mean(Beta, na.rm = TRUE),
    sd_beta = sd(Beta, na.rm = TRUE),
    lower = quantile(Beta, 0.025, na.rm = TRUE),
    upper = quantile(Beta, 0.975, na.rm = TRUE),
    .groups = "drop"
  )

summary_stats$detection_set <- factor(
  summary_stats$detection_set,
  levels = c("set1", "set2", "set3", "set6", "set5", "set4")
)

# Merge with your summary statistics
summary_stats <- left_join(summary_stats, true_beta_df, by = c("TPC"))
det_labels_df <- tibble(
  detection_set = names(det_labels),
  det_label = det_labels
)
summary_stats <- left_join(summary_stats, det_labels_df, by = c("detection_set"))

# You now have access to `mean_beta.y` as the "true" value
# Rename to keep clear
names(summary_stats)[names(summary_stats) == "mean_beta.y"] <- "reference_beta"
names(summary_stats)[names(summary_stats) == "mean_beta.x"] <- "mean_beta"
names(summary_stats)[names(summary_stats) == "sd_beta.x"] <- "sd_beta"

# Create formatted table
latex_table <- summary_stats %>%
  select(TPC, det_label, Freq,
         mean_beta, sd_beta,
         lower, upper,
         reference_beta) %>%
  mutate(
    across(c(mean_beta, sd_beta, lower, upper, reference_beta),
           ~ round(.x, 3))
  ) %>%
  arrange(TPC, det_label, Freq)

# Convert to LaTeX
tab3<-kable(
  latex_table,
  format = "latex",
  booktabs = TRUE,
  linesep = c("", "", "", "\\midrule"),
  longtable = TRUE,
  caption = "Summary statistics of estimated beta values across survey frequencies and minimum and maximum observation probabilities for count data. Reference beta refers to our best estimate of beta which is daily surveys with observation probability of 1.",
  col.names = c(
    "TPC",
    "Min. and Max.\nObservation Probability",
    "Frequency",
    "Mean $\\beta$",
    "SD",
    "2.5\\%",
    "97.5\\%",
    "Reference $\\beta$"
  ),
  escape = FALSE
) %>%
  kable_styling(
    latex_options = c("hold_position", "repeat_header"),
    font_size = 10
  )

# Add thicker separator after each TPC block
tab3 <- tab3 %>%
  row_spec(24, extra_latex_after = "\\midrule\\midrule") %>%
  row_spec(48, extra_latex_after = "\\midrule\\midrule") %>%
  row_spec(72, extra_latex_after = "\\midrule\\midrule")

tab3

################################################################## COUNT DATA YEAR MISSING  ##############################################################

# time_sets <- list(
#   set1 = c(seq(11, 20, by = 1), seq(31, 50)),
#   set2 = c(seq(11, 30, by = 1), seq(41, 50)),
#   set3 = c(seq(11, 25, by = 1), seq(30, 35, by = 1), seq(41, 50, by = 1)),
#   set4 = c(seq(41, 50, by = 1)),
#   set5 = c(seq(31, 50, by = 1)),
#   set6 = c(seq(21, 50, by = 1))
# )

# List all relevant CSV files
experiment<-"update2_1"
files <- list.files(pattern = paste0("^set[1-9]_TPC[1-9]_",experiment,"_yrmissing_modelsummary_v2_2.csv"), full.names = TRUE) ##NEED TO UPDATE
# Extract set and TPC numbers
set_nums <- as.numeric(gsub("^.*set(\\d+)_TPC\\d+_.*$", "\\1", files))
tpc_nums <- as.numeric(gsub("^.*_TPC(\\d+)_.*$", "\\1", files))
# Order by TPC (outer), then set (inner)
ordered_files <- files[order(tpc_nums, set_nums)]
# Result
print(ordered_files)
# Load and read data from CSV files
dat <- lapply(ordered_files, read.csv)

# Initialize a list to hold scenarios
scenario <- vector("list", length = 24)

# assign pch 
shape_map <- c("Daily DP" = 21, "Daily Count" = 21,
               "Biweekly DP" = 22, "Biweekly Count" = 22,
               "Monthly DP" = 23, "Monthly Count" = 23,
               "Annual DP" = 24, "Annual Count" = 24)

# Loop through each scenario
for (j in 1:24) {
  # Combine relevant columns from the data
  scenario[[j]] <- data.frame(
    Beta = c(dat[[j]][, 3], dat[[j]][, 11], dat[[j]][, 5], dat[[j]][, 13], dat[[j]][, 7], dat[[j]][, 15], dat[[j]][, 9], dat[[j]][, 17]),
    Survey = rep(c("Daily DP", "Daily Count","Biweekly DP", "Biweekly Count", "Monthly DP", "Monthly Count", "Annual DP", "Annual Count"),each=nrow(dat[[j]])),
    exp = rep(j, times = nrow(dat[[j]])),
    Freq = rep(c("Daily", "Daily","Biweekly", "Biweekly", "Monthly", "Monthly", "Annual", "Annual"),each=nrow(dat[[j]])),
    Metric = rep(c("Temporal Occupancy", "Count","Temporal Occupancy", "Count", "Temporal Occupancy", "Count", "Temporal Occupancy", "Count"),each=nrow(dat[[j]]))
  )
  scenario[[j]]$pch <- scenario[[j]]$pch <- shape_map[scenario[[j]]$Survey]
}


# Combine all scenarios into a single data frame
scenario_plot <- do.call(rbind, scenario)

# Convert Survey column to a factor with specified levels
scenario_plot$Survey <- factor(scenario_plot$Survey, 
                               levels = c("Daily DP","Daily Count", "Biweekly DP", "Biweekly Count", "Monthly DP", "Monthly Count", "Annual DP", "Annual Count"))
scenario_plot$Freq<-factor(scenario_plot$Freq,
                           levels = c("Daily","Biweekly","Monthly","Annual"))
scenario_plot$TPC<-factor(c(rep(1,1440),rep(2,1440),rep(3,1440),rep(4,1440)))
year_set<-c(rep("set1",240),rep("set2",240),rep("set3",240),rep("set4",240),rep("set5",240),rep("set6",240)) # reps * survey type
scenario_plot$year_set<-rep(year_set,4)
scenario_plot$year_set<-as.factor(scenario_plot$year_set)

year_labels <- c(
  "21-30",                # set1
  "31-40",                # set2
  "26-30 and 36-40",         # set3
  "11-40",                       # set4
  "11-30",                       # set5
  "11-20"                        # set6
)
names(year_labels) <- levels(scenario_plot$year_set)

# Summarize beta estimates by scenario
summary_stats <- scenario_plot %>%
  filter(Metric == "Count") %>%
  group_by(Freq, TPC, Survey, year_set) %>%
  summarise(
    mean_beta = mean(Beta, na.rm = TRUE),
    sd_beta = sd(Beta, na.rm = TRUE),
    lower = quantile(Beta, 0.025, na.rm = TRUE),
    upper = quantile(Beta, 0.975, na.rm = TRUE),
    .groups = "drop"
  )



# Merge with your summary statistics
summary_stats <- left_join(summary_stats, true_beta_df, by = c("TPC"))
year_levels_df <- tibble(
  year_set = names(year_labels),
  year_levels = year_labels
)
summary_stats <- left_join(summary_stats, year_levels_df, by = c("year_set"))

# You now have access to `mean_beta.y` as the "true" value
# Rename to keep clear
names(summary_stats)[names(summary_stats) == "mean_beta.y"] <- "reference_beta"
names(summary_stats)[names(summary_stats) == "mean_beta.x"] <- "mean_beta"
names(summary_stats)[names(summary_stats) == "sd_beta.x"] <- "sd_beta"
summary_stats$year_levels <- factor(
  summary_stats$year_levels,
  levels = c("21-30", "31-40", "26-30 and 36-40", "11-20", "11-30", "11-40")
)
# Create formatted table
latex_table <- summary_stats %>%
  select(TPC, year_levels, Freq,
         mean_beta, sd_beta,
         lower, upper,
         reference_beta) %>%
  mutate(
    across(c(mean_beta, sd_beta, lower, upper, reference_beta),
           ~ round(.x, 3))
  ) %>%
  arrange(TPC,year_levels, Freq)

# Convert to LaTeX
tab4<-kable(
  latex_table,
  format = "latex",
  booktabs = TRUE,
  linesep = c("", "", "", "\\midrule"),
  longtable = TRUE,
  caption = "Summary statistics of estimated beta values across survey frequencies and minimum and maximum observation probabilities for count data. Reference beta refers to our best estimate of beta which is daily surveys with observation probability of 1.",
  col.names = c(
    "TPC",
    "Missing Years",
    "Frequency",
    "Mean $\\beta$",
    "SD",
    "2.5\\%",
    "97.5\\%",
    "Reference $\\beta$"
  ),
  escape = FALSE
) %>%
  kable_styling(
    latex_options = c("hold_position", "repeat_header"),
    font_size = 10
  )

# Add thicker separator after each TPC block
tab4 <- tab4 %>%
  row_spec(24, extra_latex_after = "\\midrule\\midrule") %>%
  row_spec(48, extra_latex_after = "\\midrule\\midrule") %>%
  row_spec(72, extra_latex_after = "\\midrule\\midrule")

tab4

################################################################## TO DATA TRUE BETAS ####################################################################
# read in True betas and get mean and sd
experiment<-"update2_1"
true_beta_files <- list.files(pattern = paste0("^TPC[0-9]_",experiment,"_detectionprob_0.1_modelsummary_\\.csv"), full.names = TRUE)
true_betas<-lapply(true_beta_files, read.csv)
true_beta_summary <- lapply(seq_along(true_betas), function(i) {
  df <- true_betas[[i]]
  data.frame(
    mean_beta = mean(df[, 4], na.rm = TRUE), # column 4 for temporal occupancy 
    sd_beta   = sd(df[, 4], na.rm = TRUE),
    TPC       = factor(i)
  )
})

true_beta_df <- do.call(rbind, true_beta_summary)
print(head(true_beta_df))

################################################################## TO DATA OBSERVATION PROB  ##############################################################

# List all relevant CSV files
experiment<-"update2_1"
files <- list.files(pattern = paste0("^TPC[1-9]_",experiment,"_detectionprob_0.[0-9]+_modelsummary_.csv"), full.names = TRUE)
files1 <- list.files(pattern = paste0("^TPC[1-9]_",experiment,"_detectionprob_1_modelsummary_.csv"), full.names = TRUE)
files <- c(files,files1)
files <- sort(files) # 0.01, 0.05, 0.1, 0.25, 0.5, 1 
# Load and read data from CSV files
dat <- lapply(files, read.csv)

# Initialize a list to hold scenarios
scenario <- vector("list", length = 24)

# assign pch 
shape_map <- c("Daily DP" = 21, "Daily Count" = 21,
               "Biweekly DP" = 22, "Biweekly Count" = 22,
               "Monthly DP" = 23, "Monthly Count" = 23,
               "Annual DP" = 24, "Annual Count" = 24)

# Loop through each scenario
for (j in 1:24) {
  # Combine relevant columns from the data
  scenario[[j]] <- data.frame(
    Beta = c(dat[[j]][, 4], dat[[j]][, 12], dat[[j]][, 6], dat[[j]][, 14], dat[[j]][, 8], dat[[j]][, 16], dat[[j]][, 10], dat[[j]][, 18]),
    Survey = rep(c("Daily DP", "Daily Count","Biweekly DP", "Biweekly Count", "Monthly DP", "Monthly Count", "Annual DP", "Annual Count"),each=nrow(dat[[j]])),
    exp = rep(j, times = nrow(dat[[j]])),
    Freq = rep(c("Daily", "Daily","Biweekly", "Biweekly", "Monthly", "Monthly", "Annual", "Annual"),each=nrow(dat[[j]])),
    Metric = rep(c("Temporal Occupancy", "Count","Temporal Occupancy", "Count", "Temporal Occupancy", "Count", "Temporal Occupancy", "Count"),each=nrow(dat[[j]]))
  )
  scenario[[j]]$pch <- scenario[[j]]$pch <- shape_map[scenario[[j]]$Survey]
}

# Combine all scenarios into a single data frame
scenario_plot <- do.call(rbind, scenario)

# Convert Survey column to a factor with specified levels
scenario_plot$Survey <- factor(scenario_plot$Survey, 
                               levels = c("Daily DP","Daily Count", "Biweekly DP", "Biweekly Count", "Monthly DP", "Monthly Count", "Annual DP", "Annual Count"))
scenario_plot$Freq<-factor(scenario_plot$Freq,
                           levels = c("Daily","Biweekly","Monthly","Annual"))
scenario_plot$TPC<-factor(c(rep(1,1440),rep(2,1440),rep(3,1440),rep(4,1440)))
detection_prob<-c(rep(0.01,240),rep(0.05,240),rep(0.1,240),rep(0.25,240),rep(0.5,240),rep(1,240)) # reps * survey type
scenario_plot$detection_prob<-rep(detection_prob,4)
scenario_plot$detection_prob<-as.factor(scenario_plot$detection_prob)

# Summarize beta estimates by scenario
summary_stats <- scenario_plot %>%
  filter(Metric == "Temporal Occupancy") %>%
  group_by(Freq, Metric, TPC, Survey, detection_prob) %>%
  summarise(
    mean_beta = mean(Beta, na.rm = TRUE),
    sd_beta = sd(Beta, na.rm = TRUE),
    lower = quantile(Beta, 0.025, na.rm = TRUE),
    upper = quantile(Beta, 0.975, na.rm = TRUE),
    .groups = "drop"
  )


# Merge with your summary statistics
summary_stats <- left_join(summary_stats, true_beta_df, by = c("TPC"))

# You now have access to `mean_beta.y` as the "true" value
# Rename to keep clear
names(summary_stats)[names(summary_stats) == "mean_beta.y"] <- "reference_beta"
names(summary_stats)[names(summary_stats) == "mean_beta.x"] <- "mean_beta"
names(summary_stats)[names(summary_stats) == "sd_beta.x"] <- "sd_beta"

# Create formatted table
latex_table <- summary_stats %>%
  select(TPC, detection_prob, Freq,
         mean_beta, sd_beta,
         lower, upper,
         reference_beta) %>%
  mutate(
    across(c(mean_beta, sd_beta, lower, upper, reference_beta),
           ~ round(.x, 3))
  ) %>%
  arrange(TPC, detection_prob, Freq)

# Convert to LaTeX
tab5<-kable(
  latex_table,
  format = "latex",
  booktabs = TRUE,
  linesep = c("", "", "", "\\midrule"),
  longtable = TRUE,
  caption = "Summary statistics of estimated beta values across survey frequencies and observation probabilities for temporal occupancy data. Reference beta refers to our best estimate of beta which is daily surveys with observation probability of 0.1.",
  col.names = c(
    "TPC",
    "Observation Probability",
    "Frequency",
    "Mean $\\beta$",
    "SD",
    "2.5\\%",
    "97.5\\%",
    "Reference $\\beta$"
  ),
  escape = FALSE
) %>%
  kable_styling(
    latex_options = c("hold_position", "repeat_header"),
    font_size = 10
  )

# Add thicker separator after each TPC block
tab5 <- tab5 %>%
  row_spec(24, extra_latex_after = "\\midrule\\midrule") %>%
  row_spec(48, extra_latex_after = "\\midrule\\midrule") %>%
  row_spec(72, extra_latex_after = "\\midrule\\midrule")

tab5

################################################################## TO DATA OBSERVATION PROB YEAR  ##############################################################

# List all relevant CSV files
experiment<-"update2_1"
files <- list.files(pattern = paste0("^TPC[1-9]_",experiment,"_detectionprob_set[1-9]_modelsummary.csv"), full.names = TRUE)
# Load and read data from CSV files
dat <- lapply(files, read.csv)

# Initialize a list to hold scenarios
scenario <- vector("list", length = 24)

# assign pch 
shape_map <- c("Daily DP" = 21, "Daily Count" = 21,
               "Biweekly DP" = 22, "Biweekly Count" = 22,
               "Monthly DP" = 23, "Monthly Count" = 23,
               "Annual DP" = 24, "Annual Count" = 24)

# Loop through each scenario
for (j in 1:24) {
  # Combine relevant columns from the data
  scenario[[j]] <- data.frame(
    Beta = c(dat[[j]][, 4], dat[[j]][, 12], dat[[j]][, 6], dat[[j]][, 14], dat[[j]][, 8], dat[[j]][, 16], dat[[j]][, 10], dat[[j]][, 18]),
    Survey = rep(c("Daily DP", "Daily Count","Biweekly DP", "Biweekly Count", "Monthly DP", "Monthly Count", "Annual DP", "Annual Count"),each=nrow(dat[[j]])),
    exp = rep(j, times = nrow(dat[[j]])),
    Freq = rep(c("Daily", "Daily","Biweekly", "Biweekly", "Monthly", "Monthly", "Annual", "Annual"),each=nrow(dat[[j]])),
    Metric = rep(c("Temporal Occupancy", "Count","Temporal Occupancy", "Count", "Temporal Occupancy", "Count", "Temporal Occupancy", "Count"),each=nrow(dat[[j]]))
  )
  scenario[[j]]$pch <- scenario[[j]]$pch <- shape_map[scenario[[j]]$Survey]
}


# Combine all scenarios into a single data frame
scenario_plot <- do.call(rbind, scenario)

# Convert Survey column to a factor with specified levels
scenario_plot$Survey <- factor(scenario_plot$Survey, 
                               levels = c("Daily DP","Daily Count", "Biweekly DP", "Biweekly Count", "Monthly DP", "Monthly Count", "Annual DP", "Annual Count"))
scenario_plot$Freq<-factor(scenario_plot$Freq,
                           levels = c("Daily","Biweekly","Monthly","Annual"))
scenario_plot$TPC<-factor(c(rep(1,1440),rep(2,1440),rep(3,1440),rep(4,1440)))
detection_set<-c(rep("set1",240),rep("set2",240),rep("set3",240),rep("set4",240),rep("set5",240),rep("set6",240)) # reps * survey type
scenario_plot$detection_set<-rep(detection_set,4)
scenario_plot$detection_set<-as.factor(scenario_plot$detection_set)

# set1<-runif(40,min=0.01,max=0.25)
# set2<-runif(40,min=0.01,max=0.5)
# set3<-runif(40,min=0.01,max=1)
# set4<-runif(40,min=0.5,max=1)
# set5<-runif(40,min=0.1,max=1)
# set6<-runif(40,min=0.25,max=0.5)

det_labels <- c(
  "0.01-0.25",                # set1
  "0.01-0.5",                # set2
  "0.01-1",                  # set3
  "0.5-1",                  # set4
  "0.1-1",                       # set5
  "0.25-0.5"                        # set6
)
names(det_labels) <- levels(scenario_plot$detection_set)

# Summarize beta estimates by scenario
summary_stats <- scenario_plot %>%
  filter(Metric == "Temporal Occupancy") %>%
  group_by(Freq, Metric, TPC, Survey, detection_set) %>%
  summarise(
    mean_beta = mean(Beta, na.rm = TRUE),
    sd_beta = sd(Beta, na.rm = TRUE),
    lower = quantile(Beta, 0.025, na.rm = TRUE),
    upper = quantile(Beta, 0.975, na.rm = TRUE),
    .groups = "drop"
  )

summary_stats$detection_set <- factor(
  summary_stats$detection_set,
  levels = c("set1", "set2", "set3", "set6", "set5", "set4")
)

# Merge with your summary statistics
summary_stats <- left_join(summary_stats, true_beta_df, by = c("TPC"))
det_labels_df <- tibble(
  detection_set = names(det_labels),
  det_label = det_labels
)
summary_stats <- left_join(summary_stats, det_labels_df, by = c("detection_set"))

# You now have access to `mean_beta.y` as the "true" value
# Rename to keep clear
names(summary_stats)[names(summary_stats) == "mean_beta.y"] <- "reference_beta"
names(summary_stats)[names(summary_stats) == "mean_beta.x"] <- "mean_beta"
names(summary_stats)[names(summary_stats) == "sd_beta.x"] <- "sd_beta"

# Create formatted table
latex_table <- summary_stats %>%
  select(TPC, det_label, Freq,
         mean_beta, sd_beta,
         lower, upper,
         reference_beta) %>%
  mutate(
    across(c(mean_beta, sd_beta, lower, upper, reference_beta),
           ~ round(.x, 3))
  ) %>%
  arrange(TPC, det_label, Freq)

# Convert to LaTeX
tab6<-kable(
  latex_table,
  format = "latex",
  booktabs = TRUE,
  linesep = c("", "", "", "\\midrule"),
  longtable = TRUE,
  caption = "Summary statistics of estimated beta values across survey frequencies and minimum and maximum observation probabilities for temporal observation data. Reference beta refers to our best estimate of beta which is daily surveys with observation probability of 0.1.",
  col.names = c(
    "TPC",
    "Min. and Max.\nObservation Probability",
    "Frequency",
    "Mean $\\beta$",
    "SD",
    "2.5\\%",
    "97.5\\%",
    "Reference $\\beta$"
  ),
  escape = FALSE
) %>%
  kable_styling(
    latex_options = c("hold_position", "repeat_header"),
    font_size = 10
  )

# Add thicker separator after each TPC block
tab6 <- tab6 %>%
  row_spec(24, extra_latex_after = "\\midrule\\midrule") %>%
  row_spec(48, extra_latex_after = "\\midrule\\midrule") %>%
  row_spec(72, extra_latex_after = "\\midrule\\midrule")

tab6

################################################################## TO DATA YEAR MISSING  ##############################################################

# time_sets <- list(
#   set1 = c(seq(11, 20, by = 1), seq(31, 50)),
#   set2 = c(seq(11, 30, by = 1), seq(41, 50)),
#   set3 = c(seq(11, 25, by = 1), seq(30, 35, by = 1), seq(41, 50, by = 1)),
#   set4 = c(seq(41, 50, by = 1)),
#   set5 = c(seq(31, 50, by = 1)),
#   set6 = c(seq(21, 50, by = 1))
# )

# List all relevant CSV files
experiment<-"update2_1"
files <- list.files(pattern = paste0("^set[1-9]_TPC[1-9]_",experiment,"_yrmissing_modelsummary_v2_2.csv"), full.names = TRUE)
# Extract set and TPC numbers
set_nums <- as.numeric(gsub("^.*set(\\d+)_TPC\\d+_.*$", "\\1", files))
tpc_nums <- as.numeric(gsub("^.*_TPC(\\d+)_.*$", "\\1", files))
# Order by TPC (outer), then set (inner)
ordered_files <- files[order(tpc_nums, set_nums)]
# Result
print(ordered_files)
# Load and read data from CSV files
dat <- lapply(ordered_files, read.csv)

# Initialize a list to hold scenarios
scenario <- vector("list", length = 24)

# assign pch 
shape_map <- c("Daily DP" = 21, "Daily Count" = 21,
               "Biweekly DP" = 22, "Biweekly Count" = 22,
               "Monthly DP" = 23, "Monthly Count" = 23,
               "Annual DP" = 24, "Annual Count" = 24)

# Loop through each scenario
for (j in 1:24) {
  # Combine relevant columns from the data
  scenario[[j]] <- data.frame(
    Beta = c(dat[[j]][, 3], dat[[j]][, 11], dat[[j]][, 5], dat[[j]][, 13], dat[[j]][, 7], dat[[j]][, 15], dat[[j]][, 9], dat[[j]][, 17]),
    Survey = rep(c("Daily DP", "Daily Count","Biweekly DP", "Biweekly Count", "Monthly DP", "Monthly Count", "Annual DP", "Annual Count"),each=nrow(dat[[j]])),
    exp = rep(j, times = nrow(dat[[j]])),
    Freq = rep(c("Daily", "Daily","Biweekly", "Biweekly", "Monthly", "Monthly", "Annual", "Annual"),each=nrow(dat[[j]])),
    Metric = rep(c("Temporal Occupancy", "Count","Temporal Occupancy", "Count", "Temporal Occupancy", "Count", "Temporal Occupancy", "Count"),each=nrow(dat[[j]]))
  )
  scenario[[j]]$pch <- scenario[[j]]$pch <- shape_map[scenario[[j]]$Survey]
}


# Combine all scenarios into a single data frame
scenario_plot <- do.call(rbind, scenario)

# Convert Survey column to a factor with specified levels
scenario_plot$Survey <- factor(scenario_plot$Survey, 
                               levels = c("Daily DP","Daily Count", "Biweekly DP", "Biweekly Count", "Monthly DP", "Monthly Count", "Annual DP", "Annual Count"))
scenario_plot$Freq<-factor(scenario_plot$Freq,
                           levels = c("Daily","Biweekly","Monthly","Annual"))
scenario_plot$TPC<-factor(c(rep(1,1440),rep(2,1440),rep(3,1440),rep(4,1440)))
year_set<-c(rep("set1",240),rep("set2",240),rep("set3",240),rep("set4",240),rep("set5",240),rep("set6",240)) # reps * survey type
scenario_plot$year_set<-rep(year_set,4)
scenario_plot$year_set<-as.factor(scenario_plot$year_set)



year_labels <- c(
  "21-30",                # set1
  "31-40",                # set2
  "26-30 and 36-40",         # set3
  "11-40",                       # set4
  "11-30",                       # set5
  "11-20"                        # set6
)
names(year_labels) <- levels(scenario_plot$year_set)

# Summarize beta estimates by scenario
summary_stats <- scenario_plot %>%
  filter(Metric == "Count") %>%
  group_by(Freq, TPC, Survey, year_set) %>%
  summarise(
    mean_beta = mean(Beta, na.rm = TRUE),
    sd_beta = sd(Beta, na.rm = TRUE),
    lower = quantile(Beta, 0.025, na.rm = TRUE),
    upper = quantile(Beta, 0.975, na.rm = TRUE),
    .groups = "drop"
  )



# Merge with your summary statistics
summary_stats <- left_join(summary_stats, true_beta_df, by = c("TPC"))
year_levels_df <- tibble(
  year_set = names(year_labels),
  year_levels = year_labels
)
summary_stats <- left_join(summary_stats, year_levels_df, by = c("year_set"))

# You now have access to `mean_beta.y` as the "true" value
# Rename to keep clear
names(summary_stats)[names(summary_stats) == "mean_beta.y"] <- "reference_beta"
names(summary_stats)[names(summary_stats) == "mean_beta.x"] <- "mean_beta"
names(summary_stats)[names(summary_stats) == "sd_beta.x"] <- "sd_beta"
summary_stats$year_levels <- factor(
  summary_stats$year_levels,
  levels = c("21-30", "31-40", "26-30 and 36-40", "11-20", "11-30", "11-40")
)
# Create formatted table
latex_table <- summary_stats %>%
  select(TPC, year_levels, Freq,
         mean_beta, sd_beta,
         lower, upper,
         reference_beta) %>%
  mutate(
    across(c(mean_beta, sd_beta, lower, upper, reference_beta),
           ~ round(.x, 3))
  ) %>%
  arrange(TPC,year_levels, Freq)

# Convert to LaTeX
tab7<-kable(
  latex_table,
  format = "latex",
  booktabs = TRUE,
  linesep = c("", "", "", "\\midrule"),
  longtable = TRUE,
  caption = "Summary statistics of estimated beta values across survey frequencies and minimum and maximum observation probabilities for temporal observation data. Reference beta refers to our best estimate of beta which is daily surveys with observation probability of 0.1.",
  col.names = c(
    "TPC",
    "Missing Years",
    "Frequency",
    "Mean $\\beta$",
    "SD",
    "2.5\\%",
    "97.5\\%",
    "Reference $\\beta$"
  ),
  escape = FALSE
) %>%
  kable_styling(
    latex_options = c("hold_position", "repeat_header"),
    font_size = 10
  )

# Add thicker separator after each TPC block
tab7 <- tab7 %>%
  row_spec(24, extra_latex_after = "\\midrule\\midrule") %>%
  row_spec(48, extra_latex_after = "\\midrule\\midrule") %>%
  row_spec(72, extra_latex_after = "\\midrule\\midrule")

tab7
