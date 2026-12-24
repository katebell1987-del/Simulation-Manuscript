###########################
# Tue Oct 14 15:12:42 2025 ------------------------------

# Want to make comparison plots of mean and quantiles for each experiment and count data

# 1. observation probability
# 2. observation probability vary between years
# 3. missing years

# What should the real estimate of beta be? Full observation (1) for strong weather? 

# Load library
library(ggplot2)
library(grid)
library(ggtext)
library(dplyr)
library(cowplot)
library(ggh4x)

# set working directory
setwd("~/Dropbox/UNR_Research/Simulation_Model/netlogo_katemod/version2/updated_weather_24/March25/")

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


########################### detection probability ###############################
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
names(summary_stats)[names(summary_stats) == "mean_beta.y"] <- "true_beta"
names(summary_stats)[names(summary_stats) == "mean_beta.x"] <- "mean_beta"

# Map survey frequency to shapes
shape_map <- c(
  "Daily"    = 21,
  "Biweekly" = 22,
  "Monthly"  = 23,
  "Annual"   = 24
)

# Custom colors for TPC
tpc_colors <- c('#7F3C8D', '#3969AC', '#E68310', '#11A579')
tpc_fills  <- c('#7F3C8D1A', '#3969AC1A', '#E683101A', '#11A5791A')

detectionprob_summary <- ggplot(summary_stats, 
                                aes(x = detection_prob, 
                                    y = mean_beta,
                                    shape = Freq,
                                    color = TPC,
                                    fill = TPC)) +
  geom_point(size = 6, stroke = 1) +
  geom_errorbar(aes(ymin = lower, ymax = upper,color=TPC), width = 0) +
  geom_hline(aes(yintercept = true_beta), linetype = "solid", color = "black") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "darkgrey") +
  scale_shape_manual(values = shape_map) +
  scale_color_manual(values = tpc_colors) +
  scale_fill_manual(values = tpc_fills) +
  facet_nested(Freq ~ TPC, scales = "free_y")+
  scale_y_continuous(expand = expansion(mult = c(0.1, 0.1))) +
  labs(
    x = "Observation Probability",
    y = expression("Mean Estimate of " * beta * ""),
    colour = "TPC",
    fill = "TPC"
  ) +
  theme_minimal() +
  theme(
    strip.text.x = element_textbox_simple(
      padding = margin(4, 4, 4, 4),
      margin = margin(3, 0, 6, 0),
      size = 20,
      face = "bold",
      halign = 0.5,
      fill = "grey95",
      box.color = "black",
      linewidth = 0.5
    ),
    strip.text.y = element_textbox_simple(
      padding = margin(4, 4, 4, 4),
      margin = margin(6, 0, 0, 0),
      size = 16,
      face = "bold",
      halign = 0.5,
      fill = "grey95",
      box.color = "black",
      linewidth = 0.5,
      orientation = "left-rotated"
    ),
    axis.text.x = element_text(angle = 0, hjust = 0.5,size=14),
    axis.text.y = element_text(size = 16),
    axis.title = element_text(size = 24),
    legend.position = "none",
    panel.spacing = unit(0.25, "cm"),
    panel.border = element_rect(color = "grey60", fill = NA, linewidth = 0.5),
    panel.grid.major = element_line(color = "grey90"),
    panel.grid.minor = element_line(color = "grey95"),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    plot.margin = margin(t = 5, r = 5, b = 5, l = 5)
  )

ggsave("summary_detectionprob_to.png", detectionprob_summary, width = 12, height = 6, dpi = 300)

########################### detection prob yearly ###############################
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
  "0.01\n0.25",                # set1
  "0.01\n0.5",                # set2
  "0.01\n1",                  # set3
  "0.5\n1",                  # set4
  "0.1\n1",                       # set5
  "0.25\n0.5"                        # set6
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

# Merge with your summary statistics
summary_stats <- left_join(summary_stats, true_beta_df, by = c("TPC"))


# You now have access to `mean_beta.y` as the "true" value
# Rename to keep clear
names(summary_stats)[names(summary_stats) == "mean_beta.y"] <- "true_beta"
names(summary_stats)[names(summary_stats) == "mean_beta.x"] <- "mean_beta"

# Map survey frequency to shapes
shape_map <- c(
  "Daily"    = 21,
  "Biweekly" = 22,
  "Monthly"  = 23,
  "Annual"   = 24
)

# Custom colors for TPC
tpc_colors <- c('#7F3C8D', '#3969AC', '#E68310', '#11A579')
tpc_fills  <- c('#7F3C8D1A', '#3969AC1A', '#E683101A', '#11A5791A')

summary_stats$detection_set <- factor(
  summary_stats$detection_set,
  levels = c("set1", "set2", "set3", "set6", "set5", "set4")
)

det_labels <- c(
  "0.01\n0.25",                # set1
  "0.01\n0.5",                # set2
  "0.01\n1",                  # set3
  "0.5\n1",                  # set4
  "0.1\n1",                       # set5
  "0.25\n0.5"                        # set6
)
names(det_labels) <- levels(scenario_plot$detection_set)

detectionset_summary <- ggplot(summary_stats, 
                               aes(x = detection_set, 
                                   y = mean_beta,
                                   shape = Freq,
                                   color = TPC,
                                   fill = TPC)) +
  geom_point(size = 6, stroke = 1) +
  geom_errorbar(aes(ymin = lower, ymax = upper,color=TPC), width = 0.1) +
  geom_hline(aes(yintercept = true_beta), linetype = "solid", color = "black") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "darkgrey") +
  scale_x_discrete(labels=det_labels) +
  scale_shape_manual(values = shape_map) +
  scale_color_manual(values = tpc_colors) +
  scale_fill_manual(values = tpc_fills) +
  facet_nested(Freq ~ TPC, scales = "free_y")+
  scale_y_continuous(expand = expansion(mult = c(0.1, 0.1))) +
  labs(
    x = "Observation Probability (min/max)",
    y = expression("Mean Estimate of " * beta * ""),
    colour = "TPC",
    fill = "TPC"
  ) +
  theme_minimal() +
  theme(
    strip.text.x = element_textbox_simple(
      padding = margin(4, 4, 4, 4),
      margin = margin(3, 0, 6, 0),
      size = 20,
      face = "bold",
      halign = 0.5,
      fill = "grey95",
      box.color = "black",
      linewidth = 0.5
    ),
    strip.text.y = element_textbox_simple(
      padding = margin(4, 4, 4, 4),
      margin = margin(6, 0, 0, 0),
      size = 16,
      face = "bold",
      halign = 0.5,
      fill = "grey95",
      box.color = "black",
      linewidth = 0.5,
      orientation = "left-rotated"
    ),
    axis.text.x = element_text(angle = 0, hjust = 0.5,size=14),
    axis.text.y = element_text(size = 16),
    axis.title = element_text(size = 24),
    legend.position = "none",
    panel.spacing = unit(0.25, "cm"),
    panel.border = element_rect(color = "grey60", fill = NA, linewidth = 0.5),
    panel.grid.major = element_line(color = "grey90"),
    panel.grid.minor = element_line(color = "grey95"),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    plot.margin = margin(t = 5, r = 5, b = 5, l = 5)
  )
ggsave("summary_detectionVaryYears_TO.png", detectionset_summary, width = 12, height = 6, dpi = 300)

############################# Years missing #################################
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
files <- list.files(pattern = paste0("^set[1-9]_TPC[1-9]_",experiment,"_yrmissing_modelsummary_v2.csv"), full.names = TRUE)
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

# Summarize beta estimates by scenario
summary_stats <- scenario_plot %>%
  filter(Metric == "Temporal Occupancy") %>%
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


# You now have access to `mean_beta.y` as the "true" value
# Rename to keep clear
names(summary_stats)[names(summary_stats) == "mean_beta.y"] <- "true_beta"
names(summary_stats)[names(summary_stats) == "mean_beta.x"] <- "mean_beta"

summary_stats$year_set <- factor(
  summary_stats$year_set,
  levels = c("set1", "set2", "set3", "set6", "set5", "set4")
)

# time_sets <- list(
#   set1 = c(seq(11, 20, by = 1), seq(31, 50)), # m = 21 - 30
#   set2 = c(seq(11, 30, by = 1), seq(41, 50)), # m = 31 - 40
#   set3 = c(seq(11, 25, by = 1), seq(31, 35, by = 1), seq(41, 50, by = 1)), # m = 26-30 36-40
#   set4 = c(seq(41, 50, by = 1)),  # m = 11-40
#   set5 = c(seq(31, 50, by = 1)), # m = 11-30
#   set6 = c(seq(21, 50, by = 1)) # m = 11-20
# )

year_labels <- c(
  "21-\n30",                # set1
  "31-\n40",                # set2
  "26-\n30 \n36-\n40",         # set3
  "11-\n40",                       # set4
  "11-\n30",                       # set5
  "11-\n20"                        # set6
)
names(year_labels) <- levels(scenario_plot$year_set)
# Map survey frequency to shapes
shape_map <- c(
  "Daily"    = 21,
  "Biweekly" = 22,
  "Monthly"  = 23,
  "Annual"   = 24
)

# Custom colors for TPC
tpc_colors <- c('#7F3C8D', '#3969AC', '#E68310', '#11A579')
tpc_fills  <- c('#7F3C8D1A', '#3969AC1A', '#E683101A', '#11A5791A')

yearmissing_summary <- ggplot(summary_stats, 
                              aes(x = year_set, 
                                  y = mean_beta,
                                  shape = Freq,
                                  color = TPC,
                                  fill = TPC)) +
  geom_point(size = 6, stroke = 1) +
  geom_errorbar(aes(ymin = lower, ymax = upper,color=TPC), width = 0.1) +
  geom_hline(aes(yintercept = true_beta), linetype = "solid", color = "black") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "darkgrey") +
  scale_shape_manual(values = shape_map) +
  scale_color_manual(values = tpc_colors) +
  scale_fill_manual(values = tpc_fills) +
  scale_x_discrete(labels = year_labels) + 
  facet_nested(Freq ~ TPC, scales = "free_y")+
  scale_y_continuous(expand = expansion(mult = c(0.1, 0.1))) +
  labs(
    x = "Missing Years",
    y = expression("Mean Estimate of " * beta * ""),
    colour = "TPC",
    fill = "TPC"
  ) +
  theme_minimal() +
  theme(
    strip.text.x = element_textbox_simple(
      padding = margin(4, 4, 4, 4),
      margin = margin(3, 0, 6, 0),
      size = 20,
      face = "bold",
      halign = 0.5,
      fill = "grey95",
      box.color = "black",
      linewidth = 0.5
    ),
    strip.text.y = element_textbox_simple(
      padding = margin(4, 4, 4, 4),
      margin = margin(6, 0, 0, 0),
      size = 16,
      face = "bold",
      halign = 0.5,
      fill = "grey95",
      box.color = "black",
      linewidth = 0.5,
      orientation = "left-rotated"
    ),
    axis.text.x = element_text(angle = 0, hjust = 0.5,size=14),
    axis.text.y = element_text(size = 16),
    axis.title = element_text(size = 24),
    legend.position = "none",
    panel.spacing = unit(0.25, "cm"),
    panel.border = element_rect(color = "grey60", fill = NA, linewidth = 0.5),
    panel.grid.major = element_line(color = "grey90"),
    panel.grid.minor = element_line(color = "grey95"),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    plot.margin = margin(t = 5, r = 5, b = 5, l = 5)
  )

ggsave("summary_missingYears_TO.png", yearmissing_summary, width = 12, height = 6, dpi = 300)

######################## Make combined plot #####################################
combined_plot <- plot_grid(detectionprob_summary,
                           detectionset_summary, yearmissing_summary,
                           labels = c("A", "B", "C"),
                           label_size = 28,
                           label_fontface = "bold",   # make them bold
                           ncol = 1, nrow = 3
)

ggsave("combined_plots_TO.png", combined_plot, width = 14, height = 18, dpi = 300)
