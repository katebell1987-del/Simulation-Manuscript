########################### 
# Wed Oct  1 13:20:11 2025 ------------------------------

# Code to make minimum weather and TPC survival plot for count data and TO. (fig 2 MS)

# What should the real estimate of beta be? Full observation (1) for strong weather? 

# Load library
library(ggplot2)
library(grid)
library(ggtext)
library(dplyr)
library(cowplot)
library(ggh4x)
library(gtools)

# set working directory
setwd("~/Dropbox/UNR_Research/Simulation_Model/netlogo_katemod/version2/updated_weather_24/March25/")

###################### Weather Strength ####################################

# read in True betas weather strength and get mean and sd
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

weather_summary <- ggplot(summary_stats, 
                          aes(x = min_effect, 
                              y = mean_beta,
                              shape = Freq,
                              color = TPC,
                              fill = TPC)) +
  geom_point(size = 6, stroke = 1) +
  geom_errorbar(aes(ymin = lower, ymax = upper,color=TPC), width = 0) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "darkgrey") +
  geom_point(aes(x=min_effect+0.025, y = true_beta), color = "black",fill="black",pch=21,size=2) +
  scale_shape_manual(values = shape_map) +
  scale_color_manual(values = tpc_colors) +
  scale_fill_manual(values = tpc_fills) +
  scale_x_continuous(expand = expansion(mult = c(0.075, 0.075))) +
  facet_nested(Freq ~ TPC, scales = "free_y")+
  labs(
    x = "Minimum Survival Probability",
    y = expression("Mean Estimate of " * beta *""),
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
      size = 20,
      face = "bold",
      halign = 0.5,
      fill = "grey95",
      box.color = "black",
      linewidth = 0.5,
      orientation = "left-rotated"
    ),
    axis.text.x = element_text(angle = 45, hjust = 1,size=16),
    axis.text.y = element_text(size = 16),
    axis.title = element_text(size = 24),
    legend.position = "none",
    panel.spacing = unit(0.25, "cm"),
    panel.grid.major = element_line(color = "grey90"),
    panel.grid.minor = element_line(color = "grey95"),
    panel.border = element_rect(color = "grey60", fill = NA, linewidth = 0.5),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    plot.margin = margin(t = 5, r = 5, b = 5, l = 5)
  )

ggsave("summary_weatherstrength_count.png", weather_summary, width = 12, height = 6, dpi = 300)

###################### Weather Strength TO ####################################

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

weather_summary_TO <- ggplot(summary_stats, 
                          aes(x = min_effect, 
                              y = mean_beta,
                              shape = Freq,
                              color = TPC,
                              fill = TPC)) +
  geom_point(size = 6, stroke = 1) +
  geom_errorbar(aes(ymin = lower, ymax = upper,color=TPC), width = 0) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "darkgrey") +
  geom_point(aes(x=min_effect+0.025, y = true_beta), color = "black",fill="black",pch=21,size=2) +
  scale_shape_manual(values = shape_map) +
  scale_color_manual(values = tpc_colors) +
  scale_fill_manual(values = tpc_fills) +
  facet_nested(Freq ~ TPC, scales = "free_y")+
  scale_x_continuous(expand = expansion(mult = c(0.075, 0.075))) +
  labs(
    x = "Minimum Survival Probability",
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
      size = 20,
      face = "bold",
      halign = 0.5,
      fill = "grey95",
      box.color = "black",
      linewidth = 0.5,
      orientation = "left-rotated"
    ),
    axis.text.x = element_text(angle = 45, hjust = 1,size=16),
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

ggsave("summary_weatherstrength_to.png", weather_summary_TO, width = 12, height = 6, dpi = 300)

setwd("~/Dropbox/UNR_Research/Simulation_Model/netlogo_katemod/version2/")

# Get TPC curves
tpc1<-read.csv("version2.2/survival_tpc1.csv",header=F)
colnames(tpc1)<-c("temp","survival")
tpc1$survival<-tpc1$survival/max(tpc1$survival)
tpc1_plot<-ggplot(tpc1) +
  geom_line(aes(x=temp, y=survival), color = "#7F3C8D",linewidth=1) +
  #geom_ribbon(aes(x=temp,ymin = 0, ymax = survival), fill = "#7F3C8D", alpha = 0.3)+
  theme_minimal() +
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        axis.text.y  = element_blank(),
        axis.ticks.y = element_blank(),
        axis.line.y  = element_blank(),
        axis.text.x = element_text(size=16),
        plot.margin = unit(c(t=1,r=1,b=0,l=0),"lines"),
        plot.background = element_rect(fill = "white", color = NA),
        panel.background = element_rect(fill = "white", color = NA)
  )

tpc2<-read.csv("version2.2/survival_tpc2.csv",header=F)
colnames(tpc2)<-c("temp","survival")
tpc2$survival<-tpc2$survival/max(tpc2$survival)
tpc2_plot<-ggplot(tpc2) +
  geom_line(aes(x=temp, y=survival), color = "#3969AC",linewidth=1) +
  theme_minimal() +
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        axis.text.y  = element_blank(),
        axis.ticks.y = element_blank(),
        axis.line.y  = element_blank(),
        axis.text.x = element_text(size=16),
        plot.margin = unit(c(t=1,r=1,b=0,l=0),"lines"),
        plot.background = element_rect(fill = "white", color = NA),
        panel.background = element_rect(fill = "white", color = NA)
  )

tpc3<-read.csv("version2.2/survival_tpc3.csv",header=F)
colnames(tpc3)<-c("temp","survival")
tpc3$survival<-tpc3$survival/max(tpc3$survival)
tpc3_plot<-ggplot(tpc3) +
  geom_line(aes(x=temp, y=survival), color = "#E68310",linewidth=1) +
  theme_minimal() +
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        axis.text.y  = element_blank(),
        axis.ticks.y = element_blank(),
        axis.line.y  = element_blank(),
        axis.text.x = element_text(size=16),
        plot.margin = unit(c(t=1,r=1,b=0,l=0),"lines"),
        plot.background = element_rect(fill = "white", color = NA),
        panel.background = element_rect(fill = "white", color = NA)
  )

tpc4<-read.csv("version2.2/survival_tpc4.csv",header=F)
colnames(tpc4)<-c("temp","survival")
tpc4$survival<-tpc4$survival/max(tpc4$survival)
tpc4_plot<-ggplot(tpc4) +
  theme_minimal() +
  geom_line(aes(x=temp, y=survival), color = "#11A579",linewidth=1) +
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        axis.text.y  = element_blank(),
        axis.ticks.y = element_blank(),
        axis.line.y  = element_blank(),
        axis.text.x = element_text(size=16),
        plot.margin = unit(c(t=1,r=1,b=0,l=0),"lines"),
        plot.background = element_rect(fill = "white", color = NA),
        panel.background = element_rect(fill = "white", color = NA)
  )

library(cowplot)

blank <- ggplot() + theme_void() + theme(
  plot.background = element_rect(fill = "white", color = NA),
  panel.background = element_rect(fill = "white", color = NA))
# Row 1: 4 plots side-by-side
row1 <- plot_grid(
  blank, tpc1_plot, tpc2_plot, tpc3_plot, tpc4_plot, blank,
  #labels = c("TPC 1", "TPC 2", "TPC 3", "TPC 4"),
  #label_size = 14,
  #label_fontface = "bold",
  ncol = 6,
  nrow = 1, 
  bg="white",
  rel_widths = c(0.2, 1, 1, 1, 1,0.1))


# Row 2: single wide plot
row2 <- plot_grid(
  weather_summary
  #labels = "E",          # or whatever label
  #label_size = 14,
  #label_fontface = "bold"
)

# Row 3: single wide plot
row3 <- plot_grid(
  weather_summary_TO
  #labels = "F",
  #label_size = 14,
  #label_fontface = "bold"
)

# Combine rows into final figure
combined_plot <- plot_grid(
  row1,
  row2,
  row3,
  ncol = 1,
  rel_heights = c(0.25, 1, 1),
  labels =c("A","B","C"),
  label_size = 28,
  label_fontface = "bold"
)

ggsave(filename = "minweather_tpc.png", 
       plot = combined_plot, 
       width = 12,  # Adjust width
       height = 16,  # Adjust height
       dpi = 300,
       bg="white")    # Resolution in dots per inch

######################## Make the same plot but add shaded curve under for weather experienced in model ###############################

# First way to do this would be to get the min and maximum values for the days between 100 and (250 + 43(max. LSD for larvae)) = 293. **Actually - this doesnt add anything to wont both but will keep the code.


setwd("~/Dropbox/UNR_Research/Simulation_Model/netlogo_katemod/version2/")

# Read in weather date, and get the values for spring, for the years we use in the model and for good patches
weather<-read.csv("version2.2/tmaxdeg_version2.csv",header=F)
time<-read.csv("~/Dropbox/UNR_Research/Simulation_Model/netlogo_katemod/version2/output_bsrun1_useforweather.txt",header=F,sep=" ") # Just want day and year information so doesn't matter which tpc/run (unless the run didn't finish all the steps)
time_info<-time[-c(1),c(3:4)]
colnames(time_info)<-c("Day","Year")
time_fix<-time_info[time_info$Year>10 & time_info$Year< 51,]
weather_time<-cbind(weather[1:14610,],time_fix) ## do we want to change this to 41 years? which would match the available weather data.
good_patches<-c(275,894,686,756,723,245,765,73,514,653,931,927,722,366,195,847,757,687,176,846,724,465,968) # Make list of good patches and OK patches to use later
ok_patches<-c(479,210,897,308,279,276,652,141,430,755,161,790,246,929,242,367,278,513,935,966,547,759,848,230,331,310,228,515,107,498,689,480,481,861,732,879,691,651,160,240,401,926,1003,725,241,1001,961,212,432,730,499,618,766,964,928,933,1002,791,196,619,654,688,399,194,719,39,38,962,898,731,895,965,934,548,500,860,690,40,799,896,764,466,280,969,309,881,814,789,274,798,960,333,108,229,685,792,721,930,882,142,464,72,811,162,800,845,967,209,365,620,400,893, 106,175,431,244,720,892,549,880,74,177,758,813,932,812,143,332,859,211)
all_patches<-c(good_patches,ok_patches)
order_all_patches<-sort(all_patches)
order_good_patches<-sort(good_patches)
weather_patches<-as.data.frame(matrix(NA,nrow=1,ncol=4))
colnames(weather_patches)<-c("Year","Min","Max","Site")
for (i in 1:23){
  weather_justsummer<-weather_time[weather_time$Day>=150 & weather_time$Day<=300,c(which(order_all_patches==order_good_patches[i]),155)]
  summary_weather<-aggregate(weather_justsummer[,1],list(weather_justsummer[,2]),FUN=min)
  max<-aggregate(weather_justsummer[,1],list(weather_justsummer[,2]),FUN=max)
  summary_weather<-cbind(summary_weather,max[,2])
  summary_weather<-cbind(summary_weather,rep(order_good_patches[i],40))
  colnames(summary_weather)<-c("Year","Min","Max", "Site")
  weather_patches<-rbind(weather_patches,summary_weather)
}
weather_patches<-weather_patches[-c(1),]

min<-min(weather_patches$Min)
max<-max(weather_patches$Max)

tpc1_plot<-ggplot(tpc1) +
  geom_line(aes(x=temp, y=survival), color = "#7F3C8D",linewidth=1) +
  geom_ribbon(data = tpc1[tpc1$temp >= min & tpc1$temp <= max, ],aes(x=temp,ymin = 0, ymax = survival),fill = "#7F3C8D",alpha = 0.3)+
  theme_minimal() +
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        axis.text.y  = element_blank(),
        axis.ticks.y = element_blank(),
        axis.line.y  = element_blank(),
        axis.text.x = element_text(size=14),
        plot.margin = unit(c(t=1,r=1,b=0,l=0),"lines"),
        plot.background = element_rect(fill = "white", color = NA),
        panel.background = element_rect(fill = "white", color = NA)
  )

tpc2_plot<-ggplot(tpc2) +
  geom_line(aes(x=temp, y=survival), color = "#3969AC",linewidth=1) +
  geom_ribbon(data = tpc2[tpc2$temp >= min & tpc2$temp <= max, ],aes(x=temp,ymin = 0, ymax = survival),fill = "#3969AC",alpha = 0.3)+
  theme_minimal() +
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        axis.text.y  = element_blank(),
        axis.ticks.y = element_blank(),
        axis.line.y  = element_blank(),
        axis.text.x = element_text(size=14),
        plot.margin = unit(c(t=1,r=1,b=0,l=0),"lines"),
        plot.background = element_rect(fill = "white", color = NA),
        panel.background = element_rect(fill = "white", color = NA)
  )

tpc3_plot<-ggplot(tpc3) +
  geom_line(aes(x=temp, y=survival), color = "#E68310",linewidth=1) +
  geom_ribbon(data = tpc3[tpc3$temp >= min & tpc3$temp <= max, ],aes(x=temp,ymin = 0, ymax = survival),fill = "#E68310",alpha = 0.3)+
  theme_minimal() +
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        axis.text.y  = element_blank(),
        axis.ticks.y = element_blank(),
        axis.line.y  = element_blank(),
        axis.text.x = element_text(size=16),
        plot.margin = unit(c(t=1,r=1,b=0,l=0),"lines"),
        plot.background = element_rect(fill = "white", color = NA),
        panel.background = element_rect(fill = "white", color = NA)
  )

tpc4_plot<-ggplot(tpc4) +
  theme_minimal() +
  geom_line(aes(x=temp, y=survival), color = "#11A579",linewidth=1) +
  geom_ribbon(data = tpc4[tpc4$temp >= min & tpc4$temp <= max, ],aes(x=temp,ymin = 0, ymax = survival),fill = "#11A579",alpha = 0.3)+
  theme(panel.grid = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        axis.text.y  = element_blank(),
        axis.ticks.y = element_blank(),
        axis.line.y  = element_blank(),
        axis.text.x = element_text(size=16),
        plot.margin = unit(c(t=1,r=1,b=0,l=0),"lines"),
        plot.background = element_rect(fill = "white", color = NA),
        panel.background = element_rect(fill = "white", color = NA)
  )
