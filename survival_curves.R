# # Tue Sep 30 15:26:29 2025 ------------------------------

#(ts then shift + tab)
library(ggplot2)
#install.packages("gridExtra")
library(gridExtra)

setwd("~/Dropbox/UNR_Research/Simulation_Model/netlogo_katemod/version2/")

# Get TPC curves
tpc1<-read.csv("version2.2/survival_tpc1.csv",header=F)
colnames(tpc1)<-c("temp","survival")
tpc1$survival<-tpc1$survival/max(tpc1$survival)
tpc1_plot<-ggplot(tpc1) +
  geom_line(aes(x=temp, y=survival), color = "#7F3C8D",linewidth=1) +
  theme_minimal() +
  theme(panel.grid.major.y = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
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
  theme(panel.grid.major.y = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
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
  theme(panel.grid.major.y = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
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
  theme(panel.grid.major.y = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        plot.margin = unit(c(t=1,r=1,b=0,l=0),"lines"),
        plot.background = element_rect(fill = "white", color = NA),
        panel.background = element_rect(fill = "white", color = NA)
  )

combined_plot <- plot_grid(
  tpc1_plot, tpc2_plot, tpc3_plot, tpc4_plot,
  labels = c("TPC 1", "TPC 2", "TPC 3", "TPC 4"),
  label_size = 14,
  label_fontface = "bold",   # make them bold
  ncol = 1, nrow = 4,
  align = "hv"
)

ggsave("tpc_curves.png", combined_plot, width = 10, height = 12, dpi = 300)
