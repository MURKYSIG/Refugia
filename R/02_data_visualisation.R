# Header ----------------------------------------------------------------
# Project: Refugia
# File name: 02_data_visualisation.R
# Last updated: 2026-09-23
# Author: Lewis A. Jones; Danijela Dimitrijevic
# Email: LewisA.Jones@outlook.com; danijela.dimitrijevic@fau.de
# Repository: https://github.com/MURKYSIG/Refugia

# Load libraries --------------------------------------------------------
library(ggplot2)
library(grid)
library(ggpubr)
library(deeptime)

# Load data -------------------------------------------------------------
# Get geological periods
periods <- data.frame(deeptime::periods)
# Filter to Ordovician and younger
periods <- subset(periods, max_age <= 486.850)
# Load reef counts
reef <- read.csv("data/reef_counts.csv")
# Load collection counts
coll <- read.csv("data/collection_counts.csv")
# Load genus counts
genus <- read.csv("data/genus_counts.csv")

# Setup plot data -------------------------------------------------------
# Define xlim for plotting
xlim <- c(486.850, 2.5800)
# Define events for plotting
events <- data.frame(time = c(445, 372.1500, 260, 252, 201, 179.45, 117.3, 94, 66, 56),
                     text = c("LOME", "F/F", "G/L", "P/T", "T/J", "TOAE", "OAE1a", 
                              "OAE2", "K/Pg", "PETM"),
                     text_pos = c(445, 372.1500, 260, 252, 201, 179.45, 117.3, 94, 66, 56))
# Define colours
cols <- c("#e59c2d", "#aad3cb", "#1a95b4", "#bcbddc")
labels <- c("Brown mesophotic", "Euphotic", "Blue mesophotic", "Unknown")
# Set levels
reef$photic <- factor(x = reef$photic, levels = c("Brown mesophotic", 
                                                  "Euphotic", 
                                                  "Blue mesophotic",
                                                  "Unknown"))
coll$photic <- factor(x = coll$photic, levels = c("Brown mesophotic", 
                                                  "Euphotic", 
                                                  "Blue mesophotic",
                                                  "Unknown"))
genus$photic <- factor(x = genus$photic, levels = c("Brown mesophotic", 
                                                    "Euphotic", 
                                                    "Blue mesophotic",
                                                    "Unknown"))

# Reef plots -------------------------------------------------------------
# Create counts plot
reef_counts <- ggplot() +
  geom_rect(data = periods, 
            aes(xmin = max_age, xmax = min_age, ymin = -Inf, ymax = Inf),
            fill = rep(c("grey95", "white"), length.out = nrow(periods))) +
  geom_bar(data = reef, aes(x = mid_ma, y = n, fill = photic),
           position = "stack", stat = "identity", colour = "black", 
           width = reef$duration_myr, linewidth = 0.25) +
  geom_vline(data = events, aes(xintercept = time), 
             linetype = 1, colour = "red") +
  geom_label(data = events, aes(x = time, y = Inf, label = text), 
             vjust = 0.5, hjust = -0.5,
             fill = "white", size = 2, angle = 270) +
  scale_fill_manual(values = cols,
                    labels = labels) +
  scale_x_reverse(limits = xlim) +
  ylab("Number of reef sites") + 
  xlab("") +
  theme_bw() +
  theme(legend.position = "none",
        legend.title = element_blank(),
        panel.grid = element_blank()) +
  coord_geo(height = unit(1.25, "line"), fill = "grey80", lab_color = "black")

# Create proportion plot
reef_prop <- ggplot() +
  geom_rect(data = periods, 
            aes(xmin = max_age, xmax = min_age, ymin = -Inf, ymax = Inf),
            fill = rep(c("grey95", "white"), length.out = nrow(periods))) +
  geom_bar(data = reef, aes(x = mid_ma, y = n, fill = photic),
           position = "fill", stat = "identity", colour = "black", 
           width = reef$duration_myr, linewidth = 0.25) +
  geom_vline(data = events, aes(xintercept = time), 
             linetype = 1, colour = "red") +
  scale_fill_manual(values = cols,
                    labels = labels) +
  scale_x_reverse(limits = xlim) +
  ylab("Proportion of reef sites") + 
  xlab("Time (Ma)") +
  theme_bw() +
  theme(legend.position = "bottom",
        legend.title = element_blank(),
        panel.grid = element_blank()) +
  coord_geo(height = unit(1.25, "line"), fill = "grey80", lab_color = "black")

# Collection plots ------------------------------------------------------

# Create counts plot
coll_counts <- ggplot() +
  geom_rect(data = periods, 
            aes(xmin = max_age, xmax = min_age, ymin = -Inf, ymax = Inf),
            fill = rep(c("grey95", "white"), length.out = nrow(periods))) +
  geom_bar(data = coll, aes(x = mid_ma, y = n, fill = photic),
           position = "stack", stat = "identity", colour = "black", 
           width = coll$duration_myr, linewidth = 0.25) +
  geom_vline(data = events, aes(xintercept = time), 
             linetype = 1, colour = "red") +
  geom_label(data = events, aes(x = time, y = Inf, label = text), 
             vjust = 0.5, hjust = -0.5,
             fill = "white", size = 2, angle = 270) +
  scale_fill_manual(values = cols,
                    labels = labels) +
  scale_x_reverse(limits = xlim) +
  ylab("Number of collections") + 
  xlab("") +
  theme_bw() +
  theme(legend.position = "none",
        legend.title = element_blank(),
        panel.grid = element_blank()) +
  coord_geo(height = unit(1.25, "line"), fill = "grey80", lab_color = "black")

# Create proportion plot
coll_prop <- ggplot() +
  geom_rect(data = periods, 
            aes(xmin = max_age, xmax = min_age, ymin = -Inf, ymax = Inf),
            fill = rep(c("grey95", "white"), length.out = nrow(periods))) +
  geom_bar(data = coll, aes(x = mid_ma, y = n, fill = photic),
           position = "fill", stat = "identity", colour = "black", 
           width = coll$duration_myr, linewidth = 0.25) +
  geom_vline(data = events, aes(xintercept = time), 
             linetype = 1, colour = "red") +
  scale_fill_manual(values = cols,
                    labels = labels) +
  scale_x_reverse(limits = xlim) +
  ylab("Proportion of collections") + 
  xlab("Time (Ma)") +
  theme_bw() +
  theme(legend.position = "bottom",
        legend.title = element_blank(),
        panel.grid = element_blank()) +
  coord_geo(height = unit(1.25, "line"), fill = "grey80", lab_color = "black")


# Diversity plot --------------------------------------------------------

div <- ggplot() +
  geom_rect(data = periods, 
            aes(xmin = max_age, xmax = min_age, ymin = -Inf, ymax = Inf),
            fill = rep(c("grey95", "white"), length.out = nrow(periods))) +
  geom_bar(data = genus, aes(x = mid_ma, y = genus_counts, fill = photic),
           position = "stack", stat = "identity", colour = "black", 
           width = coll$duration_myr, linewidth = 0.25) +
  geom_vline(data = events, aes(xintercept = time), 
             linetype = 1, colour = "red") +
  geom_label(data = events, aes(x = time, y = Inf, label = text), 
             vjust = 0.5, hjust = -0.5,
             fill = "white", size = 2, angle = 270) +
  scale_fill_manual(values = cols,
                    labels = labels) +
  scale_x_reverse(limits = xlim) +
  ylab("Number of genera") + 
  xlab("Time (Ma)") +
  theme_bw() +
  theme(legend.position = "bottom",
        legend.title = element_blank(),
        panel.grid = element_blank()) +
  coord_geo(height = unit(1.25, "line"), fill = "grey80", lab_color = "black")

# Arrange plots ---------------------------------------------------------
p <- ggarrange(reef_counts, coll_counts, div, labels = "AUTO", ncol = 1, align = "hv",
               legend = "bottom",
               legend.grob = get_legend(div))
# Save
ggsave("figures/counts.pdf", plot = p, 
       scale = 1.25,
       dpi = 600, width = 180, height = 210, units = "mm", bg = "white")

