getwd()
setwd("C:/Users/Dell/Desktop/EKÖP/Adatok")

# Install if needed
# install.packages(c("rnaturalearth", "rnaturalearthdata", "sf", "dplyr", "ggplot2"))

library(rnaturalearth)
library(rnaturalearthdata)
library(sf)
library(dplyr)
library(ggplot2)

# ----------------------------
# 1. Load high-quality Europe map
# ----------------------------
europe <- ne_countries(scale = "medium", continent = "Europe", returnclass = "sf")

# ----------------------------
# 2. Countries to highlight
# ----------------------------
cee <- c("Finland", "Poland", "Hungary",
         "Croatia", "Slovenia", "Romania", "Austria")

# ----------------------------
# 3. Add highlight variable
# ----------------------------
europe$highlight <- ifelse(europe$name %in% cee, "Selected", "Other")

# ----------------------------
# 4. Plot beautiful Europe map
# ----------------------------
ggplot(europe) +
  geom_sf(aes(fill = highlight), color = "gray20", size = 0.3) +
  scale_fill_manual(values = c("Selected" = "tomato", "Other" = "lightgray")) +
  coord_sf(xlim = c(-20, 38), ylim = c(35, 70)) +
  theme_void() +
  theme(
    legend.position = "none",
    panel.background = element_rect(fill = "white", color = NA)
  )

ggplot(europe) +
  geom_sf(aes(fill = highlight), color = "gray20", size = 0.3) +
  scale_fill_manual(values = c("Selected" = "#3A5A40", "Other" = "lightgray")) +
  coord_sf(xlim = c(-21, 38), ylim = c(35, 70)) +
  theme_void() +
  theme(
    legend.position = "none",
    panel.background = element_rect(fill = "white", color = NA)
  )

ggplot(europe) +
  geom_sf(aes(fill = highlight), color = "gray20", size = 0.3) +
  scale_fill_manual(values = c("Selected" = "#588157", "Other" = "lightgray")) +
  coord_sf(xlim = c(-21, 38), ylim = c(35, 70)) +
  theme_void() +
  theme(
    legend.position = "none",
    panel.background = element_rect(fill = "white", color = NA)
  )




