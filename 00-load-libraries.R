library(here)
library(tidyverse)
library(janitor)
library(ggplot2)
library(RColorBrewer)
library(clipr)

library(conflicted)
conflict_prefer("select", "dplyr") # (need to use raster::select for rasters)
conflict_prefer("filter", "dplyr")

# load ARTIS colors

region6_palette <- c(
  "#741A32", # maroon
  "#B34232", # burnt orange
  "#D38F35", #  orange
  "#D4B95F", # khaki
  "#4FA2A2", # teal
  "#114F59" # dark teal
)

artis_palette <- colorRampPalette(region6_palette)
#scales::show_col(artis_palette(30))
scales::show_col(region6_palette)
rm(region6_palette)

