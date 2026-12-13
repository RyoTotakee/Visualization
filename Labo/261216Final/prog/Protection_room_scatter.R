#!/usr/bin/env Rscript
# Production leaves where protection leaves little land and moves to where land is left (MITI_PROT vs MITI, target year).
# x: cropland room under protection (PLUM LANDROOM CROP, iteration 1, the room ALPHA iteration 2 used) over the cropland needed
#    without protection (ALPHA qlCro, MITI); y: crop production change (DM). Each point a basin (fig 8) or a country (fig 9);
#    size: production without protection; diamonds: change of the total of each room class.
# Reads fig7_protection_scatter.csv written by Protection_scatter.R.
suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
})

script_path <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))
project_dir <- dirname(dirname(script_path))
data_version <- Sys.getenv("DATA_VERSION", "261209")
target_year <- as.integer(Sys.getenv("TARGET_YEAR", "2100"))
output_dir <- file.path(project_dir, "output", paste0("publication_figures_", data_version), "protection_displacement")
theme_set(theme_classic(base_size = 11))
y_limit <- 40
breaks <- c(0, 1.1, 1.5, 2, 4, Inf)
class_mid <- c(1.05, 1.3, 1.75, 2.8, 6)

basins <- read.csv(file.path(output_dir, "fig7_protection_scatter.csv")) %>%
  mutate(ratio = room_PROT / cropland_MITI) %>% filter(ratio > 0)
countries <- basins %>% group_by(country) %>%
  summarise(production_MITI = sum(production_MITI), production_MITI_PROT = sum(production_MITI_PROT),
            room_PROT = sum(room_PROT), cropland_MITI = sum(cropland_MITI), .groups = "drop") %>%
  mutate(ratio = room_PROT / cropland_MITI, change = 100 * (production_MITI_PROT / production_MITI - 1))

draw <- function(points, unit) {
  classes <- points %>% mutate(class = cut(ratio, breaks)) %>% group_by(class) %>%
    summarise(change = 100 * (sum(production_MITI_PROT) / sum(production_MITI) - 1), .groups = "drop") %>%
    mutate(ratio = class_mid[as.integer(class)])
  ggplot(points, aes(ratio, pmax(-y_limit, pmin(y_limit, change)))) +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
    geom_vline(xintercept = 1, colour = "grey50", linewidth = .3, linetype = "dashed") +
    geom_point(aes(size = production_MITI), colour = "#2166AC", alpha = .45) +
    geom_point(data = classes, aes(ratio, change), shape = 18, size = 4.5, colour = "black") +
    geom_line(data = classes, aes(ratio, change), colour = "black", linewidth = .5) +
    scale_x_log10(breaks = c(.5, 1, 2, 4, 10, 30), labels = c("0.5", "1", "2", "4", "10", "30")) +
    scale_size_area(max_size = 9, name = "Crop production\nwithout protection\n(Mt DM)") +
    scale_y_continuous(limits = c(-y_limit, y_limit)) +
    labs(x = "Land left for cropland under protection / cropland needed without protection (log scale)",
         y = "Crop production, protection vs no protection (%)",
         title = sprintf("Production leaves where protection leaves little land, %d", target_year),
         subtitle = sprintf("Each point a %s; diamonds: total of each group; beyond ±%d%% drawn at the edge", unit, y_limit))
}
ggsave(file.path(output_dir, "fig8_room_scatter_basins.png"), draw(basins, "basin"), width = 8.4, height = 5.2, dpi = 220, bg = "white")
ggsave(file.path(output_dir, "fig9_room_scatter_countries.png"), draw(countries, "country"), width = 8.4, height = 5.2, dpi = 220, bg = "white")
write.csv(countries, file.path(output_dir, "fig9_room_scatter_countries.csv"), row.names = FALSE)
