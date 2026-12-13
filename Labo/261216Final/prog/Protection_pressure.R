#!/usr/bin/env Rscript
# Land pressure that protection adds, against the change in crop production (MITI_PROT vs MITI, target year).
# Land pressure = cropland needed without protection (ALPHA qlCro, MITI) / land available for cropland (PLUM LANDROOM CROP).
# Protection only lowers the land available, so the increase in pressure (PROT - MITI, percentage points) comes from protection alone.
# LANDROOM from PLUM iteration 1, the room ALPHA iteration 2 used. Each point a basin (fig 10) or a country (fig 11);
# size: production without protection; diamonds: change of the total of each pressure group.
# Reads fig7_protection_scatter.csv written by Protection_scatter.R.
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(gdxrrw)
})

script_path <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))
project_dir <- dirname(dirname(script_path))
data_version <- Sys.getenv("DATA_VERSION", "261209")
target_year <- as.integer(Sys.getenv("TARGET_YEAR", "2100"))
data_dir <- file.path(project_dir, "data", data_version)
output_dir <- file.path(project_dir, "output", paste0("publication_figures_", data_version), "protection_displacement")
igdx(path.expand("~/gams39.3_linux_x64_64_sfx"), silent = TRUE)
theme_set(theme_classic(base_size = 11))
y_limit <- 40
x_limit <- 60
breaks <- c(-Inf, 2, 5, 10, 20, Inf)
class_mid <- c(1, 3.5, 7.5, 15, 35)

room <- rgdx.param(file.path(data_dir, "PLUM", "Mergedcomparison.gdx"), "LANDROOM")
names(room) <- c("scenario", "region", "year", "item", "value")
room_miti <- room %>%
  filter(scenario == "SSP2_600C_2020NDC_NoCC_LandInt_global1", as.integer(as.character(year)) == target_year, item == "CROP") %>%
  transmute(country = substr(as.character(region), 1, 3), basin = substr(as.character(region), 5, 8), room_MITI = value)
basins <- read.csv(file.path(output_dir, "fig7_protection_scatter.csv")) %>%
  inner_join(room_miti, by = c("country", "basin")) %>%
  filter(room_PROT > 0, room_MITI > 0) %>%
  mutate(pressure_increase = 100 * cropland_MITI / room_PROT - 100 * cropland_MITI / room_MITI)
countries <- basins %>% group_by(country) %>%
  summarise(production_MITI = sum(production_MITI), production_MITI_PROT = sum(production_MITI_PROT),
            cropland_MITI = sum(cropland_MITI), room_MITI = sum(room_MITI), room_PROT = sum(room_PROT), .groups = "drop") %>%
  mutate(change = 100 * (production_MITI_PROT / production_MITI - 1),
         pressure_increase = 100 * cropland_MITI / room_PROT - 100 * cropland_MITI / room_MITI)
write.csv(basins, file.path(output_dir, "fig10_pressure_basins.csv"), row.names = FALSE)
write.csv(countries, file.path(output_dir, "fig11_pressure_countries.csv"), row.names = FALSE)

draw <- function(points, unit) {
  classes <- points %>% mutate(class = cut(pressure_increase, breaks)) %>% group_by(class) %>%
    summarise(change = 100 * (sum(production_MITI_PROT) / sum(production_MITI) - 1), .groups = "drop") %>%
    mutate(pressure_increase = class_mid[as.integer(class)])
  ggplot(points, aes(pmin(x_limit, pressure_increase), pmax(-y_limit, pmin(y_limit, change)))) +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
    geom_point(aes(size = production_MITI), colour = "#2166AC", alpha = .45) +
    geom_point(data = classes, aes(pressure_increase, change), shape = 18, size = 4.5, colour = "black") +
    geom_line(data = classes, aes(pressure_increase, change), colour = "black", linewidth = .5) +
    scale_size_area(max_size = 9, name = "Crop production\nwithout protection\n(Mt DM)") +
    scale_x_continuous(limits = c(0, x_limit)) +
    scale_y_continuous(limits = c(-y_limit, y_limit)) +
    labs(x = "Land pressure added by protection (percentage points)",
         y = "Crop production, protection vs no protection (%)",
         title = sprintf("Where protection raises land pressure, crop production leaves, %d", target_year),
         subtitle = sprintf("Pressure = cropland needed / land available for it; points: %ss; diamonds: total of each group", unit))
}
ggsave(file.path(output_dir, "fig10_pressure_basins.png"), draw(basins, "basin"), width = 8.4, height = 5.2, dpi = 220, bg = "white")
ggsave(file.path(output_dir, "fig11_pressure_countries.png"), draw(countries, "country"), width = 8.4, height = 5.2, dpi = 220, bg = "white")
