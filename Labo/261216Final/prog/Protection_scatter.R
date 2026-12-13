#!/usr/bin/env Rscript
# Each basin: share of its land that protection adds (PLUM LANDROOM PROT, MITI_PROT minus MITI, over LAND) against the change in
# its crop production (MITI_PROT / MITI - 1), target year. Point size: production without protection. Colour: cropland room left
# under protection (PLUM LANDROOM CROP) against the cropland needed without protection. Protection data from PLUM iteration 1,
# the room ALPHA iteration 2 used. Crops in dry matter.
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(gdxrrw)
  library(scales)
})

script_path <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))
project_dir <- dirname(dirname(script_path))
data_version <- Sys.getenv("DATA_VERSION", "261209")
target_year <- as.integer(Sys.getenv("TARGET_YEAR", "2100"))
data_dir <- file.path(project_dir, "data", data_version)
output_dir <- file.path(project_dir, "output", paste0("publication_figures_", data_version), "protection_displacement")
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
igdx(path.expand("~/gams39.3_linux_x64_64_sfx"), silent = TRUE)
theme_set(theme_classic(base_size = 11))

alpha_file <- file.path(data_dir, "ALPHA", "all_scenario_World.gdx")
plum_file <- file.path(data_dir, "PLUM", "Mergedcomparison.gdx")
scenarios <- c(MITI = "SSP2_600C_2020NDC_NoCC_LandInt_global2", MITI_PROT = "SSP2_protect_600C_2020NDC_NoCC_LandInt_global2")
crops <- c("wht", "rce", "crl", "mze", "str", "sgr", "ocr", "pls", "nut", "vgt", "frt", "stm", "spc")
dm <- c(wht = .87, rce = .87, crl = .885, mze = .86, str = .25, sgr = .25, ocr = .545, pls = .9, nut = .939, vgt = .13, frt = .171, stm = .951, spc = .321)
y_limit <- 40

read_basin <- function(symbol, cols) {
  x <- rgdx.param(alpha_file, symbol)
  names(x) <- c("scenario", cols, "value")
  x %>% filter(scenario %in% scenarios, as.integer(as.character(year)) == target_year) %>%
    mutate(state = names(scenarios)[match(scenario, scenarios)], basin = as.character(basin), country = as.character(country))
}
production <- read_basin("qsBas_load", c("crop", "basin", "country", "year")) %>%
  filter(crop %in% crops) %>% mutate(value = value * dm[as.character(crop)] / 1000) %>%
  group_by(state, basin, country) %>% summarise(production = sum(value), .groups = "drop") %>%
  pivot_wider(names_from = state, values_from = production, values_fill = 0, names_prefix = "production_")
cropland <- read_basin("qlCro_load", c("basin", "country", "year")) %>%
  filter(state == "MITI") %>% transmute(basin, country, cropland_MITI = value)

plum_scenarios <- sub("global2", "global1", scenarios)
room <- rgdx.param(plum_file, "LANDROOM")
names(room) <- c("scenario", "region", "year", "item", "value")
room <- room %>% filter(scenario %in% plum_scenarios, as.integer(as.character(year)) == target_year, item %in% c("LAND", "PROT", "CROP")) %>%
  mutate(state = names(scenarios)[match(scenario, plum_scenarios)], region = as.character(region),
         country = substr(region, 1, 3), basin = substr(region, 5, 8)) %>%
  select(state, country, basin, item, value) %>%
  pivot_wider(names_from = c(state, item), values_from = value, values_fill = 0) %>%
  transmute(country, basin, protected_added = pmax(0, (MITI_PROT_PROT - MITI_PROT) / pmax(MITI_PROT_LAND, 1)), room_PROT = MITI_PROT_CROP)

basins <- production %>% inner_join(cropland, by = c("basin", "country")) %>% inner_join(room, by = c("country", "basin")) %>%
  filter(production_MITI > 0, cropland_MITI > 0) %>%
  mutate(change = 100 * (production_MITI_PROT / production_MITI - 1),
         room = factor(if_else(room_PROT >= 2 * cropland_MITI, "At least twice the cropland needed", "Less than twice the cropland needed"),
                       c("Less than twice the cropland needed", "At least twice the cropland needed")))
write.csv(basins, file.path(output_dir, "fig7_protection_scatter.csv"), row.names = FALSE)

fig7 <- ggplot(basins, aes(100 * protected_added, pmax(-y_limit, pmin(y_limit, change)))) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
  geom_point(aes(size = production_MITI, colour = room), alpha = .65) +
  scale_colour_manual(values = c(`Less than twice the cropland needed` = "#C75C40", `At least twice the cropland needed` = "#2166AC"),
                      name = "Land left for cropland\nunder protection") +
  scale_size_area(max_size = 9, name = "Crop production\nwithout protection\n(Mt DM)") +
  scale_y_continuous(limits = c(-y_limit, y_limit)) +
  labs(x = "Share of the basin's land that protection adds (%)", y = "Crop production, protection vs no protection (%)",
       title = sprintf("Protection and crop production by basin, %d", target_year),
       subtitle = sprintf("Each point is a basin; changes beyond ±%d%% are drawn at the edge", y_limit)) +
  guides(colour = guide_legend(override.aes = list(size = 4)))
ggsave(file.path(output_dir, "fig7_protection_scatter.png"), fig7, width = 8, height = 5.2, dpi = 220, bg = "white")
