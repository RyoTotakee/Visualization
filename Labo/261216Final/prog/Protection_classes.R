#!/usr/bin/env Rscript
# Basins grouped by the share of their land that protection adds (PLUM LANDROOM PROT, MITI_PROT minus MITI, over LAND):
# change in crop production and cropland (fig 5) and in the cropland rent (fig 6), MITI_PROT vs MITI, target year.
# Protected share from PLUM iteration 1, the room ALPHA iteration 2 used. Crops in dry matter.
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
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
igdx(path.expand("~/gams39.3_linux_x64_64_sfx"), silent = TRUE)
theme_set(theme_classic(base_size = 11))

alpha_file <- file.path(data_dir, "ALPHA", "all_scenario_World.gdx")
plum_file <- file.path(data_dir, "PLUM", "Mergedcomparison.gdx")
scenarios <- c(MITI = "SSP2_600C_2020NDC_NoCC_LandInt_global2", MITI_PROT = "SSP2_protect_600C_2020NDC_NoCC_LandInt_global2")
crops <- c("wht", "rce", "crl", "mze", "str", "sgr", "ocr", "pls", "nut", "vgt", "frt", "stm", "spc")
dm <- c(wht = .87, rce = .87, crl = .885, mze = .86, str = .25, sgr = .25, ocr = .545, pls = .9, nut = .939, vgt = .13, frt = .171, stm = .951, spc = .321)
classes <- c("< 5%", "5-15%", "15-30%", "> 30%")
col_lost <- "#C75C40"
col_gained <- "#2166AC"

read_basin <- function(symbol, cols) {
  x <- rgdx.param(alpha_file, symbol)
  names(x) <- c("scenario", cols, "value")
  x %>% filter(scenario %in% scenarios, as.integer(as.character(year)) == target_year) %>%
    mutate(state = names(scenarios)[match(scenario, scenarios)], basin = as.character(basin), country = as.character(country))
}
production <- read_basin("qsBas_load", c("crop", "basin", "country", "year")) %>%
  filter(crop %in% crops) %>% mutate(value = value * dm[as.character(crop)]) %>%
  group_by(state, basin, country) %>% summarise(production = sum(value), .groups = "drop")
cropland <- read_basin("qlCro_load", c("basin", "country", "year")) %>% select(state, basin, country, cropland = value)
rent <- read_basin("plCro_load", c("basin", "country", "year")) %>% select(state, basin, country, rent = value)
basin <- production %>% full_join(cropland, by = c("state", "basin", "country")) %>% full_join(rent, by = c("state", "basin", "country")) %>%
  mutate(across(c(production, cropland, rent), ~ coalesce(.x, 0))) %>%
  pivot_wider(names_from = state, values_from = c(production, cropland, rent))

plum_scenarios <- sub("global2", "global1", scenarios)
room <- rgdx.param(plum_file, "LANDROOM")
names(room) <- c("scenario", "region", "year", "item", "value")
room <- room %>% filter(scenario %in% plum_scenarios, as.integer(as.character(year)) == target_year, item %in% c("LAND", "PROT")) %>%
  mutate(state = names(scenarios)[match(scenario, plum_scenarios)], region = as.character(region),
         country = substr(region, 1, 3), basin = substr(region, 5, 8)) %>%
  select(state, country, basin, item, value) %>%
  pivot_wider(names_from = c(state, item), values_from = value, values_fill = 0) %>%
  transmute(country, basin, protected_added = pmax(0, (MITI_PROT_PROT - MITI_PROT) / pmax(MITI_PROT_LAND, 1)))

by_class <- basin %>% inner_join(room, by = c("country", "basin")) %>%
  filter(rent_MITI > 0) %>%
  mutate(class = factor(cut(protected_added, c(-Inf, .05, .15, .3, Inf), labels = classes), classes)) %>%
  group_by(class) %>%
  summarise(basins = n(),
            `Crop production` = 100 * (sum(production_MITI_PROT) / sum(production_MITI) - 1),
            Cropland = 100 * (sum(cropland_MITI_PROT) / sum(cropland_MITI) - 1),
            rent = 100 * weighted.mean(rent_MITI_PROT / rent_MITI - 1, cropland_MITI), .groups = "drop")
write.csv(by_class, file.path(output_dir, "fig5_6_protection_classes.csv"), row.names = FALSE)

x_label <- "Share of the basin's land that protection adds"
fig5_data <- by_class %>% select(class, `Crop production`, Cropland) %>% pivot_longer(-class, names_to = "measure", values_to = "change")
fig5 <- ggplot(fig5_data, aes(class, change, fill = change > 0)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
  geom_col(width = .6) +
  facet_wrap(~measure) +
  scale_fill_manual(values = c(`TRUE` = col_gained, `FALSE` = col_lost), guide = "none") +
  labs(x = x_label, y = "Protection minus no protection (%)",
       title = sprintf("The more land protection takes, the more crop production leaves, %d", target_year),
       subtitle = "Basins grouped by the protected share added; change of the group total") +
  theme(strip.background = element_blank(), strip.text = element_text(face = "bold"))
ggsave(file.path(output_dir, "fig5_production_by_protection_class.png"), fig5, width = 7.2, height = 4.4, dpi = 220, bg = "white")

fig6 <- ggplot(by_class, aes(class, rent)) +
  geom_col(width = .6, fill = col_lost) +
  geom_text(aes(label = sprintf("%+.0f%%", rent)), vjust = -0.4, size = 3.4) +
  scale_y_continuous(expand = expansion(mult = c(0, .12))) +
  labs(x = x_label, y = "Cropland rent, protection minus no protection (%)",
       title = sprintf("Protection makes cropland dearer where it takes more land, %d", target_year),
       subtitle = "Basins grouped by the protected share added; mean weighted by cropland")
ggsave(file.path(output_dir, "fig6_rent_by_protection_class.png"), fig6, width = 7.4, height = 4.4, dpi = 220, bg = "white")
