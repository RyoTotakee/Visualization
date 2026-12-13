#!/usr/bin/env Rscript
# Crop yield change within each crop x basin against that unit's own crop area change (MITI_PROT vs MITI, target year):
# where a crop expands its yield falls, where it contracts its yield rises.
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
output_root <- file.path(project_dir, "output", paste0("publication_figures_", data_version, if (target_year != 2100L) paste0("_", target_year) else ""))
dir.create(file.path(output_root, "scenario_messages"), showWarnings = FALSE, recursive = TRUE)
igdx(path.expand("~/gams39.3_linux_x64_64_sfx"), silent = TRUE)
theme_set(theme_classic(base_size = 11))

alpha_file <- file.path(project_dir, "data", data_version, "ALPHA", "all_scenario_World.gdx")
scenarios <- c(MITI = "SSP2_600C_2020NDC_NoCC_LandInt_global2", MITI_PROT = "SSP2_protect_600C_2020NDC_NoCC_LandInt_global2")
crops <- c("wht", "rce", "crl", "mze", "str", "sgr", "ocr", "pls", "nut", "vgt", "frt", "stm", "spc")
read_unit <- function(symbol) {
  rgdx.param(alpha_file, symbol) %>%
    filter(SCENARIO %in% scenarios, as.integer(as.character(Y)) == target_year, c %in% crops) %>%
    transmute(state = names(scenarios)[match(SCENARIO, scenarios)], crop = as.character(c),
              basin = as.character(bas), country = as.character(cty), value = as.numeric(.data[[symbol]]))
}
units <- read_unit("yldBas_load") %>% rename(yield = value) %>%
  inner_join(read_unit("qlBas_load") %>% rename(area = value), by = c("state", "crop", "basin", "country")) %>%
  pivot_wider(names_from = state, values_from = c(yield, area)) %>%
  filter(area_MITI > 1, area_MITI_PROT > 1, yield_MITI > 0, yield_MITI_PROT > 0) %>%
  mutate(yield_change = 100 * (yield_MITI_PROT / yield_MITI - 1),
         area_change = 100 * (area_MITI_PROT / area_MITI - 1),
         area_class = cut(area_change, c(-Inf, -5, -1, 1, 5, Inf),
                          labels = c("Shrinks\n> 5%", "Shrinks\n1-5%", "About\nthe same", "Grows\n1-5%", "Grows\n> 5%")))
classes <- units %>%
  group_by(area_class) %>%
  summarise(yield_change = weighted.mean(yield_change, area_MITI), area_mha = sum(area_MITI) / 1000, .groups = "drop")
write.csv(classes, file.path(output_root, "source_data", "yield_area_response.csv"), row.names = FALSE)

plot <- ggplot(classes, aes(area_class, yield_change, fill = yield_change > 0)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
  geom_col(width = .6) +
  geom_text(aes(label = sprintf("%+.1f%%", yield_change), vjust = ifelse(yield_change >= 0, -0.4, 1.3)), size = 3.4) +
  scale_y_continuous(expand = expansion(mult = .15)) +
  scale_fill_manual(values = c(`TRUE` = "#2166AC", `FALSE` = "#C75C40"), guide = "none") +
  labs(x = "Change in the crop's area in the basin", y = "Crop yield change in the basin (%)",
       title = "Where a crop expands, its yield falls;\nwhere it shrinks, its yield rises",
       subtitle = sprintf("Each crop in each basin, MITI_PROT vs MITI, %d\n(mean weighted by crop area)", target_year))
ggsave(file.path(output_root, "scenario_messages", "yield_area_response.png"), plot, width = 6.2, height = 4.3, units = "in", dpi = 220, bg = "white")
ggsave(file.path(output_root, "scenario_messages", "yield_area_response.pdf"), plot, width = 6.2, height = 4.3, units = "in", device = cairo_pdf, bg = "white")
