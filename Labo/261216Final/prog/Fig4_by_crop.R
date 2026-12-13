#!/usr/bin/env Rscript
# Figure 4 by major crop (MITI_PROT vs MITI, target year): a) basin yield change, b) production change by region split into
# area and yield (same midpoint split as Figure 4d). From ALPHA basin production (qsBas) and physical area (qlBas).
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(patchwork)
  library(gdxrrw)
  library(sf)
  library(rnaturalearth)
  library(scales)
})

script_path <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))
project_dir <- dirname(dirname(script_path))
data_version <- Sys.getenv("DATA_VERSION", "261209")
target_year <- as.integer(Sys.getenv("TARGET_YEAR", "2100"))
data_dir <- file.path(project_dir, "data", data_version)
output_root <- file.path(project_dir, "output", paste0("publication_figures_", data_version, if (target_year != 2100L) paste0("_", target_year) else ""))
figure_dir <- file.path(output_root, "figure_4_by_crop")
dir.create(figure_dir, showWarnings = FALSE, recursive = TRUE)
igdx(path.expand("~/gams39.3_linux_x64_64_sfx"), silent = TRUE)
sf_use_s2(FALSE)

alpha_file <- file.path(data_dir, "ALPHA", "all_scenario_World.gdx")
scenarios <- c(MITI = "SSP2_600C_2020NDC_NoCC_LandInt_global2", MITI_PROT = "SSP2_protect_600C_2020NDC_NoCC_LandInt_global2")
crop_labels <- c(wht = "Wheat", mze = "Maize", rce = "Rice", crl = "Other cereals", ocr = "Oil crops", pls = "Pulses")
region_labels <- c(World = "World", R10AFRICA = "Africa", `R10CHINA+` = "China+", R10EUROPE = "Europe", `R10INDIA+` = "India+",
                   R10LATIN_AM = "Latin America", R10MIDDLE_EAST = "Middle East", R10NORTH_AM = "North America",
                   R10PAC_OECD = "Pacific OECD", R10REF_ECON = "Reforming economies", R10REST_ASIA = "Rest of Asia")
min_area_kha <- 10

read_basin <- function(symbol) {
  rgdx.param(alpha_file, symbol) %>%
    filter(SCENARIO %in% scenarios, as.integer(as.character(Y)) == target_year, c %in% names(crop_labels)) %>%
    transmute(state = names(scenarios)[match(SCENARIO, scenarios)], crop = as.character(c),
              basin = as.character(bas), country = as.character(cty), value = as.numeric(.data[[symbol]]))
}
basin <- read_basin("qsBas_load") %>% rename(production = value) %>%
  full_join(read_basin("qlBas_load") %>% rename(area = value), by = c("state", "crop", "basin", "country")) %>%
  mutate(across(c(production, area), ~ coalesce(.x, 0))) %>%
  pivot_wider(names_from = state, values_from = c(production, area), values_fill = 0)
region_map <- rgdx.set(file.path(data_dir, "ALPHA", "AGMIP_all_scenario.gdx"), "cty_reg_map") %>%
  transmute(country = as.character(cty), region = as.character(reg)) %>%
  filter(grepl("^R10", region)) %>% distinct(country, .keep_all = TRUE)
basin <- basin %>% left_join(region_map, by = "country")

# basins with cropland below 1% of land (BAU, 2020) are left white, as in Figure 4
cropland_share <- rgdx.param(alpha_file, "qlCro_load") %>%
  filter(SCENARIO == "SSP2_BaU_NoCC_LandInt_global2", as.integer(as.character(Y)) == 2020) %>%
  transmute(basin = as.character(bas), country = as.character(cty), cropland = as.numeric(qlCro_load)) %>%
  right_join(rgdx.param(alpha_file, "qlTot_load") %>%
               filter(SCENARIO == "SSP2_BaU_NoCC_LandInt_global2", as.integer(as.character(Y)) == 2020) %>%
               transmute(basin = as.character(bas), country = as.character(cty), land = as.numeric(qlTot_load)),
             by = c("basin", "country")) %>%
  transmute(basin, country, shown = 100 * coalesce(cropland, 0) / land >= 1)

boundaries <- st_read(file.path(data_dir, "Basin_Boundary", "Basin_Boundary.shp"), quiet = TRUE) %>%
  transmute(country = as.character(ISO_A3), basin = as.character(Basin))
world_sf <- ne_countries(scale = "small", returnclass = "sf") %>% filter(admin != "Antarctica")

decompose <- function(data) {
  data %>%
    summarise(p0 = sum(production_MITI), p1 = sum(production_MITI_PROT), a0 = sum(area_MITI), a1 = sum(area_MITI_PROT), .groups = "drop") %>%
    filter(a0 > 0, a1 > 0, p0 > 0) %>%
    mutate(y0 = p0 / a0, y1 = p1 / a1,
           `Crop area` = 100 * (a1 - a0) * (y0 + y1) / 2 / p0,
           `Yield` = 100 * (y1 - y0) * (a0 + a1) / 2 / p0,
           total = 100 * (p1 / p0 - 1))
}

for (crop_code in names(crop_labels)) {
  crop_data <- basin %>% filter(crop == crop_code)
  map_data <- boundaries %>%
    left_join(crop_data %>%
                inner_join(cropland_share, by = c("basin", "country")) %>%
                filter(shown, area_MITI >= min_area_kha, area_MITI_PROT > 0, production_MITI > 0) %>%
                transmute(country, basin, yield_change = 100 * ((production_MITI_PROT / area_MITI_PROT) / (production_MITI / area_MITI) - 1)),
              by = c("country", "basin"))
  limit <- max(quantile(abs(map_data$yield_change), .98, na.rm = TRUE), 1)
  map_plot <- ggplot() +
    geom_sf(data = map_data, aes(fill = yield_change), colour = NA) +
    geom_sf(data = world_sf, fill = NA, colour = "grey35", linewidth = .1) +
    scale_fill_gradient2(low = "#B2182B", mid = "#F7F7F7", high = "#2166AC", midpoint = 0, limits = c(-limit, limit),
                         oob = squish, na.value = "white", name = "Yield change (%)") +
    coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE) +
    labs(title = sprintf("%s yield, MITI_PROT vs MITI, %d", crop_labels[[crop_code]], target_year),
         caption = sprintf("White: basins with less than %d kha of %s in MITI, or cropland below 1%% of land (BAU, 2020).", min_area_kha, tolower(crop_labels[[crop_code]]))) +
    theme_void(base_size = 9) +
    theme(legend.position = "bottom", plot.title = element_text(face = "bold"), plot.caption = element_text(hjust = 0, size = 7))

  regions <- bind_rows(decompose(crop_data) %>% mutate(region = "World"),
                       crop_data %>% filter(!is.na(region)) %>% group_by(region) %>% decompose()) %>%
    mutate(label = factor(region_labels[region], rev(region_labels)))
  bars <- regions %>% select(label, `Crop area`, Yield) %>% pivot_longer(-label, names_to = "part", values_to = "value")
  bar_plot <- ggplot(bars, aes(label, value, fill = part)) +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
    geom_col(width = .65) +
    geom_point(data = regions, aes(label, total), inherit.aes = FALSE, shape = 18, size = 2.4) +
    coord_flip() +
    scale_fill_manual(values = c(`Crop area` = "#D9A400", Yield = "#2166AC"), name = NULL) +
    labs(x = NULL, y = "Production change (% of MITI production; diamond = total)",
         title = sprintf("%s production: crop area and yield", crop_labels[[crop_code]])) +
    theme_classic(base_size = 9) + theme(legend.position = "bottom", plot.title = element_text(face = "bold"))

  figure <- map_plot / bar_plot + plot_layout(heights = c(1, 1.1))
  ggsave(file.path(figure_dir, sprintf("figure_4_%s.png", crop_code)), figure, width = 6.5, height = 7.5, units = "in", dpi = 220, bg = "white")
  ggsave(file.path(figure_dir, sprintf("figure_4_%s.pdf", crop_code)), figure, width = 6.5, height = 7.5, units = "in", device = cairo_pdf, bg = "white")
  write.csv(regions %>% select(-label), file.path(figure_dir, sprintf("figure_4_%s_regions.csv", crop_code)), row.names = FALSE)
}
