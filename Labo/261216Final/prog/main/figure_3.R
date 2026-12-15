#!/usr/bin/env Rscript
# Figure 3: crop yields and production.
#   a, b: basin yield change of food crops in 2100 (a: MITI - BAU, b: MITI_PROT - MITI). The basin yield is the mean of
#         the crop yields (t/ha, yldBas_load) weighted by the BAU physical area of each crop (qlBas_load); basins whose
#         cropland is below 1 % of their land in BAU 2020 (qlCro_load / qlTot_load) are white.
#   c:    world crop production split into harvested area and effective yield (AgMIP CRP, dry matter), MITI - BAU and
#         MITI_PROT - BAU.
#   d:    the same split by R10 region, MITI - BAU and MITI_PROT - MITI.
# All values are AIM-ALPHA outputs. Basins are AIM-ALPHA basin x country units (keys from Basin_Boundary); the R10
# regions are the AgMIP aggregates of AIM-ALPHA (AIM-ALPHA country-to-region mapping).
#   DATA_VERSION=261215 Rscript prog/main/figure_3.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "main_common.R"))
theme_set(theme_classic(base_size = 13.5))
suppressPackageStartupMessages(library(sf))
sf_use_s2(FALSE)
keys <- c("BAU", "MITI", "MITI_PROT")
food_crops <- c("wht", "rce", "crl", "mze", "str", "sgr", "pls", "nut", "ocr", "vgt", "frt", "stm", "spc")

# 1. Mapping and aggregation ------------------------------------------------------------------
# Basins: AIM-ALPHA basin x country units, matched to the Basin_Boundary polygons by (country, basin).
# Regions: the R10 aggregates written by AIM-ALPHA (AGMIP_agg), so no aggregation is done here.
basin_keys <- read_basin_keys()
basin_cache <- file.path(main_data_dir, "figure_3_alpha_basin.csv")
if (!file.exists(basin_cache)) {
  read_basin <- function(symbol, scenario_keys, year, crops = NULL) {
    labels <- list(unname(scenario_names[scenario_keys]), unique(basin_keys$basin), unique(basin_keys$country), as.character(year))
    columns <- c("scenario", "basin", "country", "year")
    if (!is.null(crops)) { labels <- c(labels[1], list(crops), labels[-1]); columns <- c("scenario", "crop", columns[-1]) }
    read_gdx_filtered(alpha_file, symbol, labels, columns) %>%
      mutate(scenario = names(scenario_names)[match(scenario, scenario_names)], variable = symbol)
  }
  bind_rows(read_basin("yldBas_load", keys, 2100, food_crops),
            read_basin("qlBas_load", keys, 2100, food_crops),
            read_basin("qlCro_load", "BAU", 2020),
            read_basin("qlTot_load", "BAU", 2020)) %>%
    filter(value != 0) %>%
    write_csv(basin_cache)
}
basin_raw <- read_csv(basin_cache, show_col_types = FALSE)
market_cache <- file.path(main_data_dir, "figure_3_agmip.csv")
if (!file.exists(market_cache)) {
  read_agmip("AGMIP_agg", keys, c("World", names(r10_labels)), c("AREA", "PROD"), "CRP", c("1000 ha", "1000 t DM")) %>%
    filter((variable == "AREA" & unit == "1000 ha") | (variable == "PROD" & unit == "1000 t DM")) %>%
    write_csv(market_cache)
}
market <- read_csv(market_cache, show_col_types = FALSE)

# Panels a and b: basin yield change ----------------------------------------------------------------

crops_wide <- basin_raw %>%
  filter(variable %in% c("yldBas_load", "qlBas_load")) %>%
  transmute(scenario, crop, basin, country, variable = recode(variable, yldBas_load = "yield", qlBas_load = "area"), value) %>%
  pivot_wider(names_from = c(variable, scenario), values_from = value, values_fill = 0)
basin_yield <- crops_wide %>%
  filter(area_BAU > 0) %>%
  group_by(basin, country) %>%
  summarise(mitigation = 100 * (sum(area_BAU * yield_MITI) / sum(area_BAU * yield_BAU) - 1),
            protection_under_mitigation = 100 * (sum(area_BAU * yield_MITI_PROT) / sum(area_BAU * yield_MITI) - 1),
            .groups = "drop")
cropland_share <- basin_raw %>%
  filter(variable %in% c("qlCro_load", "qlTot_load")) %>%
  select(basin, country, variable, value) %>%
  pivot_wider(names_from = variable, values_from = value, values_fill = 0) %>%
  transmute(basin, country, cropland_share_pct = 100 * qlCro_load / qlTot_load)
basins <- st_read(file.path(data_dir, "Basin_Boundary", "Basin_Boundary.shp"), quiet = TRUE) %>%
  transmute(country = as.character(ISO_A3), basin = as.character(Basin))
map_data <- basins %>%
  left_join(basin_yield, by = c("basin", "country")) %>%
  left_join(cropland_share, by = c("basin", "country")) %>%
  mutate(shown = coalesce(cropland_share_pct >= 1, FALSE),
         across(c(mitigation, protection_under_mitigation), ~ if_else(shown, .x, NA_real_)))
write_csv(st_drop_geometry(map_data), file.path(main_data_dir, "figure_3ab.csv"))
world <- rnaturalearth::ne_countries(scale = "small", returnclass = "sf") %>% filter(iso_a3 != "ATA")
map_panel <- function(variable, title) {
  # Symmetric colour range: the 98th percentile of the absolute changes, rounded up to a multiple of 5.
  limit <- ceiling(quantile(abs(map_data[[variable]]), 0.98, na.rm = TRUE) / 5) * 5
  cat(sprintf("%s: colour range +-%g, basins beyond the range: %d\n", variable, limit,
              sum(abs(map_data[[variable]]) > limit, na.rm = TRUE)))
  ggplot() +
    geom_sf(data = map_data, aes(fill = .data[[variable]]), colour = NA) +
    geom_sf(data = world, fill = NA, colour = "grey35", linewidth = 0.1) +
    scale_fill_gradient2(low = "#B2182B", mid = "#F7F7F7", high = "#2166AC", midpoint = 0,
                         limits = c(-limit, limit), oob = scales::squish, na.value = "white",
                         name = "Basin-level yield change (%)") +
    coord_sf(xlim = c(-180, 180), ylim = c(-58, 85), expand = FALSE) +
    labs(title = title) +
    theme_void(base_size = 12.5) +
    theme(plot.title = element_text(face = "bold", size = 13.5), legend.position = "bottom",
          legend.key.width = unit(1.3, "cm"), legend.title = element_text(size = 11.5),
          plot.tag = element_text(face = "bold", size = 14))
}
panel_a <- map_panel("mitigation", "MITI − BAU")
panel_b <- map_panel("protection_under_mitigation", "MITI_PROT − MITI")

# Panels c and d: production split into harvested area and effective yield -----------------------------

market_wide <- market %>%
  transmute(scenario, region, variable = recode(variable, AREA = "area", PROD = "production"), value) %>%
  pivot_wider(names_from = variable, values_from = value)
split_area_yield <- function(from, to, label) {
  inner_join(filter(market_wide, scenario == from) %>% select(region, area0 = area, prod0 = production),
             filter(market_wide, scenario == to) %>% select(region, area1 = area, prod1 = production), by = "region") %>%
    mutate(yield0 = prod0 / area0, yield1 = prod1 / area1,
           `Harvested area` = 100 * (area1 - area0) * (yield0 + yield1) / 2 / prod0,
           `Effective yield` = 100 * (yield1 - yield0) * (area0 + area1) / 2 / prod0,
           total = 100 * (prod1 / prod0 - 1), comparison = label)
}
comparison_levels <- c("MITI − BAU", "MITI_PROT − BAU", "MITI_PROT − MITI")
splits <- bind_rows(split_area_yield("BAU", "MITI", comparison_levels[1]),
                    split_area_yield("BAU", "MITI_PROT", comparison_levels[2]),
                    split_area_yield("MITI", "MITI_PROT", comparison_levels[3])) %>%
  mutate(comparison = factor(comparison, levels = comparison_levels))
write_csv(splits, file.path(main_data_dir, "figure_3cd.csv"))
splits_long <- splits %>%
  pivot_longer(c(`Harvested area`, `Effective yield`), names_to = "component", values_to = "change") %>%
  mutate(component = factor(component, levels = c("Effective yield", "Harvested area")))
component_colours <- c(`Harvested area` = "#D9A400", `Effective yield` = "#2166AC")
panel_c <- ggplot(filter(splits_long, region == "World", comparison %in% comparison_levels[1:2]),
                  aes(comparison, change, fill = component)) +
  geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.3) +
  geom_col(width = 0.6) +
  geom_point(data = filter(splits, region == "World", comparison %in% comparison_levels[1:2]), aes(comparison, total),
             inherit.aes = FALSE, shape = 18, size = 3.5) +
  scale_fill_manual(values = component_colours, breaks = c("Effective yield", "Harvested area"), name = NULL) +
  labs(x = NULL, y = "Contribution\n(% of reference production)") +
  theme(legend.position = "bottom", plot.tag = element_text(face = "bold", size = 14),
        panel.grid.major.y = element_line(colour = "grey90", linewidth = 0.3))
regional <- splits_long %>%
  filter(region != "World", comparison %in% comparison_levels[c(1, 3)]) %>%
  mutate(region = factor(unname(r10_labels[region]), levels = rev(unname(r10_labels))))
regional_total <- splits %>%
  filter(region != "World", comparison %in% comparison_levels[c(1, 3)]) %>%
  mutate(region = factor(unname(r10_labels[region]), levels = rev(unname(r10_labels))))
panel_d <- ggplot(regional, aes(change, region, fill = component)) +
  geom_vline(xintercept = 0, colour = "grey40", linewidth = 0.3) +
  geom_col(width = 0.65) +
  geom_point(data = regional_total, aes(total, region), inherit.aes = FALSE, shape = 18, size = 3) +
  facet_wrap(~comparison, nrow = 1, scales = "free_x") +
  scale_fill_manual(values = component_colours, breaks = c("Effective yield", "Harvested area"), name = NULL) +
  labs(x = "Contribution (% of reference production)", y = NULL) +
  theme(legend.position = "bottom", plot.tag = element_text(face = "bold", size = 14),
        strip.background = element_blank(), strip.text = element_text(face = "bold", size = 13.5),
        panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.3))

figure_3 <- (panel_a | panel_b) /
  ((panel_c | panel_d) + plot_layout(widths = c(0.8, 1.6), guides = "collect") & theme(legend.position = "bottom")) +
  plot_layout(heights = c(0.78, 1)) + plot_annotation(tag_levels = "a")
save_main_figure(figure_3, "figure_3", 12, 8)
print(as.data.frame(filter(splits, region == "World") %>% select(comparison, `Harvested area`, `Effective yield`, total)), digits = 3)
