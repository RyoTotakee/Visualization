#!/usr/bin/env Rscript
# Supplementary Figure S1: protected area and the land-cover response to the added protection (former Figure 2).
#   a: protected share of world land (AIM-PLUM Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra / Lan_Cov) in BAU, PROT, MITI and
#      MITI_PROT. AIM-PLUM reports no protected area in 2020; the 2020 point of every scenario is the BAU share of
#      2030, which holds only the existing protected areas.
#   b: additional protected share of each 0.5-degree cell (pre-cap protection target of PROT minus that of BAU, AIM-PLUM
#      policy inputs), coloured up to its 98th percentile.
#   c: land-cover change MITI_PROT - MITI in 2100 (percentage points of the cell) of planted forest, bioenergy cropland,
#      cropland and natural land, classed by the additional protected share (low <= 10 %, mid 10-30 %, high > 30 %) and
#      by the change (decrease < -0.1, stable, increase > 0.1 percentage points).
#   DATA_VERSION=261215 Rscript prog/supplementary/figure_s1.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "supp_common.R"))
suppressPackageStartupMessages({
  library(terra)
  library(sf)
  library(scales)
})
target_year <- 2100L
grid_years <- c(2005L, 2010L, seq(2020L, 2100L, by = 10L))
nc_file <- function(key) file.path(data_dir, "PLUM", "nc", paste0("AIM-LUmap_", scenario_names[[key]], ".nc"))
world_sf <- rnaturalearth::ne_countries(scale = "small", returnclass = "sf") %>% filter(admin != "Antarctica")
map_theme <- theme_void(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 12.5), plot.tag = element_text(face = "bold", size = 14),
        legend.position = "bottom", plot.margin = margin(3, 3, 3, 3))
coord_world <- coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE)

# Panel a: protected share of world land --------------------------------------------------------------

protected <- read_plum(c("BAU", "PROT", "MITI", "MITI_PROT"), "WLD", c("Lan_Cov", "Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra"),
                       seq(2020, 2100, 10)) %>%
  pivot_wider(names_from = variable, values_from = value) %>%
  mutate(share = 100 * Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra / Lan_Cov) %>%
  filter(is.finite(share), share > 0)
baseline <- protected$share[protected$scenario == "BAU" & protected$year == 2030]
protected <- bind_rows(protected %>% select(scenario, year, share),
                       tibble(scenario = c("BAU", "PROT", "MITI", "MITI_PROT"), year = 2020L, share = baseline)) %>%
  mutate(scenario = factor(scenario, levels = c("BAU", "PROT", "MITI", "MITI_PROT")))
write_csv(protected, file.path(supp_data_dir, "figure_s1a.csv"))
panel_a <- ggplot(protected, aes(year, share, colour = scenario, linetype = scenario)) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = c(BAU = "#2B2B2B", PROT = "#2B2B2B", MITI = "#4E79A7", MITI_PROT = "#4E79A7"), name = NULL) +
  scale_linetype_manual(values = c(BAU = "solid", PROT = "22", MITI = "solid", MITI_PROT = "22"), name = NULL) +
  scale_x_continuous(breaks = c(2020, 2060, 2100)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(x = NULL, y = "Protected share\nof world land (%)", tag = "a") +
  panel_theme + guides(colour = guide_legend(ncol = 2), linetype = guide_legend(ncol = 2))

# Panel b: additional protected share --------------------------------------------------------------

input_dir <- file.path(data_dir, "InputData")
read_grid_param <- function(gdx, symbol, value_name) {
  x <- rgdx.param(gdx, symbol)
  names(x)[1:2] <- c("G", value_name)
  x %>% transmute(G = as.integer(as.character(G)), !!value_name := as.numeric(.data[[value_name]]))
}
protect_layer <- rgdx.param(file.path(input_dir, "LC_cons_AIM_omit0_v3.gdx"), "LC_cons_AIM_v3")
names(protect_layer) <- c("I", "J", "source", "lc", "value")
protect_layer <- protect_layer %>%
  filter(as.character(source) == "WildArea_KBA_WDPA", as.character(lc) %in% c("FRS", "ONV")) %>%
  group_by(I = as.integer(as.character(I)), J = as.integer(as.character(J))) %>%
  summarise(protect_layer = sum(as.numeric(value)), .groups = "drop")
plum_inputs <- rgdx.set(file.path(input_dir, "data_prep.gdx"), "MAP_GIJ") %>%
  transmute(G = as.integer(as.character(G)), I = as.integer(as.character(I)), J = as.integer(as.character(J))) %>%
  left_join(read_grid_param(file.path(input_dir, "policydata.gdx"), "protect_bs", "protect_bs"), by = "G") %>%
  left_join(protect_layer, by = c("I", "J")) %>%
  left_join(rgdx.param(file.path(input_dir, "ssppopmap.gdx"), "popdens") %>%
              filter(as.character(Y) == "2030", as.character(SSP) == "SSP2") %>%
              transmute(G = as.integer(as.character(G)), popdens = as.numeric(popdens)), by = "G") %>%
  mutate(across(c(protect_bs, protect_layer, popdens), ~ coalesce(.x, 0)),
         target_bau = if_else(popdens < .1, 1, pmin(1, protect_bs)),
         target_protect = if_else(popdens < .1, 1, pmin(1, pmax(protect_bs, protect_layer))),
         additional_pct = 100 * pmax(0, target_protect - target_bau))
pixel_area <- rast(nc_file("MITI"), subds = "pixel_area")
reference <- rast(nc_file("MITI"), subds = "LC_area_share")
land_mask <- app(reference[[grep(paste0("_", match(target_year, grid_years), "$"), names(reference), value = TRUE)]], sum, na.rm = TRUE)
land_mask[land_mask <= 0] <- NA
pressure <- rast(pixel_area)
values(pressure) <- NA_real_
pressure[cellFromRowCol(pressure, plum_inputs$I, plum_inputs$J)] <- plum_inputs$additional_pct
pressure <- mask(pressure, land_mask)
pressure_data <- as.data.frame(pressure, xy = TRUE, na.rm = TRUE) %>% setNames(c("x", "y", "additional_pct"))
pressure_limit <- unname(quantile(pressure_data$additional_pct[pressure_data$additional_pct > 0], .98))
write_csv(pressure_data, file.path(supp_data_dir, "figure_s1b.csv.gz"))
panel_b <- ggplot(pressure_data, aes(x, y, fill = additional_pct)) +
  geom_tile(width = .5, height = .5) +
  geom_sf(data = world_sf, fill = NA, colour = "grey30", linewidth = .12, inherit.aes = FALSE) +
  scale_fill_gradient(low = "#F2F0F7", high = "#54278F", limits = c(0, pressure_limit), oob = squish,
                      name = "Additional protected area (% of cell land)") +
  labs(tag = "b") +
  coord_world + map_theme +
  theme(legend.key.width = unit(14, "mm"), legend.key.height = unit(3, "mm")) +
  guides(fill = guide_colourbar(title.position = "top"))

# Panel c: land-cover response by protection class ------------------------------------------------------

read_land_grid <- function(key) {
  layers <- rast(nc_file(key), subds = "LC_area_share")[[paste0("LC_area_share_lc_class=", c(1, 2, 4, 5, 9), "_",
                                                                match(target_year, grid_years))]]
  result <- c(layers[[1]], layers[[2]], layers[[4]], layers[[3]] + layers[[5]])
  names(result) <- c("food", "bio", "planted_forest", "natural_land")
  result
}
delta <- (read_land_grid("MITI_PROT") - read_land_grid("MITI")) * 100
pressure_class <- ifel(pressure <= 10, 1, ifel(pressure <= 30, 2, 3))
stable_pp <- 0.1
bivariate_colours <- c(`1` = "#FEE5D9", `2` = "#FCAE91", `3` = "#CB181D", `4` = "#FAFAFA", `5` = "#EEEEEE",
                       `6` = "#D9D9D9", `7` = "#DEEBF7", `8` = "#9ECAE1", `9` = "#2171B5")
bivariate_map <- function(class_id, title, tag = NULL) {
  d <- mask(delta[[class_id]], land_mask)
  code <- mask(pressure_class + 3 * (ifel(d < -stable_pp, 1, ifel(d > stable_pp, 3, 2)) - 1), land_mask)
  data <- as.data.frame(code, xy = TRUE, na.rm = TRUE) %>% setNames(c("x", "y", "code")) %>%
    mutate(code = factor(round(code), levels = 1:9))
  write_csv(data, file.path(supp_data_dir, paste0("figure_s1c_", class_id, ".csv.gz")))
  ggplot(data, aes(x, y, fill = code)) +
    geom_tile(width = .5, height = .5) +
    geom_sf(data = world_sf, fill = NA, colour = "grey30", linewidth = .12, inherit.aes = FALSE) +
    scale_fill_manual(values = bivariate_colours, guide = "none") +
    labs(title = title, tag = tag) +
    coord_world + map_theme
}
legend_data <- expand_grid(pressure_id = 1:3, response_id = 1:3) %>%
  mutate(code = factor(pressure_id + 3L * (response_id - 1L), levels = 1:9),
         pressure = factor(c("Low\n≤10%", "Mid\n10–30%", "High\n>30%")[pressure_id],
                           levels = c("Low\n≤10%", "Mid\n10–30%", "High\n>30%")),
         response = factor(c("Decrease\n<−0.1", "Stable", "Increase\n>0.1")[response_id],
                           levels = c("Decrease\n<−0.1", "Stable", "Increase\n>0.1")))
panel_legend <- ggplot(legend_data, aes(pressure, response, fill = code)) +
  geom_tile(colour = "white", linewidth = .6) +
  scale_fill_manual(values = bivariate_colours, guide = "none") +
  coord_fixed(ratio = .65) +
  labs(x = "Additional protected area\n(% of cell land)", y = "Land-cover change\n(percentage points)") +
  theme_classic(base_size = 10.5) + theme(axis.line = element_blank(), axis.ticks = element_blank())

top <- (panel_a | panel_b | panel_legend) + plot_layout(widths = c(0.75, 2.2, 0.8))
maps <- (bivariate_map("planted_forest", "Planted forest", "c") | bivariate_map("bio", "Bioenergy cropland")) /
  (bivariate_map("food", "Cropland") | bivariate_map("natural_land", "Natural land"))
figure <- wrap_elements(full = top) / wrap_elements(full = maps) + plot_layout(heights = c(0.8, 1.5))
save_supp_figure(figure, "figure_s1", 14, 11)
cat(sprintf("colour saturation of panel b: %.1f %%\n", pressure_limit))
