#!/usr/bin/env Rscript
# Supplementary Figure S2: protected area.
#   a: protected share of world land (AIM-PLUM Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra / Lan_Cov) in BAU, PROT, MITI and
#      MITI_PROT. AIM-PLUM reports no protected area in 2020; the 2020 point of every scenario is the BAU share of
#      2030, which holds only the existing protected areas.
#   b: additional protected share of each 0.5-degree cell (pre-cap protection target of PROT minus that of BAU, AIM-PLUM
#      policy inputs), coloured up to its 98th percentile.
#   DATA_VERSION=261215 Rscript prog/supplementary/figure_s2.R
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
write_csv(protected, file.path(supp_data_dir, "figure_s2a.csv"))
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
write_csv(pressure_data, file.path(supp_data_dir, "figure_s2b.csv.gz"))
panel_b <- ggplot(pressure_data, aes(x, y, fill = additional_pct)) +
  geom_tile(width = .5, height = .5) +
  geom_sf(data = world_sf, fill = NA, colour = "grey30", linewidth = .12, inherit.aes = FALSE) +
  scale_fill_gradient(low = "#F2F0F7", high = "#54278F", limits = c(0, pressure_limit), oob = squish,
                      name = "Additional protected area (% of cell land)") +
  labs(tag = "b") +
  coord_world + map_theme +
  theme(legend.key.width = unit(14, "mm"), legend.key.height = unit(3, "mm")) +
  guides(fill = guide_colourbar(title.position = "top"))

figure <- (panel_a | panel_b) + plot_layout(widths = c(0.75, 2.2))
save_supp_figure(figure, "figure_s2", 14, 5)
cat(sprintf("colour saturation of panel b: %.1f %%\n", pressure_limit))
