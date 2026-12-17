#!/usr/bin/env Rscript
# Supplementary Figure S6: sensitivity of the main results to the protection map. Each protected scenario is run with
# the default protection map of AIM-PLUM (WildArea, KBA and WDPA; "protect") and with the map of Wu et al.
# ("protectWu"). The map of Wu et al. protects all WDPA categories and KBA (policydata protect_all) and seriously degraded
# land (serious_land_allpolicy), without the WildArea, KBA and WDPA layer (AIM-PLUM scenario/IAV/BIOD_Wu.gms).
#   a: protected share of world land (AIM-PLUM Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra / Lan_Cov), 2020-2100, as in Figure S2a.
#   b: additional protected share of each 0.5-degree cell with the map of Wu et al. (pre-cap protection target minus
#      that of BAU), as in Figure S2b; the target of a cell is 1 where the population density is below 0.1 per km2,
#      otherwise protect_all plus serious_land_allpolicy, capped at 1.
#   c-h: world, 2100 (CO2 removal: cumulative 2020-2100).
#   c: protected area (AIM-PLUM Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra, Mha).
#   d: crop and e: livestock commodity price index (BAU = 100; as in Figures 4 and 5).
#   f: food intake (AgMIP total food, kcal per capita per day). g: BII (area-weighted world aggregate, x 100).
#   h: CO2 removal: planted forest (AIM-PLUM) plus BECCS, DACCS, enhanced weathering, biochar and soil carbon (AIM-Hub),
#      cumulative 2020-2100 (Gt CO2), as in Figure 6c.
# Dashed lines: BAU (c-g) and MITI (h).
#   DATA_VERSION=261215 Rscript prog/supplementary/figure_s6.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "supp_common.R"))
pairs <- tribble(~case, ~default, ~wu,
                 "PROT", "PROT", "PROTWu", "MITI_PROT", "MITI_PROT", "MITI_PROTWu",
                 "+ food policies", "FOODPOL_PROT", "FOODPOL_PROTWu", "+ low land CDR", "LowCDR_PROT", "LowCDR_PROTWu",
                 "+ low land CDR\n+ food policies", "LowCDR_FOODPOL_PROT", "LowCDR_FOODPOL_PROTWu")
keys <- c("BAU", "MITI", pairs$default, pairs$wu)
years <- seq(2020, 2100, 10)
crop_items <- c("wht", "RIC", "CGR", "OSD", "SGC", "VFN", "ocr")
livestock_items <- c("RUM", "NRM", "DRY")
cache <- file.path(supp_data_dir, "figure_s6_inputs.csv")
if (!file.exists(cache)) {
  agmip <- bind_rows(read_agmip("AGMIP_agg", keys, "World", "CONS", c(crop_items, livestock_items), c("1000 t DM", "USD")),
                     read_agmip("AGMIP_agg", keys, "World", "CALI", "tot", "kcal/cap/d")) %>%
    transmute(key = scenario, variable = paste(variable, item, unit, sep = "|"), year = 2100L, value)
  plum <- read_gdx_filtered(plum_file, "IAMCTemp", list(unname(scenario_names[keys]), "World", "Emi_CO2_Lan_Use_Flo_Neg_Seq_Aff",
                                                        "Mt CO2/yr", as.character(years)),
                            c("scenario", "region", "variable", "unit", "year")) %>%
    transmute(key = names(scenario_names)[match(scenario, scenario_names)], variable, year = as.integer(year), value)
  protected <- read_plum(keys, "WLD", "Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra", 2100) %>%
    transmute(key = scenario, variable, year, value)
  hub_keys <- intersect(keys, names(hub_names))
  hub <- read_gdx_filtered(hub_file, "IAMC_Template", list(unname(hub_names[hub_keys]), "World",
                                                           c("Car_Rem_Bio_wit_CCS", "Car_Rem_Dir_Air_Cap_wit_CCS", "Car_Rem_Enh_Wea",
                                                             "Car_Rem_Bio", "Car_Rem_Soi_Car_Seq"), as.character(years)),
                           c("scenario", "region", "variable", "year")) %>%
    transmute(key = names(hub_names)[match(scenario, hub_names)], variable, year = as.integer(year), value)
  bii <- lapply(keys, function(k) {
    read_csv(file.path(data_dir, "BII", "csv", paste0("BII_regionagg_", scenario_names[[k]], "_default_area.csv")), show_col_types = FALSE) %>%
      filter(region == "World") %>% transmute(key = k, variable = "BII", year = 2100L, value = 100 * as.numeric(v_2100))
  }) %>% bind_rows()
  bind_rows(agmip, plum, protected, hub, bii) %>% write_csv(cache)
}
inputs <- read_csv(cache, show_col_types = FALSE)
cumulative <- function(year, value) sum(diff(year) * (head(value, -1) + tail(value, -1)) / 2)
removal <- inputs %>%
  filter(grepl("^Car_Rem|Neg_Seq_Aff", variable)) %>%
  mutate(value = if_else(grepl("Neg_Seq_Aff", variable), -value, value)) %>%
  complete(key, variable, year = years, fill = list(value = 0)) %>%
  group_by(key, variable) %>% arrange(year, .by_group = TRUE) %>%
  summarise(value = cumulative(year, value) / 1000, .groups = "drop") %>%
  group_by(key) %>% summarise(value = sum(value), .groups = "drop") %>% mutate(indicator = "removal")
consumption <- inputs %>% filter(grepl("^CONS", variable)) %>%
  separate(variable, c("variable", "item", "unit"), sep = "\\|") %>%
  select(key, item, unit, value) %>% pivot_wider(names_from = unit, values_from = value) %>%
  mutate(price = USD / `1000 t DM`, indicator = if_else(item %in% crop_items, "crop", "livestock"))
price_index <- consumption %>%
  inner_join(consumption %>% filter(key == "BAU") %>% select(item, q_bau = `1000 t DM`, p_bau = price), by = "item") %>%
  group_by(key, indicator) %>% summarise(value = 100 * sum(price * q_bau) / sum(p_bau * q_bau), .groups = "drop")
values <- bind_rows(price_index, removal,
                    inputs %>% filter(grepl("^CALI", variable)) %>% transmute(key, indicator = "intake", value),
                    inputs %>% filter(variable == "BII") %>% transmute(key, indicator = "BII", value),
                    inputs %>% filter(variable == "Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra") %>% transmute(key, indicator = "protected", value))
stopifnot(all(is.finite(values$value)), all(values$value[values$indicator != "removal" | !values$key %in% c("BAU", "PROT", "PROTWu")] > 0))
write_csv(values, file.path(supp_data_dir, "figure_s6.csv"))
map_labels <- c(default = "Default protection map (WildArea, KBA and WDPA)", wu = "Protection map of Wu et al.")
comparison <- pairs %>% pivot_longer(c(default, wu), names_to = "map", values_to = "key") %>%
  inner_join(values, by = "key") %>%
  mutate(case = factor(case, levels = pairs$case), map = factor(map, levels = names(map_labels)))
print(as.data.frame(comparison %>% select(case, map, indicator, value) %>% pivot_wider(names_from = map, values_from = value) %>%
                      mutate(diff_pct = 100 * (wu - default) / default)), digits = 4)
panel <- function(variable, y_label, tag, reference = NULL, limits = NULL) {
  p <- ggplot(filter(comparison, indicator == variable), aes(case, value, fill = map))
  if (!is.null(reference)) p <- p + geom_hline(yintercept = values$value[values$key == reference & values$indicator == variable],
                                               linetype = "dashed", colour = "grey40", linewidth = 0.3)
  p <- p + geom_col(position = position_dodge(width = 0.75), width = 0.7) +
    scale_fill_manual(values = c(default = "#4E79A7", wu = "#E15759"), labels = map_labels, name = NULL) +
    labs(x = NULL, y = y_label, tag = tag) +
    panel_theme + theme(axis.text.x = element_text(angle = 40, hjust = 1, size = 10.5))
  if (!is.null(limits)) p <- p + coord_cartesian(ylim = limits)
  p
}
range_of <- function(variable, margin) range(comparison$value[comparison$indicator == variable]) + c(-margin, margin)

# Panels a and b: protected share and the map of Wu et al. ----------------------------------------------------
suppressPackageStartupMessages({ library(terra); library(sf) })
share_keys <- c("BAU", "MITI", "PROT", "MITI_PROT", "PROTWu", "MITI_PROTWu")
share <- read_plum(share_keys, "WLD", c("Lan_Cov", "Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra"), seq(2030, 2100, 10)) %>%
  pivot_wider(names_from = variable, values_from = value) %>%
  transmute(key = scenario, year, share = 100 * Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra / Lan_Cov) %>%
  filter(is.finite(share), share > 0)
baseline <- share$share[share$key == "BAU" & share$year == 2030]
share <- bind_rows(share, tibble(key = share_keys, year = 2020L, share = baseline)) %>%
  mutate(map = factor(case_when(key %in% c("BAU", "MITI") ~ "Existing protected areas",
                                key %in% c("PROT", "MITI_PROT") ~ "Default protection map",
                                TRUE ~ "Protection map of Wu et al."),
                      levels = c("Existing protected areas", "Default protection map", "Protection map of Wu et al.")),
         mitigation = factor(if_else(key %in% c("BAU", "PROT", "PROTWu"), "No mitigation", "Mitigation"),
                             levels = c("No mitigation", "Mitigation")))
write_csv(share, file.path(supp_data_dir, "figure_s6a.csv"))
print(as.data.frame(share %>% filter(year %in% c(2030, 2100)) %>% select(key, year, share)), digits = 3)
panel_a <- ggplot(share, aes(year, share, colour = map, linetype = mitigation, group = key)) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = c(`Existing protected areas` = "#2B2B2B", `Default protection map` = "#4E79A7",
                                 `Protection map of Wu et al.` = "#E15759"), name = NULL) +
  scale_linetype_manual(values = c(`No mitigation` = "solid", Mitigation = "22"), name = NULL) +
  scale_x_continuous(breaks = c(2020, 2060, 2100)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(x = NULL, y = "Protected share\nof world land (%)", tag = "a") +
  panel_theme + theme(legend.position = "bottom", legend.box = "horizontal", legend.text = element_text(size = 10.5)) +
  guides(colour = guide_legend(ncol = 1, order = 1), linetype = guide_legend(ncol = 1, order = 2))

input_dir <- file.path(data_dir, "InputData")
read_grid_param <- function(symbol) {
  x <- rgdx.param(file.path(input_dir, "policydata.gdx"), symbol)
  names(x)[1:2] <- c("G", "value")
  x %>% transmute(G = as.integer(as.character(G)), !!symbol := as.numeric(value))
}
grid_years <- c(2005L, 2010L, seq(2020L, 2100L, by = 10L))
nc_file <- file.path(data_dir, "PLUM", "nc", paste0("AIM-LUmap_", scenario_names[["MITI"]], ".nc"))
wu_inputs <- rgdx.set(file.path(input_dir, "data_prep.gdx"), "MAP_GIJ") %>%
  transmute(G = as.integer(as.character(G)), I = as.integer(as.character(I)), J = as.integer(as.character(J))) %>%
  left_join(read_grid_param("protect_bs"), by = "G") %>%
  left_join(read_grid_param("protect_all"), by = "G") %>%
  left_join(read_grid_param("serious_land_allpolicy"), by = "G") %>%
  left_join(rgdx.param(file.path(input_dir, "ssppopmap.gdx"), "popdens") %>%
              filter(as.character(Y) == "2030", as.character(SSP) == "SSP2") %>%
              transmute(G = as.integer(as.character(G)), popdens = as.numeric(popdens)), by = "G") %>%
  mutate(across(c(protect_bs, protect_all, serious_land_allpolicy, popdens), ~ coalesce(.x, 0)),
         target_bau = if_else(popdens < .1, 1, pmin(1, protect_bs)),
         target_wu = if_else(popdens < .1, 1, pmin(1, protect_all + serious_land_allpolicy)),
         additional_pct = 100 * pmax(0, target_wu - target_bau))
pixel_area <- rast(nc_file, subds = "pixel_area")
reference <- rast(nc_file, subds = "LC_area_share")
land_mask <- app(reference[[grep(paste0("_", length(grid_years), "$"), names(reference), value = TRUE)]], sum, na.rm = TRUE)
land_mask[land_mask <= 0] <- NA
wu_map <- rast(pixel_area)
values(wu_map) <- NA_real_
wu_map[cellFromRowCol(wu_map, wu_inputs$I, wu_inputs$J)] <- wu_inputs$additional_pct
wu_map <- mask(wu_map, land_mask)
wu_data <- as.data.frame(wu_map, xy = TRUE, na.rm = TRUE) %>% setNames(c("x", "y", "additional_pct"))
wu_limit <- unname(quantile(wu_data$additional_pct[wu_data$additional_pct > 0], .98))
cat(sprintf("colour saturation of panel b: %.1f %%\n", wu_limit))
write_csv(wu_data, file.path(supp_data_dir, "figure_s6b.csv.gz"))
world_sf <- rnaturalearth::ne_countries(scale = "small", returnclass = "sf") %>% filter(admin != "Antarctica")
panel_b <- ggplot(wu_data, aes(x, y, fill = additional_pct)) +
  geom_tile(width = .5, height = .5) +
  geom_sf(data = world_sf, fill = NA, colour = "grey30", linewidth = .12, inherit.aes = FALSE) +
  scale_fill_gradient(low = "#F2F0F7", high = "#54278F", limits = c(0, wu_limit), oob = scales::squish,
                      name = "Additional protected area with the map of Wu et al. (% of cell land)") +
  labs(tag = "b") +
  coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE) +
  theme_void(base_size = 12) +
  theme(legend.position = "bottom", plot.tag = element_text(face = "bold", size = 14),
        legend.key.width = unit(14, "mm"), legend.key.height = unit(3, "mm")) +
  guides(fill = guide_colourbar(title.position = "top"))

# Panels c-h: indicators ---------------------------------------------------------------------------------
bars <- (panel("protected", "Protected area (Mha)", "c", "BAU") |
           panel("crop", "Crop commodity price\nindex (BAU = 100)", "d", "BAU") |
           panel("livestock", "Livestock commodity price\nindex (BAU = 100)", "e", "BAU")) /
  (panel("intake", "Food intake\n(kcal per capita per day)", "f", "BAU", range_of("intake", 60)) |
     panel("BII", "BII", "g", "BAU", range_of("BII", 0.3)) |
     panel("removal", "CO2 removal,\n2020-2100 (Gt CO2)", "h", "MITI")) +
  plot_layout(guides = "collect") & theme(legend.position = "bottom")
top <- (panel_a | panel_b) + plot_layout(widths = c(0.85, 2.4))
figure <- wrap_elements(full = top) / wrap_elements(full = bars) + plot_layout(heights = c(1.3, 1.7))
save_supp_figure(figure, "figure_s6", 15, 14)
