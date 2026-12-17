#!/usr/bin/env Rscript
# Figure 6: land use, land scarcity and the objectives of mitigation and protection under food policies and low land
# CDR, world, 2100 (a: 2020-2100; CO2: cumulative 2020-2100).
#   a: change in world land by class from 2020 to 2100 of each scenario (AIM-PLUM World, WLD): food cropland
#      (excluding fallow), fallow cropland, bioenergy cropland, pasture, planted forest, natural forest (forest excluding
#      planted forest) and other natural land. Increases are stacked above zero and decreases below; each bar sums to
#      zero because world land is constant (built-up area does not change and is not drawn).
#   b: cropland rent, AIM-ALPHA cropland price (plCro_load, USD/ha) by basin and country weighted by the BAU cropland
#      area in 2100 (qlCro_load), BAU = 100.
#   c: CO2 removal: planted forest from AIM-PLUM (- Emi_CO2_Lan_Use_Flo_Neg_Seq_Aff) and BECCS (Car_Rem_Bio_wit_CCS),
#      DACCS (Car_Rem_Dir_Air_Cap_wit_CCS), enhanced weathering (Car_Rem_Enh_Wea), biochar (Car_Rem_Bio) and soil
#      carbon (Car_Rem_Soi_Car_Seq) from AIM-Hub.
#   d: gross land-use change CO2 emissions, AIM-PLUM Emi_CO2_Lan_Use_Flo_Pos_Emi_Lan_Use_Cha.
#   e: carbon price, AIM-Hub Prc_Car (USD/t CO2).
#   f: biodiversity intactness index (BII, area-weighted world aggregate, x 100).
# Cumulative values are trapezoidal integrals over 2020-2100 at ten-year steps; the planted-forest removal has no
# record in 2020 (a zero is not stored) and is set to 0 there. Solid line in b: BAU.
#   DATA_VERSION=261215 Rscript prog/main/figure_6.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "main_common.R"))
theme_set(theme_classic(base_size = 13.5))
scenario_names <- c(scenario_names,
  FOODPOL_PROT = "SSP2_FOODPOL_protect_600C_2020NDC_NoCC_LandInt_global2",
  LowCDR_PROT = "SSP2LowCDR_protect_600C_2020NDC_NoCC_LandInt_global2",
  LowCDR_FOODPOL_PROT = "SSP2LowCDR_FOODPOL_protect_600C_2020NDC_NoCC_LandInt_global2")
hub_names <- c(BAU = "SSP2_BaU_NoCC", PROT = "SSP2_protect_BaU_NoCC", MITI = "SSP2_600C_2020NDC_NoCC",
               MITI_PROT = "SSP2_protect_600C_2020NDC_NoCC", FOODPOL_PROT = "SSP2_protect_600C_2020NDC_DEMPROD",
               LowCDR_PROT = "SSP2_protect_600C_2020NDC_LowCDR",
               LowCDR_FOODPOL_PROT = "SSP2_protect_600C_2020NDC_LowCDRDEMPROD")
hub_names <- setNames(paste0(hub_names, "_LandInt_global2"), names(hub_names))
hub_file <- file.path(data_dir, "Hub", "GlobalTot_IAMC.gdx")
keys <- names(hub_names)
years <- seq(2020, 2100, 10)
cumulative <- function(year, value) sum(diff(year) * (head(value, -1) + tail(value, -1)) / 2)

# 1. Mapping and aggregation ------------------------------------------------------------------
# World values only: AIM-PLUM and AIM-Hub World, the BII world aggregate and the AgMIP World aggregate of AIM-ALPHA.
# The cropland rent is aggregated from AIM-ALPHA basins and countries to the world with the BAU cropland area in
# 2100 as weights.
cache <- file.path(main_data_dir, "figure_6_inputs.csv")
if (!file.exists(cache)) {
  plum <- read_gdx_filtered(plum_file, "IAMCTemp",
                            list(unname(scenario_names[keys]), "World",
                                 c("Emi_CO2_Lan_Use_Flo_Neg_Seq_Aff", "Emi_CO2_Lan_Use_Flo_Pos_Emi_Lan_Use_Cha"),
                                 "Mt CO2/yr", as.character(years)),
                            c("scenario", "region", "variable", "unit", "year")) %>%
    transmute(key = names(scenario_names)[match(scenario, scenario_names)], variable, year = as.integer(year), value)
  hub <- read_gdx_filtered(hub_file, "IAMC_Template",
                           list(unname(hub_names), "World",
                                c("Car_Rem_Bio_wit_CCS", "Car_Rem_Dir_Air_Cap_wit_CCS", "Car_Rem_Enh_Wea", "Car_Rem_Bio",
                                  "Car_Rem_Soi_Car_Seq", "Prc_Car"), as.character(years)),
                           c("scenario", "region", "variable", "year")) %>%
    transmute(key = names(hub_names)[match(scenario, hub_names)], variable, year = as.integer(year), value)
  basins <- rgdx(alpha_file, list(name = "plCro_load", form = "sparse", compress = TRUE))$uels
  rent <- read_gdx_filtered(alpha_file, "plCro_load", list(unname(scenario_names[keys]), basins[[2]], basins[[3]], "2100"),
                            c("scenario", "basin", "country", "year")) %>%
    filter(value != 0) %>%
    inner_join(read_gdx_filtered(alpha_file, "qlCro_load", list(scenario_names[["BAU"]], basins[[2]], basins[[3]], "2100"),
                                 c("scenario", "basin", "country", "year")) %>%
                 filter(value != 0) %>% select(basin, country, weight = value),
               by = c("basin", "country")) %>%
    group_by(scenario) %>%
    summarise(value = sum(value * weight) / sum(weight), .groups = "drop") %>%
    transmute(key = names(scenario_names)[match(scenario, scenario_names)], variable = "cropland_rent", year = 2100L, value)
  bii <- lapply(keys, function(k) {
    read_csv(file.path(data_dir, "BII", "csv", paste0("BII_regionagg_", scenario_names[[k]], "_default_area.csv")),
             show_col_types = FALSE) %>%
      filter(region == "World") %>%
      transmute(key = k, variable = "BII", year = 2100L, value = 100 * as.numeric(v_2100))
  }) %>% bind_rows()
  intake <- read_agmip("AGMIP_agg", keys, "World", "CALI", "tot", "kcal/cap/d") %>%
    transmute(key = scenario, variable = "food_intake", year = 2100L, value)
  bind_rows(plum, hub, rent, bii, intake) %>% write_csv(cache)
}
inputs <- read_csv(cache, show_col_types = FALSE)

# Indicators -------------------------------------------------------------------------------------

flows <- inputs %>%
  filter(year %in% years, !variable %in% c("cropland_rent", "BII", "food_intake", "Prc_Car")) %>%
  complete(key, variable, year = years, fill = list(value = 0)) %>%
  group_by(key, variable) %>%
  arrange(year, .by_group = TRUE) %>%
  summarise(value = cumulative(year, value) / 1000, .groups = "drop")
removal_sources <- c(Emi_CO2_Lan_Use_Flo_Neg_Seq_Aff = "Planted forest", Car_Rem_Bio_wit_CCS = "BECCS",
                     Car_Rem_Bio = "Biochar", Car_Rem_Soi_Car_Seq = "Soil carbon",
                     Car_Rem_Enh_Wea = "Enhanced weathering", Car_Rem_Dir_Air_Cap_wit_CCS = "DACCS")
removal <- flows %>%
  filter(variable %in% names(removal_sources)) %>%
  mutate(value = if_else(variable == "Emi_CO2_Lan_Use_Flo_Neg_Seq_Aff", -value, value),
         source = unname(removal_sources[variable]))
single <- bind_rows(
  inputs %>% filter(variable == "cropland_rent") %>% mutate(value = 100 * value / value[key == "BAU"]),
  inputs %>% filter(variable == "Prc_Car", year == 2100),
  flows %>% filter(variable == "Emi_CO2_Lan_Use_Flo_Pos_Emi_Lan_Use_Cha"),
  inputs %>% filter(variable == "BII")
) %>% select(key, variable, value)
stopifnot(nrow(single) == 4 * length(keys), all(is.finite(single$value)), nrow(removal) == 6 * length(keys))
write_csv(bind_rows(single, removal %>% transmute(key, variable = paste("removal", source), value)),
          file.path(main_data_dir, "figure_6.csv"))

# Panels ---------------------------------------------------------------------------------------------

scenario_labels <- c(BAU = "BAU", PROT = "PROT", MITI = "MITI", MITI_PROT = "MITI_PROT", FOODPOL_PROT = "+ food policies",
                     LowCDR_PROT = "+ low land CDR", LowCDR_FOODPOL_PROT = "+ low land CDR\n+ food policies")
scenario_groups <- c(BAU = "No mitigation", PROT = "No mitigation", MITI = "Mitigation", MITI_PROT = "Mitigation",
                     FOODPOL_PROT = "Food policies", LowCDR_PROT = "Low land CDR", LowCDR_FOODPOL_PROT = "Combined")
group_colours <- c(`No mitigation` = "#8C8C8C", Mitigation = "#4E79A7", `Food policies` = "#59A14F", `Low land CDR` = "#F28E2B", Combined = "#6A3D9A")
label_scenarios <- function(d) {
  d %>% mutate(group = factor(unname(scenario_groups[key]), levels = names(group_colours)),
               scenario = factor(unname(scenario_labels[key]), levels = unname(scenario_labels)))
}
figure_theme <- panel_theme + theme(axis.text.x = element_text(angle = 40, hjust = 1, size = 10.5))
bar_panel <- function(variable_name, y_label, limits = NULL) {
  d <- label_scenarios(filter(single, variable == variable_name))
  p <- ggplot(d, aes(scenario, value, fill = group)) +
    geom_col(width = 0.65) +
    scale_fill_manual(values = group_colours, guide = "none") +
    labs(x = NULL, y = y_label) +
    figure_theme
  if (!is.null(limits)) p <- p + coord_cartesian(ylim = limits)
  p
}
range_of <- function(variable_name, margin) range(single$value[single$variable == variable_name]) + c(-margin, margin)
land_variables <- c("Lan_Cov_Cro", "Lan_Cov_Cro_Non_Ene_Cro", "Lan_Cov_Cro_Ene_Cro_2nd_gen", "Lan_Cov_Pst", "Lan_Cov_Frs",
                    "Lan_Cov_Frs_Aff_and_Ref", "Lan_Cov_Oth_Nat_Lan", "Lan_Cov_Bui_Are")
# Built-up area is the same in every year and scenario, so its change (zero) is checked but not drawn.
land_classes <- c(`Food cropland` = "#D8A300", `Fallow cropland` = "#F0D77A", `Bioenergy cropland` = "#D55E00", Pasture = "#80B1D3",
                  `Planted forest` = "#1B9E77", `Natural forest` = "#00441B", `Other natural land` = "#A1D076")
land_change <- read_plum(keys, "WLD", land_variables, c(2020, 2100)) %>%
  pivot_wider(names_from = variable, values_from = value) %>%
  mutate(across(all_of(land_variables), ~ coalesce(.x, 0))) %>%
  transmute(key = scenario, year,
            `Food cropland` = Lan_Cov_Cro_Non_Ene_Cro,
            `Fallow cropland` = Lan_Cov_Cro - Lan_Cov_Cro_Non_Ene_Cro - Lan_Cov_Cro_Ene_Cro_2nd_gen,
            `Bioenergy cropland` = Lan_Cov_Cro_Ene_Cro_2nd_gen, Pasture = Lan_Cov_Pst,
            `Planted forest` = Lan_Cov_Frs_Aff_and_Ref, `Natural forest` = Lan_Cov_Frs - Lan_Cov_Frs_Aff_and_Ref,
            `Other natural land` = Lan_Cov_Oth_Nat_Lan, `Built-up area` = Lan_Cov_Bui_Are) %>%
  pivot_longer(-c(key, year), names_to = "class", values_to = "area") %>%
  pivot_wider(names_from = year, values_from = area) %>%
  transmute(key, class, value = `2100` - `2020`)
stopifnot(all(abs(land_change %>% group_by(key) %>% summarise(sum = sum(value)) %>% pull(sum)) < 1e-3),
          all(abs(land_change$value[land_change$class == "Built-up area"]) < 1e-3))
land_change <- filter(land_change, class != "Built-up area")
write_csv(land_change, file.path(main_data_dir, "figure_6a.csv"))
panel_a <- ggplot(label_scenarios(land_change) %>% mutate(class = factor(class, levels = rev(names(land_classes)))),
                  aes(scenario, value, fill = class)) +
  geom_col(width = 0.65, colour = "white", linewidth = 0.2) +
  geom_hline(yintercept = 0, colour = "grey30", linewidth = 0.4) +
  scale_fill_manual(values = land_classes, breaks = names(land_classes), name = NULL) +
  labs(x = NULL, y = "Change in world land,\n2020-2100 (Mha)") +
  figure_theme +
  theme(legend.position = "bottom", legend.key.size = unit(4.4, "mm"), legend.text = element_text(size = 11.5)) +
  guides(fill = guide_legend(nrow = 3))
panel_b <- bar_panel("cropland_rent", "Cropland rent\n(BAU = 100)") +
  geom_hline(yintercept = 100, colour = "grey40", linewidth = 0.3)
removal_colours <- c(DACCS = "#7F7F7F", `Enhanced weathering` = "#BAB0AC", `Soil carbon` = "#8E6BB0",
                     Biochar = "#EDC948", BECCS = "#E39150", `Planted forest` = "#1B9E77")
panel_c <- ggplot(label_scenarios(removal) %>% mutate(source = factor(source, levels = rev(names(removal_colours)))),
                  aes(scenario, value, fill = source)) +
  geom_col(width = 0.65) +
  scale_fill_manual(values = removal_colours, breaks = names(removal_colours), name = NULL,
                    labels = function(x) x) +
  labs(x = NULL, y = "CO2 removal (Gt CO2)") +
  figure_theme +
  theme(legend.position = "bottom", legend.key.size = unit(4.4, "mm"), legend.text = element_text(size = 11.5)) +
  guides(fill = guide_legend(ncol = 2))
panel_d <- bar_panel("Emi_CO2_Lan_Use_Flo_Pos_Emi_Lan_Use_Cha", "Land-use change CO2\nemissions (Gt CO2)")
panel_e <- bar_panel("Prc_Car", "Carbon price\n(USD/t CO2)")
panel_f <- bar_panel("BII", "BII", limits = range_of("BII", 0.15))

figure_6 <- (panel_a | panel_b | panel_c) / (panel_d | panel_e | panel_f) + plot_annotation(tag_levels = "a")
save_main_figure(figure_6, "figure_6", 15, 9.4)
print(as.data.frame(single %>% pivot_wider(names_from = variable, values_from = value)), digits = 4)
print(as.data.frame(removal %>% select(key, source, value) %>% pivot_wider(names_from = source, values_from = value)), digits = 4)
