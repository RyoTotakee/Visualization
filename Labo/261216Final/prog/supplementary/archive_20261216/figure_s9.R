#!/usr/bin/env Rscript
# Supplementary Figure S9: sensitivity of the main results to the protection map. Each protected scenario is run with
# the default protection map of AIM-PLUM (WildArea, KBA and WDPA; "protect") and with the map of Wu et al.
# ("protectWu"). World, 2100 (CO2 removal: cumulative 2020-2100).
#   a: protected area (AIM-PLUM Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra, Mha).
#   b: crop and c: livestock commodity price index (BAU = 100; as in Figures 4 and 5).
#   d: food intake (AgMIP total food, kcal per capita per day). e: BII (area-weighted world aggregate, x 100).
#   f: CO2 removal: planted forest (AIM-PLUM) plus BECCS, DACCS, enhanced weathering, biochar and soil carbon (AIM-Hub),
#      cumulative 2020-2100 (Gt CO2), as in Figure 6c.
# Dashed lines: BAU (a-e) and MITI (f).
#   DATA_VERSION=261215 Rscript prog/supplementary/figure_s9.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "supp_common.R"))
pairs <- tribble(~case, ~default, ~wu,
                 "PROT", "PROT", "PROTWu", "MITI_PROT", "MITI_PROT", "MITI_PROTWu",
                 "+ food policies", "FOODPOL_PROT", "FOODPOL_PROTWu", "+ low land CDR", "LowCDR_PROT", "LowCDR_PROTWu",
                 "+ low land CDR\n+ food policies", "LowCDR_FOODPOL_PROT", "LowCDR_FOODPOL_PROTWu")
keys <- c("BAU", "MITI", pairs$default, pairs$wu)
years <- seq(2020, 2100, 10)
crop_items <- c("wht", "RIC", "CGR", "OSD", "SGC", "VFN", "ocr")
livestock_items <- c("RUM", "NRM", "DRY")
cache <- file.path(supp_data_dir, "figure_s9_inputs.csv")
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
write_csv(values, file.path(supp_data_dir, "figure_s9.csv"))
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
figure <- (panel("protected", "Protected area (Mha)", "a", "BAU") |
             panel("crop", "Crop commodity price\nindex (BAU = 100)", "b", "BAU") |
             panel("livestock", "Livestock commodity price\nindex (BAU = 100)", "c", "BAU")) /
  (panel("intake", "Food intake\n(kcal per capita per day)", "d", "BAU", range_of("intake", 60)) |
     panel("BII", "BII", "e", "BAU", range_of("BII", 0.3)) |
     panel("removal", "CO2 removal,\n2020-2100 (Gt CO2)", "f", "MITI")) +
  plot_layout(guides = "collect") & theme(legend.position = "bottom")
save_supp_figure(figure, "figure_s9", 15, 10)
