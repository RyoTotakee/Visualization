#!/usr/bin/env Rscript
# Supplementary Figure S4: time series of the main indicators, world, 2020-2100.
#   a: effect of adding protected areas on the crop commodity price index (points), without mitigation (PROT - BAU) and
#      with mitigation (MITI_PROT - MITI).
#   b-f: BAU, MITI_PROT and MITI_PROT with food policies, low land CDR and both.
#   b: crop commodity price index (BAU = 100 in each year; as in Figures 4 and 5).
#   c: food intake (AgMIP total food, kcal per capita per day).
#   d: natural land (AIM-PLUM natural forest, i.e. forest excluding planted forest, plus other natural land, Mha).
#   e: gross land-use change CO2 emissions (AIM-PLUM Emi_CO2_Lan_Use_Flo_Pos_Emi_Lan_Use_Cha, Gt CO2 per year).
#   f: BII (area-weighted world aggregate, x 100).
# Price indices and food intake start in 2030, the first year of the AgMIP output after the base year used here.
#   DATA_VERSION=261215 Rscript prog/supplementary/figure_s4.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "supp_common.R"))
keys <- main_keys
market_years <- seq(2030, 2100, 10)
land_years <- seq(2020, 2100, 10)
crop_items <- c("wht", "RIC", "CGR", "OSD", "SGC", "VFN", "ocr")
livestock_items <- c("RUM", "NRM", "DRY")

cache <- file.path(supp_data_dir, "figure_s4_inputs.csv")
if (!file.exists(cache)) {
  agmip <- bind_rows(lapply(market_years, function(y) bind_rows(
    read_agmip("AGMIP_agg", keys, "World", "CONS", c(crop_items, livestock_items), c("1000 t DM", "USD"), year = y),
    read_agmip("AGMIP_agg", keys, "World", "CALI", "tot", "kcal/cap/d", year = y)))) %>%
    transmute(key = scenario, variable = paste(variable, item, unit, sep = "|"), year = as.integer(year), value)
  land <- read_plum(keys, "WLD", c("Lan_Cov_Frs", "Lan_Cov_Frs_Aff_and_Ref", "Lan_Cov_Oth_Nat_Lan"), land_years) %>%
    transmute(key = scenario, variable, year, value)
  luc <- read_gdx_filtered(plum_file, "IAMCTemp", list(unname(scenario_names[keys]), "World", "Emi_CO2_Lan_Use_Flo_Pos_Emi_Lan_Use_Cha",
                                                       "Mt CO2/yr", as.character(land_years)),
                           c("scenario", "region", "variable", "unit", "year")) %>%
    transmute(key = names(scenario_names)[match(scenario, scenario_names)], variable, year = as.integer(year), value)
  bii <- bind_rows(lapply(keys, function(k)
    read_csv(file.path(data_dir, "BII", "csv", paste0("BII_regionagg_", scenario_names[[k]], "_default_area.csv")), show_col_types = FALSE) %>%
      filter(region == "World") %>% select(starts_with("v_")) %>%
      pivot_longer(everything(), names_to = "year", values_to = "value") %>%
      transmute(key = k, variable = "BII", year = as.integer(sub("v_", "", year)), value = as.numeric(value))))
  bind_rows(agmip, land, luc, bii) %>% write_csv(cache)
}
inputs <- read_csv(cache, show_col_types = FALSE)
stopifnot(all(keys %in% inputs$key))

consumption <- inputs %>%
  filter(grepl("^CONS", variable)) %>%
  separate(variable, c("variable", "item", "unit"), sep = "\\|") %>%
  select(key, year, item, unit, value) %>%
  pivot_wider(names_from = unit, values_from = value) %>%
  mutate(price = USD / `1000 t DM`, indicator = if_else(item %in% crop_items, "crop_price", "livestock_price"))
price_index <- consumption %>%
  inner_join(consumption %>% filter(key == "BAU") %>% select(year, item, q_bau = `1000 t DM`, p_bau = price), by = c("year", "item")) %>%
  filter(q_bau > 0) %>%
  group_by(key, year, indicator) %>%
  summarise(value = 100 * sum(price * q_bau) / sum(p_bau * q_bau), .groups = "drop")
land <- inputs %>%
  filter(variable %in% c("Lan_Cov_Frs", "Lan_Cov_Frs_Aff_and_Ref", "Lan_Cov_Oth_Nat_Lan")) %>%
  pivot_wider(names_from = variable, values_from = value) %>%
  transmute(key, year, indicator = "natural_land", value = Lan_Cov_Frs - Lan_Cov_Frs_Aff_and_Ref + Lan_Cov_Oth_Nat_Lan)
series <- bind_rows(price_index,
                    inputs %>% filter(grepl("^CALI", variable)) %>% transmute(key, year, indicator = "intake", value),
                    land,
                    inputs %>% filter(variable == "Emi_CO2_Lan_Use_Flo_Pos_Emi_Lan_Use_Cha") %>%
                      transmute(key, year, indicator = "luc_emissions", value = value / 1000),
                    inputs %>% filter(variable == "BII", year %in% land_years) %>% transmute(key, year, indicator = "BII", value = 100 * value))
stopifnot(all(is.finite(series$value)))
protection_effect <- price_index %>%
  filter(indicator == "crop_price") %>%
  select(key, year, value) %>%
  pivot_wider(names_from = key, values_from = value) %>%
  transmute(year, `No mitigation (PROT − BAU)` = PROT - BAU, `Mitigation (MITI_PROT − MITI)` = MITI_PROT - MITI) %>%
  pivot_longer(-year, names_to = "context", values_to = "value") %>%
  mutate(context = factor(context, levels = c("No mitigation (PROT − BAU)", "Mitigation (MITI_PROT − MITI)")))
write_csv(series, file.path(supp_data_dir, "figure_s4.csv"))
write_csv(protection_effect, file.path(supp_data_dir, "figure_s4a.csv"))
print(as.data.frame(protection_effect %>% pivot_wider(names_from = context, values_from = value)), digits = 3)

panel_a <- ggplot(protection_effect, aes(year, value, colour = context)) +
  geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.3) +
  geom_line(linewidth = 0.9) + geom_point(size = 1.6) +
  scale_colour_manual(values = c(`No mitigation (PROT − BAU)` = "#8C8C8C", `Mitigation (MITI_PROT − MITI)` = "#4E79A7"), name = NULL) +
  scale_x_continuous(breaks = c(2030, 2060, 2100)) +
  labs(x = NULL, y = "Effect of protection on crop\ncommodity price index (points)", tag = "a") +
  panel_theme + theme(legend.position = "bottom", legend.text = element_text(size = 10)) +
  guides(colour = guide_legend(ncol = 1))
line_panel <- function(variable, y_label, tag) {
  d <- series %>% filter(indicator == variable, key %in% line_keys) %>%
    mutate(scenario = factor(unname(line_labels[key]), levels = unname(line_labels)))
  ggplot(d, aes(year, value, colour = scenario)) +
    geom_line(linewidth = 0.9) +
    scale_colour_manual(values = line_colours, name = NULL) +
    scale_x_continuous(breaks = if (min(d$year) > 2020) c(2030, 2060, 2100) else c(2020, 2060, 2100)) +
    labs(x = NULL, y = y_label, tag = tag) +
    panel_theme
}
figure <- (wrap_elements(full = panel_a) | line_panel("crop_price", "Crop commodity price\nindex (BAU = 100)", "b") |
             line_panel("intake", "Food intake\n(kcal per capita per day)", "c")) /
  (line_panel("natural_land", "Natural land (Mha)", "d") |
     line_panel("luc_emissions", "Land-use change CO2\nemissions (Gt CO2/yr)", "e") |
     line_panel("BII", "BII", "f")) +
  plot_layout(guides = "collect") & theme(legend.position = "bottom") & guides(colour = guide_legend(nrow = 2))
save_supp_figure(figure, "figure_s4", 14, 10)
