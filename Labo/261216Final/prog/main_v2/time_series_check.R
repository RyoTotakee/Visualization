source("prog/supplementary/supp_common.R")
keys <- main_keys
years <- c(2030, 2040, 2050, 2060, 2070, 2080, 2090, 2100)
crop_items <- c("wht", "RIC", "CGR", "OSD", "SGC", "VFN", "ocr"); livestock_items <- c("RUM", "NRM", "DRY")
cache <- file.path(dirname(main_output_dir), "main_v2", "time_series_check_agmip.csv")
if (!file.exists(cache)) {
  bind_rows(lapply(years, function(y) bind_rows(
    read_agmip("AGMIP_agg", keys, "World", "CONS", c(crop_items, livestock_items), c("1000 t DM", "USD"), year = y),
    read_agmip("AGMIP_agg", keys, "World", "CALI", "tot", "kcal/cap/d", year = y)))) %>% write_csv(cache)
}
agmip <- read_csv(cache, show_col_types = FALSE)
cons <- agmip %>% filter(variable == "CONS") %>% select(scenario, year, item, unit, value) %>%
  pivot_wider(names_from = unit, values_from = value) %>% mutate(price = USD / `1000 t DM`,
  indicator = if_else(item %in% crop_items, "crop_price", "livestock_price"))
idx <- cons %>% inner_join(cons %>% filter(scenario == "BAU") %>% select(year, item, q = `1000 t DM`, p = price), by = c("year", "item")) %>%
  group_by(scenario, year, indicator) %>% summarise(value = 100 * sum(price * q) / sum(p * q), .groups = "drop")
intake <- agmip %>% filter(variable == "CALI") %>% transmute(scenario, year, indicator = "intake", value)
plum <- read_plum(keys, "WLD", c("Lan_Cov_Frs", "Lan_Cov_Frs_Aff_and_Ref", "Lan_Cov_Oth_Nat_Lan", "Emi_CO2_Lan_Use_Flo_Pos_Emi_Lan_Use_Cha"), c(2020, years)) %>%
  pivot_wider(names_from = variable, values_from = value) %>%
  transmute(scenario, year, natural = Lan_Cov_Frs - Lan_Cov_Frs_Aff_and_Ref + Lan_Cov_Oth_Nat_Lan, luc = Emi_CO2_Lan_Use_Flo_Pos_Emi_Lan_Use_Cha / 1000) %>%
  pivot_longer(c(natural, luc), names_to = "indicator")
bii <- bind_rows(lapply(keys, function(k) read_csv(file.path(data_dir, "BII", "csv", paste0("BII_regionagg_", scenario_names[[k]], "_default_area.csv")), show_col_types = FALSE) %>%
  filter(region == "World") %>% select(starts_with("v_")) %>% pivot_longer(everything(), names_to = "year", values_to = "value") %>%
  transmute(scenario = k, year = as.integer(sub("v_", "", year)), indicator = "BII", value = 100 * value)))
all <- bind_rows(idx, intake, plum, bii) %>% filter(year %in% years)
write_csv(all, file.path(dirname(main_output_dir), "main_v2", "time_series_check.csv"))
for (ind in unique(all$indicator)) {
  cat("==", ind, "\n")
  print(as.data.frame(all %>% filter(indicator == ind) %>% select(scenario, year, value) %>% pivot_wider(names_from = year, values_from = value) %>%
    mutate(scenario = factor(scenario, levels = keys)) %>% arrange(scenario)), digits = 4)
}
