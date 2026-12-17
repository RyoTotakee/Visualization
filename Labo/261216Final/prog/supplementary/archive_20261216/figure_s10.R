#!/usr/bin/env Rscript
# Supplementary Figure S10: effect of adding protected areas under each land-CDR setting of mitigation, world, 2100.
#   The effect is the change of the scenario with protection from the same scenario without protection, in % of the
#   scenario without protection: no mitigation (PROT vs BAU), mitigation without land CDR (NoAffNoBio), mitigation with
#   planted forest only (NoBio), mitigation with bioenergy only (NoAff) and mitigation with both (MITI_PROT vs MITI).
#   Crop production: AgMIP CRP, dry matter. Crop and livestock commodity price indices: consumer prices of the items
#   (crops: wht, RIC, CGR, OSD, SGC, VFN, ocr; livestock: RUM, NRM, DRY; AgMIP CONS value in USD divided by CONS in dry
#   matter) weighted by the BAU consumption of each item (Laspeyres index, as in Figures 4 and 5). Food intake: AgMIP
#   total food (tot), kcal per capita per day. All values are AgMIP aggregates of AIM-ALPHA.
#   DATA_VERSION=261215 Rscript prog/supplementary/figure_s10.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "supp_common.R"))
scenario_names <- c(scenario_names,
  NoAffNoBio = "SSP2NoAffNoBio_600C_2020NDC_NoCC_LandInt_global2",
  NoAffNoBio_PROT = "SSP2NoAffNoBio_protect_600C_2020NDC_NoCC_LandInt_global2",
  NoBio = "SSP2NoBio_600C_2020NDC_NoCC_LandInt_global2", NoBio_PROT = "SSP2NoBio_protect_600C_2020NDC_NoCC_LandInt_global2",
  NoAff = "SSP2NoAff_600C_2020NDC_NoCC_LandInt_global2", NoAff_PROT = "SSP2NoAff_protect_600C_2020NDC_NoCC_LandInt_global2")
pairs <- tribble(
  ~setting,                                ~without,     ~with,
  "No mitigation",                         "BAU",        "PROT",
  "Mitigation without land CDR",           "NoAffNoBio", "NoAffNoBio_PROT",
  "Mitigation with planted forest only",   "NoBio",      "NoBio_PROT",
  "Mitigation with bioenergy only",        "NoAff",      "NoAff_PROT",
  "Mitigation with planted forest and bioenergy (MITI)", "MITI", "MITI_PROT")
keys <- unique(c(pairs$without, pairs$with))
crop_items <- c("wht", "RIC", "CGR", "OSD", "SGC", "VFN", "ocr")
livestock_items <- c("RUM", "NRM", "DRY")
indicator_levels <- c("Crop production", "Crop commodity price index", "Livestock commodity price index", "Food intake")

cache <- file.path(supp_data_dir, "figure_s10_inputs.csv")
if (!file.exists(cache)) {
  bind_rows(read_agmip("AGMIP_agg", keys, "World", "PROD", "CRP", "1000 t DM"),
            read_agmip("AGMIP_agg", keys, "World", "CONS", c(crop_items, livestock_items), c("1000 t DM", "USD")),
            read_agmip("AGMIP_agg", keys, "World", "CALI", "tot", "kcal/cap/d")) %>%
    write_csv(cache)
}
inputs <- read_csv(cache, show_col_types = FALSE)
stopifnot(all(keys %in% inputs$scenario))
consumption <- inputs %>%
  filter(variable == "CONS") %>%
  select(scenario, item, unit, value) %>%
  pivot_wider(names_from = unit, values_from = value) %>%
  mutate(price = USD / `1000 t DM`,
         indicator = if_else(item %in% crop_items, "Crop commodity price index", "Livestock commodity price index"))
price_index <- consumption %>%
  inner_join(consumption %>% filter(scenario == "BAU") %>% select(item, q_bau = `1000 t DM`, p_bau = price), by = "item") %>%
  filter(q_bau > 0) %>%
  group_by(scenario, indicator) %>%
  summarise(value = sum(price * q_bau) / sum(p_bau * q_bau), .groups = "drop")
indicators <- bind_rows(price_index,
                        inputs %>% filter(variable == "PROD") %>% transmute(scenario, indicator = "Crop production", value),
                        inputs %>% filter(variable == "CALI") %>% transmute(scenario, indicator = "Food intake", value))
effects <- pairs %>%
  inner_join(indicators %>% rename(without = scenario, value_without = value), by = "without", relationship = "many-to-many") %>%
  inner_join(indicators %>% rename(with = scenario, value_with = value), by = c("with", "indicator")) %>%
  mutate(change = 100 * (value_with / value_without - 1),
         setting = factor(setting, levels = rev(pairs$setting)),
         indicator = factor(indicator, levels = indicator_levels))
stopifnot(nrow(effects) == nrow(pairs) * length(indicator_levels), all(is.finite(effects$change)))
write_csv(effects, file.path(supp_data_dir, "figure_s10.csv"))

setting_colours <- setNames(c("#8C8C8C", "#B9B9B9", "#1B9E77", "#E39150", "#4E79A7"), pairs$setting)
figure <- ggplot(effects, aes(change, setting, fill = setting)) +
  geom_vline(xintercept = 0, colour = "grey40", linewidth = 0.3) +
  geom_col(width = 0.65) +
  facet_wrap(~indicator, nrow = 1, scales = "free_x", labeller = label_wrap_gen(16)) +
  scale_fill_manual(values = setting_colours, guide = "none") +
  scale_y_discrete(labels = scales::label_wrap(28)) +
  labs(x = "Change from adding protected areas (%)", y = NULL) +
  panel_theme +
  theme(strip.text = element_text(face = "bold", size = 12), panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.3))
save_supp_figure(figure, "figure_s10", 13, 4.6)
print(as.data.frame(effects %>% select(setting, indicator, change) %>% pivot_wider(names_from = indicator, values_from = change)),
      digits = 3)
