#!/usr/bin/env Rscript
# Figure 4: agricultural market effects of mitigation, protection and their interaction.
#   a, b: change from BAU in 2100 split into mitigation (MITI - BAU), protection (PROT - BAU) and interaction
#         (MITI_PROT - MITI - PROT + BAU), in % of BAU; world (a) and R10 regions (b). Crop and livestock production:
#         AgMIP CRP and LSP in dry matter; food intake: AgMIP total food (tot), kcal per capita per day.
#         Crop and livestock commodity price indices: consumer prices of the items (crops: wht, RIC, CGR, OSD, SGC, VFN,
#         ocr; livestock: RUM, NRM, DRY; AgMIP CONS value in USD divided by CONS in dry matter) weighted by the BAU
#         consumption of each item (Laspeyres index, BAU = 1). The AIM-ALPHA producer price excludes abatement costs and charges on
#         residual emissions; the consumer price includes them.
#   c-e:  country change from adding protected areas under mitigation (MITI_PROT - MITI, 2100) against the added
#         protected area, for countries above and below the median land-CDR share under MITI. Lines are weighted
#         least-squares fits (weights: MITI crop production, crop consumption and population) with R^2 and p of the slope.
#         Crop production, consumption and net exports: AgMIP CRP, dry matter; food intake: AgMIP total food (tot),
#         kcal per capita per day; population: AgMIP TOT. Each panel uses the countries with a non-zero denominator of
#         its indicator in MITI (c: crop production, d: crop consumption, e: food intake); the median land-CDR share is
#         taken over all countries with land and population.
#   DATA_VERSION=261215 Rscript prog/main/figure_4.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "main_common.R"))
theme_set(theme_classic(base_size = 13.5))

# 1. Mapping and aggregation ------------------------------------------------------------------
# Regions (panel b): the R10 aggregates written by AIM-ALPHA (AGMIP_agg, AIM-ALPHA country-to-region mapping).
# Countries (panels c-e): AIM-ALPHA country outputs (AGMIP) joined with AIM-PLUM land by country, where the AIM-PLUM
# land of a country is the sum over its basins (see "Mapping and aggregation" in main_common.R).
market_cache <- file.path(main_data_dir, "figure_4_agmip_regions.csv")
if (!file.exists(market_cache)) {
  regions <- c("World", names(r10_labels))
  crop <- read_agmip("AGMIP_agg", names(scenario_names), regions, c("AREA", "PROD"), c("CRP", "LSP"), c("1000 ha", "1000 t DM")) %>%
    filter(value != 0)
  intake <- read_agmip("AGMIP_agg", names(scenario_names), regions, "CALI", "tot", "kcal/cap/d")
  bind_rows(crop, intake) %>% write_csv(market_cache)
}
crop_items <- c("wht", "RIC", "CGR", "OSD", "SGC", "VFN", "ocr")
livestock_items <- c("RUM", "NRM", "DRY")
consumption_cache <- file.path(main_data_dir, "figure_4_agmip_consumption.csv")
if (!file.exists(consumption_cache)) {
  read_agmip("AGMIP_agg", names(scenario_names), c("World", names(r10_labels)), "CONS", c(crop_items, livestock_items),
             c("1000 t DM", "USD")) %>%
    write_csv(consumption_cache)
}
country_cache <- file.path(main_data_dir, "figure_4_country.csv")
if (!file.exists(country_cache)) {
  country_r10 <- read_country_r10()
  plum_land <- read_plum_by_country(c("MITI", "MITI_PROT"),
                                    c("Lan_Cov", "Lan_Cov_Cro_Ene_Cro_2nd_gen", "Lan_Cov_Frs_Aff_and_Ref", "Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra"),
                                    2100) %>%
    mutate(variable = recode(variable, Lan_Cov = "total_land", Lan_Cov_Cro_Ene_Cro_2nd_gen = "bioenergy",
                             Lan_Cov_Frs_Aff_and_Ref = "planted_forest", Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra = "protected")) %>%
    select(scenario, country, variable, value)
  alpha_market <- read_agmip("AGMIP", c("MITI", "MITI_PROT"), country_r10$country, c("PROD", "CONS", "NETT", "CALI", "POPT"),
                             c("CRP", "TOT"), c("1000 t DM", "kcal/cap/d", "million")) %>%
    filter((item == "CRP" & variable %in% c("PROD", "CONS", "NETT") & unit == "1000 t DM") |
             (item == "TOT" & variable == "CALI" & unit == "kcal/cap/d") |
             (item == "TOT" & variable == "POPT" & unit == "million")) %>%
    transmute(scenario, country = region,
              variable = recode(variable, PROD = "production", CONS = "consumption", NETT = "net_exports",
                                CALI = "food_intake", POPT = "population"),
              value = if_else(unit == "1000 t DM", value / 1000, value))
  bind_rows(plum_land, alpha_market) %>%
    pivot_wider(names_from = c(variable, scenario), values_from = value, values_fill = 0) %>%
    inner_join(country_r10, by = "country") %>%
    write_csv(country_cache)
}

# Panels a and b: 2 x 2 decomposition of market effects -------------------------------------------

market_indicators <- c("Crop production", "Livestock production", "Crop commodity price index",
                       "Livestock commodity price index", "Food intake")
consumption <- read_csv(consumption_cache, show_col_types = FALSE) %>%
  select(scenario, region, item, unit, value) %>%
  pivot_wider(names_from = unit, values_from = value) %>%
  mutate(price = USD / `1000 t DM`,
         index = if_else(item %in% crop_items, "Crop commodity price index", "Livestock commodity price index"))
price_index <- consumption %>%
  inner_join(consumption %>% filter(scenario == "BAU") %>% select(region, item, q_bau = `1000 t DM`, p_bau = price),
             by = c("region", "item")) %>%
  filter(q_bau > 0)
stopifnot(all(is.finite(price_index$price)))
price_index <- price_index %>%
  group_by(scenario, region, index) %>%
  summarise(value = sum(price * q_bau) / sum(p_bau * q_bau), .groups = "drop") %>%
  pivot_wider(names_from = index, values_from = value)
market_wide <- read_csv(market_cache, show_col_types = FALSE) %>%
  select(scenario, region, variable, item, unit, value) %>%
  pivot_wider(names_from = c(variable, item, unit), values_from = value) %>%
  transmute(scenario, region,
            `Crop production` = `PROD_CRP_1000 t DM` / 1000,
            `Livestock production` = `PROD_LSP_1000 t DM` / 1000,
            `Food intake` = `CALI_tot_kcal/cap/d`) %>%
  inner_join(price_index, by = c("scenario", "region")) %>%
  pivot_longer(all_of(market_indicators), names_to = "indicator", values_to = "value") %>%
  pivot_wider(names_from = scenario, values_from = value)
effect_labels <- c(mitigation = "Mitigation", protection = "Protection", interaction = "Interaction")
effect_colours <- c(Mitigation = "#F28E2B", Protection = "#59A14F", Interaction = "#4E79A7")
decomposition <- market_wide %>%
  mutate(mitigation = 100 * (MITI - BAU) / BAU, protection = 100 * (PROT - BAU) / BAU,
         interaction = 100 * (MITI_PROT - MITI - PROT + BAU) / BAU, total = 100 * (MITI_PROT - BAU) / BAU)
write_csv(decomposition, file.path(main_data_dir, "figure_4ab.csv"))
decomposition_long <- decomposition %>%
  pivot_longer(names(effect_labels), names_to = "effect", values_to = "change") %>%
  mutate(effect = factor(unname(effect_labels[effect]), levels = rev(effect_labels)),
         indicator = factor(indicator, levels = market_indicators))
regional_order <- rev(unname(r10_labels))
panel_a <- ggplot(filter(decomposition_long, region == "World"), aes(indicator, change, fill = effect)) +
  geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.3) +
  geom_col(width = 0.6) +
  geom_point(data = filter(decomposition, region == "World") %>% mutate(indicator = factor(indicator, levels = market_indicators)),
             aes(indicator, total), inherit.aes = FALSE, shape = 18, size = 3.5) +
  scale_fill_manual(values = effect_colours, breaks = unname(effect_labels), name = NULL) +
  scale_x_discrete(labels = scales::label_wrap(10)) +
  theme(axis.text.x = element_text(size = 10.5)) +
  labs(x = NULL, y = "Change from BAU (%)") +
  panel_theme
panel_b <- ggplot(filter(decomposition_long, region != "World", !indicator %in% c("Crop production", "Livestock production")) %>%
                    mutate(region = factor(unname(r10_labels[region]), levels = regional_order)),
                  aes(change, region, fill = effect)) +
  geom_vline(xintercept = 0, colour = "grey40", linewidth = 0.3) +
  geom_col(width = 0.65) +
  geom_point(data = filter(decomposition, region != "World", !indicator %in% c("Crop production", "Livestock production")) %>%
               mutate(region = factor(unname(r10_labels[region]), levels = regional_order),
                      indicator = factor(indicator, levels = market_indicators)),
             aes(total, region), inherit.aes = FALSE, shape = 18, size = 3) +
  facet_wrap(~indicator, nrow = 1, scales = "free_x", labeller = label_wrap_gen(12)) +
  scale_fill_manual(values = effect_colours, breaks = unname(effect_labels), name = NULL) +
  labs(x = "Change from BAU (%)", y = NULL) +
  panel_theme + theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.3))
top <- (panel_a | panel_b) + plot_layout(widths = c(1.35, 1.9), guides = "collect") &
  plot_annotation(tag_levels = "a") & theme(legend.position = "bottom")

# Panels c-e: country responses to protection under mitigation ------------------------------------

# Countries with land in AIM-PLUM and population in AIM-ALPHA; an indicator is missing where its denominator is zero.
country <- read_csv(country_cache, show_col_types = FALSE) %>%
  filter(total_land_MITI > 0, population_MITI > 0) %>%
  mutate(cdr_share_pct = 100 * (bioenergy_MITI + planted_forest_MITI) / total_land_MITI,
         protection_added_pp = 100 * (protected_MITI_PROT - protected_MITI) / total_land_MITI,
         production_change_pct = if_else(production_MITI > 1e-8, 100 * (production_MITI_PROT / production_MITI - 1), NA_real_),
         import_dependence_change_pp = if_else(consumption_MITI > 1e-8 & consumption_MITI_PROT > 1e-8,
                                               100 * (-net_exports_MITI_PROT / consumption_MITI_PROT + net_exports_MITI / consumption_MITI),
                                               NA_real_),
         food_intake_change_pct = if_else(food_intake_MITI > 0, 100 * (food_intake_MITI_PROT / food_intake_MITI - 1), NA_real_))
stopifnot(all(is.finite(country$cdr_share_pct)), all(is.finite(country$protection_added_pp)),
          all(is.finite(na.omit(as.matrix(select(country, ends_with("_change_pct"), ends_with("_change_pp")))))))
cdr_median <- median(country$cdr_share_pct)
groups <- c(high = sprintf("Land CDR > %.1f%% of land", cdr_median), low = sprintf("Land CDR ≤ %.1f%% of land", cdr_median))
group_colours <- setNames(c("#D55E00", "#7A7A7A"), unname(groups))
country <- country %>%
  mutate(group = factor(ifelse(cdr_share_pct > cdr_median, groups[["high"]], groups[["low"]]), levels = unname(groups)))
write_csv(country, file.path(main_data_dir, "figure_4cde.csv"))
fit_text <- function(data) {
  fit <- lm(y ~ x, data = data, weights = weight)
  p <- summary(fit)$coefficients["x", "Pr(>|t|)"]
  sprintf("R² = %.2f, p %s", summary(fit)$r.squared, ifelse(p < 0.001, "< 0.001", sprintf("= %.3f", p)))
}
country_panel <- function(y, y_label, weight) {
  data <- country %>% mutate(x = protection_added_pp, y = .data[[y]], weight = .data[[weight]]) %>% filter(!is.na(y))
  stats <- data %>% group_by(group) %>% group_modify(~ tibble(label = fit_text(.x))) %>% ungroup() %>%
    mutate(label = paste0(group, ": ", label), row = as.integer(group))
  ggplot(data, aes(x, y, colour = group)) +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.3) +
    geom_point(aes(size = weight, fill = group), shape = 21, colour = "white", stroke = 0.3, alpha = 0.75) +
    geom_smooth(aes(weight = weight, fill = group), method = "lm", formula = y ~ x, linewidth = 1, alpha = 0.15) +
    geom_text(data = stats, aes(x = -Inf, y = Inf, label = label, colour = group), inherit.aes = FALSE,
              hjust = -0.03, vjust = 1.5 + 1.6 * (stats$row - 1), size = 3.2, show.legend = FALSE) +
    scale_colour_manual(values = group_colours, name = NULL) +
    scale_fill_manual(values = group_colours, name = NULL) +
    scale_size_area(max_size = 7, guide = "none") +
    labs(x = "Additional protected area (pp of land)", y = y_label) +
    panel_theme + theme(panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.3))
}
panel_c <- country_panel("production_change_pct", "Crop production change,\nMITI_PROT − MITI (%)", "production_MITI")
panel_d <- country_panel("import_dependence_change_pp", "Net-import dependence change,\nMITI_PROT − MITI (pp)", "consumption_MITI")
panel_e <- country_panel("food_intake_change_pct", "Food intake change,\nMITI_PROT − MITI (%)", "population_MITI")

figure_4 <- wrap_elements(full = top) /
  ((panel_c | panel_d | panel_e) + plot_layout(guides = "collect") & theme(legend.position = "bottom")) +
  plot_layout(heights = c(1, 0.8)) + plot_annotation(tag_levels = list(c("", "c", "d", "e")))
save_main_figure(figure_4, "figure_4", 14, 9.5)
cat("countries:", nrow(country), " median land-CDR share:", round(cdr_median, 2), "%\n")
weights <- c(production_change_pct = "production_MITI", import_dependence_change_pp = "consumption_MITI",
             food_intake_change_pct = "population_MITI")
for (v in names(weights)) {
  w <- weights[[v]]
  for (g in levels(country$group)) {
    d <- filter(country, group == g, !is.na(.data[[v]]))
    fit <- lm(d[[v]] ~ d$protection_added_pp, weights = d[[w]])
    cat(sprintf("%-28s %-26s n=%d slope=%.3f R2=%.2f p=%.2g\n", v, g, nrow(d), coef(fit)[2], summary(fit)$r.squared,
                summary(fit)$coefficients[2, 4]))
  }
}
