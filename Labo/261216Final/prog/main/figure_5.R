#!/usr/bin/env Rscript
# Figure 5: effects of mitigation options, protection, food policies and lower land CDR on prices and food intake.
#   a: world crop and livestock commodity price indices and food intake in 2100 (BAU = 100), changed step by step from
#      BAU. Each step is a hierarchical Shapley contribution:
#        - mitigation without land CDR (NoAffNoBio), planted forest (+ NoBio) and bioenergy (+ MITI): Shapley values of
#          the three options given mitigation, averaged over the scenarios without and with protection;
#        - protection: mean of PROT - BAU and MITI_PROT - MITI;
#        - diet and waste (FOODDS), productivity and trade (FOODSS) and low land CDR (LowCDR) under MITI_PROT:
#          three-factor Shapley values over the eight combinations (FOODPOL is FOODDS with FOODSS).
#      The steps add up to LowCDR_FOODPOL_PROT. Commodity price indices: consumer prices of the items (crops: wht, RIC,
#      CGR, OSD, SGC, VFN, ocr; livestock: RUM, NRM, DRY; AgMIP CONS value in USD divided by CONS in dry matter)
#      weighted by the BAU consumption of each item (Laspeyres index). Food intake: AgMIP total food (tot), kcal per
#      capita per day.
#   b: food intake change from BAU in 2100 (kcal per capita per day) by R10 region under MITI_PROT, MITI_PROT with low
#      land CDR, MITI_PROT with food policies (FOODPOL) and MITI_PROT with both.
# All values are AgMIP aggregates of AIM-ALPHA.
#   DATA_VERSION=261215 Rscript prog/main/figure_5.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "main_common.R"))
theme_set(theme_classic(base_size = 13.5))
scenario_names <- c(scenario_names,
  NoAffNoBio = "SSP2NoAffNoBio_600C_2020NDC_NoCC_LandInt_global2",
  NoAffNoBio_PROT = "SSP2NoAffNoBio_protect_600C_2020NDC_NoCC_LandInt_global2",
  NoBio = "SSP2NoBio_600C_2020NDC_NoCC_LandInt_global2", NoBio_PROT = "SSP2NoBio_protect_600C_2020NDC_NoCC_LandInt_global2",
  NoAff = "SSP2NoAff_600C_2020NDC_NoCC_LandInt_global2", NoAff_PROT = "SSP2NoAff_protect_600C_2020NDC_NoCC_LandInt_global2",
  FOODDS_PROT = "SSP2_FOODDS_protect_600C_2020NDC_NoCC_LandInt_global2",
  FOODSS_PROT = "SSP2_FOODSS_protect_600C_2020NDC_NoCC_LandInt_global2",
  FOODPOL_PROT = "SSP2_FOODPOL_protect_600C_2020NDC_NoCC_LandInt_global2",
  LowCDR_PROT = "SSP2LowCDR_protect_600C_2020NDC_NoCC_LandInt_global2",
  LowCDR_FOODPOL_PROT = "SSP2LowCDR_FOODPOL_protect_600C_2020NDC_NoCC_LandInt_global2",
  LowCDR_FOODDS_PROT = "SSP2LowCDR_FOODDS_protect_600C_2020NDC_NoCC_LandInt_global2",
  LowCDR_FOODSS_PROT = "SSP2LowCDR_FOODSS_protect_600C_2020NDC_NoCC_LandInt_global2")
crop_items <- c("wht", "RIC", "CGR", "OSD", "SGC", "VFN", "ocr")
livestock_items <- c("RUM", "NRM", "DRY")

# 1. Mapping and aggregation ------------------------------------------------------------------
# Regions: the R10 aggregates written by AIM-ALPHA (AGMIP_agg, AIM-ALPHA country-to-region mapping), so no
# aggregation is done here.
market_cache <- file.path(main_data_dir, "figure_5_agmip.csv")
if (!file.exists(market_cache)) {
  regions <- c("World", names(r10_labels))
  bind_rows(read_agmip("AGMIP_agg", names(scenario_names), regions, "CONS", c(crop_items, livestock_items),
                       c("1000 t DM", "USD")),
            read_agmip("AGMIP_agg", names(scenario_names), regions, "CALI", "tot", "kcal/cap/d")) %>%
    write_csv(market_cache)
}
market <- read_csv(market_cache, show_col_types = FALSE)
stopifnot(all(names(scenario_names) %in% market$scenario),
          all(market$value[market$variable == "CALI" & market$region == "World"] > 0))

# Indicators -------------------------------------------------------------------------------------

consumption <- market %>%
  filter(variable == "CONS") %>%
  select(scenario, region, item, unit, value) %>%
  pivot_wider(names_from = unit, values_from = value) %>%
  mutate(price = USD / `1000 t DM`,
         indicator = if_else(item %in% crop_items, "Crop commodity price index", "Livestock commodity price index"))
price_index <- consumption %>%
  inner_join(consumption %>% filter(scenario == "BAU") %>% select(region, item, q_bau = `1000 t DM`, p_bau = price),
             by = c("region", "item")) %>%
  filter(q_bau > 0)
stopifnot(all(is.finite(price_index$price)))
price_index <- price_index %>%
  group_by(scenario, region, indicator) %>%
  summarise(value = sum(price * q_bau) / sum(p_bau * q_bau), .groups = "drop")
indicators <- bind_rows(price_index,
                        market %>% filter(variable == "CALI") %>% transmute(scenario, region, indicator = "Food intake", value))

# Panel a: hierarchical Shapley steps (world) ---------------------------------------------------------

step_labels <- c(BAU = "BAU", NoAffNoBio = "+ mitigation (no land CDR)", NoBio = "+ planted forest", MITI = "+ bioenergy",
                 MITI_PROT = "+ protection", FOODDS_PROT = "+ diet & waste", FOODPOL_PROT = "+ productivity & trade",
                 LowCDR_FOODPOL_PROT = "+ low land CDR")
step_indicators <- c("Crop commodity price index", "Livestock commodity price index", "Food intake")
steps <- indicators %>%
  filter(region == "World", indicator %in% step_indicators) %>%
  group_by(indicator) %>%
  group_modify(function(d, key) {
    index <- setNames(100 * d$value / d$value[d$scenario == "BAU"], d$scenario)
    split_options <- function(suffix, base) {
      none <- index[[paste0("NoAffNoBio", suffix)]]
      forest <- index[[paste0("NoBio", suffix)]]
      bio <- index[[paste0("NoAff", suffix)]]
      both <- index[[paste0("MITI", suffix)]]
      c(core = none - base, forest = mean(c(forest - none, both - bio)), bio = mean(c(bio - none, both - forest)))
    }
    mitigation <- (split_options("", index[["BAU"]]) + split_options("_PROT", index[["PROT"]])) / 2
    protection <- mean(c(index[["PROT"]] - index[["BAU"]], index[["MITI_PROT"]] - index[["MITI"]]))
    combination <- c(none = "MITI_PROT", D = "FOODDS_PROT", S = "FOODSS_PROT", L = "LowCDR_PROT", DS = "FOODPOL_PROT",
                     DL = "LowCDR_FOODDS_PROT", SL = "LowCDR_FOODSS_PROT", DSL = "LowCDR_FOODPOL_PROT")
    v <- function(set) index[[combination[[if (set == "") "none" else set]]]]
    canonical <- function(factors) paste0(intersect(c("D", "S", "L"), factors), collapse = "")
    shapley <- function(factor, others) {
      subsets <- list(character(0), others[1], others[2], others)
      weights <- c(1 / 3, 1 / 6, 1 / 6, 1 / 3)
      sum(weights * sapply(subsets, function(set) v(canonical(c(set, factor))) - v(canonical(set))))
    }
    diet <- shapley("D", c("S", "L"))
    supply <- shapley("S", c("D", "L"))
    low_cdr <- shapley("L", c("D", "S"))
    tibble(step = names(step_labels)[-1],
           contribution = c(mitigation[["core"]], mitigation[["forest"]], mitigation[["bio"]], protection, diet, supply,
                            low_cdr))
  }) %>%
  ungroup()
write_csv(steps, file.path(main_data_dir, "figure_5a.csv"))
chart_data <- steps %>%
  group_by(indicator) %>%
  mutate(end = 100 + cumsum(contribution), start = end - contribution) %>%
  ungroup() %>%
  bind_rows(tibble(indicator = step_indicators, step = "BAU", contribution = 0, start = 100, end = 100)) %>%
  mutate(position = match(step, names(step_labels)),
         direction = case_when(step == "BAU" ~ "BAU",
                               indicator != "Food intake" & contribution >= 0 ~ "Adverse",
                               indicator == "Food intake" & contribution < 0 ~ "Adverse",
                               TRUE ~ "Favourable"),
         label = if_else(step == "BAU", "100.0", sprintf("%+.1f", contribution)),
         indicator = factor(indicator, levels = step_indicators))
panel_a <- ggplot(chart_data) +
  geom_hline(yintercept = 100, colour = "grey60", linewidth = 0.3) +
  geom_rect(data = filter(chart_data, step != "BAU"),
            aes(xmin = position - 0.35, xmax = position + 0.35, ymin = start, ymax = end, fill = direction)) +
  geom_segment(data = filter(chart_data, step == "BAU"),
               aes(x = position - 0.35, xend = position + 0.35, y = end, yend = end), linewidth = 0.8) +
  geom_text(aes(position, pmax(start, end), label = label), vjust = -0.4, size = 3.6) +
  facet_wrap(~indicator, nrow = 1, scales = "free_y") +
  scale_x_continuous(breaks = seq_along(step_labels), labels = step_labels, expand = expansion(add = 0.5)) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.12))) +
  scale_fill_manual(values = c(Adverse = "#C85C42", Favourable = "#28877A"), guide = "none") +
  labs(x = NULL, y = "Index in 2100 (BAU = 100)") +
  panel_theme + theme(axis.text.x = element_text(size = 10.5, angle = 35, hjust = 1))

# Panel b: regional food intake under food policies and low land CDR ------------------------------------

intake_labels <- c(MITI_PROT = "MITI_PROT", LowCDR_PROT = "MITI_PROT, low land CDR", FOODPOL_PROT = "MITI_PROT, food policies",
                   LowCDR_FOODPOL_PROT = "MITI_PROT, low land CDR + food policies")
intake_colours <- setNames(c("#7A7A7A", "#E69F00", "#56B4E9", "#0072B2"), unname(intake_labels))
intake <- indicators %>%
  filter(indicator == "Food intake", scenario %in% c("BAU", names(intake_labels))) %>%
  group_by(region) %>%
  mutate(change = value - value[scenario == "BAU"]) %>%
  ungroup() %>%
  filter(scenario != "BAU") %>%
  mutate(scenario = factor(unname(intake_labels[scenario]), levels = unname(intake_labels)),
         region = factor(if_else(region == "World", "World", unname(r10_labels[region])), levels = c("World", unname(r10_labels))))
write_csv(intake, file.path(main_data_dir, "figure_5b.csv"))
panel_b <- ggplot(intake, aes(region, change, fill = scenario)) +
  geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.3) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  scale_x_discrete(labels = scales::label_wrap(10)) +
  scale_fill_manual(values = intake_colours, name = NULL) +
  labs(x = NULL, y = "Food intake change\nfrom BAU (kcal per\ncapita per day)") +
  panel_theme

save_main_figure((panel_a / panel_b) + plot_layout(heights = c(1, 0.85)) + plot_annotation(tag_levels = "a"),
                 "figure_5", 13.5, 9.8)
print(as.data.frame(steps %>% mutate(contribution = round(contribution, 2)) %>%
                      pivot_wider(names_from = indicator, values_from = contribution)))
print(as.data.frame(intake %>% select(region, scenario, change) %>% mutate(change = round(change, 1)) %>%
                      pivot_wider(names_from = scenario, values_from = change)))
