#!/usr/bin/env Rscript
# Supplementary Figure S5: regional results in 2100, change from BAU, six scenarios.
#   a: crop commodity price index (BAU = 100), b: livestock commodity price index (BAU = 100), c: food intake change
#   (kcal per capita per day). Price indices and food intake are defined as in Figures 4 and 5 (AgMIP aggregates of
#   AIM-ALPHA; Laspeyres indices of consumer prices weighted by the BAU consumption of each item and region).
#   DATA_VERSION=261215 Rscript prog/supplementary/figure_s5.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "supp_common.R"))
crop_items <- c("wht", "RIC", "CGR", "OSD", "SGC", "VFN", "ocr")
livestock_items <- c("RUM", "NRM", "DRY")
regions <- c("World", names(r10_labels))
cache <- file.path(supp_data_dir, "figure_s5_agmip.csv")
if (!file.exists(cache)) {
  bind_rows(read_agmip("AGMIP_agg", main_keys, regions, "CONS", c(crop_items, livestock_items), c("1000 t DM", "USD")),
            read_agmip("AGMIP_agg", main_keys, regions, "CALI", "tot", "kcal/cap/d")) %>%
    write_csv(cache)
}
market <- read_csv(cache, show_col_types = FALSE)
consumption <- market %>%
  filter(variable == "CONS") %>%
  select(scenario, region, item, unit, value) %>%
  pivot_wider(names_from = unit, values_from = value) %>%
  mutate(price = USD / `1000 t DM`, indicator = if_else(item %in% crop_items, "crop", "livestock"))
price_index <- consumption %>%
  inner_join(consumption %>% filter(scenario == "BAU") %>% select(region, item, q_bau = `1000 t DM`, p_bau = price),
             by = c("region", "item")) %>%
  filter(q_bau > 0) %>%
  group_by(scenario, region, indicator) %>%
  summarise(value = 100 * sum(price * q_bau) / sum(p_bau * q_bau), .groups = "drop")
intake <- market %>% filter(variable == "CALI") %>%
  group_by(region) %>% mutate(value = value - value[scenario == "BAU"]) %>% ungroup() %>%
  transmute(scenario, region, indicator = "intake", value)
results <- bind_rows(price_index, intake) %>%
  filter(scenario != "BAU") %>%
  mutate(region = factor(if_else(region == "World", "World", unname(r10_labels[region])), levels = c("World", unname(r10_labels))),
         group = factor(unname(scenario_groups[scenario]), levels = names(group_colours)),
         scenario = factor(unname(scenario_labels[scenario]), levels = unname(scenario_labels)))
stopifnot(all(is.finite(results$value)))
write_csv(results, file.path(supp_data_dir, "figure_s5.csv"))
scenario_fill <- c(PROT = "#BDBDBD", MITI = "#9DB7D5", MITI_PROT = "#4E79A7", FOODPOL_PROT = "#59A14F",
                   LowCDR_PROT = "#F28E2B", LowCDR_FOODPOL_PROT = "#6A3D9A")
names(scenario_fill) <- unname(scenario_labels[names(scenario_fill)])
region_panel <- function(key, y_label, baseline, tag, legend = FALSE) {
  ggplot(filter(results, indicator == key), aes(region, value - baseline, fill = scenario)) +
    geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.3) +
    geom_col(position = position_dodge(width = 0.85), width = 0.8) +
    scale_fill_manual(values = scenario_fill, name = NULL) +
    scale_x_discrete(labels = scales::label_wrap(10)) +
    scale_y_continuous(labels = function(x) x + baseline) +
    labs(x = NULL, y = y_label, tag = tag) +
    panel_theme + guides(fill = guide_legend(nrow = 1))
}
figure <- region_panel("crop", "Crop commodity\nprice index (BAU = 100)", 100, "a") /
  region_panel("livestock", "Livestock commodity\nprice index (BAU = 100)", 100, "b") /
  region_panel("intake", "Food intake change\n(kcal per capita per day)", 0, "c", TRUE) +
  plot_layout(guides = "collect") & theme(legend.position = "bottom")
save_supp_figure(figure, "figure_s5", 15, 11)
