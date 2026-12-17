#!/usr/bin/env Rscript
# Supplementary Figure S8: 2 x 2 decomposition of further indicators, world, 2100, change from BAU (%), as in Figure 4a.
#   mitigation = MITI - BAU, protection = PROT - BAU, interaction = MITI_PROT - MITI - PROT + BAU; diamonds: MITI_PROT - BAU.
#   a: land and crop supply: food cropland excluding fallow and pasture (AIM-PLUM World), crop harvested area, crop
#      production and crop yield (production divided by harvested area; AgMIP aggregates of AIM-ALPHA).
#   b: consumer price of each commodity (AgMIP CONS value in USD divided by CONS in dry matter).
#   c: consumption of each commodity (AgMIP CONS, dry matter).
#   DATA_VERSION=261215 Rscript prog/supplementary/figure_s8.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "supp_common.R"))
keys <- c("BAU", "PROT", "MITI", "MITI_PROT")
item_labels <- c(wht = "Wheat", RIC = "Rice", CGR = "Coarse grains", OSD = "Oilseeds", SGC = "Sugar crops",
                 VFN = "Vegetables, fruits\nand nuts", ocr = "Other crops", RUM = "Ruminant meat",
                 NRM = "Non-ruminant meat", DRY = "Dairy")
cache <- file.path(supp_data_dir, "figure_s8_inputs.csv")
if (!file.exists(cache)) {
  agmip <- bind_rows(read_agmip("AGMIP_agg", keys, "World", c("AREA", "PROD"), "CRP", c("1000 ha", "1000 t DM")),
                     read_agmip("AGMIP_agg", keys, "World", "CONS", names(item_labels), c("1000 t DM", "USD"))) %>%
    filter(value != 0)
  plum <- read_plum(keys, "WLD", c("Lan_Cov_Cro_Non_Ene_Cro", "Lan_Cov_Pst"), 2100) %>%
    transmute(scenario, region = "World", variable, item = "land", unit = "Mha", year = "2100", value)
  bind_rows(agmip %>% mutate(year = as.character(year)), plum) %>% write_csv(cache)
}
inputs <- read_csv(cache, show_col_types = FALSE)
supply <- inputs %>%
  filter(variable %in% c("AREA", "PROD") | item == "land") %>%
  transmute(scenario, indicator = recode(variable, AREA = "Crop harvested area", PROD = "Crop production",
                                         Lan_Cov_Cro_Non_Ene_Cro = "Food cropland", Lan_Cov_Pst = "Pasture"), value) %>%
  pivot_wider(names_from = indicator, values_from = value) %>%
  mutate(`Crop yield` = `Crop production` / `Crop harvested area`) %>%
  pivot_longer(-scenario, names_to = "indicator", values_to = "value") %>%
  mutate(panel = "supply")
consumption <- inputs %>% filter(variable == "CONS") %>%
  select(scenario, item, unit, value) %>%
  pivot_wider(names_from = unit, values_from = value) %>%
  transmute(scenario, indicator = unname(item_labels[item]), price = USD / `1000 t DM`, quantity = `1000 t DM`) %>%
  pivot_longer(c(price, quantity), names_to = "panel", values_to = "value")
decomposition <- bind_rows(supply, consumption) %>%
  pivot_wider(names_from = scenario, values_from = value) %>%
  mutate(Mitigation = 100 * (MITI - BAU) / BAU, Protection = 100 * (PROT - BAU) / BAU,
         Interaction = 100 * (MITI_PROT - MITI - PROT + BAU) / BAU, total = 100 * (MITI_PROT - BAU) / BAU)
stopifnot(all(is.finite(decomposition$total)))
write_csv(decomposition, file.path(supp_data_dir, "figure_s8.csv"))
effect_colours <- c(Mitigation = "#F28E2B", Protection = "#59A14F", Interaction = "#4E79A7")
order_of <- list(supply = c("Food cropland", "Pasture", "Crop harvested area", "Crop production", "Crop yield"),
                 price = unname(item_labels), quantity = unname(item_labels))
decomposition_panel <- function(key, y_label, tag) {
  d <- filter(decomposition, panel == key) %>% mutate(indicator = factor(indicator, levels = order_of[[key]]))
  ggplot(d %>% pivot_longer(names(effect_colours), names_to = "effect", values_to = "change") %>%
           mutate(effect = factor(effect, levels = rev(names(effect_colours)))),
         aes(indicator, change, fill = effect)) +
    geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.3) +
    geom_col(width = 0.6) +
    geom_point(data = d, aes(indicator, total), inherit.aes = FALSE, shape = 18, size = 3.5) +
    scale_fill_manual(values = effect_colours, breaks = names(effect_colours), name = NULL) +
    scale_x_discrete(labels = scales::label_wrap(11)) +
    labs(x = NULL, y = y_label, tag = tag) +
    panel_theme + theme(axis.text.x = element_text(size = 10.5))
}
figure <- (decomposition_panel("supply", "Change from BAU (%)", "a") /
             decomposition_panel("price", "Consumer price,\nchange from BAU (%)", "b") /
             decomposition_panel("quantity", "Consumption,\nchange from BAU (%)", "c")) +
  plot_layout(guides = "collect") & theme(legend.position = "bottom")
save_supp_figure(figure, "figure_s8", 12, 13)
print(as.data.frame(decomposition %>% select(panel, indicator, Mitigation, Protection, Interaction, total)), digits = 3)
