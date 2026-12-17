#!/usr/bin/env Rscript
# Supplementary Figure S7: electricity prices of AIM-Hub, world, 2020-2100, seven scenarios.
#   a: secondary energy, electricity (Prc_Sec_Ene_Ele_MWh, USD per MWh).
#   b: final energy, residential electricity (Prc_Fin_Ene_Res_Ele, as reported by AIM-Hub).
# AIM-Hub runs are those with protection for the protected scenarios.
#   DATA_VERSION=261215 Rscript prog/supplementary/figure_s7.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "supp_common.R"))
variables <- c(Prc_Sec_Ene_Ele_MWh = "Electricity, secondary energy\n(USD/MWh)",
               Prc_Fin_Ene_Res_Ele = "Electricity, residential final energy")
prices <- read_gdx_filtered(hub_file, "IAMC_Template", list(unname(hub_names[main_keys]), "World", names(variables),
                                                            as.character(seq(2020, 2100, 10))),
                            c("scenario", "region", "variable", "year")) %>%
  transmute(key = names(hub_names)[match(scenario, hub_names)], variable, year = as.integer(year), value) %>%
  filter(value > 0)
write_csv(prices, file.path(supp_data_dir, "figure_s7.csv"))
figure <- ggplot(prices %>% mutate(panel = factor(unname(variables[variable]), levels = unname(variables)),
                                   scenario = factor(unname(scenario_labels[key]), levels = unname(scenario_labels))),
                 aes(year, value, colour = scenario, linetype = scenario)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~panel, nrow = 1, scales = "free_y") +
  scale_colour_manual(values = setNames(scenario_line_colours, unname(scenario_labels[names(scenario_line_colours)])), name = NULL) +
  scale_linetype_manual(values = setNames(scenario_line_types, unname(scenario_labels[names(scenario_line_types)])), name = NULL) +
  scale_x_continuous(breaks = c(2020, 2060, 2100)) +
  labs(x = NULL, y = NULL) +
  panel_theme + theme(legend.key.width = unit(10, "mm")) + guides(colour = guide_legend(nrow = 2))
save_supp_figure(figure, "figure_s7", 11, 5.8)
