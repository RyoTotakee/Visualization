#!/usr/bin/env Rscript
# Supplementary Figure S4: carbon price, CO2 removal and CO2 emissions, world, 2020-2100, seven scenarios.
#   a: carbon price (AIM-Hub Prc_Car, USD per t CO2).
#   b: total CO2 removal: planted forest of AIM-PLUM (- Emi_CO2_Lan_Use_Flo_Neg_Seq_Aff) plus BECCS, DACCS, enhanced
#      weathering, biochar and soil carbon of AIM-Hub (as in Figure 6c).
#   c: BECCS (AIM-Hub Car_Rem_Bio_wit_CCS). d: DACCS (Car_Rem_Dir_Air_Cap_wit_CCS).
#   e: planted forest (AIM-PLUM). f: net CO2 emissions (AIM-Hub Emi_CO2).
#   g: CO2 from energy and industrial processes (AIM-Hub Emi_CO2_Ene_and_Ind_Pro). h: AFOLU CO2 (AIM-Hub Emi_CO2_AFO).
# AIM-Hub runs are those with protection for the protected scenarios. AIM-PLUM reports no planted-forest removal in
# 2020; it is set to 0 there.
#   DATA_VERSION=261215 Rscript prog/supplementary/figure_s4.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "supp_common.R"))
years <- seq(2020, 2100, 10)
hub_variables <- c("Prc_Car", "Car_Rem_Bio_wit_CCS", "Car_Rem_Dir_Air_Cap_wit_CCS", "Car_Rem_Enh_Wea", "Car_Rem_Bio",
                   "Car_Rem_Soi_Car_Seq", "Emi_CO2", "Emi_CO2_Ene_and_Ind_Pro", "Emi_CO2_AFO")
hub <- read_gdx_filtered(hub_file, "IAMC_Template", list(unname(hub_names[main_keys]), "World", hub_variables, as.character(years)),
                         c("scenario", "region", "variable", "year")) %>%
  transmute(key = names(hub_names)[match(scenario, hub_names)], variable, year = as.integer(year), value)
forest <- read_gdx_filtered(plum_file, "IAMCTemp", list(unname(scenario_names[main_keys]), "World",
                                                        "Emi_CO2_Lan_Use_Flo_Neg_Seq_Aff", "Mt CO2/yr", as.character(years)),
                            c("scenario", "region", "variable", "unit", "year")) %>%
  transmute(key = names(scenario_names)[match(scenario, scenario_names)], variable = "Planted_forest",
            year = as.integer(year), value = -value)
series <- bind_rows(hub, forest) %>%
  pivot_wider(names_from = variable, values_from = value, values_fill = 0) %>%
  mutate(Total_removal = Planted_forest + Car_Rem_Bio_wit_CCS + Car_Rem_Dir_Air_Cap_wit_CCS + Car_Rem_Enh_Wea +
           Car_Rem_Bio + Car_Rem_Soi_Car_Seq) %>%
  pivot_longer(-c(key, year), names_to = "variable", values_to = "value") %>%
  mutate(value = if_else(variable == "Prc_Car", value, value / 1000))
write_csv(series, file.path(supp_data_dir, "figure_s4.csv"))
panels <- c(Prc_Car = "Carbon price\n(USD/t CO2)", Total_removal = "Total CO2 removal\n(Gt CO2/yr)",
            Car_Rem_Bio_wit_CCS = "BECCS\n(Gt CO2/yr)", Car_Rem_Dir_Air_Cap_wit_CCS = "DACCS\n(Gt CO2/yr)",
            Planted_forest = "Planted forest\n(Gt CO2/yr)", Emi_CO2 = "Net CO2 emissions\n(Gt CO2/yr)",
            Emi_CO2_Ene_and_Ind_Pro = "Energy and industry CO2\n(Gt CO2/yr)", Emi_CO2_AFO = "AFOLU CO2\n(Gt CO2/yr)")
plot_data <- series %>%
  filter(variable %in% names(panels)) %>%
  mutate(panel = factor(unname(panels[variable]), levels = unname(panels)),
         scenario = factor(unname(scenario_labels[key]), levels = unname(scenario_labels)))
figure <- ggplot(plot_data, aes(year, value, colour = scenario, linetype = scenario)) +
  geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.3) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~panel, nrow = 2, scales = "free_y") +
  scale_colour_manual(values = setNames(scenario_line_colours, unname(scenario_labels[names(scenario_line_colours)])), name = NULL) +
  scale_linetype_manual(values = setNames(scenario_line_types, unname(scenario_labels[names(scenario_line_types)])), name = NULL) +
  scale_x_continuous(breaks = c(2020, 2060, 2100)) +
  labs(x = NULL, y = NULL) +
  panel_theme + theme(legend.key.width = unit(10, "mm")) + guides(colour = guide_legend(nrow = 1))
save_supp_figure(figure, "figure_s4", 15, 8.5)
