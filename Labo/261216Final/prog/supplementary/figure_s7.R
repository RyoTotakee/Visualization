#!/usr/bin/env Rscript
# Supplementary Figure S7: AIM-Hub drivers and CO2 balance, world, 2020-2100, BAU, MITI_PROT and MITI_PROT with food
# policies, low land CDR and both.
#   a: carbon price (AIM-Hub Prc_Car, USD per t CO2), given to AIM-ALPHA and AIM-PLUM.
#   b: energy-crop production (AIM-Hub Agr_Pro_Cro_Ene_Cro, Gt dry matter per year), the bioenergy production given to
#      AIM-ALPHA (Agr_Pro_Cro_Ene in tool/Hub2ALPHA.gms).
#   c: total CO2 removal: planted forest of AIM-PLUM (- Emi_CO2_Lan_Use_Flo_Neg_Seq_Aff) plus BECCS, DACCS, enhanced
#      weathering, biochar and soil carbon of AIM-Hub (as in Figure 6c).
#   d: net CO2 emissions of AIM-Hub (Emi_CO2: energy and industrial processes including BECCS, AFOLU, and other capture
#      and removal), the emissions on which AIM-Hub places its yearly global cap.
# AIM-Hub runs are those with protection for the protected scenarios. AIM-PLUM reports no planted-forest removal in
# 2020; it is set to 0 there.
#   DATA_VERSION=261215 Rscript prog/supplementary/figure_s7.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "supp_common.R"))
years <- seq(2020, 2100, 10)
hub_variables <- c("Prc_Car", "Agr_Pro_Cro_Ene_Cro", "Car_Rem_Bio_wit_CCS", "Car_Rem_Dir_Air_Cap_wit_CCS", "Car_Rem_Enh_Wea", "Car_Rem_Bio",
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
write_csv(series, file.path(supp_data_dir, "figure_s7.csv"))
panels <- c(Prc_Car = "Carbon price\n(USD/t CO2)", Agr_Pro_Cro_Ene_Cro = "Energy-crop production\n(Gt dry matter/yr)",
            Total_removal = "Total CO2 removal\n(Gt CO2/yr)", Emi_CO2 = "Net CO2 emissions\n(Gt CO2/yr)")
stopifnot(any(series$value[series$variable == "Agr_Pro_Cro_Ene_Cro"] > 0))
plot_data <- series %>%
  filter(variable %in% names(panels), key %in% line_keys) %>%
  mutate(panel = factor(unname(panels[variable]), levels = unname(panels)),
         scenario = factor(unname(line_labels[key]), levels = unname(line_labels)))
figure <- ggplot(plot_data, aes(year, value, colour = scenario)) +
  geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.3) +
  geom_line(linewidth = 0.9) +
  facet_wrap(~panel, nrow = 1, scales = "free_y") +
  scale_colour_manual(values = line_colours, name = NULL) +
  scale_x_continuous(breaks = c(2020, 2060, 2100)) +
  labs(x = NULL, y = NULL) +
  panel_theme + guides(colour = guide_legend(nrow = 2))
save_supp_figure(figure, "figure_s7", 15, 5)
