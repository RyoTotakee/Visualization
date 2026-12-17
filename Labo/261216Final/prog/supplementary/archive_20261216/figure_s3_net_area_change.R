#!/usr/bin/env Rscript
# Supplementary Figure S3: net change of world land by class caused by the added protection, without mitigation
# (PROT - BAU) and with mitigation (MITI_PROT - MITI), 2100, AIM-PLUM World (WLD).
#   a: land classes (food cropland excluding fallow, fallow cropland, bioenergy cropland, pasture, planted forest,
#      natural forest, other natural land, built-up area).
#   b: protected area (primary and secondary forest and grassland under protection).
# The difference of the two bars of a class is the interaction of mitigation and protection.
#   DATA_VERSION=261215 Rscript prog/supplementary/figure_s3.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "supp_common.R"))
variables <- c("Lan_Cov_Cro", "Lan_Cov_Cro_Non_Ene_Cro", "Lan_Cov_Cro_Ene_Cro_2nd_gen", "Lan_Cov_Pst", "Lan_Cov_Frs",
               "Lan_Cov_Frs_Aff_and_Ref", "Lan_Cov_Oth_Nat_Lan", "Lan_Cov_Bui_Are", "Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra")
land <- read_plum(c("BAU", "PROT", "MITI", "MITI_PROT"), "WLD", variables, 2100) %>%
  pivot_wider(names_from = variable, values_from = value) %>%
  mutate(across(all_of(variables), ~ coalesce(.x, 0))) %>%
  transmute(scenario,
            `Food cropland` = Lan_Cov_Cro_Non_Ene_Cro,
            `Fallow cropland` = Lan_Cov_Cro - Lan_Cov_Cro_Non_Ene_Cro - Lan_Cov_Cro_Ene_Cro_2nd_gen,
            `Bioenergy cropland` = Lan_Cov_Cro_Ene_Cro_2nd_gen, Pasture = Lan_Cov_Pst,
            `Planted forest` = Lan_Cov_Frs_Aff_and_Ref, `Natural forest` = Lan_Cov_Frs - Lan_Cov_Frs_Aff_and_Ref,
            `Other natural land` = Lan_Cov_Oth_Nat_Lan, `Built-up area` = Lan_Cov_Bui_Are,
            `Protected area` = Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra) %>%
  pivot_longer(-scenario, names_to = "class", values_to = "area")
contrast_labels <- c(without = "Without mitigation (PROT − BAU)", with = "With mitigation (MITI_PROT − MITI)")
change <- land %>%
  pivot_wider(names_from = scenario, values_from = area) %>%
  transmute(class, without = PROT - BAU, with = MITI_PROT - MITI) %>%
  pivot_longer(c(without, with), names_to = "contrast", values_to = "change") %>%
  mutate(contrast = factor(contrast, levels = c("with", "without")))
write_csv(change, file.path(supp_data_dir, "figure_s3.csv"))
print(as.data.frame(change %>% pivot_wider(names_from = contrast, values_from = change)), digits = 4)
classes <- c("Food cropland", "Fallow cropland", "Bioenergy cropland", "Pasture", "Planted forest", "Natural forest",
             "Other natural land", "Built-up area")
change_panel <- function(d, tag, legend) {
  ggplot(d, aes(change, class, fill = contrast)) +
    geom_vline(xintercept = 0, colour = "grey40", linewidth = 0.3) +
    geom_col(position = position_dodge(width = 0.75), width = 0.7) +
    scale_fill_manual(values = c(without = "#8C8C8C", with = "#4E79A7"), labels = contrast_labels,
                      breaks = names(contrast_labels), name = NULL, guide = if (legend) "legend" else "none") +
    labs(x = "Change in world area in 2100 (million ha)", y = NULL, tag = tag) +
    panel_theme + theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.3),
                        legend.direction = "vertical")
}
panel_a <- change_panel(change %>% filter(class %in% classes) %>% mutate(class = factor(class, levels = rev(classes))), "a", TRUE)
panel_b <- change_panel(change %>% filter(class == "Protected area"), "b", FALSE)
save_supp_figure((panel_a / panel_b) + plot_layout(heights = c(8, 1.4)), "figure_s3", 9, 8.5)
