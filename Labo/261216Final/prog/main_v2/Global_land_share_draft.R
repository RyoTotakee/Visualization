#!/usr/bin/env Rscript
# Draft: world land use by class in 2100 for the seven scenarios of Figure 6 (AIM-PLUM World, WLD), stacked as shares
# of total land. Classes and colours as in Figure 1b: food cropland (excluding fallow), fallow cropland, bioenergy
# cropland, pasture, planted forest, natural forest (forest excluding planted forest), other natural land, built-up area.
# Output: output/publication_figures_<ver>/main_v2/draft_global_land_share
#   DATA_VERSION=261215 Rscript prog/main_v2/Global_land_share_draft.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "..", "supplementary", "supp_common.R"))
out_dir <- file.path(dirname(main_output_dir), "main_v2")
variables <- c("Lan_Cov", "Lan_Cov_Cro", "Lan_Cov_Cro_Non_Ene_Cro", "Lan_Cov_Cro_Ene_Cro_2nd_gen", "Lan_Cov_Pst", "Lan_Cov_Frs",
               "Lan_Cov_Frs_Aff_and_Ref", "Lan_Cov_Oth_Nat_Lan", "Lan_Cov_Bui_Are")
classes <- c("Food cropland", "Fallow cropland", "Bioenergy cropland", "Pasture", "Planted forest", "Natural forest",
             "Other natural land", "Built-up area")
class_colours <- c(`Food cropland` = "#D8A300", `Fallow cropland` = "#F0D77A", `Bioenergy cropland` = "#D55E00", Pasture = "#80B1D3",
                   `Planted forest` = "#1B9E77", `Natural forest` = "#00441B", `Other natural land` = "#A1D076", `Built-up area` = "#666666")
land <- read_plum(main_keys, "WLD", variables, 2100) %>%
  pivot_wider(names_from = variable, values_from = value) %>%
  mutate(across(all_of(variables), ~ coalesce(.x, 0))) %>%
  transmute(key = scenario, total = Lan_Cov,
            `Food cropland` = Lan_Cov_Cro_Non_Ene_Cro,
            `Fallow cropland` = Lan_Cov_Cro - Lan_Cov_Cro_Non_Ene_Cro - Lan_Cov_Cro_Ene_Cro_2nd_gen,
            `Bioenergy cropland` = Lan_Cov_Cro_Ene_Cro_2nd_gen, Pasture = Lan_Cov_Pst,
            `Planted forest` = Lan_Cov_Frs_Aff_and_Ref, `Natural forest` = Lan_Cov_Frs - Lan_Cov_Frs_Aff_and_Ref,
            `Other natural land` = Lan_Cov_Oth_Nat_Lan, `Built-up area` = Lan_Cov_Bui_Are)
check <- land %>% mutate(sum_classes = rowSums(across(all_of(classes))), gap = sum_classes - total)
print(as.data.frame(check %>% select(key, total, sum_classes, gap)), digits = 6)
shares <- land %>% pivot_longer(all_of(classes), names_to = "class", values_to = "area") %>%
  mutate(share = 100 * area / total, class = factor(class, levels = rev(classes)),
         scenario = factor(unname(scenario_labels[key]), levels = unname(scenario_labels)))
write_csv(shares %>% select(key, class, area, share), file.path(out_dir, "draft_global_land_share_values.csv"))
print(as.data.frame(shares %>% select(key, class, share) %>% pivot_wider(names_from = key, values_from = share)), digits = 3)
figure <- ggplot(shares, aes(scenario, share, fill = class)) +
  geom_col(width = 0.7, colour = "white", linewidth = 0.2) +
  scale_fill_manual(values = class_colours, breaks = classes, name = NULL) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.02))) +
  labs(x = NULL, y = "Share of world land in 2100 (%)") +
  panel_theme + theme(axis.text.x = element_text(angle = 40, hjust = 1, size = 11), legend.position = "right")
ggsave(file.path(out_dir, "draft_global_land_share.png"), figure, width = 9.5, height = 6.5, dpi = 300, bg = "white")
ggsave(file.path(out_dir, "draft_global_land_share.pdf"), figure, width = 9.5, height = 6.5, device = cairo_pdf, bg = "white")

# Change from BAU: increases stacked above zero and decreases below; each bar sums to zero because world land is
# the same in all scenarios.
change <- land %>% pivot_longer(all_of(classes), names_to = "class", values_to = "area") %>%
  group_by(class) %>% mutate(change = area - area[key == "BAU"]) %>% ungroup() %>%
  filter(key != "BAU") %>%
  mutate(class = factor(class, levels = rev(classes)), scenario = factor(unname(scenario_labels[key]), levels = unname(scenario_labels)))
write_csv(change %>% select(key, class, change), file.path(out_dir, "draft_global_land_change_values.csv"))
print(as.data.frame(change %>% group_by(key) %>% summarise(sum = sum(change), gross = sum(pmax(change, 0)))), digits = 4)
figure_change <- ggplot(change, aes(scenario, change, fill = class)) +
  geom_col(width = 0.7, colour = "white", linewidth = 0.2) +
  geom_hline(yintercept = 0, colour = "grey30", linewidth = 0.4) +
  scale_fill_manual(values = class_colours, breaks = classes, name = NULL) +
  labs(x = NULL, y = "Change in world land from BAU in 2100\n(million ha)") +
  panel_theme + theme(axis.text.x = element_text(angle = 40, hjust = 1, size = 11), legend.position = "right")
ggsave(file.path(out_dir, "draft_global_land_change.png"), figure_change, width = 9.5, height = 6.5, dpi = 300, bg = "white")
ggsave(file.path(out_dir, "draft_global_land_change.pdf"), figure_change, width = 9.5, height = 6.5, device = cairo_pdf, bg = "white")

# Change from 2020 (2100 minus 2020 of the same scenario), all seven scenarios.
land_years <- read_plum(main_keys, "WLD", variables, c(2020, 2100)) %>%
  pivot_wider(names_from = variable, values_from = value) %>%
  mutate(across(all_of(variables), ~ coalesce(.x, 0))) %>%
  transmute(key = scenario, year,
            `Food cropland` = Lan_Cov_Cro_Non_Ene_Cro,
            `Fallow cropland` = Lan_Cov_Cro - Lan_Cov_Cro_Non_Ene_Cro - Lan_Cov_Cro_Ene_Cro_2nd_gen,
            `Bioenergy cropland` = Lan_Cov_Cro_Ene_Cro_2nd_gen, Pasture = Lan_Cov_Pst,
            `Planted forest` = Lan_Cov_Frs_Aff_and_Ref, `Natural forest` = Lan_Cov_Frs - Lan_Cov_Frs_Aff_and_Ref,
            `Other natural land` = Lan_Cov_Oth_Nat_Lan, `Built-up area` = Lan_Cov_Bui_Are) %>%
  pivot_longer(all_of(classes), names_to = "class", values_to = "area")
change_2020 <- land_years %>% pivot_wider(names_from = year, values_from = area) %>%
  transmute(key, class = factor(class, levels = rev(classes)), change = `2100` - `2020`,
            scenario = factor(unname(scenario_labels[key]), levels = unname(scenario_labels)))
write_csv(change_2020 %>% select(key, class, change), file.path(out_dir, "draft_global_land_change_2020_values.csv"))
print(as.data.frame(land_years %>% filter(year == 2020) %>% select(key, class, area) %>% pivot_wider(names_from = key, values_from = area)), digits = 6)
print(as.data.frame(change_2020 %>% group_by(key) %>% summarise(sum = sum(change), gross = sum(pmax(change, 0)))), digits = 4)
figure_2020 <- ggplot(change_2020, aes(scenario, change, fill = class)) +
  geom_col(width = 0.7, colour = "white", linewidth = 0.2) +
  geom_hline(yintercept = 0, colour = "grey30", linewidth = 0.4) +
  scale_fill_manual(values = class_colours, breaks = classes, name = NULL) +
  labs(x = NULL, y = "Change in world land, 2020-2100\n(million ha)") +
  panel_theme + theme(axis.text.x = element_text(angle = 40, hjust = 1, size = 11), legend.position = "right")
ggsave(file.path(out_dir, "draft_global_land_change_2020.png"), figure_2020, width = 9.5, height = 6.5, dpi = 300, bg = "white")
ggsave(file.path(out_dir, "draft_global_land_change_2020.pdf"), figure_2020, width = 9.5, height = 6.5, device = cairo_pdf, bg = "white")
