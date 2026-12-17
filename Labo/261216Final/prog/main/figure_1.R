#!/usr/bin/env Rscript
# Figure 1: land use.
#   a: global land use 2020-2100 in BAU, PROT, MITI and MITI_PROT (AIM-PLUM, world).
#   b: land-use change 2020-2100 of the world and the regions in BAU, MITI and MITI_PROT, in % of the land in 2020.
#   c: land used for protection and land CDR in 2100 by region (MITI_PROT minus BAU), in % of the region's land.
# Definitions (AIM-PLUM IAMC variables):
#   planted forest = Lan_Cov_Frs_Aff_and_Ref (afforestation and reforestation),
#   natural forest = Lan_Cov_Frs - planted forest,
#   a: food cropland incl. fallow = Lan_Cov_Cro - Lan_Cov_Cro_Ene_Cro_2nd_gen; natural land = natural forest + Lan_Cov_Oth_Nat_Lan,
#   b: food cropland = Lan_Cov_Cro_Non_Ene_Cro; fallow cropland = Lan_Cov_Cro - food cropland - bioenergy cropland,
#   c: added protected area = Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra (MITI_PROT) - (BAU).
#   DATA_VERSION=261215 Rscript prog/main/figure_1.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "main_common.R"))
theme_set(theme_classic(base_size = 14))

land_variables <- c("Lan_Cov", "Lan_Cov_Cro", "Lan_Cov_Cro_Non_Ene_Cro", "Lan_Cov_Cro_Ene_Cro_2nd_gen", "Lan_Cov_Pst",
                    "Lan_Cov_Frs", "Lan_Cov_Frs_Aff_and_Ref", "Lan_Cov_Oth_Nat_Lan", "Lan_Cov_Bui_Are",
                    "Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra")

# 1. Mapping and aggregation ------------------------------------------------------------------
# World: AIM-PLUM WLD. Regions: AIM-PLUM basins summed to countries, countries summed to the AIM-ALPHA R10 regions
# (see "Mapping and aggregation" in main_common.R). Panel b uses 2020 and 2100, panel c 2100.
land_cache <- file.path(main_data_dir, "figure_1_plum_land.csv")
if (!file.exists(land_cache)) {
  world <- read_plum(names(scenario_names), "WLD", land_variables, seq(2020, 2100, 10))
  country <- read_plum_by_country(c("BAU", "MITI", "MITI_PROT"), land_variables, c(2020, 2100))
  write_csv(country, file.path(main_data_dir, "figure_1_plum_land_country.csv"))
  regions <- aggregate_to_r10(country) %>% rename(geography = r10)
  bind_rows(world, regions) %>%
    pivot_wider(names_from = variable, values_from = value) %>%
    mutate(across(all_of(land_variables), ~ coalesce(.x, 0))) %>%
    write_csv(land_cache)
}
land <- read_csv(land_cache, show_col_types = FALSE)

# Panel a: global land use ---------------------------------------------------------

global_classes <- c("Food cropland (incl. fallow)", "Bioenergy cropland", "Planted forest", "Pasture", "Natural land")
global_land <- land %>%
  filter(geography == "WLD") %>%
  transmute(scenario, year,
            `Food cropland (incl. fallow)` = Lan_Cov_Cro - Lan_Cov_Cro_Ene_Cro_2nd_gen,
            `Bioenergy cropland` = Lan_Cov_Cro_Ene_Cro_2nd_gen,
            `Planted forest` = Lan_Cov_Frs_Aff_and_Ref,
            Pasture = Lan_Cov_Pst,
            `Natural land` = Lan_Cov_Frs - Lan_Cov_Frs_Aff_and_Ref + Lan_Cov_Oth_Nat_Lan) %>%
  pivot_longer(-c(scenario, year), names_to = "land_class", values_to = "area_mha") %>%
  mutate(land_class = factor(land_class, levels = global_classes),
         scenario = factor(scenario, levels = c("BAU", "PROT", "MITI", "MITI_PROT")))
write_csv(global_land, file.path(main_data_dir, "figure_1a.csv"))
panel_a <- ggplot(global_land, aes(year, area_mha, colour = scenario, linetype = scenario)) +
  geom_line(linewidth = 0.7) +
  facet_wrap(~land_class, nrow = 1, scales = "free_y", labeller = label_wrap_gen(width = 18)) +
  scale_colour_manual(values = c(BAU = "#2B2B2B", PROT = "#2B2B2B", MITI = "#0072B2", MITI_PROT = "#0072B2"), name = NULL) +
  scale_linetype_manual(values = c(BAU = "solid", PROT = "22", MITI = "solid", MITI_PROT = "22"), name = NULL) +
  scale_x_continuous(breaks = c(2020, 2060, 2100)) +
  scale_y_continuous(labels = scales::comma) +
  labs(x = NULL, y = "Area (million ha)") +
  panel_theme + theme(strip.text = element_text(face = "bold", size = 12.5))

# Panel b: regional land-use change 2020-2100 -----------------------------------------

regional_classes <- c("Food cropland", "Fallow cropland", "Bioenergy cropland", "Pasture", "Natural forest",
                      "Planted forest", "Other natural land", "Built-up area")
regional_land <- land %>%
  filter(geography %in% c("WLD", names(r10_labels)), scenario %in% c("BAU", "MITI", "MITI_PROT"), year %in% c(2020, 2100)) %>%
  transmute(scenario, geography, year, total_land = Lan_Cov,
            `Food cropland` = Lan_Cov_Cro_Non_Ene_Cro,
            `Fallow cropland` = Lan_Cov_Cro - Lan_Cov_Cro_Non_Ene_Cro - Lan_Cov_Cro_Ene_Cro_2nd_gen,
            `Bioenergy cropland` = Lan_Cov_Cro_Ene_Cro_2nd_gen,
            Pasture = Lan_Cov_Pst,
            `Natural forest` = Lan_Cov_Frs - Lan_Cov_Frs_Aff_and_Ref,
            `Planted forest` = Lan_Cov_Frs_Aff_and_Ref,
            `Other natural land` = Lan_Cov_Oth_Nat_Lan,
            `Built-up area` = Lan_Cov_Bui_Are) %>%
  pivot_longer(all_of(regional_classes), names_to = "land_class", values_to = "area") %>%
  group_by(scenario, geography, land_class) %>%
  summarise(change_pct_land = 100 * (area[year == 2100] - area[year == 2020]) / total_land[year == 2020], .groups = "drop") %>%
  mutate(scenario = factor(scenario, levels = c("BAU", "MITI", "MITI_PROT")),
         region = factor(unname(c(WLD = "World", r10_labels)[geography]), levels = c("World", unname(r10_labels))),
         # In the stacked bars, earlier factor levels sit further from zero, so planted forest is placed before natural
         # forest to stack it on top; the legend keeps the order of regional_classes.
         land_class = factor(land_class, levels = c("Food cropland", "Fallow cropland", "Bioenergy cropland", "Pasture",
                                                    "Planted forest", "Natural forest", "Other natural land", "Built-up area")))
write_csv(regional_land, file.path(main_data_dir, "figure_1b.csv"))
regional_colours <- c(`Food cropland` = "#D8A300", `Fallow cropland` = "#F0D77A", `Bioenergy cropland` = "#D55E00",
                      Pasture = "#80B1D3", `Natural forest` = "#00441B", `Planted forest` = "#1B9E77",
                      `Other natural land` = "#A1D076", `Built-up area` = "#666666")
panel_b <- ggplot(regional_land, aes(scenario, change_pct_land, fill = land_class)) +
  geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.3) +
  geom_col(width = 0.75) +
  facet_wrap(~region, nrow = 1, labeller = label_wrap_gen(width = 10)) +
  scale_fill_manual(values = regional_colours, breaks = regional_classes, name = NULL) +
  labs(x = NULL, y = "Land-use change 2020–2100\n(% of regional land)") +
  panel_theme + theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 10.5),
                      strip.text = element_text(face = "bold", size = 10), strip.clip = "off") +
  guides(fill = guide_legend(nrow = 2))

# Panel c: land for protection and land CDR by region, MITI_PROT vs BAU ---------------------

policy_land <- land %>%
  filter(geography %in% names(r10_labels), scenario %in% c("BAU", "MITI_PROT"), year == 2100) %>%
  select(scenario, geography, Lan_Cov, Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra, Lan_Cov_Cro_Ene_Cro_2nd_gen, Lan_Cov_Frs_Aff_and_Ref) %>%
  pivot_wider(names_from = scenario, values_from = -c(scenario, geography)) %>%
  transmute(geography,
            `Added protected area` = 100 * (Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra_MITI_PROT - Lan_Cov_Pro_Are_Prm_Sec_Frs_Gra_BAU) / Lan_Cov_BAU,
            `Bioenergy cropland` = 100 * (Lan_Cov_Cro_Ene_Cro_2nd_gen_MITI_PROT - Lan_Cov_Cro_Ene_Cro_2nd_gen_BAU) / Lan_Cov_BAU,
            `Planted forest` = 100 * (Lan_Cov_Frs_Aff_and_Ref_MITI_PROT - Lan_Cov_Frs_Aff_and_Ref_BAU) / Lan_Cov_BAU) %>%
  mutate(total = `Added protected area` + `Bioenergy cropland` + `Planted forest`,
         region = unname(r10_labels[geography]),
         region = factor(region, levels = rev(unname(r10_labels))))
write_csv(policy_land, file.path(main_data_dir, "figure_1c.csv"))
panel_c <- ggplot(policy_land %>%
                    pivot_longer(c(`Added protected area`, `Bioenergy cropland`, `Planted forest`), names_to = "use", values_to = "share") %>%
                    mutate(use = factor(use, levels = c("Planted forest", "Bioenergy cropland", "Added protected area"))),
                  aes(share, region, fill = use)) +
  geom_col(width = 0.7) +
  scale_y_discrete(labels = function(x) sub("Reforming economies", "Reforming\neconomies", x)) +
  scale_fill_manual(values = c(`Added protected area` = "#7B3294", `Bioenergy cropland` = "#D55E00", `Planted forest` = "#1B9E77"),
                    breaks = c("Added protected area", "Bioenergy cropland", "Planted forest"), name = NULL) +
  labs(x = "Land for protection and\nland CDR (% of regional\nland, MITI_PROT vs BAU)", y = NULL) +
  panel_theme + theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.3)) +
  guides(fill = guide_legend(ncol = 1))

figure_1 <- panel_a / ((panel_b | panel_c) + plot_layout(widths = c(3, 0.95))) +
  plot_layout(heights = c(1, 1.7)) + plot_annotation(tag_levels = "a")
save_main_figure(figure_1, "figure_1", 14, 11.2)
print(as.data.frame(policy_land %>% select(region, `Added protected area`, `Bioenergy cropland`, `Planted forest`, total)), digits = 3)
