#!/usr/bin/env Rscript
# Time series of the carbon price, land-based CDR deployment, land-use change emissions and CDR removals by scenario.
# Scenarios are split into two groups so that each panel has at most six lines:
#   land CDR options (BAU, MITI, no afforestation, no bioenergy, neither, low land CDR), each with and without protection,
#   food policies under MITI_PROT.
# AIM-Hub variables (carbon price, BECCS removal, energy-crop primary energy) do not depend on the protection switch,
# so only the protected runs are drawn for them.
# Inputs are the subsets extracted from PLUM/Mergedcomparison.gdx (IAMCTemp) and Hub/global_17_IAMC.gdx (IAMC_Template).
#   DATA_VERSION=261211 Rscript prog/CDR_lines.R
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
})

script_path <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))
project_dir <- dirname(dirname(script_path))
data_version <- Sys.getenv("DATA_VERSION", "261211")
data_dir <- file.path(project_dir, "data", data_version)
output_root <- file.path(project_dir, "output", paste0("publication_figures_", data_version))
figure_dir <- file.path(output_root, "cdr_lines")
source_dir <- file.path(output_root, "source_data")
dir.create(figure_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(source_dir, showWarnings = FALSE, recursive = TRUE)
theme_set(theme_classic(base_size = 10))

# Scenario table: key, group, protection, PLUM scenario and AIM-Hub scenario.
suffix <- "_LandInt_global2"
scenarios <- tribble(
  ~key,             ~group,          ~protection, ~plum,                                        ~hub,
  "BAU",            "cdr",           "No",        "SSP2_BaU_NoCC",                              "SSP2_BaU_NoCC",
  "BAU",            "cdr",           "Yes",       "SSP2_protect_BaU_NoCC",                      "SSP2_protect_BaU_NoCC",
  "MITI",           "cdr",           "No",        "SSP2_600C_2020NDC_NoCC",                     "SSP2_600C_2020NDC_NoCC",
  "MITI",           "cdr",           "Yes",       "SSP2_protect_600C_2020NDC_NoCC",             "SSP2_protect_600C_2020NDC_NoCC",
  "NoAff",          "cdr",           "No",        "SSP2NoAff_600C_2020NDC_NoCC",                "SSP2_600C_2020NDC_NoAff",
  "NoAff",          "cdr",           "Yes",       "SSP2NoAff_protect_600C_2020NDC_NoCC",        "SSP2_protect_600C_2020NDC_NoAff",
  "NoBio",          "cdr",           "No",        "SSP2NoBio_600C_2020NDC_NoCC",                "SSP2_600C_2020NDC_NoBio",
  "NoBio",          "cdr",           "Yes",       "SSP2NoBio_protect_600C_2020NDC_NoCC",        "SSP2_protect_600C_2020NDC_NoBio",
  "NoAffNoBio",     "cdr",           "No",        "SSP2NoAffNoBio_600C_2020NDC_NoCC",           "SSP2_600C_2020NDC_NoAffNoBio",
  "NoAffNoBio",     "cdr",           "Yes",       "SSP2NoAffNoBio_protect_600C_2020NDC_NoCC",   "SSP2_protect_600C_2020NDC_NoAffNoBio",
  "LowCDR",         "cdr",           "No",        "SSP2LowAffLowBio_600C_2020NDC_NoCC",         "SSP2_600C_2020NDC_LowAffLowBio",
  "LowCDR",         "cdr",           "Yes",       "SSP2LowAffLowBio_protect_600C_2020NDC_NoCC", "SSP2_protect_600C_2020NDC_LowAffLowBio",
  "MITI_PROT",      "food",          "Yes",       "SSP2_protect_600C_2020NDC_NoCC",             "SSP2_protect_600C_2020NDC_NoCC",
  "FOODDS",         "food",          "Yes",       "SSP2_FOODDS_protect_600C_2020NDC_NoCC",      "SSP2_protect_600C_2020NDC_DEMFWR",
  "FOODSS",         "food",          "Yes",       "SSP2_FOODSS_protect_600C_2020NDC_NoCC",      "SSP2_protect_600C_2020NDC_PROD",
  "FOODPOL",        "food",          "Yes",       "SSP2_FOODPOL_protect_600C_2020NDC_NoCC",     "SSP2_protect_600C_2020NDC_DEMPROD",
  "LowCDR_FOODPOL", "food",          "Yes",       "SSP2LowCDR_FOODPOL_protect_600C_2020NDC_NoCC", "SSP2_protect_600C_2020NDC_LowCDRDEMPROD"
) %>%
  mutate(plum = paste0(plum, suffix), hub = paste0(hub, suffix))

labels <- c(
  BAU = "BAU", MITI = "Mitigation", NoAff = "No afforestation", NoBio = "No bioenergy",
  NoAffNoBio = "No afforestation, no bioenergy", LowCDR = "Low land CDR",
  MITI_PROT = "MITI_PROT", FOODDS = "MITI_PROT + diet & waste", FOODSS = "MITI_PROT + productivity & trade",
  FOODPOL = "MITI_PROT + all food policies", LowCDR_FOODPOL = "MITI_PROT + all food policies + low land CDR"
)
# Okabe-Ito colours in a fixed order per group; BAU is grey.
colours <- c(
  BAU = "#6E6E6E", MITI = "#0072B2", NoAff = "#E69F00", NoBio = "#009E73", NoAffNoBio = "#CC79A7", LowCDR = "#56B4E9",
  MITI_PROT = "#D55E00", FOODDS = "#009E73", FOODSS = "#E69F00", FOODPOL = "#CC79A7", LowCDR_FOODPOL = "#882255"
)
group_titles <- c(cdr = "Land CDR options", food = "Food policies under MITI_PROT")
region_labels <- c(
  World = "World", R10AFRICA = "Africa", `R10CHINA+` = "China+", R10EUROPE = "Europe", `R10INDIA+` = "India+",
  R10LATIN_AM = "Latin America", R10MIDDLE_EAST = "Middle East", R10NORTH_AM = "North America",
  R10PAC_OECD = "Pacific OECD", R10REF_ECON = "Reforming economies", R10REST_ASIA = "Rest of Asia"
)

plum <- readRDS(file.path(data_dir, "PLUM", "IAMCTemp_cdr_subset.rds"))
hub <- readRDS(file.path(data_dir, "Hub", "global_17_IAMC_cdr_subset.rds"))

# Indicators: source, variable, sign (removals are reported as negative emissions in PLUM) and axis label.
indicators <- tribble(
  ~name,                    ~source, ~variable,                                 ~sign, ~ylab,
  "bioenergy_crop_area",    "plum",  "Lan_Cov_Cro_Ene_Cro",                     1,     "Bioenergy crop area (million ha)",
  "afforestation_area",     "plum",  "Lan_Cov_Frs_Aff",                         1,     "Afforested area (million ha)",
  "land_use_change_emissions", "plum", "Emi_CO2_Lan_Use_Flo_Pos_Emi_Lan_Use_Cha", 1,  "CO2 emissions from land-use change (Mt CO2/yr)",
  "afforestation_removal",  "plum",  "Emi_CO2_Lan_Use_Flo_Neg_Seq_Aff",         -1,    "CO2 removal by afforestation (Mt CO2/yr)",
  "beccs_removal",          "hub",   "Car_Seq_CCS_Bio",                         1,     "CO2 removal by BECCS (Mt CO2/yr)",
  "energy_crop_primary_energy", "hub", "Prm_Ene_Bio_Ene_Cro",                   1,     "Primary energy from energy crops (EJ/yr)"
)

series <- function(source, variable, sign) {
  if (source == "plum") {
    d <- plum %>% filter(var == variable) %>% inner_join(scenarios, by = c("sce" = "plum"), relationship = "many-to-many")
  } else {
    d <- hub %>% filter(var == variable) %>% inner_join(scenarios %>% filter(protection == "Yes"), by = c("sce" = "hub"),
                                                        relationship = "many-to-many")
  }
  # A scenario without the item has no rows (zeros are not written), so missing scenario-region-year values are zero.
  combos <- if (source == "plum") scenarios else scenarios %>% filter(protection == "Yes")
  d %>%
    transmute(key, group, protection, region = reg, year = as.integer(year), value = sign * v) %>%
    filter(year >= 2015, region %in% names(region_labels)) %>%
    right_join(combos %>% select(key, group, protection) %>%
                 crossing(region = names(region_labels), year = sort(unique(as.integer(d$year[d$year >= 2015])))),
               by = c("key", "group", "protection", "region", "year")) %>%
    mutate(value = replace_na(value, 0))
}

save_plot <- function(plot, name, width, height) {
  for (extension in c("png", "pdf")) {
    arguments <- list(filename = file.path(figure_dir, paste0(name, ".", extension)), plot = plot,
                      width = width, height = height, units = "in", bg = "white")
    if (extension == "pdf") arguments$device <- cairo_pdf
    if (extension == "png") arguments$dpi <- 220
    do.call(ggplot2::ggsave, arguments)
  }
}

line_plot <- function(data, group_name, ylab, title) {
  keys <- unique(scenarios$key[scenarios$group == group_name])
  # Colours and labels are tied to the scenario through the factor levels, not through their order.
  data <- data %>% filter(group == group_name) %>%
    mutate(scenario = factor(unname(labels[key]), levels = unname(labels[keys])),
           region = factor(region_labels[region], levels = unname(region_labels)))
  ggplot(data, aes(year, value, colour = scenario, linetype = protection,
                   group = interaction(scenario, protection))) +
    geom_hline(yintercept = 0, colour = "grey75", linewidth = .3) +
    geom_line(linewidth = .6) +
    scale_colour_manual(values = setNames(unname(colours[keys]), unname(labels[keys])), name = NULL) +
    scale_linetype_manual(values = c(Yes = "solid", No = "22"), name = "Protected-area expansion",
                          drop = TRUE) +
    scale_x_continuous(breaks = c(2020, 2050, 2080)) +
    labs(x = NULL, y = ylab, title = title) +
    theme(strip.background = element_blank(), strip.text = element_text(face = "bold"),
          legend.position = "bottom", legend.box = "vertical",
          panel.grid.major.y = element_line(colour = "grey92", linewidth = .3)) +
    guides(colour = guide_legend(ncol = 2, order = 1), linetype = guide_legend(order = 2))
}

all_series <- list()

# Carbon price: the same in every region, so the world only, both groups side by side.
price <- series("hub", "Prc_Car", 1) %>% filter(region == "World")
all_series[["carbon_price"]] <- price %>% mutate(indicator = "carbon_price")
price_plots <- lapply(names(group_titles), function(g) {
  line_plot(price, g, "Carbon price (USD/t CO2)", group_titles[[g]]) + guides(linetype = "none")
})
save_plot(patchwork::wrap_plots(price_plots, nrow = 1), "carbon_price_world", 11, 5)

# Other indicators: world and the ten regions as small multiples, one figure per group.
for (i in seq_len(nrow(indicators))) {
  ind <- indicators[i, ]
  data <- series(ind$source, ind$variable, ind$sign)
  all_series[[ind$name]] <- data %>% mutate(indicator = ind$name)
  for (g in names(group_titles)) {
    plot <- line_plot(data, g, ind$ylab, group_titles[[g]]) +
      facet_wrap(vars(region), ncol = 4, scales = "free_y")
    if (g == "food" || ind$source == "hub") plot <- plot + guides(linetype = "none")
    save_plot(plot, paste0(ind$name, "_", g), 10, 8)
  }
}

# Cumulative land-use change emissions since 2020, integrated over the reported years by the trapezoidal rule.
luc_cumulative <- all_series[["land_use_change_emissions"]] %>%
  filter(year >= 2020) %>%
  arrange(year) %>%
  group_by(key, group, protection, region) %>%
  mutate(value = cumsum(c(0, (head(value, -1) + tail(value, -1)) / 2 * diff(year))) / 1000) %>%
  ungroup() %>%
  mutate(indicator = "land_use_change_emissions_cumulative")
all_series[["land_use_change_emissions_cumulative"]] <- luc_cumulative
for (g in names(group_titles)) {
  plot <- line_plot(luc_cumulative, g, "Cumulative CO2 emissions from land-use change since 2020 (Gt CO2)",
                    group_titles[[g]]) +
    facet_wrap(vars(region), ncol = 4, scales = "free_y")
  if (g == "food") plot <- plot + guides(linetype = "none")
  save_plot(plot, paste0("land_use_change_emissions_cumulative_", g), 10, 8)
}

# Cumulative world totals 2020-2100 as stacked bars: land-use change emissions (positive), removals by afforestation
# and BECCS (negative), and their sum as a point. The same trapezoidal rule as above is used for every component.
cumulative_2100 <- function(data) {
  data %>%
    filter(region == "World", year >= 2020) %>%
    arrange(year) %>%
    group_by(key, group, protection) %>%
    summarise(value = sum((head(value, -1) + tail(value, -1)) / 2 * diff(year)) / 1000, .groups = "drop")
}
components <- c(luc = "Land-use change emissions", afforestation = "Afforestation removal", beccs = "BECCS removal")
component_colours <- setNames(c("#7F7F7F", "#009E73", "#D55E00"), components)
budget <- bind_rows(
  cumulative_2100(all_series[["land_use_change_emissions"]]) %>% mutate(component = components[["luc"]]),
  cumulative_2100(all_series[["afforestation_removal"]]) %>% mutate(component = components[["afforestation"]], value = -value),
  # AIM-Hub removals do not depend on the protection switch, so the protected value is used for both runs.
  cumulative_2100(all_series[["beccs_removal"]]) %>% select(-protection) %>%
    inner_join(scenarios %>% distinct(key, group, protection), by = c("key", "group"), relationship = "many-to-many") %>%
    mutate(component = components[["beccs"]], value = -value)
) %>%
  mutate(panel = case_when(group == "food" ~ "Food policies under MITI_PROT",
                           protection == "Yes" ~ "Land CDR options, with protection",
                           TRUE ~ "Land CDR options, without protection"))
budget_order <- c("BAU", "MITI", "NoAff", "NoBio", "NoAffNoBio", "LowCDR", "MITI_PROT", "FOODDS", "FOODSS", "FOODPOL", "LowCDR_FOODPOL")
short_labels <- c(BAU = "BAU", MITI = "Mitigation", NoAff = "No afforestation", NoBio = "No bioenergy",
                  NoAffNoBio = "No afforestation,\nno bioenergy", LowCDR = "Low land CDR", MITI_PROT = "MITI_PROT",
                  FOODDS = "+ diet & waste", FOODSS = "+ productivity\n& trade", FOODPOL = "+ all food\npolicies",
                  LowCDR_FOODPOL = "+ all food policies\n+ low land CDR")
budget <- budget %>%
  mutate(bar = factor(short_labels[key], levels = unname(short_labels[budget_order])),
         component = factor(component, levels = unname(components)),
         panel = factor(panel, levels = c("Land CDR options, without protection", "Land CDR options, with protection",
                                          "Food policies under MITI_PROT")))
budget_net <- budget %>% group_by(panel, bar, key, protection) %>% summarise(value = sum(value), .groups = "drop")
p_budget <- ggplot(budget, aes(bar, value)) +
  geom_col(aes(fill = component), width = .7, colour = "white", linewidth = .3) +
  geom_hline(yintercept = 0, colour = "grey35", linewidth = .3) +
  geom_point(data = budget_net, aes(shape = "Net"), size = 2.4, colour = "black") +
  facet_grid(. ~ panel, scales = "free_x", space = "free_x") +
  scale_fill_manual(values = component_colours, name = NULL) +
  scale_shape_manual(values = c(Net = 18), name = NULL) +
  labs(x = NULL, y = "Cumulative CO2, 2020-2100 (Gt CO2)") +
  theme(strip.background = element_blank(), strip.text = element_text(face = "bold"),
        axis.text.x = element_text(angle = 40, hjust = 1, size = 8), legend.position = "bottom",
        panel.grid.major.y = element_line(colour = "grey92", linewidth = .3))
save_plot(p_budget, "cumulative_land_co2_world", 11, 5.6)
write_csv(budget %>% select(panel, key, protection, component, value) %>%
            bind_rows(budget_net %>% select(panel, key, protection, value) %>% mutate(component = "Net")),
          file.path(source_dir, "cumulative_land_co2_world.csv"))

# Contribution of protected-area expansion: the run with protection minus the run without, for the land CDR options.
# The food policies are run only with protection, so they have no pair. The BECCS removal of AIM-Hub is the same in
# both runs, so its contribution is zero by construction.
protection_effect <- budget %>%
  filter(group == "cdr") %>%
  select(key, protection, component, value) %>%
  pivot_wider(names_from = protection, values_from = value) %>%
  transmute(key, component, value = Yes - No,
            bar = factor(short_labels[key], levels = unname(short_labels[budget_order])))
protection_net <- protection_effect %>% group_by(key, bar) %>% summarise(value = sum(value), .groups = "drop")
p_protection <- ggplot(protection_effect, aes(bar, value)) +
  geom_col(aes(fill = component), width = .7, colour = "white", linewidth = .3) +
  geom_hline(yintercept = 0, colour = "grey35", linewidth = .3) +
  geom_point(data = protection_net, aes(shape = "Net"), size = 2.4, colour = "black") +
  scale_fill_manual(values = component_colours, name = NULL, drop = FALSE) +
  scale_shape_manual(values = c(Net = 18), name = NULL) +
  labs(x = NULL, y = "Change by protected-area expansion,\ncumulative 2020-2100 (Gt CO2)",
       title = "Protection minus no protection") +
  theme(axis.text.x = element_text(angle = 40, hjust = 1, size = 8), legend.position = "bottom",
        panel.grid.major.y = element_line(colour = "grey92", linewidth = .3))
save_plot(p_protection, "cumulative_land_co2_protection_effect_world", 6.5, 5)
write_csv(protection_effect %>% select(key, component, value) %>%
            bind_rows(protection_net %>% select(key, value) %>% mutate(component = "Net")),
          file.path(source_dir, "cumulative_land_co2_protection_effect_world.csv"))

write_csv(bind_rows(all_series) %>% select(indicator, group, key, protection, region, year, value),
          file.path(source_dir, "cdr_lines.csv"))
message("done")
