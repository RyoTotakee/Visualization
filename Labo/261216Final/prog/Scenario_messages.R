#!/usr/bin/env Rscript
# Food-policy and low-CDR scenarios: where spared land goes, how CDR shifts, and what drives food prices.
# Inputs: data/<ver>/ALPHA/all_scenario_World.gdx (iteration 2) and data/<ver>/Hub/GlobalTot_IAMC.gdx (_LandInt_global2).
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
  library(patchwork)
  library(gdxrrw)
  library(ggrepel)
})

script_path <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))
project_dir <- dirname(dirname(script_path))
data_version <- Sys.getenv("DATA_VERSION", "261206")
data_dir <- file.path(project_dir, "data", data_version)
output_root <- file.path(project_dir, "output", paste0("publication_figures_", data_version))
source_dir <- file.path(output_root, "source_data")
dir.create(file.path(output_root, "scenario_messages"), showWarnings = FALSE, recursive = TRUE)
dir.create(source_dir, showWarnings = FALSE, recursive = TRUE)
igdx(path.expand("~/gams39.3_linux_x64_64_sfx"), silent = TRUE)
theme_set(theme_classic(base_size = 11))
options(warn = 1)
save_figure <- function(plot, folder, name, width, height) {
  for (extension in c("png", "pdf")) {
    arguments <- list(filename = file.path(output_root, folder, paste0(name, ".", extension)),
                      plot = plot, width = width, height = height, units = "in", bg = "white")
    if (extension == "pdf") arguments$device <- cairo_pdf
    if (extension == "png") arguments$dpi <- 220
    do.call(ggsave, arguments)
  }
}
integral <- function(year, value) {
  index <- order(year)
  year <- year[index]
  value <- value[index]
  sum(diff(year) * (head(value, -1) + tail(value, -1)) / 2)
}

alpha_scenarios <- c(BAU = "SSP2_BaU", PROT_BAU = "SSP2_protect_BaU",
                     MITI = "SSP2_600C_2020NDC", MITI_PROT = "SSP2_protect_600C_2020NDC",
                     NoAff = "SSP2NoAff_600C_2020NDC", NoAff_PROT = "SSP2NoAff_protect_600C_2020NDC",
                     NoBio = "SSP2NoBio_600C_2020NDC", NoBio_PROT = "SSP2NoBio_protect_600C_2020NDC",
                     NoAffNoBio = "SSP2NoAffNoBio_600C_2020NDC", NoAffNoBio_PROT = "SSP2NoAffNoBio_protect_600C_2020NDC",
                     LowAB = "SSP2LowAffLowBio_600C_2020NDC", LowAB_PROT = "SSP2LowAffLowBio_protect_600C_2020NDC",
                     FOODDS_PROT = "SSP2_FOODDS_protect_600C_2020NDC", FOODSS_PROT = "SSP2_FOODSS_protect_600C_2020NDC",
                     FOODPOL_PROT = "SSP2_FOODPOL_protect_600C_2020NDC",
                     LowAB_FOODPOL_PROT = "SSP2LowCDR_FOODPOL_protect_600C_2020NDC")
hub_scenarios <- c(BAU = "SSP2_BaU_NoCC", PROT_BAU = "SSP2_protect_BaU_NoCC",
                   MITI = "SSP2_600C_2020NDC_NoCC", MITI_PROT = "SSP2_protect_600C_2020NDC_NoCC",
                   NoAff = "SSP2_600C_2020NDC_NoAff", NoAff_PROT = "SSP2_protect_600C_2020NDC_NoAff",
                   NoBio = "SSP2_600C_2020NDC_NoBio", NoBio_PROT = "SSP2_protect_600C_2020NDC_NoBio",
                   NoAffNoBio = "SSP2_600C_2020NDC_NoAffNoBio", NoAffNoBio_PROT = "SSP2_protect_600C_2020NDC_NoAffNoBio",
                   LowAB = "SSP2_600C_2020NDC_LowAffLowBio", LowAB_PROT = "SSP2_protect_600C_2020NDC_LowAffLowBio",
                   FOODDS_PROT = "SSP2_protect_600C_2020NDC_DEMFWR", FOODSS_PROT = "SSP2_protect_600C_2020NDC_PROD",
                   FOODPOL_PROT = "SSP2_protect_600C_2020NDC_DEMPROD",
                   LowAB_FOODPOL_PROT = "SSP2_protect_600C_2020NDC_LowCDRDEMPROD")
alpha_names <- setNames(names(alpha_scenarios), paste0(alpha_scenarios, "_NoCC_LandInt_global2"))
hub_names <- setNames(names(hub_scenarios), paste0(hub_scenarios, "_LandInt_global2"))
labels <- c(BAU = "BAU", MITI = "MITI", MITI_PROT = "MITI_PROT", NoAff = "MITI no planted forest",
            NoBio = "MITI no bioenergy", NoAffNoBio = "MITI no land CDR", LowAB = "MITI low land CDR",
            FOODDS_PROT = "MITI_PROT + diet & waste", FOODSS_PROT = "MITI_PROT + productivity & trade",
            FOODPOL_PROT = "MITI_PROT + all food policies",
            LowAB_FOODPOL_PROT = "MITI_PROT + all food policies + low land CDR")
crops <- c("wht", "crl", "rce", "mze", "vgt", "frt", "pls", "ocr", "sgr", "str", "nut", "stm", "spc")
livestock <- c("cmt", "pmt", "omt", "rmt", "mlk", "egg")

# ALPHA world indicators (cached: reading the world gdx takes about 10 minutes)
alpha_cache <- file.path(source_dir, "scenario_messages_alpha_world.csv")
if (!file.exists(alpha_cache)) {
  alpha_gdx <- file.path(data_dir, "ALPHA", "all_scenario_World.gdx")
  read_alpha <- function(symbol, columns) {
    values <- rgdx.param(alpha_gdx, symbol, squeeze = FALSE)
    names(values) <- c("scenario_name", columns, "year", "value")
    values %>%
      mutate(across(c(scenario_name, all_of(columns), year), as.character)) %>%
      filter(scenario_name %in% names(alpha_names)) %>%
      mutate(scenario = unname(alpha_names[scenario_name]), year = as.integer(year)) %>%
      select(-scenario_name)
  }
  area_total <- function(symbol, columns, variable) {
    read_alpha(symbol, columns) %>% group_by(scenario, year) %>%
      summarise(value = sum(value) / 1000, .groups = "drop") %>% mutate(variable = variable)
  }
  physical_area <- read_alpha("ql_load", c("commodity", "country"))
  production <- read_alpha("qs_load", c("commodity", "country"))
  producer_price <- read_alpha("pp_load", c("commodity", "country"))
  price_index <- function(set, variable) {
    weights <- production %>% filter(scenario == "BAU", commodity %in% set) %>% select(commodity, country, year, quantity = value)
    producer_price %>% filter(commodity %in% set) %>%
      inner_join(weights, by = c("commodity", "country", "year")) %>%
      group_by(scenario, year) %>% summarise(value = sum(quantity * value), .groups = "drop") %>%
      group_by(year) %>% mutate(value = 100 * value / value[scenario == "BAU"]) %>% ungroup() %>%
      mutate(variable = variable)
  }
  alpha_world <- bind_rows(
    area_total("qlCro_load", c("basin", "country"), "Cropland"),
    area_total("qlPas_load", c("basin", "country"), "Pasture"),
    area_total("qlFrs_load", c("basin", "country"), "Forest"),
    area_total("qlAfr_load", c("basin", "country"), "Planted forest"),
    area_total("qlNat_load", c("basin", "country"), "Other natural land"),
    area_total("qlProt_load", c("basin", "country", "land"), "Protected area"),
    physical_area %>% filter(commodity == "ecr") %>% group_by(scenario, year) %>%
      summarise(value = sum(value) / 1000, .groups = "drop") %>% mutate(variable = "Bioenergy cropland"),
    production %>% filter(commodity %in% crops) %>% group_by(scenario, year) %>%
      summarise(value = sum(value) / 1000, .groups = "drop") %>% mutate(variable = "Crop production"),
    production %>% filter(commodity %in% livestock) %>% group_by(scenario, year) %>%
      summarise(value = sum(value) / 1000, .groups = "drop") %>% mutate(variable = "Livestock production"),
    price_index(crops, "Crop price index"),
    price_index(livestock, "Livestock price index"))
  write_csv(alpha_world, alpha_cache)
}
alpha_world <- read_csv(alpha_cache, show_col_types = FALSE)

# Hub world indicators
hub_world <- rgdx.param(file.path(data_dir, "Hub", "GlobalTot_IAMC.gdx"), "IAMC_Template", squeeze = FALSE)
names(hub_world) <- c("scenario_name", "region", "variable", "year", "value")
hub_world <- hub_world %>%
  mutate(across(c(scenario_name, region, variable, year), as.character)) %>%
  filter(region == "World", scenario_name %in% names(hub_names),
         variable %in% c("Car_Seq_CCS_Bio", "Car_Seq_Dir_Air_Cap", "Car_Seq_Enh_Wea", "Car_Seq_Lan_Use_Aff",
                         "Emi_CO2", "Emi_CH4", "Emi_N2O", "Emi_Kyo_Gas", "Prc_Car", "Pol_Cos_Cns_Los_rat")) %>%
  mutate(scenario = unname(hub_names[scenario_name]), year = as.integer(year)) %>%
  select(scenario, variable, year, value)
write_csv(hub_world, file.path(source_dir, "scenario_messages_hub_world.csv"))

# Land categories (Mha); qlFrs excludes planted forest, food cropland = cropland - bioenergy cropland
land <- alpha_world %>%
  filter(variable %in% c("Cropland", "Bioenergy cropland", "Pasture", "Forest", "Planted forest", "Other natural land")) %>%
  pivot_wider(names_from = variable, values_from = value) %>%
  transmute(scenario, year,
            `Food cropland` = Cropland - `Bioenergy cropland`, `Bioenergy cropland`, Pasture,
            `Planted forest`, `Natural forest` = Forest, `Other natural land`) %>%
  pivot_longer(-c(scenario, year), names_to = "category", values_to = "area")
land_levels <- c("Food cropland", "Bioenergy cropland", "Pasture", "Planted forest", "Natural forest", "Other natural land")
land_colours <- c("Food cropland" = "#D8A300", "Bioenergy cropland" = "#D95F02", "Pasture" = "#80B1D3",
                  "Planted forest" = "#1B9E77", "Natural forest" = "#006D2C", "Other natural land" = "#66C2A5")
land_difference <- function(reference, compared, years) {
  land %>% filter(year %in% years, scenario == compared) %>%
    inner_join(land %>% filter(scenario == reference) %>% select(year, category, reference_area = area), by = c("year", "category")) %>%
    mutate(change = area - reference_area,
           category = factor(category, land_levels), label = factor(labels[scenario], labels[compared]))
}
hub_cumulative <- hub_world %>%
  filter(year >= 2020, year <= 2100, variable %in% c("Car_Seq_CCS_Bio", "Car_Seq_Dir_Air_Cap", "Car_Seq_Enh_Wea",
                                                    "Car_Seq_Lan_Use_Aff", "Emi_CO2", "Emi_Kyo_Gas")) %>%
  group_by(scenario, variable) %>% summarise(value = integral(year, value) / 1000, .groups = "drop")
cdr_labels <- c(Car_Seq_CCS_Bio = "BECCS", Car_Seq_Lan_Use_Aff = "Afforestation", Car_Seq_Dir_Air_Cap = "DACCS",
                Car_Seq_Enh_Wea = "Enhanced weathering")
cdr_colours <- c(BECCS = "#D95F02", Afforestation = "#1B9E77", DACCS = "#7570B3", `Enhanced weathering` = "#8C8C8C")
cdr_plot <- function(selected) {
  hub_cumulative %>% filter(scenario %in% selected, variable %in% names(cdr_labels)) %>%
    mutate(type = factor(cdr_labels[variable], cdr_labels), label = factor(labels[scenario], labels[selected])) %>%
    ggplot(aes(label, value, fill = type)) +
    geom_col(width = .65) +
    scale_fill_manual(values = cdr_colours, name = NULL) +
    guides(fill = guide_legend(nrow = 2)) +
    labs(x = NULL, y = expression("Cumulative CDR 2020-2100 (Gt CO"[2] * ")")) +
    theme(legend.position = "bottom", axis.text.x = element_text(angle = 20, hjust = 1))
}
price_lines <- function(selected) {
  alpha_world %>% filter(scenario %in% selected, variable %in% c("Crop price index", "Livestock price index"), year >= 2020) %>%
    mutate(label = factor(labels[scenario], labels[selected])) %>%
    ggplot(aes(year, value, colour = label, linetype = label == labels[selected[1]])) +
    geom_hline(yintercept = 100, colour = "grey60", linewidth = .3) +
    geom_line(linewidth = .7) +
    facet_wrap(~variable) +
    scale_linetype_manual(values = c(`TRUE` = "dashed", `FALSE` = "solid"), guide = "none") +
    guides(colour = guide_legend(ncol = 1)) +
    labs(x = NULL, y = "Producer price index (BAU = 100)", colour = NULL) +
    theme(legend.position = "bottom", strip.background = element_blank(), strip.text = element_text(face = "bold"))
}

# Figure A: food policies (all with protection) against MITI_PROT
food <- c("FOODDS_PROT", "FOODSS_PROT", "FOODPOL_PROT", "LowAB_FOODPOL_PROT")
food_land <- bind_rows(lapply(food, function(s) land_difference("MITI_PROT", s, c(2050, 2100))))
food_land_plot <- ggplot(food_land, aes(label, change, fill = category)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
  geom_col(width = .65) +
  stat_summary(aes(group = label), fun = sum, geom = "point", shape = 18, size = 3, colour = "black", show.legend = FALSE) +
  facet_wrap(~year) + coord_flip() +
  scale_fill_manual(values = land_colours, name = NULL) +
  labs(x = NULL, y = "Land change from MITI_PROT (million ha)") +
  theme(legend.position = "bottom", strip.background = element_blank(), strip.text = element_text(face = "bold"))
food_figure <- (food_land_plot / (cdr_plot(c("MITI_PROT", food)) | price_lines(c("MITI_PROT", food)))) +
  plot_layout(heights = c(1, 1.15)) + plot_annotation(tag_levels = "a")
save_figure(food_figure, "scenario_messages", "food_policy_land_cdr_price", 11, 9.5)
write_csv(food_land, file.path(source_dir, "scenario_messages_food_land_change.csv"))

# Figure B: land-based CDR restrictions (no protection) against MITI
cdr <- c("NoAff", "NoBio", "NoAffNoBio", "LowAB")
cdr_land <- bind_rows(lapply(cdr, function(s) land_difference("MITI", s, c(2050, 2100))))
cdr_land_plot <- ggplot(cdr_land, aes(label, change, fill = category)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
  geom_col(width = .65) +
  facet_wrap(~year) + coord_flip() +
  scale_fill_manual(values = land_colours, name = NULL) +
  labs(x = NULL, y = "Land change from MITI (million ha)") +
  theme(legend.position = "bottom", strip.background = element_blank(), strip.text = element_text(face = "bold"))
cost <- hub_world %>% filter(variable == "Pol_Cos_Cns_Los_rat", year == 2100, scenario %in% c("MITI", cdr, "MITI_PROT", food)) %>%
  select(scenario, consumption_loss = value) %>%
  inner_join(alpha_world %>% filter(variable == "Crop price index", year == 2100) %>% select(scenario, crop_price = value), by = "scenario") %>%
  mutate(label = labels[scenario], group = ifelse(scenario %in% c("MITI", cdr), "Land CDR variants", "Food policy variants"))
cost_plot <- ggplot(cost, aes(consumption_loss, crop_price, colour = group)) +
  geom_point(size = 2.5) +
  geom_text_repel(aes(label = label), size = 2.8, show.legend = FALSE, seed = 1) +
  scale_colour_manual(values = c("Land CDR variants" = "#7570B3", "Food policy variants" = "#D95F02"), name = NULL) +
  labs(x = "Consumption loss in 2100 (%)", y = "Crop price index in 2100 (BAU = 100)") +
  theme(legend.position = "bottom")
cdr_figure <- (cdr_land_plot / (cdr_plot(c("MITI", cdr)) | cost_plot)) +
  plot_layout(heights = c(1, 1.15)) + plot_annotation(tag_levels = "a")
save_figure(cdr_figure, "scenario_messages", "land_cdr_restriction", 11, 9.5)
write_csv(cdr_land, file.path(source_dir, "scenario_messages_cdr_land_change.csv"))
write_csv(cost, file.path(source_dir, "scenario_messages_cost_price.csv"))

# Figure C: crop and livestock price steps in 2100, and the protection effect by CDR variant
steps <- c(BAU = "BAU", NoAffNoBio = "+ mitigation\n(no land CDR)", NoBio = "+ planted\nforest", MITI = "+ bioenergy",
           MITI_PROT = "+ protection", FOODPOL_PROT = "+ food\npolicies", LowAB_FOODPOL_PROT = "+ low\nland CDR")
price_steps <- alpha_world %>%
  filter(year == 2100, variable %in% c("Crop price index", "Livestock price index"), scenario %in% names(steps)) %>%
  mutate(step = factor(steps[scenario], steps)) %>% arrange(variable, step) %>%
  group_by(variable) %>% mutate(start = lag(value, default = 100), end = value, position = as.integer(step)) %>% ungroup()
step_plot <- ggplot(price_steps) +
  geom_hline(yintercept = 100, colour = "grey60", linewidth = .3) +
  geom_rect(aes(xmin = position - .32, xmax = position + .32, ymin = start, ymax = end, fill = end >= start)) +
  geom_text(aes(position, pmax(start, end), label = sprintf("%.1f", end)), vjust = -0.4, size = 3) +
  facet_wrap(~variable) +
  scale_x_continuous(breaks = seq_along(steps), labels = steps) +
  scale_fill_manual(values = c(`TRUE` = "#C75C40", `FALSE` = "#278579"), guide = "none") +
  labs(x = NULL, y = "Producer price index in 2100 (BAU = 100)") +
  theme(strip.background = element_blank(), strip.text = element_text(face = "bold"))
pairs <- c(BAU = "PROT_BAU", MITI = "MITI_PROT", NoAff = "NoAff_PROT", NoBio = "NoBio_PROT", NoAffNoBio = "NoAffNoBio_PROT",
           LowAB = "LowAB_PROT")
protection <- alpha_world %>%
  filter(year == 2100, variable %in% c("Crop price index", "Livestock price index")) %>%
  select(scenario, variable, value) %>%
  inner_join(tibble(scenario = names(pairs), protected = unname(pairs)), by = "scenario") %>%
  inner_join(alpha_world %>% filter(year == 2100) %>% select(protected = scenario, variable, protected_value = value),
             by = c("protected", "variable")) %>%
  mutate(change = 100 * (protected_value / value - 1), label = factor(labels[scenario], labels[names(pairs)]))
protection_plot <- ggplot(protection, aes(label, change, fill = variable)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
  geom_col(position = position_dodge(width = .7), width = .65) +
  coord_flip() +
  scale_fill_manual(values = c("Crop price index" = "#D8A300", "Livestock price index" = "#80B1D3"), name = NULL) +
  labs(x = NULL, y = "Price change from adding protection, 2100 (%)") +
  theme(legend.position = "bottom")
price_figure <- (step_plot / protection_plot) + plot_layout(heights = c(1.2, 1)) + plot_annotation(tag_levels = "a")
save_figure(price_figure, "scenario_messages", "price_drivers", 10, 8.5)
write_csv(price_steps, file.path(source_dir, "scenario_messages_price_steps.csv"))
write_csv(protection, file.path(source_dir, "scenario_messages_protection_price.csv"))
