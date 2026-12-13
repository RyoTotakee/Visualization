#!/usr/bin/env Rscript
# Country-level effects grouped by land shares in MITI_PROT (box plots, one point per country).
# 1) Effect of protected-area expansion (MITI_PROT compared with MITI), grouped by the protected share of land.
# 2) Change from BAU to MITI_PROT, grouped by the protected share, the planted forest share and the bioenergy cropland share.
# All shares are percentages of the country's land area in MITI_PROT in the same year.
# Indicators per country: crop and livestock producer prices (Laspeyres indices with reference production as weights),
# crop production (Laspeyres quantity index with reference producer prices as weights) and food intake (kcal per capita per day).
#   DATA_VERSION=261211 Rscript prog/Protection_groups.R
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
  library(gdxrrw)
})

script_path <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))
project_dir <- dirname(dirname(script_path))
data_version <- Sys.getenv("DATA_VERSION", "261211")
data_dir <- file.path(project_dir, "data", data_version)
output_root <- file.path(project_dir, "output", paste0("publication_figures_", data_version))
figure_dir <- file.path(output_root, "protection_groups")
source_dir <- file.path(output_root, "source_data")
dir.create(figure_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(source_dir, showWarnings = FALSE, recursive = TRUE)
igdx(path.expand("~/gams39.3_linux_x64_64_sfx"), silent = TRUE)
theme_set(theme_classic(base_size = 11))

scenarios <- c(BAU = "SSP2_BaU_NoCC_LandInt_global2", MITI = "SSP2_600C_2020NDC_NoCC_LandInt_global2",
               MITI_PROT = "SSP2_protect_600C_2020NDC_NoCC_LandInt_global2")
years <- c(2050L, 2100L)
crops <- c("wht", "crl", "rce", "mze", "vgt", "frt", "pls", "ocr", "sgr", "str", "nut", "stm", "spc")
livestock <- c("cmt", "pmt", "omt", "rmt", "mlk", "egg")
alpha_gdx <- file.path(data_dir, "ALPHA", "all_scenario_World.gdx")

read_alpha <- function(symbol, columns) {
  values <- rgdx.param(alpha_gdx, symbol, squeeze = FALSE)
  names(values) <- c("scenario_name", columns, "year", "value")
  values %>%
    mutate(across(c(scenario_name, all_of(columns), year), as.character)) %>%
    filter(scenario_name %in% scenarios, as.integer(year) %in% years) %>%
    mutate(scenario = names(scenarios)[match(scenario_name, scenarios)], year = as.integer(year)) %>%
    select(-scenario_name)
}
country_total <- function(data, name) {
  data %>% filter(scenario == "MITI_PROT") %>% group_by(country, year) %>%
    summarise(!!name := sum(value), .groups = "drop")
}

# Land shares in MITI_PROT that define the groups.
shares <- country_total(read_alpha("qlTot_load", c("basin", "country")), "land") %>%
  left_join(country_total(read_alpha("qlProt_load", c("basin", "country", "land")), "protected"), by = c("country", "year")) %>%
  left_join(country_total(read_alpha("qlAfr_load", c("basin", "country")), "planted"), by = c("country", "year")) %>%
  left_join(country_total(read_alpha("ql_load", c("commodity", "country")) %>% filter(commodity == "ecr"), "bioenergy"),
            by = c("country", "year")) %>%
  mutate(across(c(protected, planted, bioenergy), ~ replace_na(.x, 0))) %>%
  filter(land > 0) %>%
  mutate(protected_share = 100 * protected / land, planted_share = 100 * planted / land,
         bioenergy_share = 100 * bioenergy / land)

groupings <- list(
  protected_share = list(breaks = c(-Inf, 10, 20, 30, 40, Inf),
                         labels = c("Below 10%", "10-20%", "20-30%", "30-40%", "40% or more"),
                         title = "Protected share of land in MITI_PROT"),
  planted_share = list(breaks = c(-Inf, 0.01, 2, 5, 10, Inf),
                       labels = c("None", "0-2%", "2-5%", "5-10%", "10% or more"),
                       title = "Planted forest share of land in MITI_PROT"),
  bioenergy_share = list(breaks = c(-Inf, 0.01, 1, 3, 10, Inf),
                         labels = c("None", "0-1%", "1-3%", "3-10%", "10% or more"),
                         title = "Bioenergy cropland share of land in MITI_PROT")
)

production <- read_alpha("qs_load", c("commodity", "country"))
price <- read_alpha("pp_load", c("commodity", "country"))
food <- read_alpha("foodCal_load", c("country"))

# Laspeyres indices of MITI_PROT relative to a reference scenario. Price indices use reference production as weights;
# the quantity index uses reference producer prices as weights. A country enters an index only if its weights are positive.
price_index <- function(set, label, reference) {
  weights <- production %>% filter(scenario == reference, commodity %in% set, value > 0) %>%
    select(commodity, country, year, weight = value)
  price %>% filter(commodity %in% set, scenario %in% c(reference, "MITI_PROT")) %>%
    pivot_wider(names_from = scenario, values_from = value) %>%
    inner_join(weights, by = c("commodity", "country", "year")) %>%
    filter(.data[[reference]] > 0, is.finite(MITI_PROT)) %>%
    group_by(country, year) %>%
    summarise(change = 100 * (sum(weight * MITI_PROT) / sum(weight * .data[[reference]]) - 1), .groups = "drop") %>%
    mutate(indicator = label)
}
quantity_index <- function(set, label, reference) {
  weights <- price %>% filter(scenario == reference, commodity %in% set, value > 0) %>%
    select(commodity, country, year, weight = value)
  production %>% filter(commodity %in% set, scenario %in% c(reference, "MITI_PROT")) %>%
    pivot_wider(names_from = scenario, values_from = value, values_fill = 0) %>%
    inner_join(weights, by = c("commodity", "country", "year")) %>%
    group_by(country, year) %>%
    filter(sum(weight * .data[[reference]]) > 0) %>%
    summarise(change = 100 * (sum(weight * MITI_PROT) / sum(weight * .data[[reference]]) - 1), .groups = "drop") %>%
    mutate(indicator = label)
}
food_change <- function(reference) {
  food %>% filter(scenario %in% c(reference, "MITI_PROT")) %>%
    pivot_wider(names_from = scenario, values_from = value) %>%
    filter(.data[[reference]] > 0, is.finite(MITI_PROT)) %>%
    transmute(country, year, change = 100 * (MITI_PROT / .data[[reference]] - 1), indicator = "Food intake")
}
indicator_levels <- c("Crop producer price", "Livestock producer price", "Crop production", "Food intake")
effects_against <- function(reference) {
  bind_rows(
    price_index(crops, "Crop producer price", reference),
    price_index(livestock, "Livestock producer price", reference),
    quantity_index(crops, "Crop production", reference),
    food_change(reference)
  ) %>%
    inner_join(shares, by = c("country", "year")) %>%
    mutate(indicator = factor(indicator, indicator_levels), reference = reference)
}

group_colours <- c("#D9D9D9", "#BCBDDC", "#9E9AC8", "#756BB1", "#54278F")
plot_groups <- function(effects, grouping, reference, name) {
  spec <- groupings[[grouping]]
  data <- effects %>% mutate(group = cut(.data[[grouping]], spec$breaks, right = FALSE, labels = spec$labels))
  summary <- data %>%
    group_by(year, indicator, group) %>%
    summarise(countries = n(), median = median(change), p25 = quantile(change, .25), p75 = quantile(change, .75),
              .groups = "drop") %>%
    left_join(data %>% group_by(year, indicator) %>%
                summarise(kruskal_p = kruskal.test(change ~ group)$p.value,
                          spearman_rho = cor(.data[[grouping]], change, method = "spearman"), .groups = "drop"),
              by = c("year", "indicator"))
  write_csv(summary, file.path(source_dir, paste0(name, "_summary.csv")))
  write_csv(data %>% select(country, year, indicator, change, group, all_of(grouping)),
            file.path(source_dir, paste0(name, "_countries.csv")))
  for (year_ in years) {
    year_data <- data %>% filter(year == year_)
    counts <- year_data %>% distinct(country, group) %>% count(group)
    axis_labels <- setNames(sprintf("%s\n(n = %d)", counts$group, counts$n), counts$group)
    plot <- ggplot(year_data, aes(group, change, fill = group)) +
      geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
      geom_boxplot(width = .6, outlier.size = .7, outlier.alpha = .6) +
      facet_wrap(vars(indicator), nrow = 1, scales = "free_y") +
      scale_x_discrete(labels = axis_labels) +
      scale_fill_manual(values = setNames(group_colours, spec$labels), guide = "none") +
      labs(x = spec$title, y = sprintf("Change from %s (%%)", reference),
           title = sprintf("MITI_PROT compared with %s by country group, %d", reference, year_),
           subtitle = "Each point is a country") +
      theme(strip.background = element_blank(), axis.text.x = element_text(size = 7))
    for (extension in c("png", "pdf")) {
      arguments <- list(filename = file.path(figure_dir, sprintf("%s_%d.%s", name, year_, extension)),
                        plot = plot, width = 11, height = 4.4, units = "in", bg = "white")
      if (extension == "pdf") arguments$device <- cairo_pdf
      if (extension == "png") arguments$dpi <- 220
      do.call(ggsave, arguments)
    }
  }
}

# 1) Effect of protected-area expansion, grouped by the protected share.
effects_miti <- effects_against("MITI")
plot_groups(effects_miti, "protected_share", "MITI", "protection_effect_by_protected_share")

# 2) Change from BAU to MITI_PROT, grouped by the protected, planted forest and bioenergy cropland shares.
effects_bau <- effects_against("BAU")
plot_groups(effects_bau, "protected_share", "BAU", "mitiprot_vs_bau_by_protected_share")
plot_groups(effects_bau, "planted_share", "BAU", "mitiprot_vs_bau_by_planted_share")
plot_groups(effects_bau, "bioenergy_share", "BAU", "mitiprot_vs_bau_by_bioenergy_share")
message("done")
