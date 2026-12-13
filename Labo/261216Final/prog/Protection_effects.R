#!/usr/bin/env Rscript
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
  library(patchwork)
  library(gdxrrw)
})

script_path <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))
project_dir <- dirname(dirname(script_path))
data_version <- Sys.getenv("DATA_VERSION", "261206")
data_dir <- file.path(project_dir, "data", data_version)
output_root <- file.path(project_dir, "output", paste0("publication_figures_", data_version))
source_dir <- file.path(output_root, "source_data")
igdx(path.expand("~/gams39.3_linux_x64_64_sfx"), silent = TRUE)
theme_set(theme_classic(base_size = 11))
options(warn = 1)
scenarios <- paste0(c("SSP2_600C_2020NDC", "SSP2_protect_600C_2020NDC"),
                    "_NoCC_LandInt_global2")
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
  sum(diff(year) * (head(value, -1) + tail(value, -1)) / 2) / 1000
}

# Figure 1: cumulative carbon differences, retaining the original integration.
land_categories <- c("LUC", "DEF", "DEG", "AFR", "MNGFRS", "NRFABDCUM")
carbon_array <- rgdx(file.path(data_dir, "PLUM", "Mergedcomparison.gdx"), list(
  name = "GHGL", form = "full",
  uels = list(scenarios, "World", as.character(seq(2020, 2100, 10)),
              c("Positive", "Negative", "Net"), land_categories)
), squeeze = FALSE)
dimnames(carbon_array$val) <- carbon_array$uels
carbon <- as.data.frame.table(carbon_array$val, responseName = "value", stringsAsFactors = FALSE)
names(carbon) <- c("scenario", "region", "year", "emission_category", "land_category", "value")
carbon <- carbon %>% mutate(year = as.integer(year),
                            scenario = if_else(scenario == scenarios[1], "MITI", "MITI_PROT"))
carbon_levels <- carbon %>% group_by(scenario, emission_category, land_category) %>%
  summarise(cumulative_gtco2 = integral(year, value), .groups = "drop")
carbon_effects <- carbon_levels %>%
  pivot_wider(names_from = scenario, values_from = cumulative_gtco2) %>%
  mutate(change_gtco2 = MITI_PROT - MITI)
get_effect <- function(category, emission) {
  carbon_effects %>% filter(land_category == category, emission_category == emission) %>%
    pull(change_gtco2)
}
components <- tibble(
  component = c("Forest conversion\n(DEF)", "Grassland conversion\n(DEG)",
                "Other gross\nemissions", "Planted forest\nuptake (AFR)",
                "Managed forest\nuptake (MNGFRS)", "Natural regeneration\nuptake (NRFABDCUM)",
                "Other uptake", "Net LUC change"),
  change_gtco2 = c(get_effect("DEF", "Positive"), get_effect("DEG", "Positive"),
    get_effect("LUC", "Positive") - get_effect("DEF", "Positive") - get_effect("DEG", "Positive"),
    get_effect("AFR", "Negative"), get_effect("MNGFRS", "Negative"),
    get_effect("NRFABDCUM", "Negative"),
    get_effect("LUC", "Negative") - get_effect("AFR", "Negative") -
      get_effect("MNGFRS", "Negative") - get_effect("NRFABDCUM", "Negative"),
    get_effect("LUC", "Net"))) %>%
  mutate(component = factor(component, levels = component),
         direction = case_when(component == "Net LUC change" ~ "Net",
                               change_gtco2 > 0 ~ "More emissions / less uptake",
                               TRUE ~ "Less emissions / more uptake"))
stopifnot(abs(sum(head(components$change_gtco2, -1)) - tail(components$change_gtco2, 1)) < 1e-7)
write_csv(carbon_levels, file.path(source_dir, "additional_figure_1_carbon_levels.csv"))
write_csv(components, file.path(source_dir, "additional_figure_1_carbon_effects.csv"))
carbon_plot <- ggplot(components, aes(component, change_gtco2, fill = direction)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
  geom_col(width = .65) +
  geom_text(aes(label = sprintf("%+.2f", change_gtco2),
                vjust = if_else(change_gtco2 >= 0, -.5, 1.5)), size = 3.4) +
  scale_fill_manual(values = c("More emissions / less uptake" = "#C75C40",
                               "Less emissions / more uptake" = "#278579", "Net" = "#434C68")) +
  scale_y_continuous(expand = expansion(mult = .18)) +
  labs(title = "Carbon effects of protected-area expansion",
       subtitle = "MITI_PROT minus MITI | World | cumulative 2020–2100",
       x = NULL, y = expression(Delta~"cumulative CO"[2]~"(Gt CO"[2]*")"), fill = NULL,
       caption = "Positive = more emissions or less uptake; negative = less emissions or more uptake.\nGHGL categories; trapezoidal integration at decadal dates, as in Figure 1(d). Other terms retain accounting closure.") +
  theme(legend.position = "bottom", axis.text.x = element_text(size = 9),
        plot.caption = element_text(hjust = 0))
save_figure(carbon_plot, "figure_1", "figure_1_carbon_protection_effect", 12, 5.8)

# Figure 4: use energy quantities, rather than summing regional percentages.
production <- read_csv(file.path(source_dir, "figure_4cd_production_decomposition.csv"),
                       show_col_types = FALSE)
comparison <- unique(production$comparison[grepl("prot.*miti", production$comparison)])
stopifnot(length(comparison) == 1)
region_labels <- c(R10AFRICA = "Africa", `R10CHINA+` = "China+", R10EUROPE = "Europe",
                   `R10INDIA+` = "India+", R10LATIN_AM = "Latin America", R10MIDDLE_EAST = "Middle East",
                   R10NORTH_AM = "North America", R10PAC_OECD = "Pacific OECD",
                   R10REF_ECON = "Reforming economies", R10REST_ASIA = "Rest of Asia")
regions <- production %>% filter(comparison == .env$comparison, region != "World") %>%
  mutate(change_mt_dm = production_to - production_from,
         region_label = unname(region_labels[region]),
         direction = if_else(change_mt_dm >= 0, "Increase", "Decrease"))
world <- production %>% filter(comparison == .env$comparison, region == "World")
stopifnot(nrow(regions) == 10, nrow(world) == 1)
coverage_residual <- world$production_to - world$production_from - sum(regions$change_mt_dm)
gain <- sum(pmax(regions$change_mt_dm, 0))
loss <- -sum(pmin(regions$change_mt_dm, 0))
summary_values <- tibble(metric = c("Regional increases", "Regional decreases (magnitude)",
                                   "Sum of absolute changes", "World net change"),
                         change_mt_dm = c(gain, loss, gain + loss, world$production_to - world$production_from)) %>%
  mutate(percent_world_miti = 100 * change_mt_dm / world$production_from,
         metric = factor(metric, levels = metric))
write_csv(regions, file.path(source_dir, "additional_figure_4_regional_production.csv"))
write_csv(summary_values, file.path(source_dir, "additional_figure_4_gross_production_change.csv"))
region_plot <- ggplot(regions, aes(reorder(region_label, change_mt_dm), change_mt_dm, fill = direction)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
  geom_col(width = .65) + coord_flip() +
  scale_fill_manual(values = c(Increase = "#278579", Decrease = "#C75C40")) +
  labs(title = "Regional production gains and losses", x = NULL, y = "Crop production change (Mt DM/yr)") +
  theme(legend.position = "none")
gross_plot <- ggplot(summary_values, aes(metric, change_mt_dm, fill = metric)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) + geom_col(width = .65) +
  geom_text(aes(label = sprintf("%+.0f Mt DM/yr\n(%+.2f%%)", change_mt_dm, percent_world_miti),
                vjust = if_else(change_mt_dm >= 0, -.35, 1.2)), size = 3.4) +
  scale_fill_manual(values = c("#278579", "#C75C40", "#72548F", "#434C68")) +
  scale_x_discrete(labels = c("Increases", "Decreases\n(magnitude)", "Absolute\nsum", "World\nnet")) +
  scale_y_continuous(expand = expansion(mult = c(.18, .2))) +
  labs(title = "Gross regional change versus world net", x = NULL, y = "Crop production change (Mt DM/yr)") +
  theme(legend.position = "none")
production_plot <- region_plot + gross_plot + plot_layout(widths = c(1, 1.15)) +
  plot_annotation(title = "Protection redistributes crop production across regions",
                  subtitle = "MITI_PROT minus MITI | 2100 | crop energy production",
                  caption = sprintf("Absolute sum = sum of |regional production changes| across 10 regions; percentages use world MITI production.\nBoth gains and losses are counted; bilateral relocation is not identified. World minus 10-region net = %+.2f Mt DM/yr (aggregation residual).", coverage_residual))
save_figure(production_plot, "figure_4", "figure_4_gross_regional_production_change", 12, 5.8)
print(components)
print(summary_values)

# Figure 10: a net-expansion proxy, not an observed transition within protected land.
suppressPackageStartupMessages({library(terra); library(sf); library(ggrepel)})
terraOptions(threads = 1)
sf_use_s2(FALSE)
grid_years <- c(2005, 2010, seq(2020, 2100, 10))
read_land <- function(scenario, year, classes) {
  path <- file.path(data_dir, "PLUM", "nc", paste0("AIM-LUmap_", scenario, ".nc"))
  layers <- rast(path, subds = "LC_area_share")
  sum(layers[[paste0("LC_area_share_lc_class=", classes, "_", match(year, grid_years))]])
}
read_expansion <- function(scenario) {
  agriculture_2020 <- read_land(scenario, 2020, 1:3)
  agriculture_2100 <- read_land(scenario, 2100, 1:3)
  natural_2020 <- read_land(scenario, 2020, c(4, 9))
  natural_2100 <- read_land(scenario, 2100, c(4, 9))
  agriculture_gain <- clamp(agriculture_2100 - agriculture_2020, lower = 0, upper = Inf)
  natural_loss <- clamp(natural_2020 - natural_2100, lower = 0, upper = Inf)
  # Match simultaneous net changes; gross transitions cannot be identified from stocks.
  c(agriculture_gain, natural_loss) |> app(min)
}
proxy_cache <- file.path(source_dir, "additional_figure_10_conversion_proxy.csv")
if (Sys.getenv("REUSE_CONVERSION_PROXY", "0") == "1" && file.exists(proxy_cache)) {
  country_areas <- read_csv(proxy_cache, show_col_types = FALSE)
} else {
  without_expansion <- read_expansion(scenarios[1])
  with_expansion <- read_expansion(scenarios[2])
  message("Read net-expansion rasters: ", Sys.time())
  pixel_area <- rast(file.path(data_dir, "PLUM", "nc", paste0("AIM-LUmap_", scenarios[1], ".nc")),
                     subds = "pixel_area")
  avoided <- clamp(without_expansion - with_expansion, lower = 0, upper = Inf) * pixel_area
  additional <- clamp(with_expansion - without_expansion, lower = 0, upper = Inf) * pixel_area
  names(avoided) <- "avoided_conversion_proxy_mha"
  names(additional) <- "additional_conversion_proxy_mha"
  area_rasters <- c(avoided, additional)
  area_rasters <- writeRaster(area_rasters, file.path(tempdir(), "conversion_areas.tif"), overwrite = TRUE)
  message("Materialized area rasters: ", Sys.time())
  boundary_file <- file.path(data_dir, "Basin_Boundary", "Basin_Boundary.shp")
  boundaries <- st_read(boundary_file, quiet = TRUE) %>% st_make_valid() %>%
    transmute(country = as.character(ISO_A3))
  message("Read basin boundaries: ", Sys.time())
  country_codes <- sort(unique(boundaries$country))
  boundaries$country_id <- match(boundaries$country, country_codes)
  country_grid <- rasterize(vect(boundaries), pixel_area, field = "country_id", touches = FALSE)
  country_areas <- zonal(area_rasters, country_grid, fun = "sum", na.rm = TRUE) %>%
    mutate(country = country_codes[country_id]) %>% select(-country_id) %>%
    group_by(country) %>% summarise(across(where(is.numeric), sum), .groups = "drop")
  message("Aggregated countries: ", Sys.time())
  write_csv(country_areas, file.path(source_dir, "additional_figure_10_conversion_proxy.csv"))
}
responses <- read_csv(file.path(source_dir, "figure_10_country_responses.csv"), show_col_types = FALSE) %>%
  left_join(country_areas, by = "country") %>%
  mutate(weight = case_when(response == "Crop production (%)" ~ PROD_011,
                            response == "Net-import dependence (pp of consumption)" ~ CONS_011,
                            TRUE ~ population_million)) %>%
  filter(is.finite(avoided_conversion_proxy_mha), is.finite(value), is.finite(weight), weight > 0)
response_levels <- c("Crop production (%)", "Net-import dependence (pp of consumption)", "Food intake (%)")
responses$response <- factor(responses$response, levels = response_levels)
statistics <- responses %>% group_by(response) %>% group_modify(function(data, key) {
  fit <- lm(value ~ avoided_conversion_proxy_mha, data = data, weights = weight)
  tibble(n = nrow(data), r_squared_weighted = summary(fit)$r.squared,
         spearman_unweighted = cor(data$value, data$avoided_conversion_proxy_mha, method = "spearman"),
         slope = unname(coef(fit)[2]), intercept = unname(coef(fit)[1]))
}) %>% ungroup()
write_csv(responses, file.path(source_dir, "additional_figure_10_country_responses.csv"))
write_csv(statistics, file.path(source_dir, "additional_figure_10_statistics.csv"))
labels <- responses %>% group_by(response) %>% slice_max(abs(value), n = 3, with_ties = FALSE)
facet_names <- c("Crop production (%)", "Net-import dependence (pp)", "Food intake (%)")
facet_labels <- setNames(sprintf("%s\nn = %d | weighted R² = %.3f | ρ = %.2f", facet_names,
                                 statistics$n, statistics$r_squared_weighted,
                                 statistics$spearman_unweighted), response_levels)
country_plot <- ggplot(responses, aes(avoided_conversion_proxy_mha, value)) +
  geom_hline(yintercept = 0, linewidth = .3, colour = "grey60") +
  geom_point(aes(colour = r10), alpha = .65, size = 1.8) +
  geom_abline(data = statistics, aes(slope = slope, intercept = intercept),
              inherit.aes = FALSE, colour = "grey25", linewidth = .55) +
  geom_text_repel(data = labels, aes(label = country), size = 2.9, max.overlaps = Inf, seed = 31) +
  facet_wrap(~response, nrow = 1, scales = "free_y",
             labeller = as_labeller(facet_labels)) +
  scale_colour_discrete(labels = function(x) unname(region_labels[x])) +
  labs(title = "Country responses versus inferred avoided conversion",
       subtitle = "MITI_PROT minus MITI | 2100 | exploratory net-expansion proxy",
       x = "Inferred avoided natural-land conversion (Mha)", y = NULL, colour = "Region",
       caption = "Per cell: C = min[max(agriculture_2100 − agriculture_2020, 0), max(natural_2020 − natural_2100, 0)]. X = sum[max(C_MITI − C_MITI_PROT, 0) × cell area].\nAgriculture = food crops + bioenergy crops + pasture; natural = unmanaged forest + natural grassland/other land. Countries assigned by 0.5° cell centers.\nNet-stock proxy, not gross transitions or verified overlap with additional protected land. Fit weights: production, consumption and population, respectively; all points shown.") +
  guides(colour = guide_legend(nrow = 2)) + theme(legend.position = "bottom", strip.text = element_text(size = 10), plot.caption = element_text(size = 8, hjust = 0))
save_figure(country_plot, "figure_10", "figure_10_avoided_conversion_proxy", 13.5, 6.5)
print(statistics)
