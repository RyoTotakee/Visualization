#!/usr/bin/env Rscript
# Simple one-message figures, for 2050 and 2100, from the ALPHA world table that Scenario_messages.R writes
# (source_data/scenario_messages_alpha_world.csv; price indices are Laspeyres indices with BAU production as weights, BAU = 100):
# 1) price steps: BAU -> mitigation without land CDR -> + planted forest -> + bioenergy -> + protection -> + food policies
#    -> + low land CDR,
# 2) contributions of protection, mitigation other than land CDR, planted forest and bioenergy to MITI_PROT - BAU,
# 3) contributions of both food policies and low land CDR to the change from MITI_PROT (one figure per indicator).
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
})

script_path <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))
project_dir <- dirname(dirname(script_path))
data_version <- Sys.getenv("DATA_VERSION", "261209")
output_root <- file.path(project_dir, "output", paste0("publication_figures_", data_version))
figure_dir <- file.path(output_root, "price_contributions")
dir.create(figure_dir, showWarnings = FALSE, recursive = TRUE)
theme_set(theme_classic(base_size = 11))
save_figure <- function(plot, name, width, height) {
  ggsave(file.path(figure_dir, paste0(name, ".png")), plot, width = width, height = height, units = "in", dpi = 220, bg = "white")
  ggsave(file.path(figure_dir, paste0(name, ".pdf")), plot, width = width, height = height, units = "in", device = cairo_pdf, bg = "white")
}

world <- read_csv(file.path(output_root, "source_data", "scenario_messages_alpha_world.csv"), show_col_types = FALSE)
natural <- world %>%
  filter(variable %in% c("Forest", "Other natural land")) %>%
  group_by(scenario, year) %>% summarise(value = sum(value), .groups = "drop") %>%
  mutate(variable = "Natural land")
world <- bind_rows(world, natural)

# 1) price steps
steps <- c(BAU = "BAU", NoAffNoBio = "+ mitigation without\nland CDR", NoBio = "+ planted forest", MITI = "+ bioenergy",
           MITI_PROT = "+ protection", FOODPOL_PROT = "+ food policies", LowAB_FOODPOL_PROT = "+ low land CDR")
plot_steps <- function(indicator, year_, title) {
  data <- world %>%
    filter(year == year_, variable == indicator, scenario %in% names(steps)) %>%
    mutate(step = factor(steps[scenario], steps)) %>% arrange(step) %>%
    mutate(start = lag(value, default = 100), position = as.integer(step))
  ggplot(data) +
    geom_hline(yintercept = 100, colour = "grey60", linewidth = .3) +
    geom_rect(aes(xmin = position - .32, xmax = position + .32, ymin = start, ymax = value, fill = value >= start)) +
    geom_text(aes(position, pmax(start, value), label = sprintf("%.1f", value)), vjust = -0.4, size = 3.2) +
    scale_x_continuous(breaks = seq_along(steps), labels = steps) +
    scale_y_continuous(expand = expansion(mult = c(.05, .12))) +
    scale_fill_manual(values = c(`TRUE` = "#C75C40", `FALSE` = "#278579"), guide = "none") +
    labs(x = NULL, y = "Index (BAU = 100)", title = sprintf("%s, %d", title, year_))
}

# 2) Nested Shapley values. The change from BAU to MITI_PROT is first split into protection and mitigation (two factors).
# Mitigation is then split into mitigation other than land CDR (BAU to NoAffNoBio) and planted forest and bioenergy,
# which are a two-factor Shapley decomposition from NoAffNoBio to MITI. Both splits are averaged over the two protection
# levels, so the four parts add up to MITI_PROT - BAU exactly.
shapley <- function(indicator, year_, relative) {
  v <- world %>% filter(year == year_, variable == indicator) %>% with(setNames(value, scenario))
  cdr_split <- function(base, bio_only, forest_only, full, other_base) {
    c(other = v[[base]] - v[[other_base]],
      forest = ((v[[forest_only]] - v[[base]]) + (v[[full]] - v[[bio_only]])) / 2,
      bio = ((v[[bio_only]] - v[[base]]) + (v[[full]] - v[[forest_only]])) / 2)
  }
  without <- cdr_split("NoAffNoBio", "NoAff", "NoBio", "MITI", "BAU")
  with_prot <- cdr_split("NoAffNoBio_PROT", "NoAff_PROT", "NoBio_PROT", "MITI_PROT", "PROT_BAU")
  parts <- c(
    Protection = ((v[["PROT_BAU"]] - v[["BAU"]]) + (v[["MITI_PROT"]] - v[["MITI"]])) / 2,
    `Mitigation other\nthan land CDR` = (without[["other"]] + with_prot[["other"]]) / 2,
    `Planted forest` = (without[["forest"]] + with_prot[["forest"]]) / 2,
    Bioenergy = (without[["bio"]] + with_prot[["bio"]]) / 2)
  parts <- c(parts, Total = v[["MITI_PROT"]] - v[["BAU"]])
  if (relative) parts <- 100 * parts / v[["BAU"]]
  tibble(part = factor(names(parts), names(parts)), value = unname(parts), indicator = indicator, year = year_)
}
part_colours <- c(Protection = "#5E3C99", `Mitigation other\nthan land CDR` = "#8C8C8C", `Planted forest` = "#1B9E77",
                  Bioenergy = "#D95F02", `Both food\npolicies` = "#CC79A7", `Low land CDR` = "#56B4E9", Total = "grey30")
plot_shapley <- function(indicator, year_, title, unit, relative = TRUE) {
  data <- shapley(indicator, year_, relative)
  ggplot(data, aes(part, value, fill = part)) +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
    geom_col(width = .6) +
    geom_text(aes(label = sprintf("%+.1f", value), vjust = ifelse(value >= 0, -0.4, 1.3)), size = 3.3) +
    scale_y_continuous(expand = expansion(mult = .15)) +
    scale_fill_manual(values = part_colours, guide = "none") +
    labs(x = NULL, y = unit, title = sprintf("%s: MITI_PROT vs BAU, %d", title, year_),
         subtitle = "Shapley contributions; mitigation without land CDR is taken from NoAffNoBio")
}

# 3) Two-by-two Shapley values of both food policies and low land CDR under MITI_PROT. Each is the mean of its effect
# with and without the other measure, so the two add up to the change from MITI_PROT to their combination exactly.
food_cdr <- function(indicator, year_, relative) {
  v <- world %>% filter(year == year_, variable == indicator) %>% with(setNames(value, scenario))
  parts <- c(
    `Both food\npolicies` = ((v[["FOODPOL_PROT"]] - v[["MITI_PROT"]]) + (v[["LowAB_FOODPOL_PROT"]] - v[["LowAB_PROT"]])) / 2,
    `Low land CDR` = ((v[["LowAB_PROT"]] - v[["MITI_PROT"]]) + (v[["LowAB_FOODPOL_PROT"]] - v[["FOODPOL_PROT"]])) / 2,
    Total = v[["LowAB_FOODPOL_PROT"]] - v[["MITI_PROT"]])
  if (relative) parts <- 100 * parts / v[["MITI_PROT"]]
  tibble(part = factor(names(parts), names(parts)), value = unname(parts), indicator = indicator, year = year_)
}
plot_food_cdr <- function(indicator, year_, title, unit, relative = TRUE) {
  ggplot(food_cdr(indicator, year_, relative), aes(part, value, fill = part)) +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
    geom_col(width = .6) +
    geom_text(aes(label = sprintf("%+.1f", value), vjust = ifelse(value >= 0, -0.4, 1.3)), size = 3.3) +
    scale_y_continuous(expand = expansion(mult = .15)) +
    scale_fill_manual(values = part_colours, guide = "none") +
    labs(x = NULL, y = unit, title = sprintf("%s: food policies and low land CDR vs MITI_PROT, %d", title, year_),
         subtitle = "Shapley contributions over the two-by-two design")
}

# 4) Contributions that add protection last: mitigation other than land CDR = NoAffNoBio - BAU, planted forest and
# bioenergy = the two-factor Shapley decomposition from NoAffNoBio to MITI, protection = MITI_PROT - MITI.
# They add up to MITI_PROT - BAU exactly.
separated <- function(indicator, year_, relative) {
  v <- world %>% filter(year == year_, variable == indicator) %>% with(setNames(value, scenario))
  parts <- c(`Mitigation other\nthan land CDR` = v[["NoAffNoBio"]] - v[["BAU"]],
             `Planted forest` = ((v[["NoBio"]] - v[["NoAffNoBio"]]) + (v[["MITI"]] - v[["NoAff"]])) / 2,
             Bioenergy = ((v[["NoAff"]] - v[["NoAffNoBio"]]) + (v[["MITI"]] - v[["NoBio"]])) / 2,
             Protection = v[["MITI_PROT"]] - v[["MITI"]], Total = v[["MITI_PROT"]] - v[["BAU"]])
  if (relative) parts <- 100 * parts / v[["BAU"]]
  tibble(part = factor(names(parts), names(parts)), value = unname(parts), indicator = indicator, year = year_)
}
plot_separated <- function(indicator, year_, title, unit, relative = TRUE) {
  ggplot(separated(indicator, year_, relative), aes(part, value, fill = part)) +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
    geom_col(width = .6) +
    geom_text(aes(label = sprintf("%+.1f", value), vjust = ifelse(value >= 0, -0.4, 1.3)), size = 3.3) +
    scale_y_continuous(expand = expansion(mult = .15)) +
    scale_fill_manual(values = part_colours, guide = "none") +
    labs(x = NULL, y = unit, title = sprintf("%s: MITI_PROT vs BAU, %d", title, year_))
}

contributions <- list()
for (year_ in c(2050L, 2100L)) {
  save_figure(plot_separated("Crop price index", year_, "Crop producer price", "Change from BAU (%)"),
              sprintf("contributions_crop_price_%d", year_), 6, 4.2)
  save_figure(plot_separated("Livestock price index", year_, "Livestock producer price", "Change from BAU (%)"),
              sprintf("contributions_livestock_price_%d", year_), 6, 4.2)
  save_figure(plot_separated("Natural land", year_, "Natural land", "Change from BAU (million ha)", relative = FALSE),
              sprintf("contributions_natural_land_%d", year_), 6, 4.2)
  write_csv(bind_rows(separated("Crop price index", year_, TRUE), separated("Livestock price index", year_, TRUE),
                      separated("Natural land", year_, FALSE)) %>% mutate(part = gsub("\n", " ", part)),
            file.path(output_root, "source_data", sprintf("price_contributions_separated_%d.csv", year_)))
  save_figure(plot_steps("Crop price index", year_, "Crop producer price"), sprintf("price_steps_crop_%d", year_), 7.5, 4.2)
  save_figure(plot_steps("Livestock price index", year_, "Livestock producer price"), sprintf("price_steps_livestock_%d", year_), 7.5, 4.2)
  save_figure(plot_shapley("Crop price index", year_, "Crop producer price", "Change from BAU (%)"),
              sprintf("shapley_crop_price_%d", year_), 5.5, 4.2)
  save_figure(plot_shapley("Livestock price index", year_, "Livestock producer price", "Change from BAU (%)"),
              sprintf("shapley_livestock_price_%d", year_), 5.5, 4.2)
  save_figure(plot_shapley("Natural land", year_, "Natural land", "Change from BAU (million ha)", relative = FALSE),
              sprintf("shapley_natural_land_%d", year_), 5.5, 4.2)
  save_figure(plot_food_cdr("Crop price index", year_, "Crop producer price", "Change from MITI_PROT (%)"),
              sprintf("food_cdr_crop_price_%d", year_), 5.5, 4.2)
  save_figure(plot_food_cdr("Livestock price index", year_, "Livestock producer price", "Change from MITI_PROT (%)"),
              sprintf("food_cdr_livestock_price_%d", year_), 5.5, 4.2)
  save_figure(plot_food_cdr("Natural land", year_, "Natural land", "Change from MITI_PROT (million ha)", relative = FALSE),
              sprintf("food_cdr_natural_land_%d", year_), 5.5, 4.2)
  write_csv(bind_rows(food_cdr("Crop price index", year_, TRUE), food_cdr("Livestock price index", year_, TRUE),
                      food_cdr("Natural land", year_, FALSE)) %>% mutate(part = gsub("\n", " ", part)),
            file.path(output_root, "source_data", sprintf("price_contributions_food_cdr_%d.csv", year_)))
  contributions[[length(contributions) + 1]] <- bind_rows(
    shapley("Crop price index", year_, TRUE), shapley("Livestock price index", year_, TRUE), shapley("Natural land", year_, FALSE))
}
write_csv(bind_rows(contributions), file.path(output_root, "source_data", "price_contributions_shapley.csv"))
