#!/usr/bin/env Rscript
# Supplementary Figure S6: rent of natural land and protected area where the protected-area floor binds, AIM-ALPHA,
# 2100, seven scenarios.
# In AIM-ALPHA the price of a natural land class is its base-year price pl0 (constant over time) raised by the carbon
# rent and by the multiplier of the protected-area floor:
#   PLPrimf = (pl0 + carbon rent) (1 + MuPrimfProt) / (1 + MuPrimfCap), PLSecdf likewise,
#   PLNat = (pl0 + carbon credit) (1 + MuNatProt).
# A class whose floor has bound receives no carbon rent. The rent above the base-year price, (PL - pl0) x area, is split
# into the expansion cap of forests (-PL MuCap, which lowers the price) and the rest, PL (1 + MuCap) - pl0, which is the
# protection part where Mu > 0 and the carbon part elsewhere.
#   a: natural land rent above the base-year price by class. b: its protection part by class.
#   c: carbon, protection and expansion-cap parts. d: protected area where the floor binds (area <= floor x (1 + 1e-4))
#      by class (primary forest, secondary forest, other natural land, pasture).
# Inputs: prices, areas and floors from ALPHA/all_scenario_World.gdx (pl0 = BAU price in 2015); the multipliers are not
# written there and are read from the annual outputs 2100.gdx of the same run (data/alpha_annual_261214/).
#   DATA_VERSION=261215 Rscript prog/supplementary/figure_s6.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "supp_common.R"))
annual_dir <- file.path(dirname(data_dir), "alpha_annual_261214")
runs <- scenario_names[main_keys]
read_combined <- function(symbol, scenarios, year, classes = NULL) {
  dims <- rgdx(alpha_file, list(name = symbol, form = "sparse", compress = TRUE))$uels
  labels <- list(unname(scenarios), dims[[2]], dims[[3]])
  columns <- c("run", "basin", "country")
  if (!is.null(classes)) { labels <- c(labels, list(classes)); columns <- c(columns, "class") }
  read_gdx_filtered(alpha_file, symbol, c(labels, list(year)), c(columns, "year")) %>%
    filter(value != 0) %>% select(-year)
}
read_annual <- function(key, symbol) {
  x <- rgdx(file.path(annual_dir, paste0(scenario_names[[key]], "_World"), "2100.gdx"), list(name = symbol, form = "sparse", compress = TRUE))
  tibble(basin = x$uels[[1]][x$val[, 1]], country = x$uels[[2]][x$val[, 2]], mu = x$val[, 3], run = scenario_names[[key]])
}
cache <- file.path(supp_data_dir, "figure_s6_inputs.rds")
if (!file.exists(cache)) {
  classes <- tribble(~class, ~price, ~area, ~mu, ~cap,
                     "Primary forest", "plPrimf_load", "qlPrimf_load", "MuPrimfProt_result", "MuPrimfCap_result",
                     "Secondary forest", "plSecdf_load", "qlSecdf_load", "MuSecdfProt_result", "MuSecdfCap_result",
                     "Other natural land", "plNat_load", "qlNat_load", "MuNatProt_result", NA)
  cells <- lapply(seq_len(nrow(classes)), function(i) {
    base <- read_combined(classes$price[i], runs[["BAU"]], "2015") %>% select(basin, country, pl0 = value)
    cap <- if (is.na(classes$cap[i])) tibble(run = character(), basin = character(), country = character(), mu_cap = numeric()) else
      bind_rows(lapply(main_keys, read_annual, classes$cap[i])) %>% rename(mu_cap = mu)
    read_combined(classes$area[i], runs, "2100") %>% rename(area = value) %>%
      inner_join(read_combined(classes$price[i], runs, "2100") %>% rename(price = value), by = c("run", "basin", "country")) %>%
      inner_join(base, by = c("basin", "country")) %>%
      left_join(bind_rows(lapply(main_keys, read_annual, classes$mu[i])), by = c("run", "basin", "country")) %>%
      left_join(cap, by = c("run", "basin", "country")) %>%
      mutate(mu = coalesce(mu, 0), mu_cap = coalesce(mu_cap, 0), class = classes$class[i])
  }) %>% bind_rows()
  floors <- read_combined("qlProt_load", runs, "2100", c("primf", "secdf", "gra", "pastr", "range"))
  areas <- bind_rows(read_combined("qlPrimf_load", runs, "2100") %>% mutate(class = "primf"),
                     read_combined("qlSecdf_load", runs, "2100") %>% mutate(class = "secdf"),
                     read_combined("qlNat_load", runs, "2100") %>% mutate(class = "nat"),
                     read_combined("qlPas_load", runs, "2100") %>% mutate(class = "pas"))
  saveRDS(list(cells = cells, floors = floors, areas = areas), cache)
}
inputs <- readRDS(cache)
key_of <- function(run) names(runs)[match(run, runs)]
rent <- inputs$cells %>%
  mutate(key = key_of(run), cap_part = -price * mu_cap * area / 1e6, rest = (price * (1 + mu_cap) - pl0) * area / 1e6) %>%
  transmute(key, class, `Expansion cap` = cap_part, Protection = if_else(mu > 0, rest, 0), Carbon = if_else(mu > 0, 0, rest)) %>%
  pivot_longer(c(Carbon, Protection, `Expansion cap`), names_to = "part", values_to = "increase") %>%
  group_by(key, class, part) %>% summarise(increase = sum(increase), .groups = "drop")
class_labels <- c(primf = "Primary forest", secdf = "Secondary forest", nat = "Other natural land", pas = "Pasture")
binding <- inputs$floors %>%
  mutate(class = recode(class, gra = "nat", pastr = "pas", range = "pas")) %>%
  group_by(run, basin, country, class) %>% summarise(floor = sum(value), .groups = "drop") %>%
  left_join(inputs$areas %>% rename(area = value), by = c("run", "basin", "country", "class")) %>%
  mutate(area = coalesce(area, 0)) %>%
  group_by(key = key_of(run), class = unname(class_labels[class])) %>%
  summarise(binding = sum(floor[area <= floor * (1 + 1e-4)]) / 1000, .groups = "drop")
write_csv(rent, file.path(supp_data_dir, "figure_s6_rent.csv"))
write_csv(binding, file.path(supp_data_dir, "figure_s6_binding.csv"))
print(as.data.frame(rent %>% group_by(key, part) %>% summarise(increase = sum(increase), .groups = "drop") %>%
                      pivot_wider(names_from = part, values_from = increase)), digits = 4)
print(as.data.frame(binding %>% group_by(key) %>% summarise(binding = sum(binding))), digits = 4)

class_colours <- c(`Primary forest` = "#00441B", `Secondary forest` = "#41AB5D", `Other natural land` = "#A1D06E", Pasture = "#7FB2D5")
label_keys <- function(d) d %>% mutate(scenario = factor(unname(scenario_labels[key]), levels = unname(scenario_labels)))
bar_theme <- panel_theme + theme(axis.text.x = element_text(angle = 40, hjust = 1, size = 10.5))
stacked <- function(d, fill, colours, y_label, tag, breaks = names(colours), labels = waiver()) {
  ggplot(label_keys(d), aes(scenario, .data[["value"]], fill = .data[[fill]])) +
    geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.3) +
    geom_col(width = 0.65) +
    scale_fill_manual(values = colours, breaks = breaks, labels = labels, name = NULL) +
    labs(x = NULL, y = y_label, tag = tag) +
    bar_theme + guides(fill = guide_legend(ncol = 1))
}
panel_a <- stacked(rent %>% group_by(key, class) %>% summarise(value = sum(increase), .groups = "drop") %>%
                     mutate(class = factor(class, levels = names(class_colours))), "class", class_colours[1:3],
                   "Natural land rent above the\nbase-year price (billion USD/yr)", "a")
panel_b <- stacked(rent %>% filter(part == "Protection") %>% transmute(key, class = factor(class, levels = names(class_colours)), value = increase),
                   "class", class_colours[1:3], "Protection part of the natural\nland rent (billion USD/yr)", "b")
panel_c <- stacked(rent %>% group_by(key, part) %>% summarise(value = sum(increase), .groups = "drop"), "part",
                   c(Carbon = "#4E79A7", Protection = "#59A14F", `Expansion cap` = "#BAB0AC"),
                   "Natural land rent above the\nbase-year price (billion USD/yr)", "c",
                   labels = c(Carbon = "Carbon rent", Protection = "Protection", `Expansion cap` = "Forest expansion cap"))
panel_d <- stacked(binding %>% transmute(key, class = factor(class, levels = names(class_colours)), value = binding), "class",
                   class_colours, "Protected area where the\nfloor binds (Mha)", "d")
save_supp_figure((panel_a | panel_b) / (panel_c | panel_d), "figure_s6", 13, 11)
