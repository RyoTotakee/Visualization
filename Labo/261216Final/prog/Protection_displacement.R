#!/usr/bin/env Rscript
# Food production displaced by protection (MITI_PROT - MITI), four simple figures:
# 1 production lost and gained in the basins of each region (target year), 2 world production lost and gained over time,
# 3 change in net imports of crops by region, 4 change in natural land (natural forest + other natural land) by region.
# Crops in dry matter (food crops of ALPHA). From ALPHA basin and country results.
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(gdxrrw)
})

script_path <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))
project_dir <- dirname(dirname(script_path))
data_version <- Sys.getenv("DATA_VERSION", "261209")
target_year <- as.integer(Sys.getenv("TARGET_YEAR", "2100"))
data_dir <- file.path(project_dir, "data", data_version)
output_dir <- file.path(project_dir, "output", paste0("publication_figures_", data_version), "protection_displacement")
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
igdx(path.expand("~/gams39.3_linux_x64_64_sfx"), silent = TRUE)
theme_set(theme_classic(base_size = 11))

alpha_file <- file.path(data_dir, "ALPHA", "all_scenario_World.gdx")
scenarios <- c(MITI = "SSP2_600C_2020NDC_NoCC_LandInt_global2", MITI_PROT = "SSP2_protect_600C_2020NDC_NoCC_LandInt_global2")
crops <- c("wht", "rce", "crl", "mze", "str", "sgr", "ocr", "pls", "nut", "vgt", "frt", "stm", "spc")
dm <- c(wht = .87, rce = .87, crl = .885, mze = .86, str = .25, sgr = .25, ocr = .545, pls = .9, nut = .939, vgt = .13, frt = .171, stm = .951, spc = .321)
region_labels <- c(R10AFRICA = "Africa", `R10CHINA+` = "China+", R10EUROPE = "Europe", `R10INDIA+` = "India+",
                   R10LATIN_AM = "Latin America", R10MIDDLE_EAST = "Middle East", R10NORTH_AM = "North America",
                   R10PAC_OECD = "Pacific OECD", R10REF_ECON = "Reforming economies", R10REST_ASIA = "Rest of Asia")
col_lost <- "#C75C40"
col_gained <- "#2166AC"
years <- seq(2030, 2100, 10)

region_map <- rgdx.set(file.path(data_dir, "ALPHA", "AGMIP_all_scenario.gdx"), "cty_reg_map") %>%
  transmute(country = as.character(cty), region = as.character(reg)) %>%
  filter(region %in% names(region_labels)) %>% distinct(country, .keep_all = TRUE)

read_scen <- function(symbol, cols) {
  x <- rgdx.param(alpha_file, symbol)
  names(x) <- c("scenario", cols, "value")
  x %>% filter(scenario %in% scenarios) %>%
    mutate(state = names(scenarios)[match(scenario, scenarios)], year = as.integer(as.character(year)), across(any_of(c("crop", "basin", "country")), as.character)) %>%
    select(-scenario)
}

# production by basin (Mt DM)
basin <- read_scen("qsBas_load", c("crop", "basin", "country", "year")) %>%
  filter(year %in% years, crop %in% crops) %>%
  group_by(state, basin, country, year) %>% summarise(prod = sum(value * dm[crop]) / 1000, .groups = "drop") %>%
  pivot_wider(names_from = state, values_from = prod, values_fill = 0) %>%
  mutate(change = MITI_PROT - MITI) %>%
  left_join(region_map, by = "country")

# 1 production lost and gained by region
by_region <- basin %>% filter(year == target_year, !is.na(region)) %>%
  group_by(region) %>%
  summarise(lost = sum(change[change < 0]), gained = sum(change[change > 0]), net = sum(change), .groups = "drop") %>%
  mutate(label = factor(region_labels[region], region_labels[region][order(net)]))
write.csv(by_region, file.path(output_dir, "fig1_production_moved_by_region.csv"), row.names = FALSE)
fig1 <- ggplot(by_region) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
  geom_col(aes(label, lost, fill = "Lost in the region's basins"), width = .6) +
  geom_col(aes(label, gained, fill = "Gained in the region's basins"), width = .6) +
  geom_point(aes(label, net, shape = "Net"), size = 2.6) +
  coord_flip() +
  scale_fill_manual(values = c(`Lost in the region's basins` = col_lost, `Gained in the region's basins` = col_gained),
                    breaks = c("Lost in the region's basins", "Gained in the region's basins"), name = NULL) +
  scale_shape_manual(values = c(Net = 18), name = NULL) +
  labs(x = NULL, y = "Crop production, protection minus no protection (Mt DM per year)",
       title = sprintf("Where protection moves crop production, %d", target_year)) +
  theme(legend.position = "bottom")
ggsave(file.path(output_dir, "fig1_production_moved_by_region.png"), fig1, width = 7, height = 4.6, dpi = 220, bg = "white")

# 2 world production lost and gained over time
over_time <- basin %>% group_by(year) %>%
  summarise(`Lost where protection blocks expansion` = -sum(change[change < 0]), `Grown elsewhere instead` = sum(change[change > 0]),
            `Net loss` = -sum(change), .groups = "drop") %>%
  pivot_longer(-year, names_to = "part", values_to = "value") %>%
  mutate(part = factor(part, c("Lost where protection blocks expansion", "Grown elsewhere instead", "Net loss")))
write.csv(over_time, file.path(output_dir, "fig2_production_moved_over_time.csv"), row.names = FALSE)
fig2 <- ggplot(over_time, aes(year, value, colour = part)) +
  geom_line(linewidth = .9) +
  geom_point(size = 1.8) +
  scale_colour_manual(values = c(`Lost where protection blocks expansion` = col_lost, `Grown elsewhere instead` = col_gained, `Net loss` = "grey30"), name = NULL) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = NULL, y = "Crop production (Mt DM per year)", title = "World crop production moved by protection") +
  theme(legend.position = "bottom", legend.direction = "vertical")
ggsave(file.path(output_dir, "fig2_production_moved_over_time.png"), fig2, width = 6.2, height = 4.6, dpi = 220, bg = "white")

# 3 change in net imports of crops by region (imports - exports)
trade <- read_scen("qm_load", c("crop", "country", "year")) %>% rename(imports = value) %>%
  full_join(read_scen("qe_load", c("crop", "country", "year")) %>% rename(exports = value), by = c("state", "crop", "country", "year")) %>%
  filter(year == target_year, crop %in% crops) %>%
  mutate(across(c(imports, exports), ~ coalesce(.x, 0)), net = (imports - exports) * dm[crop] / 1000) %>%
  left_join(region_map, by = "country") %>% filter(!is.na(region)) %>%
  group_by(region, state) %>% summarise(net = sum(net), .groups = "drop") %>%
  pivot_wider(names_from = state, values_from = net) %>%
  mutate(change = MITI_PROT - MITI, label = factor(region_labels[region], region_labels[region][order(change)]))
write.csv(trade, file.path(output_dir, "fig3_net_imports_change.csv"), row.names = FALSE)
fig3 <- ggplot(trade, aes(label, change, fill = change > 0)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
  geom_col(width = .6) +
  coord_flip() +
  scale_fill_manual(values = c(`TRUE` = col_lost, `FALSE` = col_gained), labels = c(`TRUE` = "Imports more", `FALSE` = "Imports less or exports more"), name = NULL) +
  labs(x = NULL, y = "Net imports of crops, protection minus no protection (Mt DM per year)",
       title = sprintf("Who buys the displaced production, %d", target_year)) +
  theme(legend.position = "bottom")
ggsave(file.path(output_dir, "fig3_net_imports_change.png"), fig3, width = 7, height = 4.6, dpi = 220, bg = "white")

# 4 change in natural land (natural forest + other natural land) by region
land <- bind_rows(lapply(c("qlPrimf_load", "qlSecdf_load", "qlNat_load"), function(s) read_scen(s, c("basin", "country", "year")))) %>%
  filter(year == target_year) %>%
  left_join(region_map, by = "country") %>% filter(!is.na(region)) %>%
  group_by(region, state) %>% summarise(natural = sum(value) / 1000, .groups = "drop") %>%
  pivot_wider(names_from = state, values_from = natural) %>%
  mutate(change = MITI_PROT - MITI, label = factor(region_labels[region], region_labels[region][order(change)]))
write.csv(land, file.path(output_dir, "fig4_natural_land_change.csv"), row.names = FALSE)
fig4 <- ggplot(land, aes(label, change, fill = change > 0)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
  geom_col(width = .6) +
  coord_flip() +
  scale_fill_manual(values = c(`TRUE` = col_gained, `FALSE` = col_lost), labels = c(`TRUE` = "More natural land kept", `FALSE` = "More natural land converted"), name = NULL) +
  labs(x = NULL, y = "Natural land, protection minus no protection (Mha)",
       title = sprintf("Where natural land is kept and where it is lost, %d", target_year),
       subtitle = "Natural forest and other natural land") +
  theme(legend.position = "bottom")
ggsave(file.path(output_dir, "fig4_natural_land_change.png"), fig4, width = 7, height = 4.6, dpi = 220, bg = "white")
