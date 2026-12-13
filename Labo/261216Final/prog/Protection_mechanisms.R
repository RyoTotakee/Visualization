#!/usr/bin/env Rscript
# How protection (MITI_PROT - MITI, 2100) acts on crop supply, as three simple figures:
# world food-crop effective yield split into the change within crop x basin units and the move of area among them,
# crop area change by region, and country cropland rent change against the additional protected share.
suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(patchwork)
  library(gdxrrw)
  library(ggrepel)
})

script_path <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))
project_dir <- dirname(dirname(script_path))
data_version <- Sys.getenv("DATA_VERSION", "261209")
data_dir <- file.path(project_dir, "data", data_version)
output_root <- file.path(project_dir, "output", paste0("publication_figures_", data_version))
source_dir <- file.path(output_root, "source_data")
dir.create(file.path(output_root, "scenario_messages"), showWarnings = FALSE, recursive = TRUE)
igdx(path.expand("~/gams39.3_linux_x64_64_sfx"), silent = TRUE)
theme_set(theme_classic(base_size = 10))
save_figure <- function(plot, name, width, height) {
  ggsave(file.path(output_root, "scenario_messages", paste0(name, ".png")), plot, width = width, height = height, units = "in", dpi = 220, bg = "white")
  ggsave(file.path(output_root, "scenario_messages", paste0(name, ".pdf")), plot, width = width, height = height, units = "in", device = cairo_pdf, bg = "white")
}
sparse <- function(file, symbol, filters, columns) {
  x <- rgdx(file, list(name = symbol, form = "sparse", uels = filters))
  z <- as.data.table(lapply(seq_along(filters), function(i) x$uels[[i]][x$val[, i]]))
  z[, value := x$val[, length(filters) + 1]]
  setnames(z, c(columns, "value"))
  z
}

alpha_file <- file.path(data_dir, "ALPHA", "all_scenario_World.gdx")
scenarios <- c(MITI = "SSP2_600C_2020NDC_NoCC_LandInt_global2", MITI_PROT = "SSP2_protect_600C_2020NDC_NoCC_LandInt_global2")
plum_scenarios <- c(MITI = "SSP2_600C_2020NDC_NoCC_LandInt_global1", MITI_PROT = "SSP2_protect_600C_2020NDC_NoCC_LandInt_global1")
basin_map <- as.data.table(read.table("/home/totake/projects/vm-hpc/IntTool4/Model/ALPHA/AIMALPHA/define/Model/bas_cty.map",
                                      sep = ".", strip.white = TRUE, col.names = c("unit", "country", "basin")))
basins <- unique(basin_map$basin)
countries <- unique(basin_map$country)
crops <- c("wht", "rce", "crl", "mze", "str", "sgr", "ocr", "pls", "nut", "vgt", "frt", "stm", "spc")
region_map <- unique(as.data.table(rgdx.set(file.path(data_dir, "ALPHA", "AGMIP_all_scenario.gdx"), "cty_reg_map"))[
  grepl("^R10", reg), .(country = as.character(cty), region = as.character(reg))], by = "country")
region_labels <- c(R10AFRICA = "Africa", `R10CHINA+` = "China+", R10EUROPE = "Europe", `R10INDIA+` = "India+",
                   R10LATIN_AM = "Latin America", R10MIDDLE_EAST = "Middle East", R10NORTH_AM = "North America",
                   R10PAC_OECD = "Pacific OECD", R10REF_ECON = "Reforming economies", R10REST_ASIA = "Rest of Asia")
state_of <- function(x) names(scenarios)[match(x, scenarios)]
wide_by_state <- function(x, keys) dcast(x[, state := state_of(S)], as.formula(paste(paste(keys, collapse = "+"), "~ state")), value.var = "value", fill = 0)

# shift-share of the food-crop effective yield (kcal per ha) over crop x basin units
calories <- fread(file.path(data_dir, "ALPHA", "calCoef.csv"))
yield <- sparse(alpha_file, "yldBas_load", list(scenarios, crops, basins, countries, "2100"), c("S", "crop", "basin", "country", "year"))
area <- sparse(alpha_file, "qlBas_load", list(scenarios, crops, basins, countries, "2100"), c("S", "crop", "basin", "country", "year"))
units <- merge(wide_by_state(yield, c("crop", "basin", "country")), wide_by_state(area, c("crop", "basin", "country")),
               by = c("crop", "basin", "country"), suffixes = c("_yield", "_area"), all = TRUE)
units <- merge(units, calories[, .(crop = commodity, country, kcal = million_kcal_per_1000t)], by = c("crop", "country"))
for (j in names(units)[sapply(units, is.numeric)]) set(units, which(is.na(units[[j]])), j, 0)
units[, `:=`(e0 = MITI_yield * kcal, e1 = MITI_PROT_yield * kcal)]
units[MITI_PROT_area > 0 & e1 == 0, e1 := e0]
units[MITI_area > 0 & e0 == 0, e0 := e1]
units[, `:=`(s0 = MITI_area / sum(MITI_area), s1 = MITI_PROT_area / sum(MITI_PROT_area))]
world_yield <- units[, sum(s0 * e0)]
units[, `:=`(within = 100 * s0 * (e1 - e0) / world_yield, reallocation = 100 * (s1 - s0) * (e0 - world_yield) / world_yield,
             interaction = 100 * (s1 - s0) * (e1 - e0) / world_yield)]
units <- merge(units, region_map, by = "country", all.x = TRUE)
world_parts <- data.table(
  component = factor(c("Yield within basins", "Cropland moving between basins", "Net change"),
                     c("Yield within basins", "Cropland moving between basins", "Net change")),
  value = c(units[, sum(within)], units[, sum(reallocation + interaction)], units[, sum(within + reallocation + interaction)]))
fwrite(world_parts, file.path(source_dir, "protection_mechanisms_world_yield.csv"))
world_plot <- ggplot(world_parts, aes(component, value, fill = component)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
  geom_col(width = .55) +
  geom_text(aes(label = sprintf("%+.2f%%", value), vjust = ifelse(value >= 0, -0.5, 1.4)), size = 3.5) +
  scale_fill_manual(values = c("Yield within basins" = "#C75C40", "Cropland moving between basins" = "#2166AC", "Net change" = "grey30"), guide = "none") +
  scale_x_discrete(labels = c("Yield within\nbasins", "Cropland moving\nbetween basins", "Net change")) +
  scale_y_continuous(expand = expansion(mult = .15)) +
  labs(x = NULL, y = "World effective crop yield (%)", title = "Protection lowers yields within basins,\nbut moves cropland to higher-yield basins",
       subtitle = "MITI_PROT - MITI, 2100")
save_figure(world_plot, "protection_yield_world", 5, 4.2)

region_moves <- units[!is.na(region), .(area_change = sum(MITI_PROT_area - MITI_area) / 1000,
                                        relative_yield = sum(MITI_area * e0) / sum(MITI_area) / world_yield), by = region]
region_moves[, `:=`(label = region_labels[region], yield_class = fifelse(relative_yield >= 1, "Above world mean", "Below world mean"))]
fwrite(region_moves, file.path(source_dir, "protection_mechanisms_region_moves.csv"))
region_plot <- ggplot(region_moves, aes(reorder(label, area_change), area_change, fill = yield_class)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
  geom_col(width = .65) +
  coord_flip() +
  scale_fill_manual(values = c("Above world mean" = "#2166AC", "Below world mean" = "#D9A400"), name = "Crop yield of the region") +
  labs(x = NULL, y = "Crop area change (Mha)", title = "Where cropland goes when land is protected", subtitle = "MITI_PROT - MITI, 2100") +
  theme(legend.position = "bottom")
save_figure(region_plot, "protection_cropland_regions", 6.2, 4.5)

# country cropland rent against the additional protected share (the overlap of protection with agricultural land is kept in the table)
basin_value <- function(symbol) wide_by_state(sparse(alpha_file, symbol, list(scenarios, basins, countries, "2100"), c("S", "basin", "country", "year")), c("basin", "country"))
cropland <- basin_value("qlCro_load"); pasture <- basin_value("qlPas_load"); planted <- basin_value("qlAfr_load")
total <- basin_value("qlTot_load"); rent <- basin_value("plCro_load")
protected <- sparse(alpha_file, "qlProt_load", list(scenarios, basins, countries, c("primf", "secdf", "range"), "2100"),
                    c("S", "basin", "country", "land", "year"))[, .(value = sum(value)), by = .(S, basin, country)]
protected <- wide_by_state(protected, c("basin", "country"))
room <- sparse(file.path(data_dir, "PLUM", "Mergedcomparison.gdx"), "LANDROOM", list(plum_scenarios[2], basin_map$unit, "2100", "AVAIL"),
               c("S", "unit", "year", "item"))
room <- merge(room, basin_map, by = "unit")[, .(avail_prot = value), by = .(basin, country)]
basin_land <- Reduce(function(x, y) merge(x, y, by = c("basin", "country"), all = TRUE), list(
  cropland[, .(basin, country, cro0 = MITI, cro1 = MITI_PROT)], pasture[, .(basin, country, pas0 = MITI)],
  planted[, .(basin, country, afr0 = MITI)], total[, .(basin, country, land = MITI)],
  rent[, .(basin, country, rent0 = MITI, rent1 = MITI_PROT)], protected[, .(basin, country, prot0 = MITI, prot1 = MITI_PROT)], room))
for (j in names(basin_land)[sapply(basin_land, is.numeric)]) set(basin_land, which(is.na(basin_land[[j]])), j, 0)
basin_land[, `:=`(agri0 = cro0 + pas0 + afr0)][, overlap := pmax(0, agri0 - avail_prot)]
production <- sparse(alpha_file, "qs_load", list(scenarios, crops, countries, "2100"), c("S", "crop", "country", "year"))
production <- merge(production, calories[, .(crop = commodity, country, kcal = million_kcal_per_1000t)], by = c("crop", "country"))
production <- wide_by_state(production[, .(value = sum(value * kcal)), by = .(S, country)], "country")
country_land <- basin_land[, .(land = sum(land), cropland = sum(cro0), additional_protection_pct = 100 * sum(prot1 - prot0) / sum(land),
                              overlap_pct = 100 * sum(overlap) / sum(agri0), rent_change_pct = 100 * (sum(rent1 * cro0) / sum(rent0 * cro0) - 1)),
                           by = country]
country_land <- merge(country_land, production[, .(country, production_change_pct = 100 * (MITI_PROT / MITI - 1), production = MITI)], by = "country")
country_land <- country_land[land > 1000 & cropland > 100 & is.finite(rent_change_pct)]
fwrite(country_land, file.path(source_dir, "protection_mechanisms_country_rent.csv"))
country_land[, label := fifelse(production >= sort(production, decreasing = TRUE)[8] | rent_change_pct > 45 | additional_protection_pct > 40, country, "")]
rent_plot <- ggplot(country_land, aes(additional_protection_pct, rent_change_pct)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
  geom_point(aes(size = production), colour = "grey35", alpha = .5, show.legend = FALSE) +
  geom_text_repel(aes(label = label), size = 3, seed = 1) +
  scale_size_area(max_size = 8) +
  labs(x = "Additional protected area (% of land)", y = "Cropland rent change (%)",
       title = "Cropland rent does not follow the protected share",
       subtitle = sprintf("Countries, MITI_PROT - MITI, 2100 (point size: crop production; Spearman %.2f)",
                          cor(country_land$additional_protection_pct, country_land$rent_change_pct, method = "spearman")))
save_figure(rent_plot, "protection_rent_countries", 6, 4.5)
