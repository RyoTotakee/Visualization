# Common settings and data readers for the main figures (prog/main/figure_*.R).
# These scripts do not use Visualization.R or any file written by other scripts: every input is read from
# data/<DATA_VERSION>/ (AIM-PLUM Mergedcomparison.gdx and NetCDF maps, AIM-ALPHA all_scenario_World.gdx and
# AGMIP_all_scenario.gdx, AIM-PLUM input data, basin boundaries).
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
  library(patchwork)
  library(gdxrrw)
})

main_script <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))
project_dir <- dirname(dirname(dirname(main_script)))
data_version <- Sys.getenv("DATA_VERSION", "261215")
data_dir <- file.path(project_dir, "data", data_version)
main_output_dir <- file.path(project_dir, "output", paste0("publication_figures_", data_version), "main")
main_data_dir <- file.path(main_output_dir, "data")
dir.create(main_data_dir, showWarnings = FALSE, recursive = TRUE)
igdx(path.expand("~/gams39.3_linux_x64_64_sfx"), silent = TRUE)
theme_set(theme_classic(base_size = 11))

plum_file <- file.path(data_dir, "PLUM", "Mergedcomparison.gdx")
alpha_file <- file.path(data_dir, "ALPHA", "all_scenario_World.gdx")
agmip_file <- file.path(data_dir, "ALPHA", "AGMIP_all_scenario.gdx")

# Scenario names in the model outputs (the IntTool suffix _LandInt_global2 is the last iteration).
scenario_names <- c(
  BAU = "SSP2_BaU_NoCC_LandInt_global2", PROT = "SSP2_protect_BaU_NoCC_LandInt_global2",
  MITI = "SSP2_600C_2020NDC_NoCC_LandInt_global2", MITI_PROT = "SSP2_protect_600C_2020NDC_NoCC_LandInt_global2"
)
# R10 regions in the order of the R5 groups: OECD, REF, ASIA, MAF, LAM. Figures show regions in this order.
r10_labels <- c(
  R10NORTH_AM = "North America", R10EUROPE = "Europe", R10PAC_OECD = "Pacific OECD", R10REF_ECON = "Reforming economies",
  `R10CHINA+` = "China+", `R10INDIA+` = "India+", R10REST_ASIA = "Rest of Asia", R10MIDDLE_EAST = "Middle East",
  R10AFRICA = "Africa", R10LATIN_AM = "Latin America"
)

# Filtered read of a GDX parameter: one character vector of labels per dimension, returned as a long table.
read_gdx_filtered <- function(file, symbol, labels, columns) {
  array <- rgdx(file, list(name = symbol, form = "full", uels = labels), squeeze = FALSE)
  values <- as.data.frame.table(array$val, responseName = "value", stringsAsFactors = FALSE)
  names(values) <- c(columns, "value")
  values %>% mutate(value = as.numeric(value))
}
# AIM-PLUM IAMC variables (Mha for land) by scenario key, geography, variable and year.
read_plum <- function(keys, geographies, variables, years) {
  read_gdx_filtered(plum_file, "IAMCTempwoU",
                    list(unname(scenario_names[keys]), geographies, variables, as.character(years)),
                    c("scenario", "geography", "variable", "year")) %>%
    mutate(scenario = names(scenario_names)[match(scenario, scenario_names)], year = as.integer(year))
}
# AgMIP aggregates of AIM-ALPHA by scenario key, region, variable, item and unit for one year.
read_agmip <- function(symbol, keys, regions, variables, items, units, year = 2100) {
  read_gdx_filtered(agmip_file, symbol,
                    list(unname(scenario_names[keys]), regions, variables, items, units, as.character(year)),
                    c("scenario", "region", "variable", "item", "unit", "year")) %>%
    mutate(scenario = names(scenario_names)[match(scenario, scenario_names)])
}
# =====================================================================================================
# Mapping and aggregation: AIM-PLUM basins -> countries -> AIM-ALPHA R10 regions
# =====================================================================================================
# Country and regional values of AIM-PLUM are not taken from its own country or regional geographies:
#   - The AIM-PLUM geography "NAM" is North America, not Namibia, so country codes are ambiguous.
#   - The AIM-PLUM R10 aggregates use another country-to-region mapping than AIM-ALPHA (for example,
#     its R10INDIA+ holds India only), so they do not match the AIM-ALPHA (AgMIP) regions.
# Instead, AIM-PLUM values are read for every basin geography (COUNTRY_BASIN, from Basin_Boundary),
# summed by the country code of the basin, and the countries are summed to R10 regions with the AIM-ALPHA
# country-to-region mapping (cty_reg_map in AGMIP_all_scenario.gdx). World values are AIM-PLUM's WLD.

# Basin geographies of AIM-PLUM and the country (ISO code) each basin belongs to.
read_basin_keys <- function() {
  sf::st_read(file.path(data_dir, "Basin_Boundary", "Basin_Boundary.shp"), quiet = TRUE) %>%
    sf::st_drop_geometry() %>%
    transmute(country = as.character(ISO_A3), basin = as.character(Basin),
              geography = paste(ISO_A3, Basin, sep = "_")) %>%
    distinct()
}
# Country-to-R10 mapping of AIM-ALPHA (each country belongs to one R10 region). The mapping of the data versions up to
# 261215 has no R10 region for ALB and CZE (Europe) or for ATG, LCA and VCT (Latin America); these countries are added.
read_country_r10 <- function() {
  rgdx.set(agmip_file, "cty_reg_map") %>%
    transmute(country = as.character(cty), r10 = as.character(reg)) %>%
    filter(grepl("^R10", r10)) %>%
    bind_rows(tibble(country = c("ALB", "CZE", "ATG", "LCA", "VCT"),
                     r10 = c("R10EUROPE", "R10EUROPE", "R10LATIN_AM", "R10LATIN_AM", "R10LATIN_AM"))) %>%
    distinct(country, .keep_all = TRUE)
}
# AIM-PLUM variables by country: the sum over the basins of each country.
read_plum_by_country <- function(keys, variables, years) {
  basin_keys <- read_basin_keys()
  read_plum(keys, basin_keys$geography, variables, years) %>%
    inner_join(basin_keys %>% select(geography, country), by = "geography") %>%
    group_by(scenario, country, variable, year) %>%
    summarise(value = sum(value), .groups = "drop")
}
# Country values summed to the AIM-ALPHA R10 regions; countries without a region mapping are dropped.
aggregate_to_r10 <- function(country_values) {
  country_values %>%
    inner_join(read_country_r10(), by = "country") %>%
    group_by(across(-c(country, value))) %>%
    summarise(value = sum(value), .groups = "drop")
}
# =====================================================================================================

save_main_figure <- function(plot, name, width, height, dpi = 300) {
  ggsave(file.path(main_output_dir, paste0(name, ".png")), plot, width = width, height = height, units = "in",
         dpi = dpi, bg = "white", limitsize = FALSE)
  ggsave(file.path(main_output_dir, paste0(name, ".pdf")), plot, width = width, height = height, units = "in",
         device = cairo_pdf, bg = "white", limitsize = FALSE)
}
panel_theme <- theme(
  plot.tag = element_text(face = "bold", size = 14),
  strip.background = element_blank(),
  strip.text = element_text(face = "bold"),
  panel.grid.major.y = element_line(colour = "grey90", linewidth = 0.3),
  legend.position = "bottom"
)
