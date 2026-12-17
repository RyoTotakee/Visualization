source("prog/main/main_common.R")
suppressPackageStartupMessages(library(sf)); sf_use_s2(FALSE)
raw <- read_csv(file.path(main_data_dir, "figure_3_alpha_basin.csv"), show_col_types = FALSE)
shp <- st_read(file.path(data_dir, "Basin_Boundary", "Basin_Boundary.shp"), quiet = TRUE) %>% st_drop_geometry() %>%
  transmute(country = as.character(ISO_A3), basin = as.character(Basin))
cat("shapefile units:", nrow(distinct(shp)), " rows:", nrow(shp), "\n")
units_alpha <- raw %>% distinct(basin, country)
cat("ALPHA units with any food-crop data:", nrow(units_alpha), "\n")
cat("ALPHA units not in shapefile:", nrow(anti_join(units_alpha, shp, by = c("basin","country"))), "\n")
d <- read_csv(file.path(main_data_dir, "figure_3ab.csv"), show_col_types = FALSE)
miss <- d %>% filter(is.na(mitigation)) %>% select(basin, country)
print(miss %>% left_join(raw %>% filter(variable == "qlBas_load") %>% group_by(basin, country, scenario) %>% summarise(area_kha = sum(value), .groups = "drop") %>%
  pivot_wider(names_from = scenario, values_from = area_kha), by = c("basin","country")) %>% as.data.frame)
