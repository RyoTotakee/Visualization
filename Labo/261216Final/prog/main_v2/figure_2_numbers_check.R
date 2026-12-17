source("prog/main/main_common.R")
suppressPackageStartupMessages({library(terra); library(sf)})
sf_use_s2(FALSE)
nc <- file.path(data_dir, "PLUM", "nc", paste0("AIM-LUmap_", scenario_names[["MITI"]], ".nc"))
pa <- rast(nc, subds = "pixel_area")
cat("pixel_area units:", units(pa), " global sum:", global(pa, "sum", na.rm = TRUE)[[1]], "\n")
a <- read_csv(file.path(main_data_dir, "figure_2a.csv.gz"), show_col_types = FALSE)
a$area <- terra::extract(pa, as.matrix(a[, c("x", "y")]))[[1]]
print(a %>% group_by(category) %>% summarise(n = n(), cell_area = sum(area), food_change = sum(food_change_pp / 100 * area)) %>% as.data.frame, digits = 4)
# country / R10 of each cell
ctry <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf") %>% select(iso_a3 = adm0_a3, subregion, continent)
pts <- st_as_sf(a, coords = c("x", "y"), crs = 4326)
j <- st_join(pts, ctry, join = st_intersects) %>% st_drop_geometry()
print(j %>% filter(category != "unchanged") %>% group_by(subregion) %>%
  summarise(gain = sum(pmax(food_change_pp, 0) / 100 * area), loss = sum(pmin(food_change_pp, 0) / 100 * area),
            net = gain + loss, n_loss = sum(food_change_pp < 0), .groups = "drop") %>% arrange(net) %>% as.data.frame, digits = 3)
print(j %>% filter(food_change_pp < 0) %>% count(subregion, category) %>% tidyr::pivot_wider(names_from = category, values_from = n, values_fill = 0) %>% as.data.frame)
b <- read_csv(file.path(main_data_dir, "figure_2b.csv"), show_col_types = FALSE)
cat("\nleaving:\n"); print(b %>% group_by(from) %>% summarise(out = sum(area_mha)) %>% as.data.frame, digits = 4)
cat("entering:\n"); print(b %>% group_by(to) %>% summarise(inn = sum(area_mha)) %>% as.data.frame, digits = 4)
cat("total moved:", sum(b$area_mha), "\n")
