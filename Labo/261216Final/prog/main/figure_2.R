#!/usr/bin/env Rscript
# Figure 2: reallocation of food cropland and land-use transitions when protected areas are added under mitigation
# (MITI_PROT - MITI, 2100), from the AIM-PLUM 0.5-degree land-cover maps.
#   a: grid cells where food cropland changes by more than 1 percentage point of the cell area. Cells where it increases
#      are blue. Cells where it decreases take the colour of the class with the largest increase in the cell:
#      bioenergy cropland, planted forest, protected natural land, pasture, or other land (restored or abandoned land
#      and unprotected natural land; also cells where no class increases). Cells where food cropland covers 1 % of the
#      cell or more in either scenario and changes by 1 percentage point or less are light grey.
#   b: land changing use between MITI and MITI_PROT. Within each grid cell, every decreasing class is matched to the
#      increasing classes in proportion to their gains, and the matched areas are summed over the world. Natural
#      forest and other natural land are merged into natural land before the matching. Natural land that becomes
#      protected where it is, and land leaving protection, are not drawn. Labels give the area leaving (left) and
#      entering (right) each class.
# Land classes (AIM-PLUM LC_area_share): 1 food cropland (incl. fallow), 2 bioenergy cropland, 3 pasture,
# 4 natural forest, 5 planted forest, 6-8 restored or abandoned land, 9 other natural land.
# Protected natural land: the protection target of each cell (MITI: target_bau; MITI_PROT: the larger of target_bau
# and target_protect), applied to natural forest and other natural land of the cell.
#   DATA_VERSION=261215 Rscript prog/main/figure_2.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "main_common.R"))
suppressPackageStartupMessages({
  library(terra)
  library(sf)
  library(scales)
})
target_year <- 2100L
threshold_pp <- 1
nc_file <- function(key) file.path(data_dir, "PLUM", "nc", paste0("AIM-LUmap_", scenario_names[[key]], ".nc"))
grid_years <- c(2005L, 2010L, seq(2020L, 2100L, by = 10L))
grid_layer_names <- function(classes, year) paste0("LC_area_share_lc_class=", classes, "_", match(year, grid_years))
world_sf <- rnaturalearth::ne_countries(scale = "small", returnclass = "sf") %>% filter(admin != "Antarctica")

# 1. Grid inputs ---------------------------------------------------------------------------------

pixel_area <- rast(nc_file("MITI"), subds = "pixel_area")
node_classes <- c(cropland = 1L, bioenergy = 2L, pasture = 3L, natural_forest = 4L, planted_forest = 5L,
                  restored_cropland = 6L, restored_pasture = 7L, abandoned_planted_forest = 8L, other_natural = 9L)
read_class_grid <- function(key) {
  selected <- rast(nc_file(key), subds = "LC_area_share")[[grid_layer_names(unname(node_classes), target_year)]]
  names(selected) <- names(node_classes)
  selected
}

# Protection targets of AIM-PLUM by grid cell.
input_dir <- file.path(data_dir, "InputData")
read_grid_param <- function(gdx, symbol, value_name) {
  x <- rgdx.param(gdx, symbol)
  names(x)[1:2] <- c("G", value_name)
  x %>% transmute(G = as.integer(as.character(G)), !!value_name := as.numeric(.data[[value_name]]))
}
protect_layer <- rgdx.param(file.path(input_dir, "LC_cons_AIM_omit0_v3.gdx"), "LC_cons_AIM_v3")
names(protect_layer) <- c("I", "J", "source", "lc", "value")
protect_layer <- protect_layer %>%
  filter(as.character(source) == "WildArea_KBA_WDPA", as.character(lc) %in% c("FRS", "ONV")) %>%
  group_by(I = as.integer(as.character(I)), J = as.integer(as.character(J))) %>%
  summarise(protect_layer = sum(as.numeric(value)), .groups = "drop")
plum_inputs <- rgdx.set(file.path(input_dir, "data_prep.gdx"), "MAP_GIJ") %>%
  transmute(G = as.integer(as.character(G)), I = as.integer(as.character(I)), J = as.integer(as.character(J))) %>%
  left_join(read_grid_param(file.path(input_dir, "policydata.gdx"), "protect_bs", "protect_bs"), by = "G") %>%
  left_join(protect_layer, by = c("I", "J")) %>%
  left_join(rgdx.param(file.path(input_dir, "ssppopmap.gdx"), "popdens") %>%
              filter(as.character(Y) == "2030", as.character(SSP) == "SSP2") %>%
              transmute(G = as.integer(as.character(G)), popdens = as.numeric(popdens)), by = "G") %>%
  mutate(across(c(protect_bs, protect_layer, popdens), ~ coalesce(.x, 0)),
         target_bau = if_else(popdens < .1, 1, pmin(1, protect_bs)),
         target_protect = if_else(popdens < .1, 1, pmin(1, pmax(protect_bs, protect_layer))))
protection_raster <- function(share) {
  layer <- rast(pixel_area)
  values(layer) <- NA_real_
  layer[cellFromRowCol(layer, plum_inputs$I, plum_inputs$J)] <- share
  layer
}

cells <- as.data.frame(c(read_class_grid("MITI"), read_class_grid("MITI_PROT"), pixel_area,
                         protection_raster(plum_inputs$target_bau),
                         protection_raster(pmax(plum_inputs$target_bau, plum_inputs$target_protect))), na.rm = FALSE)
n_class <- length(node_classes)
share_block <- function(k) { m <- as.matrix(cells[, (k - 1) * n_class + seq_len(n_class)]); m[!is.finite(m)] <- 0
                             colnames(m) <- names(node_classes); m }
share_miti <- share_block(1)
share_prot <- share_block(2)
cell_area <- cells[[2 * n_class + 1]]
protect_bau <- replace_na(cells[[2 * n_class + 2]], 0)
protect_prot <- replace_na(cells[[2 * n_class + 3]], 0)
land_cells <- is.finite(cell_area) & (rowSums(share_miti) > 0 | rowSums(share_prot) > 0)
cell_xy <- xyFromCell(pixel_area, which(land_cells))

# Area of each class in each cell (million ha); protected land is taken from natural forest and other natural land in
# proportion to their areas.
protection_sources <- c("natural_forest", "other_natural")
to_node_area <- function(share, protect_share) {
  area <- share[land_cells, ] * cell_area[land_cells]
  nodes <- cbind(area[, c("cropland", "bioenergy", "planted_forest", "pasture")],
                 restored = area[, "restored_cropland"] + area[, "restored_pasture"] + area[, "abandoned_planted_forest"],
                 area[, protection_sources])
  protectable <- rowSums(nodes[, protection_sources])
  protected <- pmin(protect_share[land_cells] * cell_area[land_cells], protectable)
  protected_share <- if_else(protectable > 0, protected / protectable, 0)
  nodes[, protection_sources] <- nodes[, protection_sources] * (1 - protected_share)
  cbind(nodes, protected = protected)
}
node_miti <- to_node_area(share_miti, protect_bau)
node_prot <- to_node_area(share_prot, protect_prot)
change <- node_prot - node_miti

# 2. Panel a: food cropland map ----------------------------------------------------------------------

category_labels <- c(cropland_gain = "Cropland increases", bioenergy = "Cropland decreases: bioenergy increases most",
                     planted_forest = "Cropland decreases: planted forest increases most",
                     protected = "Cropland decreases: protected natural land increases most",
                     pasture = "Cropland decreases: pasture increases most",
                     other = "Cropland decreases: other land increases most",
                     unchanged = sprintf("Cropland, change ≤%g%% of grid cell", threshold_pp))
category_colours <- c(cropland_gain = "#6A9FCF", bioenergy = "#E39150", planted_forest = "#4FA986",
                      protected = "#6E6E6E", pasture = "#A68BC9", other = "#E8D3A6", unchanged = "grey95")
candidates <- cbind(bioenergy = change[, "bioenergy"], planted_forest = change[, "planted_forest"],
                    protected = change[, "protected"], pasture = change[, "pasture"],
                    other = change[, "restored"] + change[, "natural_forest"] + change[, "other_natural"])
largest <- colnames(candidates)[max.col(candidates, ties.method = "first")]
largest[apply(candidates, 1, max) <= 0] <- "other"
map_cells <- tibble(x = cell_xy[, 1], y = cell_xy[, 2], food_change_mha = change[, "cropland"],
                    food_change_pp = 100 * change[, "cropland"] / cell_area[land_cells],
                    has_cropland = share_miti[land_cells, "cropland"] >= .01 | share_prot[land_cells, "cropland"] >= .01) %>%
  mutate(category = case_when(abs(food_change_pp) > threshold_pp & food_change_mha > 0 ~ "cropland_gain",
                              abs(food_change_pp) > threshold_pp ~ largest,
                              has_cropland ~ "unchanged",
                              TRUE ~ NA_character_)) %>%
  filter(!is.na(category)) %>%
  mutate(category = factor(category, levels = names(category_labels)))
write_csv(map_cells %>% select(x, y, category, food_change_pp), file.path(main_data_dir, "figure_2a.csv.gz"))
map_summary <- tibble(x = cell_xy[, 1], food_change_mha = change[, "cropland"],
                      food_change_pp = 100 * change[, "cropland"] / cell_area[land_cells], largest = largest) %>%
  filter(food_change_mha != 0) %>%
  mutate(category = if_else(food_change_mha > 0, "cropland_gain", largest)) %>%
  group_by(category) %>%
  summarise(cells_drawn = sum(abs(food_change_pp) > threshold_pp), cropland_change_mha = sum(food_change_mha),
            drawn_share = sum(food_change_mha[abs(food_change_pp) > threshold_pp]) / sum(food_change_mha), .groups = "drop")
print(as.data.frame(map_summary), digits = 3)

panel_a_map <- ggplot() +
  geom_tile(data = map_cells, aes(x, y, fill = I(unname(category_colours[as.character(category)]))), width = .5, height = .5) +
  geom_sf(data = world_sf, fill = NA, colour = "grey30", linewidth = .1) +
  coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE) +
  theme_void(base_size = 7.8) + theme(plot.margin = margin(0, 3, 0, 3))
legend_items <- tibble(item = factor(names(category_labels), levels = names(category_labels)),
                       column = c(1, 1, 1, 1, 2.1, 2.1, 2.1), row = c(4, 3, 2, 1, 4, 3, 2))
panel_a_legend <- ggplot(legend_items) +
  geom_tile(aes(column, row, fill = I(unname(category_colours[as.character(item)]))), width = .07, height = .7,
            colour = "grey40", linewidth = .2) +
  geom_text(aes(column + .05, row, label = unname(category_labels[as.character(item)])), hjust = 0, size = 2.7) +
  scale_x_continuous(limits = c(.95, 3), expand = c(0, 0)) +
  scale_y_continuous(limits = c(.5, 4.5), expand = c(0, 0)) +
  theme_void()
panel_a <- wrap_elements(full = panel_a_map) / panel_a_legend + plot_layout(heights = c(1, .22))

# 3. Panel b: land-use transitions -------------------------------------------------------------------

merged_labels <- c(cropland = "Cropland", bioenergy = "Bioenergy\ncropland", planted_forest = "Planted forest",
                   pasture = "Pasture", natural = "Natural land", restored = "Restored /\nabandoned land",
                   protected = "Protected\nnatural land")
merged_colours <- c(cropland = "#6A9FCF", bioenergy = "#E39150", planted_forest = "#4FA986", pasture = "#A68BC9",
                    natural = "#B5D29B", restored = "#E8D3A6", protected = "#6E6E6E")
merge_nodes <- function(m) cbind(m[, c("cropland", "bioenergy", "planted_forest", "pasture")],
                                 natural = m[, "natural_forest"] + m[, "other_natural"], m[, c("restored", "protected")])
merged_miti <- merge_nodes(node_miti)
merged_prot <- merge_nodes(node_prot)
loss <- pmax(merged_miti - merged_prot, 0)
gain <- pmax(merged_prot - merged_miti, 0)
loss_scale <- if_else(rowSums(loss) > 0, pmin(rowSums(loss), rowSums(gain)) / rowSums(loss), 0)
gain_weight <- if_else(rowSums(gain) > 0, 1 / rowSums(gain), 0)
transitions <- t(loss * loss_scale) %*% (gain * gain_weight)
flows <- as.data.frame(transitions) %>%
  mutate(from = rownames(transitions)) %>%
  pivot_longer(-from, names_to = "to", values_to = "area_mha") %>%
  filter(from != to, area_mha > 0, from != "protected", !(to == "protected" & from == "natural")) %>%
  mutate(flow_id = row_number())
write_csv(flows %>% select(from, to, area_mha), file.path(main_data_dir, "figure_2b.csv"))
print(as.data.frame(flows %>% select(-flow_id) %>% pivot_wider(names_from = to, values_from = area_mha)), digits = 3)
lodes <- flows %>%
  mutate(receiving = factor(to, levels = names(merged_labels))) %>%
  pivot_longer(c(from, to), names_to = "axis", values_to = "node") %>%
  mutate(axis = factor(axis, levels = c("from", "to")), node = factor(node, levels = names(merged_labels)))
axis_totals <- bind_rows(flows %>% group_by(node = from) %>% summarise(area_mha = sum(area_mha), .groups = "drop") %>% mutate(axis = 1L),
                         flows %>% group_by(node = to) %>% summarise(area_mha = sum(area_mha), .groups = "drop") %>% mutate(axis = 2L))
axis_label <- function(axis, node) {
  lookup <- axis_totals %>% mutate(key = paste(axis, node), label = sprintf("%s (%s)", merged_labels[node], number(area_mha, accuracy = 1)))
  unname(lookup$label[match(paste(axis, node), lookup$key)])
}
panel_b <- ggplot(lodes, aes(x = axis, stratum = node, alluvium = flow_id, y = area_mha)) +
  ggalluvial::geom_flow(aes(fill = receiving), width = .14, alpha = .72, knot.pos = .38) +
  ggalluvial::geom_stratum(aes(fill = node), width = .14, colour = "white", linewidth = .3) +
  geom_text(data = lodes %>% filter(axis == "from"), stat = ggalluvial::StatStratum,
            aes(label = after_stat(axis_label(1L, as.character(stratum)))), hjust = 1, nudge_x = -.1, size = 2.6, lineheight = .9) +
  geom_text(data = lodes %>% filter(axis == "to"), stat = ggalluvial::StatStratum,
            aes(label = after_stat(axis_label(2L, as.character(stratum)))), hjust = 0, nudge_x = .1, size = 2.6, lineheight = .9) +
  scale_fill_manual(values = merged_colours, guide = "none") +
  scale_x_discrete(labels = c(from = "MITI", to = "MITI_PROT"), expand = expansion(mult = c(1.1, 1.15))) +
  scale_y_continuous(expand = expansion(mult = c(.01, .02))) +
  coord_cartesian(clip = "off") +
  labs(x = NULL, y = NULL) +
  theme_classic(base_size = 7.8) +
  theme(axis.line = element_blank(), axis.ticks = element_blank(), axis.text.y = element_blank(),
        axis.text.x = element_text(size = 8, face = "bold", colour = "black"))

figure_2 <- (wrap_elements(full = panel_a) | panel_b) + plot_layout(widths = c(2, 1)) +
  plot_annotation(tag_levels = "a") & theme(plot.tag = element_text(face = "bold", size = 10))
save_main_figure(figure_2, "figure_2", 11, 4.6, dpi = 500)
