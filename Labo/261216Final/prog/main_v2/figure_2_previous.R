#!/usr/bin/env Rscript
# Figure 2: reallocation of cropland and land-use transitions when protected areas are added under mitigation
# (MITI_PROT - MITI, 2100), from the AIM-PLUM 0.5-degree land-cover maps. Same method as the old Figure 3 of
# Visualization.R, with BAU added to panel b.
#   a: grid cells coloured by the dominant cropland change (cropland to planted forest, to bioenergy, to other land,
#      or additional cropland); cells whose largest change is at most 0.1 percentage points are "unchanged".
#   b: world land area by class in BAU, MITI and MITI_PROT.
#   c: land-use transitions between MITI and MITI_PROT, matched within each grid cell.
# Land classes (AIM-PLUM LC_area_share): 1 cropland (incl. fallow), 2 bioenergy cropland, 3 pasture,
# 4 natural forest, 5 planted forest, 6-8 restored or abandoned land, 9 other natural land.
# Protected natural land: the protection target of each cell (BAU and MITI: target_bau; MITI_PROT: the larger of
# target_bau and target_protect), applied to natural forest and other natural land of the cell.
# No regional or country aggregation is used in this figure (grid cells and the world only).
#   DATA_VERSION=261211 Rscript prog/main/figure_2.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "main_common.R"))
suppressPackageStartupMessages({
  library(terra)
  library(sf)
  library(scales)
  library(ggrepel)
})
target_year <- 2100L
grid_states <- c(BAU = "BAU", MITI = "MITI", MITI_PROT = "MITI_PROT")
nc_file <- function(key) file.path(data_dir, "PLUM", "nc", paste0("AIM-LUmap_", scenario_names[[key]], ".nc"))
grid_years <- c(2005L, 2010L, seq(2020L, 2100L, by = 10L))
grid_layer_names <- function(classes, year) paste0("LC_area_share_lc_class=", classes, "_", match(year, grid_years))

# Styles of the old Figure 3.
theme_pub <- function(base_size = 8.5) {
  theme_classic(base_size = base_size, base_family = "sans") +
    theme(axis.title = element_text(colour = "black"), axis.text = element_text(colour = "black"),
          plot.title = element_text(face = "bold", size = rel(1.02), hjust = 0),
          strip.background = element_blank(), strip.text = element_text(face = "bold", colour = "black"),
          legend.title = element_text(face = "bold"), legend.key.height = unit(3.2, "mm"),
          legend.key.width = unit(5.0, "mm"), panel.grid.major.y = element_line(colour = "grey90", linewidth = .25),
          panel.grid.minor = element_blank(), plot.margin = margin(4, 5, 4, 5))
}
theme_map <- function(base_size = 8.5) {
  theme_void(base_size = base_size, base_family = "sans") +
    theme(plot.title = element_text(face = "bold", size = rel(1.02), hjust = 0),
          strip.text = element_text(face = "bold", colour = "black"), legend.title = element_text(face = "bold"),
          legend.position = "bottom", plot.margin = margin(3, 3, 3, 3))
}
small_map_tag_theme <- theme(plot.tag = element_text(face = "bold", size = 8, colour = "black"),
                             plot.tag.position = c(0, 1), plot.title = element_text(margin = margin(l = 11)))
world_sf <- rnaturalearth::ne_countries(scale = "small", returnclass = "sf") %>% filter(admin != "Antarctica")
coord_world_no_antarctica <- function() coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE)

# Grid inputs ------------------------------------------------------------------------------

pixel_area <- rast(nc_file("MITI"), subds = "pixel_area")
reference_layers <- rast(nc_file("MITI"), subds = "LC_area_share")
land_mask <- app(reference_layers[[grep(paste0("_", match(target_year, grid_years), "$"), names(reference_layers), value = TRUE)]],
                 sum, na.rm = TRUE)
land_mask[land_mask <= 0] <- NA
to_map_data <- function(x, value_name) {
  data <- as.data.frame(mask(x, land_mask), xy = TRUE, na.rm = TRUE)
  names(data)[[3]] <- value_name
  data
}
read_class_grid <- function(key, classes) {
  selected <- rast(nc_file(key), subds = "LC_area_share")[[grid_layer_names(unname(classes), target_year)]]
  names(selected) <- names(classes)
  selected
}

# Protection targets of AIM-PLUM by grid cell (pre-cap targets, as in the old Figure 3).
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

# Panel a: dominant cropland change, MITI_PROT - MITI ------------------------------------------

map_classes <- c(food = 1L, bio = 2L, planted_forest = 5L)
grid_011 <- read_class_grid("MITI", map_classes)
grid_111 <- read_class_grid("MITI_PROT", map_classes)
food_delta <- grid_111[["food"]] - grid_011[["food"]]
bio_delta <- grid_111[["bio"]] - grid_011[["bio"]]
forest_delta <- grid_111[["planted_forest"]] - grid_011[["planted_forest"]]
food_loss <- ifel(food_delta < 0, -food_delta, 0)
food_gain <- ifel(food_delta > 0, food_delta, 0)
bio_gain <- ifel(bio_delta > 0, bio_delta, 0)
forest_gain <- ifel(forest_delta > 0, forest_delta, 0)
# Cropland loss in a cell is attributed to planted forest and bioenergy in proportion to their gains in the cell;
# the rest of the loss is "cropland to other".
destination_gain <- bio_gain + forest_gain
matched_food_loss <- ifel(destination_gain > 0, ifel(food_loss < destination_gain, food_loss, destination_gain), 0)
signals <- c(ifel(destination_gain > 0, matched_food_loss * forest_gain / destination_gain, 0),
             ifel(destination_gain > 0, matched_food_loss * bio_gain / destination_gain, 0),
             food_loss - matched_food_loss,
             food_gain)
names(signals) <- c("cropland_to_forest", "cropland_to_bioenergy", "other_cropland_decline", "cropland_expansion")
signal_labels <- c(cropland_to_forest = "Cropland → planted forest", cropland_to_bioenergy = "Cropland → bioenergy",
                   other_cropland_decline = "Cropland → Other", cropland_expansion = "Additional cropland")
signal_colours <- c(cropland_to_forest = "#1B9E77", cropland_to_bioenergy = "#D95F02",
                    other_cropland_decline = "#666666", cropland_expansion = "#377EB8")
signal_pp <- mask(signals * 100, land_mask)
positive_values <- values(signal_pp, mat = TRUE)
positive_values <- positive_values[is.finite(positive_values) & positive_values > 0]
# The colour of every class saturates at the 98th percentile of all positive cell changes.
display_limit <- unname(quantile(positive_values, .98, na.rm = TRUE))
signal_values <- as.data.frame(signal_pp, xy = TRUE, na.rm = FALSE)
signal_matrix <- as.matrix(signal_values[, names(signals)])
signal_matrix[!is.finite(signal_matrix)] <- 0
dominant_signal <- names(signals)[max.col(signal_matrix, ties.method = "first")]
dominant_value <- apply(signal_matrix, 1, max)
material <- dominant_value > .1
stable_colour <- "#F2E3C6"
stable_cropland <- mask(ifel((grid_011[["food"]] >= .01 | grid_111[["food"]] >= .01) & abs(food_delta * 100) <= .1, 1, NA),
                        land_mask)
stable_data <- to_map_data(stable_cropland, "stable") %>% filter(stable == 1)
gradient <- function(signal, value) {
  palette <- grDevices::colorRampPalette(c("#FAFAFA", signal_colours[[signal]]))(101)
  palette[pmax(1L, pmin(101L, floor(sqrt(pmin(value / display_limit, 1)) * 100) + 1L))]
}
fill <- rep(NA_character_, nrow(signal_values))
for (signal in names(signals)) {
  selected <- material & dominant_signal == signal
  fill[selected] <- gradient(signal, dominant_value[selected])
}
map_data <- signal_values %>%
  transmute(x, y, dominant_signal = if_else(material, dominant_signal, NA_character_),
            dominant_change_pp = if_else(material, dominant_value, NA_real_), fill_colour = fill) %>%
  filter(!is.na(fill_colour))
write_csv(bind_rows(map_data %>% select(x, y, dominant_signal, dominant_change_pp),
                    stable_data %>% transmute(x, y, dominant_signal = "stable_cropland", dominant_change_pp = 0)),
          file.path(main_data_dir, "figure_2a.csv.gz"))
panel_a <- ggplot() +
  geom_tile(data = stable_data, aes(x, y), width = .5, height = .5, fill = stable_colour) +
  geom_tile(data = map_data, aes(x, y, fill = fill_colour), width = .5, height = .5) +
  geom_sf(data = world_sf, fill = NA, colour = "grey25", linewidth = .12, inherit.aes = FALSE) +
  scale_fill_identity() +
  coord_world_no_antarctica() +
  labs(title = sprintf("MITI_PROT − MITI (%d)", target_year), tag = "a") +
  theme_map(7.8) + small_map_tag_theme

legend_signals <- c(names(signals), "stable_cropland")
legend_labels <- c(signal_labels, stable_cropland = "Unchanged cropland (≤0.1 pp)")
legend_data <- expand_grid(signal = factor(legend_signals, levels = rev(legend_signals)),
                           change_pp = seq(0, display_limit, length.out = 101)) %>%
  mutate(signal_id = as.character(signal),
         fill_colour = mapply(function(s, v) if (s == "stable_cropland") stable_colour else gradient(s, v),
                              signal_id, change_pp, USE.NAMES = FALSE),
         signal_label = factor(unname(legend_labels[signal_id]), levels = unname(legend_labels[rev(legend_signals)])))
legend_breaks <- pretty(c(0, display_limit), n = 3)
legend_breaks <- c(legend_breaks[legend_breaks < .85 * display_limit], display_limit)
panel_legend <- ggplot(legend_data, aes(change_pp, signal_label, fill = fill_colour)) +
  geom_tile() +
  scale_fill_identity() +
  scale_x_continuous(breaks = legend_breaks,
                     labels = c(label_number(accuracy = 1)(head(legend_breaks, -1)), sprintf("≥%.1f", display_limit)),
                     expand = c(0, 0)) +
  coord_cartesian(clip = "off") +
  labs(x = "Grid-cell land-share change (percentage points)", y = NULL) +
  theme_pub(5.3) +
  theme(panel.grid = element_blank(), axis.title.x = element_text(face = "bold", size = 5.4),
        axis.text.x = element_text(size = 4.9), axis.text.y = element_text(size = 5.8), plot.margin = margin(0, 4, 0, 4))

# Panels b and c: land by class and transitions ----------------------------------------------------

node_classes <- c(cropland = 1L, bioenergy = 2L, pasture = 3L, natural_forest = 4L, planted_forest = 5L,
                  restored_cropland = 6L, restored_pasture = 7L, abandoned_planted_forest = 8L, other_natural = 9L)
node_labels <- c(cropland = "Cropland", bioenergy = "Bioenergy cropland", planted_forest = "Planted forest",
                 pasture = "Pasture", restored = "Restored / abandoned land", natural_forest = "Natural forest",
                 other_natural = "Other natural land", protected = "Protected natural land")
node_colours <- c(cropland = "#D9A400", bioenergy = "#D95F02", planted_forest = "#1B9E77", pasture = "#80B1D3",
                  restored = "#BDB76B", natural_forest = "#006D2C", other_natural = "#A1D99B", protected = "#8C8C8C")
protection_sources <- c("natural_forest", "other_natural")
cells <- as.data.frame(c(read_class_grid("BAU", node_classes), read_class_grid("MITI", node_classes),
                         read_class_grid("MITI_PROT", node_classes), pixel_area,
                         protection_raster(plum_inputs$target_bau),
                         protection_raster(pmax(plum_inputs$target_bau, plum_inputs$target_protect))), na.rm = FALSE)
n_class <- length(node_classes)
share_block <- function(k) { m <- as.matrix(cells[, (k - 1) * n_class + seq_len(n_class)]); m[!is.finite(m)] <- 0
                             colnames(m) <- names(node_classes); m }
shares <- list(BAU = share_block(1), MITI = share_block(2), MITI_PROT = share_block(3))
cell_area <- cells[[3 * n_class + 1]]
protect_bau <- replace_na(cells[[3 * n_class + 2]], 0)
protect_prot <- replace_na(cells[[3 * n_class + 3]], 0)
land_cells <- is.finite(cell_area) & (rowSums(shares$MITI) > 0 | rowSums(shares$MITI_PROT) > 0)
# Area of each node in each cell; protected land is taken from natural forest and other natural land in proportion.
to_node_area <- function(share, protect_share) {
  area <- share[land_cells, ] * cell_area[land_cells]
  nodes <- cbind(area[, c("cropland", "bioenergy", "planted_forest", "pasture")],
                 restored = area[, "restored_cropland"] + area[, "restored_pasture"] + area[, "abandoned_planted_forest"],
                 area[, c("natural_forest", "other_natural")])
  protectable <- rowSums(nodes[, protection_sources])
  protected <- pmin(protect_share[land_cells] * cell_area[land_cells], protectable)
  protected_share <- if_else(protectable > 0, protected / protectable, 0)
  nodes[, protection_sources] <- nodes[, protection_sources] * (1 - protected_share)
  cbind(nodes, protected = protected)
}
node_bau <- to_node_area(shares$BAU, protect_bau)
node_011 <- to_node_area(shares$MITI, protect_bau)
node_111 <- to_node_area(shares$MITI_PROT, protect_prot)
totals <- tibble(node = names(node_labels), BAU = colSums(node_bau)[node], MITI = colSums(node_011)[node],
                 MITI_PROT = colSums(node_111)[node])
write_csv(totals, file.path(main_data_dir, "figure_2b.csv"))
print(as.data.frame(totals), digits = 5)

# Within each cell, every decreasing node is matched to the increasing nodes in proportion to their gains.
node_loss <- pmax(node_011 - node_111, 0)
node_gain <- pmax(node_111 - node_011, 0)
loss_total <- rowSums(node_loss)
gain_total <- rowSums(node_gain)
matched_total <- pmin(loss_total, gain_total)
loss_scale <- if_else(loss_total > 0, matched_total / loss_total, 0)
gain_weight <- if_else(gain_total > 0, 1 / gain_total, 0)
transitions <- t(node_loss * loss_scale) %*% (node_gain * gain_weight)
flows <- as.data.frame(transitions) %>%
  mutate(from = rownames(transitions)) %>%
  pivot_longer(-from, names_to = "to", values_to = "area_mha") %>%
  filter(from != to, area_mha > 0) %>%
  mutate(flow_type = case_when(from == "protected" ~ "from protected land",
                               to == "protected" & from %in% protection_sources ~ "new protection",
                               to == "protected" ~ "other source to protected land",
                               TRUE ~ "land-use change"))
write_csv(flows, file.path(main_data_dir, "figure_2c.csv"))
# Panel c shows land-use changes and other sources to protected land; natural land that becomes protected where it
# is, and land leaving protection, are not drawn.
drawn <- flows %>% filter(flow_type %in% c("land-use change", "other source to protected land")) %>% mutate(flow_id = row_number())
lodes <- drawn %>%
  pivot_longer(c(from, to), names_to = "axis", values_to = "node") %>%
  mutate(axis = factor(axis, levels = c("from", "to")), node = factor(node, levels = names(node_labels)),
         from = factor(drawn$from[flow_id], levels = names(node_labels)))
axis_totals <- bind_rows(drawn %>% group_by(node = from) %>% summarise(area_mha = sum(area_mha), .groups = "drop") %>% mutate(axis = 1L),
                         drawn %>% group_by(node = to) %>% summarise(area_mha = sum(area_mha), .groups = "drop") %>% mutate(axis = 2L))
axis_label <- function(axis, node) {
  lookup <- axis_totals %>% mutate(key = paste(axis, node), label = sprintf("%s (%s)", node_labels[node], number(area_mha, accuracy = 1)))
  unname(lookup$label[match(paste(axis, node), lookup$key)])
}
panel_c <- ggplot(lodes, aes(x = axis, stratum = node, alluvium = flow_id, y = area_mha)) +
  ggalluvial::geom_flow(aes(fill = from), width = .14, alpha = .72, knot.pos = .38) +
  ggalluvial::geom_stratum(aes(fill = node), width = .14, colour = "white", linewidth = .3) +
  geom_text_repel(data = lodes %>% filter(axis == "from"), stat = ggalluvial::StatStratum,
                  aes(label = after_stat(axis_label(1L, as.character(stratum)))), direction = "y", hjust = 1,
                  nudge_x = -.1, xlim = c(NA, 1.9), size = 2.1, segment.size = .2, segment.colour = "grey50",
                  box.padding = .08, min.segment.length = .2) +
  geom_text_repel(data = lodes %>% filter(axis == "to"), stat = ggalluvial::StatStratum,
                  aes(label = after_stat(axis_label(2L, as.character(stratum)))), direction = "y", hjust = 0,
                  nudge_x = .1, xlim = c(2.1, NA), size = 2.1, segment.size = .2, segment.colour = "grey50",
                  box.padding = .08, min.segment.length = .2) +
  scale_fill_manual(values = node_colours, guide = "none") +
  scale_x_discrete(labels = c(from = "MITI", to = "MITI_PROT"), expand = expansion(mult = c(.9, .9))) +
  scale_y_continuous(expand = expansion(mult = c(.01, .04))) +
  coord_cartesian(clip = "off") +
  labs(tag = "c", x = NULL, y = "Land changing use (million ha)") +
  theme_pub(7.8) + small_map_tag_theme +
  theme(panel.grid.major.y = element_blank(), axis.line = element_blank(), axis.ticks = element_blank(),
        axis.text.y = element_blank(), axis.title.y = element_blank(), axis.text.x = element_text(size = 7, face = "bold"))

panel_b <- ggplot(totals %>% pivot_longer(-node, names_to = "scenario", values_to = "area_mha") %>%
                    mutate(node = factor(node, levels = rev(names(node_labels))),
                           scenario = factor(scenario, levels = c("BAU", "MITI", "MITI_PROT"))),
                  aes(scenario, area_mha, fill = node)) +
  geom_col(width = .62, colour = "white", linewidth = .2) +
  scale_fill_manual(values = node_colours, labels = node_labels, name = NULL, breaks = names(node_labels)) +
  scale_y_continuous(labels = label_number(big.mark = ","), expand = expansion(mult = c(0, .03))) +
  labs(tag = "b", x = NULL, y = "Land area (million ha)") +
  theme_pub(7.8) + small_map_tag_theme +
  theme(legend.position = "bottom", legend.text = element_text(size = 5.6), legend.key.height = unit(2.4, "mm"),
        legend.key.width = unit(2.8, "mm"), legend.key.spacing.y = unit(0, "mm"), legend.margin = margin(0, 0, 0, 0),
        legend.box.spacing = unit(1.5, "mm"), panel.grid.major.x = element_blank(),
        axis.text.x = element_text(size = 7, face = "bold")) +
  guides(fill = guide_legend(ncol = 2, byrow = TRUE))

legend_row <- (plot_spacer() | panel_legend | plot_spacer()) + plot_layout(widths = c(.20, .60, .20))
top <- panel_a / legend_row + plot_layout(heights = c(1.95, .45))
bottom <- (panel_b | panel_c) + plot_layout(widths = c(1.25, 2.2))
figure_2 <- wrap_plots(top, bottom, ncol = 1, heights = c(1.0, .9))
save_main_figure(figure_2, "figure_2", 7.2, 7.4, dpi = 600)
cat(sprintf("colour saturation of panel a: %.1f pp\n", display_limit))
