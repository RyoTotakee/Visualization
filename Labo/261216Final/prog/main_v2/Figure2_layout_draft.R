#!/usr/bin/env Rscript
# Draft (not a final figure): layout alternative of Figure 2, cropland reallocation and land-use transitions when
# protected areas are added, 2100, from the AIM-PLUM 0.5-degree land-cover maps.
#   a: grid cells coloured by the dominant cropland change of MITI_PROT - MITI (same as Figure 2a).
#   b: net change of world managed land by class caused by protection, without mitigation (PROT - BAU) and with
#      mitigation (MITI_PROT - MITI). Natural forest, other natural land and protected natural land are not drawn:
#      their changes are mostly the reclassification of natural land as protected.
#   c: land-use transitions of MITI_PROT - MITI by losing class, coloured by the receiving class. Transitions are
#      matched within each grid cell; natural land that becomes protected where it is, and land leaving protection,
#      are not drawn (same as Figure 2c).
# Protected natural land: the protection target of each cell (BAU and MITI: target_bau; PROT and MITI_PROT: the
# larger of target_bau and target_protect), applied to natural forest and other natural land of the cell.
# Output: output/publication_figures_<ver>/main_v2/draft_figure_2_layout
#   DATA_VERSION=261215 Rscript prog/main_v2/Figure2_layout_draft.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "..", "main", "main_common.R"))
draft_dir <- file.path(dirname(main_output_dir), "main_v2")
suppressPackageStartupMessages({
  library(terra)
  library(sf)
  library(scales)
  library(ggrepel)
})
target_year <- 2100L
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
          file.path(draft_dir, "draft_figure_2_layout_map.csv.gz"))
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

# Panels b and c: net change by class and transitions ------------------------------------------------

node_classes <- c(cropland = 1L, bioenergy = 2L, pasture = 3L, natural_forest = 4L, planted_forest = 5L,
                  restored_cropland = 6L, restored_pasture = 7L, abandoned_planted_forest = 8L, other_natural = 9L)
node_labels <- c(cropland = "Cropland", bioenergy = "Bioenergy cropland", planted_forest = "Planted forest",
                 pasture = "Pasture", restored = "Restored / abandoned land", natural_forest = "Natural forest",
                 other_natural = "Other natural land", protected = "Protected natural land")
node_colours <- c(cropland = "#D9A400", bioenergy = "#D95F02", planted_forest = "#1B9E77", pasture = "#80B1D3",
                  restored = "#BDB76B", natural_forest = "#006D2C", other_natural = "#A1D99B", protected = "#8C8C8C")
protection_sources <- c("natural_forest", "other_natural")
grid_keys <- c("BAU", "PROT", "MITI", "MITI_PROT")
cells <- as.data.frame(c(rast(lapply(grid_keys, read_class_grid, classes = node_classes)), pixel_area,
                         protection_raster(plum_inputs$target_bau),
                         protection_raster(pmax(plum_inputs$target_bau, plum_inputs$target_protect))), na.rm = FALSE)
n_class <- length(node_classes)
share_block <- function(k) { m <- as.matrix(cells[, (k - 1) * n_class + seq_len(n_class)]); m[!is.finite(m)] <- 0
                             colnames(m) <- names(node_classes); m }
shares <- setNames(lapply(seq_along(grid_keys), share_block), grid_keys)
cell_area <- cells[[4 * n_class + 1]]
protect_bau <- replace_na(cells[[4 * n_class + 2]], 0)
protect_prot <- replace_na(cells[[4 * n_class + 3]], 0)
land_cells <- is.finite(cell_area) & Reduce(`|`, lapply(shares, function(m) rowSums(m) > 0))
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
nodes <- list(BAU = to_node_area(shares$BAU, protect_bau), PROT = to_node_area(shares$PROT, protect_prot),
              MITI = to_node_area(shares$MITI, protect_bau), MITI_PROT = to_node_area(shares$MITI_PROT, protect_prot))
contrast_labels <- c(without = "Without mitigation (PROT − BAU)", with = "With mitigation (MITI_PROT − MITI)")
net <- bind_rows(tibble(contrast = "without", node = names(node_labels), change = colSums(nodes$PROT - nodes$BAU)[node]),
                 tibble(contrast = "with", node = names(node_labels), change = colSums(nodes$MITI_PROT - nodes$MITI)[node]))
write_csv(net, file.path(draft_dir, "draft_figure_2_layout_net.csv"))
print(as.data.frame(net %>% pivot_wider(names_from = contrast, values_from = change)), digits = 4)

node_loss <- pmax(nodes$MITI - nodes$MITI_PROT, 0)
node_gain <- pmax(nodes$MITI_PROT - nodes$MITI, 0)
loss_total <- rowSums(node_loss)
gain_total <- rowSums(node_gain)
loss_scale <- if_else(loss_total > 0, pmin(loss_total, gain_total) / loss_total, 0)
gain_weight <- if_else(gain_total > 0, 1 / gain_total, 0)
transitions <- t(node_loss * loss_scale) %*% (node_gain * gain_weight)
flows <- as.data.frame(transitions) %>%
  mutate(from = rownames(transitions)) %>%
  pivot_longer(-from, names_to = "to", values_to = "area_mha") %>%
  filter(from != to, area_mha > 0, from != "protected", !(to == "protected" & from %in% protection_sources))
write_csv(flows, file.path(draft_dir, "draft_figure_2_layout_flows.csv"))

managed <- c("cropland", "bioenergy", "planted_forest", "pasture", "restored")
panel_b <- ggplot(net %>% filter(node %in% managed) %>% mutate(node = factor(node, levels = rev(names(node_labels))),
                                 contrast = factor(contrast, levels = rev(names(contrast_labels)))),
                  aes(change, node, fill = contrast)) +
  geom_vline(xintercept = 0, colour = "grey40", linewidth = .3) +
  geom_col(position = position_dodge(width = .75), width = .7) +
  scale_fill_manual(values = c(without = "#8C8C8C", with = "#4E79A7"), labels = contrast_labels,
                    breaks = names(contrast_labels), name = NULL) +
  scale_y_discrete(labels = node_labels) +
  scale_x_continuous(labels = label_number(big.mark = ",")) +
  labs(tag = "b", x = "Change in world land area in 2100\n(million ha)", y = NULL) +
  theme_pub(7.8) + small_map_tag_theme +
  theme(legend.position = "bottom", legend.direction = "vertical", panel.grid.major.y = element_blank(),
        legend.text = element_text(size = 6.2), legend.key.width = unit(3.2, "mm"), legend.key.height = unit(2.8, "mm"),
        panel.grid.major.x = element_line(colour = "grey90", linewidth = .25))
source_order <- flows %>% group_by(from) %>% summarise(area_mha = sum(area_mha), .groups = "drop") %>% arrange(area_mha)
panel_c <- ggplot(flows %>% mutate(from = factor(from, levels = source_order$from),
                                   to = factor(to, levels = names(node_labels))),
                  aes(area_mha, from, fill = to)) +
  geom_col(width = .7, colour = "white", linewidth = .2) +
  scale_fill_manual(values = node_colours, labels = node_labels, breaks = names(node_labels), name = "Receiving class") +
  scale_y_discrete(labels = node_labels) +
  scale_x_continuous(expand = expansion(mult = c(0, .04))) +
  labs(tag = "c", x = "Land changing use, MITI → MITI_PROT\n(million ha)", y = NULL) +
  theme_pub(7.8) + small_map_tag_theme +
  theme(legend.position = "bottom", panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = "grey90", linewidth = .25)) +
  theme(legend.text = element_text(size = 6.2), legend.title = element_text(size = 6.6),
        legend.key.width = unit(3.2, "mm"), legend.key.height = unit(2.8, "mm")) +
  guides(fill = guide_legend(ncol = 2, title.position = "top"))

legend_row <- (plot_spacer() | panel_legend | plot_spacer()) + plot_layout(widths = c(.20, .60, .20))
top <- panel_a / legend_row + plot_layout(heights = c(1.95, .42))
bottom <- (panel_b | panel_c) + plot_layout(widths = c(1, 1.15))
figure_2 <- wrap_plots(wrap_elements(full = top), bottom, ncol = 1, heights = c(1.0, .72))
ggsave(file.path(draft_dir, "draft_figure_2_layout.png"), figure_2, width = 7.2, height = 7.0, dpi = 600, bg = "white")
ggsave(file.path(draft_dir, "draft_figure_2_layout.pdf"), figure_2, width = 7.2, height = 7.0, device = cairo_pdf, bg = "white")

# Alternative panel c: alluvial diagram with natural forest and other natural land merged into natural land.
# Transitions are matched within each grid cell after the merge, so changes between natural forest and other natural
# land in a cell are not counted. Flows are coloured by the receiving class.
merged_labels <- c(cropland = "Cropland", bioenergy = "Bioenergy cropland", planted_forest = "Planted forest",
                   pasture = "Pasture", natural = "Natural land", restored = "Restored / abandoned land",
                   protected = "Protected natural land")
merged_colours <- c(cropland = "#D9A400", bioenergy = "#D95F02", planted_forest = "#1B9E77", pasture = "#80B1D3",
                    natural = "#5AAE61", restored = "#BDB76B", protected = "#8C8C8C")
merge_nodes <- function(m) cbind(m[, c("cropland", "bioenergy", "planted_forest", "pasture")],
                                 natural = m[, "natural_forest"] + m[, "other_natural"], m[, c("restored", "protected")])
merged_011 <- merge_nodes(nodes$MITI)
merged_111 <- merge_nodes(nodes$MITI_PROT)
merged_loss <- pmax(merged_011 - merged_111, 0)
merged_gain <- pmax(merged_111 - merged_011, 0)
merged_scale <- if_else(rowSums(merged_loss) > 0, pmin(rowSums(merged_loss), rowSums(merged_gain)) / rowSums(merged_loss), 0)
merged_weight <- if_else(rowSums(merged_gain) > 0, 1 / rowSums(merged_gain), 0)
merged_transitions <- t(merged_loss * merged_scale) %*% (merged_gain * merged_weight)
merged_flows <- as.data.frame(merged_transitions) %>%
  mutate(from = rownames(merged_transitions)) %>%
  pivot_longer(-from, names_to = "to", values_to = "area_mha") %>%
  filter(from != to, area_mha > 0, from != "protected", !(to == "protected" & from == "natural")) %>%
  mutate(flow_id = row_number())
write_csv(merged_flows, file.path(draft_dir, "draft_figure_2_sankey_flows.csv"))
print(as.data.frame(merged_flows %>% select(-flow_id) %>% pivot_wider(names_from = to, values_from = area_mha)), digits = 3)
merged_lodes <- merged_flows %>%
  mutate(receiving = factor(to, levels = names(merged_labels))) %>%
  pivot_longer(c(from, to), names_to = "axis", values_to = "node") %>%
  mutate(axis = factor(axis, levels = c("from", "to")), node = factor(node, levels = names(merged_labels)))
merged_totals <- bind_rows(merged_flows %>% group_by(node = from) %>% summarise(area_mha = sum(area_mha), .groups = "drop") %>% mutate(axis = 1L),
                           merged_flows %>% group_by(node = to) %>% summarise(area_mha = sum(area_mha), .groups = "drop") %>% mutate(axis = 2L))
merged_axis_label <- function(axis, node) {
  lookup <- merged_totals %>% mutate(key = paste(axis, node), label = sprintf("%s (%s)", merged_labels[node], number(area_mha, accuracy = 1)))
  unname(lookup$label[match(paste(axis, node), lookup$key)])
}
panel_c_sankey <- ggplot(merged_lodes, aes(x = axis, stratum = node, alluvium = flow_id, y = area_mha)) +
  ggalluvial::geom_flow(aes(fill = receiving), width = .14, alpha = .72, knot.pos = .38) +
  ggalluvial::geom_stratum(aes(fill = node), width = .14, colour = "white", linewidth = .3) +
  geom_text(data = merged_lodes %>% filter(axis == "from"), stat = ggalluvial::StatStratum,
            aes(label = after_stat(merged_axis_label(1L, as.character(stratum)))), hjust = 1, nudge_x = -.1, size = 2.1) +
  geom_text(data = merged_lodes %>% filter(axis == "to"), stat = ggalluvial::StatStratum,
            aes(label = after_stat(merged_axis_label(2L, as.character(stratum)))), hjust = 0, nudge_x = .1, size = 2.1) +
  scale_fill_manual(values = merged_colours, guide = "none") +
  scale_x_discrete(labels = c(from = "MITI", to = "MITI_PROT"), expand = expansion(mult = c(1.25, 1.35))) +
  scale_y_continuous(expand = expansion(mult = c(.01, .02))) +
  coord_cartesian(clip = "off") +
  labs(tag = "c", x = NULL, y = NULL) +
  theme_pub(7.8) + small_map_tag_theme +
  theme(panel.grid.major.y = element_blank(), axis.line = element_blank(), axis.ticks = element_blank(),
        axis.text.y = element_blank(), axis.text.x = element_text(size = 7, face = "bold"))
bottom_sankey <- (panel_b | panel_c_sankey) + plot_layout(widths = c(.85, 1.5))
figure_2_sankey <- wrap_plots(wrap_elements(full = top), bottom_sankey, ncol = 1, heights = c(1.0, .72))
ggsave(file.path(draft_dir, "draft_figure_2_sankey.png"), figure_2_sankey, width = 7.2, height = 7.0, dpi = 600, bg = "white")
ggsave(file.path(draft_dir, "draft_figure_2_sankey.pdf"), figure_2_sankey, width = 7.2, height = 7.0, device = cairo_pdf, bg = "white")

# Alternative panel a: cropland-based map. Cells where food cropland increases (MITI_PROT - MITI > 0) are blue. Cells
# where it decreases take the colour of the class with the largest increase in the cell: bioenergy cropland, planted
# forest, protected natural land, pasture, or another class (restored or abandoned land, unprotected natural land).
# Cells where the absolute change of food cropland is map_threshold percentage points of the cell area or less are
# not drawn; one map is written for each threshold.
cell_xy <- xyFromCell(pixel_area, which(land_cells))
gain_111 <- nodes$MITI_PROT - nodes$MITI
food_change <- gain_111[, "cropland"]
candidates <- cbind(bioenergy = gain_111[, "bioenergy"], planted_forest = gain_111[, "planted_forest"],
                    protected = gain_111[, "protected"], pasture = gain_111[, "pasture"],
                    other = gain_111[, "restored"] + gain_111[, "natural_forest"] + gain_111[, "other_natural"])
largest <- colnames(candidates)[max.col(candidates, ties.method = "first")]
largest[apply(candidates, 1, max) <= 0] <- "other"
category_labels <- c(cropland_gain = "Cropland increases", bioenergy = "Cropland decreases: bioenergy increases most",
                     planted_forest = "Cropland decreases: planted forest increases most",
                     protected = "Cropland decreases: protected natural land increases most",
                     pasture = "Cropland decreases: pasture increases most",
                     other = "Cropland decreases: other land increases most")
category_colours <- c(cropland_gain = "#377EB8", bioenergy = "#D95F02", planted_forest = "#1B9E77",
                      protected = "#4D4D4D", pasture = "#8E6BB0", other = "#E6CF9F")
category_cells <- tibble(x = cell_xy[, 1], y = cell_xy[, 2], food_change_mha = food_change,
                         food_change_pp = 100 * food_change / cell_area[land_cells], largest = largest) %>%
  filter(food_change_mha != 0) %>%
  mutate(category = factor(if_else(food_change_mha > 0, "cropland_gain", largest), levels = names(category_labels)))
threshold_summary <- expand_grid(threshold = c(0, .5, 1, 2, 5, 10), category = names(category_labels)) %>%
  rowwise() %>%
  mutate(cells = sum(category_cells$category == category & abs(category_cells$food_change_pp) > threshold),
         cropland_change_mha = sum(category_cells$food_change_mha[category_cells$category == category &
                                                                   abs(category_cells$food_change_pp) > threshold])) %>%
  ungroup()
write_csv(threshold_summary, file.path(draft_dir, "draft_figure_2_cropland_map_thresholds.csv"))
print(as.data.frame(threshold_summary %>% select(-cells) %>% pivot_wider(names_from = threshold, values_from = cropland_change_mha)), digits = 3)
print(as.data.frame(threshold_summary %>% select(-cropland_change_mha) %>% pivot_wider(names_from = threshold, values_from = cells)))
for (map_threshold in c(1, 5)) {
  panel_a_cropland <- ggplot() +
    geom_sf(data = world_sf, fill = "grey94", colour = NA) +
    geom_tile(data = category_cells %>% filter(abs(food_change_pp) > map_threshold), aes(x, y, fill = category),
              width = .5, height = .5) +
    geom_sf(data = world_sf, fill = NA, colour = "grey30", linewidth = .1) +
    scale_fill_manual(values = category_colours, labels = category_labels, name = NULL, drop = FALSE) +
    coord_world_no_antarctica() +
    labs(title = sprintf("Food cropland, MITI_PROT − MITI (%d)", target_year), tag = "a") +
    theme_map(7.8) + small_map_tag_theme +
    theme(legend.position = "bottom", legend.text = element_text(size = 6.3), legend.key.size = unit(3, "mm")) +
    guides(fill = guide_legend(ncol = 2))
  name <- sprintf("draft_figure_2_cropland_map_%gpp", map_threshold)
  ggsave(file.path(draft_dir, paste0(name, ".png")), panel_a_cropland, width = 7.2, height = 4.4, dpi = 500, bg = "white")
  ggsave(file.path(draft_dir, paste0(name, ".pdf")), panel_a_cropland, width = 7.2, height = 4.4, device = cairo_pdf, bg = "white")
}

# Gradient version of the cropland-based map: no threshold; the colour of each category runs linearly from white
# (no change) to the full colour at an absolute change of food cropland of gradient_cap percentage points or more.
gradient_cap <- 10
shade <- function(category, value) {
  palette <- grDevices::colorRampPalette(c("#FFFFFF", category_colours[[category]]))(101)
  palette[pmax(1L, pmin(101L, round(pmin(value / gradient_cap, 1) * 100) + 1L))]
}
shaded_cells <- category_cells %>%
  mutate(fill_colour = mapply(shade, as.character(category), abs(food_change_pp), USE.NAMES = FALSE))
cat("cells beyond the gradient cap:", sum(abs(shaded_cells$food_change_pp) >= gradient_cap), "of", nrow(shaded_cells), "\n")
map_gradient <- ggplot() +
  geom_sf(data = world_sf, fill = "grey94", colour = NA) +
  geom_tile(data = shaded_cells, aes(x, y, fill = fill_colour), width = .5, height = .5) +
  geom_sf(data = world_sf, fill = NA, colour = "grey30", linewidth = .1) +
  scale_fill_identity() +
  coord_world_no_antarctica() +
  labs(title = sprintf("Food cropland, MITI_PROT − MITI (%d)", target_year), tag = "a") +
  theme_map(7.8) + small_map_tag_theme
legend_gradient <- expand_grid(category = factor(names(category_labels), levels = rev(names(category_labels))),
                               change_pp = seq(0, gradient_cap, length.out = 101)) %>%
  mutate(fill_colour = mapply(shade, as.character(category), change_pp, USE.NAMES = FALSE))
legend_panel <- ggplot(legend_gradient, aes(change_pp, category, fill = fill_colour)) +
  geom_tile() +
  scale_fill_identity() +
  scale_y_discrete(labels = category_labels) +
  scale_x_continuous(breaks = c(0, 2.5, 5, 7.5, 10), labels = c("0", "2.5", "5", "7.5", sprintf("≥%d", gradient_cap)),
                     expand = c(0, 0)) +
  labs(x = "Absolute change of food cropland in the grid cell (percentage points)", y = NULL) +
  theme_pub(5.6) +
  theme(panel.grid = element_blank(), axis.title.x = element_text(face = "bold", size = 5.8),
        axis.text.y = element_text(size = 5.8), plot.margin = margin(0, 4, 0, 4))
figure_gradient <- map_gradient / ((plot_spacer() | legend_panel | plot_spacer()) + plot_layout(widths = c(.12, .76, .12))) +
  plot_layout(heights = c(1, .3))
ggsave(file.path(draft_dir, "draft_figure_2_cropland_map_gradient.png"), figure_gradient, width = 7.2, height = 4.9, dpi = 500, bg = "white")
ggsave(file.path(draft_dir, "draft_figure_2_cropland_map_gradient.pdf"), figure_gradient, width = 7.2, height = 4.9, device = cairo_pdf, bg = "white")

# Protection layer version: the increase of protected natural land in each cell (MITI_PROT - MITI, percentage points
# of the cell area) is drawn as a grey gradient, and the cropland categories (threshold 1 percentage point) are drawn
# in flat colours. The class with the largest increase where cropland decreases is chosen without protected land.
protection_change_pp <- 100 * gain_111[, "protected"] / cell_area[land_cells]
protection_cells <- tibble(x = cell_xy[, 1], y = cell_xy[, 2], change_pp = protection_change_pp) %>% filter(change_pp > 0)
print(quantile(protection_cells$change_pp, c(.5, .75, .9, .95, .99)))
protection_cap <- 50
cat("protection cells:", nrow(protection_cells), "beyond cap:", sum(protection_cells$change_pp >= protection_cap), "\n")
candidates_np <- candidates[, c("bioenergy", "planted_forest", "pasture", "other")]
largest_np <- colnames(candidates_np)[max.col(candidates_np, ties.method = "first")]
largest_np[apply(candidates_np, 1, max) <= 0] <- "other"
crop_labels_np <- category_labels[c("cropland_gain", "bioenergy", "planted_forest", "pasture", "other")]
crop_cells_np <- tibble(x = cell_xy[, 1], y = cell_xy[, 2], food_change_pp = 100 * food_change / cell_area[land_cells],
                        food_change_mha = food_change, largest = largest_np) %>%
  filter(abs(food_change_pp) > 1) %>%
  mutate(category = factor(if_else(food_change_pp > 0, "cropland_gain", largest), levels = names(crop_labels_np)))
print(as.data.frame(crop_cells_np %>% group_by(category) %>% summarise(cells = n(), mha = sum(food_change_mha))))
protection_ramp <- grDevices::colorRampPalette(c("#F2F2F2", "#3A3A3A"))(101)
protection_cells <- protection_cells %>%
  mutate(fill_colour = protection_ramp[round(pmin(change_pp / protection_cap, 1) * 100) + 1L])
crop_cells_np <- crop_cells_np %>% mutate(fill_colour = unname(category_colours[as.character(category)]))
crop_legend <- ggplot(tibble(category = factor(names(crop_labels_np), levels = rev(names(crop_labels_np))), x = 1),
                      aes(x, category, fill = I(unname(category_colours[as.character(category)])))) +
  geom_tile(width = .6, height = .8) +
  scale_y_discrete(labels = crop_labels_np, position = "right") +
  labs(x = NULL, y = NULL) +
  theme_void(base_size = 6.3) + theme(axis.text.y.right = element_text(size = 6.3, hjust = 0), plot.margin = margin(2, 2, 2, 2))
protection_legend <- ggplot(tibble(change_pp = seq(0, protection_cap, length.out = 101), y = 1),
                            aes(change_pp, y, fill = I(protection_ramp))) +
  geom_tile() +
  scale_x_continuous(breaks = c(0, 25, 50), labels = c("0", "25", sprintf("≥%d", protection_cap)), expand = c(0, 0)) +
  labs(x = "Added protected natural land (% of grid cell)", y = NULL) +
  theme_pub(6) + theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(), axis.line.y = element_blank(),
                       panel.grid = element_blank(), axis.title.x = element_text(size = 6.3, face = "bold"))
for (order in c("protection_below", "protection_above")) {
  layers <- if (order == "protection_below") {
    list(geom_tile(data = protection_cells, aes(x, y, fill = I(fill_colour)), width = .5, height = .5),
         geom_tile(data = crop_cells_np, aes(x, y, fill = I(fill_colour)), width = .5, height = .5))
  } else {
    list(geom_tile(data = crop_cells_np, aes(x, y, fill = I(fill_colour)), width = .5, height = .5),
         geom_tile(data = protection_cells, aes(x, y, fill = I(fill_colour)), width = .5, height = .5, alpha = .75))
  }
  map <- ggplot() + geom_sf(data = world_sf, fill = "grey97", colour = NA) + layers +
    geom_sf(data = world_sf, fill = NA, colour = "grey30", linewidth = .1) +
    coord_world_no_antarctica() +
    labs(title = sprintf("Food cropland and protected land, MITI_PROT − MITI (%d)", target_year), tag = "a") +
    theme_map(7.8) + small_map_tag_theme
  legend_row <- (plot_spacer() | crop_legend | protection_legend | plot_spacer()) + plot_layout(widths = c(.1, .45, .35, .1))
  p <- map / legend_row + plot_layout(heights = c(1, .22))
  ggsave(file.path(draft_dir, paste0("draft_figure_2_cropland_map_", order, ".png")), p, width = 7.2, height = 4.8, dpi = 500, bg = "white")
}

# Gradient version of the protection-layer map: cropland categories (threshold 1 percentage point) are shaded by the
# absolute change of food cropland, from a light tint at 1 percentage point to the full colour at crop_cap or more.
crop_cap <- 10
crop_shade <- function(category, value) {
  base <- category_colours[[category]]
  palette <- grDevices::colorRampPalette(c(grDevices::colorRampPalette(c("#FFFFFF", base))(5)[2], base))(101)
  palette[round(pmin(pmax((value - 1) / (crop_cap - 1), 0), 1) * 100) + 1L]
}
crop_cells_shaded <- crop_cells_np %>%
  mutate(fill_colour = mapply(crop_shade, as.character(category), abs(food_change_pp), USE.NAMES = FALSE))
cat("cropland cells beyond crop_cap:", sum(abs(crop_cells_shaded$food_change_pp) >= crop_cap), "of", nrow(crop_cells_shaded), "\n")
crop_legend_gradient <- expand_grid(category = factor(names(crop_labels_np), levels = rev(names(crop_labels_np))),
                                    change_pp = seq(1, crop_cap, length.out = 101)) %>%
  mutate(fill_colour = mapply(crop_shade, as.character(category), change_pp, USE.NAMES = FALSE)) %>%
  ggplot(aes(change_pp, category, fill = I(fill_colour))) +
  geom_tile() +
  scale_y_discrete(labels = crop_labels_np) +
  scale_x_continuous(breaks = c(1, 5, crop_cap), labels = c("1", "5", sprintf("≥%d", crop_cap)), expand = c(0, 0)) +
  labs(x = "Change of food cropland (% of grid cell)", y = NULL) +
  theme_pub(6) + theme(panel.grid = element_blank(), axis.title.x = element_text(size = 6.3, face = "bold"),
                       axis.text.y = element_text(size = 6.2), plot.margin = margin(4, 20, 4, 4))
protection_legend_small <- protection_legend + theme(plot.margin = margin(16, 16, 16, 10))
map <- ggplot() + geom_sf(data = world_sf, fill = "grey97", colour = NA) +
  geom_tile(data = protection_cells, aes(x, y, fill = I(fill_colour)), width = .5, height = .5) +
  geom_tile(data = crop_cells_shaded, aes(x, y, fill = I(fill_colour)), width = .5, height = .5) +
  geom_sf(data = world_sf, fill = NA, colour = "grey30", linewidth = .1) +
  coord_world_no_antarctica() +
  labs(title = sprintf("Food cropland and protected land, MITI_PROT − MITI (%d)", target_year), tag = "a") +
  theme_map(7.8) + small_map_tag_theme + theme(plot.margin = margin(0, 3, 0, 3))
legend_row <- (wrap_elements(full = crop_legend_gradient) | wrap_elements(full = protection_legend_small)) +
  plot_layout(widths = c(.58, .42))
p <- wrap_elements(full = map) / wrap_elements(full = legend_row) + plot_layout(heights = c(1, .3))
ggsave(file.path(draft_dir, "draft_figure_2_cropland_map_protection_below_gradient.png"), p, width = 7.2, height = 4.7, dpi = 500, bg = "white")
ggsave(file.path(draft_dir, "draft_figure_2_cropland_map_protection_below_gradient.pdf"), p, width = 7.2, height = 4.7, device = cairo_pdf, bg = "white")

# Version 2 of the cropland map. Layers from bottom to top: land where food cropland is below 1 % of the cell in both
# scenarios (grey);
# cells with food cropland whose change is 1 percentage point or less (white); cells whose food cropland changes by
# more than 1 percentage point, shaded by the change; added protected natural land in purple, whose opacity grows
# with the added share up to protection_cap. Pasture is included in "other land".
v2_labels <- c(cropland_gain = "Cropland increases", bioenergy = "Cropland decreases: bioenergy increases most",
               planted_forest = "Cropland decreases: planted forest increases most",
               other = "Cropland decreases: other land increases most")
candidates_v2 <- cbind(bioenergy = gain_111[, "bioenergy"], planted_forest = gain_111[, "planted_forest"],
                       other = gain_111[, "pasture"] + gain_111[, "restored"] + gain_111[, "natural_forest"] +
                         gain_111[, "other_natural"])
largest_v2 <- colnames(candidates_v2)[max.col(candidates_v2, ties.method = "first")]
largest_v2[apply(candidates_v2, 1, max) <= 0] <- "other"
has_cropland <- shares$MITI[land_cells, "cropland"] >= .01 | shares$MITI_PROT[land_cells, "cropland"] >= .01
v2_cells <- tibble(x = cell_xy[, 1], y = cell_xy[, 2], has_cropland = has_cropland,
                   food_change_pp = 100 * food_change / cell_area[land_cells], food_change_mha = food_change,
                   category = factor(if_else(food_change > 0, "cropland_gain", largest_v2), levels = names(v2_labels)))
unchanged_cells <- v2_cells %>% filter(has_cropland, abs(food_change_pp) <= 1)
changed_cells <- v2_cells %>% filter(abs(food_change_pp) > 1) %>%
  mutate(fill_colour = mapply(crop_shade, as.character(category), abs(food_change_pp), USE.NAMES = FALSE))
print(as.data.frame(changed_cells %>% group_by(category) %>% summarise(cells = n(), mha = sum(food_change_mha))))
cat("cells with cropland and a change of 1 pp or less:", nrow(unchanged_cells), "\n")
protection_purple <- "#762A83"
protection_alpha_max <- .6
protection_v2 <- protection_cells %>% mutate(alpha = pmin(change_pp / protection_cap, 1) * protection_alpha_max)
background_grey <- "grey92"
map_v2 <- ggplot() +
  geom_sf(data = world_sf, fill = background_grey, colour = NA) +
  geom_tile(data = unchanged_cells, aes(x, y), fill = "white", width = .5, height = .5) +
  geom_tile(data = changed_cells, aes(x, y, fill = I(fill_colour)), width = .5, height = .5) +
  geom_tile(data = protection_v2, aes(x, y, alpha = I(alpha)), fill = protection_purple, width = .5, height = .5) +
  geom_sf(data = world_sf, fill = NA, colour = "grey30", linewidth = .1) +
  coord_world_no_antarctica() +
  labs(title = sprintf("Food cropland and protected land, MITI_PROT − MITI (%d)", target_year), tag = "a") +
  theme_map(7.8) + small_map_tag_theme + theme(plot.margin = margin(0, 3, 0, 3))
crop_legend_v2 <- expand_grid(category = factor(names(v2_labels), levels = rev(names(v2_labels))),
                              change_pp = seq(1, crop_cap, length.out = 101)) %>%
  mutate(fill_colour = mapply(crop_shade, as.character(category), change_pp, USE.NAMES = FALSE)) %>%
  ggplot(aes(change_pp, category, fill = I(fill_colour))) +
  geom_tile() +
  scale_y_discrete(labels = v2_labels) +
  scale_x_continuous(breaks = c(1, 5, crop_cap), labels = c("1", "5", sprintf("≥%d", crop_cap)), expand = c(0, 0)) +
  labs(x = "Change of food cropland (% of grid cell)", y = NULL) +
  theme_pub(6) + theme(panel.grid = element_blank(), axis.title.x = element_text(size = 6.3, face = "bold"),
                       axis.text.y = element_text(size = 6.2), plot.margin = margin(4, 20, 4, 4))
side_legend <- tibble(item = factor(c("background", "unchanged"), levels = c("unchanged", "background")), x = 1) %>%
  ggplot(aes(x, item, fill = I(if_else(item == "background", background_grey, "white")))) +
  geom_tile(width = .5, height = .7, colour = "grey40", linewidth = .2) +
  scale_y_discrete(labels = c(background = "Food cropland <1% of grid cell", unchanged = "Food cropland, change ≤1% of grid cell"),
                   position = "right") +
  labs(x = NULL, y = NULL) +
  theme_void(base_size = 6.2) + theme(axis.text.y.right = element_text(size = 6.2, hjust = 0), plot.margin = margin(4, 4, 4, 4))
protection_legend_v2 <- ggplot(tibble(change_pp = seq(0, protection_cap, length.out = 101), y = 1),
                               aes(change_pp, y, alpha = I(pmin(change_pp / protection_cap, 1) * protection_alpha_max))) +
  geom_tile(fill = "white", alpha = 1) +
  geom_tile(fill = protection_purple) +
  scale_x_continuous(breaks = c(0, 25, 50), labels = c("0", "25", sprintf("≥%d", protection_cap)), expand = c(0, 0)) +
  labs(x = "Added protected natural land (% of grid cell)", y = NULL) +
  theme_pub(6) + theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(), axis.line.y = element_blank(),
                       panel.grid = element_blank(), axis.title.x = element_text(size = 6.3, face = "bold"),
                       plot.margin = margin(4, 16, 4, 10))
right_legends <- wrap_elements(full = protection_legend_v2) / wrap_elements(full = side_legend) + plot_layout(heights = c(1, 1))
legend_row_v2 <- (wrap_elements(full = crop_legend_v2) | right_legends) + plot_layout(widths = c(.58, .42))
figure_v2 <- wrap_elements(full = map_v2) / legend_row_v2 + plot_layout(heights = c(1, .3))
ggsave(file.path(draft_dir, "draft_figure_2_cropland_map_v2.png"), figure_v2, width = 7.2, height = 4.7, dpi = 500, bg = "white")
ggsave(file.path(draft_dir, "draft_figure_2_cropland_map_v2.pdf"), figure_v2, width = 7.2, height = 4.7, device = cairo_pdf, bg = "white")

# Version 3 of the cropland map: as version 2, but cells whose food cropland changes by more than 1 percentage point
# are drawn in the flat colour of their category.
map_v3 <- ggplot() +
  geom_sf(data = world_sf, fill = background_grey, colour = NA) +
  geom_tile(data = unchanged_cells, aes(x, y), fill = "white", width = .5, height = .5) +
  geom_tile(data = changed_cells, aes(x, y, fill = I(unname(category_colours[as.character(category)]))), width = .5, height = .5) +
  geom_tile(data = protection_v2, aes(x, y, alpha = I(alpha)), fill = protection_purple, width = .5, height = .5) +
  geom_sf(data = world_sf, fill = NA, colour = "grey30", linewidth = .1) +
  coord_world_no_antarctica() +
  labs(title = sprintf("Food cropland and protected land, MITI_PROT − MITI (%d)", target_year), tag = "a") +
  theme_map(7.8) + small_map_tag_theme + theme(plot.margin = margin(0, 3, 0, 3))
key_items <- c(cropland_gain = "Cropland increases by >1% of grid cell",
               bioenergy = "Cropland decreases by >1%: bioenergy increases most",
               planted_forest = "Cropland decreases by >1%: planted forest increases most",
               other = "Cropland decreases by >1%: other land increases most",
               unchanged = "Cropland, change ≤1% of grid cell", background = "Cropland <1% of grid cell")
key_fill <- c(category_colours[c("cropland_gain", "bioenergy", "planted_forest", "other")], unchanged = "white",
              background = background_grey)
crop_legend_v3 <- tibble(item = factor(names(key_items), levels = rev(names(key_items))), x = 1) %>%
  ggplot(aes(x, item, fill = I(unname(key_fill[as.character(item)])))) +
  geom_tile(width = .5, height = .75, colour = "grey40", linewidth = .2) +
  scale_y_discrete(labels = key_items, position = "right") +
  labs(x = NULL, y = NULL) +
  theme_void(base_size = 6.2) + theme(axis.text.y.right = element_text(size = 6.2, hjust = 0), plot.margin = margin(4, 4, 4, 30))
legend_row_v3 <- (wrap_elements(full = crop_legend_v3) | wrap_elements(full = protection_legend_v2 + theme(plot.margin = margin(40, 16, 40, 10)))) + plot_layout(widths = c(.55, .45))
figure_v3 <- wrap_elements(full = map_v3) / legend_row_v3 + plot_layout(heights = c(1, .3))
ggsave(file.path(draft_dir, "draft_figure_2_cropland_map_v3.png"), figure_v3, width = 7.2, height = 4.7, dpi = 500, bg = "white")
ggsave(file.path(draft_dir, "draft_figure_2_cropland_map_v3.pdf"), figure_v3, width = 7.2, height = 4.7, device = cairo_pdf, bg = "white")

# Version 4 of the cropland map: the flat-colour map with a threshold of 1 percentage point and the six categories
# (protected natural land in dark grey, pasture in purple). Cells with food cropland of 1 % of the cell or more whose
# change is 1 percentage point or less are light grey; land with less food cropland is white.
changed_v4 <- category_cells %>% filter(abs(food_change_pp) > 1)
category_colours_v4 <- c(cropland_gain = "#6A9FCF", bioenergy = "#E39150", planted_forest = "#4FA986",
                         protected = "#6E6E6E", pasture = "#A68BC9", other = "#E8D3A6")
map_v4 <- ggplot() +
  geom_sf(data = world_sf, fill = "white", colour = NA) +
  geom_tile(data = unchanged_cells, aes(x, y), fill = "grey95", width = .5, height = .5) +
  geom_tile(data = changed_v4, aes(x, y, fill = I(unname(category_colours_v4[as.character(category)]))), width = .5, height = .5) +
  geom_sf(data = world_sf, fill = NA, colour = "grey30", linewidth = .1) +
  coord_world_no_antarctica() +
  labs(tag = "a") +
  theme_map(7.8) + small_map_tag_theme + theme(plot.margin = margin(0, 3, 0, 3))
key_v4 <- c(cropland_gain = "Cropland increases", bioenergy = "Cropland decreases: bioenergy increases most",
            planted_forest = "Cropland decreases: planted forest increases most",
            protected = "Cropland decreases: protected natural land increases most",
            pasture = "Cropland decreases: pasture increases most", other = "Cropland decreases: other land increases most",
            unchanged = "Cropland, change ≤1% of grid cell")
key_v4_fill <- c(category_colours_v4, unchanged = "grey95")
key_v4_data <- tibble(item = factor(names(key_v4), levels = names(key_v4)),
                      column = c(1, 1, 1, 1, 2, 2, 2), row = c(4, 3, 2, 1, 4, 3, 2))
legend_v4 <- ggplot(key_v4_data) +
  geom_tile(aes(column, row, fill = I(unname(key_v4_fill[as.character(item)]))), width = .07, height = .7,
            colour = "grey40", linewidth = .2) +
  geom_text(aes(column + .05, row, label = unname(key_v4[as.character(item)])), hjust = 0, size = 1.9) +
  scale_x_continuous(limits = c(.95, 2.75), expand = c(0, 0)) +
  scale_y_continuous(limits = c(.5, 4.5), expand = c(0, 0)) +
  theme_void()
figure_v4 <- wrap_elements(full = map_v4) / legend_v4 + plot_layout(heights = c(1, .2))
ggsave(file.path(draft_dir, "draft_figure_2_cropland_map_v4.png"), figure_v4, width = 7.2, height = 4.5, dpi = 500, bg = "white")
ggsave(file.path(draft_dir, "draft_figure_2_cropland_map_v4.pdf"), figure_v4, width = 7.2, height = 4.5, device = cairo_pdf, bg = "white")
print(as.data.frame(changed_v4 %>% group_by(category) %>% summarise(cells = n(), mha = sum(food_change_mha))))

# Map (version 4) and alluvial diagram side by side. The alluvial diagram uses the colours of the map: food cropland
# blue, bioenergy cropland orange, planted forest green, pasture purple, protected natural land dark grey, restored or
# abandoned land beige and unprotected natural land light green.
sankey_colours <- c(cropland = "#6A9FCF", bioenergy = "#E39150", planted_forest = "#4FA986", pasture = "#A68BC9",
                    natural = "#B5D29B", restored = "#E8D3A6", protected = "#6E6E6E")
wrapped_labels <- c(cropland = "Cropland", bioenergy = "Bioenergy\ncropland", planted_forest = "Planted forest",
                    pasture = "Pasture", natural = "Natural land", restored = "Restored /\nabandoned land",
                    protected = "Protected\nnatural land")
wrapped_axis_label <- function(axis, node) {
  lookup <- merged_totals %>% mutate(key = paste(axis, node), label = sprintf("%s (%s)", wrapped_labels[node], number(area_mha, accuracy = 1)))
  unname(lookup$label[match(paste(axis, node), lookup$key)])
}
panel_sankey_v4 <- ggplot(merged_lodes, aes(x = axis, stratum = node, alluvium = flow_id, y = area_mha)) +
  ggalluvial::geom_flow(aes(fill = receiving), width = .14, alpha = .72, knot.pos = .38) +
  ggalluvial::geom_stratum(aes(fill = node), width = .14, colour = "white", linewidth = .3) +
  geom_text(data = merged_lodes %>% filter(axis == "from"), stat = ggalluvial::StatStratum,
            aes(label = after_stat(wrapped_axis_label(1L, as.character(stratum)))), hjust = 1, nudge_x = -.1, size = 2.1,
            lineheight = .9) +
  geom_text(data = merged_lodes %>% filter(axis == "to"), stat = ggalluvial::StatStratum,
            aes(label = after_stat(wrapped_axis_label(2L, as.character(stratum)))), hjust = 0, nudge_x = .1, size = 2.1,
            lineheight = .9) +
  scale_fill_manual(values = sankey_colours, guide = "none") +
  scale_x_discrete(labels = c(from = "MITI", to = "MITI_PROT"), expand = expansion(mult = c(.95, .95))) +
  scale_y_continuous(expand = expansion(mult = c(.01, .02))) +
  coord_cartesian(clip = "off") +
  labs(tag = "b", x = NULL, y = NULL) +
  theme_pub(7.8) + small_map_tag_theme +
  theme(panel.grid.major.y = element_blank(), axis.line = element_blank(), axis.ticks = element_blank(),
        axis.text.y = element_blank(), axis.text.x = element_text(size = 7, face = "bold"))
map_column <- wrap_elements(full = map_v4 + labs(tag = NULL)) / legend_v4 + plot_layout(heights = c(1, .22))
figure_map_sankey <- (wrap_elements(full = map_column) | (panel_sankey_v4 + labs(tag = NULL))) + plot_layout(widths = c(2, 1)) +
  plot_annotation(tag_levels = "a") & theme(plot.tag = element_text(face = "bold", size = 10))
ggsave(file.path(draft_dir, "draft_figure_2_map_sankey.png"), figure_map_sankey, width = 11, height = 4.6, dpi = 500, bg = "white")
ggsave(file.path(draft_dir, "draft_figure_2_map_sankey.pdf"), figure_map_sankey, width = 11, height = 4.6, device = cairo_pdf, bg = "white")
