#!/usr/bin/env Rscript
# Supplementary Figure S5: BII change caused by the added protection against the additional protected share of each
# cell, 2100, without mitigation (PROT - BAU) and with mitigation including land CDR (MITI_PROT - MITI).
# Data: grid BII of AIM-PLUM/PREDICTS (data/<ver>/BII/nc/BIImap_<scenario>_default.nc, 0.5-degree cells, 2005-2100),
# AIM-PLUM land-cover shares (data/<ver>/PLUM/nc), and the additional protected share of each cell from Supplementary
# Figure S2b (pre-cap protection target of PROT minus that of BAU).
# The nc files of BII label the longitudes 0.25 degrees east of the cell centres; the cells are matched by their order,
# which is the order of the AIM-PLUM maps (longitude -179.75 to 179.75, latitude 89.75 to -89.75).
# Means are weighted by the cell area (pixel_area) over the cells with BII > 0 in both scenarios, as in the AIM-PLUM
# regional aggregation (gathering_gridBII_to17region.R). BII is shown x 100.
# Protection classes of a cell: no added protection (additional share 0), partial (above 0 and below 30 %) and large
# (30 % or more). BII change classes: decrease (below -0.5), little change (-0.5 to 0.5) and increase (above 0.5).
#   a: bivariate map of the protection class and the BII change class, MITI_PROT - MITI.
#   b: BII change of the cells by protection class, without and with mitigation: area-weighted mean (point) and
#      5th to 95th percentiles (line).
#   c: land-cover change by protection class (Mha).
#   DATA_VERSION=261215 Rscript prog/supplementary/figure_s5.R (after figure_s2.R, which writes figure_s2b.csv.gz)
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "supp_common.R"))
suppressPackageStartupMessages({ library(ncdf4); library(sf) })
sf_use_s2(FALSE)
contexts <- tribble(
  ~context,                         ~without, ~with,
  "No mitigation",                  "BAU",    "PROT",
  "Mitigation with land CDR",       "MITI",   "MITI_PROT")
keys <- unique(c(contexts$without, contexts$with))
year_index <- 11L
lon <- seq(-179.75, 179.75, by = 0.5)
lat <- seq(89.75, -89.75, by = -0.5)
large_share <- 30
stable_change <- 0.5

read_nc_var <- function(file, variable) {
  nc <- nc_open(file)
  on.exit(nc_close(nc))
  ncvar_get(nc, variable)
}
plum_file <- function(key) file.path(data_dir, "PLUM", "nc", paste0("AIM-LUmap_", scenario_names[[key]], ".nc"))
bii <- lapply(setNames(keys, keys), function(key)
  read_nc_var(file.path(data_dir, "BII", "nc", paste0("BIImap_", scenario_names[[key]], "_default.nc")), "BII")[, , year_index])
area <- read_nc_var(plum_file("MITI"), "pixel_area")
area[is.na(area)] <- 0
land_classes <- c(`Food cropland` = 1, `Bioenergy cropland` = 2, Pasture = 3, `Natural forest` = 4, `Planted forest` = 5,
                  `Restored or abandoned land` = 6, `Other natural land` = 9)
land_share <- lapply(setNames(keys, keys), function(key) {
  shares <- read_nc_var(plum_file(key), "LC_area_share")[, , , year_index]
  shares[, , 6] <- shares[, , 6] + shares[, , 7] + shares[, , 8]
  shares[is.na(shares)] <- 0
  shares
})
additional <- read_csv(file.path(supp_data_dir, "figure_s2b.csv.gz"), show_col_types = FALSE)
added <- matrix(0, length(lon), length(lat))
added[cbind(round((additional$x + 179.75) / 0.5) + 1, round((89.75 - additional$y) / 0.5) + 1)] <- additional$additional_pct
protection_levels <- c("No added protection", sprintf("Partial (< %d%%)", large_share), sprintf("Large (≥ %d%%)", large_share))
cells <- expand.grid(i = seq_along(lon), j = seq_along(lat)) %>%
  mutate(lon = lon[i], lat = lat[j], area = area[cbind(i, j)], added_pct = added[cbind(i, j)],
         protection = factor(case_when(added_pct <= 0 ~ protection_levels[1], added_pct < large_share ~ protection_levels[2],
                                       TRUE ~ protection_levels[3]), levels = protection_levels))
for (key in keys) cells[[paste0("bii_", key)]] <- bii[[key]][cbind(cells$i, cells$j)]
world_bii <- sapply(keys, function(key) {
  b <- cells[[paste0("bii_", key)]]
  ok <- !is.na(b) & b > 0
  sum(b[ok] * cells$area[ok]) / sum(cells$area[ok])
})
print(round(100 * world_bii, 2))
changes <- contexts %>%
  rowwise() %>%
  reframe(context, {
    b0 <- cells[[paste0("bii_", without)]]
    b1 <- cells[[paste0("bii_", with)]]
    ok <- !is.na(b0) & b0 > 0 & !is.na(b1) & b1 > 0
    cells[ok, c("i", "j", "lon", "lat", "area", "added_pct", "protection")] %>% mutate(change = 100 * (b1[ok] - b0[ok]))
  }) %>%
  mutate(context = factor(context, levels = contexts$context))

# Panel a: bivariate map, MITI_PROT - MITI.
change_levels <- c("Decrease", "Little change", "Increase")
map_data <- changes %>%
  filter(context == "Mitigation with land CDR") %>%
  mutate(change_class = factor(case_when(change < -stable_change ~ change_levels[1], change > stable_change ~ change_levels[3],
                                         TRUE ~ change_levels[2]), levels = change_levels),
         code = factor(as.integer(protection) + 3L * (as.integer(change_class) - 1L), levels = 1:9))
# Decreases are darkest where no protection is added and increases are darkest where the added protection is large.
bivariate_colours <- c(`1` = "#B2182B", `2` = "#EF8A62", `3` = "#F4CDB8", `4` = "#F5F5F5", `5` = "#E3E3E3",
                       `6` = "#C9C9C9", `7` = "#C6DBEF", `8` = "#6BAED6", `9` = "#08519C")
print(as.data.frame(map_data %>% group_by(protection, change_class) %>% summarise(area_mha = sum(area), .groups = "drop") %>%
                      tidyr::pivot_wider(names_from = change_class, values_from = area_mha)), digits = 4)
world <- rnaturalearth::ne_countries(scale = "small", returnclass = "sf") %>% filter(iso_a3 != "ATA")
panel_a <- ggplot(map_data) +
  geom_tile(aes(lon, lat, fill = code), width = 0.5, height = 0.5) +
  geom_sf(data = world, fill = NA, colour = "grey35", linewidth = 0.1) +
  scale_fill_manual(values = bivariate_colours, guide = "none") +
  coord_sf(xlim = c(-180, 180), ylim = c(-58, 85), expand = FALSE) +
  labs(tag = "a") +
  theme_void(base_size = 12.5) + theme(plot.tag = element_text(face = "bold", size = 14))
legend_data <- expand_grid(p = 1:3, k = 1:3) %>%
  mutate(code = factor(p + 3L * (k - 1L), levels = 1:9),
         protection = factor(c("None", sprintf("< %d%%", large_share), sprintf("≥ %d%%", large_share))[p],
                             levels = c("None", sprintf("< %d%%", large_share), sprintf("≥ %d%%", large_share))),
         change = factor(c(sprintf("Decrease\n< −%g", stable_change), "Little\nchange", sprintf("Increase\n> %g", stable_change))[k],
                         levels = c(sprintf("Decrease\n< −%g", stable_change), "Little\nchange", sprintf("Increase\n> %g", stable_change))))
panel_legend <- ggplot(legend_data, aes(protection, change, fill = code)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  scale_fill_manual(values = bivariate_colours, guide = "none") +
  coord_fixed(ratio = 0.7) +
  labs(x = "Additional protected area\n(% of cell land)", y = "BII change,\nMITI_PROT − MITI") +
  theme_classic(base_size = 10.5) + theme(axis.line = element_blank(), axis.ticks = element_blank())

# Panel b: distribution of the cell BII change by protection class: area-weighted mean (point) and 5th to 95th
# percentiles (line).
weighted_quantile <- function(x, w, p) {
  o <- order(x)
  cw <- cumsum(w[o]) / sum(w)
  sapply(p, function(q) x[o][which(cw >= q)[1]])
}
distribution <- changes %>%
  group_by(context, protection) %>%
  summarise(mean = weighted.mean(change, area), p05 = weighted_quantile(change, area, 0.05),
            p50 = weighted_quantile(change, area, 0.5), p95 = weighted_quantile(change, area, 0.95),
            area_mha = sum(area), .groups = "drop")
write_csv(distribution, file.path(supp_data_dir, "figure_s5b.csv"))
print(as.data.frame(distribution), digits = 3)
context_colours <- c(`No mitigation` = "#8C8C8C", `Mitigation with land CDR` = "#4E79A7")
panel_b <- ggplot(distribution, aes(protection, colour = context)) +
  geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.3) +
  geom_linerange(aes(ymin = p05, ymax = p95), position = position_dodge(width = 0.5), linewidth = 1.1) +
  geom_point(aes(y = mean), position = position_dodge(width = 0.5), size = 3) +
  scale_colour_manual(values = context_colours, name = NULL) +
  scale_x_discrete(labels = function(x) sub(" \\(", "\n(", x)) +
  labs(x = "Additional protected area", y = "BII change of each cell from\nadding protected areas", tag = "b") +
  panel_theme + theme(legend.position = "bottom", panel.grid.major.y = element_line(colour = "grey90", linewidth = 0.3))

# Panel c: land-cover change by protection class.
land_change <- contexts %>%
  rowwise() %>%
  reframe(context, {
    bind_rows(lapply(names(land_classes), function(class) {
      k <- land_classes[[class]]
      d <- (land_share[[with]][, , k] - land_share[[without]][, , k])[cbind(cells$i, cells$j)] * cells$area
      tibble(class = class, protection = cells$protection, change = d)
    }))
  }) %>%
  group_by(context, protection, class) %>%
  summarise(change_mha = sum(change), .groups = "drop") %>%
  mutate(context = factor(context, levels = contexts$context), class = factor(class, levels = names(land_classes)))
write_csv(land_change, file.path(supp_data_dir, "figure_s5c.csv"))
print(as.data.frame(land_change %>% tidyr::pivot_wider(names_from = class, values_from = change_mha)), digits = 3)
protection_colours <- setNames(c("#A6A6A6", "#B39DDB", "#6A3D9A"), protection_levels)
panel_c <- ggplot(land_change, aes(class, change_mha, fill = protection)) +
  geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.3) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  facet_wrap(~context, nrow = 1) +
  scale_fill_manual(values = protection_colours, name = NULL) +
  scale_x_discrete(labels = scales::label_wrap(12)) +
  labs(x = NULL, y = "Land-cover change from\nadding protected areas (Mha)", tag = "c") +
  panel_theme + theme(legend.position = "bottom", axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
                      strip.background = element_blank(), strip.text = element_text(face = "bold", size = 12))

top <- (panel_a | panel_legend) + plot_layout(widths = c(3.2, 0.8))
figure <- wrap_elements(full = top) / wrap_elements(full = (panel_b | panel_c) + plot_layout(widths = c(0.8, 1.8))) +
  plot_layout(heights = c(0.95, 1.15))
save_supp_figure(figure, "figure_s5", 15, 11.5)
