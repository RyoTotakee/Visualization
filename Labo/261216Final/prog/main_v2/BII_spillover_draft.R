#!/usr/bin/env Rscript
# Draft (exploratory): where the BII change caused by the added protection occurs, inside or outside the cells that
# receive additional protection, in 2100.
# Data: grid BII of AIM-PLUM/PREDICTS (data/<ver>/BII/nc/BIImap_<scenario>_default.nc, 0.5-degree cells, 2005-2100),
# AIM-PLUM land-cover shares (data/<ver>/PLUM/nc), and the additional protected share of each cell from Supplementary
# Figure S2b (pre-cap protection target of PROT minus that of BAU).
# The nc files of BII label the longitudes 0.25 degrees east of the cell centres; the cells are matched by their order,
# which is the order of the AIM-PLUM maps (longitude -179.75 to 179.75, latitude 89.75 to -89.75).
# World BII is the mean of the cell BII weighted by the cell area (pixel_area) over the cells with BII > 0, as in the
# AIM-PLUM regional aggregation (gathering_gridBII_to17region.R).
# Cells with added protection: additional protected share > 0. The other cells are the cells without added protection.
# Effects of the added protection: no mitigation (PROT - BAU), mitigation without land CDR (NoAffNoBio_PROT -
# NoAffNoBio) and mitigation with land CDR (MITI_PROT - MITI).
#   a: map of the BII difference MITI_PROT - MITI in 2100 (x 100).
#   b: contribution of the cells with and without added protection to the change of world BII (x 100); bars above zero
#      sum the cells where BII rises and bars below zero the cells where it falls; diamonds: net change.
#   c: land-cover change in the cells with and without added protection (Mha).
# Output: output/publication_figures_<ver>/main_v2/bii_spillover/
#   DATA_VERSION=261215 Rscript prog/main_v2/BII_spillover_draft.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "..", "supplementary", "supp_common.R"))
suppressPackageStartupMessages({ library(ncdf4); library(sf) })
sf_use_s2(FALSE)
out_dir <- file.path(dirname(main_output_dir), "main_v2", "bii_spillover")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
scenario_names <- c(scenario_names,
  NoAffNoBio = "SSP2NoAffNoBio_600C_2020NDC_NoCC_LandInt_global2",
  NoAffNoBio_PROT = "SSP2NoAffNoBio_protect_600C_2020NDC_NoCC_LandInt_global2")
contexts <- tribble(
  ~context,                         ~without,     ~with,
  "No mitigation",                  "BAU",        "PROT",
  "Mitigation without land CDR",    "NoAffNoBio", "NoAffNoBio_PROT",
  "Mitigation with land CDR",       "MITI",       "MITI_PROT")
keys <- unique(c(contexts$without, contexts$with))
year_index <- 11L
lon <- seq(-179.75, 179.75, by = 0.5)
lat <- seq(89.75, -89.75, by = -0.5)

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
cells <- expand.grid(i = seq_along(lon), j = seq_along(lat)) %>%
  mutate(lon = lon[i], lat = lat[j], area = area[cbind(i, j)], added_pct = added[cbind(i, j)],
         group = if_else(added_pct > 0, "Cells with added protection", "Cells without added protection"))
for (key in keys) cells[[paste0("bii_", key)]] <- bii[[key]][cbind(cells$i, cells$j)]

# World BII as in the AIM-PLUM aggregation, to check the reading of the grid.
world_bii <- sapply(keys, function(key) {
  b <- cells[[paste0("bii_", key)]]
  ok <- !is.na(b) & b > 0
  sum(b[ok] * cells$area[ok]) / sum(cells$area[ok])
})
print(round(100 * world_bii, 2))

# Panel b: contribution of the two groups of cells to the change of world BII (x 100), split into the cells where BII
# rises and the cells where it falls.
contribution <- contexts %>%
  rowwise() %>%
  reframe(context, {
    b0 <- cells[[paste0("bii_", without)]]
    b1 <- cells[[paste0("bii_", with)]]
    ok <- !is.na(b0) & b0 > 0 & !is.na(b1) & b1 > 0
    tibble(group = cells$group[ok], weighted_change = 100 * (b1[ok] - b0[ok]) * cells$area[ok] / sum(cells$area[ok]),
           area = cells$area[ok])
  }) %>%
  mutate(direction = if_else(weighted_change >= 0, "rise", "fall")) %>%
  group_by(context, group, direction) %>%
  summarise(contribution = sum(weighted_change), area_mha = sum(area), .groups = "drop") %>%
  mutate(context = factor(context, levels = contexts$context))
write_csv(contribution, file.path(out_dir, "bii_spillover_contribution.csv"))
print(as.data.frame(contribution), digits = 3)
print(as.data.frame(contribution %>% group_by(context, group) %>% summarise(net = sum(contribution), .groups = "drop")), digits = 3)

# Panel c: land-cover change of the two groups of cells (Mha).
land_change <- contexts %>%
  rowwise() %>%
  reframe(context, {
    bind_rows(lapply(names(land_classes), function(class) {
      k <- land_classes[[class]]
      d <- (land_share[[with]][, , k] - land_share[[without]][, , k])[cbind(cells$i, cells$j)] * cells$area
      tibble(class = class, group = cells$group, change = d)
    }))
  }) %>%
  group_by(context, group, class) %>%
  summarise(change_mha = sum(change), .groups = "drop") %>%
  mutate(context = factor(context, levels = contexts$context), class = factor(class, levels = names(land_classes)))
write_csv(land_change, file.path(out_dir, "bii_spillover_land_change.csv"))
print(as.data.frame(land_change %>% tidyr::pivot_wider(names_from = class, values_from = change_mha)), digits = 3)

# Panel a: map of the BII difference MITI_PROT - MITI.
map_data <- cells %>%
  transmute(lon, lat, difference = 100 * (bii_MITI_PROT - bii_MITI)) %>%
  filter(!is.na(difference), !is.na(cells$bii_MITI) & cells$bii_MITI > 0)
limit <- ceiling(quantile(abs(map_data$difference), 0.98) / 0.5) * 0.5
cat(sprintf("map colour range +-%g, cells beyond the range: %d of %d\n", limit, sum(abs(map_data$difference) > limit), nrow(map_data)))
world <- rnaturalearth::ne_countries(scale = "small", returnclass = "sf") %>% filter(iso_a3 != "ATA")
panel_a <- ggplot(map_data) +
  geom_tile(aes(lon, lat, fill = difference), width = 0.5, height = 0.5) +
  geom_sf(data = world, fill = NA, colour = "grey35", linewidth = 0.1) +
  scale_fill_gradient2(low = "#B2182B", mid = "#F7F7F7", high = "#2166AC", midpoint = 0, limits = c(-limit, limit),
                       oob = scales::squish, name = "BII difference, MITI_PROT − MITI (× 100)") +
  coord_sf(xlim = c(-180, 180), ylim = c(-58, 85), expand = FALSE) +
  theme_void(base_size = 12.5) +
  theme(legend.position = "bottom", legend.key.width = unit(1.4, "cm"), legend.title = element_text(size = 11.5),
        plot.tag = element_text(face = "bold", size = 14)) +
  guides(fill = guide_colourbar(title.position = "top"))
group_colours <- c(`Cells with added protection` = "#6A3D9A", `Cells without added protection` = "#E39150")
totals <- contribution %>% group_by(context) %>% summarise(total = sum(contribution), .groups = "drop")
panel_b <- ggplot(contribution, aes(context, contribution, fill = group)) +
  geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.3) +
  geom_col(width = 0.6) +
  geom_point(data = totals, aes(context, total), inherit.aes = FALSE, shape = 18, size = 3.5) +
  scale_fill_manual(values = group_colours, name = NULL) +
  scale_x_discrete(labels = scales::label_wrap(14)) +
  labs(x = NULL, y = "Change in world BII from\nadding protected areas (× 100)") +
  panel_theme + theme(legend.position = "bottom")
panel_c <- ggplot(land_change, aes(class, change_mha, fill = group)) +
  geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.3) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  facet_wrap(~context, nrow = 1, labeller = label_wrap_gen(22)) +
  scale_fill_manual(values = group_colours, name = NULL) +
  scale_x_discrete(labels = scales::label_wrap(12)) +
  labs(x = NULL, y = "Land-cover change from\nadding protected areas (Mha)") +
  panel_theme + theme(legend.position = "bottom", axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
                      strip.background = element_blank(), strip.text = element_text(face = "bold", size = 12))
figure <- (panel_a | panel_b) / panel_c + plot_layout(heights = c(1, 1), widths = c(1.6, 1)) +
  plot_annotation(tag_levels = "a") & theme(legend.position = "bottom")
ggsave(file.path(out_dir, "draft_bii_spillover.png"), figure, width = 14, height = 10, dpi = 300, bg = "white")
