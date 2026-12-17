#!/usr/bin/env Rscript
# Draft (not a final figure): net change of the grid-cell share of food cropland, bioenergy cropland and planted
# forest when protected areas are added under mitigation (MITI_PROT - MITI, 2100), AIM-PLUM 0.5-degree maps.
# The colour scale is shared by the three maps and capped at +-cap percentage points; larger changes take the end
# colour. Cells where the class is absent in both scenarios are not drawn.
# Output: output/publication_figures_<ver>/main_v2/draft_figure_2_maps
#   DATA_VERSION=261215 Rscript prog/main_v2/Figure2_maps_draft.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "..", "main", "main_common.R"))
suppressPackageStartupMessages({
  library(terra)
  library(sf)
  library(scales)
})
draft_dir <- file.path(dirname(main_output_dir), "main_v2")
target_year <- 2100L
cap <- 10
grid_years <- c(2005L, 2010L, seq(2020L, 2100L, by = 10L))
nc_file <- function(key) file.path(data_dir, "PLUM", "nc", paste0("AIM-LUmap_", scenario_names[[key]], ".nc"))
classes <- c(food = 1L, bioenergy = 2L, planted_forest = 5L)
class_labels <- c(food = "Food cropland (incl. fallow)", bioenergy = "Bioenergy cropland", planted_forest = "Planted forest")
read_share <- function(key) {
  x <- rast(nc_file(key), subds = "LC_area_share")[[paste0("LC_area_share_lc_class=", classes, "_", match(target_year, grid_years))]]
  names(x) <- names(classes)
  x
}
miti <- read_share("MITI")
prot <- read_share("MITI_PROT")
world_sf <- rnaturalearth::ne_countries(scale = "small", returnclass = "sf") %>% filter(admin != "Antarctica")
cells <- bind_rows(lapply(names(classes), function(k) {
  d <- as.data.frame(c(miti[[k]], prot[[k]]), xy = TRUE, na.rm = FALSE)
  names(d)[3:4] <- c("miti", "prot")
  d %>% filter((coalesce(miti, 0) > 0) | (coalesce(prot, 0) > 0)) %>%
    transmute(x, y, class = k, change_pp = 100 * (coalesce(prot, 0) - coalesce(miti, 0)))
}))
summary_table <- cells %>% group_by(class) %>%
  summarise(cells = n(), beyond_cap = sum(abs(change_pp) > cap), max_abs = max(abs(change_pp)), .groups = "drop")
print(as.data.frame(summary_table), digits = 3)
write_csv(summary_table, file.path(draft_dir, "draft_figure_2_maps_summary.csv"))

map_panel <- function(k, tag) {
  ggplot() +
    geom_sf(data = world_sf, fill = "grey95", colour = NA) +
    geom_tile(data = cells %>% filter(class == k), aes(x, y, fill = pmax(-cap, pmin(cap, change_pp))), width = .5, height = .5) +
    geom_sf(data = world_sf, fill = NA, colour = "grey35", linewidth = .1) +
    scale_fill_gradientn(colours = RColorBrewer::brewer.pal(11, "RdBu"), limits = c(-cap, cap),
                         breaks = seq(-cap, cap, 5), labels = c(sprintf("≤%d", -cap), -5, 0, 5, sprintf("≥%d", cap)),
                         name = "Change in grid-cell share,\nMITI_PROT − MITI, 2100 (percentage points)") +
    coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE) +
    labs(title = class_labels[[k]], tag = tag) +
    theme_void(base_size = 8.5) +
    theme(plot.title = element_text(face = "bold", size = 8.5), plot.tag = element_text(face = "bold", size = 10),
          legend.position = "bottom", legend.title = element_text(size = 7.5, hjust = .5),
          legend.key.width = unit(14, "mm"), legend.key.height = unit(2.5, "mm")) +
    guides(fill = guide_colourbar(title.position = "top"))
}
figure <- (map_panel("food", "a") / map_panel("bioenergy", "b") / map_panel("planted_forest", "c")) +
  plot_layout(guides = "collect") & theme(legend.position = "bottom")
ggsave(file.path(draft_dir, "draft_figure_2_maps.png"), figure, width = 7.2, height = 9.6, dpi = 400, bg = "white")
ggsave(file.path(draft_dir, "draft_figure_2_maps.pdf"), figure, width = 7.2, height = 9.6, device = cairo_pdf, bg = "white")
