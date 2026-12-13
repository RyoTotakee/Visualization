#!/usr/bin/env Rscript
# Why the world crop yield rises with protection (MITI_PROT - MITI, 2100) while regional yields do not, from the Fig4c-d data:
# 1) yield change by region and for the world, 2) crop area change against the region's yield level.
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(ggplot2)
  library(ggrepel)
})

script_path <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))
project_dir <- dirname(dirname(script_path))
data_version <- Sys.getenv("DATA_VERSION", "261209")
output_root <- file.path(project_dir, "output", paste0("publication_figures_", data_version))
theme_set(theme_classic(base_size = 11))
save_figure <- function(plot, name, width, height) {
  ggsave(file.path(output_root, "scenario_messages", paste0(name, ".png")), plot, width = width, height = height, units = "in", dpi = 220, bg = "white")
  ggsave(file.path(output_root, "scenario_messages", paste0(name, ".pdf")), plot, width = width, height = height, units = "in", device = cairo_pdf, bg = "white")
}
region_labels <- c(World = "World", R10AFRICA = "Africa", `R10CHINA+` = "China+", R10EUROPE = "Europe", `R10INDIA+` = "India+",
                   R10LATIN_AM = "Latin America", R10MIDDLE_EAST = "Middle East", R10NORTH_AM = "North America",
                   R10PAC_OECD = "Pacific OECD", R10REF_ECON = "Reforming economies", R10REST_ASIA = "Rest of Asia")

regions <- read_csv(file.path(output_root, "source_data", "figure_4cd_production_decomposition.csv"), show_col_types = FALSE) %>%
  filter(comparison == "miti_prot_minus_miti") %>%
  transmute(label = region_labels[region],
            yield_change_pct = 100 * (yield_to / yield_from - 1),
            area_change_mha = (area_to - area_from) / 1000,
            yield_level = yield_from)
world_yield <- regions$yield_level[regions$label == "World"]
regions <- regions %>% mutate(relative_yield = yield_level / world_yield)

# 1) yield change: regions mostly fall or stay, the world rises
yield_plot <- ggplot(regions, aes(reorder(label, yield_change_pct), yield_change_pct, fill = label == "World")) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
  geom_col(width = .65) +
  coord_flip() +
  scale_fill_manual(values = c(`TRUE` = "grey20", `FALSE` = "#80B1D3"), guide = "none") +
  labs(x = NULL, y = "Crop yield change (%)", title = "Crop yield: MITI_PROT vs MITI, 2100")
save_figure(yield_plot, "protection_yield_by_region", 5.5, 4.2)

# 2) where crop area is lost and gained, against the region's yield (world mean = 1)
area_plot <- ggplot(filter(regions, label != "World"), aes(relative_yield, area_change_mha)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = .3) +
  geom_vline(xintercept = 1, colour = "grey50", linewidth = .3, linetype = "dashed") +
  geom_point(size = 3, colour = "#2166AC") +
  geom_text_repel(aes(label = label), size = 3.3, seed = 1) +
  labs(x = "Crop yield of the region in MITI (world mean = 1)", y = "Crop area change (Mha)",
       title = "Crop area: MITI_PROT vs MITI, 2100")
save_figure(area_plot, "protection_area_vs_yield", 5.5, 4.5)
