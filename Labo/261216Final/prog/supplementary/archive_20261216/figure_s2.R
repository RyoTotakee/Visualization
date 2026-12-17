#!/usr/bin/env Rscript
# Supplementary Figure S2: yields of land-based CDR in AIM-PLUM (0.5-degree inputs).
#   a: carbon uptake of afforestation (VISIT forest growth function, ACFout of AFRCUR, the afforestation type used by
#      AIM-PLUM), Mg C per ha per year.
#   b: bioenergy crop yield, the mean of rainfed Miscanthus and switchgrass yields of H08 (YIELDBIO_H08), t per ha per
#      year.
#   DATA_VERSION=261215 Rscript prog/supplementary/figure_s2.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "supp_common.R"))
suppressPackageStartupMessages({
  library(sf)
  library(scales)
})
input_dir <- file.path(data_dir, "InputData")
world_sf <- rnaturalearth::ne_countries(scale = "small", returnclass = "sf") %>% filter(admin != "Antarctica")
grid <- rgdx.set(file.path(input_dir, "data_prep.gdx"), "MAP_GIJ") %>%
  transmute(G = as.integer(as.character(G)), I = as.integer(as.character(I)), J = as.integer(as.character(J)),
            lon = -180 + (J - .5) * .5, lat = 90 - (I - .5) * .5)
afforestation <- rgdx.param(file.path(input_dir, "visit_forest_growth_function.gdx"), "ACFout") %>%
  filter(as.character(LAFR) == "AFRCUR") %>%
  transmute(G = as.integer(as.character(G)), value = as.numeric(ACFout))
read_h08 <- function(symbol) {
  rgdx.param(file.path(input_dir, "H08_yield_num_gdx.gdx"), symbol) %>%
    transmute(I = as.integer(as.character(i)), J = as.integer(as.character(j)), value = as.numeric(value))
}
bioenergy <- full_join(read_h08("yield_miscanthus_rainfed_num"), read_h08("yield_swichgrass_rainfed_num"),
                       by = c("I", "J"), suffix = c("_miscanthus", "_switchgrass")) %>%
  transmute(I, J, value = (coalesce(value_miscanthus, 0) + coalesce(value_switchgrass, 0)) / 2 / 1000)
yields <- bind_rows(grid %>% inner_join(afforestation, by = "G") %>% mutate(input = "afforestation"),
                    grid %>% inner_join(bioenergy, by = c("I", "J")) %>% mutate(input = "bioenergy")) %>%
  filter(value > 0)
write_csv(yields %>% select(input, lon, lat, value), file.path(supp_data_dir, "figure_s2.csv.gz"))
yield_map <- function(key, legend, colours, tag) {
  ggplot(filter(yields, input == key), aes(lon, lat, fill = value)) +
    geom_tile(width = .5, height = .5) +
    geom_sf(data = world_sf, fill = NA, colour = "grey30", linewidth = .12, inherit.aes = FALSE) +
    scale_fill_gradientn(colours = colours, limits = c(0, NA), name = legend) +
    coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE) +
    labs(tag = tag) +
    theme_void(base_size = 12) +
    theme(plot.tag = element_text(face = "bold", size = 14), legend.position = "bottom",
          legend.key.width = unit(16, "mm"), legend.key.height = unit(3, "mm")) +
    guides(fill = guide_colourbar(title.position = "top"))
}
figure <- yield_map("afforestation", "Carbon uptake of afforestation (Mg C per ha per year)", c("#FFFFCC", "#238443"), "a") /
  yield_map("bioenergy", "Bioenergy crop yield (t per ha per year)", c("#FFF7BC", "#D95F0E", "#7F2704"), "b")
save_supp_figure(figure, "figure_s2", 9, 10)
