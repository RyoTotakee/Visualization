#!/usr/bin/env Rscript
# Draft (exploratory, not a final figure): AIM-BIO species richness (SPnumber) and its comparison with BII.
# AIM-BIO gives, for each 0.5-degree cell, the number of species whose habitat is suitable under the land use of a
# scenario (files SPnumber_<taxon>_<run>_<year>_LU.tif, years 2030, 2050, 2070 and 2090, and the Current layer).
# Two aggregate measures are used:
#   occupancy: the sum over cells of species number x cell area, relative to the Current layer, which equals the change
#              of the area-weighted mean species richness (labelled species richness in the figures);
#   mean cell change: the mean over occupied cells (Current > 0) of (NS - NS_current) / NS_current.
# BII: area-weighted aggregates of AIM-PLUM/PREDICTS (data/<ver>/BII/csv), World and R5 regions.
# Regions of AIM-BIO cells: Natural Earth countries rasterised to the grid and mapped to R5 with the AIM-ALPHA
# country-to-region mapping (cty_reg_map).
# Output: output/publication_figures_<ver>/main_v2/species_richness/
#   DATA_VERSION=261215 Rscript prog/main_v2/Species_richness_draft.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "..", "main", "main_common.R"))
suppressPackageStartupMessages({
  library(terra)
  library(sf)
  library(scales)
  library(purrr)
  library(tibble)
})
theme_set(theme_classic(base_size = 13))
out_dir <- file.path(dirname(main_output_dir), "main_v2", "species_richness")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
save_draft <- function(plot, name, width, height) {
  ggsave(file.path(out_dir, paste0(name, ".png")), plot, width = width, height = height, dpi = 300, bg = "white")
}
bio_dir <- file.path(data_dir, "BIO", "SPnumber")
runs <- c(BAU = "Baseline", PROT = "PROT_BaU", MITI = "600C_2020NDC", MITI_PROT = "PROT_600C_2020NDC",
          NoAffNoBio = "NoAffNoBio_600C_2020NDC", NoAffNoBio_PROT = "PROT_NoAffNoBio_600C_2020NDC",
          FOODPOL_PROT = "PROT_FOODPOL_600C_2020NDC", LowCDR_FOODPOL_PROT = "PROT_LowCDR_FOODPOL_600C_2020NDC")
bii_runs <- c(BAU = "SSP2_BaU_NoCC", PROT = "SSP2_protect_BaU_NoCC", MITI = "SSP2_600C_2020NDC_NoCC",
              MITI_PROT = "SSP2_protect_600C_2020NDC_NoCC", NoAffNoBio = "SSP2NoAffNoBio_600C_2020NDC_NoCC",
              NoAffNoBio_PROT = "SSP2NoAffNoBio_protect_600C_2020NDC_NoCC", FOODPOL_PROT = "SSP2_FOODPOL_protect_600C_2020NDC_NoCC",
              LowCDR_FOODPOL_PROT = "SSP2LowCDR_FOODPOL_protect_600C_2020NDC_NoCC")
labels <- c(BAU = "BAU", PROT = "PROT", MITI = "MITI", MITI_PROT = "MITI_PROT", NoAffNoBio = "MITI, no land CDR",
            NoAffNoBio_PROT = "MITI_PROT, no land CDR", FOODPOL_PROT = "MITI_PROT + food policies",
            LowCDR_FOODPOL_PROT = "MITI_PROT + low land CDR\n+ food policies")
colours <- c(BAU = "#2B2B2B", PROT = "#8C8C8C", MITI = "#A0CBE8", MITI_PROT = "#4E79A7", NoAffNoBio = "#F1CE63",
             NoAffNoBio_PROT = "#B6992D", FOODPOL_PROT = "#59A14F", LowCDR_FOODPOL_PROT = "#6A3D9A")
taxa <- c(all_taxon = "All taxa", Amphibia = "Amphibians", Aves = "Birds", Mammalia = "Mammals", Plantae = "Plants",
          Reptilia = "Reptiles")
years <- c(2030L, 2050L, 2070L, 2090L)
tif <- function(key, taxon, year = NULL) {
  stem <- if (is.null(year)) sprintf("SPnumber_%s_Current.tif", taxon) else sprintf("SPnumber_%s_%s_%d_LU.tif", taxon, runs[[key]], year)
  file.path(bio_dir, paste0(runs[[key]], "_LU_Pmig"), stem)
}
stopifnot(all(file.exists(unlist(lapply(names(runs), function(k) lapply(names(taxa), function(t) sapply(years, function(y) tif(k, t, y))))))))
area <- cellSize(rast(tif("BAU", "all_taxon")), unit = "km")

# Regions (R5) of the cells.
countries <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf") %>%
  mutate(iso = if_else(iso_a3 == "-99", adm0_a3, iso_a3))
r5 <- rgdx.set(agmip_file, "cty_reg_map") %>% transmute(iso = as.character(cty), r5 = as.character(reg)) %>%
  filter(grepl("^R5", r5)) %>% distinct(iso, .keep_all = TRUE)
country_raster <- rasterize(vect(countries %>% inner_join(r5, by = "iso") %>% mutate(id = as.integer(factor(r5)))),
                            rast(tif("BAU", "all_taxon")), field = "id")
r5_levels <- levels(factor(r5$r5[r5$iso %in% countries$iso]))
cell_r5 <- r5_levels[values(country_raster)[, 1]]

# Cell values of all scenarios, taxa and years.
cache <- file.path(out_dir, "species_cells.rds")
if (!file.exists(cache)) {
  current <- sapply(names(taxa), function(t) values(rast(tif("BAU", t)))[, 1])
  future <- expand_grid(key = names(runs), taxon = names(taxa), year = years) %>%
    mutate(values = pmap(list(key, taxon, year), function(k, t, y) values(rast(tif(k, t, y)))[, 1]))
  saveRDS(list(current = current, future = future), cache)
}
cells <- readRDS(cache)
cell_area <- values(area)[, 1]
summary_of <- function(v, t, region = NULL) {
  cur <- cells$current[, t]
  use <- is.finite(cur) & cur > 0 & is.finite(v) & (is.null(region) | (!is.na(cell_r5) & cell_r5 %in% region))
  c(occupancy = 100 * (sum(v[use] * cell_area[use]) / sum(cur[use] * cell_area[use]) - 1),
    mean_cell = 100 * mean((v[use] - cur[use]) / cur[use]))
}
regions <- c(World = NA, setNames(r5_levels, r5_levels))
global <- cells$future %>%
  mutate(stats = pmap(list(values, taxon), function(v, t) {
    bind_rows(lapply(names(regions), function(r) {
      s <- summary_of(v, t, if (r == "World") NULL else regions[[r]])
      tibble(region = r, occupancy = s[["occupancy"]], mean_cell = s[["mean_cell"]])
    }))
  })) %>%
  select(-values) %>% unnest(stats)
# Equal-weight mean over the five taxa: all_taxon is the plain sum of the taxa, and birds hold about 70 % of it.
global <- bind_rows(global, global %>% filter(taxon != "all_taxon") %>% group_by(key, year, region) %>%
                      summarise(occupancy = mean(occupancy), mean_cell = mean(mean_cell), .groups = "drop") %>%
                      mutate(taxon = "taxa_mean"))
taxa <- c(taxa, taxa_mean = "Mean of the five taxa")
write_csv(global, file.path(out_dir, "species_summary.csv"))

# 1. Trajectories by taxon (world) ---------------------------------------------------------------------
traj <- global %>% filter(region == "World") %>%
  mutate(taxon = factor(unname(taxa[taxon]), levels = unname(taxa)), scenario = factor(unname(labels[key]), levels = unname(labels)))
trajectory_plot <- function(measure, y_label) {
  ggplot(traj, aes(year, .data[[measure]], colour = scenario)) +
    geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.3) +
    geom_line(linewidth = 0.8) + geom_point(size = 1.4) +
    facet_wrap(~taxon, nrow = 2, scales = "free_y") +
    scale_colour_manual(values = setNames(colours, unname(labels[names(colours)])), name = NULL) +
    scale_x_continuous(breaks = years) +
    labs(x = NULL, y = y_label) +
    theme(legend.position = "bottom", strip.background = element_blank(), strip.text = element_text(face = "bold"),
          panel.grid.major.y = element_line(colour = "grey90", linewidth = 0.3)) +
    guides(colour = guide_legend(nrow = 2))
}
save_draft(trajectory_plot("occupancy", "Species richness, area-weighted mean\n(change from current, %)"), "species_trajectory_occupancy", 13, 8)
save_draft(trajectory_plot("mean_cell", "Mean cell species richness\n(change from current, %)"), "species_trajectory_mean_cell", 13, 8)

# 2. Species richness and BII by scenario, 2090, change from BAU ------------------------------------------
bii <- lapply(names(bii_runs), function(k) {
  read_csv(file.path(data_dir, "BII", "csv", paste0("BII_regionagg_", bii_runs[[k]], "_LandInt_global2_default_area.csv")),
           show_col_types = FALSE) %>% transmute(key = k, region, bii_2090 = 100 * v_2090, bii_2020 = 100 * v_2020)
}) %>% bind_rows()
bii <- bii %>% mutate(region = recode(region, `R5OECD90+EU` = "R5OECD90+EU"))
scenario_2090 <- global %>% filter(year == 2090, taxon %in% c("all_taxon", "taxa_mean")) %>%
  group_by(region, taxon) %>% mutate(species = occupancy - occupancy[key == "BAU"]) %>% ungroup() %>%
  select(key, region, taxon, species) %>% pivot_wider(names_from = taxon, values_from = species) %>%
  rename(species_all = all_taxon, species = taxa_mean) %>%
  inner_join(bii %>% group_by(region) %>% mutate(bii = bii_2090 - bii_2090[key == "BAU"]) %>% ungroup() %>% select(key, region, bii),
             by = c("key", "region"))
write_csv(scenario_2090, file.path(out_dir, "species_bii_2090.csv"))
world <- scenario_2090 %>% filter(region == "World", key != "BAU") %>%
  mutate(scenario = factor(unname(labels[key]), levels = unname(labels))) %>%
  pivot_longer(c(bii, species_all, species), names_to = "measure", values_to = "change") %>%
  mutate(measure = factor(recode(measure, species_all = "Species richness, all taxa summed\n(% points vs BAU)",
                                 species = "Species richness, mean of five taxa\n(% points vs BAU)", bii = "BII x 100\n(points vs BAU)"),
                          levels = c("BII x 100\n(points vs BAU)", "Species richness, all taxa summed\n(% points vs BAU)",
                                     "Species richness, mean of five taxa\n(% points vs BAU)")))
p_bars <- ggplot(world, aes(scenario, change, fill = key)) +
  geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.3) +
  geom_col(width = 0.7) +
  facet_wrap(~measure, scales = "free_y") +
  scale_fill_manual(values = colours, guide = "none") +
  labs(x = NULL, y = "Change from BAU in 2090") +
  theme(axis.text.x = element_text(angle = 40, hjust = 1), strip.background = element_blank(), strip.text = element_text(face = "bold"),
        panel.grid.major.y = element_line(colour = "grey90", linewidth = 0.3))
region_names <- c(World = "World", `R5OECD90+EU` = "OECD90+EU", R5REF = "Reforming economies", R5ASIA = "Asia",
                  R5MAF = "Middle East & Africa", R5LAM = "Latin America")
p_scatter <- ggplot(scenario_2090 %>% filter(key != "BAU") %>% mutate(region = factor(unname(region_names[region]), levels = unname(region_names))),
                    aes(bii, species, colour = key)) +
  geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.3) + geom_vline(xintercept = 0, colour = "grey70", linewidth = 0.3) +
  geom_point(size = 2.6) +
  facet_wrap(~region, nrow = 2, scales = "free") +
  scale_colour_manual(values = colours, labels = labels, name = NULL) +
  labs(x = "BII x 100, change from BAU in 2090 (points)", y = "Species richness, mean of five taxa,\nchange from BAU in 2090 (% points)") +
  theme(legend.position = "bottom", strip.background = element_blank(), strip.text = element_text(face = "bold")) +
  guides(colour = guide_legend(nrow = 2))
save_draft(p_bars / p_scatter + plot_layout(heights = c(1, 1.4)) + plot_annotation(tag_levels = "a"), "species_vs_bii_scenarios", 15, 13)

# 3. 2 x 2 decomposition, 2090 (world): species by taxon and BII -----------------------------------------
decomp <- global %>% filter(year == 2090, region == "World") %>% select(key, taxon, occupancy) %>%
  pivot_wider(names_from = key, values_from = occupancy) %>%
  transmute(measure = unname(taxa[taxon]), Mitigation = MITI - BAU, Protection = PROT - BAU,
            Interaction = MITI_PROT - MITI - PROT + BAU, total = MITI_PROT - BAU)
bii_world <- bii %>% filter(region == "World") %>% select(key, bii_2090) %>% deframe()
decomp <- bind_rows(decomp, tibble(measure = "BII x 100", Mitigation = bii_world[["MITI"]] - bii_world[["BAU"]],
                                   Protection = bii_world[["PROT"]] - bii_world[["BAU"]],
                                   Interaction = bii_world[["MITI_PROT"]] - bii_world[["MITI"]] - bii_world[["PROT"]] + bii_world[["BAU"]],
                                   total = bii_world[["MITI_PROT"]] - bii_world[["BAU"]]))
write_csv(decomp, file.path(out_dir, "species_bii_decomposition_2090.csv"))
print(as.data.frame(decomp), digits = 3)
p_decomp <- ggplot(decomp %>% pivot_longer(c(Mitigation, Protection, Interaction), names_to = "effect", values_to = "change") %>%
                     mutate(effect = factor(effect, levels = c("Interaction", "Protection", "Mitigation")),
                            measure = factor(measure, levels = c(unname(taxa), "BII x 100"))),
                   aes(measure, change, fill = effect)) +
  geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.3) +
  geom_col(width = 0.6) +
  geom_point(data = decomp %>% mutate(measure = factor(measure, levels = c(unname(taxa), "BII x 100"))),
             aes(measure, total), inherit.aes = FALSE, shape = 18, size = 3.5) +
  scale_fill_manual(values = c(Mitigation = "#F28E2B", Protection = "#59A14F", Interaction = "#4E79A7"),
                    breaks = c("Mitigation", "Protection", "Interaction"), name = NULL) +
  labs(x = NULL, y = "Change from BAU in 2090\n(species richness: % points; BII x 100: points)") +
  theme(legend.position = "bottom", panel.grid.major.y = element_line(colour = "grey90", linewidth = 0.3))
save_draft(p_decomp, "species_bii_decomposition", 11, 6.5)

# 4. Maps of cell changes in species richness (all taxa), 2090 --------------------------------------------
world_sf <- rnaturalearth::ne_countries(scale = "small", returnclass = "sf") %>% filter(admin != "Antarctica")
xy <- xyFromCell(area, seq_len(ncell(area)))
cell_value <- function(key) cells$future$values[[which(cells$future$key == key & cells$future$taxon == "all_taxon" & cells$future$year == 2090)]]
contrasts <- c(`MITI − BAU` = "MITI|BAU", `PROT − BAU` = "PROT|BAU", `MITI_PROT − MITI` = "MITI_PROT|MITI",
               `MITI_PROT + food policies − MITI_PROT` = "FOODPOL_PROT|MITI_PROT")
occupied <- cells$current[, "all_taxon"] > 0
maps <- bind_rows(lapply(names(contrasts), function(n) {
  k <- strsplit(contrasts[[n]], "\\|")[[1]]
  tibble(x = xy[, 1], y = xy[, 2], contrast = n, change = 100 * (cell_value(k[1]) - cell_value(k[2])) / cells$current[, "all_taxon"])[occupied, ]
})) %>% filter(is.finite(change)) %>% mutate(contrast = factor(contrast, levels = names(contrasts)))
cap <- 10
cat("cells beyond +-", cap, "%:", sum(abs(maps$change) > cap), "of", nrow(maps), "\n")
p_maps <- ggplot(maps, aes(x, y, fill = pmax(-cap, pmin(cap, change)))) +
  geom_tile(width = .5, height = .5) +
  geom_sf(data = world_sf, fill = NA, colour = "grey30", linewidth = .1, inherit.aes = FALSE) +
  facet_wrap(~contrast, ncol = 2) +
  scale_fill_gradientn(colours = rev(RColorBrewer::brewer.pal(11, "PRGn"))[11:1], limits = c(-cap, cap),
                       name = "Change in species richness, all taxa, 2090 (% of current richness of the cell)") +
  coord_sf(xlim = c(-180, 180), ylim = c(-60, 84), expand = FALSE) +
  theme_void(base_size = 12) +
  theme(legend.position = "bottom", legend.key.width = unit(20, "mm"), legend.key.height = unit(3, "mm"),
        strip.text = element_text(face = "bold")) +
  guides(fill = guide_colourbar(title.position = "top"))
save_draft(p_maps, "species_change_maps", 14, 8.5)
