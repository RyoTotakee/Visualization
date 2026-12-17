#!/usr/bin/env Rscript
# Draft (exploratory): AIM/BIO species richness shown as in Hirata et al. (2024, Commun. Earth Environ. 5:259).
# Data: SPnumber_all_taxon_<run>_<year>_LU.tif, the land-use-only projection (future land use, current climate) with
# dispersal-limited migration (Pmig), all species of the five taxa pooled, 0.5-degree grid, 2030-2090.
#   1. Change in species richness of each grid, (NS_future - NS_current) / NS_current: median and 25th and 75th
#      percentiles over the grids with current species (Hirata et al., Fig. 1a), and the area-weighted mean.
#   2. Maps of scenario differences, (NS_scenario - NS_reference) / NS_current, 2090 (Hirata et al., Fig. 2).
#   3. Sensitive grids (difference < -0.1 or > 0.1): the most occupied land category in the current period, the reference
#      and the scenario (Hirata et al., Fig. 3). AIM/PLUM classes are merged to the five AIM/BIO categories as assumed
#      here: cropland = food and bioenergy cropland; forest = natural forest, planted forest and abandoned planted
#      forest; pasture; other natural land = other natural land and restored cropland and pasture; settled = built-up.
#   4. Regions (17 AIM regions): change in species richness against the land used for CDR and against BII.
# Scenarios shown: BAU, PROT, MITI, MITI_PROT, + food policies, + low land CDR + food policies. The runs without land
# CDR (NoAffNoBio) are used only for the contribution of land CDR (MITI - MITI without land CDR).
#   DATA_VERSION=261215 Rscript prog/main_v2/Species_richness_hirata_draft.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "..", "main", "main_common.R"))
suppressPackageStartupMessages({
  library(terra)
  library(sf)
  library(scales)
  library(purrr)
})
theme_set(theme_classic(base_size = 13))
out_dir <- file.path(dirname(main_output_dir), "main_v2", "species_richness", "hirata_style")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
save_draft <- function(plot, name, width, height) ggsave(file.path(out_dir, paste0(name, ".png")), plot, width = width, height = height, dpi = 300, bg = "white")
bio_dir <- file.path(data_dir, "BIO", "SPnumber")
runs <- c(BAU = "Baseline", PROT = "PROT_BaU", MITI = "600C_2020NDC", MITI_PROT = "PROT_600C_2020NDC",
          FOODPOL_PROT = "PROT_FOODPOL_600C_2020NDC", LowCDR_FOODPOL_PROT = "PROT_LowCDR_FOODPOL_600C_2020NDC",
          NoCDR = "NoAffNoBio_600C_2020NDC", NoCDR_PROT = "PROT_NoAffNoBio_600C_2020NDC")
plum_runs <- c(BAU = "SSP2_BaU_NoCC", PROT = "SSP2_protect_BaU_NoCC", MITI = "SSP2_600C_2020NDC_NoCC",
               MITI_PROT = "SSP2_protect_600C_2020NDC_NoCC", FOODPOL_PROT = "SSP2_FOODPOL_protect_600C_2020NDC_NoCC",
               LowCDR_FOODPOL_PROT = "SSP2LowCDR_FOODPOL_protect_600C_2020NDC_NoCC", NoCDR = "SSP2NoAffNoBio_600C_2020NDC_NoCC",
               NoCDR_PROT = "SSP2NoAffNoBio_protect_600C_2020NDC_NoCC")
shown <- c("BAU", "PROT", "MITI", "MITI_PROT", "FOODPOL_PROT", "LowCDR_FOODPOL_PROT")
labels <- c(BAU = "BAU", PROT = "PROT", MITI = "MITI", MITI_PROT = "MITI_PROT", FOODPOL_PROT = "+ food policies",
            LowCDR_FOODPOL_PROT = "+ low land CDR + food policies")
colours <- c(BAU = "#2B2B2B", PROT = "#8C8C8C", MITI = "#A0CBE8", MITI_PROT = "#4E79A7", FOODPOL_PROT = "#59A14F",
             LowCDR_FOODPOL_PROT = "#6A3D9A")
years <- c(2030L, 2050L, 2070L, 2090L)
tif <- function(key, year = NULL) file.path(bio_dir, paste0(runs[[key]], "_LU_Pmig"),
  if (is.null(year)) "SPnumber_all_taxon_Current.tif" else sprintf("SPnumber_all_taxon_%s_%d_LU.tif", runs[[key]], year))
template <- rast(tif("BAU"))
current <- values(template)[, 1]
area <- values(cellSize(template, unit = "km"))[, 1]
occupied <- is.finite(current) & current > 0
ns <- lapply(names(runs), function(k) sapply(years, function(y) values(rast(tif(k, y)))[, 1]))
names(ns) <- names(runs)
change <- function(key, year) (ns[[key]][, match(year, years)] - current) / current

# 1. Trajectories --------------------------------------------------------------------------------------
trajectory <- expand_grid(key = shown, year = years) %>%
  mutate(stats = map2(key, year, function(k, y) {
    v <- change(k, y)[occupied]
    tibble(median = median(v, na.rm = TRUE), lower = quantile(v, .25, na.rm = TRUE), upper = quantile(v, .75, na.rm = TRUE),
           area_mean = sum((ns[[k]][, match(y, years)] * area)[occupied]) / sum((current * area)[occupied]) - 1)
  })) %>% unnest(stats) %>%
  mutate(scenario = factor(unname(labels[key]), levels = unname(labels)))
write_csv(trajectory, file.path(out_dir, "trajectory.csv"))
print(as.data.frame(trajectory %>% filter(year == 2090) %>% select(key, median, lower, upper, area_mean)), digits = 3)
scenario_scales <- list(scale_colour_manual(values = setNames(colours, unname(labels[names(colours)])), name = NULL))
p_median <- ggplot(trajectory, aes(year, colour = scenario)) +
  geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.3) +
  geom_line(aes(y = median), linewidth = 0.9) + geom_point(aes(y = median), size = 1.6) +
  geom_line(aes(y = lower), linetype = "dashed", linewidth = 0.5) + geom_line(aes(y = upper), linetype = "dashed", linewidth = 0.5) +
  scenario_scales + scale_x_continuous(breaks = years) +
  labs(x = NULL, y = "Change in species richness of each grid\n(median; dashed: 25th and 75th percentiles)", tag = "a") +
  theme(legend.position = "bottom", panel.grid.major.y = element_line(colour = "grey90", linewidth = 0.3)) +
  guides(colour = guide_legend(nrow = 2))
p_mean <- ggplot(trajectory, aes(year, area_mean, colour = scenario)) +
  geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.3) +
  geom_line(linewidth = 0.9) + geom_point(size = 1.6) +
  scenario_scales + scale_x_continuous(breaks = years) +
  labs(x = NULL, y = "Change in species richness,\narea-weighted mean over grids", tag = "b") +
  theme(legend.position = "bottom", panel.grid.major.y = element_line(colour = "grey90", linewidth = 0.3)) +
  guides(colour = guide_legend(nrow = 2))
save_draft((p_median | p_mean) + plot_layout(guides = "collect") & theme(legend.position = "bottom"), "trajectory", 13, 6.5)

# 2. Maps of scenario differences, 2090 --------------------------------------------------------------------
contrasts <- c(`MITI − BAU` = "MITI|BAU", `PROT − BAU` = "PROT|BAU", `MITI_PROT − MITI` = "MITI_PROT|MITI",
               `+ food policies − MITI_PROT` = "FOODPOL_PROT|MITI_PROT",
               `+ low land CDR + food policies − + food policies` = "LowCDR_FOODPOL_PROT|FOODPOL_PROT",
               `Land CDR: MITI − MITI without land CDR` = "MITI|NoCDR")
difference <- function(pair) { k <- strsplit(pair, "\\|")[[1]]; (ns[[k[1]]][, 4] - ns[[k[2]]][, 4]) / current }
xy <- xyFromCell(template, seq_len(ncell(template)))
maps <- bind_rows(lapply(names(contrasts), function(n) {
  tibble(x = xy[, 1], y = xy[, 2], contrast = n, value = difference(contrasts[[n]]))[occupied, ]
})) %>% filter(is.finite(value)) %>% mutate(contrast = factor(contrast, levels = names(contrasts)))
sensitive_share <- maps %>% group_by(contrast) %>% summarise(lower = mean(value < -0.1), higher = mean(value > 0.1), .groups = "drop")
print(as.data.frame(sensitive_share), digits = 3)
world_sf <- rnaturalearth::ne_countries(scale = "small", returnclass = "sf") %>% filter(admin != "Antarctica")
p_maps <- ggplot(maps, aes(x, y, fill = pmax(-0.3, pmin(0.3, value)))) +
  geom_tile(width = .5, height = .5) +
  geom_sf(data = world_sf, fill = NA, colour = "grey30", linewidth = .1, inherit.aes = FALSE) +
  facet_wrap(~contrast, ncol = 2) +
  scale_fill_gradientn(colours = c("#2C7BB6", "#ABD9E9", "#FFFFBF", "#FDAE61", "#D7191C")[5:1], values = rescale(c(-0.3, -0.1, 0, 0.1, 0.3)),
                       limits = c(-0.3, 0.3), breaks = c(-0.3, -0.1, 0.1, 0.3),
                       labels = c("≤−0.3", "−0.1", "0.1", "≥0.3"),
                       name = "Difference in species richness, 2090, (NS scenario − NS reference) / NS current") +
  coord_sf(xlim = c(-180, 180), ylim = c(-60, 84), expand = FALSE) +
  theme_void(base_size = 12) +
  theme(legend.position = "bottom", legend.key.width = unit(22, "mm"), legend.key.height = unit(3, "mm"),
        strip.text = element_text(face = "bold")) +
  guides(fill = guide_colourbar(title.position = "top"))
save_draft(p_maps, "difference_maps", 14, 12)

# 3. Land categories of sensitive grids ----------------------------------------------------------------------
grid_years <- c(2005L, 2010L, seq(2020L, 2100L, by = 10L))
categories <- c("Cropland", "Forest", "Pasture", "Other natural land", "Settled")
dominant <- function(key, year) {
  r <- rast(file.path(data_dir, "PLUM", "nc", paste0("AIM-LUmap_", plum_runs[[key]], "_LandInt_global2.nc")), subds = "LC_area_share")
  v <- values(crop(r[[paste0("LC_area_share_lc_class=", 1:10, "_", match(year, grid_years))]], template))
  v[!is.finite(v)] <- 0
  m <- cbind(v[, 1] + v[, 2], v[, 4] + v[, 5] + v[, 8], v[, 3], v[, 9] + v[, 6] + v[, 7], v[, 10])
  out <- categories[max.col(m, ties.method = "first")]
  out[rowSums(m) <= 0] <- NA
  out
}
sankey_data <- function(scenario, reference) {
  d <- difference(paste(scenario, reference, sep = "|"))
  tibble(current = dominant(reference, 2020L), reference = dominant(reference, 2090L), scenario = dominant(scenario, 2090L),
         effect = case_when(d < -0.1 ~ "Negative (difference < −0.1)", d > 0.1 ~ "Positive (difference > 0.1)"))[occupied, ] %>%
    filter(!is.na(effect), !is.na(current), !is.na(reference), !is.na(scenario)) %>%
    count(effect, current, reference, scenario, name = "grids") %>% mutate(flow = row_number())
}
axis_labels <- c(labels, NoCDR = "MITI without\nland CDR")
category_colours <- c(Cropland = "#E6A817", Forest = "#2E8B57", Pasture = "#B8D98C", `Other natural land` = "#7F7F7F", Settled = "#B07AA1")
sankey_panel <- function(scenario, reference, title) {
  d <- sankey_data(scenario, reference)
  write_csv(d, file.path(out_dir, sprintf("sensitive_grids_%s_vs_%s.csv", scenario, reference)))
  lodes <- d %>% pivot_longer(c(current, reference, scenario), names_to = "axis", values_to = "category") %>%
    mutate(axis = factor(axis, levels = c("current", "reference", "scenario")), category = factor(category, levels = categories))
  ggplot(lodes, aes(axis, stratum = category, alluvium = flow, y = grids)) +
    ggalluvial::geom_flow(fill = "grey60", alpha = 0.5, width = 0.2) +
    ggalluvial::geom_stratum(aes(fill = category), width = 0.2, colour = "white", linewidth = 0.2) +
    facet_wrap(~effect, scales = "free_y") +
    scale_fill_manual(values = category_colours, name = NULL, drop = FALSE) +
    scale_x_discrete(labels = c(current = "Current\n(2020)", reference = paste0(axis_labels[[reference]], "\n(2090)"),
                                scenario = paste0(axis_labels[[scenario]], "\n(2090)"))) +
    labs(x = NULL, y = "Grids", title = title) +
    theme(strip.background = element_blank(), strip.text = element_text(face = "bold"), plot.title = element_text(face = "bold"),
          axis.line = element_blank(), axis.ticks = element_blank())
}
save_draft((sankey_panel("MITI_PROT", "MITI", "Protection under mitigation: MITI_PROT vs MITI") /
              sankey_panel("FOODPOL_PROT", "MITI_PROT", "Food policies: + food policies vs MITI_PROT") /
              sankey_panel("MITI", "NoCDR", "Land CDR: MITI vs MITI without land CDR")) +
             plot_layout(guides = "collect") & theme(legend.position = "bottom"), "sensitive_grid_land_categories", 13, 16)

# 4. Regions (17 AIM regions) ------------------------------------------------------------------------------
countries <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf") %>% mutate(iso = if_else(iso_a3 == "-99", adm0_a3, iso_a3))
regions17 <- c("XER", "CAN", "CIS", "USA", "XE25", "CHN", "XSE", "JPN", "TUR", "XME", "XSA", "XNF", "IND", "XLM", "XAF", "BRA", "XOC")
map17 <- rgdx.set(agmip_file, "cty_reg_map") %>% transmute(iso = as.character(cty), region = as.character(reg)) %>%
  filter(region %in% regions17) %>% distinct(iso, .keep_all = TRUE)
region_raster <- rasterize(vect(countries %>% inner_join(map17, by = "iso") %>% mutate(id = match(region, regions17))), template, field = "id")
cell_region <- regions17[values(region_raster)[, 1]]
cdr_share <- function(key) {
  r <- rast(file.path(data_dir, "PLUM", "nc", paste0("AIM-LUmap_", plum_runs[[key]], "_LandInt_global2.nc")), subds = "LC_area_share")
  v <- values(crop(r[[paste0("LC_area_share_lc_class=", c(2, 5), "_", match(2090L, grid_years))]], template)); v[!is.finite(v)] <- 0
  rowSums(v)
}
bii <- lapply(c("MITI", "MITI_PROT", "FOODPOL_PROT", "LowCDR_FOODPOL_PROT"), function(k)
  read_csv(file.path(data_dir, "BII", "csv", paste0("BII_regionagg_", plum_runs[[k]], "_LandInt_global2_default_area.csv")), show_col_types = FALSE) %>%
    transmute(key = k, region, bii = v_2090 - v_2020)) %>% bind_rows()
regional <- lapply(c("MITI", "MITI_PROT", "FOODPOL_PROT", "LowCDR_FOODPOL_PROT"), function(k) {
  cdr <- cdr_share(k)
  tibble(region = cell_region, area, current, future = ns[[k]][, 4], cdr, ok = occupied) %>%
    filter(ok, !is.na(region)) %>% group_by(region) %>%
    summarise(species = sum(future * area) / sum(current * area) - 1, cdr = 100 * sum(cdr * area) / sum(area), .groups = "drop") %>%
    mutate(key = k)
}) %>% bind_rows() %>% inner_join(bii, by = c("key", "region")) %>%
  mutate(scenario = factor(unname(labels[key]), levels = unname(labels)))
write_csv(regional, file.path(out_dir, "regions.csv"))
region_plot <- function(x, x_label, tag) {
  ggplot(regional, aes(.data[[x]], species, colour = scenario)) +
    geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.3) +
    geom_point(size = 2.4) + geom_smooth(method = "lm", se = FALSE, linewidth = 0.6, formula = y ~ x) +
    scenario_scales + labs(x = x_label, y = "Change in species richness from current, 2090\n(area-weighted mean over the grids of the region)", tag = tag) +
    theme(legend.position = "bottom")
}
save_draft((region_plot("cdr", "Land for CDR in 2090 (bioenergy cropland and planted forest, % of land)", "a") |
              region_plot("bii", "Change in BII, 2020-2090", "b")) + plot_layout(guides = "collect") & theme(legend.position = "bottom"),
           "regions", 14, 6.5)
cat("Land CDR contribution (MITI - MITI without land CDR), area-weighted mean change:",
    round(sum(((ns$MITI[, 4] - ns$NoCDR[, 4]) * area)[occupied]) / sum((current * area)[occupied]), 4),
    "; with protection:", round(sum(((ns$MITI_PROT[, 4] - ns$NoCDR_PROT[, 4]) * area)[occupied]) / sum((current * area)[occupied]), 4), "\n")
