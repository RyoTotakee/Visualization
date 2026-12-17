#!/usr/bin/env Rscript
# Draft (exploratory): why species richness changes under food policies and why protection gains less under mitigation.
# Species richness: AIM-BIO SPnumber, 2090, mean over the five taxa of the change in area-weighted mean richness
# (each taxon: sum of richness x cell area, relative to the Current layer).
# 1. Land-use change and species change, MITI_PROT + food policies - MITI_PROT: world land by class (AIM-PLUM maps,
#    2090) and an area-weighted regression over cells of the change in richness (% of current, mean over taxa) on the
#    change in the shares of land classes.
# 2. Protection with and without mitigation: the change in richness (PROT - BAU, MITI_PROT - MITI) split into cells with
#    added protection (additional protected share > 10 % of the cell, AIM-PLUM policy inputs) and the other cells.
#   DATA_VERSION=261215 Rscript prog/main_v2/Species_mechanism_draft.R
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))), "..", "main", "main_common.R"))
suppressPackageStartupMessages(library(terra))
out_dir <- file.path(dirname(main_output_dir), "main_v2", "species_richness")
bio_dir <- file.path(data_dir, "BIO", "SPnumber")
runs <- c(BAU = "Baseline", PROT = "PROT_BaU", MITI = "600C_2020NDC", MITI_PROT = "PROT_600C_2020NDC",
          FOODPOL_PROT = "PROT_FOODPOL_600C_2020NDC")
plum_runs <- c(BAU = "SSP2_BaU_NoCC", PROT = "SSP2_protect_BaU_NoCC", MITI = "SSP2_600C_2020NDC_NoCC",
               MITI_PROT = "SSP2_protect_600C_2020NDC_NoCC", FOODPOL_PROT = "SSP2_FOODPOL_protect_600C_2020NDC_NoCC")
taxa <- c("Amphibia", "Aves", "Mammalia", "Plantae", "Reptilia")
template <- rast(file.path(bio_dir, "Baseline_LU_Pmig", "SPnumber_all_taxon_Current.tif"))
area <- values(cellSize(template, unit = "km"))[, 1]
current <- sapply(taxa, function(t) values(rast(file.path(bio_dir, "Baseline_LU_Pmig", sprintf("SPnumber_%s_Current.tif", t))))[, 1])
future <- function(key) sapply(taxa, function(t) values(rast(file.path(bio_dir, paste0(runs[[key]], "_LU_Pmig"),
                                                                       sprintf("SPnumber_%s_%s_2090_LU.tif", t, runs[[key]]))))[, 1])
sp <- lapply(names(runs), future); names(sp) <- names(runs)
ok <- apply(current, 1, function(r) all(is.finite(r))) & rowSums(current) > 0
# Contribution of a set of cells to the change of each taxon (% of the taxon's current total), averaged over taxa.
contribution <- function(a, b, cells) {
  mean(sapply(taxa, function(t) 100 * sum(((sp[[a]][, t] - sp[[b]][, t]) * area)[cells & ok], na.rm = TRUE) /
                sum((current[, t] * area)[ok], na.rm = TRUE)))
}

# Land shares of AIM-PLUM in 2090 on the AIM-BIO grid (60S-84N).
grid_years <- c(2005L, 2010L, seq(2020L, 2100L, by = 10L))
classes <- c(cropland = 1, bioenergy = 2, pasture = 3, natural_forest = 4, planted_forest = 5, restored = 6, restored2 = 7,
             restored3 = 8, other_natural = 9)
land <- function(key) {
  r <- rast(file.path(data_dir, "PLUM", "nc", paste0("AIM-LUmap_", plum_runs[[key]], "_LandInt_global2.nc")), subds = "LC_area_share")
  r <- crop(r[[paste0("LC_area_share_lc_class=", classes, "_", match(2090L, grid_years))]], template)
  v <- values(r); colnames(v) <- names(classes); v[!is.finite(v)] <- 0
  cbind(v[, c("cropland", "bioenergy", "pasture", "natural_forest", "planted_forest", "other_natural")],
        restored = v[, "restored"] + v[, "restored2"] + v[, "restored3"])
}
stopifnot(nrow(land("MITI_PROT")) == length(area))

# 1. Food policies -------------------------------------------------------------------------------------
dl <- land("FOODPOL_PROT") - land("MITI_PROT")
cat("World land change, FOODPOL_PROT - MITI_PROT, 2090 (Mha):\n")
print(round(colSums(dl * area / 1e4, na.rm = TRUE), 1))
dsp <- rowMeans(sapply(taxa, function(t) 100 * (sp$FOODPOL_PROT[, t] - sp$MITI_PROT[, t]) / current[, t]), na.rm = TRUE)
use <- ok & is.finite(dsp) & apply(current > 0, 1, all)
fit <- lm(dsp ~ ., data = data.frame(dsp = dsp, 100 * dl)[use, ], weights = area[use])
cat("\nRegression of the cell change in richness (% of current, mean over taxa) on the change in land shares (pp):\n")
print(round(summary(fit)$coefficients, 4))
cat("R2:", round(summary(fit)$r.squared, 3), " cells:", sum(use), "\n")
cat("Food policies, change in richness (mean over taxa, % of current total):", round(contribution("FOODPOL_PROT", "MITI_PROT", rep(TRUE, length(area))), 3), "\n")

# 2. Protection inside and outside the added protected cells -------------------------------------------
input_dir <- file.path(data_dir, "InputData")
read_param <- function(gdx, symbol, name) { x <- rgdx.param(gdx, symbol); names(x)[1:2] <- c("G", name)
  x %>% transmute(G = as.integer(as.character(G)), !!name := as.numeric(.data[[name]])) }
layer <- rgdx.param(file.path(input_dir, "LC_cons_AIM_omit0_v3.gdx"), "LC_cons_AIM_v3")
names(layer) <- c("I", "J", "source", "lc", "value")
layer <- layer %>% filter(as.character(source) == "WildArea_KBA_WDPA", as.character(lc) %in% c("FRS", "ONV")) %>%
  group_by(I = as.integer(as.character(I)), J = as.integer(as.character(J))) %>% summarise(protect_layer = sum(as.numeric(value)), .groups = "drop")
inputs <- rgdx.set(file.path(input_dir, "data_prep.gdx"), "MAP_GIJ") %>%
  transmute(G = as.integer(as.character(G)), I = as.integer(as.character(I)), J = as.integer(as.character(J))) %>%
  left_join(read_param(file.path(input_dir, "policydata.gdx"), "protect_bs", "protect_bs"), by = "G") %>%
  left_join(layer, by = c("I", "J")) %>%
  left_join(rgdx.param(file.path(input_dir, "ssppopmap.gdx"), "popdens") %>% filter(as.character(Y) == "2030", as.character(SSP) == "SSP2") %>%
              transmute(G = as.integer(as.character(G)), popdens = as.numeric(popdens)), by = "G") %>%
  mutate(across(c(protect_bs, protect_layer, popdens), ~ coalesce(.x, 0)),
         added = pmax(0, if_else(popdens < .1, 1, pmin(1, pmax(protect_bs, protect_layer))) - if_else(popdens < .1, 1, pmin(1, protect_bs))))
full <- rast(nrows = 360, ncols = 720, xmin = -180, xmax = 180, ymin = -90, ymax = 90)
values(full) <- NA_real_
full[cellFromRowCol(full, inputs$I, inputs$J)] <- inputs$added
added <- values(crop(full, template))[, 1]
added[!is.finite(added)] <- 0
inside <- added > 0.10
inside_values <- c(contribution("PROT", "BAU", inside), contribution("MITI_PROT", "MITI", inside))
outside_values <- c(contribution("PROT", "BAU", !inside), contribution("MITI_PROT", "MITI", !inside))
result <- tibble(contrast = c("PROT - BAU", "MITI_PROT - MITI"), inside = inside_values, outside = outside_values) %>%
  mutate(total = inside + outside)
cat("\nChange in richness from protection (mean over taxa, % of current total), cells with added protection > 10 %:\n")
print(as.data.frame(result), digits = 3)
dl_prot <- list(without = land("PROT") - land("BAU"), with = land("MITI_PROT") - land("MITI"))
cat("\nLand change outside the added protected cells (Mha):\n")
print(round(sapply(dl_prot, function(d) colSums((d * area / 1e4)[!inside & ok, ], na.rm = TRUE)), 1))
cat("\nLand change inside the added protected cells (Mha):\n")
print(round(sapply(dl_prot, function(d) colSums((d * area / 1e4)[inside & ok, ], na.rm = TRUE)), 1))

# Checks ------------------------------------------------------------------------------------------------
diff_cells <- function(a, b) rowSums(abs(sp[[a]] - sp[[b]]), na.rm = TRUE) > 0
for (pair in list(c("PROT", "BAU"), c("MITI_PROT", "MITI"), c("MITI", "BAU"), c("FOODPOL_PROT", "MITI_PROT"))) {
  d <- diff_cells(pair[1], pair[2])
  cat(sprintf("%s - %s: cells with any change %d (inside added protection %d, outside %d)\n", pair[1], pair[2], sum(d & ok),
              sum(d & ok & inside), sum(d & ok & !inside)))
}
land_changed <- rowSums(abs(land("PROT") - land("BAU"))) > 1e-4
cat("PROT - BAU: cells with land change", sum(land_changed & ok), "of which species change", sum(land_changed & ok & diff_cells("PROT", "BAU")), "\n")
fit2 <- lm(dsp ~ cropland + bioenergy + pasture + natural_forest + planted_forest + restored,
           data = data.frame(dsp = dsp, 100 * dl)[use, ], weights = area[use])
cat("\nRegression with other natural land as the reference class (change in richness, % of current, per pp of the cell):\n")
print(round(summary(fit2)$coefficients, 4)); cat("R2:", round(summary(fit2)$r.squared, 3), "\n")

split_contribution <- function(a, b, cells) {
  per_taxon <- sapply(taxa, function(t) {
    d <- ((sp[[a]][, t] - sp[[b]][, t]) * area)[cells & ok]; tot <- sum((current[, t] * area)[ok], na.rm = TRUE)
    c(gain = 100 * sum(pmax(d, 0), na.rm = TRUE) / tot, loss = 100 * sum(pmin(d, 0), na.rm = TRUE) / tot)
  })
  rowMeans(per_taxon)
}
cat("\nGains and losses from protection (mean over taxa, % of current total):\n")
for (pair in list(c("PROT", "BAU"), c("MITI_PROT", "MITI"))) for (g in c("inside", "outside")) {
  cells <- if (g == "inside") inside else !inside
  s <- split_contribution(pair[1], pair[2], cells)
  cat(sprintf("%-18s %-8s gain %+.4f loss %+.4f net %+.4f\n", paste(pair, collapse = " - "), g, s[["gain"]], s[["loss"]], sum(s)))
}
