#!/usr/bin/env Rscript
suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(readr)
  library(tidyr)
})

script <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)))
project_dir <- dirname(dirname(script))
data_version <- Sys.getenv("DATA_VERSION", "261206")
data_dir <- file.path(project_dir, "data", data_version, "BII", "csv")
output_root <- file.path(project_dir, "output", paste0("publication_figures_", data_version))
figure_dir <- file.path(output_root, "supplementary")
source_dir <- file.path(output_root, "source_data")
dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(source_dir, recursive = TRUE, showWarnings = FALSE)

scenarios <- c(
  BAU = "SSP2_BaU", PROT = "SSP2_protect_BaU",
  MITI_NoBECCS = "SSP2NoBio_600C_2020NDC",
  MITI_PROT_NoBECCS = "SSP2NoBio_protect_600C_2020NDC",
  MITI_NoPlantedForest = "SSP2NoAff_600C_2020NDC",
  MITI_PROT_NoPlantedForest = "SSP2NoAff_protect_600C_2020NDC",
  MITI = "SSP2_600C_2020NDC", MITI_PROT = "SSP2_protect_600C_2020NDC"
)
bii <- lapply(names(scenarios), function(label) {
  path <- file.path(data_dir, paste0("BII_regionagg_", scenarios[[label]],
                                   "_NoCC_LandInt_global2_default_area.csv"))
  read_csv(path, show_col_types = FALSE) %>%
    pivot_longer(starts_with("v_"), names_to = "year", values_to = "bii") %>%
    transmute(scenario = label, region, year = as.integer(sub("^v_", "", year)),
              bii = as.numeric(bii), bii_percent = 100 * bii)
}) %>% bind_rows()
stopifnot(all(is.finite(bii$bii)), n_distinct(bii$scenario) == 8L)
write_csv(bii, file.path(source_dir, "supplementary_bii_trajectories.csv"))

pairs <- tibble(
  setting = c("No mitigation", "No BECCS", "No planted forest", "Full land CDR"),
  without = c("BAU", "MITI_NoBECCS", "MITI_NoPlantedForest", "MITI"),
  with = c("PROT", "MITI_PROT_NoBECCS", "MITI_PROT_NoPlantedForest", "MITI_PROT")
)
effects <- lapply(seq_len(nrow(pairs)), function(i) {
  left <- filter(bii, scenario == pairs$without[[i]]) %>%
    select(region, year, without_bii = bii_percent)
  right <- filter(bii, scenario == pairs$with[[i]]) %>%
    select(region, year, with_bii = bii_percent)
  inner_join(left, right, by = c("region", "year")) %>%
    mutate(setting = pairs$setting[[i]], change_pp = with_bii - without_bii)
}) %>% bind_rows() %>%
  mutate(setting = factor(setting, levels = pairs$setting))
write_csv(effects, file.path(source_dir, "supplementary_bii_protection_effect.csv"))

save_bii <- function(plot, name, width, height) {
  ggsave(file.path(figure_dir, paste0(name, ".png")), plot,
         width = width, height = height, units = "in", dpi = 300, bg = "white")
  ggsave(file.path(figure_dir, paste0(name, ".pdf")), plot,
         width = width, height = height, units = "in", device = cairo_pdf, bg = "white")
}

world <- bii %>% filter(region == "World", scenario %in% c("BAU", "PROT", "MITI", "MITI_PROT"))
stopifnot(n_distinct(world$scenario) == 4L)
p_world <- ggplot(world, aes(year, bii_percent, colour = scenario)) +
  geom_line(linewidth = .8) +
  scale_colour_manual(values = c(BAU = "#2B2B2B", PROT = "#7B3294",
                                MITI = "#2166AC", MITI_PROT = "#5E3C99")) +
  labs(title = "World biodiversity intactness", x = NULL, y = "BII (index × 100)", colour = NULL) +
  theme_classic(base_size = 11) + theme(legend.position = "bottom")
save_bii(p_world, "supplementary_bii_world", 7.2, 4.2)

world_effects <- effects %>% filter(region == "World", year %in% c(2050L, 2100L))
p_effect <- ggplot(world_effects, aes(setting, change_pp, fill = factor(year))) +
  geom_hline(yintercept = 0, colour = "grey60", linewidth = .3) +
  geom_col(position = position_dodge(width = .75), width = .65) +
  scale_fill_manual(values = c(`2050` = "#80B1D3", `2100` = "#5E3C99")) +
  labs(title = "World effect of protected-area expansion", x = NULL,
       y = "BII change (percentage points)", fill = NULL) +
  theme_classic(base_size = 11) + theme(legend.position = "bottom")
save_bii(p_effect, "supplementary_bii_protection_effect", 7.2, 4.2)

regional_effects <- effects %>%
  filter(year %in% c(2050L, 2100L), setting %in% c("No mitigation", "Full land CDR"))
p_regions <- ggplot(regional_effects, aes(region, change_pp, fill = setting)) +
  geom_hline(yintercept = 0, colour = "grey60", linewidth = .3) +
  geom_col(position = position_dodge(width = .8), width = .7) +
  coord_flip() + facet_wrap(vars(year), nrow = 1) +
  scale_fill_manual(values = c("No mitigation" = "#7B3294", "Full land CDR" = "#2166AC")) +
  labs(title = "Regional effect of protected-area expansion", x = NULL,
       y = "BII change (percentage points)", fill = NULL) +
  theme_classic(base_size = 10) + theme(legend.position = "bottom")
save_bii(p_regions, "supplementary_bii_regions", 9, 6.5)
message("BII figures saved; all values are from the current iteration 2 outputs.")
