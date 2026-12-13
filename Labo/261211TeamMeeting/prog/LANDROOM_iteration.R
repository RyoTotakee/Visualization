# ==== Libraries ====
library(tidyverse)
library(gdxrrw)

# ==== Settings and paths ====
gams_sys_dir <- Sys.getenv("GAMS_SYS_DIR", dirname(Sys.which("gams")))
igdx(gams_sys_dir)

script_arg <- commandArgs(FALSE)
script_file <- sub("^--file=", "", script_arg[grepl("^--file=", script_arg)])
script_dir <- if (length(script_file) > 0) {
  dirname(normalizePath(script_file[1], winslash = "/", mustWork = TRUE))
} else {
  normalizePath(getwd(), winslash = "/", mustWork = TRUE)
}
project_dir <- normalizePath(file.path(script_dir, ".."), winslash = "/", mustWork = TRUE)
data_dir <- file.path(project_dir, "data", "261209")
output_dir <- file.path(project_dir, "output")
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

# Model output (job 25565)
alpha_gdx <- file.path(data_dir, "ALPHA", "all_scenario_World.gdx")
plum_gdx <- file.path(data_dir, "PLUM", "Mergedcomparison.gdx")

state_names <- c(
  "SSP2_BaU_NoCC" = "BAU",
  "SSP2_600C_2020NDC_NoCC" = "MITI",
  "SSP2_protect_BaU_NoCC" = "PROT_BAU",
  "SSP2_protect_600C_2020NDC_NoCC" = "MITI_PROT"
)
iteration_names <- c(
  "_No" = "Iteration 0",
  "_LandInt_global1" = "Iteration 1",
  "_LandInt_global2" = "Iteration 2"
)
iteration_colors <- c(
  "Iteration 0" = "grey55",
  "Iteration 1" = "#E69F00",
  "Iteration 2" = "#0072B2"
)
pickup_state <- "MITI_PROT"
n_pickup <- 8

theme_1 <- theme_bw() +
  theme(
    text = element_text(size = 20),
    axis.text.x = element_text(size = 15),
    legend.position = "bottom",
    legend.text = element_text(size = 15),
    legend.title = element_blank(),
    axis.title.x = element_blank(),
    strip.background = element_blank()
  )
theme_x45 <- theme(axis.text.x = element_text(angle = 45, hjust = 1))

fig_dir <- function(name) {
  d <- file.path(output_dir, name)
  dir.create(d, showWarnings = FALSE)
  d
}

# ==== Data ====
scenario_key <- expand_grid(state = names(state_names), iteration = names(iteration_names)) %>%
  transmute(
    SCENARIO = paste0(state, iteration),
    state = factor(state_names[state], levels = state_names),
    iteration = factor(iteration_names[iteration], levels = iteration_names)
  )

read_gdx <- function(gdx, sym, cols) {
  rgdx.param(gdx, sym) %>%
    setNames(c(cols, "value")) %>%
    mutate(across(all_of(cols), as.character), Y = as.numeric(Y)) %>%
    inner_join(scenario_key, by = "SCENARIO") %>%
    select(!SCENARIO)
}

# LANDROOM of PLUM iteration k is the room given to ALPHA iteration k+1.
landroom_raw <- read_gdx(plum_gdx, "LANDROOM", c("SCENARIO", "region", "Y", "item"))

# ==== Figures ====

# ---- Fig 1: Land cut by PLUM, World ----
fig1_dir <- fig_dir("fig01_cut_world")

fig1_data <- landroom_raw %>%
  filter(item == "CUT") %>%
  group_by(state, iteration, Y) %>%
  summarise(value = sum(value) / 1000, .groups = "drop")

g <- ggplot(fig1_data, aes(x = Y, y = value, color = iteration)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  facet_wrap(~state, nrow = 1) +
  scale_color_manual(values = iteration_colors) +
  scale_x_continuous(breaks = seq(2000, 2100, 20)) +
  labs(y = "Land cut by PLUM [Mha]") +
  theme_1 +
  theme_x45
ggsave(file.path(fig1_dir, "fig01_cut_world.png"), g, width = 16, height = 6.5, dpi = 300)

# ---- Fig 2: Number of basins where the ALPHA cropland cap binds ----
# A basin-year without a record of the multiplier has a cap that does not bind.
fig2_dir <- fig_dir("fig02_cropland_cap_binding")

fig2_years <- unique(read_gdx(alpha_gdx, "qlCro_load", c("SCENARIO", "bas", "cty", "Y"))$Y)
fig2_data <- read_gdx(alpha_gdx, "muCroCap_load", c("SCENARIO", "bas", "cty", "Y")) %>%
  filter(value > 1e-6) %>%
  count(state, iteration, Y, name = "value") %>%
  complete(state, iteration, Y = fig2_years, fill = list(value = 0))

g <- ggplot(fig2_data, aes(x = Y, y = value, color = iteration)) +
  geom_line(linewidth = 1) +
  facet_wrap(~state, nrow = 1) +
  scale_color_manual(values = iteration_colors) +
  scale_x_continuous(breaks = seq(2000, 2100, 20)) +
  labs(y = "Basins with binding cropland cap [-]") +
  theme_1 +
  theme_x45
ggsave(file.path(fig2_dir, "fig02_cropland_cap_binding.png"), g, width = 16, height = 6.5, dpi = 300)

# ---- Fig 3: ALPHA land use, World ----
# Cropland includes energy crops and fallow.
fig3_dir <- fig_dir("fig03_alpha_land_world")

fig3_land <- map_dfr(
  c("Cropland" = "qlCro_load", "Afforestation" = "qlAfr_load", "Pasture" = "qlPas_load",
    "Other natural land" = "qlNat_load", "Forest" = "qlFrs_load"),
  function(sym) read_gdx(alpha_gdx, sym, c("SCENARIO", "bas", "cty", "Y")),
  .id = "type"
)
fig3_ecr <- read_gdx(alpha_gdx, "qlBas_load", c("SCENARIO", "c", "bas", "cty", "Y")) %>%
  filter(c == "ecr") %>%
  select(!c) %>%
  mutate(type = "Energy crops")
fig3_data <- bind_rows(fig3_land, fig3_ecr) %>%
  group_by(state, iteration, type, Y) %>%
  summarise(value = sum(value) / 1000, .groups = "drop") %>%
  mutate(type = factor(type, levels = c("Cropland", "Energy crops", "Afforestation", "Pasture", "Other natural land", "Forest")))

for (s in state_names) {
  g <- ggplot(filter(fig3_data, state == s), aes(x = Y, y = value, color = iteration)) +
    geom_line(linewidth = 1) +
    facet_wrap(~type, nrow = 2, scales = "free_y") +
    scale_color_manual(values = iteration_colors) +
    scale_x_continuous(breaks = seq(2000, 2100, 20)) +
    labs(y = "Land area [Mha]") +
    theme_1 +
    theme_x45
  ggsave(file.path(fig3_dir, paste0("fig03_alpha_land_world_", s, ".png")), g, width = 15, height = 9, dpi = 300)
}

# ---- Fig 4: Land cut by PLUM in the pick-up basins ----
# The pick-up basins have the largest cut in iteration 0. A missing record is a cut of zero.
fig4_dir <- fig_dir("fig04_pickup_cut")

pickup <- landroom_raw %>%
  filter(item == "CUT", state == pickup_state, iteration == "Iteration 0") %>%
  group_by(region) %>%
  summarise(value = sum(value), .groups = "drop") %>%
  slice_max(value, n = n_pickup) %>%
  pull(region)

fig4_data <- landroom_raw %>%
  filter(item == "CUT", state == pickup_state, region %in% pickup) %>%
  select(region, iteration, Y, value) %>%
  complete(region = pickup, iteration, Y = unique(fig1_data$Y[fig1_data$Y >= 2020]), fill = list(value = 0)) %>%
  mutate(region = factor(region, levels = pickup))

g <- ggplot(fig4_data, aes(x = Y, y = value, color = iteration)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  facet_wrap(~region, nrow = 2, scales = "free_y") +
  scale_color_manual(values = iteration_colors) +
  scale_x_continuous(breaks = seq(2020, 2100, 20)) +
  labs(y = "Land cut by PLUM [kha]") +
  theme_1 +
  theme_x45
ggsave(file.path(fig4_dir, paste0("fig04_pickup_cut_", pickup_state, ".png")), g, width = 15, height = 9, dpi = 300)

# ---- Fig 5: ALPHA cropland in the pick-up basins ----
# ALPHA cropland includes energy crops and fallow.
fig5_dir <- fig_dir("fig05_pickup_cropland")

fig5_data <- read_gdx(alpha_gdx, "qlCro_load", c("SCENARIO", "bas", "cty", "Y")) %>%
  filter(state == pickup_state) %>%
  mutate(region = paste(cty, bas, sep = "_")) %>%
  filter(region %in% pickup) %>%
  select(region, iteration, Y, value) %>%
  mutate(region = factor(region, levels = pickup))

g <- ggplot(fig5_data, aes(x = Y, y = value, color = iteration)) +
  geom_line(linewidth = 1) +
  facet_wrap(~region, nrow = 2, scales = "free_y") +
  scale_color_manual(values = iteration_colors) +
  scale_x_continuous(breaks = seq(2000, 2100, 20)) +
  labs(y = "Cropland [kha]") +
  theme_1 +
  theme_x45
ggsave(file.path(fig5_dir, paste0("fig05_pickup_cropland_", pickup_state, ".png")), g, width = 15, height = 9.5, dpi = 300)
