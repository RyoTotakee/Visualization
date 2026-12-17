source("prog/main/main_common.R")
scenario_names <- c(scenario_names,
  NoAffNoBio = "SSP2NoAffNoBio_600C_2020NDC_NoCC_LandInt_global2",
  NoAffNoBio_PROT = "SSP2NoAffNoBio_protect_600C_2020NDC_NoCC_LandInt_global2")
keys <- c("BAU", "PROT", "NoAffNoBio", "NoAffNoBio_PROT", "MITI", "MITI_PROT")
x <- read_agmip("AGMIP_agg", keys, "World", c("AREA", "PROD"), "CRP", c("1000 ha", "1000 t DM")) %>%
  filter((variable == "AREA" & unit == "1000 ha") | (variable == "PROD" & unit == "1000 t DM")) %>%
  select(scenario, variable, value) %>% pivot_wider(names_from = variable, values_from = value) %>%
  mutate(yield = PROD / AREA)
b <- x[x$scenario == "BAU", ]
print(as.data.frame(x %>% mutate(area_vs_BAU = 100 * (AREA / b$AREA - 1), prod_vs_BAU = 100 * (PROD / b$PROD - 1),
                                 yield_vs_BAU = 100 * (yield / b$yield - 1)) %>% select(scenario, area_vs_BAU, prod_vs_BAU, yield_vs_BAU)), digits = 3)
