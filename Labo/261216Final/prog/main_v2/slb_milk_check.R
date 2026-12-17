source("prog/main/main_common.R")
sc <- c(BAU = "SSP2_BaU_NoCC_LandInt_global2", MITI_PROT = "SSP2_protect_600C_2020NDC_NoCC_LandInt_global2")
out <- bind_rows(lapply(c(2070, 2080, 2090, 2100), function(y) {
  w <- read_gdx_filtered(agmip_file, "AGMIP_agg", list(unname(sc), "World", "CONS", c("DRY", "RUM", "NRM"), c("1000 t DM", "USD"), as.character(y)),
                         c("scenario", "region", "variable", "item", "unit", "year"))
  s <- read_gdx_filtered(agmip_file, "AGMIP", list(unname(sc), "SLB", "CONS", "DRY", c("1000 t DM", "USD"), as.character(y)),
                         c("scenario", "region", "variable", "item", "unit", "year"))
  bind_rows(w, s)
})) %>% mutate(scenario = names(sc)[match(scenario, sc)]) %>% select(scenario, region, item, unit, year, value) %>%
  pivot_wider(names_from = unit, values_from = value) %>% mutate(price = USD / `1000 t DM`)
print(as.data.frame(out %>% arrange(item, region, scenario, year)), digits = 4)
