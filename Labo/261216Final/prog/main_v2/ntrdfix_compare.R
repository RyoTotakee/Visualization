source("prog/main/main_common.R")
new_files <- c(BAU = "/tmp/ntrd_check/AGMIP_SSP2_BaU_NoCC_LandInt_global2_World.gdx",
               MITI_PROT = "/tmp/ntrd_check/AGMIP_SSP2_protect_600C_2020NDC_NoCC_LandInt_global2_World.gdx")
items <- c(crop = list(c("wht", "RIC", "CGR", "OSD", "SGC", "VFN", "ocr")), livestock = list(c("RUM", "NRM", "DRY")))
years <- as.character(c(2050, 2070, 2090, 2100))
read_new <- function(key) {
  f <- new_files[[key]]
  sc <- as.character(rgdx(f, list(name = "AGMIP_agg", form = "sparse"))$uels[[1]])
  read_gdx_filtered(f, "AGMIP_agg", list(sc, "World", c("CONS", "CALI"), c(unlist(items), "tot"), c("1000 t DM", "USD", "kcal/cap/d"), years),
                    c("scenario", "region", "variable", "item", "unit", "year")) %>% mutate(scenario = key, run = "fixed")
}
new <- bind_rows(read_new("BAU"), read_new("MITI_PROT"))
old <- bind_rows(lapply(years, function(y) read_agmip("AGMIP_agg", c("BAU", "MITI_PROT"), "World", c("CONS", "CALI"), c(unlist(items), "tot"),
                                                       c("1000 t DM", "USD", "kcal/cap/d"), year = y) %>% mutate(year = y))) %>% mutate(run = "261215")
d <- bind_rows(new, old %>% select(names(new))) %>% filter(value != 0)
index <- function(dd) {
  c <- dd %>% filter(variable == "CONS") %>% select(run, scenario, item, unit, year, value) %>% pivot_wider(names_from = unit, values_from = value) %>%
    mutate(price = USD / `1000 t DM`, group = if_else(item %in% items$crop, "crop", "livestock"))
  c %>% inner_join(c %>% filter(scenario == "BAU") %>% select(run, item, year, q = `1000 t DM`, p = price), by = c("run", "item", "year")) %>%
    group_by(run, scenario, group, year) %>% summarise(index = 100 * sum(price * q) / sum(p * q), .groups = "drop") %>% filter(scenario != "BAU")
}
print(as.data.frame(index(d) %>% pivot_wider(names_from = year, values_from = index) %>% arrange(group, run)), digits = 4)
dry <- d %>% filter(variable == "CONS", item == "DRY") %>% select(run, scenario, unit, year, value) %>% pivot_wider(names_from = unit, values_from = value) %>%
  mutate(price = USD / `1000 t DM`) %>% select(run, scenario, year, price) %>% pivot_wider(names_from = year, values_from = price)
print(as.data.frame(dry), digits = 4)
print(as.data.frame(d %>% filter(variable == "CALI", item == "tot") %>% select(run, scenario, year, value) %>% pivot_wider(names_from = year, values_from = value)), digits = 5)
