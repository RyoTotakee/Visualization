source("prog/main/main_common.R")
r10 <- read_country_r10()
items <- c("wht", "RIC", "CGR", "OSD", "SGC", "VFN", "ocr", "RUM", "NRM", "DRY")
keys <- c("BAU", "MITI_PROT")
res <- bind_rows(lapply(c(2050, 2100), function(y) {
  x <- read_agmip("AGMIP", keys, r10$country, "CONS", items, c("1000 t DM", "USD"), year = y) %>% filter(value != 0) %>%
    select(scenario, region, item, unit, value) %>% pivot_wider(names_from = unit, values_from = value) %>%
    filter(!is.na(USD), !is.na(`1000 t DM`), `1000 t DM` > 0) %>% mutate(price = USD / `1000 t DM`, year = y)
  x %>% group_by(scenario, item) %>%
    mutate(value_share = 100 * USD / sum(USD), qty_share = 100 * `1000 t DM` / sum(`1000 t DM`),
           rel_price = price / (sum(USD) / sum(`1000 t DM`))) %>% ungroup()
}))
print(as.data.frame(res %>% filter(rel_price > 20 | value_share > 5 * qty_share & value_share > 1) %>%
                      select(year, scenario, item, region, qty_share, value_share, rel_price) %>% arrange(desc(value_share))), digits = 3)
