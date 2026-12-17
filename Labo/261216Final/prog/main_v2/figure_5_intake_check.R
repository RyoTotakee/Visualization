source("prog/main/main_common.R")
src <- readLines("prog/main/figure_5.R"); eval(parse(text = src[20:31]))
regions <- c("World", names(r10_labels))
keys <- c("BAU", "MITI_PROT", "FOODDS_PROT", "FOODPOL_PROT", "LowCDR_PROT", "LowCDR_FOODPOL_PROT")
x <- read_agmip("AGMIP_agg", keys, regions, "CALI", c("tot", "WHT", "RIC", "CGR", "OSD", "SGC", "VFN", "RUM", "NRM", "DRY", "wht", "ocr", "fsh", "FSH"), "kcal/cap/d") %>% filter(value != 0)
print(unique(x$item))
x <- x %>% mutate(item = case_when(item == "tot" ~ "total", item %in% c("RUM", "NRM", "DRY") ~ "livestock",
                                   item %in% c("wht", "RIC", "CGR", "OSD", "SGC", "VFN", "ocr") ~ "crops", TRUE ~ "other")) %>%
  group_by(scenario, region, item) %>% summarise(value = sum(value), .groups = "drop")
w <- x %>% select(scenario, region, item, value) %>% pivot_wider(names_from = scenario, values_from = value) %>%
  mutate(d_MITI_PROT = MITI_PROT - BAU, d_ALL = LowCDR_FOODPOL_PROT - BAU, d_FOODPOL = FOODPOL_PROT - BAU)
print(as.data.frame(w %>% select(region, item, BAU, d_MITI_PROT, d_FOODPOL, d_ALL) %>% arrange(item, region)), digits = 3)
grp <- rgdx.set(file.path(data_dir, "ALPHA", "all_scenario_World.gdx"), "cty_grp_map")
print(head(grp)); print(table(grp[[2]]))
