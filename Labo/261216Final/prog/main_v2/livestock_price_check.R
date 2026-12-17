source("prog/main/main_common.R")
f <- alpha_file
sc <- c(MITI_PROT = "SSP2_protect_600C_2020NDC_NoCC_LandInt_global2", BAU = "SSP2_BaU_NoCC_LandInt_global2",
        LowCDR_FOODPOL_PROT = "SSP2LowCDR_FOODPOL_protect_600C_2020NDC_NoCC_LandInt_global2")
yrs <- as.character(c(2070, 2080, 2085, 2090, 2095, 2099, 2100))
cmd <- rgdx(f, list(name = "pp_load", form = "sparse"))$uels[[2]]
print(cmd)
ctys <- rgdx(f, list(name = "pCar_load", form = "sparse"))$uels[[2]]
ctys <- ctys[nchar(ctys) == 3]
pc <- read_gdx_filtered(f, "pCar_load", list(unname(sc), ctys, yrs), c("scenario", "cty", "year"))
pa <- read_gdx_filtered(f, "pCarAgr_load", list(unname(sc), ctys, yrs), c("scenario", "cty", "year"))
x <- bind_rows(pc %>% mutate(v = "pCar"), pa %>% mutate(v = "pCarAgr")) %>% filter(value != 0) %>%
  group_by(scenario, v, year) %>% summarise(median = median(value), max = max(value), .groups = "drop") %>%
  mutate(scenario = names(sc)[match(scenario, sc)])
print(as.data.frame(x %>% arrange(v, scenario, year)), digits = 4)
liv <- c("cmt", "pmt", "omt", "rmt", "mlk", "dai", "egg")
yrs2 <- as.character(c(2080, 2085, 2088, 2089, 2090, 2091, 2092, 2095, 2098, 2099, 2100))
rd <- function(s) read_gdx_filtered(f, s, list(unname(sc), liv, ctys, yrs2), c("scenario", "c", "cty", "year")) %>% mutate(v = s)
d <- bind_rows(lapply(c("pp_load", "pb_load", "pc_load", "cAbt_load", "cEmis_load", "qd_load"), function(s) tryCatch(rd(s), error = function(e) NULL)))
print(unique(d$v))
w <- d %>% filter(v == "qd_load") %>% select(scenario, c, cty, year, w = value)
agg <- d %>% filter(v != "qd_load") %>% inner_join(w, by = c("scenario", "c", "cty", "year")) %>% filter(w > 0) %>%
  group_by(scenario, v, year) %>% summarise(value = sum(value * w) / sum(w), .groups = "drop") %>%
  mutate(scenario = names(sc)[match(scenario, sc)]) %>% pivot_wider(names_from = year, values_from = value)
print(as.data.frame(agg %>% arrange(scenario, v)), digits = 4)
cat("== largest contributors to the rise of the consumption-weighted consumer price, BAU, 2090 -> 2100\n")
pcw <- d %>% filter(v %in% c("pc_load", "pp_load", "pb_load")) %>% inner_join(w, by = c("scenario", "c", "cty", "year")) %>%
  filter(year %in% c("2090", "2100")) %>% mutate(scenario = names(sc)[match(scenario, sc)])
tot <- pcw %>% group_by(scenario, v, year) %>% summarise(W = sum(w), .groups = "drop")
contrib <- pcw %>% filter(v == "pc_load", scenario == "BAU") %>% select(c, cty, year, value, w) %>%
  pivot_wider(names_from = year, values_from = c(value, w)) %>%
  mutate(contrib = value_2100 * w_2100 - value_2090 * w_2090) %>% arrange(desc(contrib))
print(as.data.frame(head(contrib, 12)), digits = 4)
