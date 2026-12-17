source("prog/main/main_common.R")
sc <- "SSP2_BaU_NoCC_LandInt_global2"
ctys <- rgdx(alpha_file, list(name = "pCar_load", form = "sparse"))$uels[[2]]; ctys <- ctys[nchar(ctys) == 3]
ntrd <- c("mlk", "sgr", "egg", "rdf")
rd <- function(s, y) read_gdx_filtered(alpha_file, s, list(sc, ntrd, ctys, as.character(y)), c("scenario", "c", "cty", "year")) %>% select(c, cty, value)
x <- rd("pc_load", 2020) %>% rename(pc2020 = value) %>%
  inner_join(rd("pc_load", 2100) %>% rename(pc2100 = value), by = c("c", "cty")) %>%
  inner_join(rd("qs_load", 2020) %>% rename(qs2020 = value), by = c("c", "cty")) %>%
  inner_join(rd("qd_load", 2020) %>% rename(qd2020 = value), by = c("c", "cty")) %>%
  filter(qd2020 > 0) %>% mutate(ratio = pc2100 / pc2020, no_production = qs2020 == 0)
print(as.data.frame(x %>% group_by(c, no_production) %>% summarise(n = n(), median_ratio = median(ratio), max_ratio = max(ratio), .groups = "drop")), digits = 3)
print(as.data.frame(x %>% filter(no_production) %>% arrange(desc(ratio)) %>% head(15)), digits = 3)
