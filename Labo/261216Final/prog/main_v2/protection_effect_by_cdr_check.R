source("prog/main/main_common.R")
src <- readLines("prog/main/figure_5.R")
start <- grep("^scenario_names <- c\\(scenario_names", src); stop_line <- grep("^# Panel a: hierarchical Shapley", src) - 1
eval(parse(text = src[start:stop_line]))
w <- indicators %>% filter(region == "World") %>% select(scenario, indicator, value) %>%
  pivot_wider(names_from = scenario, values_from = value)
pe <- function(base, prot) 100 * (w[[prot]] / w[[base]] - 1)
print(data.frame(indicator = w$indicator,
                 no_mitigation = pe("BAU", "PROT"),
                 mitigation_no_land_CDR = pe("NoAffNoBio", "NoAffNoBio_PROT"),
                 mitigation_planted_forest_only = pe("NoBio", "NoBio_PROT"),
                 mitigation_bioenergy_only = pe("NoAff", "NoAff_PROT"),
                 full_mitigation = pe("MITI", "MITI_PROT")), digits = 3)
