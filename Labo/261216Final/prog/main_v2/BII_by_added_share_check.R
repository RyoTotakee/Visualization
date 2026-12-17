src <- readLines("prog/supplementary/figure_s5.R")
stop_at <- grep("^# World BII as in the AIM-PLUM aggregation", src) - 1
eval(parse(text = src[1:stop_at]))
for (k in c("MITI", "MITI_PROT", "BAU", "PROT")) cells[[paste0("cdr_", k)]] <- (land_share[[k]][, , 2] + land_share[[k]][, , 5])[cbind(cells$i, cells$j)]
d <- cells %>% filter(!is.na(bii_MITI), bii_MITI > 0, !is.na(bii_MITI_PROT), bii_MITI_PROT > 0) %>%
  mutate(dbii = 100 * (bii_MITI_PROT - bii_MITI), dbii0 = 100 * (bii_PROT - bii_BAU),
         bin = cut(added_pct, c(-Inf, 0, 5, 10, 20, 30, 50, 80, Inf), labels = c("0", "0-5", "5-10", "10-20", "20-30", "30-50", "50-80", "80-100")))
total_area <- sum(d$area)
print(as.data.frame(d %>% group_by(bin) %>% summarise(area_share = 100 * sum(area) / total_area,
  mean_dBII_miti = weighted.mean(dbii, area), share_cells_fall_miti = 100 * sum(area[dbii < -0.1]) / sum(area),
  contrib_fall_miti = sum(pmin(dbii, 0) * area) / total_area, contrib_rise_miti = sum(pmax(dbii, 0) * area) / total_area,
  mean_dBII_nomit = weighted.mean(dbii0, area, na.rm = TRUE), .groups = "drop")), digits = 3)
