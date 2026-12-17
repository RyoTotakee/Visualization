src <- readLines("prog/main_v2/BII_spillover_draft.R")
stop_at <- grep("^# World BII as in the AIM-PLUM aggregation", src) - 1
script_dir <- "prog/main_v2"
src[grep("^source\\(", src)] <- 'source("prog/supplementary/supp_common.R")'
eval(parse(text = src[1:stop_at]))
res <- contexts %>% rowwise() %>% reframe(context, {
  b0 <- cells[[paste0("bii_", without)]]; b1 <- cells[[paste0("bii_", with)]]
  ok <- !is.na(b0) & b0 > 0 & !is.na(b1) & b1 > 0
  d <- 100 * (b1[ok] - b0[ok]); w <- cells$area[ok]; tot <- sum(w)
  tibble(group = cells$group[ok], d = d, w = w, tot = tot)
}) %>% group_by(context, group) %>%
  summarise(gain = sum(pmax(d, 0) * w / tot), loss = sum(pmin(d, 0) * w / tot),
            area_loss_gt1 = sum(w[d < -1]), area_gain_gt1 = sum(w[d > 1]), .groups = "drop")
print(as.data.frame(res), digits = 3)
