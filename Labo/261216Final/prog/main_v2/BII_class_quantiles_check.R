src <- readLines("prog/supplementary/figure_s5.R")
stop_at <- grep("^# Panel a: bivariate map", src) - 1
eval(parse(text = src[1:stop_at]))
wq <- function(x, w, p) { o <- order(x); x <- x[o]; w <- cumsum(w[o]) / sum(w); sapply(p, function(q) x[which(w >= q)[1]]) }
q <- changes %>% group_by(context, protection) %>%
  summarise(q = list(setNames(wq(change, area, c(.05, .1, .25, .5, .75, .9, .95)), c("p5", "p10", "p25", "p50", "p75", "p90", "p95"))),
            mean = weighted.mean(change, area), .groups = "drop") %>% tidyr::unnest_wider(q)
print(as.data.frame(q), digits = 3)
