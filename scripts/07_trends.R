# How the forest estimate depends on the pixel trends: years used, and trends fitted only before the law.
# 1994 and 2000 are left out because the satellite product has no data for them.
source("R/data.R")
b <- to_blocks(main_vcf(1982), "forest_index", "cellid", "block")
b <- b[!year %in% c(1994, 2000)]
b[, last_pre := suppressWarnings(min(year[D > 0.5])), state]
fs <- list(none = y ~ D | block + styear, trend = y ~ D | block[t] + styear)
years <- rbindlist(lapply(c(1982, 1990, 1995), function(y0) {
  rbindlist(lapply(names(fs), function(k) cbind(from = y0, spec = k, row_of(feols(fs[[k]], b[year >= y0], weights = ~n), ~block))))
}))
# Scheduled minus other blocks, by state and year; the trend is fitted to pre-law years and projected forward.
gap <- function(x) {
  x[, .(gap = weighted.mean(y[sch > 0.5], n[sch > 0.5]) - weighted.mean(y[sch <= 0.5], n[sch <= 0.5]),
    n1 = sum(n[sch > 0.5]), post = year[1] >= last_pre[1]), .(state, year)]
}
project <- function(x, trend) {
  g <- gap(x)
  g[, base := predict(lm(if (trend) gap ~ year else gap ~ 1, .SD[post == FALSE]), .SD), state, .SDcols = c("year", "gap", "post")]
  g[post == TRUE, weighted.mean(gap - base, n1)]
}
boot <- function(x, trend, r = 200) {
  ids <- unique(x[, .(block, state, s = sch > 0.5)])
  sd(replicate(r, {
    pick <- ids[, .(block = block[sample.int(.N, replace = TRUE)]), .(state, s)]
    project(x[pick[, .(block)], on = "block", allow.cartesian = TRUE], trend)
  }))
}
set.seed(20261230)
sets <- list(all = b, `without Andhra Pradesh` = b[state != "Andhra Pradesh"])
pre <- rbindlist(lapply(names(sets), function(k) rbindlist(lapply(c(1982, 1990, 1995), function(y0) {
  rbindlist(lapply(c(FALSE, TRUE), function(tr) {
    x <- sets[[k]][year >= y0]
    data.table(states = k, from = y0, trend = tr, estimate = project(x, tr), se = boot(x, tr))
  }))
}))))
fwrite(years, "tabs/07_years.csv")
fwrite(pre, "tabs/07_pre_law_trends.csv")
print(years, digits = 3)
print(pre, digits = 3)
