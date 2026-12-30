# Figure 8B and Table A7: effects by distance to mines, clustered, with and without Andhra Pradesh.
source("R/data.R")
v <- load_vcf(1990)[, distance := min_dist_to_mine * 110][distance <= 100]
bins <- function(d) {
  d <- copy(d)
  d[, bin := cut(distance, seq(0, 100, 10), include.lowest = TRUE)]
  d[, dx := distance - median(distance), bin]
  m <- feols(forest_index ~ i(bin, D) + i(bin, D * dx) | cellid + styear, d)
  k <- grep(":D$", names(coef(m)), value = TRUE)
  pull <- function(x) se(summary(m, vcov = x))[k]
  data.table(bin = sub("bin::(.*):D$", "\\1", k), pixels = d[, uniqueN(cellid), keyby = bin]$V1,
    treated = d[sch == 1, uniqueN(cellid), keyby = bin]$V1, estimate = coef(m)[k],
    se_published = pull("hetero"), se_pixel = pull(~cellid), se_block = pull(~block))
}
v[, near := as.numeric(distance <= 50)]
slope <- function(d) {
  row_of(feols(forest_index ~ D:distance + D | cellid + styear, d), ~block, "D:distance")
}
out <- rbind(cbind(states = "all", bins(v)), cbind(states = "without Andhra Pradesh", bins(v[state != "Andhra Pradesh"])))
slopes <- rbind(cbind(states = "all", slope(v)), cbind(states = "without Andhra Pradesh", slope(v[state != "Andhra Pradesh"])))
fwrite(out, "tabs/05_figure8b.csv")
fwrite(slopes, "tabs/05_slopes.csv")
print(out, digits = 2)
print(slopes, digits = 2)
