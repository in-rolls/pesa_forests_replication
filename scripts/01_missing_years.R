# Forest values for 1994 and 2000 are copies of 1993 and 1999. What the estimates look like without them,
# and how much the event study depends on the year it uses as its baseline.
source("R/data.R")
a <- load_vcf(1982)
setorder(a, cellid, year)
cols <- c("forest_index", "green_index", "built_index")
a[, (paste0("last_", cols)) := shift(.SD), cellid, .SDcols = cols]
copies <- a[year > 1982, .(pixels = .N, identical = mean(forest_index == last_forest_index &
  green_index == last_green_index & built_index == last_built_index)), year]
v <- main_vcf()
fs <- list(none = forest_index ~ D | cellid + styear, trend = forest_index ~ D | cellid[t] + styear)
years <- list(`as published` = integer(), `without 2000` = 2000, `without 1999 and 2000` = 1999:2000)
est <- rbindlist(lapply(names(years), function(k) rbindlist(lapply(names(fs), function(s) {
  d <- v[!year %in% years[[k]]]
  cbind(years = k, spec = s, rbind(cbind(states = "all", row_of(feols(fs[[s]], d), ~block), se_published_clusters = se(summary(feols(fs[[s]], d), vcov = ~blk))[[1]]),
    cbind(states = "without Andhra Pradesh", row_of(feols(fs[[s]], d[state != "Andhra Pradesh"]), ~block), se_published_clusters = NA)))
}))))
# The five years from the first election against (a) the year before and (b) every earlier year since 1995.
v[, time := year - first_pesa_exposure]
w <- v[time %between% c(-15, 4)]
w[, D5 := as.numeric(sch == 1 & time >= 0)]
base <- function(d, label, st) cbind(baseline = label, states = st, row_of(feols(forest_index ~ D5 | cellid + styear, d), ~block))
runs <- function(d, st) rbind(
  base(d[time == -1 | time >= 0], "year before only", st),
  base(d[(time == -1 | time >= 0) & year != 2000], "year before only, 2000 dropped", st),
  base(d[year != 2000], "all years since 1995, 2000 dropped", st),
  base(d, "all years since 1995", st)
)
baseline <- rbind(runs(w, "all"), runs(w[state != "Andhra Pradesh"], "without Andhra Pradesh"))
u <- load_vcf()[, decile := dplyr::ntile(cover_1990, 10)]
cuts <- rbindlist(lapply(1:10, function(i) cbind(decile = i,
  row_of(feols(fs$trend, u[decile >= i]), ~block),
  row_of(feols(fs$trend, u[decile >= i & year != 2000]), ~block)[, .(without_2000 = estimate, se_without = se, p_without = p)])))
fwrite(cuts, "tabs/01_figure4.csv")
print(cuts, digits = 2)
fwrite(copies, "tabs/01_copied_years.csv")
fwrite(est, "tabs/01_without_2000.csv")
fwrite(baseline, "tabs/01_baseline.csv")
print(copies[identical > 0.5])
print(copies[identical <= 0.5, max(identical)])
print(est, digits = 2)
print(baseline, digits = 2)
