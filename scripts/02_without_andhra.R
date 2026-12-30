# Table 1, column 3 and Figure 4 without Andhra Pradesh, at the pixel level, and the event study for each group of states.
source("R/data.R")
v <- load_vcf()
v[, decile := dplyr::ntile(cover_1990, 10)]
groups <- list(`all states` = v, `without Andhra Pradesh` = v[state != "Andhra Pradesh"], `Andhra Pradesh` = v[state == "Andhra Pradesh"])
med <- quantile(v$cover_1990, 0.5)
f <- forest_index ~ D | cellid[t] + styear
cuts <- rbindlist(lapply(groups, function(d) rbind(
  cbind(sample = "above median (Table 1)", row_of(feols(f, d[cover_1990 > med]), ~block)),
  rbindlist(lapply(c(1, 4, 6:10), function(i) cbind(sample = paste("decile", i, "and up"), row_of(feols(f, d[decile >= i]), ~block))))
)), idcol = "states")
events <- rbindlist(lapply(groups, function(d) {
  d <- d[cover_1990 > med][, time := year - first_pesa_exposure][time %between% c(-6, 6)]
  m <- feols(forest_index ~ i(time, sch, ref = -1) | cellid + styear, d, cluster = ~block)
  data.table(time = as.integer(sub("time::(-?\\d+):.*", "\\1", names(coef(m)))), estimate = coef(m), se = se(m), p = pvalue(m))
}), idcol = "states")
fwrite(cuts, "tabs/02_without_andhra.csv")
fwrite(events, "tabs/02_events.csv")
print(cuts, digits = 2)
print(dcast(events, time ~ states, value.var = c("estimate", "se")), digits = 2)
