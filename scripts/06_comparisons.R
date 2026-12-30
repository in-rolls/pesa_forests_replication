# Figure 7: ordinary councils and the Forest Rights Act, set beside the main effect and the size of effect they could miss.
source("R/data.R")
v90 <- load_vcf(1990)
first <- c("Andhra Pradesh" = 1995, "Chhattisgarh" = 1995, "Gujarat" = 1995, "Himachal Pradesh" = 1995,
  "Orissa" = 1997, "Rajasthan" = 1995, "Madhya Pradesh" = 1994)
p <- v90[year <= 1999 & state %in% names(first)]
p[, D := (1 - sch) * (year >= first[state])]
p[, decile := dplyr::ntile(cover_1990, 10)]
v <- load_vcf()
v[, decile := dplyr::ntile(cover_1990, 10)]
fra <- copy(v)[, D := sch * (year >= 2008)]
both <- copy(v)[, fra := sch * (year >= 2008)]
out <- rbindlist(lapply(c(1, 6:10), function(i) rbind(
  cbind(law = "PESA, same model", decile = i, row_of(feols(forest_index ~ D | cellid + styear, v[decile >= i]), ~block)),
  cbind(law = "PESA, pixel trends", decile = i, row_of(feols(forest_index ~ D | cellid[t] + styear, v[decile >= i]), ~block)),
  cbind(law = "ordinary councils", decile = i, row_of(feols(forest_index ~ D | cellid + styear, p[decile >= i]), ~block)),
  cbind(law = "Forest Rights Act", decile = i, row_of(feols(forest_index ~ D | cellid + styear, fra[decile >= i]), ~block)),
  cbind(law = "ordinary councils, pixel trends", decile = i, row_of(feols(forest_index ~ D | cellid[t] + styear, p[decile >= i]), ~block)),
  cbind(law = "ordinary councils, pixel trends, 1994 dropped", decile = i, row_of(feols(forest_index ~ D | cellid[t] + styear, p[decile >= i & year != 1994]), ~block)),
  cbind(law = "ordinary councils, 1994 dropped", decile = i, row_of(feols(forest_index ~ D | cellid + styear, p[decile >= i & year != 1994]), ~block)),
  cbind(law = "Forest Rights Act, pixel trends", decile = i, row_of(feols(forest_index ~ D | cellid[t] + styear, fra[decile >= i]), ~block)),
  cbind(law = "Forest Rights Act, PESA held fixed", decile = i, row_of(feols(forest_index ~ fra + D | cellid + styear, both[decile >= i]), ~block, "fra"))
)))
out[, `:=`(low = estimate - 1.96 * se, high = estimate + 1.96 * se)]
fwrite(out, "tabs/06_comparisons.csv")
print(out[order(law, decile)], digits = 2, nrows = 60)
