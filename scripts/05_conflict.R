# Table 2: mining conflict within 50 km.
source("R/data.R")
v <- load_vcf()
f <- con_Mining50 ~ D | cellid[t] + styear
f0 <- con_Mining50 ~ D | cellid + styear
s <- list(all = v, `some forest` = v[forest_cover == 1])
fits <- rbindlist(lapply(names(s), function(k) rbindlist(lapply(c("trend", "none"), function(sp) {
  g <- if (sp == "trend") f else f0
  d <- s[[k]]
  m <- feols(g, d)
  rbind(
    cbind(sample = k, spec = sp, states = "all", row_of(m, ~blk), row_of(m, ~block)[, .(se_block = se, p_block = p)]),
    rbindlist(lapply(sort(unique(d$state)), function(x) {
      m <- feols(g, d[state != x])
      cbind(sample = k, spec = sp, states = paste("without", x), row_of(m, ~blk), row_of(m, ~block)[, .(se_block = se, p_block = p)])
    }))
  )
}))))
means <- v[, .(ever = mean(tapply(con_Mining50, cellid, max)), mean = mean(con_Mining50),
  before_law = mean(con_Mining50[year < first_pesa_exposure]), after = mean(con_Mining50[year >= first_pesa_exposure])), keyby = .(state, sch)]
byyear <- v[, .(share = mean(con_Mining50)), keyby = .(year, sch)]
fwrite(fits, "tabs/05_table2.csv")
fwrite(means, "tabs/05_conflict_by_state.csv")
print(fits, digits = 2, nrows = 60)
print(means, digits = 2, nrows = 60)
print(dcast(byyear, year ~ sch, value.var = "share"), digits = 2)
