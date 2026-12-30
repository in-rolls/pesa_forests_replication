# Table 1 and Figure 4 with the authors' cluster codes and with blocks as clusters.
source("R/data.R")
v <- main_vcf()
g <- load_gfc()[pref == 1]
specs <- list(
  list("1", v, forest_index ~ D | cellid + year, ~blk, ~block),
  list("2", v, forest_index ~ D | cellid + styear, ~blk, ~block),
  list("3", v, forest_index ~ D | cellid[t] + styear, ~blk, ~block),
  list("4", g, def_ha ~ D | village + year, ~block, ~block_id),
  list("5", g[gfc3 == TRUE], def_ha ~ D | village + styear, ~block, ~block_id),
  list("6", g[gfc3 == TRUE], def_ha ~ D | village[t] + styear, ~block, ~block_id)
)
table1 <- rbindlist(lapply(specs, function(s) {
  m <- feols(s[[3]], s[[2]])
  cbind(column = s[[1]], n = nobs(m), row_of(m, s[[4]]), row_of(m, s[[5]])[, .(se_block = se, p_block = p)])
}))
v <- load_vcf()
v[, decile := dplyr::ntile(cover_1990, 10)]
figure4 <- rbindlist(lapply(c("year", "styear", "trend"), function(k) {
  f <- list(year = forest_index ~ D | cellid + year, styear = forest_index ~ D | cellid + styear,
    trend = forest_index ~ D | cellid[t] + styear)[[k]]
  rbindlist(lapply(1:10, function(i) {
    m <- feols(f, v[decile >= i])
    cbind(spec = k, decile = i, row_of(m, ~blk), row_of(m, ~block)[, .(se_block = se, p_block = p)])
  }))
}))
fwrite(table1, "tabs/03_table1.csv")
fwrite(figure4, "tabs/03_figure4.csv")
print(table1, digits = 3)
print(figure4[, .(authors_codes = sum(p < 0.05), blocks = sum(p_block < 0.05)), spec])
