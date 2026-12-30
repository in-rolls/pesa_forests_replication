suppressPackageStartupMessages({
  library(data.table)
  library(fixest)
})
setFixest_notes(FALSE)

raw <- function(f) file.path("data/raw", f)

# `blk` is a block-by-year code. Pixels that share a code in one year share it in every year,
# so the first year's code identifies the block.
load_vcf <- function(from = 1995) {
  cache <- "data/derived/vcf.rds"
  if (!file.exists(cache)) {
    v <- fread(raw("vcf_data_complete.csv"))
    setnames(v, "d", "D", skip_absent = TRUE)
    first <- v[order(year), .(b = blk[1]), cellid]
    v[first, block := i.b, on = "cellid"]
    stopifnot(
      v[, uniqueN(block), blk][, all(V1 == 1)],
      v[, uniqueN(blk), .(block, year)][, all(V1 == 1)]
    )
    dir.create("data/derived", showWarnings = FALSE)
    saveRDS(v, cache)
  }
  v <- readRDS(cache)[year >= from]
  setDT(v)
  v[, t := year - 1995]
  v[]
}

# Table 1 keeps pixels above the 1990 median (more than 2% tree cover).
main_vcf <- function(from = 1995) {
  v <- load_vcf(from)
  v[cover_1990 > quantile(load_vcf()$cover_1990, 0.5)]
}

load_gfc <- function() {
  g <- fread(raw("gfc_dta.csv"))
  g[, block_id := paste(state, block)]
  g[]
}

# Block-by-year means weighted by pixels give the pixel-level estimate exactly when treatment
# is constant within a block and the panel is balanced.
to_blocks <- function(d, y, unit, block) {
  d[, .(y = mean(get(y)), D = mean(D), sch = mean(sch), n = uniqueN(get(unit))),
    by = c(block, "state", "year", "styear", "t")]
}

row_of <- function(m, vcov, term = 1) {
  s <- summary(m, vcov = vcov)
  data.table(estimate = coef(s)[[term]], se = se(s)[[term]], p = pvalue(s)[[term]])
}
