# The article's two placebo tests, with assignment permuted at the level where it varies.
source("R/data.R")
set.seed(20261230)
draws <- 5000
# Within a state every Scheduled block switches on in the same year, so treatment is status times post.
# Its residual after unit effects (and unit trends) and state-by-year effects is the product of
# demeaned status and post net of a constant (and a line). That makes each draw a weighted sum.
net <- function(p, t, trend) resid(if (trend) lm(p ~ t) else lm(p ~ 1))
estimate <- function(d, s, trend) {
  num <- den <- 0
  for (x in d) {
    z <- s[x$id] - sum(x$n * s[x$id]) / sum(x$n)
    p <- net(x$post, x$t, trend)
    num <- num + sum(x$n * z * (x$Y %*% p))
    den <- den + sum(x$n * z^2) * sum(p^2)
  }
  num / den
}
prepare <- function(d, unit) {
  u <- unique(d[, .(id = get(unit), state, sch = round(sch), n)])
  u[, k := .I]
  lapply(split(u, u$state), function(x) {
    y <- d[state == x$state[1]]
    w <- dcast(y, get(unit) ~ t, value.var = "y")
    stopifnot(identical(as.character(w[[1]]), as.character(x[order(id)]$id)))
    x <- x[order(id)]
    first <- y[D > 0.5, min(t)]
    tt <- as.numeric(names(w)[-1])
    list(id = x$k, n = x$n, s = x$sch, Y = as.matrix(w[, -1]), t = tt, post = as.numeric(tt >= first))
  })
}
run <- function(d, unit) {
  x <- prepare(d, unit)
  s <- numeric(sum(lengths(lapply(x, `[[`, "id"))))
  for (i in x) s[i$id] <- i$s
  rbindlist(lapply(c(FALSE, TRUE), function(tr) {
    obs <- estimate(x, s, tr)
    null <- replicate(draws, {
      z <- s
      for (i in x) z[i$id] <- sample(i$s)
      estimate(x, z, tr)
    })
    data.table(trend = tr, estimate = obs, placebo_sd = sd(null), p = (1 + sum(abs(null) >= abs(obs))) / (1 + draws))
  }))
}
v <- main_vcf()
g <- load_gfc()[pref == 1 & gfc3 == TRUE]
v[, t := as.numeric(t)]
px <- v[, .(cellid, state, year, styear, t, y = forest_index, D, sch, n = 1)]
out <- rbind(
  cbind(outcome = "forest", permuted = "blocks", run(to_blocks(v, "forest_index", "cellid", "block"), "block")),
  cbind(outcome = "deforestation", permuted = "blocks", run(to_blocks(g, "def_ha", "village", "block_id"), "block_id"))
)
draws <- 300
out <- rbind(out, cbind(outcome = "forest", permuted = "pixels, as in the article", run(px, "cellid")))
fwrite(out, "tabs/04_placebos.csv")
print(out, digits = 3)
