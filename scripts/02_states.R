# Which states the estimates come from: by state, leaving one out, and clustering by state.
source("R/data.R")
fs <- list(none = y ~ D | b + styear, trend = y ~ D | b[t] + styear)
v <- to_blocks(main_vcf(), "forest_index", "cellid", "block")[, b := block]
g <- to_blocks(load_gfc()[pref == 1 & gfc3 == TRUE], "def_ha", "village", "block_id")[, b := block_id]
out <- rbindlist(lapply(list(forest = v, deforestation = g), function(d) {
  rbindlist(lapply(names(fs), function(k) {
    fit <- function(x, vc = ~b) row_of(feols(fs[[k]], x, weights = ~n), vc)
    d[, rd := resid(feols(update(fs[[k]], D ~ 1), d, weights = ~n))]
    share <- d[, .(w = sum(n * rd^2)), state][, setNames(w / sum(w), state)]
    states <- sort(unique(d$state))
    rbind(
      cbind(sample = "all states", fit(d), weight = 1),
      cbind(sample = "all states, clustered by state", fit(d, ~state), weight = 1),
      rbindlist(lapply(states, function(s) cbind(sample = paste("only", s), fit(d[state == s]), weight = share[[s]]))),
      rbindlist(lapply(states, function(s) cbind(sample = paste("without", s), fit(d[state != s]), weight = 1 - share[[s]])))
    )[, spec := k]
  }))
}), idcol = "outcome")
fwrite(out, "tabs/02_states.csv")
print(out, digits = 2, nrows = 200)
