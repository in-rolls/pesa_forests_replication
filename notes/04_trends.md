# The preferred estimates depend on unit-specific trends

With state-by-year effects, the forest cover estimate goes from 0.150 to 0.362 when each pixel gets its own straight-line trend. The deforestation estimate goes from −0.016 (p = 0.39) to −0.067 (p = 0.04) when each village does. The article presents the version with trends as preferred, and it is the version behind Figure 4.

Those trends are fitted to all years, including years after the law. If the law changes forest cover gradually, part of its effect goes into the trend. If effects differ over time, the estimate is no longer a simple average of them. An alternative is to fit the Scheduled-minus-other gap in each state before the law, extend it forward, and measure the departure.

**Forest cover, by first year of data used** (1994 and 2000 left out because the satellite has no data for them)

| First year | No trend | Trend, all years | Trend, years before the law only |
|---|---:|---:|---:|
| 1982 | 0.13 (0.11) | 0.13 (0.11) | −0.03 (0.12) |
| 1990 | 0.06 (0.09) | 0.33 (0.14) | 0.40 (0.22) |
| 1995 | 0.03 (0.08) | 0.24 (0.15) | 0.76 (0.37) |

Standard errors are clustered by block, or bootstrapped by block in the last column. The first two columns use block averages, so the 1995 trend figure is 0.24 where pixels give 0.25.

The last column runs from −0.03 to 0.76 depending on where the data start. With a 1995 start, the early states have only five years before the law, so the extended trend is close to guesswork. With all years since 1982, the estimates are small and none is distinguishable from zero.

The appendix reports an interactive fixed effects model, which does not impose straight-line trends. Its estimate is 0.185, about half of the preferred one.

Run `Rscript scripts/07_trends.R`. Results are in `tabs/07_*.csv`.
