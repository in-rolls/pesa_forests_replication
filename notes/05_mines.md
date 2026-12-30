# Mining: conflict results are imprecise, and effects far from mines are negative

**Table 2, mining conflict.** The article says the law raised the onset of mining conflict. The published estimates have p-values of 0.07 and 0.08. The clusters are `blk`, which codes each block separately in each year. Clustered by block, the standard errors double.

| Sample | Estimate | Published SE | SE by block | p, by block |
|---|---:|---:|---:|---:|
| All pixels | 0.0083 | 0.0046 | 0.0089 | 0.35 |
| Above-median forest | 0.0111 | 0.0063 | 0.0123 | 0.37 |

- **By state.** Without Orissa the first estimate is −0.008 (0.008). Without Andhra Pradesh it is 0.030 (0.009).
- **Without pixel trends** it is 0.044 (0.013). That is larger and clearly positive, so the size depends on the trends.
- **Outcome.** A pixel counts as having a conflict if one lies within 50 km, so one conflict switches on many neighboring blocks at once. Clustering by block does not capture that.
- **Coverage.** The data record no conflict in any pixel before 2003. In seven of the nine states there is none before the law, so there is no earlier trend to compare.

**Figure 8b, distance to mines.** The article reads this figure as larger gains near mines. The estimates beyond 50 km are negative, and larger in size than the gains nearby. The text does not discuss them.

| Distance to a mine | Estimate | Published SE | SE by block |
|---|---:|---:|---:|
| 0–10 km | 0.26 | 0.04 | 0.10 |
| 10–20 km | 0.13 | 0.03 | 0.10 |
| 20–30 km | 0.30 | 0.03 | 0.13 |
| 30–40 km | 0.07 | 0.04 | 0.12 |
| 40–50 km | 0.17 | 0.05 | 0.20 |
| 50–60 km | −0.40 | 0.06 | 0.20 |
| 60–70 km | −0.57 | 0.09 | 0.23 |
| 70–80 km | −0.66 | 0.08 | 0.26 |
| 80–90 km | −0.67 | 0.06 | 0.19 |
| 90–100 km | −0.69 | 0.05 | 0.13 |

The published errors ignore clustering because of a [bug in the interflex package](https://github.com/xuyiqing/interflex/pull/43), since fixed. The code asked for clusters and the package dropped the request without a warning. Clustered by block, two of the five estimates within 50 km differ from zero at 5%, and all five beyond it do. The effect does decline with distance: −0.011 per km (0.003).

Without Andhra Pradesh, none of the estimates within 50 km differs from zero at 5%. The five beyond 50 km range from −0.34 to −0.74.

Each distance beyond 60 km has 200 to 230 Scheduled pixels, against 2,100 within 10 km.

Run `Rscript scripts/05_mines.R` and `Rscript scripts/05_conflict.R`. Results are in `tabs/05_*.csv`.
