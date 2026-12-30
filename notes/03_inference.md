# Standard errors are clustered by block and year, not by block

The article says standard errors are clustered by block. In the forest cover data the cluster variable, `blk`, has a new code for each block in each year. That treats a block's repeated yearly measurements as unrelated. The true block can be recovered, because pixels that share a code in one year share one in every year. The deforestation data are not affected.

**Table 1**

| Column | Estimate | Published SE | SE by block | p, published SE | p, by block |
|---|---:|---:|---:|---:|---:|
| 1 Forest cover, year effects | 0.120 | 0.074 | 0.082 | 0.10 | 0.15 |
| 2 Forest cover, state-by-year effects | 0.150 | 0.065 | 0.085 | 0.021 | 0.076 |
| 3 Forest cover, plus pixel trends | 0.362 | 0.114 | 0.156 | 0.001 | 0.020 |
| 4 Deforestation, year effects | −0.088 | 0.020 | 0.020 | <0.001 | <0.001 |
| 5 Deforestation, state-by-year effects | −0.016 | 0.019 | 0.019 | 0.39 | 0.39 |
| 6 Deforestation, plus village trends | −0.067 | 0.033 | 0.033 | 0.041 | 0.041 |

**"All estimates significant at the 1% level."** With the published standard errors this holds for columns 3 and 4 only. Clustered by block, it holds for column 4.

**Figure 4.** All ten forest cover estimates stay significant at 5%. They all use pixel trends. With state-by-year effects alone, six of ten are significant with the published clusters and four with blocks.

**Figure 5.** In the main sample two of the seven estimates from the first year of the law on are significant at 5%, years 1 and 6. Three are close to zero or negative. The text says the bulk of effects are "large and persistent".

**Placebo test (Figure A1b).** The test shuffles Scheduled status pixel by pixel, although whole blocks are Scheduled. Shuffling pixels makes chance results look smaller than they are.

| Shuffled | Spread of placebo estimates | p |
|---|---:|---:|
| Pixels, as published | 0.043 | 0.003 (the smallest possible with 300 draws) |
| Blocks | 0.136 | 0.015 |

For deforestation, shuffling blocks gives p = 0.032 with village trends and 0.43 without. The block versions round the few blocks with mixed status to the majority, which moves the forest estimate from 0.362 to 0.334.

**Figure 6.** The note says standard errors are bootstrapped by block. The code calls `PanelEstimate` with the pixel as the unit, and that function [resamples units](https://github.com/insongkim/PanelMatch/blob/master/R/PanelEstimate.R). The published intervals therefore treat neighboring pixels as independent. I have not recomputed them.

Run `Rscript scripts/03_inference.R` and `Rscript scripts/04_placebos.R`. Results are in `tabs/03_*.csv` and `tabs/04_placebos.csv`. The Figure 5 estimates are in `tabs/02_events.csv`, added with the state-by-state results.
