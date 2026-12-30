# The forest cover estimate depends on Andhra Pradesh

Table 1 pools nine states. Without Andhra Pradesh, the preferred forest cover estimate falls from 0.362 to 0.029 (standard error 0.140, clustered by block). Without pixel trends (column 2) it goes from 0.150 to −0.071 (0.080).

**Preferred model, one state at a time** (standard errors clustered by block)

| State | Estimate | SE | Share of the weight |
|---|---:|---:|---:|
| Andhra Pradesh | 2.14 | 0.54 | 13% |
| Rajasthan | 0.61 | 0.20 | 2% |
| Orissa | 0.53 | 0.48 | 16% |
| Chhattisgarh | 0.43 | 0.37 | 28% |
| Maharashtra | 0.17 | 0.24 | 8% |
| Gujarat | 0.01 | 0.15 | 6% |
| Jharkhand | −0.16 | 0.19 | 7% |
| Himachal Pradesh | −0.28 | 0.46 | 2% |
| Madhya Pradesh | −0.78 | 0.16 | 17% |

These use block averages, which put the pooled estimate at 0.353. The pooled estimate is the average of the state estimates with these weights. Madhya Pradesh has a clear estimate in the opposite direction. No other single state moves the pooled estimate as far: leaving out each of the other eight gives 0.31 to 0.64.

**Figure 4 without Andhra Pradesh.** None of the seven samples I reran is significant at 5%. The most forested tenth of pixels has the largest estimate, 0.84 (0.43), p = 0.054.

**With few states.** The law starts on one date per state, so there are nine start dates. Clustering by state gives 0.353 with a standard error of 0.40. With nine clusters of very different sizes that figure is itself unreliable.

**Deforestation.** With village trends, only Jharkhand has an estimate significant at 5% by itself: −0.082 (0.023). Chhattisgarh is 0.022 (0.066), Maharashtra −0.088 (0.113) and Odisha −0.097 (0.060). Without Jharkhand the pooled estimate is −0.064 (0.043). Appendix Table A5 already splits Jharkhand from the rest. It does not split the other states.

The article describes the result as the effect across Scheduled Areas. A reader would want to know that the average combines a large gain in one state, a loss in another, and mostly imprecise estimates elsewhere.

Run `Rscript scripts/02_states.R` and `Rscript scripts/02_without_andhra.R`. Results are in `tabs/02_*.csv`.
