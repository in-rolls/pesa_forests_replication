# Comparisons with ordinary councils and the Forest Rights Act

The article argues that seats reserved for Scheduled Tribes matter, because ordinary councils and the 2008 Forest Rights Act show no effect (Figure 7). Those two estimates use a model without pixel trends. The main result they are set against uses pixel trends.

**Same model for all three** (standard errors clustered by block)

| | All pixels | Above-median forest |
|---|---:|---:|
| **Without pixel trends** (Figure 7) | | |
| PESA | 0.04 (0.07) | 0.16 (0.09) |
| Ordinary councils | −0.13 (0.10) | −0.18 (0.13) |
| Forest Rights Act | −0.09 (0.05) | −0.01 (0.06) |
| **With pixel trends** (Table 1, Figure 4) | | |
| PESA | 0.30 (0.12) | 0.39 (0.16) |
| Ordinary councils | −1.43 (0.28) | −1.66 (0.36) |
| Forest Rights Act | −0.01 (0.08) | −0.09 (0.11) |

- **PESA itself** is not distinguishable from zero in these two samples with the Figure 7 model. It is from the 7th decile up.
- **Ordinary councils** have large negative estimates with pixel trends. The sample is ten years long, 1990 to 1999, with four to seven years before the councils. A trend fitted to so few years is fragile, so I read this as a warning about the trend model and not as evidence that councils harmed forests.
- **Missing data.** Forest cover for 1994 is a copy of 1993. Without 1994, the ordinary council estimates in the Figure 7 model are −0.05 (0.10) and −0.05 (0.12).
- **Timing.** Every state except Jharkhand already had PESA when the Forest Rights Act began. Figure 7b does not adjust for that. Holding PESA fixed, the estimates are −0.19 (0.07) and −0.17 (0.09).

"Above-median forest" here is the 6th decile and up, as in the figures. It differs slightly from Table 1's cutoff because of tied pixels.

The article does not test whether PESA's effect differs from the other two. A finding of no effect for one law and an effect for another does not by itself show that they differ.

Run `Rscript scripts/06_comparisons.R`. Results are in `tabs/06_comparisons.csv`.
