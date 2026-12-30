# Forest cover for 1994 and 2000 is a copy of the year before

The satellite product behind the forest cover data has [no data for 1994 or 2000](https://lpdaac.usgs.gov/documents/1320/VCF5KYR_User_Guide_v1.pdf). In `vcf_data_complete.csv` both years are filled in: all 64,828 pixels have exactly the 1993 values in 1994 and the 1999 values in 2000, for tree cover, other vegetation and bare ground. In every other year at most 17% of pixels repeat the year before on all three. I found no mention of this in the article, its appendix or the archive's README.

The year 2000 matters because it is in the main sample (1995 on). It is the first year of the law in Himachal Pradesh, Madhya Pradesh and Rajasthan, and the last or a late year before it in the other six states. So 1999 counts twice, once as a year after the law in three states.

**Table 1, forest cover, with the year 2000 dropped**

| Model | Published | Without 2000 |
|---|---:|---:|
| Column 2: pixel and state-by-year effects | 0.150 (0.065) | 0.034 (0.065) |
| Column 3: adds pixel trends (preferred) | 0.362 (0.114) | 0.251 (0.116) |

Standard errors use the authors' cluster codes. Clustering by block, the preferred estimate without 2000 is 0.251 (0.143), p = 0.08.

**Figure 4.** Clustering by block, all ten estimates are significant at 5% with the copied year. Without it, three are: the samples starting at the 8th, 9th and 10th deciles of 1990 forest cover.

**Dropping 1999 as well** gives 0.040 (0.132) in the preferred model. The 1999 values are real data, so this is not a correction. It shows how much the estimate rests on that one year.

The year 1994 is outside the main sample but inside the 1990–1999 sample of Figure 7a, where it is the first year of ordinary councils in Madhya Pradesh.

Run `Rscript scripts/01_missing_years.R`. Results are in `tabs/01_*.csv`.
