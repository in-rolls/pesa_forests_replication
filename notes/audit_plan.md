# Audit plan

A check counts only if it puts a published number beside a recomputed one, or shows which claim a design limit weakens. Checks that agree with the article are recorded too.

## 1. Reproduce
Rerun every table and figure in the article and appendix as written. Record package versions, and any number that does not match print.

## 2. Construction
- What each row is, whether keys are unique, and whether the panel is balanced.
- Whether `blk` (forest cover data) and `block` (deforestation data) identify administrative blocks.
- How pixels are assigned to blocks and Scheduled Areas, including pixels that straddle a boundary. Whether treatment ever varies inside a block.
- PESA election dates by state, checked against primary sources.
- Sample cutoffs: the text's 2% of forest cover against the percentiles in the code.

## 3. Inference
- Cluster on the level at which Scheduled Area status and election timing vary, and compare it with what each table reports.
- Few-state inference: timing varies only across states (nine for forest cover, four for deforestation). Try state-level clustering with a wild bootstrap and randomization inference.
- Spatial correlation between neighboring pixels.

## 4. Design
- What identifies the effect once state-by-year effects are included: Scheduled against other places within a state.
- Trends before the law, tested jointly and by state. Sensitivity of the main estimates to departures from parallel trends.
- Pixel-specific trends: why the forest cover estimate goes from 0.12 to 0.36, and whether trends fitted after the law absorb or create an effect.
- Staggered timing: estimators that avoid using already treated places as controls.
- Border comparisons, and other programs that target Scheduled Areas at the same time.

## 5. Measurement
- What a change of 0.36 on a 100-point tree cover index means, against the satellite product's own error.
- Whether satellite changes over time coincide with the law's timing.
- Forest cover against deforestation: whether the two outcomes agree where both are observed.

## 6. Mechanisms
Ordinary councils, the Forest Rights Act, Jharkhand, distance to mines, and mining conflict. For each: the comparison made, its interval, and whether the difference from the main effect is tested. A null needs an interval in meaningful units.

## 7. Claims
Every number and significance statement in the text against its table, and causal language against the design.

## 8. Try to break each finding
Look for the best defense of the article's choice before writing a finding up. Drop those that fail, and say so here.
