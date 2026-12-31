# Published estimates and local checks

The reference values are the numerical odds ratios in [Wang (2026), Tables 2 and 3](https://link.springer.com/content/pdf/10.1007/s10508-026-03534-x.pdf). The checker joins each term by model and outcome, checks unique keys and rounds the exponentiated coefficient to two decimal places. It does not alter the model or the target to make them agree.

| Table | Outcome and term | Published | Local estimate | Local at two decimals |
|---|---|---:|---:|---:|
| 2, Model 2 | Ideation, bisexual group | 2.93 | 2.935023 | 2.94 |
| 3 | Attempts, intercept | 10.73 | 10.737185 | 10.74 |
| 3 | Ideation, transgender group | 2.73 | 2.723249 | 2.72 |

The remaining 126 coefficients agree at the displayed precision. The source of the three differences is unknown. Resolving them would require comparing the original unrounded model output, estimation environment and input versions with this run.

## Reading the code

- Table 2 uses PSweight's SumStat_SW with survey weights in the propensity score step. The regression design combines overlap and survey weights, with strata and primary sampling units as specified in the original script.
- Table 3 follows the original 2023 grouping rule using Q65. It uses SumStat for overlap weights, followed by the weighted survey model. This grouping is specific to the published analysis. Gender identity and sexual orientation are distinct constructs.
- The checker also compares the recomputed odds ratios to the archived local run with an absolute threshold of 0.00001. That numerical stability check is separate from agreement with the published paper.
- The reported checks assess computational agreement. They do not validate the identification assumptions or the suitability of a specification for a new research question.
