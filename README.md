# Sexual orientation, victimisation and suicidality in the U.S. YRBS
**Wenyi Wang · Archives of Sexual Behavior (2026) · [Published article](https://doi.org/10.1007/s10508-026-03534-x)**

Do associations between victimisation, hopelessness and three suicide-related outcomes differ across sexual orientation groups? This repository reproduces the weighted regression analyses in Tables 2 and 3 using five national surveys from 2015 to 2023. These are repeated cross-sections. Interpret the estimates as associations.

## Replication status

The main complete-case sample contains 20,367 respondents. The separate 2023 analysis contains 5,819. Both counts agree with the article. The table below checks odds ratios, including intercepts, at the precision printed in the article.

| Analysis | Odds ratios matching at two decimals | R code | Aggregate output |
|---|---:|---|---|
| Table 2, total victimisation | 36 / 36 | [Main models](R/03_models.R) | [Table 2](examples/table2.csv) |
| Table 2, separate victimisation measures | 47 / 48 | [Main models](R/03_models.R) | [Table 2](examples/table2.csv) |
| Table 3, separate 2023 analysis | 43 / 45 | [Supplement](R/04_supplement.R) | [Table 3](examples/table3.csv) |

Three values differ by 0.01 after rounding. The cause is unresolved. See [the comparison notes](VALIDATION.md) and [computed differences](examples/differences.csv). This release covers the regression tables. Descriptive tables, figures, imputation analyses, confidence intervals and significance markers are outside the verified scope.

## Inspect the comparison without survey files

Install dplyr in R, then run this command from the project root. It compares saved aggregate estimates with the [published odds ratios](checks/published_or.csv) and writes a report under `output/example/`. Expect a warning identifying the three differences.

```sh
Rscript --vanilla check.R --example
```

## Refit the models

1. Obtain the five national SPSS files following the [data guide](DATA.md). Keep respondent records outside version control.
2. Install the required packages in R. See [versions used](versions.csv).
3. Run from the project root in a new R session.

```r
install.packages(c("haven", "dplyr", "tidyr", "PSweight", "survey"))
```

```sh
Rscript --vanilla run_all.R
```

The runner reads files by year, [harmonises items](R/01_harmonise.R), [checks unique identifiers and forms the sample](R/02_sample.R), estimates both tables and [checks the results](R/05_check.R). It retains the analytical choices of the [original notebook](https://github.com/WenyiWangUTD/sexual_suicide/blob/503d46d2/comparison.qmd), including covariate coding, reference categories and survey design. The models use propensity score overlap weights. Only aggregate results are written.

Inspect `output/sample_flow.csv`, `output/table2.csv`, `output/table3.csv`, `output/comparison.csv` and `output/differences.csv`. Use `Rscript --vanilla check.R` to repeat the comparison without refitting. Set STRICT_REFERENCE=1 to return a failing exit status for any published discrepancy.

## Citation

Wang, W. (2026). Do victimization and hopelessness relate to suicidality differently across sexual orientation? Evidence from the 2015–2023 U.S. Youth Risk Behavior Surveys. *Archives of Sexual Behavior*. [doi:10.1007/s10508-026-03534-x](https://doi.org/10.1007/s10508-026-03534-x)
