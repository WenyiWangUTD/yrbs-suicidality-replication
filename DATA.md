# Survey inputs

Use the [CDC national YRBS datasets and documentation by year](https://www.cdc.gov/yrbs/data/national-yrbs-datasets-documentation.html) and the [CDC conversion guidance](https://www.cdc.gov/yrbs/data/). Select the national high school data separately for each year. State, district and combined trend files have different structures.

Use the matching SPSS input program with each year's ASCII file. Set the input and output paths in the syntax to your local files, run the syntax in SPSS and save each resulting dataset in SPSS format. Preserve the original variable names, codes and missing values. The tested local files use uppercase questionnaire items such as Q1 and lowercase design variables such as weight, psu and stratum. The conversion step was not independently repeated.

| File | Input rows | Complete cases in Table 2 |
|---|---:|---:|
| yrbs2015.sav | 15,624 | 5,996 |
| yrbs2017.sav | 14,765 | 1,120 |
| yrbs2019.sav | 13,677 | 3,866 |
| yrbs2021.sav | 17,232 | 3,631 |
| yrbs2023.sav | 20,103 | 5,754 |
| Total | 81,401 | 20,367 |

The default directory is `data/raw/`. To use an existing local directory, set YRBS_DIR to its path. For example, in a macOS or Linux terminal run the following from the project root, replacing the quoted path.

```sh
YRBS_DIR="/path/to/national-files" Rscript --vanilla run_all.R
```

Compare the [sample flow](examples/sample_flow.csv) before interpreting the models. Table 3 constructs a separate 2023 grouping before complete-case filtering. Its 5,819 respondents differ from the 5,754 respondents in the 2023 portion of Table 2. Preserve both definitions. Keep SPSS files, working data and saved R sessions out of the repository.
