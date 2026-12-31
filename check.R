# Check the archived estimates using --example, or the latest model run by default.
suppressPackageStartupMessages(library(dplyr))
dir.create("output", showWarnings = FALSE)
demo <- identical(commandArgs(trailingOnly = TRUE), "--example")
folder <- if (demo) "examples" else "output"
table2 <- read.csv(file.path(folder, "table2.csv"))
table3 <- read.csv(file.path(folder, "table3.csv"))
if (demo) {
  # Avoid overwriting the live comparison report.
  dir.create("output/example", showWarnings = FALSE)
}
report_dir <- if (demo) "output/example" else "output"
source("R/05_check.R")
