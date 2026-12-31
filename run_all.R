# Run with Rscript --vanilla run_all.R in the repository root.
suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(tidyr)
  library(PSweight)
})
set.seed(123)
dir.create("output", showWarnings = FALSE)
year <- seq(2015, 2023, by = 2)
name <- paste0("yrbs", year)
paths <- file.path(Sys.getenv("YRBS_DIR", unset = "data/raw"), paste0(name, ".sav"))
if (!all(file.exists(paths))) stop("Missing inputs: ", paste(basename(paths[!file.exists(paths)]), collapse=", "), ". See README.md.")
for (i in seq_along(paths)) {
  x <- read_sav(paths[i])
  assign(name[i], data.frame(year = year[i], x, no = seq_len(nrow(x))))
}
source("R/01_harmonise.R")
source("R/02_sample.R")
message("Complete cases: ", nrow(final_na))
stopifnot(nrow(final_na) == 20367L)
flow <- data.frame(year = year, input_n = sapply(name, function(x) nrow(get(x))),
                   complete_n = as.integer(table(final_na$year_re)))
write.csv(flow, "output/sample_flow.csv", row.names = FALSE)
tidy_models <- function(models, label) {
  names(models) <- c("ideation", "planning", "attempts")
  bind_rows(lapply(models, function(fit) {
    tab <- coef(summary(fit))
    data.frame(model = label, term = rownames(tab), log_odds = tab[,1],
               se = tab[,2], odds_ratio = exp(tab[,1]), p = tab[,4], row.names = NULL)
  }), .id = "outcome")
}
source("R/03_models.R")
source("R/04_supplement.R")
report_dir <- "output"
source("R/05_check.R")
