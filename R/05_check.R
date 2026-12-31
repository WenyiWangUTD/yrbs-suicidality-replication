# Check the published odds ratios separately from numerical reproducibility.
target <- read.csv("checks/published_or.csv")
observed <- bind_rows(table2, table3)
keys <- c("model", "outcome", "term")
stopifnot(nrow(target) == 129L, nrow(observed) == nrow(target),
          !anyDuplicated(target[keys]), !anyDuplicated(observed[keys]))
comparison <- merge(target, observed, by = keys, all = TRUE)
stopifnot(nrow(comparison) == 129L, all(is.finite(comparison$odds_ratio)),
          all(is.finite(comparison$published_or)))
comparison$recomputed_or <- round(comparison$odds_ratio, 2)
comparison$match <- with(comparison, recomputed_or == published_or)
write.csv(comparison, file.path(report_dir, "comparison.csv"), row.names = FALSE)
diffs <- comparison[!comparison$match, ]
write.csv(diffs, file.path(report_dir, "differences.csv"), row.names = FALSE)
print(table(comparison$model, comparison$match))
if (nrow(diffs)) {
  print(diffs[c(keys, "published_or", "recomputed_or")])
  warning(nrow(diffs), " of 129 estimates differ at two decimals. See differences.csv in the report directory.")
  if (Sys.getenv("STRICT_REFERENCE") == "1") stop("Exact published agreement required.")
}
# Independently flag a departure from the archived local run.
baseline <- bind_rows(read.csv("examples/table2.csv"), read.csv("examples/table3.csv"))
paired <- merge(observed, baseline, by = keys, suffixes = c("", "_local"))
stopifnot(nrow(paired) == 129L)
if (any(abs(paired$odds_ratio - paired$odds_ratio_local) > 1e-5))
  warning("The estimates differ from the archived local run. Check input versions and dependencies.")
