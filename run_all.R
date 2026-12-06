# Reproduce the full analysis from the project root.

scripts <- file.path(
  "code",
  c(
    "01_get_data.R",
    "02_prepare_data.R",
    "03_rolling_validation.R",
    "04_train_models.R",
    "05_evaluate_models.R",
    "06_interpret_model.R"
  )
)

missing_scripts <- scripts[!file.exists(scripts)]
if (length(missing_scripts) > 0L) {
  stop(
    paste("Run from the project root. Missing:", paste(missing_scripts, collapse = ", ")),
    call. = FALSE
  )
}

required_packages <- c("glmnet", "ranger")
available <- vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)

if (!all(available)) {
  stop(
    paste("Install the missing packages:", paste(required_packages[!available], collapse = ", ")),
    call. = FALSE
  )
}

output_dirs <- c(
  "data/raw",
  "data/processed",
  "results/figures",
  "results/metrics",
  "results/models"
)

for (directory in output_dirs) {
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
}

for (script in scripts) {
  cat("\nRunning", script, "\n")
  source(script, local = new.env(parent = globalenv()))
}

session_file <- file.path("results", "session_info.txt")
figure_file <- file.path("results", "figures", "forest_grouped_importance.png")

writeLines(capture.output(sessionInfo()), session_file)

expected_outputs <- c(
  "data/raw/mta_subway_daily_2023_2026.csv",
  "data/processed/train.csv",
  "data/processed/test.csv",
  "results/metrics/cv_model_comparison.csv",
  "results/metrics/test_model_comparison.csv",
  "results/metrics/test_predictions.csv",
  "results/metrics/forest_grouped_importance.csv",
  "results/models/tuned_models.rds",
  figure_file,
  session_file
)

output_sizes <- file.info(expected_outputs)$size
invalid_outputs <- expected_outputs[is.na(output_sizes) | output_sizes == 0]

if (length(invalid_outputs) > 0L) {
  stop(
    paste("Missing or empty outputs:", paste(invalid_outputs, collapse = ", ")),
    call. = FALSE
  )
}

cat("\nPipeline complete. All", length(expected_outputs), "expected outputs are present.\n")
cat("Feature importance figure:", figure_file, "\n")