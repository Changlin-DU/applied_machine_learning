# Define expanding-window validation folds and evaluate the weekly baseline.

train_file <- file.path("data", "processed", "train.csv")
metrics_dir <- file.path("results", "metrics")

if (!file.exists(train_file) || !dir.exists(metrics_dir)) {
  stop("Run code/02_prepare_data.R from the project root first.", call. = FALSE)
}

train_data <- read.csv(train_file, stringsAsFactors = FALSE)
train_data$date <- as.Date(train_data$date)

n_folds <- 5L
validation_days <- 56L
training_gap_days <- 7L
n_days <- nrow(train_data)

if (n_days <= n_folds * validation_days + training_gap_days) {
  stop("The training period is too short for the requested folds.", call. = FALSE)
}

validation_end_rows <- n_days - rev(seq.int(0L, n_folds - 1L)) * validation_days
validation_start_rows <- validation_end_rows - validation_days + 1L

folds <- data.frame(
  fold = seq_len(n_folds),
  fit_start = min(train_data$date),
  fit_end = train_data$date[validation_start_rows] - training_gap_days,
  validation_start = train_data$date[validation_start_rows],
  validation_end = train_data$date[validation_end_rows]
)

baseline_errors <- vector("list", n_folds)

for (i in seq_len(n_folds)) {
  validation_rows <- seq.int(validation_start_rows[i], validation_end_rows[i])
  validation_data <- train_data[validation_rows, ]
  
  baseline_errors[[i]] <- data.frame(
    fold = folds$fold[i],
    date = validation_data$date,
    actual = validation_data$ridership,
    predicted = validation_data$lag_7,
    error = validation_data$ridership - validation_data$lag_7
  )
}

baseline_predictions <- do.call(rbind, baseline_errors)

baseline_metrics <- data.frame(
  model = "Weekly naive",
  validation_days = nrow(baseline_predictions),
  mae = mean(abs(baseline_predictions$error)),
  rmse = sqrt(mean(baseline_predictions$error^2))
)

write.csv(
  folds,
  file.path(metrics_dir, "rolling_folds.csv"),
  row.names = FALSE
)
write.csv(
  baseline_predictions,
  file.path(metrics_dir, "cv_baseline_predictions.csv"),
  row.names = FALSE
)
write.csv(
  baseline_metrics,
  file.path(metrics_dir, "cv_baseline_metrics.csv"),
  row.names = FALSE
)

cat("Rolling validation folds:\n")
print(folds, row.names = FALSE)

cat("\nWeekly baseline metrics:\n")
print(baseline_metrics, row.names = FALSE)