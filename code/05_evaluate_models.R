# Evaluate the locked models and the weekly baseline on the holdout period.

required_packages <- c("glmnet", "ranger")
available <- vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)

if (!all(available)) {
  stop(
    paste("Install the missing packages:", paste(required_packages[!available], collapse = ", ")),
    call. = FALSE
  )
}

test_file <- file.path("data", "processed", "test.csv")
model_file <- file.path("results", "models", "tuned_models.rds")
metrics_dir <- file.path("results", "metrics")

if (!file.exists(test_file) || !file.exists(model_file) || !dir.exists(metrics_dir)) {
  stop("Run the data preparation and model training scripts first.", call. = FALSE)
}

test_data <- read.csv(test_file, stringsAsFactors = FALSE)
models <- readRDS(model_file)

test_data$date <- as.Date(test_data$date)
test_data$weekday <- factor(test_data$weekday, levels = models$weekday_levels)

expected_dates <- seq(
  as.Date("2026-06-01"),
  as.Date("2026-11-30"),
  by = "day"
)

stopifnot(
  identical(format(test_data$date), format(expected_dates)),
  as.integer(min(test_data$date) - models$final_fit_end) >= 7L,
  !anyNA(test_data)
)

# Build the same predictor matrix used during training.
predictor_terms <- delete.response(terms(models$formula))
test_matrix <- model.matrix(predictor_terms, data = test_data)[, -1L, drop = FALSE]

if (!identical(colnames(test_matrix), models$matrix_columns)) {
  stop("The test predictor columns do not match the training columns.", call. = FALSE)
}

lasso_prediction <- as.numeric(
  predict(
    models$lasso,
    newx = test_matrix,
    s = models$best_lasso$lambda
  )
) * models$outcome_scale

forest_prediction <- predict(
  models$forest,
  data = test_data
)$predictions

predictions <- data.frame(
  date = test_data$date,
  actual = test_data$ridership,
  weekly_naive = test_data$lag_7,
  lasso = lasso_prediction,
  random_forest = forest_prediction
)

prediction_matrix <- as.matrix(
  predictions[c("weekly_naive", "lasso", "random_forest")]
)

stopifnot(all(is.finite(prediction_matrix)))

errors <- sweep(prediction_matrix, 1L, predictions$actual, FUN = "-")
mae <- colMeans(abs(errors))
rmse <- sqrt(colMeans(errors^2))
baseline_mae <- mae[["weekly_naive"]]

test_metrics <- data.frame(
  model = c("Weekly naive", "Lasso", "Random forest"),
  test_days = nrow(predictions),
  mae = unname(mae),
  rmse = unname(rmse),
  mae_improvement_pct = unname(100 * (baseline_mae - mae) / baseline_mae)
)

test_metrics <- test_metrics[order(test_metrics$mae), ]

write.csv(
  predictions,
  file.path(metrics_dir, "test_predictions.csv"),
  row.names = FALSE
)
write.csv(
  test_metrics,
  file.path(metrics_dir, "test_model_comparison.csv"),
  row.names = FALSE
)

cat("Test period:", format(min(test_data$date)), "to", format(max(test_data$date)), "\n")
cat("Test days:", nrow(test_data), "\n\n")
cat("Holdout performance:\n")
print(test_metrics, row.names = FALSE)