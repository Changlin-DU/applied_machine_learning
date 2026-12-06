# Tune Lasso and random forest using the same chronological validation folds.

required_packages <- c("glmnet", "ranger")
available <- vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)

if (!all(available)) {
  stop(
    paste("Install the missing packages:", paste(required_packages[!available], collapse = ", ")),
    call. = FALSE
  )
}

metrics_dir <- file.path("results", "metrics")
models_dir <- file.path("results", "models")

train_data <- read.csv(
  file.path("data", "processed", "train.csv"),
  stringsAsFactors = FALSE
)
folds <- read.csv(file.path(metrics_dir, "rolling_folds.csv"))
baseline <- read.csv(file.path(metrics_dir, "cv_baseline_metrics.csv"))

train_data$date <- as.Date(train_data$date)
folds$fit_start <- as.Date(folds$fit_start)
folds$fit_end <- as.Date(folds$fit_end)
folds$validation_start <- as.Date(folds$validation_start)
folds$validation_end <- as.Date(folds$validation_end)

weekday_levels <- c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")
train_data$weekday <- factor(train_data$weekday, levels = weekday_levels)

model_formula <- ridership ~ weekday + season_sin + season_cos +
  lag_7 + lag_14 + lag_28

# The design matrix uses fixed calendar categories and no fitted preprocessing.
design_matrix <- model.matrix(model_formula, data = train_data)[, -1L, drop = FALSE]

# Fit Lasso in millions of rides and report errors in rides.
outcome_scale <- 1e6
lambda_grid <- 10^seq(-1, -4, length.out = 16)
forest_grid <- expand.grid(
  mtry = c(2L, 4L, 6L),
  min.node.size = c(5L, 15L)
)
n_trees <- 300L

lasso_errors <- vector("list", nrow(folds))
forest_errors <- vector("list", nrow(folds))

for (i in seq_len(nrow(folds))) {
  fit_rows <- which(
    train_data$date >= folds$fit_start[i] &
      train_data$date <= folds$fit_end[i]
  )
  validation_rows <- which(
    train_data$date >= folds$validation_start[i] &
      train_data$date <= folds$validation_end[i]
  )
  
  stopifnot(length(fit_rows) > 0L, length(validation_rows) > 0L)
  actual <- train_data$ridership[validation_rows]
  
  lasso_fit <- glmnet::glmnet(
    x = design_matrix[fit_rows, , drop = FALSE],
    y = train_data$ridership[fit_rows] / outcome_scale,
    alpha = 1,
    lambda = lambda_grid
  )
  
  lasso_predictions <- predict(
    lasso_fit,
    newx = design_matrix[validation_rows, , drop = FALSE],
    s = lambda_grid
  ) * outcome_scale
  
  lasso_errors[[i]] <- sweep(lasso_predictions, 1L, actual, FUN = "-")
  forest_errors[[i]] <- matrix(
    NA_real_,
    nrow = length(validation_rows),
    ncol = nrow(forest_grid)
  )
  
  for (j in seq_len(nrow(forest_grid))) {
    forest_fit <- ranger::ranger(
      formula = model_formula,
      data = train_data[fit_rows, ],
      num.trees = n_trees,
      mtry = forest_grid$mtry[j],
      min.node.size = forest_grid$min.node.size[j],
      respect.unordered.factors = "order",
      seed = 6400L + i,
      num.threads = 1L
    )
    
    forest_predictions <- predict(
      forest_fit,
      data = train_data[validation_rows, ]
    )$predictions
    
    forest_errors[[i]][, j] <- forest_predictions - actual
  }
  
  cat("Completed fold", folds$fold[i], "of", nrow(folds), "\n")
}

lasso_errors <- do.call(rbind, lasso_errors)
forest_errors <- do.call(rbind, forest_errors)

stopifnot(
  nrow(lasso_errors) == baseline$validation_days,
  nrow(forest_errors) == baseline$validation_days
)

lasso_results <- data.frame(
  lambda = lambda_grid,
  mae = colMeans(abs(lasso_errors)),
  rmse = sqrt(colMeans(lasso_errors^2))
)

forest_results <- data.frame(
  forest_grid,
  mae = colMeans(abs(forest_errors)),
  rmse = sqrt(colMeans(forest_errors^2))
)

best_lasso <- lasso_results[which.min(lasso_results$mae), , drop = FALSE]
best_forest <- forest_results[which.min(forest_results$mae), , drop = FALSE]

cv_comparison <- rbind(
  baseline,
  data.frame(
    model = c("Lasso", "Random forest"),
    validation_days = nrow(lasso_errors),
    mae = c(best_lasso$mae, best_forest$mae),
    rmse = c(best_lasso$rmse, best_forest$rmse)
  )
)
cv_comparison <- cv_comparison[order(cv_comparison$mae), ]

write.csv(lasso_results, file.path(metrics_dir, "cv_lasso_grid.csv"), row.names = FALSE)
write.csv(forest_results, file.path(metrics_dir, "cv_forest_grid.csv"), row.names = FALSE)
write.csv(cv_comparison, file.path(metrics_dir, "cv_model_comparison.csv"), row.names = FALSE)

# Refit both tuned models using only outcomes available before the test period.
forecast_start <- max(train_data$date) + 1L
gap_days <- as.integer(folds$validation_start[1L] - folds$fit_end[1L])
final_fit_end <- forecast_start - gap_days
final_rows <- which(train_data$date <= final_fit_end)

final_lasso <- glmnet::glmnet(
  x = design_matrix[final_rows, , drop = FALSE],
  y = train_data$ridership[final_rows] / outcome_scale,
  alpha = 1,
  lambda = lambda_grid
)

final_forest <- ranger::ranger(
  formula = model_formula,
  data = train_data[final_rows, ],
  num.trees = n_trees,
  mtry = best_forest$mtry,
  min.node.size = best_forest$min.node.size,
  respect.unordered.factors = "order",
  seed = 6400L,
  num.threads = 1L
)

saveRDS(
  list(
    lasso = final_lasso,
    forest = final_forest,
    best_lasso = best_lasso,
    best_forest = best_forest,
    formula = model_formula,
    matrix_columns = colnames(design_matrix),
    weekday_levels = weekday_levels,
    outcome_scale = outcome_scale,
    final_fit_end = final_fit_end
  ),
  file.path(models_dir, "tuned_models.rds")
)

cat("\nSelected Lasso lambda:", best_lasso$lambda, "\n")
cat("Selected random forest mtry:", best_forest$mtry, "\n")
cat("Selected random forest min.node.size:", best_forest$min.node.size, "\n")
cat("Final fitting cutoff:", format(final_fit_end), "\n\n")
cat("Rolling validation comparison:\n")
print(cv_comparison, row.names = FALSE)