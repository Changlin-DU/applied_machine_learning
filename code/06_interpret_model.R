# Measure grouped permutation importance and save a labeled figure.

if (!requireNamespace("ranger", quietly = TRUE)) {
  stop("Install the ranger package before running this script.", call. = FALSE)
}

test_file <- file.path("data", "processed", "test.csv")
model_file <- file.path("results", "models", "tuned_models.rds")
metrics_dir <- file.path("results", "metrics")
figures_dir <- file.path("results", "figures")

if (!file.exists(test_file) || !file.exists(model_file)) {
  stop("Run the data preparation and model training scripts first.", call. = FALSE)
}

dir.create(metrics_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)

test_data <- read.csv(test_file, stringsAsFactors = FALSE)
models <- readRDS(model_file)

test_data$weekday <- factor(test_data$weekday, levels = models$weekday_levels)

feature_groups <- list(
  "Historical ridership" = c("lag_7", "lag_14", "lag_28"),
  "Day of week" = "weekday",
  "Time of year" = c("season_sin", "season_cos")
)

forest_mae <- function(data) {
  predictions <- predict(
    models$forest,
    data = data,
    num.threads = 1L
  )$predictions
  
  mean(abs(data$ridership - predictions))
}

original_mae <- forest_mae(test_data)
n_repeats <- 30L

set.seed(6400L)
row_orders <- replicate(n_repeats, sample.int(nrow(test_data)))

importance_results <- lapply(names(feature_groups), function(group_name) {
  columns <- feature_groups[[group_name]]
  
  mae_increases <- vapply(seq_len(n_repeats), function(i) {
    shuffled_data <- test_data
    shuffled_data[columns] <- test_data[row_orders[, i], columns, drop = FALSE]
    forest_mae(shuffled_data) - original_mae
  }, numeric(1))
  
  data.frame(
    feature_group = group_name,
    repetitions = n_repeats,
    mean_mae_increase = mean(mae_increases),
    sd_mae_increase = sd(mae_increases)
  )
})

importance <- do.call(rbind, importance_results)
importance <- importance[order(importance$mean_mae_increase, decreasing = TRUE), ]

stopifnot(
  is.finite(original_mae),
  all(is.finite(importance$mean_mae_increase)),
  all(is.finite(importance$sd_mae_increase))
)

metrics_file <- file.path(metrics_dir, "forest_grouped_importance.csv")
figure_file <- file.path(figures_dir, "forest_grouped_importance.png")

write.csv(importance, metrics_file, row.names = FALSE)

plot_importance <- function(results, original_mae, n_test_days, output_file) {
  # Reverse the plot order so the most important group appears at the top.
  plot_data <- results[rev(seq_len(nrow(results))), ]
  
  mean_increase <- plot_data$mean_mae_increase / 1000
  sd_increase <- plot_data$sd_mae_increase / 1000
  lower <- mean_increase - sd_increase
  upper <- mean_increase + sd_increase
  
  # Leave space to the right of each whisker for the mean label.
  data_range <- range(c(0, lower, upper))
  label_gap <- diff(data_range) * 0.035
  plot_limits <- c(data_range[1L], data_range[2L] + 5 * label_gap)
  axis_ticks <- pretty(data_range, n = 5)
  axis_ticks <- axis_ticks[
    axis_ticks >= plot_limits[1L] & axis_ticks <= plot_limits[2L]
  ]
  
  bar_fill <- "#F6D5E1"
  bar_border <- "#C887A0"
  whisker_color <- "#87465F"
  text_color <- "#352A30"
  
  png(output_file, width = 1600, height = 950, res = 150, bg = "white")
  on.exit(dev.off(), add = TRUE)
  
  par(
    mar = c(4.6, 10.6, 5.0, 2.0),
    oma = c(3.1, 0, 0, 0),
    family = "sans",
    col.axis = text_color,
    col.lab = text_color,
    col.main = text_color
  )
  
  bar_positions <- barplot(
    mean_increase,
    horiz = TRUE,
    axes = FALSE,
    axisnames = FALSE,
    xlim = plot_limits,
    xaxs = "i",
    col = bar_fill,
    border = bar_border,
    xlab = "Increase in test MAE (thousands of rides per day)"
  )
  
  axis(1, at = axis_ticks, las = 1)
  axis(
    2,
    at = bar_positions,
    labels = plot_data$feature_group,
    las = 1,
    tick = FALSE
  )
  abline(v = 0, col = "#8C7A82")
  
  arrows(
    x0 = lower,
    y0 = bar_positions,
    x1 = upper,
    y1 = bar_positions,
    angle = 90,
    code = 3,
    length = 0.06,
    lwd = 1.7,
    col = whisker_color
  )
  points(mean_increase, bar_positions, pch = 19, cex = 0.8, col = whisker_color)
  
  text(
    x = upper + label_gap,
    y = bar_positions,
    labels = sprintf("%.1f", mean_increase),
    adj = c(0, 0.5),
    font = 2,
    col = text_color
  )
  
  title(main = "What the random forest relies on", adj = 0, line = 2.4)
  mtext(
    sprintf(
      "Grouped permutation importance | %d test days | Original test MAE: %.1f thousand rides",
      n_test_days,
      original_mae / 1000
    ),
    side = 3,
    line = 0.8,
    adj = 0,
    cex = 0.83,
    col = text_color
  )
  
  mtext(
    sprintf(
      "Bars show the mean change across %d shuffles per group.",
      results$repetitions[1L]
    ),
    side = 1,
    outer = TRUE,
    line = 1.6,
    cex = 0.78,
    col = text_color
  )
  mtext(
    "Whiskers show +/- 1 standard deviation across shuffles, not confidence intervals.",
    side = 1,
    outer = TRUE,
    line = 0.4,
    cex = 0.78,
    col = text_color
  )
}

plot_importance(importance, original_mae, nrow(test_data), figure_file)

cat("Original random forest test MAE:", round(original_mae, 1), "\n\n")
cat("Grouped permutation importance:\n")
print(importance, row.names = FALSE)
cat("\nFigure:", figure_file, "\n")