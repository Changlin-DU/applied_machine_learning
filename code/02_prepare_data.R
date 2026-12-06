# Build one-day-ahead forecasting features and chronological data splits.

raw_file <- file.path("data", "raw", "mta_subway_daily_2023_2026.csv")
processed_dir <- file.path("data", "processed")

if (!file.exists(raw_file) || !dir.exists(processed_dir)) {
  stop("Run code/01_get_data.R from the project root first.", call. = FALSE)
}

raw_data <- read.csv(raw_file, stringsAsFactors = FALSE)
dates <- as.Date(substr(raw_data$date, 1L, 10L), format = "%Y-%m-%d")

if (nrow(raw_data) <= 28L || anyNA(dates) || any(diff(as.integer(dates)) != 1L)) {
  stop("The input must contain consecutive dates in ascending order.", call. = FALSE)
}

# Use calendar features that are known before the target date.
calendar <- as.POSIXlt(dates)
weekday_names <- c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")
year_angle <- 2 * pi * calendar$yday / 365.25

# Each row represents the date being predicted.
# All ridership predictors come from at least seven calendar days earlier.
target_rows <- seq.int(29L, nrow(raw_data))
ridership <- raw_data$count

model_data <- data.frame(
  date = dates[target_rows],
  ridership = ridership[target_rows],
  weekday = weekday_names[calendar$wday[target_rows] + 1L],
  season_sin = sin(year_angle[target_rows]),
  season_cos = cos(year_angle[target_rows]),
  lag_7 = ridership[target_rows - 7L],
  lag_14 = ridership[target_rows - 14L],
  lag_28 = ridership[target_rows - 28L]
)

test_start <- as.Date("2026-06-01")
train_data <- model_data[model_data$date < test_start, ]
test_data <- model_data[model_data$date >= test_start, ]

stopifnot(
  !anyNA(model_data),
  nrow(train_data) > 0L,
  nrow(test_data) > 0L,
  max(train_data$date) < min(test_data$date),
  nrow(train_data) + nrow(test_data) == nrow(raw_data) - 28L
)

write.csv(train_data, file.path(processed_dir, "train.csv"), row.names = FALSE)
write.csv(test_data, file.path(processed_dir, "test.csv"), row.names = FALSE)

split_summary <- data.frame(
  split = c("Training", "Test"),
  rows = c(nrow(train_data), nrow(test_data)),
  first_date = c(min(train_data$date), min(test_data$date)),
  last_date = c(max(train_data$date), max(test_data$date))
)

print(split_summary, row.names = FALSE)
cat("\nRows used as lag history:", nrow(raw_data) - nrow(model_data), "\n")
cat("Prepared files: data/processed/train.csv and data/processed/test.csv\n")