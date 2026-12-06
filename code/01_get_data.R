# Download and validate daily subway ridership from New York State Open Data.
# Source: https://data.ny.gov/d/sayj-mze2

raw_dir <- file.path("data", "raw")
raw_file <- file.path(raw_dir, "mta_subway_daily_2023_2026.csv")

if (!dir.exists(raw_dir)) {
  stop("Run this script from the RStudio project root.", call. = FALSE)
}

api_url <- "https://data.ny.gov/resource/sayj-mze2.csv"

date_filter <- paste(
  "mode = 'Subway'",
  "AND date >= '2023-01-01T00:00:00'",
  "AND date < '2026-12-01T00:00:00'"
)

download_url <- paste0(
  api_url,
  "?%24where=", URLencode(date_filter, reserved = TRUE),
  "&%24order=date&%24limit=5000"
)

has_snapshot <- file.exists(raw_file)
input_file <- if (has_snapshot) raw_file else tempfile(fileext = ".csv")

if (!has_snapshot) {
  download_status <- download.file(download_url, input_file, mode = "wb")
  if (download_status != 0L) {
    stop("The MTA data download failed.", call. = FALSE)
  }
}

subway_daily <- read.csv(input_file, stringsAsFactors = FALSE)
required_columns <- c("date", "mode", "count")

if (!all(required_columns %in% names(subway_daily))) {
  stop("The CSV is missing expected MTA fields.", call. = FALSE)
}

dates <- as.Date(substr(subway_daily$date, 1L, 10L), format = "%Y-%m-%d")

if (anyNA(dates)) {
  stop("The CSV contains missing or invalid dates.", call. = FALSE)
}

expected_dates <- seq(
  as.Date("2023-01-01"),
  as.Date("2026-11-30"),
  by = "day"
)

date_labels <- format(dates, "%Y-%m-%d")
expected_labels <- format(expected_dates, "%Y-%m-%d")

missing_dates <- setdiff(expected_labels, date_labels)
unexpected_dates <- setdiff(date_labels, expected_labels)
duplicate_dates <- unique(date_labels[duplicated(date_labels)])

if (length(missing_dates) + length(unexpected_dates) + length(duplicate_dates) > 0L) {
  stop(
    paste0(
      "Date validation failed. ",
      "Missing: ", length(missing_dates), ". ",
      "Unexpected: ", length(unexpected_dates), ". ",
      "Duplicates: ", length(duplicate_dates), ". ",
      "First affected dates: ",
      paste(head(c(missing_dates, unexpected_dates, duplicate_dates)), collapse = ", ")
    ),
    call. = FALSE
  )
}

if (anyNA(subway_daily$mode) || any(subway_daily$mode != "Subway")) {
  stop("The CSV contains records outside the Subway mode.", call. = FALSE)
}

counts <- subway_daily$count
if (!is.numeric(counts) || any(!is.finite(counts)) || any(counts <= 0)) {
  stop("The CSV contains invalid ridership counts.", call. = FALSE)
}

if (!has_snapshot) {
  if (!file.copy(input_file, raw_file)) {
    stop("Could not save the validated CSV.", call. = FALSE)
  }
  unlink(input_file)
}

cat("File:", raw_file, "\n")
cat("Rows:", nrow(subway_daily), "\n")
cat("Date range:", format(min(dates)), "to", format(max(dates)), "\n")
cat("Validation: passed\n")