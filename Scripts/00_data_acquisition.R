# ============================================================
# STEP 00: DATA ACQUISITION
# Project: Brent Price Analysis
# Source: FRED - DCOILBRENTEU
# ============================================================

# 1. Define the data source ----------------------------------

series_id <- "DCOILBRENTEU"

download_start <- as.Date("2015-01-01")

analysis_end <- as.Date("2026-02-28")

later_period_start <- as.Date("2026-03-01")

download_url <- paste0(
  "https://fred.stlouisfed.org/graph/fredgraph.csv",
  "?id=", series_id,
  "&cosd=", format(download_start, "%Y-%m-%d")
)

# 2. Define output paths -------------------------------------

raw_file <- file.path(
  "data",
  "raw",
  "DCOILBRENTEU_2015-01-01_to_latest.csv"
)

metadata_file <- file.path(
  "data",
  "raw",
  "DCOILBRENTEU_download_metadata.txt"
)

# 3. Protect existing files ----------------------------------

if (file.exists(raw_file)) {
  stop("Raw data file already exists. Nothing has been overwritten.")
}

if (file.exists(metadata_file)) {
  stop("Metadata file already exists. Nothing has been overwritten.")
}

# 4. Download original FRED data -----------------------------

cat("Downloading Brent crude oil data from FRED...\n")

download_status <- download.file(
  url = download_url,
  destfile = raw_file,
  mode = "wb"
)

if (download_status != 0) {
  stop("Download failed. Please check your internet connection.")
}

# 5. Read and validate downloaded data -----------------------

brent_raw <- read.csv(
  raw_file,
  stringsAsFactors = FALSE,
  na.strings = c(".", "")
)

expected_columns <- c(
  "observation_date",
  series_id
)

if (!all(expected_columns %in% names(brent_raw))) {
  stop("Unexpected data structure. Please inspect the downloaded CSV.")
}

brent_raw$observation_date <- as.Date(
  brent_raw$observation_date
)

brent_raw[[series_id]] <- as.numeric(
  brent_raw[[series_id]]
)

if (anyNA(brent_raw$observation_date)) {
  stop("Some observation dates could not be interpreted.")
}

if (anyDuplicated(brent_raw$observation_date)) {
  stop("Duplicate dates detected.")
}

if (any(brent_raw$observation_date < download_start)) {
  stop("Data contains observations before the requested start date.")
}

if (!any(is.finite(brent_raw[[series_id]]))) {
  stop("No valid price observations were found.")
}

# 6. Generate download metadata ------------------------------

download_time <- format(
  Sys.time(),
  "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

metadata <- c(
  "BRENT PRICE ANALYSIS - DATA ACQUISITION",
  "=======================================",
  paste("Series ID:", series_id),
  "Series: Crude Oil Prices: Brent - Europe",
  "Source: Federal Reserve Bank of St. Louis (FRED)",
  "Original source agency: U.S. Energy Information Administration",
  "Frequency: Daily",
  "Units: US dollars per barrel",
  paste("Download date (UTC):", download_time),
  paste("Requested start:", download_start),
  paste("First observation:", min(brent_raw$observation_date)),
  paste("Last observation:", max(brent_raw$observation_date)),
  paste("Total rows:", nrow(brent_raw)),
  paste("Valid prices:", sum(is.finite(brent_raw[[series_id]]))),
  paste("Missing prices:", sum(!is.finite(brent_raw[[series_id]]))),
  paste("Main analysis period ends:", analysis_end),
  paste("Reserved later period starts:", later_period_start),
  paste("MD5 checksum:", unname(tools::md5sum(raw_file))),
  "",
  "The raw CSV is preserved without trimming.",
  "Missing values have not been imputed.",
  "The main analysis sample ends on 2026-02-28."
)

writeLines(metadata, metadata_file)

# 7. Display acquisition summary -----------------------------

cat("\n")
cat("============================================\n")
cat("DATA ACQUISITION COMPLETED SUCCESSFULLY\n")
cat("============================================\n")

cat("Series:", series_id, "\n")

cat(
  "First observation:",
  as.character(min(brent_raw$observation_date)),
  "\n"
)

cat(
  "Last observation:",
  as.character(max(brent_raw$observation_date)),
  "\n"
)

cat("Total observations:", nrow(brent_raw), "\n")

cat(
  "Valid prices:",
  sum(is.finite(brent_raw[[series_id]])),
  "\n"
)

cat(
  "Missing prices:",
  sum(!is.finite(brent_raw[[series_id]])),
  "\n"
)

cat("Raw data saved in:", raw_file, "\n")

cat("Metadata saved in:", metadata_file, "\n")

cat("============================================\n")