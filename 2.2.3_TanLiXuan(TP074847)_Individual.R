# STEP 1: SET WORKING DIRECTORY
setwd("W:/TLX/APU/SEM 1/PFDA/Assignment")
getwd()

# STEP 2: LOAD REQUIRED LIBRARIES
library(dplyr)
library(ggplot2)
library(lubridate)
library(stringr)

# STEP 3: LOAD CLEANED DATASET FROM CSV
data_raw <- read.csv(
  "Dataset/HackingData_Cleaned.csv",
  stringsAsFactors = FALSE,
  na.strings = c("NA", "NULL", "")
)
cat("\n=== DATASET LOADED SUCCESSFULLY ===\n")
cat("File: Dataset/HackingData_Cleaned.csv\n")
cat("Total Rows:", nrow(data_raw), "\n")
cat("Total Columns:", ncol(data_raw), "\n")

# STEP 3.5: CONVERT NUMERIC COLUMNS TO NUMERIC TYPE
cat("\n=== CONVERTING NUMERIC COLUMNS ===\n")
numeric_cols_to_convert <- c("Ransom", "DownTime", "Loss")
for (col in numeric_cols_to_convert) {
  non_numeric_before <- sum(is.na(suppressWarnings(as.numeric(data_raw[[col]]))) & !is.na(data_raw[[col]]))
  data_raw[[col]] <- suppressWarnings(as.numeric(data_raw[[col]]))
  na_count_after <- sum(is.na(data_raw[[col]]))
  cat("✓", col, "converted to numeric\n")
  if (non_numeric_before > 0) {
    cat("  Note: ", non_numeric_before, " non-numeric values converted to NA\n")
  }
  if (na_count_after > 0) {
    cat("  Total NA values:", na_count_after, "\n")
  }
}

# STEP 4: CONVERT DATE COLUMN TO DATE TYPE
data_raw$Date <- dmy(data_raw$Date)
cat("\n=== DATE CONVERSION ===\n")
cat("Date range: ", format(min(data_raw$Date, na.rm = TRUE), "%Y-%m-%d"),
    " to ", format(max(data_raw$Date, na.rm = TRUE), "%Y-%m-%d"), "\n")

# STEP 5: HANDLE MISSING VALUES
cat("\n=== MISSING VALUES HANDLING ===\n")
critical_columns <- c("Date", "Country", "DownTime", "Loss", "Ransom")
cat("\nMissing Values in Critical Columns BEFORE handling:\n")
missing_counts <- colSums(is.na(data_raw[, critical_columns]))
print(missing_counts)
numeric_cols_to_handle <- c("Ransom", "DownTime", "Loss")
for (col in numeric_cols_to_handle) {
  if (sum(is.na(data_raw[[col]])) > 0) {
    median_val <- median(data_raw[[col]], na.rm = TRUE)
    data_raw[[col]][is.na(data_raw[[col]])] <- median_val
    cat("✓", col, "- Replaced", sum(is.na(data_raw[[col]])),
        "missing values with median:", median_val, "\n")
  }
}
categorical_cols_to_handle <- c("Country", "WebServer", "Encoding", "Notify")
for (col in categorical_cols_to_handle) {
  if (sum(is.na(data_raw[[col]])) > 0) {
    mode_val <- names(which.max(table(data_raw[[col]], useNA = "no")))
    data_raw[[col]][is.na(data_raw[[col]])] <- mode_val
    cat("✓", col, "- Replaced missing values with mode:", mode_val, "\n")
  }
}

# STEP 6: VALIDATE DATA TYPES
cat("\n=== DATA TYPE VALIDATION ===\n")
if (inherits(data_raw$Date, "Date")) {
  cat("✓ Date column is Date type\n")
} else {
  cat("✗ WARNING: Date column is", class(data_raw$Date), "\n")
}
numeric_cols <- c("Ransom", "DownTime", "Loss")
for (col in numeric_cols) {
  if (is.numeric(data_raw[[col]])) {
    cat("✓", col, "column is numeric\n")
  } else {
    cat("✗ WARNING:", col, "column is", class(data_raw[[col]]), "\n")
  }
}
categorical_cols <- c("Country", "WebServer", "Encoding", "Notify", "URL")
for (col in categorical_cols) {
  if (is.character(data_raw[[col]])) {
    cat("✓", col, "column is character\n")
  } else {
    cat("✗ WARNING:", col, "column is", class(data_raw[[col]]), "\n")
  }
}

# STEP 7: CHECK FOR INVALID VALUES (NEGATIVE/ZERO)
cat("\n=== INVALID VALUES CHECK ===\n")
positive_value_cols <- c("Ransom", "DownTime", "Loss")
for (col in positive_value_cols) {
  negative_count <- sum(data_raw[[col]] < 0, na.rm = TRUE)
  zero_count <- sum(data_raw[[col]] == 0, na.rm = TRUE)
  cat("\n", col, "column:\n")
  if (negative_count > 0) {
    cat("  ⚠ Found", negative_count, "negative values - Converting to absolute values\n")
    data_raw[[col]] <- abs(data_raw[[col]])
  } else {
    cat("  ✓ No negative values found\n")
  }
  if (zero_count > 0) {
    cat("  ⚠ Found", zero_count, "zero values - Replacing with median\n")
    median_val <- median(data_raw[[col]][data_raw[[col]] > 0], na.rm = TRUE)
    data_raw[[col]][data_raw[[col]] == 0] <- median_val
  } else {
    cat("  ✓ No zero values found\n")
  }
}

# STEP 8: RESOLVE INCONSISTENT CATEGORICAL VALUES
cat("\n=== CATEGORICAL VALUES STANDARDIZATION ===\n")
categorical_cols <- c("Country", "WebServer", "Encoding", "Notify")
for (col in categorical_cols) {
  data_raw[[col]] <- iconv(data_raw[[col]], from = "", to = "UTF-8", sub = "")
  data_raw[[col]] <- str_trim(data_raw[[col]])
  data_raw[[col]] <- gsub("\\s+", " ", data_raw[[col]])
  cat("✓", col, "- Standardized (trimmed whitespace, normalized spacing)\n")
}
cat("\nStandardized categorical values:\n")
for (col in categorical_cols) {
  n_unique <- length(unique(data_raw[[col]]))
  cat("  ", col, ":", n_unique, "unique values\n")
}

# STEP 9: IDENTIFY AND TREAT OUTLIERS
cat("\n=== OUTLIER DETECTION AND TREATMENT ===\n")
numeric_cols <- c("Ransom", "DownTime", "Loss")
for (col in numeric_cols) {
  Q1 <- quantile(data_raw[[col]], 0.25, na.rm = TRUE)
  Q3 <- quantile(data_raw[[col]], 0.75, na.rm = TRUE)
  IQR_val <- Q3 - Q1
  lower_bound <- Q1 - 1.5 * IQR_val
  upper_bound <- Q3 + 1.5 * IQR_val
  outliers <- data_raw[[col]] < lower_bound | data_raw[[col]] > upper_bound
  outlier_count <- sum(outliers, na.rm = TRUE)
  cat("\n", col, " column:\n")
  cat("  Q1:", round(Q1, 2), ", Q3:", round(Q3, 2), ", IQR:", round(IQR_val, 2), "\n")
  cat("  Bounds: [", round(lower_bound, 2), ",", round(upper_bound, 2), "]\n")
  cat("  Outliers found:", outlier_count, "\n")
  if (outlier_count > 0) {
    cat("  Action: Capping outliers at bounds\n")
    data_raw[[col]][data_raw[[col]] < lower_bound] <- lower_bound
    data_raw[[col]][data_raw[[col]] > upper_bound] <- upper_bound
    cat("  ✓ Outliers capped successfully\n")
  } else {
    cat("  ✓ No outliers detected\n")
  }
}

# STEP 10: NORMALIZE/SCALE NUMERIC DATA USING DPLYR
cat("\n=== DATA NORMALIZATION (MIN-MAX SCALING) ===\n")
normalize_minmax <- function(x) {
  min_val <- min(x, na.rm = TRUE)
  max_val <- max(x, na.rm = TRUE)
  if (max_val - min_val > 0) {
    return((x - min_val) / (max_val - min_val))
  } else {
    return(x)
  }
}
standardize_zscore <- function(x) {
  mean_val <- mean(x, na.rm = TRUE)
  sd_val <- sd(x, na.rm = TRUE)
  if (sd_val > 0) {
    return((x - mean_val) / sd_val)
  } else {
    return(x)
  }
}
data_raw <- data_raw %>%
  mutate(
    Ransom_normalized = normalize_minmax(Ransom),
    DownTime_normalized = normalize_minmax(DownTime),
    Loss_normalized = normalize_minmax(Loss),
    Ransom_zscore = standardize_zscore(Ransom),
    DownTime_zscore = standardize_zscore(DownTime),
    Loss_zscore = standardize_zscore(Loss)
  )

# STEP 11: DISPLAY DATASET STRUCTURE
cat("\n=== DATASET STRUCTURE (AFTER CLEANING) ===\n")
str(data_raw)

# STEP 12: SUMMARY STATISTICS (AFTER CLEANING)
cat("\n=== SUMMARY STATISTICS (AFTER CLEANING) ===\n")
summary(data_raw)

# STEP 13: CHECK FOR DUPLICATES
cat("\n=== DUPLICATE CHECK ===\n")
total_duplicates <- sum(duplicated(data_raw))
cat("Complete duplicate rows:", total_duplicates, "\n")
key_based_duplicates <- sum(duplicated(data_raw[, c("Date", "Notify", "URL", "Country")]))
cat("Key-based duplicate incidents (Date, Notify, URL, Country):", key_based_duplicates, "\n")
if (total_duplicates == 0 && key_based_duplicates == 0) {
  cat("✓ No duplicates found - data is clean\n")
}

# STEP 14: EXPORT CLEANED AND PROCESSED DATA TO CSV
cat("\n\n=== DATA EXPORT ===\n")
output_file <- "Dataset/HackingData_Cleaned_Processed.csv"
write.csv(
  x = data_raw,
  file = output_file,
  row.names = FALSE,
  na = "NA"
)
cat("✓ Cleaned and processed data exported successfully\n")
cat("  File:", output_file, "\n")
cat("  Records:", nrow(data_raw), "\n")
cat("  Columns:", ncol(data_raw), "\n")
