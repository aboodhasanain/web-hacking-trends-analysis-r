#===============================================================================
# 1. PACKAGES
#===============================================================================

# Install only the packages that are missing (so the script does not
# re-install everything every time it is run).
# A CRAN mirror is set so install.packages() also works outside RStudio.
required_packages <- c("dplyr", "tidyr", "lubridate", "ggplot2", "plotly",
                       "viridis", "scales", "forcats")

missing_packages <- required_packages[!(required_packages %in%
                                          rownames(installed.packages()))]
if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

# Load required libraries
library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)
library(plotly)
library(viridis)
library(scales)
library(forcats)


#===============================================================================
# 2. LOAD THE DATASET
#===============================================================================

# Find the folder this script is saved in, so the csv files are found no
# matter what the working directory is (works with Rscript, source(),
# the RStudio "Source" button and running lines one by one in RStudio).
get_script_folder <- function() {
  # Run with: Rscript setup.R
  file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(file_arg) > 0) {
    return(dirname(normalizePath(sub("^--file=", "", file_arg[1]),
                                 winslash = "/", mustWork = FALSE)))
  }
  # Run with: source("setup.R") or the RStudio "Source" button
  for (frame in rev(sys.frames())) {
    if (!is.null(frame$ofile)) {
      return(dirname(normalizePath(frame$ofile, winslash = "/",
                                   mustWork = FALSE)))
    }
  }
  # Run line by line inside RStudio
  if (requireNamespace("rstudioapi", quietly = TRUE) &&
      rstudioapi::isAvailable()) {
    path <- tryCatch(rstudioapi::getSourceEditorContext()$path,
                     error = function(e) "")
    if (nzchar(path)) {
      return(dirname(normalizePath(path, winslash = "/", mustWork = FALSE)))
    }
  }
  NULL
}

# Places to look for the dataset, in order. The first folder that contains
# the raw csv file is used.
candidate_folders <- unique(c(get_script_folder(),
                              getwd(),
                              "D:/7aajtak_ya_m7ammad/year 2/SIM1/PFDA/Assignment"))

# The raw file may be called "hacking_data_not_cleaned.csv" or have a number
# added by a download, e.g. "hacking_data_not_cleaned 2.csv"
find_raw_file <- function(folder) {
  if (!dir.exists(folder)) return(character(0))
  files <- list.files(folder, pattern = "^hacking_data_not_cleaned.*\\.csv$",
                      full.names = TRUE)
  exact <- files[basename(files) == "hacking_data_not_cleaned.csv"]
  if (length(exact) > 0) exact else sort(files)
}

raw_file <- character(0)
for (folder in candidate_folders) {
  raw_file <- find_raw_file(folder)
  if (length(raw_file) > 0) {
    data_folder <- folder
    raw_file    <- raw_file[1]
    break
  }
}

# Validation: stop with a clear message if the raw dataset cannot be found
if (length(raw_file) == 0) {
  stop("Cannot find the raw dataset 'hacking_data_not_cleaned.csv'.\n",
       "Looked in:\n  ", paste(candidate_folders, collapse = "\n  "),
       "\nPut the csv file in the same folder as setup.R.")
}

cleaned_file <- file.path(data_folder, "hacking_data_cleaned.csv")
cat("Using raw dataset:", raw_file, "\n")

# Step 1: Load dataset to start cleaning it
data <- read.csv(raw_file, stringsAsFactors = FALSE, encoding = "UTF-8")

# Some text values (e.g. hacker names in the Notify column) contain broken
# characters. Remove those broken characters so text functions such as
# trimws() and tolower() do not stop with an "invalid multibyte string" error.
data[] <- lapply(data, function(col) {
  if (is.character(col)) iconv(col, from = "UTF-8", to = "UTF-8", sub = "")
  else col
})

# Validation: make sure all the columns the analysis needs are present
required_columns <- c("Date", "Notify", "URL", "IP", "Country", "OS",
                      "WebServer", "Encoding", "Lang", "Ransom",
                      "DownTime", "Loss")
missing_columns <- setdiff(required_columns, colnames(data))
if (length(missing_columns) > 0) {
  stop("The dataset is missing these columns: ",
       paste(missing_columns, collapse = ", "))
}

cat("Rows before cleaning:", nrow(data), "\n")


#===============================================================================
# 3. DATA CLEANING
#===============================================================================

# Remove completely empty rows and completely empty columns
# (the required columns are always kept)
data <- data %>% filter(if_any(everything(), ~ !is.na(.)))
keep_columns <- colSums(is.na(data)) < nrow(data) |
  colnames(data) %in% required_columns
data <- data[, keep_columns, drop = FALSE]

# Standardize the date column: remove extra spaces, then convert dd/mm/yyyy
data$Date <- trimws(as.character(data$Date))
data$Date <- dmy(data$Date, quiet = TRUE)

# Remove rows whose date could not be read (invalid dates)
data <- data %>% filter(!is.na(Date))

# Ensure numeric columns are correctly formatted.
# Any non-numeric text (e.g. "unknown") becomes NA.
# NOTE: missing values are kept as NA (not 0) so that averages and totals are
# not pulled down by fake zeros. All analyses use na.rm = TRUE.
to_number <- function(x) {
  suppressWarnings(as.numeric(gsub("[^0-9.]", "", as.character(x))))
}
data$Ransom   <- to_number(data$Ransom)
data$DownTime <- to_number(data$DownTime)
data$Loss     <- to_number(data$Loss)

# Validation: negative values are not possible for these columns
data$Ransom[!is.na(data$Ransom) & data$Ransom < 0]       <- NA
data$DownTime[!is.na(data$DownTime) & data$DownTime < 0] <- NA
data$Loss[!is.na(data$Loss) & data$Loss < 0]             <- NA

# Standardize categorical data by trimming spaces and converting to lowercase
data <- data %>% mutate(
  Notify    = trimws(as.character(Notify)),
  IP        = trimws(as.character(IP)),
  Country   = tolower(trimws(gsub('"', "", as.character(Country)))),
  OS        = tolower(trimws(as.character(OS))),
  WebServer = tolower(trimws(as.character(WebServer))),
  Encoding  = tolower(trimws(as.character(Encoding))),
  Lang      = tolower(trimws(as.character(Lang)))
)

# Fill empty IP values with '0.0.0.0'
data$IP[is.na(data$IP) | data$IP == ""] <- "0.0.0.0"

# Standardize country names by converting "unknown" to "undetectable"
data$Country[is.na(data$Country) |
               data$Country %in% c("unknown", "null", "")] <- "undetectable"

# Fix country names that are cut off or spelled in different ways
data <- data %>% mutate(Country = recode(Country,
  "united state"   = "united states",
  "united kingd"   = "united kingdom",
  "russian fede"   = "russian federation",
  "czech republ"   = "czech republic",
  "newzealand"     = "new zealand",
  "vietnam"        = "viet nam",
  "korea"          = "south korea",
  "costarica"      = "costa rica",
  "saudiarabia"    = "saudi arabia",
  "elsalvador"     = "el salvador",
  "americansamoa"  = "american samoa"
))

# Values that are regions, not countries, cannot be used as a country
data$Country[data$Country %in% c("europe", "european union", "westeuro",
                                 "easteuro", "southamerica", "asia")] <- "undetectable"

# Update web server column with missing values
data$WebServer[is.na(data$WebServer) |
                 data$WebServer %in% c("unknown", "null", "")] <- "unknown web"

# Update language column with missing values
data$Lang[is.na(data$Lang) | data$Lang %in% c("null", "")] <- "null lang"

# Update encoding column with missing values
data$Encoding[is.na(data$Encoding) | data$Encoding == ""] <- "null"

# Update OS column with missing values
# "netbsdopenbsd" is not a single real OS, so it is treated as unknown too
data$OS[is.na(data$OS) |
          data$OS %in% c("unknown", "", "netbsdopenbsd")] <- "unknown OS"

# Remove rows with an unknown OS so they are not counted with the real OS
data <- data %>% filter(OS != "unknown OS")

# Remove duplicate rows (done AFTER standardizing, so rows that only differed
# by spaces or upper/lower case are also caught)
data <- data %>% distinct()

cat("Rows after cleaning:", nrow(data), "\n")


#===============================================================================
# 4. SAVE THE CLEANED DATASET
#===============================================================================

write.csv(data, cleaned_file, row.names = FALSE, fileEncoding = "UTF-8")
cat("Cleaned dataset saved to:", cleaned_file, "\n")

#_______________________________________________________________________________
# End of file 1
