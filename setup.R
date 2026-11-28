#===============================================================================
# 1. PACKAGES
#===============================================================================

# Install only the packages that are missing (so the script does not
# re-install everything every time it is run)
required_packages <- c("dplyr", "tidyr", "lubridate", "ggplot2", "plotly",
                       "viridis", "scales", "forcats")

missing_packages <- required_packages[!(required_packages %in%
                                          rownames(installed.packages()))]
if (length(missing_packages) > 0) {
  install.packages(missing_packages)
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

# Folder that contains the csv files.
# Change this ONE line if the files are moved to another folder.
data_folder <- "D:/7aajtak_ya_m7ammad/year 2/SIM1/PFDA/Assignment"

# If that folder does not exist on this computer, use the current working
# directory instead (Session > Set Working Directory in RStudio)
if (!dir.exists(data_folder)) {
  data_folder <- getwd()
}

raw_file     <- file.path(data_folder, "hacking_data_not_cleaned.csv")
cleaned_file <- file.path(data_folder, "hacking_data_cleaned.csv")

# Validation: stop with a clear message if the raw dataset cannot be found
if (!file.exists(raw_file)) {
  stop("Cannot find 'hacking_data_not_cleaned.csv' in: ", data_folder,
       "\nPlease set 'data_folder' to the folder that contains the dataset.")
}

# Step 1: Load dataset to start cleaning it
data <- read.csv(raw_file, stringsAsFactors = FALSE)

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
data <- data %>% filter(if_any(everything(), ~ !is.na(.)))
data <- data[, colSums(is.na(data)) < nrow(data)]

# Standardize the date column: remove extra spaces, then convert dd/mm/yyyy
data$Date <- trimws(data$Date)
data$Date <- dmy(data$Date)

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
data$Ransom[data$Ransom < 0]     <- NA
data$DownTime[data$DownTime < 0] <- NA
data$Loss[data$Loss < 0]         <- NA

# Standardize categorical data by trimming spaces and converting to lowercase
data <- data %>% mutate(
  Notify    = trimws(Notify),
  Country   = tolower(trimws(gsub('"', "", Country))),
  OS        = tolower(trimws(OS)),
  WebServer = tolower(trimws(WebServer)),
  Encoding  = tolower(trimws(Encoding)),
  Lang      = tolower(trimws(Lang))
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

write.csv(data, cleaned_file, row.names = FALSE)

#_______________________________________________________________________________
# End of file 1