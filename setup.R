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