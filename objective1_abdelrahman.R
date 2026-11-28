#===============================================================================
# LOAD PACKAGES
#===============================================================================

# Install only the packages that are missing, so this file also runs on its own
required_packages <- c("dplyr", "lubridate", "ggplot2", "plotly",
                       "viridis", "scales")
missing_packages <- required_packages[!(required_packages %in%
                                          rownames(installed.packages()))]
if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

library(dplyr)
library(lubridate)
library(ggplot2)
library(plotly)
library(viridis)
library(scales)


#===============================================================================
# OPEN THE CLEANED DATASET
#===============================================================================

# Find the folder this script is saved in, so the csv files are found no
# matter what the working directory is (works with Rscript, source(),
# the RStudio "Source" button and running lines one by one in RStudio).
get_script_folder <- function() {
  # Run with: Rscript objective1_abdelrahman.R
  file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(file_arg) > 0) {
    return(dirname(normalizePath(sub("^--file=", "", file_arg[1]),
                                 winslash = "/", mustWork = FALSE)))
  }
  # Run with: source("objective1_abdelrahman.R") or the RStudio "Source" button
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

# Places to look for setup.R / the dataset, in order (same as in setup.R)
candidate_folders <- unique(c(get_script_folder(),
                              getwd(),
                              "D:/7aajtak_ya_m7ammad/year 2/SIM1/PFDA/Assignment"))

has_project_files <- function(folder) {
  dir.exists(folder) &&
    (file.exists(file.path(folder, "setup.R")) ||
       file.exists(file.path(folder, "hacking_data_cleaned.csv")))
}
project_folders <- Filter(has_project_files, candidate_folders)

# Validation: stop with a clear message if the project folder is not found
if (length(project_folders) == 0) {
  stop("Cannot find setup.R or 'hacking_data_cleaned.csv'.\n",
       "Looked in:\n  ", paste(candidate_folders, collapse = "\n  "),
       "\nKeep this file in the same folder as setup.R and the dataset.")
}
project_folder <- project_folders[[1]]

setup_file   <- file.path(project_folder, "setup.R")
cleaned_file <- file.path(project_folder, "hacking_data_cleaned.csv")

# If the cleaned dataset does not exist yet (or setup.R was changed after it
# was made), run setup.R first to create it automatically.
needs_cleaning <- !file.exists(cleaned_file) ||
  (file.exists(setup_file) && file.mtime(setup_file) > file.mtime(cleaned_file))

if (needs_cleaning) {
  if (!file.exists(setup_file)) {
    stop("Cannot find 'hacking_data_cleaned.csv' or setup.R in: ",
         project_folder)
  }
  cat("Cleaned dataset not found or out of date - running setup.R first...\n")
  source(setup_file)
}

# Validation: setup.R must have created the cleaned dataset
if (!file.exists(cleaned_file)) {
  stop("setup.R did not create 'hacking_data_cleaned.csv' in: ",
       project_folder)
}

# Read the data after the cleaning process
data <- read.csv(cleaned_file, stringsAsFactors = FALSE, encoding = "UTF-8")

# Validation: make sure the columns used below exist
required_columns <- c("Country", "IP", "OS", "DownTime", "Loss", "Ransom")
missing_columns <- setdiff(required_columns, colnames(data))
if (length(missing_columns) > 0) {
  stop("The cleaned dataset is missing these columns: ",
       paste(missing_columns, collapse = ", "),
       "\nDelete 'hacking_data_cleaned.csv' and run this file again.")
}

# Fix Date format (read.csv reads dates as text)
data$Date <- as.Date(data$Date, format = "%Y-%m-%d")

# Make sure text and number columns have the right type
data$Country  <- as.character(data$Country)
data$IP       <- as.character(data$IP)
data$OS       <- as.character(data$OS)
data$DownTime <- suppressWarnings(as.numeric(data$DownTime))
data$Loss     <- suppressWarnings(as.numeric(data$Loss))
data$Ransom   <- suppressWarnings(as.numeric(data$Ransom))
data$Country[is.na(data$Country)] <- "undetectable"
data$IP[is.na(data$IP)]           <- "0.0.0.0"

cat("Rows loaded for Objective 1:", nrow(data), "\n")

# Helper: only draw a chart when there is data for it, so an empty result
# shows a message instead of stopping the script
show_plot <- function(p, plot_data, chart_name) {
  if (nrow(plot_data) == 0) {
    message("No data available for: ", chart_name, " (chart skipped)")
  } else {
    print(p)
  }
}


#===============================================================================
# ANALYSIS
#===============================================================================

#Objective 1

#AbdelRahman Ashraf
#(The relationship between the geographical location of the server and the
# frequency and severity of hacking incidents)


# Analysis.1 - (Top 10 Countries by Frequency of Hacking Incidents):
# Filter out 'undetectable' and calculate the top 10 countries by frequency
top_countries <- data %>%

  # Extra feature 1
  # Removes "undetectable" values to guarantee precise country-level information.
  filter(Country != "undetectable") %>%

  count(Country, sort = TRUE) %>%
  slice_max(n, n = 10, with_ties = FALSE)

# Plot the bar chart
p <- ggplot(top_countries, aes(x = reorder(Country, -n), y = n)) +
  geom_bar(stat = "identity", fill = viridis::viridis(max(1, nrow(top_countries)))[seq_len(nrow(top_countries))]) +

  # Extra feature 2
  # Add the exact number of each bar above it.
  geom_text(aes(label = n), vjust = -0.5, size = 3) +
  theme_minimal() +
  labs(
    title = "Top 10 Countries by Frequency of Hacking Incidents",
    x = "Country",
    y = "Number of Incidents"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
    axis.text.y = element_text(size = 10),
    plot.title = element_text(hjust = 0.5, size = 14)
  )
show_plot(p, top_countries, "Analysis 1")

#_______________________________________________________________________________

# Analysis.2 - (Average Downtime for Servers by Country):
# Calculate the top 10 countries by average downtime
# (only countries with at least 30 incidents, so one single incident cannot
#  put a country at the top)
avg_downtime <- data %>%
  filter(Country != "undetectable", !is.na(DownTime)) %>%
  group_by(Country) %>%
  summarise(AverageDowntime = mean(DownTime),
            Incidents = n()) %>%
  filter(Incidents >= 30) %>%
  slice_max(AverageDowntime, n = 10, with_ties = FALSE)

# Plot the bar chart
p <- ggplot(avg_downtime, aes(x = reorder(Country, -AverageDowntime),
                              y = AverageDowntime)) +
  geom_bar(stat = "identity",
           fill = viridis::viridis(max(1, nrow(avg_downtime)), option = "magma")[seq_len(nrow(avg_downtime))]) +
  geom_text(aes(label = round(AverageDowntime, 1)), vjust = -0.5, size = 3) +
  theme_minimal() +
  labs(
    title = "Top 10 Countries by Average Server Downtime",
    x = "Country",
    y = "Average Downtime (Days)"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
    axis.text.y = element_text(size = 10),
    plot.title = element_text(hjust = 0.5, size = 14)
  )
show_plot(p, avg_downtime, "Analysis 2")

#_______________________________________________________________________________

# Analysis.3 - (Average Financial Loss by Country):
# Calculate the top 10 countries by average financial loss
avg_loss <- data %>%
  filter(Country != "undetectable", !is.na(Loss)) %>%
  group_by(Country) %>%
  summarise(AverageLoss = mean(Loss),
            Incidents = n()) %>%
  filter(Incidents >= 30) %>%
  slice_max(AverageLoss, n = 10, with_ties = FALSE)

# Plot the bar chart
p <- ggplot(avg_loss, aes(x = reorder(Country, -AverageLoss), y = AverageLoss)) +
  geom_bar(stat = "identity",
           fill = viridis::viridis(max(1, nrow(avg_loss)), option = "plasma")[seq_len(nrow(avg_loss))]) +
  geom_text(aes(label = round(AverageLoss, 1)), vjust = -0.5, size = 3) +
  theme_minimal() +
  labs(
    title = "Top 10 Countries by Average Financial Loss",
    x = "Country",
    y = "Average Loss ($)"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
    axis.text.y = element_text(size = 10),
    plot.title = element_text(hjust = 0.5, size = 14)
  )
show_plot(p, avg_loss, "Analysis 3")

#_______________________________________________________________________________

# Analysis.4 - (Countries Associated with Higher Ransom Demands):
# Calculate the top 10 countries by average ransom demands
avg_ransom <- data %>%
  filter(Country != "undetectable", !is.na(Ransom)) %>%
  group_by(Country) %>%
  summarise(AverageRansom = mean(Ransom),
            Incidents = n()) %>%
  filter(Incidents >= 30) %>%
  slice_max(AverageRansom, n = 10, with_ties = FALSE)

# Plot the bar chart
p <- ggplot(avg_ransom, aes(x = reorder(Country, -AverageRansom),
                            y = AverageRansom)) +
  geom_bar(stat = "identity",
           fill = viridis::viridis(max(1, nrow(avg_ransom)), option = "cividis")[seq_len(nrow(avg_ransom))]) +
  geom_text(aes(label = round(AverageRansom, 1)), vjust = -0.5, size = 3) +
  theme_minimal() +
  labs(
    title = "Top 10 Countries by Average Ransom Demands",
    x = "Country",
    y = "Average Ransom ($)"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
    axis.text.y = element_text(size = 10),
    plot.title = element_text(hjust = 0.5, size = 14)
  )
show_plot(p, avg_ransom, "Analysis 4")

#_______________________________________________________________________________

# Analysis.5 (Top 10 Countries by Average Incidents Per IP Address):
# Count the frequency of IP addresses by country
ip_analysis <- data %>%
  filter(Country != "undetectable", IP != "0.0.0.0") %>% # Exclude undetectable and placeholder IPs
  group_by(Country, IP) %>%
  summarise(IncidentCount = n(), .groups = "drop") %>%
  group_by(Country) %>%
  summarise(AverageIncidentsPerIP = mean(IncidentCount)) %>%
  arrange(desc(AverageIncidentsPerIP))

# Filter to top 10 countries
top_10 <- ip_analysis %>%
  slice_max(AverageIncidentsPerIP, n = 10, with_ties = FALSE)

# Plot with top 10 countries
p <- ggplot(top_10, aes(x = reorder(Country, -AverageIncidentsPerIP),
                        y = AverageIncidentsPerIP)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  geom_text(aes(label = round(AverageIncidentsPerIP, 1)), vjust = -0.5, size = 3) +
  theme_minimal() +
  labs(
    title = "Top 10 Countries by Average Incidents Per IP Address",
    x = "Country",
    y = "Average Incidents Per IP"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
    axis.text.y = element_text(size = 10),
    plot.title = element_text(hjust = 0.5, size = 14)
  )
show_plot(p, top_10, "Analysis 5")

#_______________________________________________________________________________

# Analysis.6 (Severity of Hacking Incidents by Top 8 Countries)
# (similar to Analysis 3, but a boxplot is used instead of a bar chart)

# Use the cleaned dataset loaded above
cleaned_data <- data

# Filter out "undetectable" and calculate the top 8 countries by frequency
top_8_countries <- cleaned_data %>%
  filter(Country != "undetectable") %>%
  count(Country, sort = TRUE) %>%
  slice_max(n, n = 8, with_ties = FALSE) %>%
  pull(Country)

# Filter data to include only the top 8 countries
filtered_data <- cleaned_data %>%
  filter(Country %in% top_8_countries, !is.na(Loss))

# Create the box plot for the top 8 countries
p <- ggplot(filtered_data, aes(x = Country, y = Loss)) +
  geom_boxplot(aes(fill = Country)) +
  labs(
    title = "Severity of Hacking Incidents by Top 8 Countries",
    x = "Country",
    y = "Loss ($)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")
show_plot(p, filtered_data, "Analysis 6")

#_______________________________________________________________________________

# Analysis.7 (Average Time to Recovery by Geographical Region):

# Helper: assign each country (as it is written in the dataset) to a continent
add_continent <- function(df) {
  df %>% mutate(Continent = case_when(
    Country %in% c("united states", "canada", "mexico", "panama", "honduras",
                   "nicaragua", "el salvador", "costa rica", "guatemala",
                   "haiti", "virgin islands", "puerto rico",
                   "dominican republic", "jamaica", "cuba") ~ "North America",
    Country %in% c("brazil", "chile", "argentina", "peru", "colombia",
                   "bolivia", "ecuador", "venezuela", "uruguay",
                   "paraguay") ~ "South America",
    Country %in% c("germany", "spain", "united kingdom", "france", "italy",
                   "netherlands", "denmark", "russian federation", "poland",
                   "norway", "hungary", "switzerland", "greece", "ukraine",
                   "slovenia", "ireland", "sweden", "romania", "slovakia",
                   "austria", "belgium", "czech republic", "portugal",
                   "lithuania", "bulgaria", "croatia", "estonia", "serbia",
                   "finland", "macedonia", "belarus", "luxembourg", "iceland",
                   "albania", "latvia", "cyprus", "bosnia and herzegovina",
                   "montenegro", "moldova", "malta") ~ "Europe",
    Country %in% c("china", "indonesia", "turkey", "thailand", "taiwan",
                   "japan", "south korea", "hong kong", "israel", "india",
                   "singapore", "malaysia", "viet nam", "iran", "philippines",
                   "pakistan", "bangladesh", "kazakhstan", "sri lanka",
                   "saudi arabia", "nepal", "lao people's democratic republic",
                   "jordan", "georgia", "syrian arab republic", "armenia",
                   "bhutan", "united arab emirates", "kuwait", "qatar",
                   "lebanon", "iraq", "oman", "bahrain") ~ "Asia",
    Country %in% c("south africa", "morocco", "egypt", "tunisia", "kenya",
                   "senegal", "nigeria", "algeria", "ghana",
                   "tanzania") ~ "Africa",
    Country %in% c("australia", "new zealand", "american samoa", "niue",
                   "fiji") ~ "Oceania",
    TRUE ~ "Other"
  ))
}

# Ensure 'undetectable' is excluded and prepare continent data
continent_data <- cleaned_data %>%
  filter(Country != "undetectable") %>%
  add_continent()

# Aggregate data: calculate average downtime by continent
continent_downtime <- continent_data %>%

  # Extra feature 4.1
  # Calculates the average downtime for each continent
  filter(Continent != "Other", !is.na(DownTime)) %>%
  group_by(Continent) %>%
  summarise(AverageDowntime = mean(DownTime))

# Extra feature 4.2
# Creates the heatmap
p <- ggplot(continent_downtime, aes(x = Continent, y = "", fill = AverageDowntime)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(AverageDowntime, 2)), color = "white") +
  scale_fill_gradient(low = "lightblue", high = "darkred",
                      name = "Avg Downtime (Days)") +
  labs(
    title = "Average Time to Recovery by Geographical Region",
    x = "Continent",
    y = NULL
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_blank(), # Remove y-axis text (to avoid crowding)
    axis.ticks.y = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
show_plot(p, continent_downtime, "Analysis 7")

#_______________________________________________________________________________

# Analysis.8 (Impact of server OS on severity and frequency of hacking
#             Incidents, for the Top 5 Continents):

# Aggregate data: calculate average loss and frequency by OS and continent
os_analysis <- continent_data %>%
  filter(Continent != "Other") %>%
  group_by(Continent, OS) %>%
  summarise(
    AvgLoss = mean(Loss, na.rm = TRUE),
    IncidentFrequency = n(),
    .groups = "drop"
  )

# Keep only the top 5 continents by frequency
top_continents <- os_analysis %>%
  group_by(Continent) %>%
  summarise(TotalIncidents = sum(IncidentFrequency)) %>%
  slice_max(TotalIncidents, n = 5, with_ties = FALSE) %>%
  pull(Continent)

# Keep only the 8 most common OS so the chart is readable
top_os_overall <- os_analysis %>%
  group_by(OS) %>%
  summarise(Total = sum(IncidentFrequency)) %>%
  slice_max(Total, n = 8, with_ties = FALSE) %>%
  pull(OS)

# Filter data to include only the top 5 continents and the top OS
# (groups with no recorded loss at all are removed, as they cannot be plotted)
os_analysis <- os_analysis %>%
  filter(Continent %in% top_continents, OS %in% top_os_overall,
         !is.na(AvgLoss))

# Bubble size: scale the number of incidents to a readable marker size
# (done here instead of plotly's 'size' argument, which prints warnings
#  for 3D charts)
os_analysis$BubbleSize <- if (nrow(os_analysis) > 1 &&
                              length(unique(os_analysis$IncidentFrequency)) > 1) {
  scales::rescale(os_analysis$IncidentFrequency, to = c(6, 40))
} else {
  rep(20, nrow(os_analysis))
}

#Extra feature 3
# Create a 3D bubble chart
plot <- plot_ly(
  os_analysis,
  x = ~Continent,
  y = ~OS,
  z = ~AvgLoss,
  type = 'scatter3d',
  mode = 'markers',
  marker = list(size = os_analysis$BubbleSize, sizemode = 'diameter',
                opacity = 0.7),
  color = ~AvgLoss, colors = c("blue", "red"),
  text = ~paste("Incidents:", IncidentFrequency),
  hoverinfo = "x+y+z+text"
)

# Apply layout correctly
plot <- plot %>%
  layout(
    title = "Impact of Server OS on Severity and Frequency of Hacking Incidents (Top 5 Continents)",
    scene = list(
      xaxis = list(title = "Continent"),
      yaxis = list(title = "Operating System"),
      zaxis = list(title = "Average Loss ($)")
    )
  )

# Show the plot
if (nrow(os_analysis) == 0) {
  message("No data available for: Analysis 8 (chart skipped)")
} else {
  print(plot)
}

#_______________________________________________________________________________
# End of file
