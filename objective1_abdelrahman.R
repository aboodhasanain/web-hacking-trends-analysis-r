#===============================================================================
# LOAD PACKAGES
#===============================================================================

library(dplyr)
library(lubridate)
library(ggplot2)
library(plotly)
library(viridis)
library(scales)


#===============================================================================
# OPEN THE CLEANED DATASET
#===============================================================================

# Folder that contains the csv files (same folder as in file 1)
data_folder <- "D:/7aajtak_ya_m7ammad/year 2/SIM1/PFDA/Assignment"
if (!dir.exists(data_folder)) {
  data_folder <- getwd()
}

cleaned_file <- file.path(data_folder, "hacking_data_cleaned.csv")

# Validation: stop with a clear message if the cleaning file was not run yet
if (!file.exists(cleaned_file)) {
  stop("Cannot find 'hacking_data_cleaned.csv' in: ", data_folder,
       "\nPlease run 00_setup_and_data_cleaning.R first.")
}

# Read the data after the cleaning process
data <- read.csv(cleaned_file, stringsAsFactors = FALSE)

# Fix Date format (read.csv reads dates as text)
data$Date <- as.Date(data$Date, format = "%Y-%m-%d")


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
  geom_bar(stat = "identity", fill = viridis::viridis(nrow(top_countries))) +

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
print(p)

#_______________________________________________________________________________

# Analysis.2 - (Average Downtime for Servers by Country):
# Calculate the top 10 countries by average downtime
# (only countries with at least 30 incidents, so one single incident cannot
#  put a country at the top)
avg_downtime <- data %>%
  filter(Country != "undetectable") %>%
  group_by(Country) %>%
  summarise(AverageDowntime = mean(DownTime, na.rm = TRUE),
            Incidents = n()) %>%
  filter(Incidents >= 30) %>%
  slice_max(AverageDowntime, n = 10, with_ties = FALSE)

# Plot the bar chart
p <- ggplot(avg_downtime, aes(x = reorder(Country, -AverageDowntime),
                              y = AverageDowntime)) +
  geom_bar(stat = "identity",
           fill = viridis::viridis(nrow(avg_downtime), option = "magma")) +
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
print(p)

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
           fill = viridis::viridis(nrow(avg_loss), option = "plasma")) +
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
print(p)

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
           fill = viridis::viridis(nrow(avg_ransom), option = "cividis")) +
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
print(p)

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
print(p)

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
print(p)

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
  filter(Continent != "Other") %>%
  group_by(Continent) %>%
  summarise(AverageDowntime = mean(DownTime, na.rm = TRUE))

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
print(p)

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
os_analysis <- os_analysis %>%
  filter(Continent %in% top_continents, OS %in% top_os_overall)

#Extra feature 3
# Create a 3D bubble chart
plot <- plot_ly(
  os_analysis,
  x = ~Continent,
  y = ~OS,
  z = ~AvgLoss,
  size = ~IncidentFrequency,
  type = 'scatter3d',
  mode = 'markers',
  marker = list(sizemode = 'diameter', opacity = 0.7),
  color = ~AvgLoss, colors = c("blue", "red")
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
print(plot)

#_______________________________________________________________________________
# End of file
