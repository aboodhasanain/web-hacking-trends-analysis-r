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

#Objective 2

#Name: Mohammed Ashraf
#Analysis of Web Attacks: Trends, Impacts, and Vulnerabilities.

#Extra feature 1
#Filters to exclude the missing data from the dataset
data_obj2 <- data %>% filter(!is.na(OS) & OS != "unknown OS")


#Analysis 1. Downtime Duration Across Top 5 Operating Systems

#Extra feature 2
#It uses median values instead of mean values in order to minimize the
#effect of outlier values.
# (only OS with at least 30 incidents are compared, so a single incident
#  cannot decide the ranking)
top_os_downtime <- data_obj2 %>%
  group_by(OS) %>%
  summarize(median_downtime = median(DownTime, na.rm = TRUE),
            incidents = n()) %>%
  filter(incidents >= 30) %>%
  slice_max(median_downtime, n = 5, with_ties = FALSE)

filtered_data_os <- data_obj2 %>%
  filter(OS %in% top_os_downtime$OS, !is.na(DownTime))

p <- ggplot(filtered_data_os, aes(x = reorder(OS, DownTime, FUN = median),
                                  y = DownTime)) +
  geom_boxplot(fill = "#7B68EE", color = "#4B0082",
               outlier.color = "red", outlier.size = 2) +
  geom_jitter(color = "#4682B4", alpha = 0.2, width = 0.2, size = 0.5) +
  labs(title = "Downtime Duration Across Top 5 Operating Systems",
       x = "Operating System",
       y = "Downtime (Days)") +
  theme_minimal(base_size = 14) +
  scale_y_continuous(breaks = seq(0, max(filtered_data_os$DownTime), by = 10)) +
  coord_flip()
print(p)

#_______________________________________________________________________________
#Analysis 2. Total Financial Loss by Top 10 Operating Systems

top_os_loss <- data_obj2 %>%
  group_by(OS) %>%
  summarize(total_loss = sum(Loss, na.rm = TRUE)) %>%
  slice_max(total_loss, n = 10, with_ties = FALSE)

p <- ggplot(top_os_loss, aes(x = reorder(OS, -total_loss), y = total_loss, fill = OS)) +
  geom_col(width = 0.6, alpha = 0.9) +

  #Extra feature 3.1
  #Adding the exact value at the top of each bar.
  geom_text(aes(label = scales::comma(total_loss)),
            vjust = -0.5,
            color = "black",
            size = 3.5) +
  labs(title = "Total Financial Loss by Top 10 Operating Systems",
       x = "Operating System",
       y = "Total Loss ($)") +
  theme_minimal() +

  #Extra feature 3.2
  #Improving colour contrast.
  scale_fill_viridis_d() +

  #Extra feature 3.3
  #Formats large numbers properly.
  scale_y_continuous(labels = scales::comma) +

  #Rotate the x-axis text so the labels do not overlap
  theme(axis.text.x = element_text(angle = 30, hjust = 1),
        legend.position = "none")
print(p)

#_______________________________________________________________________________
#Analysis 3. Top 5 Character Encodings by Attack Frequency

top_encoding <- data_obj2 %>%
  filter(Encoding != "null") %>%           # "null" is not a real encoding
  group_by(Encoding) %>%
  summarize(total_attacks = n()) %>%
  slice_max(total_attacks, n = 5, with_ties = FALSE)

p <- ggplot(top_encoding, aes(x = reorder(Encoding, -total_attacks), y = total_attacks)) +
  geom_bar(stat = "identity", fill = "pink", color = "purple") +
  geom_text(aes(label = total_attacks), vjust = -0.5, color = "red", size = 4) +
  labs(title = "Top 5 Character Encodings by Attack Frequency",
       x = "Character Encoding",
       y = "Number of Attacks") +
  theme_minimal()
print(p)

#_______________________________________________________________________________
#Analysis 4. Top 10 Web Server Versions by Downtime

top_downtime_web_servers <- data_obj2 %>%
  filter(WebServer != "unknown web") %>%
  group_by(WebServer) %>%
  summarize(median_downtime = median(DownTime, na.rm = TRUE),
            incidents = n()) %>%
  filter(incidents >= 30) %>%              # ignore very rare web servers
  slice_max(median_downtime, n = 10, with_ties = FALSE) %>%
  mutate(WebServer = reorder(WebServer, median_downtime))

p <- ggplot(top_downtime_web_servers, aes(x = WebServer, y = median_downtime,
                                          color = WebServer)) +
  geom_segment(aes(xend = WebServer, y = 0, yend = median_downtime), color = "purple") +
  geom_point(size = 4, alpha = 0.8) +
  labs(title = "Top 10 Web Server Versions by Downtime",
       x = "Web Server",
       y = "Median Downtime (Days)") +
  theme_minimal() +
  scale_color_viridis_d() +
  theme(legend.position = "none") +
  coord_flip()
print(p)

#_______________________________________________________________________________
#Analysis 5. Top 15 Web Servers based on their Total Loss, Average Loss, and
#Average Downtime

# Calculate the top 15 web servers by total loss
server_loss <- data_obj2 %>%
  group_by(WebServer) %>%
  summarize(
    TotalLoss = sum(Loss, na.rm = TRUE),
    AvgDownTime = mean(DownTime, na.rm = TRUE),
    AvgLoss = mean(Loss, na.rm = TRUE)
  ) %>%
  slice_max(TotalLoss, n = 15, with_ties = FALSE)

# Create a 3D chart for web server performance metrics
top_15_3d <- plot_ly(
  server_loss,
  x = ~reorder(WebServer, TotalLoss),
  y = ~AvgLoss,
  z = ~AvgDownTime,
  text = ~WebServer,
  type = 'scatter3d',
  mode = 'markers',
  marker = list(size = 10, color = ~TotalLoss, colorscale = 'Greens', showscale = TRUE)
)

# Customize the layout of the 3D chart
top_15_3d <- top_15_3d %>% layout(
  title = "Top 15 Web Servers: Loss, Downtime, and Impact",
  scene = list(
    xaxis = list(title = "Web Server"),
    yaxis = list(title = "Average Loss (in USD)"),
    zaxis = list(title = "Average Downtime (days)"),
    bgcolor = "black"  # Set the background color to black
  ),
  paper_bgcolor = "black",  # Set the outer background color to black
  font = list(color = "white")  # Set text color to white for readability
)

# Display the plot
print(top_15_3d)


#_______________________________________________________________________________
#Analysis 6. Trends of Attacks Over Time

yearly_attacks <- data_obj2 %>%
  mutate(Year = lubridate::year(Date)) %>%
  group_by(Year) %>%
  summarize(total_attacks = n())

p <- ggplot(yearly_attacks, aes(x = Year, y = total_attacks)) +
  geom_line(color = "cyan", linewidth = 1.5) +
  geom_point(color = "magenta", size = 3) +
  geom_text(aes(label = total_attacks), vjust = -0.8, size = 3.5, color = "white") +
  scale_x_continuous(breaks = yearly_attacks$Year) +
  labs(
    title = "Trends of Attacks Over Time",
    x = "Year",
    y = "Number of Attacks"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, color = "white"),
    axis.text.y = element_text(color = "white"),
    axis.title = element_text(color = "white"),
    plot.title = element_text(size = 16, face = "bold", hjust = 0.5, color = "white"),
    panel.background = element_rect(fill = "black"),
    plot.background = element_rect(fill = "black"),
    legend.background = element_rect(fill = "black")
  )
print(p)

#_______________________________________________________________________________
# Analysis 7. Downtime Distribution by Web Server Version
top_web_servers <- data_obj2 %>%
  filter(WebServer != "unknown web") %>%
  count(WebServer, name = "total_attacks") %>%
  slice_max(total_attacks, n = 10, with_ties = FALSE) %>%
  pull(WebServer)

filtered_data_ws <- data_obj2 %>%
  filter(WebServer %in% top_web_servers, !is.na(DownTime))

# Create the box plot with enhanced y-axis ticks
p <- ggplot(filtered_data_ws, aes(x = reorder(WebServer, DownTime, FUN = median),
                                  y = DownTime, fill = WebServer)) +
  geom_boxplot(alpha = 0.8, outlier.color = "red", outlier.size = 2) +
  labs(
    title = "Downtime Distribution by Web Server Version",
    x = "Web Server Version",
    y = "Downtime (Days)",
    fill = "Web Server"
  ) +
  theme_minimal() +
  scale_fill_viridis_d() +
  scale_y_continuous(breaks = seq(0, max(filtered_data_ws$DownTime), by = 5)) +  # y-axis ticks every 5 days
  theme(
    axis.text.x = element_text(size = 10, angle = 45, hjust = 1),
    legend.position = "none"
  )
print(p)

#_______________________________________________________________________________
#Analysis 8. Heatmap of Downtime vs. Financial Loss

# Create a heatmap by binning Downtime and Loss into 5 categories
bin_labels <- c("Very Low", "Low", "Medium", "High", "Very High")

heatmap_bins <- data_obj2 %>%
  filter(!is.na(DownTime), !is.na(Loss)) %>%
  mutate(
    Downtime_Bin = cut(DownTime, breaks = 5, labels = bin_labels),
    Loss_Bin     = cut(Loss,     breaks = 5, labels = bin_labels)
  )

# Summarize counts based on the categories
heatmap_counts <- heatmap_bins %>%
  group_by(Downtime_Bin, Loss_Bin) %>%
  summarize(count = n(), .groups = "drop")

# Heatmap plot
p <- ggplot(heatmap_counts, aes(x = Downtime_Bin, y = Loss_Bin, fill = count)) +
  geom_tile(color = "white") +
  geom_text(aes(label = count), color = "white", size = 3) +
  scale_fill_gradient(low = "lightblue", high = "darkblue") +
  labs(title = "Heatmap of Downtime vs. Financial Loss",
       x = "Downtime (Categories)",
       y = "Financial Loss (Categories)",
       fill = "Number of Cases") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(p)

#_______________________________________________________________________________
# End of file