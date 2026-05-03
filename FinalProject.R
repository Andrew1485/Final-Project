# Load necessary libraries
library(dplyr)
library(readr)
library(ggplot2)

# Define the folder path
folder_path <- "C:/Users/Andrew/Desktop/Final Project"

# Define the file paths for the unzipped CSV files
details_file <- file.path(folder_path, "StormEvents_details-ftp_v1.0_d2025_c20260323.csv")
fatalities_file <- file.path(folder_path, "StormEvents_fatalities-ftp_v1.0_d2025_c20260323.csv")
locations_file <- file.path(folder_path, "StormEvents_locations-ftp_v1.0_d2025_c20260323.csv")

# Load the CSV files into R
details <- read_csv(details_file)
fatalities <- read_csv(fatalities_file)
locations <- read_csv(locations_file)

# Join the datasets by EVENT_ID
joined_data <- details %>%
  left_join(locations, by = "EVENT_ID") %>%
  left_join(fatalities, by = "EVENT_ID")

# Save the joined data to a new CSV file
output_file <- file.path(folder_path, "StormEvents_joined_data.csv")
write_csv(joined_data, output_file)

# Inform the user
message("Joined data saved to: ", output_file)

# Optional: View the first few rows of the joined data
print(head(joined_data))

# Find total health impact for each storm type
storm_fatalities <- fatalities %>% group_by(EVENT_ID) %>% summarise(FATALITIES = n())

merged_data <- merge(storm_fatalities, joined_data[, c("EVENT_ID", "EVENT_TYPE", "INJURIES_DIRECT", "INJURIES_INDIRECT")], by = "EVENT_ID")

merged_data$health_impact <- merged_data$FATALITIES + merged_data$INJURIES_DIRECT +merged_data$INJURIES_INDIRECT

# Rank storm by total health impact
top_10_impact <- merged_data %>% group_by(EVENT_TYPE) %>% summarise(health_impact)

top_10_impact <- aggregate(health_impact ~ EVENT_TYPE, data = merged_data, FUN = sum)

top_10_impact <- top_10_impact[order(-top_10_impact$health_impact), ][1:10, ]

# Make plot of storm impact
ggplot(top_10_impact, aes(x = EVENT_TYPE, y = health_impact)) + geom_col() + labs(title = "Health Impact of Weather Event", x = "Weather Event", y = "Health Impact")

# Find frequency of event types
storm_locations <- joined_data %>% group_by(STATE, EVENT_TYPE) %>% summarise(count = n())

top_10_frequency <- storm_locations %>% distinct()

top_10_frequency <- top_10_frequency[order(-top_10_frequency$count), ][1:10, ]

# Print table of top 10 event frequencies
print(top_10_frequency)

# Find relationship between months and events
months_and_events <- merge(joined_data[, c("EVENT_ID", "MONTH_NAME")], joined_data[, c("EVENT_ID", "EVENT_TYPE")])

months_and_events <- months_and_events %>% mutate(MONTH_NAME = factor(MONTH_NAME, levels = c("January", "February", "March", "April", "May", "June", "July", "August", "September", "October", "November", "December")))

months_and_events <- months_and_events %>% group_by(MONTH_NAME, EVENT_TYPE) %>% summarise(count = n()) %>% arrange(desc(count))

# Graph relationship
ggplot(months_and_events, aes(x = MONTH_NAME, y = count, fill = EVENT_TYPE)) + geom_col() + labs(title = "Weather Event Frequency by Month", x = "Month", y = "Frequency")

# Find which state had the highest health impact
merged_data <- merge(merged_data, joined_data[, c("EVENT_ID", "STATE")])

top_10_state <- aggregate(health_impact ~ STATE, data = merged_data, FUN = sum)

top_10_state <- top_10_state[order(-top_10_state$health_impact), ][1:10, ]

print(top_10_state)