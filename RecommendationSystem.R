# Load the required packages
library(dplyr)
library(readr)
library(tidyr)
library(stringr) # Added for text standardization

#Load the cleaned data ---
house_data <- read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Cleaned_Data/cleanHousePrices.csv", show_col_types = FALSE)
broadband_data <- read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Cleaned_Data/Broadband_Cleaned.csv", show_col_types = FALSE)
crime_data <- read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Cleaned_Data/cleanCrime.csv", show_col_types = FALSE)
school_data <- read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Cleaned_Data/schoolCleaned.csv", show_col_types = FALSE)

# Data Aggregation and Merging with Case Standardization 
# This is the corrected section to ensure successful joins.
# House data: Calculate average price per town
avg_house_price <- house_data %>%
  mutate(Town = str_to_title(town)) %>% # Standardize town names
  group_by(Town) %>%
  summarise(AvgHousePrice = mean(price, na.rm = TRUE))

# Broadband data: Join to the house data and get town-level data.
broadband_by_town <- house_data %>%
  mutate(Town = str_to_title(town)) %>% # Standardize town names
  distinct(Town, shortpostcode) %>%
  left_join(broadband_data, by = "shortpostcode") %>%
  group_by(Town) %>%
  summarise(AvgDownload = mean(avg_download, na.rm = TRUE))

# Crime data: Aggregate by County and standardize county names.
crime_count_by_county <- crime_data %>%
  mutate(County = str_to_upper(region)) %>%
  count(County, name = "TotalCrimes")

# School data: Calculate average P8MEA per town. Standardize town names.
avg_school_grade <- school_data %>%
  mutate(TOWN = str_to_title(TOWN)) %>%
  group_by(TOWN) %>%
  summarise(AvgP8MEA = mean(avg_P8MEA, na.rm = TRUE)) %>%
  rename(Town = TOWN)

# Now, merge all the aggregated data into a single data frame.
combined_data <- house_data %>%
  mutate(
    Town = str_to_title(town), # Standardize for final merge
    County = str_to_upper(country) # Standardize county names
  ) %>%
  distinct(Town, County) %>%
  left_join(avg_house_price, by = "Town") %>%
  left_join(broadband_by_town, by = "Town") %>%
  left_join(avg_school_grade, by = "Town") %>%
  # Merge crime data using 'County' as the key
  left_join(crime_count_by_county, by = "County") %>%
  filter(County %in% c("SOUTH YORKSHIRE", "WEST YORKSHIRE")) %>%
  drop_na() # Remove any towns with missing data

# Define weights and calculate individual scores (0-10) ---
weights <- list(house_weight = 0.4, broadband_weight = 0.2, crime_weight = 0.2, school_weight = 0.2)

final_ranking <- combined_data %>%
  mutate(
    HouseScore = 10 - ((AvgHousePrice - min(AvgHousePrice)) / (max(AvgHousePrice) - min(AvgHousePrice)) * 10),
    BroadbandScore = ((AvgDownload - min(AvgDownload)) / (max(AvgDownload) - min(AvgDownload)) * 10),
    CrimeScore = 10 - ((TotalCrimes - min(TotalCrimes)) / (max(TotalCrimes) - min(TotalCrimes)) * 10),
    SchoolScore = ((AvgP8MEA - min(AvgP8MEA)) / (max(AvgP8MEA) - min(AvgP8MEA)) * 10))

# --- 4. Calculate the Overall Score using the weighted average ---
final_ranking <- final_ranking %>%
  mutate(
    OverallScore = (HouseScore * weights$house_weight) +
      (BroadbandScore * weights$broadband_weight) +
      (CrimeScore * weights$crime_weight) +
      (SchoolScore * weights$school_weight)
  )

# --- 5. Display the final top 10 rankings for each category ---

# This saves the top 10 towns to a variable named 'overall'
overall <- final_ranking %>%
  arrange(desc(OverallScore)) %>%
  select(Town, OverallScore) %>%
  slice_head(n = 10)

print("--- Top 10 Towns by Overall Score ---")
print(overall)

house_result = final_ranking %>%
  arrange(desc(HouseScore)) %>%
  select(Town, HouseScore) %>%
  slice_head(n = 10)

print("--- Top 10 Towns by House Score (Affordability) ---")
print(house_result)


speed = final_ranking %>%
  arrange(desc(BroadbandScore)) %>%
  select(Town, BroadbandScore) %>%
  slice_head(n = 10)

print("--- Top 10 Towns by Broadband Speed Score ---")
print(speed)


crime = final_ranking %>%
  arrange(desc(CrimeScore)) %>%
  select(Town, CrimeScore) %>%
  slice_head(n = 10)

print("--- Top 10 Towns by Crime Score (Safety) ---")
print(crime)


school = final_ranking %>%
  arrange(desc(SchoolScore)) %>%
  select(Town, SchoolScore) %>%
  slice_head(n = 10)

print("--- Top 10 Towns by School Score ---")
print(school)