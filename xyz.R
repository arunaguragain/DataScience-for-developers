# Load necessary libraries
library(tidyverse)
library(stringr)

# Load the cleaned datasets
house_prices <- read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Cleaned_Data/cleanHousePrices.csv", show_col_types = FALSE)
broadband <- read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Cleaned_Data/Broadband_Cleaned.csv", show_col_types = FALSE)
crime_data <- read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Cleaned_Data/cleanCrime.csv", show_col_types = FALSE)
population <- read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Cleaned_Data/Towns.csv", show_col_types = FALSE)
ks4_data <- read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Cleaned_Data/schoolCleaned.csv", show_col_types = FALSE)

# Check the structure of all datasets to understand the columns and types
cat("Structure of house_prices:\n")
str(house_prices)
cat("Structure of broadband:\n")
str(broadband)
cat("Structure of crime_data:\n")
str(crime_data)
cat("Structure of population:\n")
str(population)
cat("Structure of ks4_data:\n")
str(ks4_data)

# Standardize district names in all datasets

# For house prices, extract district from 'PCODE' (postcode)
house_prices <- house_prices %>%
  mutate(district = str_to_upper(str_trim(str_extract(postcode, "^[A-Za-z0-9]+"))))

# For broadband, extract district from 'shortpostcode'
broadband <- broadband %>%
  mutate(district = str_to_upper(str_trim(str_extract(shortpostcode, "^[A-Za-z0-9]+"))))

# For crime_data, extract 'district' from 'PCODE'
crime_data <- crime_data %>%
  mutate(district = str_to_upper(str_trim(str_extract(PCODE, "^[A-Za-z0-9]+"))))

View(crime_data)

# For population, extract district from 'shortpostcode'
population <- population %>%
  mutate(district = str_to_upper(str_trim(str_extract(shortpostcode, "^[A-Za-z0-9]+"))))

# For ks4_data, extract district from 'TOWN'
ks4_data <- ks4_data %>%
  mutate(district = str_to_upper(str_trim(TOWN)))  # Assuming TOWN corresponds to district

# Check if district names are standardized across datasets
cat("Unique districts in house_prices: ", unique(house_prices$district), "\n")
cat("Unique districts in broadband: ", unique(broadband$district), "\n")
cat("Unique districts in crime_data: ", unique(crime_data$district), "\n")
cat("Unique districts in population: ", unique(population$district), "\n")
cat("Unique districts in ks4_data: ", unique(ks4_data$district), "\n")

# Define the desired districts
desired_districts <- c("BRADFORD", "CALDERDALE", "KIRKLEES", "LEEDS", "WAKEFIELD", 
                       "DONCASTER", "ROTHERHAM", "SHEFFIELD", "BARNSLEY")

# Filter data to include only desired districts
house_prices_filtered <- house_prices %>% filter(district %in% desired_districts)
broadband_filtered <- broadband %>% filter(district %in% desired_districts)
crime_data_filtered <- crime_data %>% filter(district %in% desired_districts)
population_filtered <- population %>% filter(district %in% desired_districts)
ks4_data_filtered <- ks4_data %>% filter(district %in% desired_districts)

# Check how many rows are left after filtering
cat("Rows in house_prices_filtered: ", nrow(house_prices_filtered), "\n")
cat("Rows in broadband_filtered: ", nrow(broadband_filtered), "\n")
cat("Rows in crime_data_filtered: ", nrow(crime_data_filtered), "\n")
cat("Rows in population_filtered: ", nrow(population_filtered), "\n")
cat("Rows in ks4_data_filtered: ", nrow(ks4_data_filtered), "\n")

# Check for duplicates in each dataset
cat("Duplicates in house_prices_filtered: ", sum(duplicated(house_prices_filtered$district)), "\n")
cat("Duplicates in broadband_filtered: ", sum(duplicated(broadband_filtered$district)), "\n")
cat("Duplicates in crime_data_filtered: ", sum(duplicated(crime_data_filtered$district)), "\n")
cat("Duplicates in population_filtered: ", sum(duplicated(population_filtered$district)), "\n")
cat("Duplicates in ks4_data_filtered: ", sum(duplicated(ks4_data_filtered$district)), "\n")

# Remove duplicates by district, keeping the first occurrence
house_prices_filtered <- house_prices_filtered %>% distinct(district, .keep_all = TRUE)
broadband_filtered <- broadband_filtered %>% distinct(district, .keep_all = TRUE)
crime_data_filtered <- crime_data_filtered %>% distinct(district, .keep_all = TRUE)
population_filtered <- population_filtered %>% distinct(district, .keep_all = TRUE)
ks4_data_filtered <- ks4_data_filtered %>% distinct(district, .keep_all = TRUE)

# Attempt the join step-by-step again
step1 <- house_prices_filtered %>% inner_join(broadband_filtered, by = "district")
cat("Rows after first join: ", nrow(step1), "\n")

step2 <- step1 %>% inner_join(crime_data_filtered, by = "district")
cat("Rows after second join: ", nrow(step2), "\n")

step3 <- step2 %>% inner_join(population_filtered, by = "district")
cat("Rows after third join: ", nrow(step3), "\n")

final_data <- step3 %>% inner_join(ks4_data_filtered, by = "district") %>% drop_na()
cat("Rows after final join: ", nrow(final_data), "\n")
View(ks4_data_filtered)

# Merge all datasets together on 'district'
final_data <- house_prices_filtered %>%
  inner_join(broadband_filtered, by = "district") %>%
  inner_join(crime_data_filtered, by = "district") %>%
  inner_join(population_filtered, by = "district") %>%
  inner_join(ks4_data_filtered, by = "district") %>%
  drop_na()  # Drop rows with missing values

# Check the merged data
cat("Number of rows in merged data: ", nrow(final_data), "\n")
cat("Columns in merged data: ", colnames(final_data), "\n")

# Normalize relevant columns
final_data_normalized <- final_data %>%
  mutate(
    normalized_price = (house_price - min(house_price, na.rm = TRUE)) / (max(house_price, na.rm = TRUE) - min(house_price, na.rm = TRUE)),
    normalized_broadband = (avg_download - min(avg_download, na.rm = TRUE)) / (max(avg_download, na.rm = TRUE) - min(avg_download, na.rm = TRUE)),
    normalized_crime_rate = (drug_rate_per_10k - min(drug_rate_per_10k, na.rm = TRUE)) / (max(drug_rate_per_10k, na.rm = TRUE) - min(drug_rate_per_10k, na.rm = TRUE)),
    normalized_attainment = (avg_school_score - min(avg_school_score, na.rm = TRUE)) / (max(avg_school_score, na.rm = TRUE) - min(avg_school_score, na.rm = TRUE))
  )

# Check normalized columns
cat("Summary of normalized_price:\n")
summary(final_data_normalized$normalized_price)
cat("Summary of normalized_broadband:\n")
summary(final_data_normalized$normalized_broadband)
cat("Summary of normalized_crime_rate:\n")
summary(final_data_normalized$normalized_crime_rate)
cat("Summary of normalized_attainment:\n")
summary(final_data_normalized$normalized_attainment)

# Calculate overall score for each district
final_data_normalized <- final_data_normalized %>%
  mutate(
    overall_score = (normalized_price * 0.25) + 
      (normalized_broadband * 0.25) + 
      (normalized_crime_rate * 0.25) + 
      (normalized_attainment * 0.25)
  )

# Check the calculated overall score
cat("Summary of overall_score:\n")
summary(final_data_normalized$overall_score)

# Sort the districts by overall score
final_data_sorted <- final_data_normalized %>%
  arrange(desc(overall_score))

# Display the top 10 districts
top_10_districts <- final_data_sorted %>%
  head(10) %>%
  select(district, overall_score, normalized_price, normalized_broadband, normalized_crime_rate, normalized_attainment)

# Display the top 10 districts
print(top_10_districts)
