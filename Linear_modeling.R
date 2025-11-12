library(tidyverse)
library(dplyr)
library(ggplot2)
library(lubridate)

#House Price vs Download Speed for both Counties in single diagram (include linear model summary report and correlation)
broadband <- read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Cleaned_Data/Broadband_Cleaned.csv", show_col_types = FALSE)
HousePrices <- read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Cleaned_Data/cleanHousePrices.csv", show_col_types = FALSE)

# Merge broadband and house price data
merged_data <- broadband %>%
  inner_join(HousePrices, by = "shortpostcode") %>%
  filter(country %in% c("SOUTH YORKSHIRE", "WEST YORKSHIRE")) %>%
  select(shortpostcode, country, district, avg_download, price) %>%
  drop_na(avg_download, price)
View(merged_data)

#Scatter Plot with Linear Trend
ggplot(merged_data, aes(x = avg_download, y = price, color = `country`)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = TRUE) +
  scale_y_log10(labels = scales::comma) +
  labs(title = "House Price vs Download Speed by County",
       x = "Avg Download Speed",
       y = "House Price (£, log scale)",
       color = "County") +  
  theme_minimal()


# Simple linear regression model
lm_model<-lm(price ~ avg_download + country, data = merged_data)

# Summary
summary(lm_model)

#Correlation
merged_data %>%
  group_by(country) %>%
  summarise(correlation = cor(avg_download, log10(price), use = "complete.obs"))

ggsave("C:/Users/hp/Desktop/DataScienceAssignment/Graphs/LinearModellingGraph/house_price_vs_download_speed.png", 
       width = 8, height = 5,bg="white")





#Attainment 8 score vs House Price for both counties in single diagram (include linear model summary report and correlation)

ks4_2021 <- read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Obtained_Data/School dataset/2021-2022/england_ks4final.csv") %>%
  mutate(year = 2021)
ks4_2022 <- read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Obtained_Data/School dataset/2022-2023/england_ks4final.csv") %>%
  mutate(year = 2022)
ks4_2023 <- read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Obtained_Data/School dataset/2023-2024/england_ks4final.csv") %>%
  mutate(year = 2023)

# Select relevant columns
relevant_cols <- c("SCHNAME", "URN", "TOWN", "PCODE", "P8MEA", "P8CILOW", "P8CIUPP",  "ATT8SCR", "PTL2BASICS_94", "PTL2BASICS_95",
                   "LEA", "ADMPOL", "RECTYPE", "ICLOSE", "year")

ks4_2021_sub <- ks4_2021 %>% select(all_of(relevant_cols))
ks4_2022_sub <- ks4_2022 %>% select(all_of(relevant_cols))
ks4_2023_sub <- ks4_2023 %>% select(all_of(relevant_cols))

#  Clean function
clean_ks4 <- function(df) {
  df %>%
    filter(is.na(ICLOSE) | ICLOSE != "Y") %>%   # Exclude closed schools
    mutate(across(c(P8MEA, P8CILOW, P8CIUPP, ATT8SCR, PTL2BASICS_94, PTL2BASICS_95), as.numeric)) %>%
    filter(P8MEA >= -3 & P8MEA <= 3)             # Valid Progress 8 range
}

ks4_2021_clean <- clean_ks4(ks4_2021_sub)
ks4_2022_clean <- clean_ks4(ks4_2022_sub)
ks4_2023_clean <- clean_ks4(ks4_2023_sub)

#  Combine all years
ks4_all <- bind_rows(ks4_2021_clean, ks4_2022_clean, ks4_2023_clean)

# Now, apply your mutation
HousePrices <- HousePrices %>%
  mutate( district_clean = str_trim(str_to_title(district)),year = as.integer(year))

ks4_all <- ks4_all %>%
  mutate( district_clean = str_trim(str_to_title(TOWN)) )

# Calculate average Attainment 8 score per district-year
att8_district_year <- ks4_all %>%
  group_by(district_clean, year) %>%
  summarise(mean_att8 = mean(ATT8SCR, na.rm = TRUE), .groups = "drop")


# Join datasets
att8_vs_price <- left_join(att8_district_year, HousePrices, by = c("district_clean" = "district_clean", "year" = "year"))

avg_house_price <- HousePrices %>%
  group_by(district_clean, year) %>%
  summarise(avg_price = mean(price, na.rm = TRUE), .groups = "drop")

# Filter for only South and West Yorkshire districts
selected_districts <- c("Barnsley", "Doncaster", "Rotherham", "Sheffield",
                        "Bradford", "Calderdale", "Kirklees", "Leeds", "Wakefield")

att8_vs_price <- left_join(att8_district_year, avg_house_price, 
                           by = c("district_clean", "year")) %>%
  filter(district_clean %in% selected_districts) %>%
  mutate( county = case_when(district_clean %in% c("Barnsley", "Doncaster", "Rotherham", "Sheffield") ~ "South Yorkshire",
      TRUE ~ "West Yorkshire" ) )

# Scatter plot with linear model
ggplot(att8_vs_price, aes(x = mean_att8, y = avg_price, color = county)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = TRUE, color = "black") +
  labs(
    title = "Average Attainment 8 Score vs House Price ",
    x = "Mean Attainment 8 Score",
    y = "Average House Price (£)",
    color = "County"
  ) +
  theme_minimal()


ggsave("C:/Users/hp/Desktop/DataScienceAssignment/Graphs/LinearModellingGraph/att8_vs_Houseprice.png", width = 10, height = 6,bg="white")


# Pearson correlation
cor(att8_vs_price$mean_att8, att8_vs_price$avg_price, use = "complete.obs")

# Linear model summary
summary(lm(avg_price ~ mean_att8, data = att8_vs_price))






#Attainment 8 scores vs Drug Offense rates per 10000 people in 2023 for both counties in single diagram 
# Load Crime Data
file_list <- list.files(path ="C:/Users/hp/Desktop/DataScienceAssignment/Obtained_Data/Crime Dataset", pattern = "*.csv", full.names = TRUE)

# Combine all CSVs
crime_data <- file_list %>%
  lapply(read_csv) %>%
  bind_rows()
crime_data <- crime_data %>%
  mutate( month_date = ym(Month),year = year(month_date)  )

# Filter for Drug offenses in 2023
drug_2023 <- crime_data %>%
  filter(year == 2023, tolower(`Crime type`) == "drugs")

drug_2023 <- drug_2023 %>%
  filter(!is.na(`LSOA name`)) %>% 
  mutate(district = word(`LSOA name`, 1))

drug_by_district <- drug_2023 %>%
  group_by(district) %>%
  summarise(drug_offense_count = n())

ks4_2023 <- ks4_all %>%
  filter(year == 2023) %>%
  group_by(TOWN) %>%
  summarise(att8_score = mean(ATT8SCR, na.rm = TRUE))

# Lowercase and trim both
ks4_2023$district <- tolower(trimws(ks4_2023$TOWN))
drug_by_district$district <- tolower(trimws(drug_by_district$district))

combined <- inner_join(ks4_2023, drug_by_district, by = "district")
head(combined)

# Load the cleaned town population file
population <- read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Cleaned_Data/Towns.csv", show_col_types = FALSE)
population_by_district <- population %>%
  mutate(district = tolower(district)) %>%
  group_by(district) %>%
  summarise(population = sum(Population2023, na.rm = TRUE))

# Merge the datasets
final_data <- combined %>%
  inner_join(population_by_district, by = "district") %>%
  mutate(drug_rate_per_10k = (drug_offense_count / population) * 10000)
head(final_data)

# Linear regression model
model <- lm(att8_score ~ drug_rate_per_10k, data = final_data)
# Summary of the model
summary(model)
# Correlation by country
final_data %>%
  summarise(correlation = cor(drug_rate_per_10k, att8_score, use = "complete.obs")) %>%
  print()


#plot
ggplot(final_data, aes(x = drug_rate_per_10k, y = att8_score, label = district, color = district)) +
  geom_point(size = 4, alpha = 0.9) +  # Larger, more transparent points
  geom_smooth(method = "lm", se = TRUE, color = "darkred", size = 1.2) +  # Increased line size for better visibility
  geom_text(nudge_y = 0.5, size = 4, check_overlap = TRUE, color = "black") +  # Larger text labels for better readability
  labs(
    title = "Attainment 8 Scores vs Drug Offense Rates per 10,000 People (2023)",
    x = "Drug Offense Rate per 10,000 People", y = "Average Attainment 8 Score" ) +
  scale_color_viridis_d(option = "D") +  # More distinct color palette
  theme_minimal(base_size = 16) +  # Larger base font size for readability
  theme(
    axis.title = element_text(face = "bold", size = 16),  # Increased axis title size
    axis.text = element_text(size = 14),  # Larger axis tick labels
    plot.title = element_text(hjust = 0.5, face = "bold", size = 18),  # Larger title size
    plot.margin = margin(20, 20, 20, 20),  # More space around plot for clarity
    legend.position = "none"  # Remove legend for a cleaner look
  )

# Save the plot
ggsave("C:/Users/hp/Desktop/DataScienceAssignment/Graphs/LinearModellingGraph/att8_vs_drugrate_2023.png", 
       width = 12, height = 8,bg="white")






#Average Download speed vs Drug Offense Rate per 10000 people for both counties in single diagram 
# Loading the datasets
crime <- read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Cleaned_Data/cleanCrime.csv", show_col_types = FALSE)

# Postcode -> County/District Lookup
postcode_locations <- HousePrices %>%
  select(shortpostcode, district, country) %>%
  distinct()

# Merge broadband with location info
broadband_with_location <- broadband %>%
  left_join(postcode_locations, by = c("shortpostcode")) %>%
  drop_na(avg_download, country)

# Avg download speed by district
avg_speed <- broadband_with_location %>%
  filter(country %in% c("SOUTH YORKSHIRE", "WEST YORKSHIRE")) %>%
  mutate(country = str_to_upper(trimws(country)), district = str_to_upper(trimws(district)) ) %>%
  group_by(country, district) %>%
  summarise(AvgDownloadSpeed = mean(avg_download, na.rm = TRUE), .groups = "drop")

# Clean crime data and extract district from LSOA name
crime_clean <- crime %>%
  mutate(country = str_to_upper(trimws(region)),  district = str_to_upper(trimws(str_extract(`LSOA name`, "^[^0-9]+"))))
# Filter for relevant districts
yorkshire_districts <- unique(avg_speed$district)  # Now 'District' is in the avg_speed dataframe
crime_yorkshire <- crime_clean %>%
  filter(district %in% yorkshire_districts, country %in% c("SOUTH YORKSHIRE", "WEST YORKSHIRE"))

# Drug cases count per district
crime_summary <- crime_yorkshire %>%
  filter(`Crime type` == "Drugs") %>%  # Corrected filter
  group_by(country, district) %>%
  summarise(DrugCases = n(), .groups = "drop")

population_clean <- population %>%
  mutate(country = str_to_upper(trimws(country)), district = str_to_upper(trimws(district)) ) %>%
  filter(district %in% yorkshire_districts)
# Join drug crimes with population data
crime_pop <- crime_summary %>%
  inner_join(population_clean, by = c("country", "district")) %>%
  mutate(DrugOffenseRate = (DrugCases / Population2021) * 10000)

# Final merge with broadband speed data
merged_crime <- avg_speed %>%
  inner_join(crime_pop, by = c("country", "district")) %>%
  drop_na(AvgDownloadSpeed, DrugOffenseRate)
merged_crime_summary <- merged_crime %>%
  group_by(country, district, AvgDownloadSpeed) %>%
  summarise(DrugOffenseRate = mean(DrugOffenseRate), .groups = "drop")

# Create scatter plot with linear trend
ggplot(merged_crime_summary, aes(x = AvgDownloadSpeed, y = DrugOffenseRate, color = `country`)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Avg Download Speed vs Drug Offense Rate by County",
    x = "Avg Download Speed (Mbps)", y = "Drug Offense Rate per 10,000 People", color = "county" ) +
  theme_minimal()
# Linear regression model
model_crime <- lm(DrugOffenseRate ~ AvgDownloadSpeed + country, data = merged_crime)
summary(model_crime)

# Correlation analysis by County
merged_crime %>%
  group_by(country) %>%
  summarise(correlation = cor(AvgDownloadSpeed, DrugOffenseRate, use = "complete.obs"))

ggsave("C:/Users/hp/Desktop/DataScienceAssignment/Graphs/LinearModellingGraph/avg_download_speed_vs_drug_offense_rate.png", 
       width = 8, height = 5, bg = "white")





#Average download speed vs Attainment 8 score for both counties in single diagram 
# Clean broadband postcodes
broadband_sub <- broadband %>%
  mutate(shortPostcode = substr(shortpostcode, 1, 3))
# Create house lookup for district
house_lookup <- HousePrices %>%
  mutate( shortPostcode = toupper(gsub(" ", "", substr(postcode, 1, 3)))) %>%
  select(shortPostcode, district) %>%
  distinct()

# Join broadband data with house lookup to assign district
broadband_joined <- broadband_sub %>%
  left_join(house_lookup, by = "shortPostcode") %>%
  filter(!is.na(district))   # remove rows where district is NA
# Calculate average broadband speed by district
broadband_district <- broadband_joined %>%
  group_by(district) %>%
  summarise(avg_speed = mean(avg_download, na.rm = TRUE) )

# Prepare KS4 data
ks4_sub <- ks4_all[, c("ATT8SCR", "PCODE", "TOWN")]
names(ks4_sub)[names(ks4_sub) == "PCODE"] <- "postcode"
ks4_sub$postcode <- gsub(" ", "", ks4_sub$postcode)
# Merge the KS4 data with house price data
house_sub <- HousePrices[, c("price", "postcode", "district", "country")]
house_sub$postcode <- gsub(" ", "", house_sub$postcode)
merged_data <- merge(house_sub, ks4_sub, by = "postcode")
# Calculate attainment score by district
attainment_by_district <- ks4_sub %>%
  group_by(TOWN) %>%
  summarise(att8scr = mean(ATT8SCR, na.rm = TRUE), .groups = "drop")

attainment_by_district$district <- toupper(attainment_by_district$TOWN)

# Merge data with broadband district speeds
merged_data <- left_join(attainment_by_district, broadband_district, by = "district")
# Remove rows with missing or infinite values
merged_data_clean <- merged_data %>%
  filter(!is.na(avg_speed), !is.na(att8scr), is.finite(avg_speed), is.finite(att8scr))

# Add country to the merged data (to be used for coloring and labels)
merged_data_clean <- merged_data_clean %>%
  left_join(house_sub[, c("district", "country")], by = "district")

# Scatter plot with a single regression line and country-based coloring for the points
ggplot(merged_data_clean, aes(x = avg_speed, y = att8scr, color = country)) +
  geom_point(size = 3, alpha = 0.8) +  # Points colored by country
  geom_smooth(method = "lm", se = TRUE, color = "black") +  
  labs(  title = "Average Download Speed vs Attainment 8 Score",
    x = "Average Download Speed (Mbps)", y = "Attainment 8 Score", color = "County" ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 13),
    legend.position = "top"  # Adjust legend position
    )

ggsave("C:/Users/hp/Desktop/DataScienceAssignment/Graphs/LinearModellingGraph/avg_download_speed_vs_attainment8_with_country.png", 
       width = 8, height = 5, bg = "white")

# Linear regression model for AvgDownloadSpeed vs Attainment 8 Score
lm_model <- lm(att8scr ~ avg_speed, data = merged_data_clean)
# Display model summary
summary(lm_model)
# Correlation analysis
merged_data %>%
  summarise(correlation = cor(avg_speed, att8scr, use = "complete.obs"))





#House price vs Drug rates (2023) per 10000 people for both counties in single diagram 
#Ensure 'shortpostcode' is standardized (upper case, no spaces)
house_prices <- house_prices %>%
  mutate(shortpostcode = toupper(trimws(shortpostcode)))
#Clean crime data and extract relevant district information
crime_clean <- crime %>%
  mutate( country = str_to_upper(trimws(region)),  district = str_to_upper(trimws(str_extract(`LSOA name`, "^[^0-9]+"))) )

#Filter crime data for South and West Yorkshire districts
yorkshire_districts <- unique(house_prices$district)
crime_yorkshire <- crime_clean %>%
  filter(district %in% yorkshire_districts, country %in% c("SOUTH YORKSHIRE", "WEST YORKSHIRE"))

#Calculate drug cases per district
crime_summary <- crime_yorkshire %>%
  filter(`Crime type` == "Drugs") %>%
  group_by(country, district) %>%
  summarise(DrugCases = n(), .groups = "drop")

#Load population data (assuming it's cleaned already)
population_clean <- read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Cleaned_Data/towns.csv", show_col_types = FALSE)
#Clean population data and ensure it matches the districts
population_clean <- population_clean %>%
  mutate(  country = str_to_upper(trimws(country)), district = str_to_upper(trimws(district)) ) %>%
  filter(district %in% yorkshire_districts)

#Join drug crimes with population data to calculate drug offense rates
crime_pop <- crime_summary %>%
  inner_join(population_clean, by = c("country", "district")) %>%
  mutate(DrugOffenseRate = (DrugCases / Population2023) * 10000)

#Clean house prices data to remove duplicates
house_prices <- house_prices %>%
  distinct(country, district, .keep_all = TRUE)  # Remove duplicates for unique combinations of country and district

#Merge with house price data
house_prices <- house_prices %>%
  filter(district %in% crime_pop$district)  # Ensure we're only using districts with crime data

merged_crime_price <- house_prices %>%
  inner_join(crime_pop, by = c("country", "district")) %>%
  drop_na(price, DrugOffenseRate)  # Drop rows with missing values

#Create scatter plot with linear trend for House Price vs Drug Offense Rate
ggplot(merged_crime_price, aes(x = price, y = DrugOffenseRate, color = `country`)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = TRUE) +
  labs( title = "House Price vs Drug Offense Rate by County",
    x = "House Price (£)", y = "Drug Offense Rate per 10,000 People", color = "County") +
  theme_minimal()

#Perform Linear Regression for House Price vs Drug Offense Rate
model_crime_price <- lm(DrugOffenseRate ~ price + country, data = merged_crime_price)
summary(model_crime_price)

#Calculate Correlation between House Price and Drug Offense Rate by County
merged_crime_price %>%
  group_by(country) %>%
  summarise(correlation = cor(price, DrugOffenseRate, use = "complete.obs"))

#Save the plot as PNG
ggsave("C:/Users/hp/Desktop/DataScienceAssignment/Graphs/LinearModellingGraph/house_price_vs_drug_offense_rate.png",
       width = 8, height = 5, bg = "white")



