library(tidyverse)    # Loading library

# Loading all housing data and defining the column names 
HousePrices2021 = read_csv("C:\\Users\\hp\\Desktop\\DataScienceAssignment\\Obtained_Data\\House_Pricing\\pp-2021.csv")
colnames(HousePrices2021)
colnames(HousePrices2021) = c("transaction_id", "price", "date_of_transfer", "postcode", "property_type", 
                              "is_new_build", "tenure_type", "address_line", "secondary_line", "street", "locality", 
                              "town", "district", "country", "category_type", "record_status")

HousePrices2022 = read_csv("C:\\Users\\hp\\Desktop\\DataScienceAssignment\\Obtained_Data\\House_Pricing\\pp-2022.csv")
colnames(HousePrices2022) = c("transaction_id", "price", "date_of_transfer", "postcode","property_type", 
                              "is_new_build", "tenure_type", "address_line", "secondary_line", "street", "locality", 
                              "town", "district", "country", "category_type", "record_status")

HousePrices2023 = read_csv("C:\\Users\\hp\\Desktop\\DataScienceAssignment\\Obtained_Data\\House_Pricing\\pp-2023.csv")
colnames(HousePrices2023) = c("transaction_id", "price", "date_of_transfer", "postcode", "property_type", 
                              "is_new_build", "tenure_type", "address_line", "secondary_line", "street", "locality",
                              "town", "district", "country", "category_type", "record_status")

HousePrices2024 = read_csv("C:\\Users\\hp\\Desktop\\DataScienceAssignment\\Obtained_Data\\House_Pricing\\pp-2024.csv")
colnames(HousePrices2024) = c("transaction_id", "price", "date_of_transfer", "postcode", "property_type",
                              "is_new_build", "tenure_type", "address_line","secondary_line", "street", "locality", 
                              "town", "district", "country", "category_type", "record_status")

# Merging all House Price Data by matching on "transaction_id" or other identifiers
HousePrices = bind_rows(HousePrices2021, HousePrices2022, HousePrices2023, HousePrices2024)
# Remove duplicates based on transaction_id to keep unique records
HousePrices = distinct(HousePrices, transaction_id, .keep_all = TRUE)


# Filter for South and West Yorkshire and clean the data
cleanHousePrices = HousePrices %>%
  filter(country %in% c("SOUTH YORKSHIRE", "WEST YORKSHIRE")) %>%
  mutate(shortpostcode = sub(" .*", "", postcode)) %>%
  mutate(year = substring(date_of_transfer, 1, 4)) %>%
  arrange(country) %>%
  select(postcode, shortpostcode, price, year, property_type, country, district, town)

# Ensure 'price' is numeric (in case it's read as character)
cleanHousePrices$price = as.numeric(cleanHousePrices$price)

# Check for any missing values in 'price' and remove rows with missing prices
cleanHousePrices = cleanHousePrices %>%
  filter(!is.na(price))  # Remove rows with missing 'price'
# Convert 'year' to numeric explicitly (in case it's read as a character)
cleanHousePrices$year = as.numeric(cleanHousePrices$year)
# Check if there are any missing values in the 'year' column and remove rows with missing 'year'
cleanHousePrices = cleanHousePrices %>%
  filter(!is.na(year))  # Remove rows with missing 'year'

# Identify and remove outliers using IQR method
Q1 = quantile(cleanHousePrices$price, 0.25)
Q3 = quantile(cleanHousePrices$price, 0.75)
IQR_value = Q3 - Q1
lower_threshold = Q1 - 1.5 * IQR_value
upper_threshold = Q3 + 1.5 * IQR_value
cleanHousePrices = cleanHousePrices %>%
  filter(price >= lower_threshold & price <= upper_threshold)

# Saving the cleaned data set in csv file 
write.csv(cleanHousePrices, "C:/Users/hp/Desktop/DataScienceAssignment/Cleaned_Data/cleanHousePrices.csv")

# Checking the first 10 rows of the cleaned dataset
head(cleanHousePrices, 10)



PopulationData = read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Obtained_Data/Population2011_1656567141570.csv")
PopulationData = PopulationData %>%  
  mutate(shortpostcode =  sub(" .*", "", Postcode)) %>% 
  group_by(shortpostcode) %>%
  summarise_at(vars(Population), list(Population2011 = sum)) %>% 
  mutate(Population2012 = 1.00695353132322269 * Population2011) %>%
  mutate(Population2013 = 1.00669740535540783 * Population2012) %>%
  mutate(Population2014 = 1.00736463978721671 * Population2013) %>%
  mutate(Population2015 = 1.00792367505802859 * Population2014) %>%
  mutate(Population2016 = 1.00757874492811929 * Population2015) %>%
  mutate(Population2017 = 1.00679374473924223 * Population2016) %>%
  mutate(Population2018 = 1.00605929132212552 * Population2017) %>%
  mutate(Population2019 = 1.00561255390388033 * Population2018) %>%
  mutate(Population2020 = 1.00561255390388033 * Population2019) %>%
  mutate(Population2021 = 1.005425 * Population2020) %>%
  mutate(Population2022 = 1.004920 * Population2021) %>%
  mutate(Population2023 = 1.004510 * Population2022) %>%
  mutate(Population2024 = 1.004220 * Population2023) %>% 
  distinct(shortpostcode, .keep_all = TRUE) %>% 
select(shortpostcode,Population2021,Population2022,Population2023,Population2024)
Towns = HousePrices %>%
  filter(country=="SOUTH YORKSHIRE"|country=="WEST YORKSHIRE") %>% 
  mutate(shortpostcode = sub(" .*", "", postcode)) %>% 
  left_join(PopulationData,by = "shortpostcode") %>% 
  select(shortpostcode,town,district,country,Population2021,Population2022,Population2023,Population2024) %>% 
  group_by(shortpostcode) %>% 
  filter(row_number()==1) %>% 
  arrange(country)
write.csv(Towns, "C:/Users/hp/Desktop/DataScienceAssignment/Cleaned_Data/Towns.csv")



PostcodeLSOA = read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Obtained_Data/Postcode to LSOA.csv")
PostcodeLSOA_cleaned = PostcodeLSOA %>%
  rename(
    postcode = pcds,         # Full postcode
    lsoa_code = lsoa11cd,    # LSOA code
    lsoa_name = lsoa11nm     # LSOA name
  ) %>%
  mutate(postcode = str_trim(postcode)) %>%  # Remove extra spaces
  filter(!is.na(postcode) & postcode != "") %>%  # Remove blanks
  distinct()  # Keep unique rows only
write.csv(PostcodeLSOA_cleaned, "C:/Users/hp/Desktop/DataScienceAssignment/Cleaned_Data/PostcodeLSOA_cleaned.csv")



# Loading the broadband performance data set
Broadband_performance = read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Obtained_Data/Broadband _Speed/201805_fixed_pc_performance_r03.csv")
colnames(Broadband_performance)  # View column names

# Selecting useful columns for broadband performance data
Broadband_performance_cleaned = Broadband_performance %>%
  select(postcode = `postcode`, 
         avg_download = `Average download speed (Mbit/s)`, avg_upload = `Average upload speed (Mbit/s)`) %>%
  mutate(shortpostcode = str_trim(substr(postcode, 1, 3))) %>%
  distinct(shortpostcode, .keep_all = TRUE)  # Ensure no duplicate postcodes

# Grouping and summarizing by shortpostcode (averaging the download and upload speeds)
Broadband_performance_cleaned = Broadband_performance_cleaned %>%
  group_by(shortpostcode) %>%
  summarise(avg_download = mean(avg_download, na.rm = TRUE),  avg_upload = mean(avg_upload, na.rm = TRUE))

# Loading the broadband coverage data set
Broadband_coverage = read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Obtained_Data/Broadband _Speed/201809_fixed_pc_coverage_r01.csv")
colnames(Broadband_coverage)  # View column names

# Selecting useful columns for broadband coverage data
Broadband_coverage_cleaned = Broadband_coverage %>%
  select(postcode = postcode,  superfast = "SFBB availability (% premises)", ultrafast = "UFBB availability (% premises)", 
         fttp = "FTTP availability (% premises)") %>%
  mutate(shortpostcode = str_trim(substr(postcode, 1, 3))) %>%
  distinct(shortpostcode, .keep_all = TRUE)  # Ensure no duplicate postcodes

# Grouping and summarizing by shortpostcode (averaging the coverage percentages)
Broadband_coverage_cleaned = Broadband_coverage_cleaned %>%
  group_by(shortpostcode) %>%
  summarise(superfast = mean(superfast, na.rm = TRUE), ultrafast = mean(ultrafast, na.rm = TRUE),  fttp = mean(fttp, na.rm = TRUE))

# Merging broadband speed and coverage datasets on shortpostcode
Broadband_cleaned = Broadband_performance_cleaned %>%
  left_join(Broadband_coverage_cleaned, by = "shortpostcode")

# Handling any remaining missing data (if any) by imputing with the mean
Broadband_cleaned = Broadband_cleaned %>%
  mutate(
    avg_download = ifelse(is.na(avg_download), mean(avg_download, na.rm = TRUE), avg_download),
    avg_upload = ifelse(is.na(avg_upload), mean(avg_upload, na.rm = TRUE), avg_upload),
    superfast = ifelse(is.na(superfast), mean(superfast, na.rm = TRUE), superfast),
    ultrafast = ifelse(is.na(ultrafast), mean(ultrafast, na.rm = TRUE), ultrafast),
    fttp = ifelse(is.na(fttp), mean(fttp, na.rm = TRUE), fttp)
  )

# Remove rows where postcodes or performance data are still NA
Broadband_cleaned = Broadband_cleaned %>%
  drop_na(shortpostcode, avg_download, avg_upload, superfast, ultrafast, fttp)

# Save the merged and cleaned dataset
write.csv(Broadband_cleaned, "C:/Users/hp/Desktop/DataScienceAssignment/Cleaned_Data/Broadband_Cleaned.csv")

colnames(Broadband_cleaned)

crime_base = "C:/Users/hp/Desktop/DataScienceAssignment/Obtained_Data/Crime Dataset"
files = list.files(crime_base, pattern = "\\.csv$", full.names = TRUE)
crime_all = map_df(files, function(f) {
  df = read_csv(f, show_col_types = FALSE)
  # Extract month and region from filename
  month = str_extract(basename(f), "^\\d{4}-\\d{2}")
  region = ifelse(str_detect(tolower(f), "south"), "South Yorkshire", "West Yorkshire")
  df = df %>%
    mutate(month = month, region = region)
  return(df)
})

# Select and clean needed columns
crime_clean = crime_all %>%
  select(
    month,region,`Crime ID`,Month,`Reported by`,`Falls within`,
    Longitude, Latitude,`LSOA name`,`Crime type` ) %>%
  drop_na()
# Write cleaned data to CSV
write.csv(crime_clean, "C:/Users/hp/Desktop/DataScienceAssignment/Cleaned_Data/cleanCrime.csv")





ks4_2021 <- read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Obtained_Data/School dataset/2021-2022/england_ks4final.csv") %>%
  mutate(year = 2021)
ks4_2022 <- read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Obtained_Data/School dataset/2022-2023/england_ks4final.csv") %>%
  mutate(year = 2022)
ks4_2023 <- read_csv("C:/Users/hp/Desktop/DataScienceAssignment/Obtained_Data/School dataset/2023-2024/england_ks4final.csv") %>%
  mutate(year = 2023)

# Select relevant columns
relevant_cols <- c("SCHNAME", "URN", "TOWN", "PCODE", 
                   "P8MEA", "P8CILOW", "P8CIUPP", 
                   "ATT8SCR", "PTL2BASICS_94", "PTL2BASICS_95",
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


ks4_cleaned <- ks4_all %>%
  group_by(URN, SCHNAME, TOWN, PCODE) %>%
  summarise(
    avg_P8MEA = mean(P8MEA, na.rm = TRUE),
    avg_ATT8SCR = mean(ATT8SCR, na.rm = TRUE),
    avg_PTL2BASICS_94 = mean(PTL2BASICS_94, na.rm = TRUE),
    .groups = "drop"
  )


write_csv(ks4_cleaned, "C:/Users/hp/Desktop/DataScienceAssignment/Cleaned_Data/schoolCleaned.csv")
