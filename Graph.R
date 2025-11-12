# Load required libraries
library(tidyverse)
library(lubridate)
library(fmsb)      # for radar charts
library(stringr)
library(ggplot2)

# Summary statistics for House Prices
summary(cleanHousePrices)

#1 Line Graph for Average House Prices (2021-2024) for both counties and districts
a1 = ggplot(cleanHousePrices, aes(x = year, y = price, color = district, group = district)) +
  stat_summary(fun = mean, geom = "line") + # Use stat_summary to calculate mean
  labs(
    title = "Average House Prices from 2021-2024 for South Yorkshire and West Yorkshire by District",
    x = "Year", 
    y = "Average Price (£)",
    color = "District"
  ) +
  theme_minimal() +
  theme(
    legend.title = element_blank(), # Remove legend title for clarity
    axis.text.x = element_text(angle = 45, hjust = 1)  # Rotate x-axis labels for better readability
  ) +
  facet_wrap(~country)  # Separate lines for South Yorkshire and West Yorkshire
print(a1)
ggsave("C:/Users/hp/Desktop/DataScienceAssignment/Graphs/HousePriceGraph/average_house_prices_linegraph.png", plot = a1,
       width = 8, height = 6, dpi = 300, bg = "white")




#2 Bar Chart for Average House Prices in 2023 by District with improvements
a2 = ggplot(cleanHousePrices %>% filter(year == 2023), aes(x = district, y = price, fill = country)) +
  geom_bar(stat = "summary", fun = "mean", show.legend = TRUE) +
  labs(
    title = "Average House Prices by District in 2023",
    x = "District", 
    y = "Average Price (£)",
    fill = "County"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 8),  # Rotate x-axis labels and reduce font size
    axis.text.y = element_text(size = 10),  # Adjust y-axis label size if needed
    plot.margin = margin(10, 10, 10, 30)  # Add margin to make room for labels
  )
print(a2)
ggsave("C:/Users/hp/Desktop/DataScienceAssignment/Graphs/HousePriceGraph/average_house_prices_barchart.png", plot = a2, 
       width = 8, height = 6, dpi = 300, bg = "white")




#3 Boxplot for Average House Prices for South Yorkshire
a3 = ggplot(cleanHousePrices %>% filter(country == "SOUTH YORKSHIRE"), aes(x = district, y = price, fill = district)) +
  geom_boxplot() +
  labs(
    title = "Average House Price Distribution by District in South Yorkshire",
    x = "District", 
    y = "Price (£)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1),  # Rotate x-axis labels for better readability
    legend.title = element_blank()  # Remove legend title for clarity
  )
print(a3)
ggsave("C:/Users/hp/Desktop/DataScienceAssignment/Graphs/HousePriceGraph/south_average_house_prices_boxplot.png", plot = a3, 
       width = 8, height = 6, dpi = 300, bg = "white")



#4 Boxplot for Average House Prices for West Yorkshire
a4 = ggplot(cleanHousePrices %>% filter(country == "WEST YORKSHIRE"), aes(x = district, y = price, fill = district)) +
  geom_boxplot() +
  labs(
    title = "Average House Price Distribution by District in West Yorkshire",
    x = "District", 
    y = "Price (£)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1),  # Rotate x-axis labels for better readability
    legend.title = element_blank()  # Remove legend title for clarity
  )
print(a4)
ggsave("C:/Users/hp/Desktop/DataScienceAssignment/Graphs/HousePriceGraph/west_average_house_prices_boxplot.png", plot = a4, 
       width = 8, height = 6, dpi = 300, bg = "white")




# Merging Broadband data with Towns dataset on shortpostcode
Broadband_with_town <- Broadband_cleaned %>%
  left_join(Towns %>% select(shortpostcode, district, country, town), by = "shortpostcode")
# Filter data for South Yorkshire and West Yorkshire
south_yorkshire_data <- Broadband_with_town %>%
  filter(country == "SOUTH YORKSHIRE")
west_yorkshire_data <- Broadband_with_town %>%
  filter(country == "WEST YORKSHIRE")
#1 Boxplot for South Yorkshire (Average Download Speed by District)
b1 = ggplot(south_yorkshire_data, aes(x = district, y = avg_download, fill = district)) +
  geom_boxplot() +
  labs(title = "Average Download Speed (Mbps) by District in South Yorkshire", 
       x = "District", y = "Average Download Speed (Mbps)") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))
print(b1)
ggsave("C:/Users/hp/Desktop/DataScienceAssignment/Graphs/BroadbandGraph/south_average_download_speed_boxplot.png", 
       plot = b1, width = 8, height = 6, dpi = 300, bg = "white")


#2 Boxplot for West Yorkshire (Average Download Speed by District)
b2 = ggplot(west_yorkshire_data, aes(x = district, y = avg_download, fill = district)) +
  geom_boxplot() +
  labs(title = "Average Download Speed (Mbps) by District in West Yorkshire", 
       x = "District", y = "Average Download Speed (Mbps)") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))
print(b2)
ggsave("C:/Users/hp/Desktop/DataScienceAssignment/Graphs/BroadbandGraph/west_average_download_speed_boxplot.png", 
       plot = b2, width = 8, height = 6, dpi = 300, bg = "white")



#3 Barchart for South Yorkshire
b3 =ggplot(south_yorkshire_data, aes(x = district, y = avg_download, fill = district)) +
  geom_bar(stat = "identity") +  # bar chart for average download speeds
  labs(
    title = "Average Download Speed (Mbps) by District in South Yorkshire", 
    x = "Town", 
    y = "Average Download Speed (Mbps)"
  ) +
  theme_minimal()+
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 8),  # Rotate x-axis labels and reduce font size
    axis.text.y = element_text(size = 10),  # Adjust y-axis label size if needed
    plot.margin = margin(10, 10, 10, 30)  # Add margin to make room for labels
  )
print(b3)
ggsave("C:/Users/hp/Desktop/DataScienceAssignment/Graphs/BroadbandGraph/south_average_download_speed_barchart.png", 
       plot = b3, width = 8, height = 6, dpi = 300, bg = "white")



#4 Barchart for West Yorkshire
b4  = ggplot(west_yorkshire_data, aes(x = district, y = avg_download, fill = district)) +
  geom_bar(stat = "identity") +  # bar chart for average download speeds
  labs(
    title = "Average Download Speed (Mbps) by District in West Yorkshire", 
    x = "Town", 
    y = "Average Download Speed (Mbps)"
  ) +
  theme_minimal()+
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 8),  # Rotate x-axis labels and reduce font size
    axis.text.y = element_text(size = 10),  # Adjust y-axis label size if needed
    plot.margin = margin(10, 10, 10, 30)  # Add margin to make room for labels
  )
print(b4)
ggsave("C:/Users/hp/Desktop/DataScienceAssignment/Graphs/BroadbandGraph/west_average_download_speed_barchart.png", 
       plot = b4, width = 8, height = 6, dpi = 300, bg = "white")




# Extract District from LSOA name
crime_clean = crime_clean %>%
  mutate(District = sub(" .*", "", `LSOA name`))

# 1. Boxplot: Monthly Drug Offense Counts by District (South Yorkshire)
drug_data = crime_clean %>%
  filter(`Crime type` == "Drugs") 

south_drug_monthly = drug_data %>%
  group_by(region, District, month) %>%
  summarise(DrugOffenseRate = n(), .groups = "drop") %>%
  filter(region == "South Yorkshire", District %in% c("Barnsley", "Doncaster", "Rotherham", "Sheffield"))

p1 = ggplot(south_drug_monthly, aes(x = District, y = DrugOffenseRate)) +
  geom_boxplot(fill = "skyblue") +
  labs(title = "Monthly Drug Offense Counts by District (South Yorkshire)",
       x = "District", y = "Drug Offense Count per Month") +
  theme_minimal()

print(p1)
ggsave("C:/Users/hp/Desktop/DataScienceAssignment/Graphs/CrimeGraph/south_drug_boxplot.png", plot = p1, width = 8, 
       height = 6, dpi = 300, bg = "white")


# 2. Boxplot: Monthly Drug Offense Counts by District (West Yorkshire)
drug_monthly_west = drug_data %>%
  group_by(region, District, month) %>%
  summarise(DrugOffenseRate = n(), .groups = "drop") %>%
  filter(region == "West Yorkshire", 
         District %in% c("Leeds", "Bradford", "Calderdale", "Kirklees", "Wakefield"))

p2 = ggplot(drug_monthly_west, aes(x = District, y = DrugOffenseRate)) +
  geom_boxplot(fill = "orange") +
  labs(title = "Monthly Drug Offense Counts by District (West Yorkshire)",
       x = "District", y = "Drug Offense Count per Month") +
  theme_minimal()

print(p2)
ggsave("C:/Users/hp/Desktop/DataScienceAssignment/Graphs/CrimeGraph/west_drug_boxplot.png", 
       plot = p2, width = 8, height = 6, dpi = 300, bg = "white")


# 3. Radar chart: Vehicle Crime Rate by District (West Yorkshire, June 2023)
districts_of_interest = c("Leeds", "Bradford", "Wakefield", "Kirklees", "Calderdale")

veh_data = crime_clean %>%
  filter(region == "West Yorkshire",
         `Crime type` == "Vehicle crime",
         month == "2023-06",
         District %in% districts_of_interest)

veh_counts = veh_data %>%
  group_by(District) %>%
  summarise(VehicleCrimeRate = n(), .groups = "drop") %>%
  arrange(District)

# Prepare radar chart data (max, min, actual)
max_val = max(veh_counts$VehicleCrimeRate)
max_row = as.data.frame(t(rep(max_val, nrow(veh_counts))))
min_row = as.data.frame(t(rep(0, nrow(veh_counts))))
data_row = as.data.frame(t(veh_counts$VehicleCrimeRate))

colnames(max_row) = veh_counts$District
colnames(min_row) = veh_counts$District
colnames(data_row) = veh_counts$District

radar_data = rbind(max_row, min_row, data_row)

png("C:/Users/hp/Desktop/DataScienceAssignment/Graphs/CrimeGraph/vehicle_crime_rate_radar.png",  
    width = 1200, height = 1200, bg = "white")
# View in RStudio Plots Pane
radarchart(radar_data,
           axistype = 1,
           pcol = "blue",
           pfcol = scales::alpha("skyblue", 0.4),
           plwd = 2,
           cglcol = "grey", 
           cglty = 1, axislabcol = "grey",
           caxislabels = seq(0, max_val, length.out = 5),
           cglwd = 1.8,  
           vlcex = 2.0,
           title = "Vehicle Crime Rate by District (West Yorkshire, June 2023),", cex.main = 2.5)
dev.off()


# 4. Pie chart: Robbery Rate by District (West Yorkshire, June 2023)
robbery_counts <- crime_clean %>%
  filter(region == "West Yorkshire", `Crime type` == "Robbery", month == "2023-06") %>%
  group_by(District) %>%
  summarise(RobberyCount = n())

robbery_counts = robbery_counts %>%
  mutate( percentage = RobberyCount / sum(RobberyCount), label = paste0(round(percentage * 100, 1), "%"))

p3 = ggplot(robbery_counts, aes(x = "", y = RobberyCount, fill = District)) +
  geom_bar(width = 1, stat = "identity", color = "white") +
  coord_polar("y", start = 0) +
  geom_text(aes(label = label),   position = position_stack(vjust = 0.5),  color = "black",   size = 3.5) +
  labs( title = "Robbery Rate by District (West Yorkshire, June 2023)",
    fill = "District") +
  theme_void() +
  theme(plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),legend.position = "right")

print(p3)
ggsave("C:/Users/hp/Desktop/DataScienceAssignment/Graphs/CrimeGraph/
       Robbery_Rate_by_District_West_Yorkshire_with_percent_and_legend.png", 
       plot = p3, width = 8, height = 6, dpi = 300, bg = "white")


# 5.Line chart: Drug Offense Rates per 10,000 People (All Years)
# Create static population lookup table
pop_lookup = expand.grid(county = c("West Yorkshire", "South Yorkshire"), year = c(2022, 2023, 2024)) %>%
  mutate(population = if_else(county == "West Yorkshire", 2300000, 1400000))

# Summarise yearly drug offenses and calculate per 10k rates
drug_yearly = crime_clean %>%
  filter(`Crime type` == "Drugs") %>%
  mutate(year = year(ym(month))) %>%
  group_by(region, year) %>%  # use `region` not `county` unless renamed
  summarise(offenses = n(), .groups = "drop") %>%
  left_join(pop_lookup, by = c("region" = "county", "year")) %>%
  mutate(rate_per_10k = (offenses / population) * 10000)

# Plot the corrected line chart
p4 = ggplot(drug_yearly, aes(x = year, y = rate_per_10k, color = region)) +
  geom_line(linewidth = 1.5) +
  geom_point(size = 3) +
  labs(  title = "Drug Offense Rates per 10,000 People (All Years)",
    x = "Year", y = "Rate per 10,000 Population", color = "County" ) +
  theme_minimal()
print(p4)

ggsave("C:/Users/hp/Desktop/DataScienceAssignment/Graphs/CrimeGraph/drug_offense_rate_per_10000.png",
       plot = p4, width = 8, height = 6, dpi = 300, bg = "white")

#  Clean and join postcode columns
ks4_clean <- ks4_summary %>%
  mutate(PCODE = str_replace_all(toupper(PCODE), " ", ""))
postcode_lsoa <- PostcodeLSOA_cleaned %>%
  mutate(postcode = str_replace_all(toupper(postcode), " ", ""))
ks4_with_district <- ks4_clean %>%
  left_join(postcode_lsoa, by = c("PCODE" = "postcode"))

# Filter by South Yorkshire
south_yorkshire_districts <- c("Barnsley", "Doncaster", "Rotherham", "Sheffield")
ks4_south_yorkshire <- ks4_with_district %>%
  filter(ladnm %in% south_yorkshire_districts) %>%
  rename(urn = URN,school_name = SCHNAME,town = TOWN,postcode = PCODE,
    avg_progress8 = avg_P8MEA, avg_att8 = avg_ATT8SCR,
    pct_l2basics = avg_PTL2BASICS_94, district = ladnm) %>%
  filter(!is.na(avg_att8)) %>%  # Remove rows with NA in 'avg_att8'
  mutate(district = as.factor(district))  # Convert district to factor

#  Boxplot: South Yorkshire
x1 = ggplot(ks4_south_yorkshire, aes(x = district, y = avg_att8, fill = district)) +
  geom_boxplot() +
  labs(
    title = "Average Attainment 8 Score (2022) - South Yorkshire",
    x = "District",
    y = "Average Attainment 8 Score"
  ) +
  theme_minimal() +
  theme(legend.position = "none", plot.title = element_text(hjust = 0.5, face = "bold"))
print(x1)
# Save the plot
ggsave("C:/Users/hp/Desktop/DataScienceAssignment/Graphs/SchoolGraph/Average_Attainment8Score(2022)South_Boxplot.png", 
       plot = x1, width = 8, height = 6, dpi = 300, bg = "white")



#  Filter by West Yorkshire
west_yorkshire_districts <- c("Bradford", "Calderdale", "Kirklees", "Leeds", "Wakefield")
ks4_west_yorkshire <- ks4_with_district %>%
  filter(ladnm %in% west_yorkshire_districts) %>%
  rename(urn = URN,school_name = SCHNAME,town = TOWN,
    postcode = PCODE,avg_progress8 = avg_P8MEA,avg_att8 = avg_ATT8SCR,
    pct_l2basics = avg_PTL2BASICS_94,district = ladnm) %>%
  filter(!is.na(avg_att8)) %>%  # Remove rows with NA in 'avg_att8'
  mutate(district = as.factor(district))  # Convert district to factor

#  Boxplot: West Yorkshire
x2 = ggplot(ks4_west_yorkshire, aes(x = district, y = avg_att8, fill = district)) +
  geom_boxplot() +
  labs(
    title = "Average Attainment 8 Score (2022) - West Yorkshire",
    x = "District",
    y = "Average Attainment 8 Score") +
  theme_minimal() +
  theme(legend.position = "none", plot.title = element_text(hjust = 0.5, face = "bold"))
print(x2)
# Save the plot
ggsave("C:/Users/hp/Desktop/DataScienceAssignment/Graphs/SchoolGraph/Average_Attainment8Score(2022)West_Boxplot.png",
       plot = x2, width = 8, height = 6, dpi = 300, bg = "white")


# Line Graph: Attainment 8 vs Year vs District
selected_districts <- c(south_yorkshire_districts, west_yorkshire_districts)
ks4_selected <- ks4_with_district %>%
  filter(ladnm %in% selected_districts) %>%
  rename(district = ladnm )

ks4_all_clean <- ks4_all %>%
  mutate(PCODE = str_replace_all(toupper(PCODE), " ", "")) %>%
  left_join(postcode_lsoa, by = c("PCODE" = "postcode")) %>%
  filter(ladnm %in% selected_districts) %>%
  rename( district = ladnm )

att8_by_year_district <- ks4_all_clean %>%
  group_by(year, district) %>%
  summarise(mean_att8 = mean(ATT8SCR, na.rm = TRUE), .groups = "drop")

att8_by_year_district <- att8_by_year_district %>%
  mutate(year = as.integer(year))

# Line Graph
x3 = ggplot(att8_by_year_district, aes(x = year, y = mean_att8, color = district)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  labs( title = "Attainment 8 Score Over Years (South & West Yorkshire Districts)",  x = "Year",
        y = "Mean Attainment 8 Score",color = "District" ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))

print(x3)

# Save the line plot to a file
ggsave("C:/Users/hp/Desktop/DataScienceAssignment/Graphs/SchoolGraph/Attainment8Score_Over+Years2021_2024_linegraph.png",
       plot = x3, width = 8, height = 6, dpi = 300, bg = "white")

