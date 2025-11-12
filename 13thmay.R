library(tidyverse)
mydata = read_csv("C:/Users/hp/Documents/Dataset.csv")
mydata
typeof(mydata)
class(mydata)

anotherdata = read_csv("C:\\Users\\hp\\Downloads\\archive (1)\\Predicting Honeybee Health The Healthy Colony Checklist,Hive Scale and Weather Data\\Hourly_Weather.csv")
anotherdata
View(anotherdata)

ggplot(anotherdata, aes(x=ObsID)) +
  geom_boxplot()


url = "https://raw.githubusercontent.com/fivethirtyeight/data/refs/heads/master/unisex-names/unisex_names_table.csv"
namesdata = read_csv(url)
namesdata
View(arrange(namesdata,gap))

url = "https://raw.githubusercontent.com/fivethirtyeight/data/refs/heads/master/unisex-names/unisex_names_table.csv"
names1data = read_csv(url)
names1data
ggplot(names1data, aes(x=male_share, y=female_share)) +
  geom_boxplot()

ggplot(names1data, aes(x=total)) +
  geom_histogram()