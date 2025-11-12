library(tidyverse)
library(rvest)     # package is used for web scraping. It allows R to read and parse html from web pages
library(stringr)   # provides consistent functions for pattern matching and regular expression as this package is used for string manipulation
library(tidyr)     # it reshapes and tides/cleans the data. It helps you to move columns into rows, separate or combine columns.
library(lubridate) # this is a package to work with dates and time, this package makes it easy to convert dates, calculate differences and extract date parts like week, day or month

url = "http://espn.go.com/nfl/superbowl/history/winners"
page = read_html(url)
page

sb_table = html_nodes(page, 'table')
sb = html_table(sb_table)[[1]]
sb

url = "https://en.wikipedia.org/wiki/List_of_fastest-grossing_films"
page = read_html(url)
page 

flim_table = html_nodes(page, 'table')
flim_table = html_table(flim_table[[2]])
flim_table

sb = sb[c(-1,-2),]
names(sb) = c("number", "date", "site", "result")
sb = as_tibble(sb)
sb

sb = mutate(sb,number=1:nrow(sb)) 
sb

sb = mutate(sb,date=mdy(date))
sb

sb = separate(sb,site,c("stadium","city",NA),sep='[()]')
sb

sb = separate(sb,result,c("winner","loser"),sep=', ')
sb


pattern = ' \\d+$'   # \\d it means one or more digit
separate(sb,result,c("winner","loser"),sep=', ') %>%
  mutate(winnerscore=as.numeric(str_extract(winner,pattern))) %>%
  mutate(winner=gsub(pattern,"",winner))  %>%  #gsub le hateko kura ma empty space rakhcha
  mutate(loserscore=as.numeric(str_extract(loser,pattern))) %>%
  mutate(loser=gsub(pattern,"",loser))   #gsub le hateko kura ma empty space rakhcha


# Pipe
pattern = ' \\d+$'
sb %>%
  mutate(number=1:nrow(sb)) %>%
  mutate(date=mdy(date)) %>%
  separate(site,c("stadium","city",NA),sep='[()]') %>%
  separate(result,c("winner","loser"),sep=', ') %>%
  mutate(winnerscore=as.numeric(str_extract(winner,pattern))) %>%
  mutate(winner=gsub(pattern,"",winner))


pattern = ' \\d+$' #one or more digits
sb%>%
  mutate(winnerscore=as.numeric(str_extract(winner,pattern))) %>% 
  mutate(winner=gsub(pattern,"",winner)) %>% 
  mutate(loserscore=as.numeric(str_extract(loser,pattern))) %>% 
  mutate(loser=gsub(pattern,"",loser)) %>% 
  mutate(marginofwin = winnerscore - loserscore) %>% 
  ggplot(aes(x=date, y=marginofwin))+
  geom_point()


