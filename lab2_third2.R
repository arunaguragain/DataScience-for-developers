data(package = "nycflights13")
library(nycflights13)
library(tidyverse)
View(airlines)
View(weather)
View(airports)
View(planes)
View(flights)
dim(flights)

names(flights)
colnames(flights)

select(flights, year, month, day)
select(flights, year:day)
select(flights, -year)
select(flights, -(year:day))

select(flights, starts_with("sched"))
select(flights, ends_with("delay"))
select(flights, contains("arr"))
select(flights, matches(".*_.*_.*")) # regular expression matching
select(flights, matches("^[^_]+_[^_]+$")) 
select(flights, matches("^.*_.*$"))
select(flights, last_col())

dim(flights)
dim(distinct(flights))
distinct(select(flights, month, day))
distinct(flights, month, day) # does the same as line above
