library(tidyverse)

data=mtcars
View(data)
dim(data)

#convert row names to proper column if needed
data = as_tibble(data, rownames = "Cars_name")
View(data)
dim(data)

head(data, 20)
tail(data)

data[3]

data[,3]

data[3,5]
 
data$mpg     #$ use garepaxi vector ma change vayera janxa
select(data, mpg)

data[,"mpg"]

install.packages("nycflights13") 

