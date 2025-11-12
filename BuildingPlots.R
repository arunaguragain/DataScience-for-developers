library(tidyverse)
library(ISLR) # you might also need install.packages("ISLR")
credit = as_tibble(Credit)
ggplot(credit, aes(x=Income,y=Balance)) +
  geom_point()

ggplot(credit) +
  geom_point(aes(x=Income,y=Balance,colour=Student)) +
  scale_colour_discrete() +      #it is for assigning the color to the categorical variable
  labs(title="Balance vs Income ",   #labs is label 
       x = "Income ($000)",
       y = "Balance ($)")

View(credit)

ggplot(credit) +
  geom_point(aes(x=Income,y=Balance)) +
  scale_x_continuous(limits=c(-100,250))+   #setting up the value limit x ko thau ma y rakhne for the y axis 
  labs(title="Balance vs Income ",   #labs is label 
          x = "Income ($000)",
          y = "Balance ($)")

d = ggplot(mpg, aes(fl))
d = d + geom_bar()
d = d + coord_flip()
d

library(gapminder)
c = ggplot(gapminder, aes(lifeExp))
c = c + geom_histogram()
c


c = ggplot(gapminder, aes(x=year, y= continent))
c = c + geom_boxplot()
c