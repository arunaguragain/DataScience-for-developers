library(tidyverse)

# Anscombe's quartet
# first dataset given by columns 1 and 5
x = anscombe[,1]
print(x)
y = anscombe[,5]
print((y))
summary(x)
sd(x)
summary(y)
sd(y)
cor(x,y)

ggplot(NULL,aes(x=x,y=y)) +
  geom_point()

# Anscombe's quartet
# second dataset given by columns 2 and 6
x = anscombe[,2]
y = anscombe[,6]
cor(x,y)

ggplot(NULL,aes(x=x,y=y)) +
  geom_point()

x = anscombe[,3]
y = anscombe[,7]
cor(x,y)

ggplot(NULL,aes(x=x,y=y)) +
  geom_point()

x = anscombe[-3,2]
y = anscombe[-3,6]
cor(x,y)

ggplot(NULL,aes(x=x,y=y)) +
  geom_point()

x = anscombe[,4]
y = anscombe[,8]
cor(x,y)

ggplot(NULL,aes(x=x,y=y)) +
  geom_point()

library(gapminder)                                 #bivariate visualization with multivariate incoding 
ggplot(gapminder, aes(x=gdpPercap, y=lifeExp)) +
  geom_point(aes(colour=continent))

gapminder %>%
  filter(year==2007) %>%
  group_by(continent) %>%
  summarise(num_countries=n_distinct(country),
            r=cor(gdpPercap,lifeExp)) 

gapminder%>% 
  filter(year==2007) %>%
  ggplot(aes(x=gdpPercap, y= lifeExp)) +
  geom_point(aes(colour=continent))


install.packages("ISLR")
library(ISLR)
credit = as_tibble(Credit)
credit = select(credit,Balance,Limit,Income)
summary(credit)

ggplot(credit, aes(x=Balance, y=Limit)) +
  geom_point()
cor(credit$Balance,credit$Limit)

install.packages("GGally")
library(GGally)
ggscatmat(select(credit,Balance,Limit,Income))
