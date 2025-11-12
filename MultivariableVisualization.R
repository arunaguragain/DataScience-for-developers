install.packages("gapminder")
install.packages("gganimate")
install.packages("transformr")

library(gapminder)
library(ggplot2)
library(gganimate)
library(transformr)
library(dplyr)

View(gapminder)

options(scipen = 20)
p = ggplot(gapminder,aes(x = gdpPercap, y = lifeExp, size = pop, colour = continent)) + 
  geom_point(alpha= 0.5)+
  scale_x_log10()+
  scale_size(range = c (2,12), name = "Population")+
  labs(title = 'Year: {frame_time}', 
       x = 'GDP per capita (log scale)',
       y = 'Life Expectancy', 
       colour = 'continent')+
  theme_minimal()+
  transition_time(year)+ 
  ease_aes('linear')
animate(p , duration = 20 , fps= 20, width = 800, height = 600, renderer = gifski_renderer())
p