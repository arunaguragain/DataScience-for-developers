library(tidyverse)
# Anscombe's quartet (first dataset)
x = anscombe[,1]
y = anscombe[,5]
ggplot(NULL,aes(x=x,y=y)) +
  geom_point()

a = 2.0
b = 0.7
residuals = y-(a+b*x)
residuals
ggplot(NULL,aes(x=x,y=y)) +
  geom_point() +
  geom_abline(slope=b,intercept=a)

b = sum((x-mean(x))*(y-mean(y)))/sum((x-mean(x))^2)
a = mean(y)-b*mean(x)
residuals = (a+b*x)-y
ggplot(NULL,aes(x=x,y=y)) +
  geom_point(shape=4,size=10) +
  geom_abline(intercept=a,slope=b) +
  geom_rect(aes(xmin=x,xmax=x+residuals,
                ymin=y,ymax=y+residuals),
            fill="green",alpha=0.5) +
  coord_fixed() +
  xlim(3,17) +
  ylim(3,12)
SSR = sum(residuals^2)
SSR

b = sum((x-mean(x))*(y-mean(y)))/sum((x-mean(x))^2)
b
a = mean(y)-b*mean(x)
a

summary(cars)
x = cars$speed
y = cars$dist
ggplot(NULL,aes(x=x,y=y)) +
  geom_point() +
  labs(title="Distance Vs Speed ",   #labs is label 
       x = "Speed",
       y = "Distance")

cor(x,y)

b = sum((x-mean(x))*(y-mean(y)))/sum((x-mean(x))^2)
a = mean(y)-b*mean(x)
residuals = (a+b*x)-y
ggplot(NULL,aes(x=x,y=y)) +
  geom_point() +
  labs(title="Distance Vs Speed ",   #labs is label 
       x = "Speed",
       y = "Distance")+
  geom_abline(intercept=a,slope=b) +
  geom_rect(aes(xmin=x,xmax=x+residuals,
                ymin=y,ymax=y+residuals),
            fill="green",alpha=0.5) 
SSR = sum(residuals^2)
SSR

library(gapminder)
x = gapminder$gdpPercap
y = gapminder$lifeExp
cor(x,y)
b = sum((x-mean(x))*(y-mean(y)))/sum((x-mean(x))^2)
a = mean(y)-b*mean(x)
residuals = (a+b*x)-y
ggplot(gapminder, aes(x=x,y=y)) +
  geom_point() +
  scale_x_log10()+
  labs(title="gdppercap vs lifeexp",   
       x = "gdppercap",
       y = "lifeexp")+
  geom_abline(intercept=a,slope=b)

