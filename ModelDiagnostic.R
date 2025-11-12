install.packages("datarium")
library(tidyverse)
library(datarium)

data("marketing", package="datarium")
marketing = as_tibble(marketing)
View(marketing)


# Model is sales = a + b*youtube
options(scipen = 100)
model = lm(sales~youtube, data=marketing)
summary(model)

library(broom)
fitted = augment(model)   #dataset banau vaneko augment vaneko
fitted

ggplot(fitted, aes(x=.fitted,y=.resid)) +
  geom_point() +
  geom_hline(yintercept=0)

install.packages("ggfortify") # run only once
library(ggfortify)
model = lm(sales~youtube,data=marketing)
autoplot(model)

model = lm(sales~youtube+facebook,data=marketing)
autoplot(model)
summary(model)

model = lm(sales~youtube+facebook+newspaper,data=marketing)
summary(model)

install.packages("openintro")
library(openintro)
data(package="openintro")

#install.packages("ISLR") # run only once
library(tidyverse)
library(ISLR)
credit = as_tibble(Credit)
credit = select(credit,Balance,Limit,Income)
summary(credit)

# install.packages("GGally") # run only once
library(GGally)
ggscatmat(select(credit,Balance,Limit,Income))

ggplot(credit, aes(x=Limit,y=Balance)) +
  geom_point() +
  geom_smooth(method="lm",se=TRUE)
model = lm(Balance~Limit, data=credit)
summary(model)
model$coefficient

ggplot(credit, aes(x=Income,y=Balance)) +
  geom_point() +
  geom_smooth(method="lm",se=TRUE)
model = lm(Balance~Income, data=credit)
summary(model)

ggplot(credit, aes(x=Limit,y=Income)) +
  geom_point() +
  geom_smooth(method="lm",se=TRUE)
model = lm(Income~Limit, data=credit)
summary(model)

credit = as_tibble(Credit)
credit = select(credit,Balance,Limit,Income,Rating,Age)

model = lm(Balance~Rating, data=credit)
summary(model)

model = lm(Balance~Age, data=credit)
summary(model)

model = lm(Balance~Limit+Income+Rating, data=credit)
summary(model)

#install.packages("gapminder") # run only once
library(gapminder)
gapminder2007 = gapminder %>%
  filter(year==2007) %>%
  select(country, continent, lifeExp, gdpPercap)
gapminder2007

summary(gapminder2007$lifeExp)
ggplot(gapminder2007, aes(x=lifeExp)) +
  geom_histogram(binwidth=5)

model = lm(lifeExp~1, data=gapminder2007)
model

gapminder2007 %>%
  group_by(continent) %>%
  summarise(count=n(),mean=mean(lifeExp))
ggplot(gapminder2007, aes(x=lifeExp)) +
  geom_histogram(binwidth=5) +
  facet_wrap(~continent)

gapminder2007 %>%
  group_by(continent) %>%
  summarise(count=n(),mean=mean(lifeExp-54.8))

model = lm(lifeExp~continent, data=gapminder2007)
model
summary(model)

evals = as_tibble(evals) 
view(evals)

evals = as_tibble(evals) %>%
  select(score, age, gender)
summary(evals)
ggscatmat(evals, color="gender")

ggplot(evals, aes(x=age,y=score,colour=gender)) +
  geom_jitter() +
  geom_smooth(method="lm", se=TRUE)
female_evals = filter(evals, gender=="female")
female_model = lm(score~age, data=female_evals)
female_model
summary(female_model)
male_evals = filter(evals, gender=="male")
male_model = lm(score~age, data=male_evals)
male_model
summary(male_model)

model = lm(score~age, data = evals)
summary(model)

model = lm(score~gender, data = evals)
summary(model)

model = lm(score~age+gender, data = evals)
summary(model)

#categorical ma do not see multiple r-squared value , see p-value

model = lm(score~age*gender, data=evals)
model
summary(model)

View(babies)
babies = babies %>% 
  mutate(smoking = factor(smoke, 
                             levels= c(0,1),
                             labels = c("no", "yes")
                             ))
babies

model = lm(weight~gestation, data = babies)
summary(model)


model = lm(weight~smoking, data = babies)
summary(model)

model = lm(weight~smoking+gestation, data = babies)
summary(model)