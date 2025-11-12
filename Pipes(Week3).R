library(tidyverse)

library(gapminder)
names(gapminder)
ggplot(gapminder, aes(x=gdpPercap, y=lifeExp)) +
  geom_point(aes(colour=continent)) 
  
options(scipen=9999)

# Intermediate variables
A = filter(gapminder, continent=="Europe", year==2007)
B = select(A,-continent,-year)
ggplot(B,aes(x=gdpPercap,y=lifeExp, size=pop)) +
  geom_point(alpha=0.7) # default alpha value = 1

# Nested function calls
ggplot(select(filter(gapminder, continent=="Europe", year==2007),
              -continent,-year),aes(x=gdpPercap ,y=lifeExp, size=pop)) +
  geom_point(alpha=0.7)

#Pipes = symbol %>% 
gapminder %>% 
  filter(continent == "Europe", year == 2007) %>% 
  select (-continent, -year) %>% 
  ggplot(aes(x=gdpPercap, y=lifeExp, size = pop ))+
  geom_point(alpha= 0.7)

# yeshma chai summary ko satto summarize use hunxa tara mean meadian ki mode etc specify garna parxa

gapminder %>%
  filter(year==1952) %>%
  summarise(num_countries=n_distinct(country),
            mean_pop=mean(pop))

gapminder %>%
  group_by(year) %>%
  summarise(num_countries=n_distinct(country),
            mean_pop=mean(pop))

gapminder %>%
  group_by(year) %>%
  summarise(num_countries=n_distinct(country),
            mean_pop=mean(pop)) %>%
  ggplot(aes(x=year,y=mean_pop)) +
  geom_line()

view(starwars)
names(starwars)
dim(starwars)
colnames(starwars)
ncol(starwars)
nrow(starwars)

starwars %>% 
  filter( species=="Droid") %>% 
  arrange(desc(mass))

myleague = "E0"
# Get data from www.football-data.co.uk
url = paste0("https://www.football-data.co.uk/example.csv")  
football = read_csv(url)
View(football)
colnames(football)
distinct(football, HomeTeam)
distinct(football, AwayTeam)


football %>% 
  filter(HomeTeam == "Bolton" | AwayTeam == "Bolton")

football %>% 
  group_by(HomeTeam) %>% 
  summarise(mean_goals = mean(`Full time home goals`))


