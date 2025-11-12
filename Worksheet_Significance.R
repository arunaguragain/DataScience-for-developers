library(tidyverse)
state = as_tibble(state.x77)
summary(state)
ggplot(state, aes(x=Murder)) + 
  geom_boxplot()

t.test(state$Murder, mu=8.5)

x = state$Murder
t = (mean)

cor(state$Population, state$Income)
cor.test(state$Population, state$Income)

