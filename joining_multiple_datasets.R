library(tidyverse)
library(nycflights13)
data(package = "nycflights13")
View(flights)
View(airlines)

delayed_flights = flights %>%     # start with the flights
  filter(dep_delay>0) %>%         # find only the delays
  group_by(carrier) %>%           # group by airline (carrier)
  summarise(num_delay=n())        # count the observations
delayed_flights


flights %>%                                # start with the flights
  filter(dep_delay>0) %>%                  # find only the delays
  group_by(carrier) %>%                    # group by airline (carrier)
  summarise(num_delay=n()) %>%             # count the observations
  left_join(airlines,by="carrier") %>%     # join by common key
  filter(num_delay==max(num_delay)) %>%    # find most delayed
  select(name)                             # select the airline


flights %>%                                
  filter(dep_delay>0) %>%                  
  group_by(carrier) %>%                    
  summarise(num_delay=n()) %>%             
  left_join(airlines,by="carrier") %>%     
  filter(num_delay==max(num_delay))     

View(airports)


flights %>%
  group_by(destination) %>%
  summarise(mean_delay=mean(arr_delay))


flights %>%
  group_by(destination) %>%
  summarise(mean_delay=mean(arr_delay, na.rm=TRUE))

flights %>%
  group_by(destination) %>%
  summarise(mean_delay=mean(arr_delay, na.rm=TRUE)) %>%
  filter(mean_delay==min(mean_delay, na.rm=TRUE))

flights %>%
  group_by(destination) %>%
  summarise(mean_delay=mean(arr_delay, na.rm=TRUE)) %>%
  filter(mean_delay==min(mean_delay, na.rm=TRUE)) %>%
  left_join(airports,by=c("destination"="faa"))


flights %>%
  group_by(destination) %>%
  summarise(mean_delay=mean(arr_delay, na.rm=TRUE)) %>%
  filter(mean_delay==min(mean_delay, na.rm=TRUE)) %>%
  left_join(airports,by=c("destination"="faa")) %>%
  select(name)

flights %>% 
  filter(origin == "JFK" | destination == "SEA") %>% 
  summarise(avg = mean(air_time, na.rm=TRUE), 
            minimum = min(air_time, na.rm=TRUE), 
            maximum = max(arr_time , na.rm=TRUE))

flights %>% 
  group_by(destination) %>% 
  summarise(avg_speed = mean(speed, na.rm=TRUE)) %>% 
  filter(avg_speed == max(avg_speed, na.rm=TRUE)) %>% 
  left_join(airports, by = c("destination" ="faa")) %>% 
  select(destination, name, avg_speed, tzone)

  