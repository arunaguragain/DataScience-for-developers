library(tidyverse)
library(nycflights13)

#extracting rows

sat = pull(flights,sched_arr_time)
sat
summary(sat)

flights = rename(flights, destination=dest, tail_num=tailnum)
View(flights)

# kunai pani function directly run garda 
#variable assign na gari changes tala output ma matra aauxa data set ma aaudaina 
# for example line 10 ko variable flights na rakhi run garda data set ma rename hudaina 

# Adding column yeuta mutate kaam garxa aarko transmate le kaam garxa 

flights = mutate(flights, gain=arr_delay-dep_delay, speed=distance/(air_time/60))
View(flights)
dim(flights)

transmute(flights, gain=arr_delay-dep_delay, gain_per_hour=gain /(air_time/60))
transmute(flights, distance_residual=distance-mean(distance))


slice(flights, 87:96) # particular 10 rows
head(flights, 20)
top_n(flights, 20)

filter(flights, month==1, day==1)

filter(flights, month==11, day==5)

sample_n(flights, 20)
sample_n(flights, 20)
0.001*nrow(flights)

sample_frac(flights, 0.001)

set.seed(123) #123 vaneko  yeuta command matra ho # yeuta sample nikalna use gareko seed

arrange(flights, year, month, day)
arrange(flights, desc(arr_delay))

# Exercise 
# Departed between midnight and 6 am(inclusive) = use Or in this 

arrange(flights, desc(dep_time))

filter(flights, dep_time == 2400 | dep_time <= 600)

# Arrival delay of 2 or more hours 
a = filter(flights, arr_delay >= 120)
View(a)
b= arrange(a, arr_delay)
View(b)

#flew to houston (IAH or HOU)
x = filter(flights, destination == 'IAH' | destination == 'HOU' )
View(x)

#Were operated by United (UA), American (AA), or Delta (DL)
y = filter(flights,carrier == 'UA' | carrier == 'AA' | carrier == 'DL' )
View(y)

#Arrived more than two hours late, but didn’t leave late.

z = filter(flights, arr_delay > 120 & dep_delay <= 0)
View(z)

# Were delayed by at least an hour, but made up over 30 minutes in flight
k = filter(flights, dep_delay >= 60 & gain > 30)
View(k)

# find all flights that 1. had a departure delay of more than 1 hour 2. that left on time
# 3. that arrived early 4. that left late but arrived on time 

p = filter(flights, dep_delay > 60)
View(p)

q = filter(flights, dep_time == sched_dep_time )
View(q)

r = filter (flights, arr_time < sched_arr_time)
View(r)

s = filter(flights, dep_delay > 0 & arr_time == sched_arr_time)
View(s)