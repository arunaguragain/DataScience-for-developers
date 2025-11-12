data1 <- data.frame(ID = 1:2,                      # Create first example data frame
                    X1 = c("a1", "a2"),
                    stringsAsFactors = FALSE)
data2 <- data.frame(ID = 2:3,                      # Create second example data frame
                    X2 = c("b1", "b2"),
                    stringsAsFactors = FALSE)
data1
data2

merge(x,y, by.x, by.y, all, all.x, all.y)
#x,y : Data frames that needs to be merged
#by = Common column(s) names(s) to match
#by.x and by.y = Specify different columns names if the keys differ
# all: Logical if TRUE, Performs a full outer join
# all.x: Logical if TRUE: Performs a Left Join
# all.y: Logical if TRUE: Performs a right join

merge(data1, data2 , by= "ID")  # default join = inner join

merge(data1, data2, by= "ID", all.x = TRUE)  # left join  -no changes in row

merge(data1, data2, by= "ID", all.y = TRUE)  # right join -no changes in row

merge(data1, data2, by= "ID", all = TRUE)  # outer join  -changes in row

library(tidyverse)
library(dplyr)

inner_join(data1, data2, by="ID")
left_join(data1, data2, by="ID")
right_join(data1, data2 , by="ID")
full_join(data1, data2, by="ID")
semi_join(data1, data2, by="ID") #sadai left patti ko output dinxa basically inner join without right part
anti_join(data1, data2, by="ID")  # sadai left patti ko table intact hunxa basically comliment of inner join without right part

