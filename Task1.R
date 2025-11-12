library(tidyverse)
student_performance = read_csv("C:\\Users\\hp\\Downloads\\Student_Performance_CSV-1d39bef3-4196-44db-806d-2d071a7a9024.csv")
student_demographics = read_csv("C:\\Users\\hp\\Downloads\\Student_Demographics-49dace98-1f83-46f6-a723-44438afdc806.csv")

colnames(student_performance)
colnames(student_demographics)
student_performance = student_performance %>% 
  distinct(Name, Gender, Math_Grade, English_Grade, Attendance_Rate,)
student_demographics= student_demographics %>% 
  distinct(Name,  Age, Socioeconomic_Status) 


student_performance %>%
  select(Name, Math_Grade)%>%
  filter(Math_Grade < 50)


student_performance %>%
  left_join(student_demographics, by="Name")

student_performance %>% 
ggplot( aes(y = Math_Grade)) +
  geom_boxplot()
  
student_performance %>%
  filter(Math_Grade < quantile(Math_Grade, 0.25, na.rm = TRUE) - 1.5 * IQR(Math_Grade, na.rm = TRUE) |
      Math_Grade > quantile(Math_Grade, 0.75, na.rm = TRUE) + 1.5 * IQR(Math_Grade, na.rm = TRUE)
  ) %>%
  select(Name, Math_Grade)


student_data = left_join(student_performance, student_demographics, by = "Name")
student_data %>%
  group_by(Socioeconomic_Status) %>%
  summarise(
    avg_math = mean(Math_Grade, na.rm = TRUE),
    avg_english = mean(English_Grade, na.rm = TRUE),
    avg_attendance = mean(Attendance_Rate, na.rm = TRUE),
    count=n()
  )


ggplot(student_data, aes(x = Socioeconomic_Status, y = Math_Grade)) +
  geom_boxplot() 

ggplot(student_data, aes(x = Socioeconomic_Status, y = English_Grade)) +
  geom_boxplot() 
  




