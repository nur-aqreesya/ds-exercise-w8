#Week 8

library (dplyr)
library (readr)
student_data<- read.csv("C:/Users/esya/Downloads/student_data.csv")
View(student_data)

Student_fail<- Student_fail<- student_data[student_data$final_exam_mark<40,]
View(Student_fail)

#pipe
Student_fail<- student_data %>% filter(final_exam_mark< 40)
View(Student_fail)

#arrange
mydata1<- student_data %>% filter(final_exam_mark > 40) %>%
  arrange(desc(final_exam_mark))
View(mydata1)

#select
mydata2 <- student_data%>% select(student_id,coursework_mark, final_exam_mark)
View(mydata2)

#without select
mydata3<- student_data[,c(‘student_id’,‘coursework_mark’,‘final_exam_mark’)]
View(mydata3)

#mutate
mydata4 = student_data%>%mutate(Total_Mark=(coursework_mark+final_exam_mark/200*100))
View(mydata4)

#glimpse
glimpse(mydata4)

#descritptive statistics
data(iris)
View(iris)
head(iris)
tail(iris)
str(iris)


min(iris$Sepal.Length)
max(iris$Sepal.Length)
range(iris$Sepal.Length)

sd(iris$Sepal.Length)
var(iris$Sepal.Length)
mean(iris$Sepal.Length)
median(iris$Sepal.Length)

summary(iris)

#quantile
A<-c(170.2, 181.5, 188.9, 163.9, 166.4, 163.7, 160.4, 175.8, 181.5)
quantile(A)

#counting columns and rows
nrow(iris)
ncol(iris)
sum(is.na(iris$Sepal.Length))

#histogram
hist(iris$Sepal.Length,
          main = "Histogram of Sepal Length",
          xlab = "Sepal Length (cm)",
          ylab = "Frequency",
          col = "lightblue",)

#boxplot
boxplot(iris$Sepal.Length ~ Species,
        data = iris,
        main = "Sepal Length by Species",
        xlab = "Species",
        ylab = "Sepal Length (cm)",
        col = c("lightgreen", "lightpink",
                "lightyellow"))
          border = "black")


#scatter plot
plot(iris$Sepal.Length, iris$Petal.Length,
     main = "Sepal Length vs Petal Length",
     xlab = "Sepal Length (cm)",
     ylab = "Petal Length (cm)",
     col = as.numeric(iris$Species),
     pch = 19)
legend("topleft",
       legend = levels(iris$Species),
       col = 1:3,
       pch = 19)

data<-c(30,24,26,28,29,28,27,26,32,34,13,15,14,31,29,28,24,25,30,34,35,27,30,34,44,48)
boxplot(data, main = "Boxplot")
first_q<-quantile(data,0.25) 
third_q<-quantile(data,0.75) 
iqr<-IQR(data)
le<-first_q - 1.5 * iqr 
ue<-third_q + 1.5 * iqr

#quartile
iqr<-IQR(data)
#lower extreme
lower_extreme<-first_q - 1.5 * iqr
upper_extreme<-third_q + 1.5 * iqr

#how to deal with outlier
#remove the outlier
data_new<-data
avg<- round(mean(data_new))
data_new[data_new<lower_extreme]<-avg
data_new[data_new>lower_extreme]<-avg
data_new

#replace with upper and lower value
data_new<-data
data_new[data_new<lower_extreme]<-lower_extreme
data_new[data_new>lower_extreme]<-upper_extreme
data_new