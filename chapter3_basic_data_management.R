leadership <- data.frame(
  manager = c(1, 2, 3, 4, 5),
  date    = c("10/24/08", "10/28/08", "10/1/08", "10/12/08", "5/1/09"),
  country = c("US", "US", "UK", "UK", "UK"),
  gender  = c("M", "F", "F", "M", "F"),
  age     = c(32, 45, 25, 39, 99),
  q1      = c(5, 3, 3, 3, 2),
  q2      = c(4, 5, 5, 3, 2),
  q3      = c(5, 2, 5, 4, 1),
  q4      = c(5, 5, 5, NA, 2),
  q5      = c(5, 5, 2, NA, 1)
)
str(leadership)
summary(leadership)
dim(leadership)
names(leadership)
leadership$total_score  <-  leadership$q1 + leadership$q2 + 
  leadership$q3 + leadership$q4 + leadership$q5

leadership$mean_score <- (leadership$q1 + leadership$q2 + leadership$q3 + 
                            leadership$q4 + leadership$q5)/5

leadership <- transform(leadership,
                        total_score  =  q1 + q2 + q3 + q4 + q5,
                        mean_score = (q1 + q2 + q3 + q4 + q5)/5)
is.na(leadership[,6:10])
leadership
newdata <- na.omit(leadership)    
newdata
a <- c(1,2,3)
a
is.numeric(a)
is.vector(a)
a <- as.character(a)
a
is.numeric(a)
is.vector(a)
is.character(a)
newdata <- leadership[1:3,]

newdata <- leadership[leadership$gender=="M" &
                        leadership$age > 30,]
leadership[leadership$gender == "F", ]
leadership[leadership$country == "UK", ]
leadership[leadership$age > 30 | leadership$country == "US", ]
leadership <- data.frame(
  manager = c(1, 2, 3, 4, 5),
  date    = c("10/24/08", "10/28/08", "10/1/08", "10/12/08", "5/1/09"),
  country = c("US", "US", "UK", "UK", "UK"),
  gender  = c("M", "F", "F", "M", "F"),
  age     = c(32, 45, 25, 39, 99),
  q1      = c(5, 3, 3, 3, 2),
  q2      = c(4, 5, 5, 3, 2),
  q3      = c(5, 2, 5, 4, 1),
  q4      = c(5, 5, 5, NA, 2),
  q5      = c(5, 5, 2, NA, 1)
)

library(dplyr)                                                  
leadership <- mutate(leadership,                                
                     total_score = q1 + q2 + q3 + q4 + q5,      
                     mean_score = total_score / 5)              
leadership$gender <- recode(leadership$gender,                  
                            "M" = "male", "F" = "female")       
leadership <- rename(leadership, ID = "manager", sex = "gender")
leadership <- arrange(leadership, sex, total_score)             
leadership_ratings <- select(leadership, ID, mean_score)        
leadership_men_high <- filter(leadership,                       
                              sex == "male" & total_score > 10)
library(sqldf)
newdf <- sqldf("select * from mtcars where carb=1 order by mpg",
               row.names=TRUE)
newdf
sqldf("select avg(mpg) as avg_mpg, avg(disp) as avg_disp, gear 
              from mtcars where cyl in (4, 6) group by gear")
leadership <- data.frame(
  manager = c(1, 2, 3, 4, 5),
  date    = c("10/24/08", "10/28/08", "10/1/08", "10/12/08", "5/1/09"),
  country = c("US", "US", "UK", "UK", "UK"),
  gender  = c("M", "F", "F", "M", "F"),
  age     = c(32, 45, 25, 39, 99),
  q1      = c(5, 3, 3, 3, 2),
  q2      = c(4, 5, 5, 3, 2),
  q3      = c(5, 2, 5, 4, 1),
  q4      = c(5, 5, 5, NA, 2),
  q5      = c(5, 5, 2, NA, 1)
)
str(leadership)
dim(leadership)
names(leadership)
head(leadership, 3)
leadership$total_score <- leadership$q1 + leadership$q2 + leadership$q3 + leadership$q4 + leadership$q5
leadership$mean_score <- leadership$total_score / 5

leadership <- transform(leadership,
                        total_score = q1 + q2 + q3 + q4 + q5,
                        mean_score = (q1 + q2 + q3 + q4 + q5) / 5
)
is.na(leadership[, 6:10])
sum(is.na(leadership))
colSums(is.na(leadership))
newdata <- na.omit(leadership)
nrow(newdata)
which(!complete.cases(leadership))
a <- c(1,2,3,4)
is.numeric(a)
is.vector(a)
a <- as.character(a)
is.numeric(a)
is.character(a)
leadership[1:2, ]
leadership[leadership$gender == "F", ]
leadership[leadership$age > 30, ]
leadership[leadership$gender == "M" & leadership$age > 30, ]
leadership[, c("manager", "age")]
leadership[, 6:10]
leadership[, names(leadership) != "date"]
leadership[, c("manager", "age")]
leadership[, 6:10]
leadership[, names(leadership) != "date"]
library(dplyr)

leadership <- mutate(leadership,
                     total_score = q1 + q2 + q3 + q4 + q5,
                     mean_score = total_score / 5
)

leadership$gender <- recode(leadership$gender,
                            "M" = "male",
                            "F" = "female"
)
leadership <- rename(leadership, ID = manager, sex = gender)
leadership <- arrange(leadership, sex, age)
select(leadership, ID, country, age, total_score)
filter(leadership, sex == "female")
filter(leadership, age > 30 & total_score > 15)
mean(leadership$age)
colMeans(leadership[, 6:10], na.rm = TRUE)
table(leadership$country)
table(leadership$gender)
rowSums(leadership[, 6:10], na.rm = TRUE)
rowMeans(leadership[, 6:10], na.rm = TRUE)
leadership$total2 <- rowSums(leadership[, 6:10], na.rm = TRUE)
leadership$mean2  <- rowMeans(leadership[, 6:10], na.rm = TRUE)
leadership[leadership$country == "UK", ]
leadership[leadership$country == "UK" & leadership$age > 30, ]
leadership[leadership$country == "US" | leadership$age < 40, ]
leadership[leadership$q1 >= 3 & leadership$q5 <= 2, ]
library(sqldf)

sqldf("select * from leadership where age > 30")
sqldf("select * from leadership where country = 'UK' order by age")
sqldf("select country, avg(age) as avg_age from leadership group by country")
sqldf("select gender, avg(total_score) as avg_total from leadership group by gender")
library(dplyr)

leadership %>%
  mutate(total_score = q1 + q2 + q3 + q4 + q5) %>%
  mutate(gender = recode(gender, "M" = "male", "F" = "female")) %>%
  select(manager, country, gender, age, total_score) %>%
  filter(age > 30) %>%
  arrange(desc(total_score))
leadership <- data.frame(
  manager = c(1, 2, 3, 4, 5),
  date    = c("10/24/08", "10/28/08", "10/1/08", "10/12/08", "5/1/09"),
  country = c("US", "US", "UK", "UK", "UK"),
  gender  = c("M", "F", "F", "M", "F"),
  age     = c(32, 45, 25, 39, 99),
  q1      = c(5, 3, 3, 3, 2),
  q2      = c(4, 5, 5, 3, 2),
  q3      = c(5, 2, 5, 4, 1),
  q4      = c(5, 5, 5, NA, 2),
  q5      = c(5, 5, 2, NA, 1)
)
leadership <- leadership %>%
  mutate(
    total_score = q1 + q2 + q3 + q4 + q5,
    mean_score = total_score / 5,
    gender = recode(gender, "M" = "male", "F" = "female")
  )

leadership <- leadership %>%
  rename(ID = manager, sex = gender)
leadership$age_group <- ifelse(leadership$age < 35, "young",
                               ifelse(leadership$age <= 60, "middle", "old"))
table(leadership$age_group)
savehistory(file = paste0("gpy_week2_R_history_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".Rhistory"))
