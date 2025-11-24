set.seed(100)

readLines("persons.csv")


readLines("persons.csv", n = 2)


persons1 <- read.csv("persons.csv", stringsAsFactors = FALSE)
str(persons1)


persons2 <- read.csv("persons.csv", 
  colClasses = c("character", "factor", "integer", "character"),
  col.names = c("name", "sex", "age", "major"))
str(persons2)


persons3 <- readr::read_csv("persons.csv")
str(persons3)



some_data <- data.frame(
  id = 1:4, 
  grade = c("A", "A", "B", NA), 
  width = c(1.51, 1.52, 1.46, NA),
  check_date = as.Date(c("2016-03-05", "2016-03-06", "2016-03-10", "2016-03-11")))
some_data
write.csv(some_data, "C:/Users/Data_Guru/Desktop/some_data.csv")


cat(readLines("C:/Users/Data_Guru/Desktop/some_data.csv"), sep = "\n")


write.csv(some_data, "C:/Users/Data_Guru/Desktop/some_data.csv", 
  quote = FALSE, na = "-", row.names = FALSE)


cat(readLines("C:/Users/Data_Guru/Desktop/some_data.csv"), sep = "\n")


readr::read_csv("C:/Users/Data_Guru/Desktop/some_data.csv", na = "-")


file.remove("data/some_data.csv")



# install.packages("readxl")
readxl::read_excel("prices.xlsx")

# install.packages("openxlsx")
openxlsx::read.xlsx("prices.xlsx", detectDates = TRUE)


openxlsx::write.xlsx(mtcars, "C:/Users/Data_Guru/Desktop/mtcars.xlsx")


saveRDS(some_data, "C:/Users/Data_Guru/Desktop/some_data.rds")

#to load 
some_data <- readRDS("C:/Users/Data_Guru/Desktop/some_data.rds")


some_data2 <- readRDS("C:/Users/Data_Guru/Desktop/some_data.rds")

identical(some_data, some_data2)


rows <- 200000
large_data <- data.frame(id = 1:rows, 
  x = rnorm(rows), y = rnorm(rows))
system.time(write.csv(large_data, "C:/Users/Data_Guru/Desktop/large_data.csv"))
system.time(saveRDS(large_data, "C:/Users/Data_Guru/Desktop/large_data.rds"))


fileinfo <- file.info("C:/Users/Data_Guru/Desktop/large_data.csv", "C:/Users/Data_Guru/Desktop/large_data.rds")
fileinfo[, "size", drop = FALSE]


system.time(read.csv("C:/Users/Data_Guru/Desktop/large_data.csv"))
system.time(readr::read_csv("C:/Users/Data_Guru/Desktop/large_data.csv"))


system.time(readRDS("data/large_data.rds"))


nums <- c(1.5, 2.5, NA, 3)
list1 <- list(x = c(1, 2, 3), 
  y = list(a = c("a", "b"),
    b = c(NA, 1, 2.5)))
saveRDS(nums, "C:/Users/Data_Guru/Desktop/nums.rds")
saveRDS(list1, "C:/Users/Data_Guru/Desktop/list1.rds")


readRDS("C:/Users/Data_Guru/Desktop/nums.rds")
readRDS("C:/Users/Data_Guru/Desktop/list1.rds")


save(some_data, nums, list1, file = "C:/Users/Data_Guru/Desktop/bundle1.RData")


rm(some_data, nums, list1)
load("C:/Users/Data_Guru/Desktop/bundle1.RData")


some_data
nums
list1


file.remove("C:/Users/Data_Guru/Desktop/some_data.rds", 
  "C:/Users/Data_Guru/Desktop/large_data.csv", 
  "C:/Users/Data_Guru/Desktop/large_data.rds",
  "C:/Users/Data_Guru/Desktop/nums.rds",
  "C:/Users/Data_Guru/Desktop//list1.rds",
  "C:/Users/Data_Guru/Desktop//bundle1.RData")


head(iris)
str(iris)


head(mtcars)
str(mtcars)


data("diamonds", package = "ggplot2")
dim(diamonds)


head(diamonds)


install.packages(c("nycflights13", "babynames"))



# install.packages("nycflights13")
data("flights", package = "nycflights13")
carriers <- table(flights$carrier)
carriers


sorted_carriers <- sort(carriers, decreasing = TRUE)
sorted_carriers


barplot(head(sorted_carriers, 8), 
  ylim = c(0, max(sorted_carriers) * 1.1),
  xlab = "Carrier", ylab = "Flights",
  main = "Top 8 carriers with the most flights in record")


grades <- c(A = 2, B = 10, C = 12, D = 8)
pie(grades, main = "Grades", radius = 1)


random_normal <- rnorm(10000)
hist(random_normal)


hist(random_normal, probability = TRUE, col = "lightgray")
curve(dnorm, add = TRUE, lwd = 2, col = "blue")


flight_speed <- flights$distance / flights$air_time
hist(flight_speed, main = "Histogram of flight speed")


plot(density(flight_speed, from = 2, na.rm = TRUE),
  main = "Empirical distribution of flight speed")
abline(v = mean(flight_speed, na.rm = TRUE), 
  col = "blue", lty = 2)


hist(flight_speed, 
  probability = TRUE, ylim = c(0, 0.5),
  main = "Histogram and empirical distribution of flight speed",
  border = "gray", col = "lightgray")
lines(density(flight_speed, from = 2, na.rm = TRUE),
  col = "darkgray", lwd = 2)
abline(v = mean(flight_speed, na.rm = TRUE), 
  col = "blue", lty = 2)


x <- rnorm(1000)
boxplot(x)




boxplot(distance / air_time ~ carrier, data = flights,
  main = "Box plot of flight speed by carrier")


f <- function(x) 3 + 2 * x
x <- rnorm(100)
y <- f(x) + 0.5 * rnorm(100)


model1 <- lm(y ~ x)
model1


coef(model1)


summary(model1)


plot(x, y, main = "A simple linear regression")
abline(coef(model1), col = "blue")


predict(model1, list(x = c(-1, 0.5)), se.fit = TRUE)


data("flights", package = "nycflights13")
plot(air_time ~ distance, data = flights, 
  pch = ".",
  main = "flight speed plot")


rows <- nrow(flights)
rows_id <- 1:rows
sample_id <- sample(rows_id, rows * 0.75, replace = FALSE)
flights_train <- flights[sample_id,]
flights_test <- flights[setdiff(rows_id, sample_id), ]


model2 <- lm(air_time ~ distance, data = flights_train)
predict2_train <- predict(model2, flights_train)
error2_train <- flights_train$air_time - predict2_train
summary(model2)

evaluate_error <- function(x) {
  c(abs_err = mean(abs(x), na.rm = TRUE),
    std_dev = sd(x, na.rm = TRUE))
}


evaluate_error(error2_train)


predict2_test <- predict(model2, flights_test)
error2_test <- flights_test$air_time - predict2_test
evaluate_error(error2_test)
head(cbind(flights_test$distance,flights_test$air_time,predict2_test,error2_test))


model3 <- lm(air_time ~ carrier + distance + month + dep_time,
  data = flights_train)
predict3_train <- predict(model3, flights_train)
error3_train <- flights_train$air_time - predict3_train
evaluate_error(error3_train)
summary(model3)

predict3_test <- predict(model3, flights_test)
error3_test <- flights_test$air_time - predict3_test
evaluate_error(error3_test)


plot(density(error2_test, na.rm = TRUE),
  main = "Empirical distributions of out-of-sample errors")
lines(density(error3_test, na.rm = TRUE), lty = 2)
legend("topright", legend = c("model2", "model3"),
  lty = c(1, 2), cex = 0.8,
  x.intersp = 0.6, y.intersp = 0.6)

# install.packages("party")
airct <- party::ctree(Ozone ~ ., 
  data = subset(airquality, !is.na(Ozone)), 
  controls = party::ctree_control(maxsurrogate = 3))
plot(airct, main = "Regression tree of air quality")


model4 <- party::ctree(air_time ~ distance + month + dep_time, 
  data = subset(flights_train, !is.na(air_time)))
predict4_train <- predict(model4, flights_train)
error4_train <- flights_train$air_time - predict4_train[, 1]
evaluate_error(error4_train)


predict4_test <- predict(model4, flights_test)
error4_test <- flights_test$air_time - predict4_test[, 1]
evaluate_error(error4_test)


plot(density(error3_test, na.rm = TRUE), 
  ylim = range(0, 0.06),
  main = "Empirical distributions of out-of-sample errors")
lines(density(error4_test, na.rm = TRUE), lty = 2)
legend("topright", legend = c("model3", "model4"),
  lty = c(1, 2), cex = 0.8,
  x.intersp = 0.6, y.intersp = 0.6)
