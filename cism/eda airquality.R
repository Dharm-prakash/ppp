# (i) Load and examine dataset
data(airquality)
str(airquality)
dim(airquality)
head(airquality)
tail(airquality)
sapply(airquality, class)
summary(airquality)

# (ii) Missing values
colSums(is.na(airquality))
colMeans(is.na(airquality)) * 100
sum(is.na(airquality))

# Number of complete observations
sum(complete.cases(airquality))

# (iii) Overall descriptive statistics
x <- airquality[, 1:4]

sapply(x, mean, na.rm = TRUE)
sapply(x, median, na.rm = TRUE)
sapply(x, sd, na.rm = TRUE)
sapply(x, min, na.rm = TRUE)
sapply(x, max, na.rm = TRUE)
sapply(x, quantile, na.rm = TRUE)

# Monthly descriptive statistics
aggregate(x, list(Month = airquality$Month),
          mean, na.rm = TRUE)

aggregate(x, list(Month = airquality$Month),
          median, na.rm = TRUE)

aggregate(x, list(Month = airquality$Month),
          sd, na.rm = TRUE)

by(x, airquality$Month, summary)

# (iv) Distribution and outliers
par(mfrow = c(2, 2))

hist(airquality$Ozone, col = "skyblue",
     main = "Ozone Distribution", xlab = "Ozone")

hist(airquality$Temp, col = "orange",
     main = "Temperature Distribution", xlab = "Temp")

boxplot(airquality$Ozone, main = "Ozone")
boxplot(airquality$Temp, main = "Temperature")

par(mfrow = c(1, 1))

# (v) Monthly variation
par(mfrow = c(1, 2))

boxplot(Ozone ~ Month, data = airquality,
        col = "skyblue", main = "Monthly Ozone",
        xlab = "Month", ylab = "Ozone")

boxplot(Temp ~ Month, data = airquality,
        col = "orange", main = "Monthly Temperature",
        xlab = "Month", ylab = "Temperature")

par(mfrow = c(1, 1))

# (vi) Scatter plots
par(mfrow = c(1, 3))

plot(airquality$Temp, airquality$Ozone,
     pch = 19, main = "Ozone vs Temperature",
     xlab = "Temperature", ylab = "Ozone")

plot(airquality$Wind, airquality$Ozone,
     pch = 19, main = "Ozone vs Wind",
     xlab = "Wind", ylab = "Ozone")

plot(airquality$Solar.R, airquality$Ozone,
     pch = 19, main = "Ozone vs Solar Radiation",
     xlab = "Solar Radiation", ylab = "Ozone")

par(mfrow = c(1, 1))

# Correlation matrix
cor(x, use = "complete.obs")

# Scatterplot matrix
pairs(x, pch = 19, col = "blue")

# (vii) Identify unusual observations
boxplot.stats(airquality$Ozone)$out
boxplot.stats(airquality$Temp)$out

out <- boxplot.stats(airquality$Ozone)$out
airquality[airquality$Ozone %in% out, ]