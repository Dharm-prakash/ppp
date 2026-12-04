# (i) Load and examine the dataset
data(mtcars)
str(mtcars)
dim(mtcars)
head(mtcars)
tail(mtcars)
sapply(mtcars, class)
summary(mtcars)

# (ii) Descriptive statistics
x <- mtcars[, c("mpg", "hp", "wt")]

sapply(x, mean)
sapply(x, median)
sapply(x, sd)
sapply(x, var)
sapply(x, min)
sapply(x, max)
sapply(x, quantile)

# (iii) Histogram and boxplots
hist(mtcars$mpg, col = "skyblue",
     main = "Distribution of Mileage", xlab = "MPG")

boxplot(mpg ~ cyl, data = mtcars,
        col = c("skyblue", "orange", "pink"),
        main = "Mileage by Cylinders",
        xlab = "Cylinders", ylab = "MPG")

# (iv) Scatter plots
par(mfrow = c(1, 2))

plot(mtcars$wt, mtcars$mpg, pch = 19,
     xlab = "Weight", ylab = "MPG",
     main = "MPG vs Weight")

plot(mtcars$hp, mtcars$mpg, pch = 19,
     xlab = "Horsepower", ylab = "MPG",
     main = "MPG vs Horsepower")

par(mfrow = c(1, 1))

# (v) Correlation matrix and scatterplot matrix
x <- mtcars[, c("mpg", "hp", "wt", "cyl")]
cor(x)

pairs(x, col = "blue", pch = 19,
      main = "Scatterplot Matrix")

# (vi) Outlier detection
par(mfrow = c(1, 3))

boxplot(mtcars$mpg, main = "MPG")
boxplot(mtcars$hp, main = "Horsepower")
boxplot(mtcars$wt, main = "Weight")

par(mfrow = c(1, 1))

boxplot.stats(mtcars$mpg)$out
boxplot.stats(mtcars$hp)$out
boxplot.stats(mtcars$wt)$out