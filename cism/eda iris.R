# (i) Preliminary examination
data(iris)
str(iris)
dim(iris)
head(iris)
tail(iris)
sapply(iris, class)
table(iris$Species)
summary(iris)

# (ii) Overall descriptive statistics
x <- iris[, 1:4]

sapply(x, mean)
sapply(x, median)
sapply(x, sd)
sapply(x, min)
sapply(x, max)
sapply(x, quantile)

# Species-wise descriptive statistics
aggregate(x, list(Species = iris$Species), mean)
aggregate(x, list(Species = iris$Species), median)
aggregate(x, list(Species = iris$Species), sd)
aggregate(x, list(Species = iris$Species), min)
aggregate(x, list(Species = iris$Species), max)

by(x, iris$Species, function(z) sapply(z, quantile))

# (iii) Histograms
par(mfrow = c(2, 2))

for(i in 1:4){
  hist(iris[[i]], col = "skyblue",
       main = names(iris)[i],
       xlab = names(iris)[i])
}

# Species-wise boxplots
for(i in 1:4){
  boxplot(iris[[i]] ~ iris$Species,
          col = c("skyblue", "orange", "pink"),
          main = names(iris)[i],
          xlab = "Species",
          ylab = names(iris)[i])
}

par(mfrow = c(1, 1))

# Potential outliers
lapply(x, function(z) boxplot.stats(z)$out)

# Species-wise outliers
by(x, iris$Species, function(z)
  lapply(z, function(v) boxplot.stats(v)$out))

# (iv) Scatter plots by species
cols <- c("red", "blue", "green")
par(mfrow = c(1, 2))

plot(iris$Sepal.Length, iris$Sepal.Width,
     col = cols[iris$Species], pch = 19,
     xlab = "Sepal Length", ylab = "Sepal Width")

legend("topright", legend = levels(iris$Species),
       col = cols, pch = 19)

plot(iris$Petal.Length, iris$Petal.Width,
     col = cols[iris$Species], pch = 19,
     xlab = "Petal Length", ylab = "Petal Width")

legend("topleft", legend = levels(iris$Species),
       col = cols, pch = 19)

par(mfrow = c(1, 1))

# (v) Correlation and scatterplot matrix
cor(iris[, 1:4])

pairs(iris[, 1:4],
      col = cols[iris$Species], pch = 19,
      main = "Scatterplot Matrix of Iris")