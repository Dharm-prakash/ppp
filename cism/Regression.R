data(mtcars)

# Fit simple linear regression
model1 <- lm(mpg ~ wt, data = mtcars)

# Regression results
summary(model1)
coef(model1)
confint(model1)
anova(model1)

# R-squared
summary(model1)$r.squared

# Scatter plot with fitted regression line
plot(mtcars$wt, mtcars$mpg,
     pch = 19, col = "blue",
     main = "Simple Linear Regression",
     xlab = "Weight", ylab = "Mileage")

abline(model1, col = "red", lwd = 2)

# Residual analysis
res <- residuals(model1)
fit <- fitted(model1)

# Diagnostic plots
par(mfrow = c(2, 2))
plot(model1)
par(mfrow = c(1, 1))

# Normality test
shapiro.test(res)

# Predicted values
predict(model1)

# Residual values
residuals(model1)