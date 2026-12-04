# Install packages (only once)
install.packages(c("writexl", "readxl", "car", "lmtest"))





library(writexl)

set.seed(123)
n <- 30

Advertising <- sample(10000:50000, n, replace = TRUE)
Customers <- sample(500:2000, n, replace = TRUE)
Discount <- sample(5:25, n, replace = TRUE)
Salespersons <- sample(5:20, n, replace = TRUE)
StoreSize <- sample(500:3000, n, replace = TRUE)

Sales <- 50000 + 2.5*Advertising +
  150*Customers + 1200*Discount +
  2500*Salespersons + 30*StoreSize +
  rnorm(n, 0, 15000)

retail <- data.frame(Sales, Advertising, Customers,
                     Discount, Salespersons, StoreSize)

retail$Sales <- round(retail$Sales, 2)

write_xlsx(retail, "Retail_Sales.xlsx")
getwd()



library(readxl)
library(car)
library(lmtest)

retail <- read_excel(file.choose())

# (i) Examine the dataset
str(retail)
dim(retail)
head(retail)
summary(retail)
colSums(is.na(retail))

# (ii) Simple linear regression models
m1 <- lm(Sales ~ Advertising, data = retail)
m2 <- lm(Sales ~ Customers, data = retail)
m3 <- lm(Sales ~ Discount, data = retail)
m4 <- lm(Sales ~ Salespersons, data = retail)
m5 <- lm(Sales ~ StoreSize, data = retail)

summary(m1)
summary(m2)
summary(m3)
summary(m4)
summary(m5)

# (iii) Multiple linear regression
model <- lm(Sales ~ Advertising + Customers +
              Discount + Salespersons + StoreSize,
            data = retail)

summary(model)
coef(model)
confint(model)
anova(model)

# R-squared and adjusted R-squared
summary(model)$r.squared
summary(model)$adj.r.squared

# (iv) Regression diagnostic plots
par(mfrow = c(2, 2))
plot(model)
par(mfrow = c(1, 1))

# Normality test
shapiro.test(residuals(model))

# Homoscedasticity test
bptest(model)

# Independence test (if observations are time-ordered)
dwtest(model)

# Influential observations
cooks.distance(model)

# (v) Multicollinearity
cor(retail[, -1])
vif(model)

# Scatterplot matrix
pairs(retail, pch = 19, col = "blue")

# Predicted sales
pred <- predict(model)

data.frame(Actual = retail$Sales,
           Predicted = pred,
           Residual = residuals(model))

# Actual vs predicted sales
plot(retail$Sales, pred, pch = 19,
     xlab = "Actual Sales",
     ylab = "Predicted Sales",
     main = "Actual vs Predicted Sales")

abline(0, 1, col = "red", lwd = 2)




