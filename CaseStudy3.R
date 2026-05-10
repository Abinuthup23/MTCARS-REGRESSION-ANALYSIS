#Case Study 3
#MTCARS REGRESSION ANALYSIS
#Exploring the relationship between car weight and fuel efficiency

#Built-in dataset. Load the built in mtcars dataset (Motor Trend Car Road Tests, 1974)
data(mtcars)

#Quick look
head(mtcars)

#Create a scatterplot to vissulay inspect the relationship
#between car weight (wt) and miles per gallon (mpg)
plot(mtcars$wt, mtcars$mpg, 
     main = "Fuel Efficency vs Car weigh", 
     xlab = "weight (1000 lbs)", 
     ylab = "Miles per Gallon (MPG)")

#Fit a simple linear regression: mpg predicted by weight 
m1 <- lm(mpg ~ wt, data = mtcars)
summary(m1)

#Plot fitted values vs residuls to check model assumptions:
# - Random scatter around 0 - good fit 
# - Patterns or curves = model may be missing something 
plot(m1$fitted.values, resid(m1),
     main = "Residuals: Linear Model", 
     xlab = "Fitted Values", 
     ylab = "Residuals")
abline(h = 0, col = "red")

#Apply a log transformation to mpg to adress non- linearlity or heteroscedasticity (unequal spread) seen in m1's residuals
#Apply a log transformation to mpg to adress non- linearlity or heteroscedasticity (unequal spread) seen in m1's residuals

m2 <- lm(log(mpg) ~ wt, data = mtcars)
summary(m2)

## Check if the log transformation improved residual behavior plot(m2Sfitted.values, resid(m2),
plot(m2$fitted.values, resid(m2),
     main = "Residuals: Log Model", 
     xlab = "Fitted Values", 
     ylab = "Residuals")
abline(h = 0, col = "red")

# Returns the intercept and slope (BO. B1) from the log model
# Interpretation: For every additional 1000 lbs of weight, the log of mpg decreases by .2718. This shows that heavier cars have lower fuel efficiency.
coef(m2)

#R^2 for the Jinear model (predicting raw mpg) and transformed (predicting log-transformed mpg) summary (ml) Sr. squared summary (m2)Sr. squared
summary(m1)$r.squared 
summary(m2)$r.squared
