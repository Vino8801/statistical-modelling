#QUESTION 1

install.packages("gamlss.ggplots")

# Load required libraries
library(gamlss)
library(MASS)
library(gamlss.ggplots)
library(ggplot2)

# Load the data
data(dbbmi)

# Define the age
old <- 18

# Subset the data for the specified age
da <- with(dbbmi, subset(dbbmi, age > old & age < old + 1))
bmi18 <- da$bmi

# Plot the histogram
hist(bmi18, breaks = 25, col ='lightgreen', border = 'black',
     main = 'Histogram of BMI for Ages 18-19', xlab ='BMI', ylab = 'Frequency')

# Plot the histogram using truehist from MASS package
truehist(bmi18, nbins = 40, main = 'Histogram of BMI', xlab = 'BMI', ylab = 'Frequency')

# Summary of BMI
summary(bmi18)

# plot the histogram using gamlss.ggplots
gamlss.ggplots:::y_hist(bmi18)


# To compare and select the best model based on AIC
fit_GA <- gamlss(bmi18 ~ age, data = da, family = GA)
fit_GP <- gamlss(bmi18 ~ age, data = da, family = GP)
fit_WEI <- gamlss(bmi18 ~ age, data = da, family = WEI)
fit_BCCG <- gamlss(bmi18 ~ age, data = da, family = BCCG)
fit_BCT <- gamlss(bmi18 ~ age, data = da, family = BCT)
fit_NET <- gamlss(bmi18 ~ age, data = da, family = NET)
fit_GG <- gamlss(bmi18 ~ age, data = da, family = GG)
fit_GIG <- gamlss(bmi18 ~ age, data = da, family = GIG)
fit_GB2 <- gamlss(bmi18 ~ age, data = da, family = GB2)
fit_BCPE <- gamlss(bmi18 ~ age, data = da, family = BCPE)
fit_exGAUS <- gamlss(bmi18 ~ age, data = da, family = exGAUS)
fit_EXP <- gamlss(bmi18 ~ age, data = da, family = EXP)
fit_BCCGo <- gamlss(bmi18 ~ age, data = da, family = BCCGo)
fit_BCPEo <- gamlss(bmi18 ~ age, data = da, family = BCPEo)
fit_BCTo <- gamlss(bmi18 ~ age, data = da, family = BCTo)
fit_IGAMMA <- gamlss(bmi18 ~ age, data = da, family = IGAMMA)
fit_LOGNO2 <- gamlss(bmi18 ~ age, data = da, family = LOGNO2)
fit_IG <- gamlss(bmi18 ~ age, data = da, family = IG)
fit_LOGNO <- gamlss(bmi18 ~ age, data = da, family = LOGNO)
fit_WEI3 <- gamlss(bmi18 ~ age, data = da, family = WEI3)
fit_WEI2 <- gamlss(bmi18 ~ age, data = da, family = WEI2)



AIC_values <- AIC(fit_GA,fit_GP,fit_WEI,fit_BCCG,fit_BCT,fit_NET,fit_GG,fit_GIG,fit_GB2,fit_BCPE,fit_exGAUS,fit_EXP,fit_BCCGo,fit_BCPEo,fit_BCTo,fit_IGAMMA,fit_LOGNO2,fit_IG,fit_LOGNO,fit_WEI2,fit_WEI3)
AIC_values


histogram <-histDist(bmi18, family=GG())

plot(histogram)

wp(histogram)
title("Worm plot for GG Distribution Model")

summary(histogram)


fitted(histogram,"sigma")[1]
fitted(histogram,"mu")[1]
fitted(histogram, "nu")[1]
fitted(histogram,"tau")[1]


#QUESTION 2

# Load necessary packages
library(gamlss)
library(ggplot2)


# (a) Read data
data(grip)

# (b) Select your individual sample using your own seed number
set.seed(650)
index <- sample(3766, 1000)
mydata <- grip[index, ]
dim(mydata)

# (c) Plot grip against age
plot(mydata$age, mydata$grip, xlab = "Age", ylab = "Grip Strength", main = "Scatter plot of Grip Strength against Age")

# (d) Fit the BCCG distribution for grip using the LMS method
gbccg <- gamlss(grip ~ pb(age), sigma.fo = ~pb(age), nu.fo = ~pb(age), data = mydata, family = BCCG)
summary(gbccg)
edf(gbccg)
edfAll(gbccg)  # Check degrees of freedom used for smoothing

# (e) Fit BCT and BCPE distributions using fitted values from the LMS model
gbct <- gamlss(grip ~ pb(age), sigma.fo = ~pb(age), nu.fo = ~pb(age), tau.fo = ~pb(age), data = mydata, family = BCT, start.from = gbccg)
summary(gbct)
edf(gbct)
edfAll(gbct) # Check effective degrees of freedom
# Print the model
gbct

gbcp <- gamlss(grip ~ pb(age), sigma.fo = ~pb(age), nu.fo = ~pb(age), tau.fo = ~pb(age), data = mydata, family = BCPE, start.from = gbccg)
summary(gbcp)
edf(gbcp)
edfAll(gbcp)
# Print the model
gbcp


GAIC(gbccg,gbct,gbcp)





fittedPlot(gbccg, x=mydata$age)
fittedPlot(gbccg,gbct, x=mydata$age)
fittedPlot(gbccg,gbct,gbcp, x=mydata$age)


            
#centile Function in for BCT distribution
centiles(gbct, ylab = "handgrip", xlab = "age", legend = FALSE)
#centiles Function for BCPE distribution
centiles(gbcpe,ylab = "handGrip", xlab = "age", legend = FALSE )
#centile function for BCCG distribution
centiles(gbccg,ylab = "handGrip", xlab = "age", legend = FALSE )


plot(gbct)
title("Residuals for BCT") 
plot(gbcpe)
title("Residuals for BCPE")
plot(gbccg)
title("Residuals for BCCG")



#worm plot for BCT distribution model
wp(gbct)
title("Worm plot for BCT Distribution Model")
#worm plot for BCPE distribution model
wp(gbcpe)
title("Worm plot for BCPE Distribution Model")
#worm plot for BCCG distribution model
wp(gbccg)
title("Worm plot for BCCG Distribution Model")


#Q-statistic plot for BCT, BCPE and BCCG distribution Model
Q.stats(gbct, xvar = mydata$age )
title("BCT")
Q.stats(gbcpe, xvar = mydata$age )
title("BCPE")
Q.stats(gbccg, xvar = mydata$age )
title("BCCG")



#QUESTION 3

# Load libraries
library(tidyverse)

# Read the data set
heart_data <- read.csv("heart.csv")  

# Data Structure Overview
head(heart_data)
str(heart_data)

# Descriptive Statistics
cholesterol <-heart_data$cholesterol
# Plot the histogram
hist(cholesterol, breaks = 25, col ='lightgreen', border = 'black',
     main = 'Histogram of cholesterol', xlab ='cholesterol', ylab = 'Frequency')
gamlss.ggplots:::y_hist(cholesterol)

age <-heart_data$age
# Plot the histogram
hist(age, breaks = 25, col ='lightgreen', border = 'black',
     main = 'Histogram of age', xlab ='age', ylab = 'Frequency')
gamlss.ggplots:::y_hist(age)

resting_bp <-heart_data$resting_bp
# Plot the histogram
hist(resting_bp , breaks = 25, col ='lightblue', border = 'black',
     main = 'Histogram of Resting bp ', xlab ='Resting bp', ylab = 'Frequency')
gamlss.ggplots:::y_hist(resting_bp )

# Plot the histogram of max heart rate
hist(heart_data$max_heart_rate, breaks = 25, col = 'lightblue', border = 'black',
     main = 'Histogram of Max Heart Rate', xlab = 'Max Heart Rate', ylab = 'Frequency')
gamlss.ggplots:::y_hist(max_heart_rate)


summary(heart_data$age)
summary(heart_data$cholesterol)
summary(heart_data$resting_bp)
summary(heart_data$max_heart_rate)

# Explore outliers
boxplot(heart_data$age, main = "Boxplot of Age")
boxplot(heart_data$cholesterol, main = "Boxplot of cholesterol")
boxplot(heart_data$max_heart_rate, main = "Boxplot of max heart rate")
boxplot(heart_data$resting_bp, main = "Boxplot of resting bp")


# Check for missing values
sum(is.na(heart_data))  

summary(heart_data)     



# Load necessary library
library("glmnet")

da <- na.omit(heart_data)

# Define explanatory variables
explanatory_vars <- c("age", "sex", "chest_pain_type", "resting_bp", "cholesterol", 
                      "fasting_blood_sugar", "resting_ecg", "max_heart_rate", 
                      "exercise_angina", "oldpeak", "ST_slope")

# Fit logistic regression model
logistic_model <- glm(target ~ ., data = df[, c(explanatory_vars, "target")], family = binomial)

logistic_model <- glm(target ~ ., data = da, family = binomial)

# Print model summary
summary(logistic_model)


# Fit models
fit_exGAUS <- gamlss(target ~ ., data = da, family = exGAUS)
fit_RG <- gamlss(target ~ ., data = da, family = RG)
fit_GT <- gamlss(target ~ ., data = da, family = GT)
fit_NET<- gamlss(target ~ ., data = da, family = NET)
fit_NO<- gamlss(target ~ ., data = da, family = NO)


# Compute AIC values
AIC_values <- AIC(fit_exGAUS, fit_RG, fit_GT, fit_NET,fit_NO)
AIC_values


m1 <- gamlss(target~., data=da, family= NET)

plot(m1)
title("Residuals for NET") 
wp(m1)
title("Worm plot for NET Distribution Model")
summary(m1)


# Residual Analysis
# Plot histogram of residuals
hist(residuals(m1), main = "Histogram of Residuals", xlab = "Residuals")

# Plot Q-Q plot of residuals
qqnorm(residuals(m1))
qqline(residuals(m1))

# Install and load the car package
install.packages("car")
library(car)

# Calculate VIF
vif_values <- car::vif(m1)

# Print VIF values
print(vif_values)



par(mfrow = c(2, 2))  # Arrange plots in a 2x2 grid
plot(logistic_model, which = 1)  # Residuals vs. Fitted Values Plot
plot(logistic_model, which = 2)  # Normal Q-Q Plot
plot(logistic_model, which = 3)  # Scale-Location Plot
plot(logistic_model, which = 5)  # Residuals vs. Leverage Plot



# Load the ROCR package
library(ROCR)

# Predict using the logistic regression model
predictions <- predict(logistic_model, newdata = da, type = "response")

# Create prediction object
pred <- prediction(predictions, da$target)

# Create performance object
perf <- performance(pred, "tpr", "fpr")

# Plot ROC curve
plot(perf, main = "ROC Curve", col = "blue", lwd = 2)

# Calculate AUC
auc <- performance(pred, "auc")
auc <- as.numeric(auc@y.values)
print(paste("AUC:", auc))
