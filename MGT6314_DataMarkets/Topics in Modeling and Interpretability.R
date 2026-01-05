###########################
#
# Copyright (C) Chris Gu.
#
###########################


# Example: Look at a sample data set
# To load a library, use the library(library_name) function with the library name as argument
library(MASS)
# To see the first few lines of the data
head(Cars93)

# To see the type of data object
class(Cars93)
# class gives you the general object type, typeof gives you more specific object type
class(Cars93$Price)
typeof(Cars93$Price)
Cars93$Price
# six point summary of numeric vector
summary(Cars93$Price)

class(Cars93$Manufacturer)
Cars93$Manufacturer
# When you use summary on a factor it does not print out the six point summary, rather it prints out the possible values and the frequency that they occur.
summary(Cars93$Manufacturer)


## Basic Numerical Descriptions

summary(1:9)

summary(Cars93$Price)
mean(Cars93$Price)
median(Cars93$Price)
quantile(Cars93$Price)
min(Cars93$Price)
max(Cars93$Price)
var(Cars93$Price)
sd(Cars93$Price)
sum(Cars93$Price)



## Current working directory
# If you are using RStudio, you can change the working directory from the Menu: "Session" \ "Set Working Directory". 
# Or you can use the setwd() command.
setwd('../')



## Reading and writing CSV files

# It is rare to have just a few data points that you do not mind typing in at the prompt. It is much more common to have a lot of data points that exists in the form of table. We have Cars93, which is already in the memory. 
# Now we will first save that dataframe into a csv file, and then read it back into memory. 

# The csv file is called “comma separated values” (csv). That is, each line contains a row of values which can be numbers or letters, and each value is separated by a comma. We also assume that the very first row contains a list of labels. The idea is that the labels in the top row are used to refer to the different columns of values.

# We use write.csv function to save the file, where the first argument is the dataframe or matrix to save, and the file argument specifies the location and the filename. row.names=F will turn off saving the row name, which is usually just the row number.
write.csv(Cars93, file='Cars93.csv', row.names=F)

# We use read.csv function to read the file, where the output is the dataframe or matrix to load data into, and the file argument specifies the location and the filename.
Cars_copy = read.csv(file='Cars93.csv')
head(Cars_copy)
head(Cars93)
dim(Cars_copy)
dim(Cars93)
all.equal(Cars93, Cars_copy)
# reset the level of Origin
Cars_copy$Origin = factor(Cars_copy$Origin, levels=c('USA', 'non-USA'))

## Plots
# Histogram plots the frequencies that data appears within certain ranges. 
# To plot a histogram of the data use the “hist” command:
hist(Cars93$Price)
# We can add plot title and labels
hist(Cars93$Price, main="Price Distribution", xlab='Price')
# Histogram can only plot numeric values. The following raises an error
hist(Cars93$Origin)


# As you can see R will automatically calculate the intervals to use. There are many options to determine how to break up the intervals. You can specify the number of breaks to use using the breaks option. Here we look at the histogram for various numbers of breaks:
hist(Cars93$Price, breaks=2)
hist(Cars93$Price, breaks=4)
hist(Cars93$Price, breaks=8)

# You can also vary the size of the domain using the xlim option. This option takes a vector with two entries in it, the left value and the right value:
hist(Cars93$Price, xlim=c(10,30), breaks=8)

# You can specify the bin endpoints as well
hist(Cars93$Price, breaks=c(0,10,30,80))

# Change color
hist(Cars93$Price, breaks=c(0,10,30,80), col='lightblue')

# A boxplot provides a graphical view of the median, quartiles, maximum, minimum, and outliers of a data set. 
boxplot(Cars93$Price)
# There are a large number of options for this command. To see more of the options see the help page:
?boxplot
# As an example you can specify that the boxplot be plotted horizontally by specifying the horizontal option:
boxplot(Cars93$Price, main="Price Distribution", xlab='Price',
        horizontal=TRUE)

# The boxplot command can be used to plot a separate box plot for each level. In this case the data is held in “Cars93$Price,” and the different levels are stored as factors in “Cars93$Origin.” The command to create different boxplots is the following:
boxplot(Cars93$Price~Cars93$Origin)
# This plot illustrates the idea of conditional distribution and conditional mean as a function of some other variable. The overall price distribution can be further partitioned according to some other variable, which is Origin in this case. If there is explanatory power of this other variable, then we will see a separation of the price distribution for different levels of Origin. This is the underlying mechanism of regression or any other predictive mdoeling methodology.


# A scatter plot provides a graphical view of the relationship between two sets of numbers. 
# The command to plot each pair of points as an x-coordinate and a y-coorindate is “plot:”
plot(Cars93$Price, Cars93$Weight)
plot(Cars93$Price, Cars93$Horsepower)
# you should always annotate your graphs. The title and labels can be specified in exactly the same way as with the other plotting commands:
plot(Cars93$Price, Cars93$Horsepower, 
     main = 'Relationship Between Price and Horsepower',
     xlab = 'Price',
     ylab = 'Horsepower')

# There are times that you want to explore a large number of relationships. A number of relationships can be plotted at one time using the pairs command. The idea is that you give it a matrix or a data frame, and the command will create a scatter plot of all combinations of the data.
pairs(Cars93[, c('Price', 'MPG.city', 'MPG.highway', 'Cylinders', 'EngineSize', 'Horsepower')])

# The plot command will try to produce the appropriate plots based on the data type. For factor, plot will produce bar plots with the y-axis being the frequency, and the x-axis being the factor level.
plot(Cars93$Cylinders, xlab='Number of Cylinders', ylab='Frequency')


# To SAVE plot, the easiest way is to use "Export" in RStudio.


## Linear Regression
library(MASS)

# check linearity and homogeneity
plot(Cars93$Price, Cars93$Horsepower)
plot(log(Cars93$Price), Cars93$Horsepower)
plot(log(Cars93$Price), log(Cars93$Horsepower))

# We try to explain the price variation
fit = lm(log(Price) ~ log(Horsepower), data=Cars93)
# coefficients of regression
coef(fit)
# prints the summary of regression.
summary(fit)
# The intercept means: when log(Horsepower) = 0, the level of log(Price) = -2.46
# The intercept means: when exp(log(Horsepower)) = exp(0), the level of exp(log(Price)) = exp(-2.46)
# The intercept means: when Horsepower = 1, the level of Price = 0.085
# Pay attention to the significance level of the coefficients.
# Pay attention to the significance level of R^2 fit of the model.

# Categorical variable such as Type will have separate effect for each of its level. Factor can be used to achieve this automatically.
fit = lm(log(Price) ~ Type, data=Cars93)
summary(fit)
# Note that the reference level is the first level
levels(Cars93$Type)
# To get the mean effect for each level, you will need to add the effect of each level to the reference level
coef(fit)
# The intercept captures the mean effect of Type being Compact (the reference level) on price. In this case, there is no other covariate besides Type to consider.
coef(fit)['(Intercept)']
# Mean effect of Type being Large on price is the intercept (the reference level) plus the coefficient for TypeLarge
coef(fit)['(Intercept)'] + coef(fit)['TypeLarge']

# We can reset the reference level of a factor
Cars93$TypeM = factor(Cars93$Type, 
                     levels=c("Large", "Compact", "Midsize", "Small", "Sporty", "Van"))
# Rerun the regression
fit = lm(log(Price) ~ TypeM, data=Cars93)
summary(fit)
# The intercept captures the mean effect of Type being Large (the reference level) on price. 
coef(fit)['(Intercept)']
# Mean effect of Type being Compact on log price is the intercept (the reference level) plus the coefficient for TypeCompact
coef(fit)['(Intercept)'] + coef(fit)['TypeMCompact']

# Prediction is easy
fit = lm(log(Price) ~ log(Horsepower), data=Cars93)
predict_data = data.frame(Horsepower=c(55, 80, 300))
predict(fit, newdata = predict_data)

fit = lm(log(Price) ~ TypeM, data=Cars93)
predict_data = data.frame(TypeM=factor(c('Large', 'Van', 'Sporty'),
                                       levels = c('Large', 'Compact', 'Midsize', 'Small', 'Sporty', 'Van')))
predict(fit, newdata = predict_data)



## Interpretation
# Having Horsepower explains a lot in addition to Type on Price
fit = lm(log(Price) ~ log(Horsepower) + Type, data=Cars93)
summary(fit)
# Origin explains something more than Horsepower
fit = lm(log(Price) ~ log(Horsepower) + Origin, data=Cars93)
summary(fit)
# Manufacturer also explains something more than Horsepower
fit = lm(log(Price) ~ log(Horsepower) + Manufacturer, data=Cars93)
summary(fit)


# PRACTICE: interpret the coefficient of the intercept, Horsepower, TypeMidsize, and Originnon-USA
fit = lm(log(Price) ~ log(Horsepower) + Type + Origin, data=Cars93)
summary(fit)

# Having both Manufacturer and Origin causes collinearity, i.e. one variable can completely explain the other variable, and you will see NA being produced for the coefficients for the redundant variable.
fit = lm(log(Price) ~ log(Horsepower) + Manufacturer + Origin, data=Cars93)
summary(fit)


## Interaction
fit = lm(log(Price) ~ log(Horsepower) * MPG.city, data=Cars93)
summary(fit)

fit = lm(log(Price) ~ log(Horsepower) * Origin, data=Cars93)
summary(fit)


# PRACTICE: predict log price for the following 2 situations:
# 1. Horsepower = 5, Origin = USA
# 2. Horsepower = 10, Origin = non-USA

fit_1 = lm(log(Price) ~ log(Horsepower)+Origin, data=Cars93)
predict_data_2 = data.frame(Horsepower=5,Origin = "USA")
predict(fit_1, newdata = predict_data_2)

fit_2 = lm(log(Price) ~ log(Horsepower)+Origin, data=Cars93)
predict_data_3 = data.frame(Horsepower=10,Origin = "non-USA")
predict(fit_1, newdata = predict_data_3)
