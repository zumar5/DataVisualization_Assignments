###########################
#
# Copyright (C) Chris Gu.
#
###########################


email = read.csv("email.csv")

View(email)

# fit the full model
fit = glm(spam ~ ., data=email, family='binomial')
# We are warned that some emails are clearly spam or not spam. 
# This is called ‘perfect separation’. For certain data, when the number of covariates is large, you can have perfect separation. 
# – The presence of the name of the email receipient George is very predictive of spam or not
# – The absence of the name George is not as predictive, and we need something else
table(factor(email$spam, levels=c(0,1), labels=c("not-spam", "spam")), 
      factor(email$word_george, levels=c(0,1), labels=c("(no george)", "george")))

# the coefficients (back to slide)
b = coef(fit)
b["word_george"] # having 'George' in email => NOT SPAM
b["char_dollar"] # having '$' in email => SPAM

# summary
summary(fit)

# predict spam v not for first 4 obsv
# predict log odds
predict(fit, newdata=email[1:4,])
# predict conditional probability
predict(fit, newdata=email[1:4,], type="response")


# Regularized logistic regression
library(glmnet)

#reg = glmnet(x,y, family = 'binomial', alpha=1, nlambda = 100)
#plot(reg)

# Non-regularized
fit1 = glmnet(as.matrix(email[, -58]), as.numeric(email[, 58]), 
              family = 'binomial', lambda = 0)
# Lasso
fit1 = glmnet(as.matrix(email[, -58]), as.numeric(email[, 58]), 
                   family = 'binomial', alpha = 1, nlambda=100)
plot(fit1)
# The actual sequence of lambda values used
fit1$lambda
# The matrix of coefficients
fit1$beta
# Plot the regularization path
plot(fit1)
# The vector of R^2 for each lambda values used
fit1$dev.ratio
plot(fit1$dev.ratio)

# Prediction
pred = predict(fit1, as.matrix(email[1:4, -58]), type = 'response', s = 0.1)





# Model selection using 10-fold cross-validation
set.seed(17)
testing = sample(1:nrow(email), 1000)
# Deviance as performance measure
cvob1 = cv.glmnet(as.matrix(email[-testing, -58]), as.numeric(email[-testing, 58]), 
                  family = 'binomial', alpha = 1,
                  type.measure="deviance", nfolds=10)
# MSE, or prediction error, as performance measure
cvob1 = cv.glmnet(as.matrix(email[-testing, -58]), as.numeric(email[-testing, 58]), 
                  family = 'binomial', alpha = 1,
                  type.measure="mse", nfolds=10)
# Plot performance measure vs lambda
plot(cvob1)
# Model coefficient for the lambda with the best performance measure
coef(cvob1, s = "lambda.min")
# Prediction error on test data
predicted = round(predict(cvob1, newx = as.matrix(email[testing, -58]), s = "lambda.min", type='response'))
mean(predicted != email[testing, 58])
