### MGT6314 Project

### Load data
diabetes = read.csv("diabetes_data.csv")

#Clean up data. Not all data points were entered
diabetes_filter = diabetes[diabetes$Insulin != 0,]
dim(diabetes_filter)
#Start with pairing data to see if there are any tells/signs
pairs(diabetes_filter[, c('Pregnancies', 'Glucose', 'BloodPressure', 'SkinThickness', 'Insulin', 'BMI','Age','Outcome','DiabetesPedigreeFunction')])

#Determine models based on significance, interactions, etc.
fit_all = glm(Outcome ~ ., data=diabetes_filter, family='binomial')
summary(fit_all)

fit_some = glm(Outcome ~ Insulin + Glucose + SkinThickness + BMI + Age + Pregnancies, data = diabetes_filter)
summary(fit_some)

fit_some = lm(Outcome ~ Insulin + Glucose + SkinThickness + BMI + Age + Pregnancies, data = diabetes_filter)
summary(fit_some)


fit_some_l = glm(Outcome ~ log(Insulin + Glucose + SkinThickness + BMI + Age + Pregnancies), data = diabetes_filter, family = 'binomial')
summary(fit_some_l)

fit_some_l = lm(Outcome ~ log(Insulin + Glucose + SkinThickness + BMI + Age + Pregnancies), data = diabetes_filter)
summary(fit_some_l)

fit1 = glm(Outcome ~ log(Insulin + Glucose), data = diabetes_filter, family = 'binomial')
summary(fit1)

fit_gip = lm(Glucose + Insulin ~ Pregnancies, data = diabetes_filter)
summary(fit_gip)

fit2 = lm(Outcome ~ BMI+log(Age), data = diabetes_filter)
summary(fit2)

fit3 = lm(Outcome ~ log(Glucose + Insulin) + log(Age) + BMI, data = diabetes_filter)
summary(fit3)

#Training Data
set.seed(10)
testing = sample(1:nrow(diabetes_filter),200)

fit_model = lm(Outcome ~ log(Glucose + Insulin) + log(Age) + BMI, data = diabetes_filter[-testing,])
summary(fit_model)
df = predict(fit_model, newdata = diabetes_filter[testing,])
actual = diabetes_filter[testing,]
write.csv(df, file = "TestData.csv")
write.csv(actual, file = "ActualData.csv")
