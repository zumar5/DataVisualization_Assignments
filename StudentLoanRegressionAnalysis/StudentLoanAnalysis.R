setwd("C:/Users/Z/Desktop/Evening MBA Program/Summer 2025 - OMSA/ISYE 6414 - Reg/Project/Project-Student Loan Debt")

install.packages("dplyr")
library("dplyr")

process_shed_data <- function(df) {
  df %>%
    dplyr::select(
      YEAR,
      state_of_residence = ppstaten,
      have_student_loan_debt = SL1,
      #loan_amount = SL3,
      loan_monthly_payment = SL4,
      #loan_impact = X12_g,
      behind_on_loan_payments = SL6,
      #income_category = inc_4cat_50k,
      #education_level = educ_4cat,
      race = ppethm,
      gender = ppgender,
      race_combined = ppracem,
      age_category = ppagecat,
      #marital_status = ppmarit5,
      #employment_status = ppemploy
    ) %>%
    dplyr::filter(
      have_student_loan_debt == "Yes",
      #loan_impact != "",
      loan_monthly_payment != ""
    ) %>%
    dplyr::mutate(state_of_residence = toupper(state_of_residence))
}

collegeScoreCard23_24 <- read.csv('./CollegeScoreCard/MERGED2023_24_PP.csv') 
collegeScoreCard23_24$YEAR = "2023"

collegeScoreCard22_23 <- read.csv('./CollegeScoreCard/MERGED2022_23_PP.csv') 
collegeScoreCard22_23$YEAR = "2022"

collegeScoreCard21_22 <- read.csv('./CollegeScoreCard/MERGED2021_22_PP.csv')
collegeScoreCard21_22$YEAR = "2021"

collegeScoreCard20_21 <- read.csv('./CollegeScoreCard/MERGED2020_21_PP.csv') 
collegeScoreCard20_21$YEAR = "2020"

collegeScoreCard19_20 <- read.csv('./CollegeScoreCard/MERGED2019_20_PP.csv')
collegeScoreCard19_20$YEAR = "2019"

collegeScoreCard18_19 <- read.csv('./CollegeScoreCard/MERGED2018_19_PP.csv') 
collegeScoreCard18_19$YEAR = "2018"

collegeScoreCard17_18 <- read.csv('./CollegeScoreCard/MERGED2017_18_PP.csv') 
collegeScoreCard17_18$YEAR = "2017"

collegeScoreCard16_17 <- read.csv('./CollegeScoreCard/MERGED2016_17_PP.csv') 
collegeScoreCard16_17$YEAR = "2016"

collegeScoreCard_all_years <- bind_rows(
  collegeScoreCard23_24,
  collegeScoreCard22_23,
  collegeScoreCard21_22,
  collegeScoreCard20_21,
  collegeScoreCard19_20,
  collegeScoreCard18_19,
  collegeScoreCard17_18,
  collegeScoreCard16_17
)

collegeScoreCard_all_years <- collegeScoreCard_all_years[,c("YEAR","UNITID","OPEID","INSTNM","HBCU","CITY","STABBR",
                                                            "TUITIONFEE_IN","TUITIONFEE_OUT",
                                                            "ZIP","GRAD_DEBT_MDN_SUPP","PCTPELL_DCS_POOLED_SUPP",
                                                            "MD_EARN_WNE_P10", "ADM_RATE","MD_FAMINC","PCTPELL",
                                                            "UGDS_WHITE","UGDS_BLACK","UGDS_HISP",
                                                            "UGDS_ASIAN","UGDS_AIAN","UGDS_NHPI",
                                                            "UGDS_2MOR","UGDS_NRA","UGDS_UNKN",
                                                            "IRPS_WHITE","IRPS_BLACK","IRPS_HISP",
                                                            "IRPS_ASIAN","IRPS_AIAN","IRPS_NHPI",
                                                            "IRPS_2MOR","IRPS_NRA","IRPS_UNKN")]
collegeScoreCard_all_years <- collegeScoreCard_all_years %>%
  rename(UnitID = UNITID)

collegeScoreCard_all_years


# Read the dataset
shed24 <- read.csv("./SHED/public2024.csv")
shed24$YEAR <- "2024"

shed23 <- read.csv("./SHED/public2023.csv")
shed23$YEAR <- "2023"

shed22 <- read.csv("./SHED/public2022.csv")
shed22$YEAR <- "2022"

shed21 <- read.csv("./SHED/public2021.csv")
shed21$YEAR <- "2021"

shed20 <- read.csv("./SHED/public2020.csv")
shed20$YEAR <- "2020"

shed19 <- read.csv("./SHED/public2019.csv")
shed19$YEAR <- "2019"

shed18 <- read.csv("./SHED/public2018.csv")
shed18$YEAR <- "2018"

shed17 <- read.csv("./SHED/public2017.csv")
shed17$YEAR <- "2017"

shed16 <- read.csv("./SHED/public2016.csv")
shed16$YEAR <- "2016"

# Process
shed24_filtered <- process_shed_data(shed24)
shed23_filtered <- process_shed_data(shed23)
shed22_filtered <- process_shed_data(shed22)
shed21_filtered <- process_shed_data(shed21)
shed20_filtered <- process_shed_data(shed20)
shed19_filtered <- process_shed_data(shed19)
shed18_filtered <- process_shed_data(shed18)
shed17_filtered <- process_shed_data(shed17)
shed16_filtered <- process_shed_data(shed16)

# Combine 
shed_all_years <- bind_rows(
  shed24_filtered,
  shed23_filtered,
  shed22_filtered,
  shed21_filtered,
  shed20_filtered,
  shed19_filtered,
  shed18_filtered,
  shed17_filtered,
  shed16_filtered
)

# Aggregate to avoid duplicates when joining

# Map loan_monthly_payment to numeric midpoint
payment_mapping <- c(
  "$1 to $99" = 50,
  "$100 to $199" = 150,
  "$200 to $299" = 250,
  "$300 to $399" = 350,
  "$400 to $499" = 450,
  "$500 to $999" = 750,
  "$1,000 or above" = 1000
)

shed_all_years$payment_num <- payment_mapping[shed_all_years$loan_monthly_payment]

# Aggregate survey data by state
shed_all_years_agg <- shed_all_years %>%
  group_by(YEAR, state_of_residence) %>%
  summarise(
    avg_monthly_payment = mean(payment_num, na.rm = TRUE),
    pct_behind_on_loans = mean(behind_on_loan_payments == "Yes", na.rm = TRUE),
    survey_count = n(),
    .groups = "drop"
  )
shed_all_years_agg

ipeds_df <- read.csv('./IPEDS/Transposed_Pivoted_Data_7-17-2025.csv',
                     stringsAsFactors = FALSE, 
                     check.names = FALSE,
                     na.strings = c("", "NA"))

# Identify likely metric columns
metric_cols <- setdiff(names(ipeds_df), c("UnitID", "Institution Name", "YEAR"))

# Convert all metric columns to numeric
ipeds_df[metric_cols] <- lapply(ipeds_df[metric_cols], function(x) as.numeric(as.character(x)))

# Replace NA values in those columns with 0
ipeds_df[metric_cols] <- lapply(ipeds_df[metric_cols], function(x) ifelse(is.na(x), 0, x))

# Keep rows where all metric columns are not NA
ipeds_df_clean <- ipeds_df[complete.cases(ipeds_df[, metric_cols]), ]

# Change year value
ipeds_df_clean$YEAR <- sub("-.*", "", ipeds_df_clean$YEAR)
ipeds_df_clean

collegeScoreCard_all_years[collegeScoreCard_all_years == ""] <- NA
ipeds_df_clean[ipeds_df_clean == ""] <- NA
shed_all_years[shed_all_years == ""] <- NA

# left joins using YEAR and UnitID
merged_df <- collegeScoreCard_all_years %>%
  left_join(ipeds_df_clean, by = c("YEAR", "UnitID")) 

final_merged <- merged_df %>%
  left_join(shed_all_years_agg, by = c("YEAR", "STABBR" = "state_of_residence"))

# Replace NA in numeric columns with 0
numeric_cols <- sapply(merged_df, is.numeric)
merged_df[numeric_cols] <- lapply(merged_df[numeric_cols], function(x) ifelse(is.na(x), 0, x))

final_merged 

analysis_df <- final_merged[, c(8, 9, 11, 13, 15, 17:25)]

clean_df <- analysis_df[!is.na(analysis_df$GRAD_DEBT_MDN_SUPP), ]
clean_df$MD_EARN_WNE_P10[is.na(clean_df$MD_EARN_WNE_P10)] <- 0
clean_df$MD_FAMINC[is.na(clean_df$MD_FAMINC)] <- 0

clean_df$GRAD_DEBT_MDN_SUPP[clean_df$GRAD_DEBT_MDN_SUPP == "PS"] <- NA
clean_na <- na.omit(clean_df)
clean_na$MD_FAMINC <- as.numeric(as.character(clean_na$MD_FAMINC))
clean_na$GRAD_DEBT_MDN_SUPP <- as.numeric(as.character(clean_na$GRAD_DEBT_MDN_SUPP))


set.seed(100)
clean_na <- clean_na[, c(3, 1, 2, 4:ncol(clean_na))]
testRows = sample(nrow(clean_na),0.2*nrow(clean_na))
test_data = clean_na[testRows, ]
train_data = clean_na[-testRows, ]

full_model <- lm(GRAD_DEBT_MDN_SUPP ~ ., data = train_data)
summary(full_model)

null_model <- lm(GRAD_DEBT_MDN_SUPP ~ 1, data = train_data)


###Stepwise Forward, Backward, and Both
stepwise_forward <- step(null_model, 
                         scope = list(lower = null_model, upper = full_model), 
                         direction = "forward", 
                         trace = FALSE)
summary(stepwise_forward)

stepwise_backward <- step(full_model, direction = "backward", trace=FALSE)
summary(stepwise_backward)


stepwise_forward_backward <- step(null_model, 
                                  scope = list(lower = null_model, upper = full_model),
                                  direction = "both", trace=FALSE)
summary(stepwise_forward_backward)

anova(stepwise_forward_backward, full_model, test = "Chisq")


###Ridge Regression
library(glmnet)

#select predictors for matrix (exclude response variable)
x = model.matrix(GRAD_DEBT_MDN_SUPP ~ ., train_data)[,-1]
y_train <- as.numeric(as.character(train_data$GRAD_DEBT_MDN_SUPP))

#fit model, perform 10 fold CV, extract optimal lambda
cv_ridge_model = cv.glmnet(x, y_train, alpha=0, nfolds=10)

ridge_model = glmnet(x, train_data$GRAD_DEBT_MDN_SUPP, alpha = 0, nlambda = 100)

# Extract coefficients at the optimal lambda:
coef(ridge_model, s=cv_ridge_model$lambda.min)

plot(ridge_model, xvar = "lambda", label = TRUE, lwd = 2)
title("Ridge Regression")
abline(v=log(cv_ridge_model$lambda.min),col='red',lty = 2,lwd=2)


###Group Lasso
library(gglasso)
x_group <- model.matrix(GRAD_DEBT_MDN_SUPP ~ ., train_data)[, -1]
y_group <- train_data$GRAD_DEBT_MDN_SUPP

groups=c(1,1,2,2,3,3,3,3,3,3,3,3,3)
cv_group_lasso_model <- cv.gglasso(x_group, 
                                   y_group, 
                                   group=groups,
                                   loss="ls",
                                   nfolds=10)

group_lasso_model = gglasso(x_group, 
                            y_group, 
                            nlambda = 100,
                            group = groups, 
                            loss="ls")

coef(group_lasso_model, s=cv_group_lasso_model$lambda.min)
plot(group_lasso_model, xvar="lambda", lwd=2)
title("Group Lasso")
abline(v=log(cv_group_lasso_model$lambda.min), col='black', lty=2, lwd=2)

###Lasso
x_lasso <- model.matrix(GRAD_DEBT_MDN_SUPP ~ ., train_data)[, -1]

# Convert factor to numeric
y_lasso <- train_data$GRAD_DEBT_MDN_SUPP  

# Perform Lasso with cross-validation to find the optimal lambda perform 10 fold cv
cv_lasso_model <- cv.glmnet(x_lasso, y_lasso, alpha = 1, nfolds = 10)

# Optimal lambda from cross-validation
lasso_lambda <- cv_lasso_model$lambda.min
lasso_model <- glmnet(x_lasso, y_lasso, alpha = 1, nlambda = 100)
coef(lasso_model, s = cv_lasso_model$lambda.min)
plot(lasso_model, xvar = "lambda", label = TRUE)
title("Lasso/Elastic Net")
abline(v = log(cv_lasso_model$lambda.min), col = "red", lty = 2, lwd = 2)


###Elastic Net
cv_elastic_net_model <- cv.glmnet(x_lasso, y_lasso, alpha = 0.5, nfolds = 10)

# Optimal lambda from cross-validation
elastic_net_lambda <- cv_elastic_net_model$lambda.min
elastic_net_model <- glmnet(x_lasso, y_lasso, alpha = 0.5, nlambda = 100)
coef(elastic_net_model, s = cv_elastic_net_model$lambda.min)
plot(elastic_net_model, xvar = "lambda", label = TRUE)
abline(v = log(cv_elastic_net_model$lambda.min), col = "red", lty = 2, lwd = 2)


###PCA
library(car)
vif(full_model)
max(10, 1/(1-summary(full_model)$r.squared))
#Race groups have high VIF score, meaning that there is multi-collinearity within the race groups
race_vars <- clean_na[, 6:14]

# Perform PCA
pca_result <- prcomp(race_vars, scale. = TRUE)

# Summary of PCA (variance explained)
summary(pca_result)

# Scree plot to visualize variance explained by each component
plot(pca_result, type = "l", main = "Scree Plot of Principal Components")
pca_scores <- pca_result$x
race_pcs <- pca_scores[, 1:3]
pca_result$rotation

# Rename columns for clarity
colnames(race_pcs) <- c("WhiteVsOther", "Black/HispanicVsOther", "BlackVsHispanic")

# Combine with clean_na after removing original race variables
clean_pca <- cbind(clean_na[, -c(5:13)], race_pcs)
testRows_pca = sample(nrow(clean_pca),0.2*nrow(clean_pca))
test_pca_data = clean_pca[testRows_pca, ]
train_pca_data = clean_pca[-testRows_pca, ]

pca_model <- lm(GRAD_DEBT_MDN_SUPP ~ ., data = train_pca_data)
summary(pca_model)
vif(pca_model)


###Interaction Terms
interaction_model <- lm(GRAD_DEBT_MDN_SUPP ~ TUITIONFEE_IN*TUITIONFEE_OUT+MD_EARN_WNE_P10+MD_FAMINC+
                          UGDS_WHITE*UGDS_BLACK*UGDS_HISP+UGDS_ASIAN+UGDS_AIAN+UGDS_NHPI+UGDS_2MOR+
                          UGDS_NRA+UGDS_UNKN, data = train_data)
summary(interaction_model)
vif(interaction_model)


###Predict
predict_full_model = predict(full_model, newdata = test_data, type='response')

predict_stepwise_forward=predict(stepwise_forward, newdata = test_data, type='response')
predict_stepwise_backward=predict(stepwise_backward, newdata = test_data, type='response')
predict_stepwise_both=predict(stepwise_forward_backward, newdata = test_data, type='response')

test_x=model.matrix(GRAD_DEBT_MDN_SUPP ~ ., test_data)[, -1]
predict_ridge = predict(ridge_model, newx = test_x, s = cv_ridge_model$lambda.min, type = "response")
colnames(predict_ridge) <- "Ridge"
predict_group <- predict(group_lasso_model, test_x, s = cv_group_lasso_model$lambda.min, type = "link")
predict_lasso <- predict(lasso_model, newx = test_x, s = lasso_lambda, type = "response")
colnames(predict_lasso) <- "Lasso"
predict_elastic_net <- predict(elastic_net_model, newx = test_x, s = elastic_net_lambda, type = "response")
colnames(predict_elastic_net) <- "ElasticNet"
predict_pca <- predict(pca_model, newdata = test_pca_data, type='response')
predict_interaction <- predict(interaction_model, newdata = test_data, type='response')

mspe <- data.frame(
  Model = c("Full Model", "Stepwise Forward", "Stepwise Backward", "Stepwise Both",
            "Ridge", "Group Lasso", "Lasso", "Elastic Net", "PCA", "Interaction"),
  MSPE = c(
    mean((test_data$GRAD_DEBT_MDN_SUPP - predict_full_model)^2),
    mean((test_data$GRAD_DEBT_MDN_SUPP - predict_stepwise_forward)^2),
    mean((test_data$GRAD_DEBT_MDN_SUPP - predict_stepwise_backward)^2),
    mean((test_data$GRAD_DEBT_MDN_SUPP - predict_stepwise_both)^2),
    mean((test_data$GRAD_DEBT_MDN_SUPP - predict_ridge)^2),
    mean((test_data$GRAD_DEBT_MDN_SUPP - predict_group)^2),
    mean((test_data$GRAD_DEBT_MDN_SUPP - predict_lasso)^2),
    mean((test_data$GRAD_DEBT_MDN_SUPP - predict_elastic_net)^2),
    mean((test_pca_data$GRAD_DEBT_MDN_SUPP - predict_pca)^2),
    mean((test_data$GRAD_DEBT_MDN_SUPP - predict_interaction)^2)
  )
)
mspe

