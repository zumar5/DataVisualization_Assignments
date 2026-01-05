## Project

setwd('C:/Users/Z/Desktop/Evening MBA Program/Fall2024 - OMSA/ISYE-7406 Data Mining')
install.packages('faraway')
library('faraway')
install.packages('corrplot')
library('corrplot')

chd <- wcgs
write.csv(chd, file = "CHD.csv")
chd_clean <- read.csv("CHD.csv")

## Exploratory Analysis
dim(chd_clean);
set.seed(1234)

xcolnames <- colnames(chd_clean[,1:12])

## Histogram
par(mfrow = c(4,3))
lapply(xcolnames, function(x) {
  hist(chd_clean[[x]], main = paste("Histogram of", x), xlab = x)
})
dev.off()
par(mfrow = c(1, 1))

## Scatter Plot
par(mfrow = c(4, 3))
lapply(xcolnames, function(x) {
  plot(chd_clean[[x]], chd_clean[,1], main = paste("Scatterplot of", x), xlab = x, ylab = "CHD01");
  abline(lm(chd_clean[,1] ~ chd_clean[[x]]))
})
dev.off()
par(mfrow = c(1, 1))

## Boxplot
par(mfrow = c(4, 3))
lapply(xcolnames, function(x) {
  boxplot(chd_clean[[x]], main = paste("Boxplot of", x), xlab = x)
});
dev.off()
par(mfrow = c(1, 1))

## Correlation Matrix
correlation_matrix <- round(cor(chd_clean[,1:12]),2);
correlation_matrix
corrplot(correlation_matrix, method="color")
heatmap(abs(correlation_matrix), symm = TRUE, cexRow = 1, cexCol = 1, Colv=NA, Rowv=NA, scale="column", main="CHD Heatmap")
dev.off()

## Split into Test and Training Data
## Split Data into Train and Test
n = dim(chd_clean)[1]; # total data points
n1 = ceiling(n*0.2); # 20% of data is test

flag = sort(sample(1:n, n1));
chdtrain = chd_clean[-flag,1:12];
chdtest = chd_clean[flag,1:12];

## Models
trainerr <- NULL;
testerr <- NULL;

## Linear Regression
linmod <- lm(chd01 ~ ., data = chdtrain); 
predlin<- predict(linmod, chdtrain[,2:12])
ylin <- ifelse(predlin < 0.5, 0, 1)
trainerr <- c(trainerr, mean( ylin != chdtrain[,1]))
y2lin <- ifelse(predict(linmod,chdtest[,2:12]) < 0.5, 0,1)
testerr <- c(testerr, mean(y2lin != chdtest$chd01))

## Naives Bayes
library(e1071)
nbmod <- naiveBayes(chdtrain[,2:12], chdtrain[,1])
nbpred <- predict(nbmod, chdtrain[,2:12]);
trainerr <- c(trainerr, mean( nbpred != chdtrain$chd01))
testerr <- c(testerr, mean( predict(nbmod,chdtest[,2:12]) != chdtest$chd01))

## LDA
library(MASS)
ldamod <- lda(chdtrain[,2:12], chdtrain[,1])

ldapred <- predict(ldamod, chdtrain[,2:12])
trainerr <- c(trainerr, mean( ldapred$class != chdtrain$chd01))
ldapred2 <- predict(ldamod, chdtest[,2:12])
testerr <- c(testerr, mean( ldapred2$class != chdtest$chd01))

## Ridge Regression
library(MASS);

chdtrain.ridge <- lm.ridge( chd01 ~ ., data = chdtrain, lambda= seq(0,100,0.001));
indexopt <-  which.min(chdtrain.ridge$GCV);

chdtrain.ridge$coef[,indexopt];
ridge.coeffs = chdtrain.ridge$coef[,indexopt]/ chdtrain.ridge$scales;
intercept = -sum( ridge.coeffs  * colMeans(chdtrain[,2:12] )  )+ mean(chdtrain[,1]);
pred1rr <- as.matrix(chdtrain[,2:12]) %*% as.vector(ridge.coeffs) + intercept;
trainerr <- c(trainerr, mean((pred1rr - chdtrain[,1])^2));

pred2rr <- as.matrix(chdtest[,2:12]) %*% as.vector(ridge.coeffs) + intercept;
testerr <-  c(testerr, mean((pred2rr - chdtest[,1])^2));

## Log
library(nnet)
logmod <- multinom( chd01 ~ ., data=chdtrain);
predlog<- predict(logmod, chdtrain[,2:12])
trainerr <- c(trainerr, mean( predlog != chdtrain$chd01))
testerr <- c(testerr, mean(predict(logmod,chdtest[,2:12]) != chdtest$chd01))

## KNN
library(class)
ktrainerr = NULL
ktesterr = NULL
kk = 1:10
for (i in 1:length(kk)){
  knnpred <- knn(chdtrain[,2:12], chdtrain[,2:12], chdtrain[,1], k=i)
  ktrainerr[i]<-mean( knnpred != chdtrain[,1])
  ktesterr[i]<-mean( knn(chdtrain[,2:12], chdtest[,2:12],
                         chdtrain[,1], k=i) != chdtest[,1])
}
ktrainerr
ktesterr
plot(kk, ktesterr, ylab = "Mean Error", xlab = "k Value", title("Testing Error for CHD"))
plot(kk, ktrainerr, ylab = "Mean Error", xlab = "k Value", title("Training Error for CHD"))


## Tree
library(rpart)
## grow tree
rpart.chd <- rpart(chd01 ~ .,data=chdtrain, method="class", parms=list(split="gini"))
opt <- which.min(rpart.chd$cptable[, "xerror"]); 
cp1 <- rpart.chd$cptable[opt, "CP"];
rpart.pruned1 <- prune(rpart.chd,cp=cp1);
plot(rpart.pruned1)
text(rpart.pruned1)

y1hatc <- ifelse(predict(rpart.pruned1,chdtrain)[,1] < 0.5, 0, 1)
treetrainerr <- sum(y1hatc != chdtrain[,1])/length(chdtrain[,1])
trainerr <- c(trainerr, treetrainerr)
y2hatc <- ifelse(predict(rpart.pruned1, chdtest)[,1] < 0.5, 0, 1);
treetesterr <- sum(y2hatc != chdtest[,1])/length(chdtest[,1])
testerr <- c(testerr, treetesterr)

## Random Forest
library(randomForest)
rf1 <- randomForest(as.factor(chd01) ~., data=chdtrain, 
                    importance=TRUE)
rf.train = predict(rf1, chdtrain, type = 'class')
trainerr <- c(trainerr, mean(rf.train != chdtrain[,1]))
rf.pred = predict(rf1, chdtest, type='class')
testerr <- c(testerr, mean(rf.pred != chdtest[,1]))

## Boosting
library(gbm)
gbm.chd <- gbm(chd01 ~ .,data=chdtrain,
                distribution = 'bernoulli',
                n.trees = 500, 
                shrinkage = 0.01, 
                interaction.depth = 3,
                cv.folds = 10)
perf_gbm1 = gbm.perf(gbm.chd, method="cv") 
pred1gbm <- predict(gbm.chd,newdata = chdtrain, n.trees=perf_gbm1, type="response")
y1hat <- ifelse(pred1gbm < 0.5, 0, 1)
trainerrb <- sum(y1hat != chdtrain[,1])/length(chdtrain[,1])
trainerr <- c(trainerr, trainerrb)
y2hat <- ifelse(predict(gbm.chd,newdata = chdtest, n.trees=perf_gbm1, type="response") < 0.5, 0, 1)
testerrb <- mean(y2hat != chdtest[,1]) 
testerr <- c(testerr, testerrb)


## Cross Validation
## Average performance
B= 100; ## number of loops
testerrALL = NULL
n = dim(chd_clean)[1]; # total data points
n1 = ceiling(n*0.2); # 20% of data is test

for (b in 1:B){
  flag = sort(sample(1:n, n1));
  chd1train = chd_clean[-flag,1:12];
  chd1test = chd_clean[flag,1:12];
  
  # Linear Regression
  mod1 <- lm(chd01 ~ ., data = chd1train); 
  ylrtest <- ifelse(predict(mod1,chd1test[,2:12]) < 0.5, 0,1)
  testerr1 <- mean(ylrtest != chd1test$chd01) 
  
  ## Naives Bayes
  mod2 <- naiveBayes(chd1train[,2:12], chd1train[,1])
  testerr2 <- mean( predict(mod2,chd1test[,2:12]) != chd1test$chd01)
  
  ## LDA
  mod3 <- lda(chd1train[,2:12], chd1train[,1])
  ldapredtest <- predict(mod3, chd1test[,2:12])
  testerr3 <- mean( ldapredtest$class != chd1test$chd01)
  
  ## Ridge Regression
  chd1train.ridge <- lm.ridge( chd01 ~ ., data = chd1train, lambda= seq(0,100,0.001));
  indexopt <-  which.min(chd1train.ridge$GCV);
  
  chd1train.ridge$coef[,indexopt];
  ridge.coeffs = chd1train.ridge$coef[,indexopt]/ chd1train.ridge$scales;
  intercept = -sum( ridge.coeffs  * colMeans(chd1train[,2:12] )  )+ mean(chd1train[,1]);
  predrrtest <- as.matrix(chd1test[,2:12]) %*% as.vector(ridge.coeffs) + intercept;
  testerr4 <-  mean((predrrtest - chd1test[,1])^2);
  
  # Logistic Regression
  mod4 <- multinom( chd01 ~ ., data=chd1train);
  testerr5 <- mean(predict(mod4,chd1test[,2:12]) != chd1test$chd01)
  
  # KNN
  testerr6 <- mean( knn(chd1train[,2:12], chd1test[,2:12], chd1train[,1], k=8) != chd1test[,1])
  
  # Tree
  rpart.chd1 <- rpart(chd01 ~ .,data=chd1train, method="class", parms=list(split="gini"))
  opt <- which.min(rpart.chd1$cptable[, "xerror"]); 
  cp1 <- rpart.chd1$cptable[opt, "CP"];
  rpart.chdprune <- prune(rpart.chd1,cp=cp1);
  y2hatc <- ifelse(predict(rpart.chdprune, chd1test)[,1] < 0.5, 0, 1);
  testerr7 <- sum(y2hatc != chd1test[,1])/length(chd1test[,1])
  
  # Random Forest
  rf1 <- randomForest(as.factor(chd01) ~., data=chd1train, 
                      importance=TRUE)
  rf.pred = predict(rf1, chd1test, type='class')
  testerr8 <- mean(rf.pred != chd1test[,1])
  
  # Boosting
  gbm.chd1 <- gbm(chd01 ~ .,data=chd1train,
                   distribution = 'bernoulli',
                   n.trees = 500, 
                   shrinkage = 0.01, 
                   interaction.depth = 3,
                   cv.folds = 10)
  perf_gbm1 = gbm.perf(gbm.chd1, method="cv") 
  pred1gbm <- predict(gbm.chd1,newdata = chd1train, n.trees=perf_gbm1, type="response")
  y2hat <- ifelse(predict(gbm.chd1,newdata = chd1test, n.trees=perf_gbm1, type="response") < 0.5, 0, 1)
  testerr9 <- mean(y2hat != chd1test[,1])
  
  # Combine all
  testerrALL = rbind( testerrALL,
                      cbind(testerr1, testerr2, testerr3, testerr4, testerr5, testerr6, testerr7, testerr8, testerr9) );
}

dim(testerrALL) ## This should be a Bx7 matrices
colnames(testerrALL) <- c("Linear Regression", "Naive Bayes", "LDA", "Ridge", "Log", "K=8", "Tree", "Random Forest", "Boosting");
testerrALL
## You can report the sample mean and sample variances for the five models
round(apply(testerrALL, 2, mean),4)
round(sqrt(apply(testerrALL, 2, var)),4)

t.test(testerrALL[,4], testerrALL[,1],paired=TRUE)
t.test(testerrALL[,1], testerrALL[,3],paired=TRUE)
