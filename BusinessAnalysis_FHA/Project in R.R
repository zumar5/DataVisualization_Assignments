if (!require(dplyr)) install.packages("dplyr")
library(dplyr)

if (!require(glmnet)) install.packages("glmnet")
library(glmnet)

if (!require(ISLR)) install.packages("ISLR")
library(ISLR)

if (!require(GGally)) install.packages("GGally")
library(GGally)

if (!require(car)) install.packages("car")
library(car)

if (!require(tidyverse)) install.packages("tidyverse")
library(tidyverse)

if (!require(ggplot2)) install.packages("ggplot2")
library(ggplot2)

if (!require(GGally)) install.packages("GGAlly")
library(GGally)

if (!require(scatterplot3d)) install.packages("scatterplot3d")
library(scatterplot3d)


if (!require(ggExtra)) install.packages("ggExtra")
library(ggExtra)

if (!require(ROCR)) install.packages("ROCR")
library(ROCR)

if (!require(readxl)) install.packages("readxl")
library(readxl)

setwd("C:/Users/Z/Desktop/Evening MBA Program/Spring2021 - MBA/MGT6203-Business Analytics/Project")

data1 <- read_xlsx("2017_PUDB_EXPORT.xlsx")
data2 <- read_xlsx("2018_PUDB_EXPORT_123118.xlsx")

a.lm <- lm(formula = Rate ~ Income+BoCreditScor+Term, data = data1)

#Bank, PropertyTypPT12, IncRate (borrower income ratio), LTV, FedGuar, BoCreditScor, CoBoCreditScore 

summary(a.lm)
plot(a.lm)

data1 <- data1 %>%
  mutate(Ln_Rate = log(Rate)) %>%
  mutate(Ln_Income = log(Income))

b.lm <- lm(formula = Ln_Rate ~ Ln_Income+BoCreditScor, data = data1)
summary(b.lm)
plot(b.lm)


c.lm <- lm(Rate ~ BoCreditScore + Term + BoAge + Income + Bank + NumBor + LTV, data = data2)
summary(c.lm)