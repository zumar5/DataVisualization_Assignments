###########################
#
# Copyright (C) Chris Gu.
#
###########################


# For every distribution there are four commands. The commands for each distribution are prepended with a letter to indicate the functionality:
# “d” returns the value of the probability density function
# “p” returns the value of cumulative density function
# “r” returns randomly generated numbers
# “q” returns the inverse cumulative density function (quantiles)

# We will focus on the first three functions for now.


# Normal Distribution
# There are four functions that can be used to generate the values associated with the normal distribution. You can get a full list of them and their options using ?Normal

# The first function we look at it is dnorm. This function returns the value of the probability density function. It is useful to plot the pdf, or find the pdf at a given point.
dnorm(0, mean=0, sd=1) #pdf
1/sqrt(2*pi)*exp(-(0-0)^2/(2*1)) #check pdf with normal calc

dnorm(0, mean=4, sd=1) 
1/sqrt(2*pi)*exp(-(0-4)^2/(2*1)) #check pdf with normal calc

dnorm(0, mean=4, sd=10)
1/(10*sqrt(2*pi))*exp(-(0-4)^2/(2*100)) #check pdf with normal calc

x = seq(-10, 10, by=.1)
y = dnorm(x, mean=0, sd=1)
plot(x, y)
plot(x, y, type='l')
y = dnorm(x, mean=2.5, sd=0.1)
plot(x, y)
plot(x, y, type='l')


# The second function we examine is pnorm. Given a number or a list it computes the probability that a normally distributed random number will be less than that number. In other words, this is the cdf of Normal distribution. It accepts the same options as dnorm.
pnorm(0, mean=0, sd=1) #cdf
pnorm(0, mean=4, sd=1)
pnorm(0, mean=4, sd=10)
x = seq(-10, 10, by=.1)
y = pnorm(x, mean=0, sd=1)
plot(x, y, type='l')
y = pnorm(x, mean=2.5, sd=0.1)
plot(x, y, type='l')

# PRACTICE
# Using cdf, compute the probability that a man weighs between 160 and 170 pounds, given that the weight follows normal distribution with mean 180 pounds and standard deviation 10 pounds
ang_170 = pnorm(170, mean= 180, sd=10)
ang_160 = pnorm(160, mean = 180, sd=10)
ang_170-ang_160

# The next function we examine is the rnorm function which can generate random numbers whose distribution is normal. The argument that you give it is the number of random numbers that you want, and it has optional arguments to specify the mean and standard deviation:
rnorm(4, mean=0, sd=1)
rnorm(4, mean=4, sd=1)
rnorm(4, mean=4, sd=10)
y = rnorm(1000)
hist(y)
y = rnorm(1000, mean=4)
hist(y)


##1.17 Discrete Distribution: Binomial

# if E(X) = np, Var(X) = np(1-p)
# plot pmf for binomial
k = 0:50
plot(k, dbinom(k, size = 50, prob = 0.02))
plot(k, dbinom(k, size = 50, prob = 0.1))
plot(k, dbinom(k, size = 50, prob = 0.2))
plot(k, dbinom(k, size = 50, prob = 0.5))

# plot pmf for poisson function
k = 0:50
plot(k, dpois(k, 1))
plot(k, dpois(k, 2))
plot(k, dpois(k, 5))
plot(k, dpois(k, 10))

## HW2 Problem 5

n = 100
p = .05
n*p
n*p*(1-p)
#for a binomial distribution and Poisson dist, lambda should be equal to n*p of the binomial

plot(k, dbinom(k, size = 100, prob = 0.05))
plot(k, dpois(k, 5))

plot(k, dbinom(k, size = 100, prob = 0.6))
plot(k, dpois(k, 60))

#Expected number of edges = (n 2)*p = (100 2)* 0.6 = 100*99/2 *0.6
#Degree of bin(n-1, p) = bin (99,0.6), 1- P(degree<= 80) = 1-pbinom(99,0.6)