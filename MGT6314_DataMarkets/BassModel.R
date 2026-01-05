###########################
#
# Copyright (C) Chris Gu.
#
###########################


# Estimate m, p, and q
# The variable T79 is the year from 1979 to 1989
T79 = 1:10
Sales = c(840, 1470, 2110, 4000, 7590, 10950, 10530, 9470, 7790, 5890)
plot(T79, cumsum(Sales), type='l')
# The starting values for P and Q are p and q for a typical product. 
# We assume the sales figures are prone to error and estimate the total sales, m, setting the starting value for M to the recorded total sales.
Bass.nls = nls(Sales ~ M * ( ((P+Q)^2) * exp(-(P+Q) * T79) ) / (P * (1+(Q/P)*exp(-(P+Q)*T79))^2), 
               start = list(M=60640, P=0.03, Q=0.38))
summary(Bass.nls)
# The final estimates for m, p, and q, rounded to two significant places, are 68000, 0.0066, and 0.64 respectively. 

# Plot St and Ft
# The variable Tdelt is the time from 1979 at a finer resolution of 0.1 year for plotting the Bass curves
Bcoef = coef(Bass.nls)
m = Bcoef[1]
p = Bcoef[2]
q = Bcoef[3]
Tdelt = (1:100) / 10
ngete = exp(-(p+q) * Tdelt)
St = m * ( (p+q)^2 ) * ngete / (p * (1 + (q/p) * ngete)^2)
plot(Tdelt, St, xlab = "Year from 1979", ylab = "Sales per year", type='l')
points(T79, Sales)

Ft = m * (1 - ngete)/(1 + (q/p)*ngete)
plot(Tdelt, Ft, xlab = "Year from 1979", ylab = "Cumulative sales", type='l')
Cusales = cumsum(Sales)
points(T79, Cusales)



## HW2 Problem 4

Q10 = 1:10
Sales = c(0, 260, 425, 1234, 1646, 1555, 1300, 1134, 801, 650)
plot(Q10, cumsum(Sales), type='l')
# The starting values for P and Q are p and q for a typical product. 
# We assume the sales figures are prone to error and estimate the total sales, m, setting the starting value for M to the recorded total sales.
Bass.nls = nls(Sales ~ M * ( ((P+Q)^2) * exp(-(P+Q) * Q10) ) / (P * (1+(Q/P)*exp(-(P+Q)*Q10))^2), 
               start = list(M=9005, P=0.03, Q=0.38))
#M start should be the sum of sales
summary(Bass.nls)

# Plot St and Ft

Bcoef = coef(Bass.nls)
m = Bcoef[1]
p = Bcoef[2]
q = Bcoef[3]
Q11 = 1:11
ngete = exp(-(p+q) * Q11)
St = m * ( (p+q)^2 ) * ngete / (p * (1 + (q/p) * ngete)^2)
plot(Q11, St, xlab = "Year from 1979", ylab = "Sales per year", type='l')
points(Q10, Sales)

Ft = m * (1 - ngete)/(1 + (q/p)*ngete) #F(11) is the answer to M x F(11)
plot(Q11, Ft, xlab = "Quarter 1-11", ylab = "Cumulative sales", type='l')
Cusales = cumsum(Sales)
points(Q10, Cusales)
