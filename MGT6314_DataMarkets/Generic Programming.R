###########################
#
# Copyright (C) Chris Gu.
#
###########################


## Reading Input

# readline for user input
input = readline(prompt = "Enter a number: ")
typeof(input)
num = as.integer(input)
num = as.double(input)

## Print output
# print statement
print(3)

g = matrix(c(0,1,0,1,0, 0,0,0,0,1, 0,0,0,1,1, 1,0,1,0,0, 0,1,1,0,0), ncol=5, nrow=5)
print(g)
g
# cat statement
cat(g)

input = readline(prompt = "Enter a number: ")
num1 = as.integer(input)
num2 = 5
cat('The magic numbers are', num1, 'and', num2)



## Logical Expression

# The element wise logical operators include
# <   less than
# >   great than
# <=  less than or equal
# >=  greater than or equal
# ==  equal to
# !=  not equal to
# |   or
# !   not
# &   and

1 < 2
2 < 1

(0:2) < (1:3)
c(1,3,5) < 2:4

!c(T, F, T)
c(T, F, T) | c(F, T, F)
c(T, F, T) & c(F, T, F)

# any vs all
any(c(T, F, T))
any(c(F, F, F))
all(c(T, F, T))
all(c(T, T, T))

# Example: Suppose demand prediction of the next 3 months are 110, 90, 200, and production capacity is predicted to be 90, 100, 110. Which months will the production be able to meet the demand? 
c(110, 90, 200) <= c(90, 100, 110)
# Which months will the production NOT be able to meet the demand?
c(110, 90, 200) > c(90, 100, 110)
!(c(110, 90, 200) <= c(90, 100, 110))
# Will the demand ever be met?
any(c(110, 90, 200) <= c(90, 100, 110))
# Will all the demand be met?
all(c(110, 90, 200) <= c(90, 100, 110))

# Furthermore, the client requires different model for different month in the following order: a, b, b. However, our production line can only produce the model in the following order: a, a, b. 
# Which months will the model be able to meet the client's request?
c('a', 'b', 'b') == c('a', 'a', 'b')
# Which months will the model NOT be able to meet the client's request?
c('a', 'b', 'b') != c('a', 'a', 'b')
!(c('a', 'b', 'b') == c('a', 'a', 'b'))

# Which month will we meet the client's demand in terms of both the production capacity and model production schedule?
(c(110, 90, 200) <= c(90, 100, 110)) & (c('a', 'b', 'b') == c('a', 'a', 'b'))
# Which month will we meet the client's demand in terms of either the production capacity or model production schedule?
(c(110, 90, 200) <= c(90, 100, 110)) | (c('a', 'b', 'b') == c('a', 'a', 'b'))


# Example: The logical operators are also very useful when you want to select a subset of data.
library(MASS)
Cars93_1 = subset(Cars93, Origin=='USA')
Cars93_2 = subset(Cars93, Origin=='USA' & Passengers <= 4)
dim(Cars93_1)
dim(Cars93_2)

## if statement
# Conditional execution is available using the if statement and the corresponding else statement.
# The argument to the if statement is a logical expression. 
x = -0.5
if (x < 0) {
  x = 0
  cat("x is reset to 0.\n")
}
x

# The else statement can be used to specify an alternative option. In the example below note that the else statement must be on the same line as the ending brace for the previous if block.
x = 2.0
if (x < -1) {
  x = -1
  cat("x is reset to -1.\n")
} else {
  x = 1
  cat("x is reset to 1.\n")
}
x

# Finally, the "if" statements can be chained together for multiple options. The "if" statement is considered a single code block, so more "if" statements can be added after the "else".
# We want to test whether x falls into one region of the real line now. We split the line into (-infinity, -1), [-1, 1], (1, infinity)
# Note: you need space between < and -1; otherwise x<-1 becomes assigning 1 to x, which always evaluates to true, and your code will return 2 as the output
x = 0.2
if (x < -1) {
  x = -1
  cat("x is reset to -1.\n")
} else if (x > 1) {
  x = 1
  cat("x is reset to 1.\n")
} else {
  cat("x is in the correct region of [-1, 1].\n")
}
x


## Loops

# while statements
# cf. flowchart
# The while loop can be used to repeat a set of instructions, just like for loop. It is often used when you do not know in advance how often the instructions will be executed. The basic format for a while loop is "while (cond) expr"

# Example: print the numbers whose cube is less than 100
x = 1
while (x^3 < 100) {
  cat("value with its cube less than 100:", x, "cubed is", x^3, " \n")
  x = x + 1
}

# Example: Count number of walks up to 10 hops in Homework 1
g = matrix(c(0,0,0,1,0, 0,0,0,0,1, 0,0,0,1,1, 1,0,1,0,0, 0,1,1,0,0), ncol=5, nrow=5)

temp = diag(1, ncol=5, nrow=5)
i = 1
while (i <= 10) {
  cat('Power:', i, '\n')
  temp = temp %*% g
  i = i + 1
  print(temp)
}


# for statements
# cf. flowchart
# The for loop can be used to repeat a set of instructions, and it is used when you know in advance the values that the loop variable will have each time it goes through the loop. The basic format for the for loop is "for (var in seq) expr"

# Example: Count number of walks up to 10 hops in Homework 1
g = matrix(c(0,0,0,1,0, 0,0,0,0,1, 0,0,0,1,1, 1,0,1,0,0, 0,1,1,0,0), ncol=5, nrow=5)

temp = diag(1, ncol=5, nrow=5)
for (i in 1:10) {
  cat('Power:', i, '\n')
  temp = temp %*% g
  print(temp)
}


# Example: Multiplication Table
# Program to find the multiplication table (from 1 to 10) of a number input by the user.
num = as.integer(readline(prompt = "Enter a number: "))
# use for loop to iterate 10 times
for (i in 1:10) {
  cat(num,'x', i, '=', num * i, '\n')
}

# Example: access and assign every element of a matrix
A = matrix(0, nrow=3, ncol=4)
for (i in 1:3) {
  for (j in 1:4) {
  A[i,j] = i * j
  cat(i,', ',j, ': ', i*j, '\n')
  }
}
A

# PRACTICE
# Given a numeric vector 1 through 5, create a for loop that prints out one number per line, with its square and cube alongside.
for (i in 1:5) {
  cat(i, 'squared is', i^2, "and cubed is", i^3, '\n')
}

# break and next statements
# The break statement is used to stop the execution of the current loop. It will break out of the current loop. The next statement is used to skip the statements that follow and restart the current loop. 

# cf. flowchart of break and next

for (val in 1:5) {
  if (val == 3){
    break
  }
  cat(val, '\n')
}

# A next statement is useful when we want to skip the current iteration of a loop without terminating it. On encountering next, the R parser skips further evaluation and starts next iteration of the loop. If a for loop is used, the next statement will update the loop variable.

for (val in 1:5) {
  if (val == 3){
    next
  }
  cat(val, '\n')
}

# PRACTICE: Modify the previous example that count the number of walks up to 10 hops in Homework 1, so that you only print the results for only even number of hops
g = matrix(c(0,0,0,1,0, 0,0,0,0,1, 0,0,0,1,1, 1,0,1,0,0, 0,1,1,0,0), ncol=5, nrow=5)

temp = diag(1, ncol=5, nrow=5)
for (i in 1:10) {
  if (i %% 2 !=0) {
    next
  }
  cat('Power:', i, '\n')
  temp = temp %*% g
  print(temp)
}


## Functions

# To define a function you assign it to a name, and the keyword function is used to denote the start of the function and its argument list. 

# Recall: print the numbers whose cube is less than 100
x = 1
while (x^3 < 100) {
  cat("value with its cube less than 100:", x, " \n")
  x = x + 1
}

# function version
cubes = function(x, upper_bound) {
  while (x^3 < upper_bound) {
    cat("value with its cube less than", upper_bound, ":", x, " \n")
    x = x + 1
  }
}

# The arguments that are passed are matched in order. They can be specified explicitly as well.
cubes(1, 100)
cubes(3, 100)
cubes(3, 200)
cubes(x = 1, upper_bound = 100)
cubes(upper_bound = 100, x = 1)

# You can explicitly return a value, or the last expression in the function is what is returned.
# function version, return the last x
cubes = function(x, upper_bound) {
  while(x^3 < upper_bound) {
    cat("value with its cube less than", upper_bound, ":", x, " \n")
    x = x + 1
  }
  return(x)
}

cubes(1, 100)
output = cubes(1, 100)


# function version, return all the valid x
cubes = function(x, upper_bound) {
  result = c()
  while(x^3 < upper_bound) {
    cat("value with its cube less than", upper_bound, ":", x, " \n")
    result = c(result, x)
    x = x + 1
  }
  return(result)
}

cubes(1, 100)

# function version, return all the valid x, optional value
cubes = function(x, upper_bound = 100) {
  result = c()
  while(x^3 < upper_bound) {
    cat("value with its cube less than", upper_bound, ":", x, " \n")
    result = c(result, x)
    x = x + 1
  }
  return(result)
}

cubes(x = 1)


# PRACTICE: modify the previous function version to test that if initial x is less than 0, print "error" and return NA
cubes = function(x, upper_bound) {
  result = c()
  if (x<0) {
    cat('ERROR\n')
    return(NA)
  } else {
    
  
  while(x^3 < upper_bound) {
    cat("value with its cube less than", upper_bound, ":", x, " \n")
    result = c(result, x)
    x = x + 1
  }
  return(result)
  }
}
cubes(-1,100)

## Applications of loops: Lorenz Butterfly

## Eigenvectors
## Compute norm of vector
v = c(3,4)
norm(v, type='2')

#Compute unit vector of v
W = v/5
W
# v / ||v||2 = 1, so taking the norm of W will give 1
norm(W, type = '2')

#Function eigen() compute eigenvectors and eigenvalues for you

M = matrix(c(0,0,0,0.45,
             0.92, 0.86, 0,0,
             0,0.08,0.8,0.83,
             0,0.02,0.19,0), nrow=4,ncol=4, byrow=T)
M
output = eigen(M)
output$values[1]
output$vectors[,1]
norm(output$vectors[,1],type='2')
