###########################
#
# Copyright (C) Chris Gu.
#
###########################


## Explain RStudio program
# How to create R script for writing code in.
# How to run code in RStudio.

## Note: This file may be revised over classes to include more materials that we cover. You may want to use a separate R file to store the practice problem answers you write in class.

# A line of comment is preceded by the pound sign '#'

# First operation
# This is a binary function
1+1

# We quit an R session by typing
# This is a 0-ary function
q()

# The basic object types in R include scalars, strings, booleans, vectors, matrices. 
# More advanced types include lists, factors and dataframes.
# We will illustrate each object type below. 

# Scalar is any numeric value.
6
3.2
-5

# String is anything enclosed in either double or single quotes.
"abc"
"Mary had a little lamb."
'3.2'

# Booleans represent true and false. 
TRUE
T
FALSE
F

# Vector is a list of objects of the same type, and it can be created in several ways. The easiest way is to use c() function.
# These are n-ary functions
c(1, 2, 3, 4, 5)
c(6.2, -5, 23)
c("abc", "Mary had a little lamb.")
c(TRUE, T, FALSE)
# We can also create a vector using seq() function, which stands for "sequence" and creates regularly spaced sequences as vector. The first argument of seq() is the starting point, and the second argument is the end point.
seq(1, 10)
# To create a sequence with regular spacing, We use the by argument.
seq(1, 10, by=2)
seq(10, 1, by=-2)
# To create a sequence with fixed length, use the length argument.
seq(1, 10, length=4)
# A shorthand to create sequence with spacing being 1
1:10
# We can also create a vector using rep() function, which stands for "repeat" and creates a vector by repeating the values. The first argument of rep() is either a single value or a vector of values to be repeated. The second argument, if it is a single value, is the number of times the single value or the vector of values is repeated. If both the first and the second arguments are vectors of the same length, then each element in the first argument is repeated by a specific number of times in the second argument.
rep(3, 10)
rep(2:4, 5)
rep(c(2,3,4), c(1,2,3))
rep(2:4, 1:3)
rep(2:4, c(1,1,2))

# PRACTICE 
# Write R code to produce the following output
# (a) 6,6,6,6,6,6
ans_a <- rep(6, 6)

# (b) 5,8,5,8,5,8,5,8
ans_b <- rep(c(5,8),4)

# (c) 5,5,5,5,8,8,8,8
ans_c <- rep(c(5,8), c(4,4))

# Matrix is a block of objects of the same type. We create a matrix using matrix() function. The first argument is the input to fill up the matrix. It can be either a single value or a vector. The second argument is the number of rows, and the third argument is the number of columns. If the first argument is a scalar, We fill up the matrix with that value. If the first argument is a vector, then we may need to specify the fourth argument byrow to indicate whether we want to fill up the matrix by row or column.
matrix(0, nrow=4, ncol=3)
matrix(1:16, nrow=4, ncol=4, byrow=T)
matrix(1:16, nrow=4, ncol=4, byrow=F)

# PRACTICE 
# Create the following boolean matrix 
# T F T
# F T F
# T F T
mat_bool <- matrix(c(rep(c(TRUE,FALSE),4),TRUE), nrow=3,ncol=3, byrow=T)


# We can learn about a function using ?functionname. 
?seq
?rep

# We can assign values to variables by using
x = 6
x <- 6
y = rep(2:4, 5)
z = matrix(1:16, nrow=4, ncol=4, byrow=F)
# We will overwrite the variable by assigning it again
# We can find the value of a variable by typing its name
x
y
z


# We can concatenate two scalars, strings, or vectors into a new vector using c()
c(c(1, 2, 3, 4, 5), c(6.2, -5, 23))
c(c(1, 2, 3, 4, 5), y)


# We can stack two matrices vertically using rbind, and horizontally using cbind
rbind(matrix(1:16, nrow=4, ncol=4, byrow=T), matrix(1:16, nrow=4, ncol=4, byrow=F))
cbind(matrix(1:16, nrow=4, ncol=4, byrow=T), matrix(1:16, nrow=4, ncol=4, byrow=F))
A = matrix(1:12, nrow=4, ncol=3)
B = matrix(13:24, nrow=4, ncol=3)
A
B
cbind(A, B)
rbind(A, B)


## Indexing
# We can index in a vector using []
y = rep(2:4, 5)
y[1]
y[3]
y[4]

# We can index in a matrix using [,]
z = matrix(1:16, nrow=4, ncol=4, byrow=F)
z[1,1]
z[1,2]
z[4,4]
z[1:2,]
z[,3:4]
z[1:2,3:4]

## Functions
# Many functions can be applied to scalars, vectors and matricies

# We have all the arithmetic operations on scalars 
3.2 + 2.4
3.2 - 2.4
3.2 * 2.4
3.2 / 2.4
3.2 / 0

# We have all the arithmetic operations on vectors and matrices
A = matrix(1:16, nrow=4, ncol=4, byrow=T)
B = matrix(1:16, nrow=4, ncol=4, byrow=F)
A + B
A - B
# Hadamard Matrix Multiplication
A * B
# regular Matrix Multiplication
A %*% B

# PRACTICE
# Compute the [1,1] element of (A * B) and (A %*% B), and then use the components of A and B to get the same result
AB_H <- A*B
AB_H[1,1]

AB_R <- A%*%B
AB_R[1,1]

# DEMONSTRATION
# Create the adjacency matrix g from class notes, and find how many walks are there from 1 to 4 in 3 hops
g = matrix(c(0,1,0,1,1,0,0,1,0,0,0,1,1,1,1,0), nrow=4, ncol=4)
g %*% g %*% g

#Will come back when on network topics


# We can apply functions on scalars 
sin(3)
cos(3)
exp(3)
log(3)
# square a number
4^2 
# take square root of a number
sqrt(16)

# DEMONSTRATION 
# Check exp and log are inverse of each other, and square (^2) and square root (sqrt) are inverse of each other
exp(log(3))
sqrt(16)^2


# We can apply functions on vectors and matrices
sin(c(0, pi/4, pi/2, 3*pi/4, pi))
cos(c(0, pi/4, pi/2, 3*pi/4, pi))
exp(c(0,1,2,3))
c(0,1,2,3)^2
sqrt(c(0,1,2,3)^2)

# Once we have a vector or matrix, most of the basic operations will act on a whole vector or matrix, and can be used to quickly perform a large number of calculations with a single command. 
a = c(1,2,3,4)
a
a + 10
a - 10
a * 4
a / 4

# Note: When you do operations on vectors they are performed on an element by element basis. One ramification of this is that all of the vectors in an expression must be the same length. If the lengths of the vectors differ then you may get an error message, or worse, a warning message and unpredictable results:
a = c(1,2,3)
b = c(10,11,12,13)
a+b


## Special functions on vectors and matrices
A = matrix(c(3,6,2,10,6,5,2,5,5), nrow=3, ncol=3, byrow=T)
# square each element of matrix
A^2
# transpose a matrix
t(A)
# find the diagonal of a matrix
diag(A)
# create diagonal matrix using the diagonal of A
diag(diag(A))
# compute the inverse of a matrix. Inverse is needed even in the basic linear regression.
solve(A)
# compute the determinant of a matrix
det(A)

# DEMONSTRATION 
# Check solve computes the inverse of the square matrix A above
solve(A) %*% A
A %*% solve(A)

# Example from Matrix Algebra Review
matrix(c(1, 20, 4), nrow=1) %*% matrix(c(3,2,-1), ncol=1)
t(c(1, 20, 4)) %*% c(3,2,-1)
# Non-example from Matrix Algebra Review
matrix(c(1,9,-13, 20,5,-6), nrow=2, byrow=T) %*% matrix(c(1,9,-13, 20,5,-6), nrow=2, byrow=T)

# We can find the length of a vector using length
y = rep(2:4, 5)
length(y)

# We can find the number of rows and columns of a matrix
A = matrix(1:16, nrow=2, ncol=8, byrow=T)
ncol(A)
nrow(A)
# find the dimension of a matrix
dim(A)


## Special R functions
# We can list the objects which we have created with the ls function:
ls()

# We can remove objects from the current workspace with the rm function:
rm(x,y)
rm(a,b)

## Advanced Data Objects: lists, factors and dataframes
# List is a generalization of vector, where you can store objects of different type. In vector, you have to have objects of the same type.
a_list = list(1, 'a', T)
# To index a list element, you need to use double brackets [[]]. If you use single bracket [], you get a new list.
a_list[1]
a_list[[1]]

# Lists can have names for each of its elements
b_list = list(number=1, name='mary', truthful=T)
b_list
# You can access its elements using its name
b_list$number
b_list[[1]]
b_list[1]
a_list[1]


# Another important way R can store data is as a factor. Often times an experiment includes trials for different levels of some explanatory variable. For example, when looking at the impact of carbon dioxide on the growth rate of a tree you might try to observe how different trees grow when exposed to different preset concentrations of carbon dioxide. The different levels are also called factors.
carbon_level = factor(c(1,2,1,2,3,3,3,2))
carbon_level[1]
levels(carbon_level)
# Factors have a discrete set of possible values, and it does not make sense to try to find averages or other numerical descriptions. One thing that is important is the number of times that each factor appears, called their “frequencies,” which is printed using the summary command.
summary(carbon_level)

# R may not get the level in the correct order
carbon_level = factor(c('low', 'med', 'low', 'med', 'high', 'high', 'high', 'med'))
carbon_level[1]
levels(carbon_level)
# You can change that by specifying the levels in the desired order. The order of the levels matter when we use models that include categorical variables represented by factors. For example, linear regression with a factor variable will treat the first level of the factor variable as the reference level, and the effect of the other levels will be interpreted with respect to that level. The choice of the reference level will change the interpretation of the values you get for the other levels. We will see such an example later in regression section.
carbon_level = factor(c('low', 'med', 'low', 'med', 'high', 'high', 'high', 'med'), 
                      levels = c('low', 'med', 'high'))
carbon_level[1]
levels(carbon_level)

# Dataframe is a way to take many vectors of different types and store them in the same table. Within a vector, the values are of the same type, but across the vectors, they can be of all different types. 
df1 = data.frame(first=c(1,2,3,4),
                 second=c(2,4,6,8),
                 third=factor(c("A","B","A","B")))
df1
View(df1)
# You can find summary of columns of the dataframe by using the summary function.
summary(df1)

# PRACTICE: create a list that contains df1, carbon_level, and b_list
new_list <- list(df_new = df1, carbon = carbon_level, lst = b_list)
new_list


#HW 1 Verification
#Problem 2
matrix(c(1, 2, 3), nrow=1) %*% matrix(c(2,-1,5), ncol=1) #a
matrix(c(2,-1,5), ncol=1) %*% matrix(c(1, 2, 3), nrow=1) #b
matrix(c(1, 2, 3), ncol=1) %*% matrix(c(2,-1,5), nrow=1) #c

matrix(c(1, 0, 0, 0,1,0,0,0,1), nrow=3) %*% matrix(c(2,-1,5), ncol=1) #d
matrix(c(1, 2, 3), nrow=1) %*% matrix(c(1, 0, 0, 0,1,0,0,0,1), nrow=3) #e
matrix(c(1,1,0, 0,0,1, 1,0,1), nrow=3, byrow = T) %*% matrix(c(1,1,0, 0,0,1, 1,0,1), nrow=3, byrow=T) #f
det(matrix(c(1,1,0,0), nrow=2, byrow=T))
solve(matrix(c(1,1,0,2), nrow=2, byrow=T))
