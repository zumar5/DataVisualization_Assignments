###########################
#
# Copyright (C) Chris Gu.
#
###########################

library(igraph)

# unique stationary distribution
A1 = matrix(c(0,0,0,0,1, 0,0,0,1,1, 0,0,0,1,1, 0,1,1,0,1, 1,1,1,1,0), nrow=5, byrow=T)
# The network is not strongly connected as a whole. For example, there is no way to reach 1 and 2 from 3, 4, or 5
A2 = matrix(c(0,0,0,0,1, 0,0,0,1,1, 0,0,0,1,1, 0,0,1,0,1, 0,0,1,1,0), nrow=5, byrow=T)
# modify A2 by reversing edge between 1 and 5 so that 1 is a dead end
A3 = matrix(c(0,0,0,0,0, 0,0,0,1,1, 0,0,0,1,1, 0,0,1,0,1, 1,0,1,1,0), nrow=5, byrow=T)
# Exercise
E1 = matrix(c(0,1,1,1,0, 0,0,1,0,0, 0,0,0,1,0, 0,0,0,0,1, 1,0,0,0,0), nrow=5, byrow=T)

g = graph_from_adjacency_matrix(A3)
plot(g)

## Power Method
# R should produce similar result
output1 = PowerMethod(A1, num_iteration = 20)
output2 = eigen(A1)$vector[,1]

output1
-output2

## PageRank
# Without Dampening
PageRank_basic(A1)
PageRank_basic(A2)
# Without removing dead end
PageRank_basic(A3, num_iteration=10)
PageRank_basic(A3, num_iteration=100)


# With dampening
PageRank(A2, s = 0.85)

# With dead end removed
PageRank(A3, num_iteration=100, remove_dead_end=T)
# With dampening and removing dead end
PageRank(A3, s = 0.85, num_iteration=100, remove_dead_end=T)


#HW2 Q3 and Q1

A_HW2 = matrix(c(3,2,4, 2,0,2, 4,2,3), nrow=3, byrow=T)
v1 = matrix(c(2,-4,0), nrow=3)
v1
A_HW2 %*% v1 

HW2_3 = matrix(c(0,0,0,0,0,0,0,0,0,0,0, 0,0,1,0,0,0,0,0,0,0,0, 0,1,0,0,0,0,0,0,0,0,0, 1,1,0,0,0,0,0,0,0,0,0,
                 0,1,0,1,0,1,0,0,0,0,0, 0,1,0,0,1,0,0,0,0,0,0, 0,1,0,0,1,0,0,0,0,0,0, 0,1,0,0,1,0,0,0,0,0,0,
                 0,1,0,0,1,0,0,0,0,0,0, 0,0,0,0,1,0,0,0,0,0,0, 0,0,0,0,1,0,0,0,0,0,0), nrow=11, byrow=T)

g3 = graph_from_adjacency_matrix(HW2_3)
plot(g3)
PageRank(HW2_3, s=0.89, num_iteration=1000)

