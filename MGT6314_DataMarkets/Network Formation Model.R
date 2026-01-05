###########################
#
# Copyright (C) Chris Gu.
#
###########################


# load package
library(igraph)


## GNP Network
n = 50
p = 0.1
g = sample_gnp(n, p)
# plot
plot(g, vertex.size=6, vertex.label=NA)
# nodes
V(g)
# edges
E(g)

# components
components(g)
# adjacency matrix
get.adjacency(g, sparse = F)

n = 500
p = 0.1
g = sample_gnp(n, p)
# pdf
deg.dist = degree_distribution(g, cumulative=F, mode="all")
x = 0:(length(deg.dist)-1)
plot(x=x, y=deg.dist, pch=19, cex=1.2, col="orange", xlab="Degree", ylab="Frequency")
lines(x, dpois(x, lambda = (n-1)*p) )
# log log plot
plot(log(x), log(deg.dist))



## Preferential Attachment Network
ba = sample_pa(n=100, m=2, directed=F)
plot(ba, vertex.size=6, vertex.label=NA)
# pdf
deg.dist = degree_distribution(ba, cumulative=F, mode="all")
x = 0:(length(deg.dist)-1)
plot(x=x, y=deg.dist, pch=19, cex=1.2, col="orange", xlab="Degree", ylab="Frequency")
# log log plot
plot(log(x), log(deg.dist))


##HW3 Problem 5

## GNP Network
n = 100
p = 0.6
g = sample_gnp(n, p)
# plot
plot(g, vertex.size=6, vertex.label=NA)
# nodes
V(g)
# edges
E(g)
length(E(g))

# pdf
deg.dist = degree_distribution(g, cumulative=F, mode="all")
x = 0:(length(deg.dist)-1)
plot(x=x, y=deg.dist, xlab="Degree", ylab="Frequency")
lines(x, dpois(x, lambda = (n-1)*p) )
deg.dist[x>80]

#HW Prob 6
C = matrix(c(0,0,.1,.1, .1,0,0,.1, 0,.1,0,0, 0,0,.1,0), nrow=4, byrow=T)
I = matrix(c(1,0,0,0, 0,1,0,0, 0,0,1,0, 0,0,0,1), nrow=4, byrow=T)
C_hat = matrix(c(.9,0,0,0, 0,.9,0,0, 0,0,.8,0, 0,0,0,.8), nrow = 4, byrow=T)
C6 = I - C
invC = solve(C6)
A = C_hat %*% invC
org1 = matrix(c(0,1,1,1), nrow=4, byrow = T)
org2 = matrix(c(1,0,1,1), nrow=4, byrow = T)
org3 = matrix(c(1,1,0,1), nrow=4, byrow = T)
org4 = matrix(c(1,1,1,0), nrow=4, byrow = T)
A %*% org1
A %*% org2
A %*% org3
A %*% org4

C = matrix(c(0,0,.2,.2, .2,0,0,.2, 0,.2,0,0, 0,0,.2,0), nrow=4, byrow=T)
I = matrix(c(1,0,0,0, 0,1,0,0, 0,0,1,0, 0,0,0,1), nrow=4, byrow=T)
C_hat = matrix(c(.8,0,0,0, 0,.8,0,0, 0,0,.6,0, 0,0,0,.6), nrow = 4, byrow=T)
C6 = I - C
invC = solve(C6)
A = C_hat %*% invC
org1 = matrix(c(0,1,1,1), nrow=4, byrow = T)
org2 = matrix(c(1,0,1,1), nrow=4, byrow = T)
org3 = matrix(c(1,1,0,1), nrow=4, byrow = T)
org4 = matrix(c(1,1,1,0), nrow=4, byrow = T)
A %*% org1
A %*% org2
A %*% org3
A %*% org4
