###########################
#
# Copyright (C) Chris Gu.
#
###########################


library(igraph)

# Create undirected graph
g = graph.formula(1-2, 1-3, 1-4, 2-3, 2-4, 3-4, 4-5, 3-5)
plot(g)

## Network Measurement
# average path length
average.path.length(g)

# obtain one of the geodesics between two nodes
shortest_paths(g, 1, 5)
# obtain all the geodesics between two nodes
all_shortest_paths(g, 1, 5)
# obtain the length of shortest path between one pair of nodes
distances(g, 1, 5)
# obtain the length of shortest path between all pairs of nodes
distances(g, 1:5, 1:5)


# Diameter
diameter(g, weights=NA)


# degree distribution
library(igraphdata)
# Karate club network: Within 2 years during the 1970s, the Karate club split into two different clubs, due to a dispute between the head teacher Mr Hi and an administrator. The links connecting two nodes indicate social interactions between the two corresponding members. 
data("karate")
plot(karate)
vcount(karate)
ecount(karate)
hist(degree(karate), col="lightblue")

# Comprehensive yeast protein-protein interaction network that governs the cellular function.
data("yeast")
plot(yeast, vertex.label=NA, vertex.size = 5)
vcount(yeast)
ecount(yeast)
hist(degree(yeast), col="lightblue")

# degree centrality
degree(g) / (vcount(g) - 1)

# closeness centrality
closeness(g, normalized=T)

# betweenness centrality
betweenness(g, normalized=T)

# eigenvector centrality
evcent(g)$vector


# cliques
maximal.cliques(g, min=3)
# the size of the largest clique
clique.number(g)
clique.number(karate)
clique.number(yeast)


# clustering coefficient
h = graph.formula(1-3,2-5,3-5,1-5,3-4)
plot(h)
# clustering coeff
result = transitivity(h, type="local")
result[is.na(result)] = 0
# pay attention to the node names in order to read clustering coefficient
V(h)
result
# average clustering coeff
mean(result)
# overall clustering coeff
transitivity(h, type='global')

# decompose network
plot(yeast, vertex.label=NA, vertex.size = 5)
comps = decompose.graph(yeast)
comps



#HW1 Problem 3
z = graph.formula(1-4, 4-3, 2-5, 3-5)
plot(z)
diameter(z, weights=NA)

# degree centrality
degree(z) / (vcount(z) - 1)

# closeness centrality
closeness(z, normalized=T)

# betweenness centrality
betweenness(z, normalized=T)

# clustering coeff
result = transitivity(z, type="local")
result[is.na(result)] = 0
# pay attention to the node names in order to read clustering coefficient
V(z)
result
# average clustering coeff
mean(result)
# overall clustering coeff
transitivity(z, type='global')


walks = matrix(c(0,0,0,1,0, 0,0,0,0,1, 0,0,0,1,1, 1,0,1,0,0, 0,1,1,0,0), nrow=5, byrow=T)        #Adjacency Matrix
walks_new = matrix(c(0,0,0,1,0, 0,0,0,0,1, 0,0,0,1,1, 1,0,1,0,0, 0,1,1,0,0), nrow=5, byrow=T)    #Define new adjacency matrix after walk
count = 2                                                                                        #2 matrices to start
hops = 10                                                                                         #Set number of hops (5,6,7,8,9,10)
while (count<=hops) {
  walks_new = walks_new %*% walks
  count = count + 1
}
walks_new

walks %*% walks %*% walks %*% walks %*% walks %*% walks %*% walks %*% walks


email_his = read.csv("Enron_email_history.csv")
employee_list = read.csv("Enron_employee_info.csv")
email_g = graph_from_data_frame(email_his, directed = F)
plot(email_g)
is.weighted(email_g)
is.simple(email_g)
sim_email_g = simplify(email_g)
plot(sim_email_g)
comp = decompose.graph(sim_email_g)
comp
hist(degree(sim_email_g), col="lightblue")
tab = degree(sim_email_g)
tab[degree(sim_email_g)>70]
subset(employee_list, Name == 'John Lavorato')
hist(strength(sim_email_g))
tab_s = strength(sim_email_g)
tab_s[strength(sim_email_g)>3000]
subset(employee_list, Name == 'Jeff Dasovich')


hist(E(sim_email_g)$weight, col='blue')
ed_wt = E(sim_email_g)$weight
ed_wt[E(sim_email_g)$weight > 1000]
E(sim_email_g)[663]

clique.number(sim_email_g)
diameter(sim_email_g, weights = NA)

# closeness centrality
closeness(sim_email_g, normalized=T)['Jeff Dasovich']

# betweenness centrality
betweenness(sim_email_g, normalized=T)

result = transitivity(sim_email_g, type="local")
result[is.na(result)] = 0
jd = sim_email_g[sim_email_g = 'Jeff Dasovich']
result[60]
degree(sim_email_g)[60]
V(sim_email_g)$name
V(sim_email_g)[60]
result[V(sim_email_g)$name == 'Jeff Dasovich']

###Solution
degree(sim_email_g)
sort(degree(sim_email_g))
sort(strength(sim_email_g))
E(sim_email_g)$weight
hist(E(sim_email_g)$weight)
E(sim_email_g)[E(sim_email_g)$weight>1000]

#Exam
p2 = matrix(c(0,1,1,0, 0,0,1,0, 0,0,0,0, 0,0,0,1), nrow = 4, byrow = T)
p2 %*% p2 %*% p2 %*% p2

p4 = graph.formula(1-3, 1-5, 2-5, 2-4, 3-4, 3-5)
plot(p4)
diameter(p4)
maximal.cliques(p4,min = 3)
# degree centrality
degree(p4) / (vcount(p4) - 1)

# closeness centrality
closeness(p4, normalized=T)

# betweenness centrality
betweenness(p4, normalized=T)

# clustering coeff
result = transitivity(p4, type="local")
result[is.na(result)] = 0
# pay attention to the node names in order to read clustering coefficient
V(p4)
result
# average clustering coeff
mean(result)
# overall clustering coeff
transitivity(p4, type='global')

q = matrix(c(1,9, 20,5), nrow = 2, byrow = T)
p = matrix(c(1,0, 0,1), nrow = 2, byrow = T)
q*p
q %*% p
