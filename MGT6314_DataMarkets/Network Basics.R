###########################
#
# Copyright (C) Chris Gu.
#
###########################


library(igraph)

## Create and Modify Networks
# Create undirected graph
g = graph.formula(1-2, 1-3, 1-4, 2-3, 2-4, 3-4, 4-5)
# check the graph object
# UN stands for undirected network
g
# list vertices
V(g)
# list edges
E(g)
# plot graph
plot(g)

# Create directed graph
dg = graph.formula(1-+2, 1-+3, 1-+4, 2+-3, 2+-4, 3-+4, 4++5)
# check the graph object
# DN stands for directed network
dg
# list vertices
V(dg)
# list edges
E(dg)
# plot graph
plot(dg, edge.arrow.size=1)

# modify vertex labels
V(dg)$name = c("Sam", "Mary", "Alex", "Joe", "Tom")
plot(dg, edge.arrow.size=0.5, vertex.size=50)

# get and create from adjacency matrix
get.adjacency(g)
g_mx = get.adjacency(g, sparse = F)
g_mx
graph_from_adjacency_matrix(g_mx, mode='undirected')

# get and create from edge list as two-column matrix
get.edgelist(g)
graph_from_edgelist(get.edgelist(g), directed=F)

# get and create from edge list as two-column data frame
as_data_frame(g)
graph_from_data_frame(as_data_frame(g), directed=F)


# subgraph
plot(induced.subgraph(g, 1:5))

# restricting g to nodes 1-4 is the same as removing node 5 from g
plot(induced.subgraph(g, 1:4))
plot(g - vertices(5))

# restricting g to nodes 1 and 5
plot(induced.subgraph(g, c(1,5)))

# h is g without node 5, ie. K4
h = g - vertices(5)
# k is K4 with an isolated node 5
k = h + vertices(5)
plot(k)
# j is k with the addition of an edge between 4 and 5, which is the same as g
j = k + edges(c(4,5))
plot(j)
# we can chain these operations together
plot(h + vertices(5) + edges(c(4,5)))

# forming larger graph
plot(h)
# h1 is K4 with an isolated node 5
h1 = h + vertices(5)
# h2 is a graph with 4 and 5 connected
h2 = graph.formula(4-5)
plot(h2)
# union h1 and h2 will union the vertex set and edge set. In effect, we get back g
plot(graph.union(h1, h2))
# '+' is the same as graph.union
plot(h1 + h2)
# h3 is a graph with 4 and 6 connected
h3 = graph.formula(4-6)
# union h1 and h3 will create a graph with 5 isolated
plot(graph.union(h1, h3))

# vertex features
vcount(dg)
V(dg)$name
plot(dg)
V(dg)$color = 1:5
# adjust arrow size and vertex size
plot(dg, edge.arrow.size=0.05, vertex.size=50)

# edge weight
ecount(dg)
E(dg)$weight = runif(ecount(dg), 0, 5)
# test whether dg is weighted network
is.weighted(dg)
# plot without argument
plot(dg)
# plot with edge width being adjusted according to edge weight
plot(dg, edge.arrow.size=1, edge.width=E(dg)$weight)

## Lawyer example
# load network
lawyer_collaboration = read.csv(file='lawyer_collaboration.csv')
View(lawyer_collaboration)
# load vertex information
lawyer_feature = read.csv(file='lawyer_feature.csv', stringsAsFactors = F)
View(lawyer_feature)

# create graph using loaded network and vertex information
g.lawyer = graph_from_data_frame(lawyer_collaboration, 
                                 directed=F,
                                 vertices=lawyer_feature)
vcount(g.lawyer)
ecount(g.lawyer)
list.vertex.attributes(g.lawyer)

plot(g.lawyer)
plot(g.lawyer, 
     vertex.label=lawyer_feature$Age,
     vertex.size = 20)



## Statistics of Graph
# test whether is simple graph
plot(g)
is.simple(g)
is.simple(g + edge(3,5))
is.simple(g + edge(2,3))
is.simple(g + edge(2,2))

# mg is a multi-graph with 2 edges between 2 and 3
mg = g + edge(2,3)
plot(mg)
is.weighted(mg)
# simplify multi-graph to retain only one edge
simplify(mg)
is.weighted(simplify(mg))
plot(simplify(mg))
# transform a multi-graph into a weighted graph by summing the weights on the multi-edges
wg = mg
plot(wg)
E(wg)$weight = 1
E(wg)$weight
is.weighted(wg)
wg = simplify(wg)
is.weighted(wg)
E(wg)$weight
plot(wg, edge.width=E(wg)$weight)

# neighbors of node
neighbors(g, 1)
neighbors(g, 5)

# degree of node
degree(g)

degree(dg, mode="in")
degree(dg, mode="out")
degree(dg)

# connectivity
plot(g)
# test whether network is connected
is.connected(g)
# find components
clusters(g)

# h1 + h3 is disconnected with isolated 5
plot(h1 + h3)
is.connected(h1 + h3)
clusters(h1 + h3)

plot(dg, edge.arrow.size=0.5)
is.connected(dg, mode="weak")
is.connected(dg, mode="strong")

# test cliques
plot(g)
maximal.cliques(g, min=3)
# the size of the largest clique
clique.number(g)

# test DAG
plot(dg, edge.arrow.size=0.5)
is.dag(dg)

# test bipartite
g1 = graph.formula(1-2, 1-3, 1-4, 2-3, 2-4, 3-4, 4-5)
plot(g1)
# The first element res in the output informs us whether it can be arranged into a bipartite network or not. The second element type informs us which group the node should be placed into. 
bipartite_mapping(g1)

g2 = graph.formula(1-4, 1-5, 2-4, 2-5, 3-4, 3-5)
plot(g2)
# The first element res in the output informs us whether it can be arranged into a bipartite network or not. The second element type informs us which group the node should be placed into. 
bipartite_mapping(g2)
# Be careful about the node label ordering
V(g2)


