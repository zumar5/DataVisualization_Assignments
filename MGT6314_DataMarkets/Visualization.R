###########################
#
# Copyright (C) Chris Gu.
#
###########################


## Visualize Graph
library(igraph)

# lattice network
g.lattice = graph.lattice(c(5, 5, 5))
plot(g.lattice, vertex.label=NA, vertex.size = 5)

# blog data
# edge means citation
g.aidsblog = read.graph("aidsblog.gml", format='gml')

# Circular layout
plot(g.lattice, layout=layout.circle, vertex.label=NA, vertex.size=1)
plot(g.aidsblog, layout=layout.circle, vertex.label=NA, vertex.size=1, 
     edge.arrow.size=0.05, edge.arrow.width=0.05)

# Fruchterman and Reingold layout
plot(g.lattice, layout=layout.fruchterman.reingold, vertex.label=NA, vertex.size=1)
plot(g.aidsblog, layout=layout.fruchterman.reingold, vertex.label=NA, vertex.size=1,
     edge.arrow.size=0.05, edge.arrow.width=0.05)

# Kamada and Kawai layout
plot(g.lattice, layout=layout.kamada.kawai, vertex.label=NA, vertex.size=1)
plot(g.aidsblog, layout=layout.kamada.kawai, vertex.label=NA, vertex.size=1,
     edge.arrow.size=0.05, edge.arrow.width=0.05)

# forest
g.forest = graph.formula(1-+2, 2-+5, 2-+6, 2-+7, 
                       3-+8, 3-+9,
                       4-+10)
plot(g.forest, layout=layout.circle, vertex.size=30, 
     edge.arrow.size=0.5, edge.arrow.width=0.5)
plot(g.forest, layout=layout.reingold.tilford(g.forest, circular=T), vertex.size=30, 
     edge.arrow.size=0.5, edge.arrow.width=0.5)
plot(g.forest, layout=layout.reingold.tilford, vertex.size=30, 
     edge.arrow.size=0.5, edge.arrow.width=0.5)

# To highlight the local structure of a given node, we can use vertex centric view of network, which shows the node and its immediate neighbors.
library(igraphdata)
data("karate")

par(mfrow=c(1,3))

# Full network
plot(karate, layout=layout.fruchterman.reingold, 
     vertex.size=20, vertex.color="lightblue")
title("Full Network")

# Vertex centric view of network
# form list of neighboring subgraphs from the perspective of each node
nbds = graph.neighborhood(karate, order=1)
# Mr. Hi
nbds[[1]]
# John A, the Administrator
nbds[[34]]
# the head instructor (vertex 1) and the administrator (vertex 34) have the largest degree
vcount(nbds[[1]])
vcount(nbds[[34]])
g.karate.1 = nbds[[1]]
g.karate.2 = nbds[[34]]
plot(g.karate.1, vertex.size=20, vertex.color=c("red", rep("lightblue", 16)))
title("Neighbor of Mr Hi")
plot(g.karate.2, vertex.size=20, vertex.color=c(rep("lightblue", 17), "red"))
title("Neighbor of Administrator")


## Letters example
# load network
LetterEdges = read.csv(file='LetterEdges.csv', sep=';')
# load vertex information
LetterNodes = read.csv(file='LetterNodes.csv', sep=';')

# combine into one graph
g.letter = graph_from_data_frame(LetterEdges, 
                                 directed=T,
                                 vertices=LetterNodes)
vcount(g.letter)
ecount(g.letter)
list.vertex.attributes(g.letter)

par(mfrow=c(1,1))
plot(g.letter, layout=layout.fruchterman.reingold, vertex.label=NA, vertex.size=1,
     edge.arrow.size=0.1, edge.arrow.width=0.25)

