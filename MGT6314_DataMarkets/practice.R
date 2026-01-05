###########################
#
# Copyright (C) Chris Gu.
#
###########################


## Load the Lawyer example

# load network / edge list
lawyer_collaboration = read.csv('lawyer_collaboration.csv', stringsAsFactors = F)
View(lawyer_collaboration)

# load vertex information
# Name: node name
# Status: whether active
# Gender: 1 = male, 2 = female
# Office: which office
# Years: number of years in the field
# Age
# Practice: which practice
# School: graduated from which school
lawyer_feature = read.csv('lawyer_feature.csv', stringsAsFactors = F)
View(lawyer_feature)

# combine into one graph
library(igraph)
g.lawyer = graph_from_data_frame(lawyer_collaboration,
                                 directed = F,
                                 vertices = lawyer_feature)

g.lawyer

## Summaigraphdata## Summary statistics

# plot the network
plot(g.lawyer, vertex.label.cex=0.6)

# is it simple
is.simple(g.lawyer)

# is it weighted
is.weighted(g.lawyer)

# obtain its adjacency matrix
g.lawyer_adj = get.adjacency(g.lawyer, sparse = F)


# How many components are there
clusters(g.lawyer)

# remove the isolated nodes
g.lawyer_sub = g.lawyer - vertices(c('V8', 'V23'))
g.lawyer_sub
V(g.lawyer_sub)

#equivalently
decompose.graph(g.lawyer)[[1]]

# cliques
maximal.cliques(g.lawyer_sub, min=3)

# the size of the largest clique
clique.number(g.lawyer_sub)

# is it bipartite
bipartite_mapping(g.lawyer_sub)

# Diameter
diameter(g.lawyer_sub)

# degree centrality
V(g.lawyer_sub)$degree_cen = degree(g.lawyer_sub) / (vcount(g.lawyer_sub)-1)
V(g.lawyer_sub)$degree_cen

# closeness centrality
V(g.lawyer_sub)$closeness_cen = closeness(g.lawyer_sub, normalized = T)
V(g.lawyer_sub)$closeness_cen

# betweenness centrality
V(g.lawyer_sub)$betweenness_cen = betweenness(g.lawyer_sub, normalized = T)
V(g.lawyer_sub)$betweenness_cen


# clustering coeff
temp = transitivity(g.lawyer_sub, type='local')
temp[is.na(temp)] = 0
temp
V(g.lawyer_sub)$clustering_coef = temp
V(g.lawyer_sub)$clustering_coef
g.lawyer_sub

## Load lawyer case data
lawyer_case = read.csv('lawyer_case.csv')
View(lawyer_case)

# Distribution of revenue
hist(lawyer_case$revenue)

# Distribution of revenue by lawyer
boxplot(lawyer_case$revenue ~ lawyer_case$name)


# Distribution of win rate
summary(lawyer_case$win)

# Dist of win rate by lawyer
tapply(lawyer_case$win, lawyer_case$name, mean)


## Predict Revenue
# merge data
temp = data.frame(get.vertex.attribute(g.lawyer_sub))
lawyer_case_feature = merge(lawyer_case, temp, by='name')
View(lawyer_case_feature)

#Take subset of data
dim(lawyer_case_feature)
#737 rows, with 15 cols

leaveout = 1:100


fit1 = lm(revenue ~ Seniority +
           factor(Gender) +
           Years +
           Age +
           factor(Office) +
           factor(School) +
           factor(Practice),
         data = lawyer_case_feature[-leaveout,])

summary(fit1)

predict1 = predict(fit1, newdata = lawyer_case_feature[leaveout,])

#Let's check if the prediction matches the actual
plot(lawyer_case_feature[leaveout,]$revenue, predict1)

#Check the root mean squared error
sqrt(mean((lawyer_case_feature[leaveout,]$revenue-predict1)^2))

#Model 2
fit2 = lm(revenue ~ Seniority +
            factor(Gender) +
            Years +
            Age +
            factor(Office) +
            factor(School) +
            factor(Practice) +
            degree_cen +
            betweenness_cen +
            clustering_coef,
          data = lawyer_case_feature[-leaveout,])

summary(fit2)

predict2 = predict(fit2, newdata = lawyer_case_feature[leaveout,])

#Let's check if the prediction matches the actual
plot(lawyer_case_feature[leaveout,]$revenue, predict2)

#Check the root mean squared error
sqrt(mean((lawyer_case_feature[leaveout,]$revenue-predict2)^2))





## Predict Win

fit3 = lm(win ~ Seniority +
            factor(Gender) +
            Years +
            Age +
            factor(Office) +
            factor(School) +
            factor(Practice),
          data = lawyer_case_feature[-leaveout,])

summary(fit3)

predict3 = predict(fit3, newdata = lawyer_case_feature[leaveout,])

#Let's check if the prediction matches the actual
plot(lawyer_case_feature[leaveout,]$win, predict3)

#Check the root mean squared error
sqrt(mean((lawyer_case_feature[leaveout,]$win-predict3)^2))

#Model 2
fit4 = lm(win ~ Seniority +
            factor(Gender) +
            Years +
            Age +
            factor(Office) +
            factor(School) +
            factor(Practice) +
            degree_cen +
            betweenness_cen +
            clustering_coef,
          data = lawyer_case_feature[-leaveout,])

summary(fit4)

predict4 = predict(fit4, newdata = lawyer_case_feature[leaveout,])

#Let's check if the prediction matches the actual
plot(lawyer_case_feature[leaveout,]$win, predict4)

#Check the root mean squared error
sqrt(mean((lawyer_case_feature[leaveout,]$win-predict4)^2))
