###########################
#
# Copyright (C) Chris Gu.
#
###########################

library(igraph)

# Lawyer example
# load network
lawyer_collaboration = read.csv(file='lawyer_collaboration.csv')
# load vertex information
lawyer_feature = read.csv(file='lawyer_feature.csv')
g.lawyer = graph_from_data_frame(lawyer_collaboration, 
                                 directed="FALSE",
                                 vertices=lawyer_feature)
vcount(g.lawyer)
ecount(g.lawyer)
list.vertex.attributes(g.lawyer)

plot(g.lawyer)

V(g.lawyer)$Seniority
V(g.lawyer)$Years
V(g.lawyer)$Age


## Construct training and validation data (specific to variants of g.lawyer)
construct_data = function(graph, node_feature, validation_size = 0) {
  node_names = V(graph)
  num_node = length(node_names)
  A = get.adjacency(graph, sparse=FALSE)
  modified_graph = graph
  
  # If validation_size != 0, modify graph in-place (for structural attributes), and leave A unmodified (for outcome)
  if (validation_size != 0) {
    validation_index = sample(1:(num_node*(num_node-1)/2), validation_size)
    
    modified_A = A
    index = 1
    # assuming undirected network
    for (i in 1:(length(node_names)-1)) {
      for (j in (i+1):length(node_names)) {
        if (index %in% validation_index) {
          modified_A[i, j] = 0
          modified_A[j, i] = 0
        }
        index = index + 1
      }
    }

    modified_graph = graph_from_adjacency_matrix(modified_A, mode='undirected')
  }
  
  node_pairs = c()
  # template specific to g.lawyer
  temp = data.frame(# outcome
                    connected=integer(),
                    
                    # node attributes
                    Seniority = integer(),
                    Gender = integer(),
                    Office = integer(),
                    Years = integer(),
                    Age = integer(),
                    Practice = integer(),
                    School = integer(),
                    
                    # structural attributes
                    distance = double(),
                    common_neighbor = double(),
                    Jaccard = double(),
                    Adamic = double(),
                    PA = double(),
                    
                    stringsAsFactors = F)
  data = temp
  
  # create structural attributes using modified_A and modified_graph, and unmodified node_feature
  # assuming undirected network
  index = 1
  for (i in 1:(length(node_names)-1)) {
    for (j in (i+1):length(node_names)) {
      # Node attributes use the unmodified information
      node_1 = paste('V', node_names[i], sep='')
      node_2 = paste('V', node_names[j], sep='')
      node_1_data = subset(node_feature, Name == node_1)
      node_2_data = subset(node_feature, Name == node_2)
      
      node_pairs[index] = paste(node_1, '-', node_2, sep='')
      
      # Outcome variable uses the unmodified adjacency matrix
      data[index, 'connected'] = A[node_1, node_2]
      
      # Node attributes use the unmodified information
      data[index, 'Seniority'] = abs(node_1_data$Seniority - node_2_data$Seniority)
      data[index, 'Gender'] = (node_1_data$Gender == node_2_data$Gender) * 1
      data[index, 'Office'] = (node_1_data$Office == node_2_data$Office) * 1
      data[index, 'Years'] = abs(node_1_data$Years - node_2_data$Years)
      data[index, 'Age'] = abs(node_1_data$Age - node_2_data$Age)
      data[index, 'Practice'] = (node_1_data$Practice == node_2_data$Practice) * 1
      data[index, 'School'] = (node_1_data$School == node_2_data$School) * 1
      
      # Structural attributes use the modified_graph
      node_1_nbd = neighbors(modified_graph, node_1)
      node_2_nbd = neighbors(modified_graph, node_2)
      common_nbd = intersect(node_1_nbd, node_2_nbd)
      
      data[index, 'distance'] = shortest.paths(modified_graph, node_1, node_2)
      data[index, 'common_neighbor'] = length(common_nbd)
      data[index, 'Jaccard'] = 
        length(common_nbd) / length(union(node_1_nbd, node_2_nbd))
      data[index, 'Adamic'] = 0
      for (k in common_nbd) {
        data[index, 'Adamic'] = data[index, 'Adamic'] + 
          1 / log(length(neighbors(modified_graph, k)))
      }
      data[index, 'PA'] = length(node_1_nbd) * length(node_2_nbd)
      
      # increment index
      index = index + 1
    }
  }
  rownames(data) = node_pairs
  
  # remove Inf in the data, which causes problem in modeling
  data[abs(data)==Inf] = NA

  if (validation_size == 0) {
    return(list(training_data=data, validation_data=temp))
  } else {
    return(list(training_data=data[-validation_index,], validation_data=data[validation_index,]))
  }
}
temp = construct_data(g.lawyer, lawyer_feature)
data_full = temp$training_data
dim(data_full)
summary(data_full)

  
## model with only node attributes
set.seed(1)
num_repeat = 10
prediction_list_1 = list()
true_list_1 = list()
prediction_error = rep(0, num_repeat)
for (i in 1:num_repeat) {
  temp = construct_data(g.lawyer, lawyer_feature,
                        validation_size = nrow(data_full) / 5)
  
  # estimate the model WITHOUT these observations (-index removes those obs)
  fit = glm(connected ~ Seniority + 
              Gender + 
              Office + 
              Years + 
              Age + 
              Practice + 
              School, 
            data=temp$training_data, family='binomial')
  # get the predicted probability of spam on the left out data
  predicted = predict(fit, newdata=temp$validation_data, type="response")
  
  # see how well it predicts
  prediction_list_1[[i]] = predicted
  true_list_1[[i]] = temp$validation_data$connected
  prediction_error[i] = mean((temp$validation_data$connected - predicted)^2, na.rm=T)
}
round(mean(prediction_error), 3)
# 0.145



## model with each network attribute in turn
# distance
# common_neighbor
# Jaccard 
# Adamic 
# PA
set.seed(1)
num_repeat = 10
prediction_list_1 = list()
true_list_1 = list()
prediction_error = rep(0, num_repeat)
for (i in 1:num_repeat) {
  temp = construct_data(g.lawyer, lawyer_feature,
                        validation_size = nrow(data_full) / 5)
  
  # estimate the model WITHOUT these observations (-index removes those obs)
  fit = glm(connected ~ PA, 
            data=temp$training_data, family='binomial')
  # get the predicted probability of spam on the left out data
  predicted = predict(fit, newdata=temp$validation_data, type="response")
  
  # see how well it predicts
  prediction_list_1[[i]] = predicted
  true_list_1[[i]] = temp$validation_data$connected
  prediction_error[i] = mean((temp$validation_data$connected - predicted)^2, na.rm=T)
}
round(mean(prediction_error), 3)

# distance
# 0.215

# common_neighbor
# 0.126

# Jaccard 
# 0.136

# Adamic 
# 0.122

# PA
# 0.138


## model with node attributes + each network attribute in turn
# distance
# common_neighbor
# Jaccard 
# Adamic 
# PA
set.seed(1)
num_repeat = 10
prediction_list_1 = list()
true_list_1 = list()
prediction_error = rep(0, num_repeat)
for (i in 1:num_repeat) {
  temp = construct_data(g.lawyer, lawyer_feature,
                        validation_size = nrow(data_full) / 5)
  
  # estimate the model WITHOUT these observations (-index removes those obs)
  fit = glm(connected ~ Seniority + 
              Gender + 
              Office + 
              Years + 
              Age + 
              Practice + 
              School +
              Adamic, 
            data=temp$training_data, family='binomial')
  # get the predicted probability of spam on the left out data
  predicted = predict(fit, newdata=temp$validation_data, type="response")
  
  # see how well it predicts
  prediction_list_1[[i]] = predicted
  true_list_1[[i]] = temp$validation_data$connected
  prediction_error[i] = mean((temp$validation_data$connected - predicted)^2, na.rm=T)
}
round(mean(prediction_error), 3)

# distance
# 0.215

# common_neighbor
# 0.122

# Jaccard
# 0.133

# Adamic 
# 0.119

# PA
# 0.120
