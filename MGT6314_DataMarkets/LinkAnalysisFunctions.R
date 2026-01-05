###########################
#
# Copyright (C) Chris Gu.
#
###########################


# This Power Method solves the right eigenvalue problem, so it should produce the same result as eigen function
# This can be used to compute the Eigenvector Centrality
PowerMethod = function(A, num_iteration = 10) {
  n = nrow(A)
  v = rep(1, n)
  v = v / norm(v, type='2')
  for (i in 1:num_iteration) {
    cat("\nIteration", i, ':\n')
    cat('v: ', t(v), '\n')
    last_v = v
    z = A %*% v  # 1. apply the matrix transformation
    cat('||z||:', norm(z, type='2'), '\n')
    
    v = z / norm(z, type='2')  # 2. convert to unit vector
    cat('||v||:', norm(v, type='2'), '\n')
    
    # compute the difference of last_v and v
    cat('||last_v - v||:', norm(last_v - v, type='2'), '\n')
  }
  
  return(c(v))
}


# PageRank function is the same as Power Method, except it solves the left eigenvalue problem
PageRank_basic = function(A, num_iteration = 10) {
  n = nrow(A)
  row_sum = apply(A, 1, sum)
  
  # reset elements of row_sum that are 0 to 1, so that normalizing P to have row sum equal to 1 will go through
  row_sum[row_sum==0] = 1
  
  # normalize P to have row sum equal to 1
  P = A / row_sum
  
  # initialize PageRank score
  w = rep(1, n) / n
  # form P_hat
  P_hat = P
  for (i in 1:num_iteration) {
    cat("\nIteration", i, ':\n')
    cat('w: ', t(w), '\n')
    
    last_w = w
    w = c(t(w) %*% P_hat)  # 1. apply the matrix transformation
    
    cat('sum(w):', sum(w), '\n')
    # compute the difference of last_C and C
    cat('||last_w - w||:', norm(last_w - w, type='2'), '\n')
  }
  
  return(w)
}



# PageRank function is the same as Power Method, except it solves the left eigenvalue problem
# If you want to have dampening, reduce s to a scalar in (0, 1).
# If you want to remove dead end, set remove_dead_end to T.
PageRank = function(A, s = 1, remove_dead_end = T, num_iteration = 10) {
  n = nrow(A)
  row_sum = apply(A, 1, sum)
  
  # if remove dead ends
  if (remove_dead_end) {
    A[row_sum==0,] = 1 / n
  }
  # reset elements of row_sum that are 0 to 1, so that normalizing P to have row sum equal to 1 will go through
  row_sum[row_sum==0] = 1
  
  # normalize P to have row sum equal to 1
  P = A / row_sum
  
  # initialize PageRank score
  w = rep(1, n) / n
  # form P_hat
  P_hat = s * P + (1-s)/n * matrix(1, nrow=n, ncol=n)
  for (i in 1:num_iteration) {
    cat("\nIteration", i, ':\n')
    cat('w: ', t(w), '\n')

    last_w = w
    w = c(t(w) %*% P_hat)  # 1. apply the matrix transformation
    
    cat('sum(w):', sum(w), '\n')
    # compute the difference of last_C and C
    cat('||last_w - w||:', norm(last_w - w, type='2'), '\n')
  }
  
  return(w)
}

