###########################
#
# Copyright (C) Chris Gu.
#
###########################


# Plot of the Lorenz Attractor based on Edward Lorenz's 1963 "Deterministic
# Nonperiodic Flow" publication.
# http://journals.ametsoc.org/doi/abs/10.1175/1520-0469%281963%29020%3C0130%3ADNF%3E2.0.CO%3B2

lorenz = function(x, y, z, s=10, r=28, b=2.667) {
  x_dot = s*(y - x)
  y_dot = r*x - y - x*z
  z_dot = x*y - b*z
  return(c(x_dot, y_dot, z_dot))
}

lorenz(2, 3, 4)

trajectories = function(x_init, y_init, z_init, dt = 0.01, stepCnt = 3000) {
  # Need one more for the initial values
  xs = rep(0, stepCnt + 1)
  ys = rep(0, stepCnt + 1)
  zs = rep(0, stepCnt + 1)
  
  # Setting initial values
  xs[1] = x_init
  ys[1] = y_init
  zs[1] = z_init
  
  # Stepping through "time".
  for (i in 1:stepCnt) {
    # Derivatives of the X, Y, Z state
    output = lorenz(xs[i], ys[i], zs[i])
    x_dot = output[1]
    y_dot = output[2] 
    z_dot = output[3]
    xs[i + 1] = xs[i] + (x_dot * dt)
    ys[i + 1] = ys[i] + (y_dot * dt)
    zs[i + 1] = zs[i] + (z_dot * dt)
  }
  
  return(list(xs=xs, ys=ys, zs=zs))
}

stepCnt = 3000
output1 = trajectories(x_init = 0, y_init = 1, z_init = 1.05, stepCnt = stepCnt)
output2 = trajectories(x_init = 0.0001, y_init = 1, z_init = 1.05, stepCnt = stepCnt)

# 1D plot
par(mfrow=c(3,1))
plot(0:stepCnt, output1$xs, type='l', col='#FF5E71')
lines(0:stepCnt, output2$xs, lty=2, col='#5E91FF')
plot(0:stepCnt, output1$ys, type='l', col='#FF5E71')
lines(0:stepCnt, output2$ys, lty=2, col='#5E91FF')
plot(0:stepCnt, output1$zs, type='l', col='#FF5E71')
lines(0:stepCnt, output2$zs, lty=2, col='#5E91FF')

# 2D plot
par(mfrow=c(3,1))
plot(output1$xs, output1$ys, type='l', col='#FF5E71')
plot(output1$xs, output1$zs, type='l', col='#FF5E71')
plot(output1$ys, output1$zs, type='l', col='#FF5E71')

# 3D plot
library('plot3D')
par(mfrow=c(1,1))
scatter3D(output1$xs, output1$ys, output1$zs,
          main = "Lorenz's Butterfly Effect",
          col = '#FF5E71', type="l")
