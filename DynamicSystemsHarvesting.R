rm(list=ls())
#### 2a: Plot growth function as dn/dt vs. n ####
# Define model parameters
r0 = 1
K = 100
n0 <- 1
h <- 0.5

# Range of population sizes
n_vec <- seq(0, K*1.2, length.out = 200)

# Population growth 
growth <- r0 * n_vec * (1 - n_vec / K) - h * n_vec

# Plot
plot(n_vec, growth, type = "l",
     xlab = "Population size (n)",
     ylab = "Growth (dn/dt)",
     xlim = c(0, 150),
     ylim = c(-20, 30))
abline(h = 0, 
       col = "red",
       lty = 2)

# equilibrium depends on harvesting effort 
# larger h = lower equilibrium

#### 2b: solve differential equation ####
# Define parameters
P <- list(r0 = 1, K = 100, h = 0.5)
n0 <- 1

# Define growth function
logisticGrowth <- function(t, n, P) {
  dndt <- P$r0 * n * (1 - n / P$K) - P$h * n
  return(list(dndt))
}

# Set up a vector of time-points
timevec <- seq(0, 20, length.out = 200)

# Call the ode function
out <- ode(y = n0, 
           func = logisticGrowth,
           times = timevec,
           parms = P)

plot(out, 
     type = "l",
     xlab = "Time",
     ylab = "Population size",
     main = "Logistic Growth",
     ylim = c(0, 105))
abline(h = K, 
       col = "red",
       lty = 2)

#### 2c: confirm equilibrium ####

# at h = 0.5, population size reaches equilibrium at n = 50
# equilibrium is below carrying capacity 

# n* = 0 or K(1 - h/r)
# a lower h means a higher population size at equilibrium

plot(n_vec, growth, type = "l",
     xlab = "Population size (n)",
     ylab = "Growth (dn/dt)",
     xlim = c(0, 150),
     ylim = c(-20, 30))
abline(h = 0, 
       col = "red",
       lty = 2)

# population size at equilibrium point
# n* = K(1 - h / r)
P$K*(1 - (P$h / P$r0))
# n* = 50 at h = 0.5

# stability of equilibrium 


#### 2d: return to equilibrium ####
 








