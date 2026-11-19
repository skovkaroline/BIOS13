rm(list = ls())
#### Lecture: Dynamic Systems 1 ####
install.packages("deSolve", dependencies = TRUE)
library(deSolve)

# Define the growth function
expGrowth <- function(t, n, r) {
  dndt <- r * n
  return(list(dndt))
}

# Set up a vector of time-points for the output
timevec <- seq(0, 20, by = 0.1)

# Set up the necessary parameters
r <- 0.1 # per capita growth rate
n0 <- 1  # initial population size 

# Call the ode function to solve the differential
out <- ode(y = n0, 
           func = expGrowth,
           times = timevec,
           parms = r)

# Plot the output
plot(out, main = "Exponential Growth")

## More than one parameters ##

# Define growth function
logisticGrowth <- function(t, n, P) {
  dndt <- P$r0 * n * (1-n / P$K)
  return(list(dndt))
}

# Set up a vector of time-points
timevec <- seq(0, 20, by = 0.1)

# List of parameters
P <- list(r0 = 1, K = 100)
n0 <- 1

# Call the ode function
out <- ode(y = n0, 
           func = logisticGrowth,
           times = timevec,
           parms = P)

plot(out, main = "Logistic Growth")

#### Lecture: Stability Analyses ####

## equilbrium point n* satisfies f(n*) = 0
  # perturbation variable x, such that n = n* + x 
  # introduces deviations from equilibrium
  # dx/dt = f(n* + x)

## linearization: f(n*) + f'(n*)x
  # dx/dt = f'(n*)x


## conditions for stability:
  # stable if f'(n*) < 0 
  # unstable if f'(n*) > 0
  # magnitude of f'(n*) determines rate of return to equilibrium

## rate of return
  # larger |f'(n*)| implies faster convergence/divergence
  # inversely proportional to |f'(n*)|
  # tau = 1 / |f'(n*)|


#### Exercise 1: Logistic population growth function ####

## Plotting growth function against population size 
rm(list=ls())
# 1. Define model parameters
r0 <- 1
K <- 100

# 2. Generate sequence of population sizes
n <- seq(from = 0, 
         to = K * 1.2,
         length.out = 200)

# 3. Calculate growth rate for each population size 
growth <- r0 * n * (1 - n / K)
  # calculates growth for every value in vector n
  # stored in vector called growth

# 4. Plot population growth rate against population size
plot(n, growth , type = 'l',
     xlim = c(0, 150),
     ylim = c(-20, 30),
     xlab = "Population size (n)",
     ylab = "Growth rate (dn/dt)",
     main = "Logistic population growth")
abline(h = 0, lty = 2, col = "red") # where growth = 0
abline(v = K, lty = 2, col = "darkgreen") # carrying capacity
legend("topright",
       legend = c("Growth rate", "Zero growth", "Carrying capacity"),
       col = c("black", "red", "darkgreen"),
       lty = c(1, 2, 2))


#### Exercise 2: Solution of logistic growth ####
# 1. Define model parameters
r0 <- 1
K <- 100
n0 <- 10

# 2. Define a sequence of time points
time <- seq(0, 10, length.out = 200)

# 3. Calculate population size using the exact solution 
n <- K / (1 + (K / n0 - 1) * exp(-r0 * time))
  # this gives the population size at each time point

# !! first exercise: population growth, second exercise: population size !! # 

# 4. Plot population size against time 
plot(time, n, 
     type = "l",
     xlab = "Time",
     ylab = "Population size (n)",
     main = "Analytical logistic growth")
abline(h = K,
       col = "red",
       lty = 2)

#### Exercise 3: Numerical test ####
# 1. Define model parameters
r0 <- 1
K <- 100
n0 <- 10

# 2. Generate a sequence of time points
time <- seq(0, 10, length.out = 200)

# 3. Calculate population size using the solution
n <- K / (1 + (K / n0 - 1) * exp(-r0 * time))

# 4. Calculate numerical derivative using differences 
dn_dt <- diff(n) / diff(time)

# ! has one fewer value that n ! #

# 5. Calculate the time points corresponding to numerical derivatives
time_mid <- (time[-1] + time[-length(time)]) / 2
  # time[-1] remove the first time point
  # time[-length(time)] removes the last time point
  # adding the vectors and dividing by 2 gives the midpoints

# 6. Calculate the theoretical growth rate from logistic equation
n_mid <- K / (1 + (K / n0 - 1) * exp(-r0 * time_mid))
  # calculates the population size at the midpoint of each interval

growth_theoretical <- r0 * n_mid * (1 - n_mid / K)
  # apply the logistic growth equation at each midpoint
  # gives the theoretical growth rate predicted by model

# 7. Plot both estimates against time
plot(time_mid, growth_theoretical,
     col = "blue",
     type = "l",
     xlab = "Time",
     ylab = "Population growth rate (dn/dt)",
     main = "Numerical test of the logistic equation")
points(time_mid, dn_dt,
       col = "red")
legend("topright",
       legend = c("Theoretical growth rate",
                  "Numerical derivative"),
       col = c("blue", "red"),
       lty = c(1, NA),
       pch = c(NA, 16))

#### Exercise 4: Solving logistic equation numerically ####
# 1. Define the model parameters
r0 <- 1
K <- 100
n0 <- 10

# 2. Define the time parameters
t_start <- 0
t_end <- 10
dt <- 0.1

# 3. Calculate the number of time steps 
steps <- (t_end - t_start) / dt
  # determines how many iterations are needed

# 4. Create vectors to store the results
time <- numeric(steps + 1)

n <- numeric(steps + 1)

# 5. Set initial conditions
time[1] <- t_start
n[1] <- n0

# 6. Implement Euler's method using a for loop
for(i in 1:steps) {
  growth <- r0 * n[i] * (1 - n[i] / K)
    # calculates the growth rate at current size
  
  delta_n <- growth * dt
    # calculates the change in population size during this time step
  
  n[i + 1] <- n[i] + delta_n
    # update population size
  
  time[i + 1] <- time[i] + dt
    # update time by adding one time step

}

# 7. Calculate solution for comparison
n_exact <- K / (1 + (K / n0 - 1) * exp(-r0 * time))

# 8. Plot both solutions
plot(time, n_exact,
     type = "l",
     col = "blue",
     xlab = "Time",
     ylab = "Population size (n)",
     main = "Euler's method vs. analytical solution")
points(time, n,
       col = "red")
legend("bottomright",
       legend = c("Analytical solution",
                  "Euler's method"),
       col = c("blue", "red"),
       lty = c(1, NA),
       pch = c(NA, 16))






