rm(list=ls())
#### Random Walk ####
N <- 100
tmax <- 300

### a) write a function for random walks ###
randomWalk <- function(N, tmax) { # define expected arguments
  stopifnot(N >= 1, tmax >= 0)
  
  increments <- matrix(rnorm(tmax*N), nrow = tmax, ncol = N) # create a matrix of N columns/simulations for 1:tmax
    1:tmax
  # placeholder matrix
  positions <- matrix(0, nrow = tmax + 1, ncol = N)
  
  if(tmax > 0) {
    cumulative <- apply(increments, 2, cumsum) # calculate the cumulative sum for the 'increments' matrix
    positions[-1, ] <- matrix(cumulative, nrow = tmax, ncol = N)
  }
  
  rownames(positions) <- 0:tmax
  positions

}

### plot random walks ###
N <- 100

walks <- randomWalk(N = N, tmax = 300)

# matplot = matrices plot
matplot(0:300, walks, type="l", col = "lightblue",
        xlab = "Time",
        ylab = "Position",
        main = "Random Walks")
abline(h = 0, lty = 2, col = "grey50")

### Plot endpoints ###
# short time
short <- randomWalk(N = 5000, tmax = 50)
# long time
long <- randomWalk(N = 5000, tmax = 300)

par(mfrow = c(1,2))

hist(short[nrow(short),], breaks = 35, col = "skyblue", border = "white",
     main = "Endpoint: tmax = 50",
     xlab = "Position final")
hist(long[nrow(long),], breaks = 35, col = "skyblue", border = "white",
     main = "Endpoint: tmax = 300",
     xlab = "Position final")

# a larger tmax means that the endpoints are more widely distributed

par(mfrow = c(1,1))

### Draw from distribution of [-1, 1] ###
## change rnorm --> runif
# rnorm: -60 < position < 20 
















#### Queue ####
runQ <- function(Pin, Pout, T_queue) {
  Q_length <- 0
  Q_stored <- rep(0, T_queue)
  for(t in 1:T_queue) {
    if(runif(1)<Pin){
      Q_length <- Q_length + 1
    }
    if(runif(1)<Pout && Q_length>0){
      Q_length <- Q_length - 1
    }
    Q_stored[t] <- Q_length
  }
  plot(1:T_queue, Q_stored, type = "l")
  
}

result <- runQ(Pin = 0.4, Pout = 0.5, T_queue = 1000)


#### Moran Process ####
rm(list=ls())

runMoran <- function(N, tmax = 100000, s = 0) {
  stopifnot(N >= 2, tmax >= 0, s > -1)
  nA <- 1L
  steps <- 0L # L makes this variable an integer
  
  while(nA > 0 && nA < N && steps < tmax) {
    # select the type of individual that dies
    diesA <- rbinom(1, size = 1, prob = nA / N) == 1
    if(diesA) nA <- nA - 1L
    
    # reproduction is sampled among the survivors
    n_survivors <- N - 1L
    if(n_survivors > 0) {
      weight_A <- nA * (1 + s)
      weight_B <- (n_survivors - nA)
      prob_A <- if(weight_A + weight_B == 0) 0 
      else
        weight_A / (weight_A + weight_B)
      reproducesA <- rbinom(1, size = 1, prob = prob_A) == 1
      if(reproducesA) nA <- nA + 1L
    }
    steps <- steps + 1L
  }
  
  list(nA = nA, fixed_A = (nA == N), absorbed = (nA == 0 || nA == N),
       steps = steps)
}

Pfixation <- function(N, repeats = 1000, tmax = 100000, s = 0) {
  sims <- replicate(repeats, runMoran(N = N, tmax = tmax, s = s),
                    simplify = FALSE)
  fixed_A <- vapply(sims, `[[`, logical(1), "fixed_A")
  absorbed <- vapply(sims, `[[`, logical(1), "absorbed")
  c(probability = mean(fixed_A),
    censored_fraction = mean(!absorbed))
  }

Ns <- c(5, 10, 20)
neutral <- t(vapply(Ns, function(n) Pfixation(n, repeats = 2000, tmax = 200000),
                    numeric(2)))
rownames(neutral) <- paste0("N = ", Ns)
neutral
cbind(neutral, theoretical = 1 / Ns)

N <- 10
selection <- sapply(c(0, 0.1, 0.3, 0.,6), function(s) {
  Pfixation(N, repeats = 2000, tmax = 200000, s = s) ["probability"]
})
plot(c(0, 0.1, 0.3, 0.6), selection, type = "b", pch = 19, 
     xlab = "Selective advantage s", 
     ylab = "Estimated fixation probability of A")
abline(h = 1 / N, lty = 2, col = "grey40")

#### Moran Process (v2) ####
rm(list = ls())

runMoran <- function(N, tmax, s) {
  population <- rep('B', N)
  population[1] <- 'A'
  
  for(t in 1:tmax) {
    dying <- sample.int(N, 1) # sample an individual to die
    fitness <- ifelse(population == 'A', 1 + s, 1) #fitness of A is 1+s, fitness of B is 1
    fitness[dying] <- 0
    reproducing <- sample.int(N, 1, prob = fitness) # sample an individual to reproduce based on fitness
    
    population[dying] <- population[reproducing]
  }
  
  return(sum(population == 'A'))
}

Pfixation <- function(N, repeats, s) {
  tmax <- 10000
  count <- 0
  for(i in 1:repeats) {
    Acount <- runMoran(N, tmax, s)
    if(Acount == N) {
      count <- count + 1
    }
  }
  return(count / repeats)
}

Pfixation(1000, 100, 0.3)

#### Discrete-time dynamics and the Ricker model ####
### Equilibria + stability ###
rm(list=ls())

ricker <- function(n0, r0, K, tmax = 100) {
  n <- numeric(tmax + 1)
  n[1] <- n0
  for(t in seq_len(tmax)) {
    n[t + 1] <- n[t] * exp(r0 * (1 - n[t] / K))
  }
  n
}

K <- 100
r_values <- c(0.5, 1.5, 2.5)
cols <- c("steelblue", "darkgreen", "tomato")

plot(0:100, ricker(40, r_values[1], K),
     type = "l",
     lwd = 2,
     col = cols[1], 
     ylim = c(0, 180),
     xlab = "Time",
     ylab = "Population",
     main = "Ricker model trajectories")
for(i in seq_along(r_values)) {
  lines(0:100, ricker(40, r_values[i], K),
        col = cols[i],
        lwd = 2)
}
abline(h = K, lty = 2)
legend("topright",
       legend = paste("r0 = ", r_values),
       col = cols, 
       lty = 1,
       lwd = 2,
       bty = "n")

## return time
-1 / log(0.5)
















