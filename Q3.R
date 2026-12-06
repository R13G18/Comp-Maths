# Q.3 An exploration of the use of simulation to explore sampling distributions.

# Essentially the idea behind this is that we can look at a population with a known distribution and then draw
# samples from the population repeatedly and find some statistic about them (mean, median,...) and then compare all
# of these statistics to create a new distribution of the samples.

# This is then useful to us as we can refer back to the sampling distribution to determine whether a sample we take
# in the future is unreasonable as we can calculate a p-value with the sampling distribution.

# Assumptions: our population is actually distributed exactly how we think
# We rely on the population mean and standard deviation but we aren't actually able to know these true values so the uncertainty 
# is passed on into the sampling distribution.

# ---- Sampling Distribution on NBA player heights ----

# --HOW TO USE--
# simulate_sampling takes five inputs; int or float mu, int/float sigma, int N, array of integer values sample_sizes, int seed.
# then do: result <- simulate_sampling(mu, sigma, N, sample_sizes, seed), where the result is a data frame of size len(sample_sizes) * N.

simulate_sampling <- function(mu = 69, sigma = 3, N = 100000, sample_sizes = c(5, 50, 100, 200), seed = 0) {
  set.seed(seed)  # For reproducible results

  results <- data.frame ( # Making a data frame to store the results of each sample size.
    sample_size = rep(sample_sizes, each = N),  # Sets the first column of sample_size to be each size in sample_sizes repeated N times. i.e. 5,5,..,50,50..,100,..
    mean = NA,
    median = NA
  )
  
  for (size in sample_sizes) {  
    means <- rep(0, N)  # Initializing an array for the mean values
    medians <- rep(0, N)  # Same but for median values
    
    for (i in 1:N) {  # Monte-Carlo simulation on a normal distribution; N(mu, sigma)
      Ys <- rnorm(size, mu, sigma)
      muY <- mean(Ys)
      medianY <- median(Ys)
      means[i] <- muY  # Storing the results
      medians[i] <- medianY  # ^
    }
    rows <- which(results$sample_size == size)    # This returns every row position that has sample_size of size in the data frame
    results$mean[rows] <- means  # Adding the stored mean values into the data frame
    results$median[rows] <- medians  # Same but with median values
  }
  return(results)
}

# Will display results as densities for clarity.
results <- simulate_sampling()
sample_sizes <- unique(results$sample_size)  # Gets the sample sizes c(5, 10, 50, ...) from results.
d5    <- density(results$mean[results$sample_size == 5])
d50   <- density(results$mean[results$sample_size == 50])
d100  <- density(results$mean[results$sample_size == 100])
d200 <- density(results$mean[results$sample_size == 200])

plot(d5, xlim = c(64, 74), ylim = c(0, max(d200$y)),
     main = "Sampling distribution densities of the mean by sample size",
     xlab = "Sample mean height (inches)")
lines(d50, col="green")
lines(d100, col="blue")
lines(d200, col = "red")
abline(v=69, col="purple")
abline(v=72.43, col="pink", lwd=3)
legend("topright",
       legend = c("n=5", "n=50", "n=100", "n=200", "mean", "footballer heights"),
       col = c("black", "green", "blue", "red", "purple", "pink"),
       lwd = 2
)

# Comparing the standard error of the mean and median.

se_mean   <- tapply(results$mean, results$sample_size, sd)
se_median <- tapply(results$median, results$sample_size, sd)
sizes     <- as.numeric(names(se_mean))

se_table <- data.frame(
  sample_size    = sizes,
  simulated_mean = se_mean,
  simulated_med  = se_median,
  theoretical    = 3 / sqrt(sizes)
)
se_table

d50_med <- density(results$median[results$sample_size == 50])
plot(d50, xlim = c(64, 74), ylim = c(0, max(d50$y, d50_med$y)))
lines(d50_med, col="green")
abline(v=69, col="purple")
legend("topright",
       legend = c("mean", "median", "actual mean value"),
       col = c("black", "green", "purple"),
       lwd = 2
)

# We can see from the plot above that the mean is a far better estimator for Normal data as the median varies significantly compared to the mean.

pval.sim <- function(results, obs, n, mu) {
  sims <- results$mean[results$sample_size == n]
  mean(abs(sims - mu) >= abs(obs - mu))
}

pval.sim(results, 72.43, 5, 69)
