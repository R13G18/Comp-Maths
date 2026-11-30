y <- c(76.0,74.0,72.0,72.8,76.8,75.2,74.0,77.6,74.0,76.4,74.8,76.4,75.2,74.4,76.0,75.6,74.4,76.0,74.8,74.8,77.2,74.0,74.8,74.8,76.8,
76.0,73.6,74.8,75.6,76.4,71.7,74.0,74.0,72.8,76.0,72.8,68.9,76.4,74.4,70.9,72.0,71.7,73.2,70.5,70.1,72.8,69.3,72.8,70.5,74.0,73.6,72.0,70.9,70.9,72.0,
72.0,75.2,74.0,72.4,79.1,76.8,74.8,76.8,75.6,75.6,67.7,70.9,70.9,70.1,75.2,74.0,75.2,72.0,70.9,70.9,74.0,75.2,71.3,70.5,70.1,67.3,68.1,73.2,70.1,70.1,
69.3,73.2,72.8,68.9,68.9,71.7,71.3,73.2,71.7,71.3,72.8,70.9,69.7,74.4,71.7,67.7,72.8,69.3,69.3,70.9,70.5,71.7,72.4,73.6,70.9,70.9,75.6,73.6,66.5,68.5,
70.9,71.7,72.8,72.4,72.0,69.3,76.8,69.7,74.8,72.8,66.9,74.0,66.1,68.9,71.3,68.9,76.0,71.3,72.0,73.6,70.1,76.8,70.1,
76.4,74.0,70.9,75.6,73.6,73.6,70.5,73.6,75.2,70.9,68.9,71.3,72.4,75.2,71.7,69.3,67.3,70.5,72.0,75.6,73.2,74.4,70.1,70.9,73.6,72.4,74.4,73.6,75.2,73.6,
72.8,76.0,68.9,72.0,72.8,70.5,77.6,73.6,66.1,73.2,74.0,72.8,76.4,78.7,68.9,70.1,72.0,66.9,70.9,70.9,70.9,67.3,69.3,70.9,68.9,72.0,69.3,70.1,67.7,70.1,
67.7,68.9)
## y = footballer heights (inches), same as Q2
n <- length(y)
n
summary(y)

mu <- 69
sigma2 <- 3^2

## basketball players: real NBA heights (inches), 2018-19 season

heights <- c(69, 70, 71, 72, 73, 74, 75, 76, 77, 78, 79, 80, 81, 82, 83, 84, 85, 86, 87)
counts  <- c(1, 1, 1, 9, 16, 15, 34, 41, 46, 51, 46, 52, 50, 53, 33, 29, 13, 1, 2)
x <- rep(heights, counts)
m <- length(x)
summary(x)

ygrid <- seq(55, 92, length=1000)
plot(ygrid, dnorm(ygrid, mu, sqrt(sigma2)), type="l",
     xlab="height (inches)", ylab="density N(69, 3^2)", lwd=2)
points(y, abs(rnorm(n, 0, 0.005)))
points(x, abs(rnorm(m, 0, 0.005)), col=4)
legend("topleft", c("footballers", "basketball"), pch=21, col=c(1, 4), bty="n")

## test statistic: difference in mean height
s <- mean(y) - mean(x)
s

## put everyone in one group
all_heights <- c(y, x)

N <- 10000                      ## number of MC trials
Ss <- rep(NA_real_, N)          ## storage for sampled test stats
for(i in 1:N) {                 ## each MC trial
  shuffled <- sample(all_heights)         ## mix up who is who
  Ys <- shuffled[1:n]                     ## pretend footballers
  Xs <- shuffled[(n+1):(n+m)]             ## pretend basketball players
  Ss[i] <- mean(Ys) - mean(Xs)            ## calculate test stat
}

hist(Ss, main="", xlab="difference in mean height (inches)", xlim=range(Ss, s, -s))
abline(v=c(s, -s), lty=1:2, col=2, lwd=2)
legend(x=2, y=2000, c("s", "reflect"), col=2, lty=1:2, lwd=2, bty="n")

## p-value
p <- mean(abs(Ss) >= abs(s))
p