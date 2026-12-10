## Monty Bern - calculate 2-sided Bernoulli test via Monte Carlo and return a p-value along w/ optional visual

source("pval_discrete.R")

monty.bern <- function(s, n, p, N, vis)
  {
  ## Sanity check
  if (length(s) != 1 && s>= 0) stop("s should be a positive scalar")
  if (length(n) != 1 && n>= s) stop("need scalar n >= s")
  
  ## MC code 
  S.dens <- rep(0, n+1)
  for (i in 1:N) {
    Ys = rbinom(n, 1, p)
    sY <- sum(Ys)
    S.dens[sY + 1] <- S.dens[sY +1] + 1
  }
  pval <- pval.discrete(s, 0:n, S.dens, vis)
  
  return(list(stat=s, n=n, N=N, pval=pval))
}

out <- monty.bern(10, 22, 0.27, 10000, vis=TRUE)
# abline(v=c(1), lty=1, col=3, lwd=2)