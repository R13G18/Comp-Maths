## pval.discrete:
##
## s: test statistic
## x: events of s must be increasing (checks)
## dz: density of x (ideally unimodal)
## vis: optional visuals
##
## most of the work is to figure out the reflection
## used by R's binom.test function, but would also
## be applicable to other tests with discrete 
## sampling distributions
##
## returns two-tailed p-value

## @knitr pval.discrete
pval.discrete <- function(s, x, xd, vis=FALSE)
{
  ## some checks
  lx <- length(x)
  if(lx != length(xd)) stop("x, xd length mismatch")
  if(any(xd < 0)) stop("density must be positive")
  if(any(diff(x) <= 0)) stop("x must be increasing")
  
  ## normalize
  eps <- 2/sum(xd)
  xd <- xd/sum(xd)
  
  ## calculate mode using "lower reflected density" rule
  mode <- which.max(xd)
  if(s <= x[mode]) {               ## stat is in left tail
    il <- x <= s                   ## indices of left tail
    ps <- sum(xd[il])              ## left tail pval
    d <- max(xd[il]) + eps         ## max dens for right tail
    ri <- min(which(x >= mode & xd <= d))
    r <- x[ri]                     ## reflected stat value
    pr <- sum(xd[ri:lx])           ## right tail pval
  } else {                         ## stat is in the right tail
    ir <- x >= s                   ## indices of right tail
    ps <- sum(xd[ir])              ## pval in right tail
    d <- max(xd[ir]) + eps         ## max dens for left tail
    ri <- max(which(x <= mode & xd <= d))
    r <- x[ri]                     ## reflected stat value
    pr <- sum(xd[1:ri])            ## left tail pval
  }
  
  ## pval from both tails
  p <- ps + pr
  
  ## possibly plot
  if(vis) {
    
    ## plot empirical sampling density
    ran <- range(c(s, r, x[xd > 0]))
    w <- diff(x)[1] / 2
    h <- structure(list(breaks   = c(x - w, tail(x, 1) + w),
                        counts   = xd,
                        density  = xd,
                        mids     = x,
                        xname    = "S",
                        equidist = TRUE),
                   class = "histogram")
    
    plot(h, main="", xlim=ran, xlab="Number of successes, S",
         ylab="Estimated Probability Mass", yaxt = "n")
    axis(2, at=pretty(c(0, max(xd))), las=1)
    
    ## show test stat and reflection
    abline(v=c(s, r), lty=1:2, col=2, lwd=2)
    
    ## put legend
    legend("topright", c("s", "reflect"), col=2, lty=1:2, lwd=2, bty="n")
  }
  
  ## return p-value
  return(p)
} 