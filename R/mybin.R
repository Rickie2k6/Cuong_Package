#' Simulate a binomial distribution and plot it
#'
#' This function runs a binomial simulation with a given number of iterations,
#' number of trials per experiment, and probability of success, then produces
#' a barplot of the relative frequencies of the number of successes.
#'
#' @param iter Number of simulated experiments.
#' @param n Number of Bernoulli trials in each experiment.
#' @param p Probability of success in each trial.
#'
#' @return A table of relative frequencies for Y = 0, 1, ..., n.
#' @export
#'
#' @examples
#' # 1000 experiments, n = 10, p = 0.7
#' mybin(iter = 1000, n = 10, p = 0.7)
#' @importFrom graphics barplot polygon
#' @importFrom grDevices rainbow
#' @importFrom stats dnorm
#' @export
mybin = function(iter = 100, n = 10, p = 0.5){
  sam.mat = matrix(NA, nr = n, nc = iter, byrow = TRUE)
  succ    = c()
  for(i in 1:iter){
    sam.mat[, i] = sample(c(1, 0), n, replace = TRUE, prob = c(p, 1 - p))
    succ[i]      = sum(sam.mat[, i])          # Y = number of successes
  }
  succ.tab = table(factor(succ, levels = 0:n))
  barplot(succ.tab / iter,
          col  = rainbow(n + 1),
          main = "Binomial simulation",
          xlab = "Number of successes")
  succ.tab / iter
}
