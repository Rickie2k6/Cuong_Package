#' Plot normal curve and return probability
#'
#' @param mu mean of normal distribution
#' @param sigma standard deviation
#' @param a upper bound
#' @return A list containing mu, sigma, a and probability
#' @export
#' @importFrom graphics barplot polygon
#' @importFrom grDevices rainbow
#' @importFrom stats dnorm
#' @export
myncurve <- function(mu, sigma, a) {

  curve(dnorm(x, mean = mu, sd = sigma),
        xlim = c(mu - 3*sigma, mu + 3*sigma),
        ylab = "Density",
        main = paste("Normal Curve: mu =", mu, ", sigma =", sigma))

  xvals <- seq(mu - 3*sigma, a, length = 1000)
  yvals <- dnorm(xvals, mu, sigma)

  polygon(c(mu - 3*sigma, xvals, a),
          c(0, yvals, 0),
          col = "lightblue")

  prob <- pnorm(a, mu, sigma)

  return(list(
    mu = mu,
    sigma = sigma,
    a = a,
    probability = prob
  ))
}
