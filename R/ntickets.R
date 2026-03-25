#' Compute optimal number of tickets to sell for an overbooked flight
#'
#' Calculates the number of tickets to sell using both the binomial
#' distribution and the normal approximation.
#'
#' @param N number of seats
#' @param gamma probability of true overbooking
#' @param p probability passenger shows
#'
#' @return named list with nd, nc, N, p, gamma
#'
#' @examples
#' ntickets(200, 0.02, 0.95)
#'
#' @importFrom graphics abline curve par plot
#' @importFrom stats pbinom pnorm uniroot
#' @export
ntickets <- function(N, gamma, p) {

  if (!is.numeric(N) || length(N) != 1 || N <= 0)
    stop("N must be positive")

  if (!is.numeric(gamma) || gamma <= 0 || gamma >= 1)
    stop("gamma must be between 0 and 1")

  if (!is.numeric(p) || p <= 0 || p >= 1)
    stop("p must be between 0 and 1")


  ## discrete objective
  f_disc <- function(n) {
    1 - gamma - pbinom(N, size = n, prob = p)
  }

  ## normal approximation objective
  f_cont <- function(n) {
    1 - gamma - pnorm(
      N + 0.5,
      mean = n * p,
      sd = sqrt(n * p * (1 - p))
    )
  }


  ## find upper bound
  upper <- N + 1
  step <- max(5, ceiling(0.05 * N))

  while (f_disc(upper) < 0) {
    upper <- upper + step
  }


  ## discrete solution
  nvals <- N:upper
  obj_disc <- sapply(nvals, f_disc)

  nd <- nvals[which.min(abs(obj_disc))]


  ## continuous solution
  upper2 <- upper

  while (f_cont(upper2) < 0) {
    upper2 <- upper2 + step
  }

  nc <- uniroot(
    f_cont,
    interval = c(N, upper2)
  )$root


  ## named list containing nd, nc, N, p and gamma
  out <- list(
    nd = nd,
    nc = nc,
    N = N,
    p = p,
    gamma = gamma
  )

  print(out)


  ## plots
  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar))

  par(mfrow = c(2,1))


  ## discrete plot
  plot(
    nvals,
    obj_disc,
    type = "b",
    pch = 16,
    xlab = "n",
    ylab = "Objective",
    main = paste(
      "Objective Vs n to find optimal tickets sold",
      "\n(",
      nd,
      ") gamma=",
      gamma,
      "N=",
      N,
      "discrete"
    )
  )


  abline(h = 0, col = "red", lwd = 2)
  abline(v = nd, col = "red", lwd = 2)



  ## continuous plot
  curve(
    f_cont,
    from = N,
    to = upper2,
    xlab = "n",
    ylab = "Objective",
    main = paste(
      "Objective Vs n to find optimal tickets sold",
      "\n(",
      sprintf("%.12f", nc),
      ") gamma=",
      gamma,
      "N=",
      N,
      "continuous"
    )
  )

  abline(h = 0, col = "blue", lwd = 2)
  abline(v = nc, col = "blue", lwd = 2)


  invisible(out)

}

# Duration: 1m 7s
#
# checking for future file timestamps ... NOTE
#   unable to verify current time
#
# checking R code for possible problems ... NOTE
#   mybin: warning in matrix(NA, nr = n, nc = iter, byrow = TRUE): partial
#     argument match of 'nr' to 'nrow'
#   mybin: warning in matrix(NA, nr = n, nc = iter, byrow = TRUE): partial
#     argument match of 'nc' to 'ncol'
#   myncurve: no visible binding for global variable 'x'
#   Undefined global functions or variables:
#     x
#
# 0 errors | 0 warnings | 2 notes
