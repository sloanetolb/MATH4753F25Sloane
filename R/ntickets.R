#' Overbooking problem
#'
#' @param N Number of seats on the flight
#' @param gamma Target probability of overbooking
#' @param p Probability that a passenger shows up
#'
#' @returns A named list with elements
#' @export
ntickets <- function(N, gamma, p) {
  if(!is.numeric(N) || !is.numeric(p) || !is.numeric(gamma)) stop("N, p and gamma must be numeric")
  if(length(N)!=1 || length(p)!=1 || length(gamma)!=1) stop("N, p and gamma must be scalars")
  if(N <= 0) stop("N must be positive")
  if(p <= 0 || p >= 1) stop("p should be in (0,1)")
  if(gamma <= 0 || gamma >= 1) stop("gamma should be in (0,1)")

  n_vals <- seq(N, ceiling(N * 1.5))
  f_discrete <- 1 - gamma - pbinom(N, size = n_vals, prob = p)
  nd_index <- which.min(abs(f_discrete))
  nd <- n_vals[nd_index]

  f_continuous <- function(n) {
    mu <- n * p
    sigma <- sqrt(n * p * (1 - p))
    1 - gamma - pnorm(N + 0.5, mean = mu, sd = sigma)
  }

  lower <- N
  upper <- max(ceiling(N * 1.5), lower + 50)
  max_upper <- N * 10
  safe_eval <- function(fun, x) { tryCatch(fun(x), error = function(e) NA_real_) }
  while(!is.na(safe_eval(f_continuous, lower)) && !is.na(safe_eval(f_continuous, upper)) &&
        sign(f_continuous(lower)) == sign(f_continuous(upper)) && upper < max_upper) {
    upper <- upper + 50
  }

  nc <- NA_real_
  try({
    if(!is.na(f_continuous(lower)) && !is.na(f_continuous(upper)) && sign(f_continuous(lower)) != sign(f_continuous(upper))) {
      nc <- uniroot(f_continuous, interval = c(lower, upper))$root
    } else {
      n_seq <- seq(N, upper, length.out = 2000)
      vals <- abs(sapply(n_seq, f_continuous))
      nc <- n_seq[which.min(vals)]
    }
  }, silent = TRUE)

  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar), add = TRUE)
  par(mfrow = c(1,2), mar = c(4.5,4.5,3,1))

  plot(n_vals, f_discrete, type = "l", lwd = 2, col = "blue",
       main = "Objective Function (Discrete)", xlab = "Number of Tickets (n)",
       ylab = "Objective Function Value")
  abline(h = 0, col = "red", lty = 2)
  points(nd, f_discrete[nd_index], pch = 19, col = "blue", cex = 1.3)
  text(nd, f_discrete[nd_index], labels = paste0("nd = ", nd), pos = 4)

  n_seq <- seq(N, max(n_vals, ceiling(ifelse(is.na(nc), N*1.5, nc))+50), length.out = 400)
  f_vals <- sapply(n_seq, f_continuous)
  plot(n_seq, f_vals, type = "l", lwd = 2, col = "darkgreen",
       main = "Objective Function (Normal Approx.)", xlab = "Number of Tickets (n)",
       ylab = "Objective Function Value")
  abline(h = 0, col = "red", lty = 2)
  if(!is.na(nc)) {
    points(nc, f_continuous(nc), pch = 19, col = "darkgreen", cex = 1.3)
    text(nc, f_continuous(nc), labels = paste0("nc = ", round(nc,1)), pos = 4)
  }
  par(mfrow = c(1,1))

  res <- list(nd = nd, nc = nc, N = N, p = p, gamma = gamma)
  print(res)
  invisible(res)
}
