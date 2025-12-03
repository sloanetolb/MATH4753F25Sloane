#' Display curve and calculate area
#'
#' @param mu mean
#' @param sigma standard deviation
#' @param a top of distribution
#'
#' @returns graph
#' @export
#'
#' @examples
#' \dontrun{myncurve(5, 5, 5)}
#'
myncurve = function(mu, sigma, a){
  curve(dnorm(x, mean=mu, sd=sigma), xlim = c(mu-3*sigma, mu + 3*sigma))
  xcurve = seq(mu-3*sigma, a, length=1000)
  ycurve = dnorm(xcurve, mean=mu, sd=sigma)
  polygon(c(mu-3*sigma, xcurve, a), c(0, ycurve, 0), col="lightblue")
  prob = pnorm(a, mean=mu, sd=sigma)
  prob = round(prob, 4)
  text(x=mu, y=dnorm(mu, mean=mu, sd=sigma)/2,
       paste("P(X <= ", a, ") = ", prob, sep=""))
  list(mu = mu, sigma = sigma, prob = prob)
}
