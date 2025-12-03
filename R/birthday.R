#' Probability two or more people have same birthday in random sample
#'
#' @param x an integer of the size of the random sample
#'
#' @returns probability that two or more people in the random sample have the same birthday
#' @export
#'
#' @examples
#' \dontrun{birthday(25)}
#'
birthday <- function(x){
  1 - exp(lchoose(365,x) + lfactorial(x) - x*log(365))
}
