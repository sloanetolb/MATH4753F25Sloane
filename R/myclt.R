#' Central Limit Theorem that gives histogram
#'
#' @param n sample size
#' @param iter iterations
#'
#' @returns a histogram
#' @export
#'
#' @examples
#' \dontrun{myclt(20,20)}
#'
myclt=function(n,iter){
  y=runif(n*iter,0,5) # A
  data=matrix(y,nr=n,nc=iter,byrow=TRUE) #B
  sm=apply(data,2,sum) #C
  hist(sm)
  sm
}
