#' My Bin
#'
#' @param iter number of iterations
#' @param n number of trials
#' @param p probabiltiy
#' @param show_table shows table or not
#'
#' @returns barplot
#' @export
#'
#' @examples
#' \dontrun(mybin)
#'
mybin=function(iter=100,n=10,p=0.5, show_table=FALSE){
  # make a matrix to hold the samples
  sam.mat=matrix(NA,nr=n,nc=iter, byrow=TRUE)
  succ=c()
  for(i in 1:iter){
    sam.mat[,i]=sample(c(1,0),n,replace=TRUE, prob=c(p,1-p))
    succ[i]=sum(sam.mat[,i])
  }
  succ.tab=table(factor(succ,levels=0:n))
  barplot(succ.tab/(iter), col=rainbow(n+1),
          main="Binomial Simulation",
          xlab="Number of successes")
  # move parameter text further below the axis
  mtext(paste("iter =", iter, ", n =", n, ", p =", p),
        side=1, line=5, cex=0.8)   # increase 'line' to move down
  if(show_table){
    return(succ.tab/iter)
  }
}
