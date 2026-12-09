#' calcGenomicRelationshipMatrix function
#'
#' function to (do something)
#'
#' @param locusMat [value]
#' @return [value]
#' @details [fill in details here]
#' @examples # none
#' @export
calcGenomicRelationshipMatrix <- function(locusMat){
  freq <- colMeans(locusMat) / 2
  locusMat <- scale(locusMat, center=T, scale=F)
  return(tcrossprod(locusMat) / sum(2*freq*(1-freq)))
}
