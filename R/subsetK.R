#' subsetK function
#'
#' function to (do something)
#'
#' @param K [value]
#' @param Line [value]
#' @return [value]
#' @details [fill in details here]
#' @examples # none
#' @export
subsetK <- function(K, Line){
	K[rownames(K) %in% Line, colnames(K) %in% Line]
}
