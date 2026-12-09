#' bdiag function
#'
#' function to (do something)
#'
#' @param  ... [value]
#' @return [value]
#' @details [fill in details here]
#' @examples # none
#' @export
bdiag <- function(...){
	l <- list(...)
	X <- l[[1]]
	if(length(l) > 1){
		for(i in 2:length(l)){
			X2 <- l[[i]]
			U <- cbind(X, matrix(0, nrow(X), ncol(X2)))
			L <- cbind(matrix(0, nrow(X2), ncol(X)), X2)
			cn <- c(colnames(X), colnames(X2))
			rn <- c(rownames(X), rownames(X2))
			X <- rbind(U, L)
			rownames(X) <- rn
			colnames(X) <- cn
		}
	}
	return(X)
}
