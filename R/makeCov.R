#' makeCov function
#'
#' function to (do something)
#'
#' @param vc [value]
#' @param diagErr [value]. Default is FALSE
#' @param corr [value]. Default is FALSE
#' @return [value]
#' @details [fill in details here]
#' @examples # none
#' @export
makeCov <- function(vc, diagErr = FALSE, corr = FALSE){

	makeMat <- function(sigma) {
		termNames <- sapply(strsplit(gsub(".*_", "", rownames(sigma)), ":"), unique)
		if(any(grepl(":", gsub(".*_", "", rownames(sigma))))){
			termNames <- unlist(termNames[sapply(termNames, length) == 1])
			n <- sqrt(2 * nrow(sigma) + 0.25) - 0.5
			S <- matrix(NA, n,n)
			S[upper.tri(S, diag = TRUE)] <- sigma$component
			# S[lower.tri(S, diag = TRUE)] <- rev(sigma$component)
			S[lower.tri(S)] <- t(S)[lower.tri(S)]
		} else {
			S <- diag(sigma$component)
		}
		rownames(S) <- colnames(S) <- termNames
		return(S)
	}
	
	residRow <- grep("!R$", rownames(vc))[1]
	Gvc <- vc[1:{residRow-1}, ]
	G <- makeMat(Gvc)
	
	if(diagErr) {
		Rvc <- vc[{residRow}:nrow(vc),]
		R <- diag(Rvc$component)
	} else {
		Rvc <- vc[{residRow + 1}:nrow(vc),]
		R <- makeMat(Rvc)
	}
	if(corr) {
		G <- cov2cor(G)
		R <- cov2cor(R)
	}
	return(list(G = G, R = R))
}
