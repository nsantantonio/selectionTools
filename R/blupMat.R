#' blupMat function
#'
#' function to (do something)
#'
#' @param eff [value]
#' @return [value]
#' @details [fill in details here]
#' @examples # none
#' @export
blupMat <- function(eff){
	effNames <- strsplit(rownames(eff), ":")
	levs <- list()
	for(i in 1:length(effNames[[1]])){
		levs[[i]] <- unique(gsub("^.*?_", "", sapply(effNames, "[[", i)))
	}
	nF <- sapply(levs, length)
	if(length(nF) == 1) nF <- c(1, nF)
	# array(eff, dim = nF, dimnames = levs)
	matrix(eff, nrow = nF[2], ncol = nF[1], dimnames = rev(levs))
}
