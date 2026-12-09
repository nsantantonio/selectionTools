#' getFirstPedLimit function
#'
#' function to (do something)
#'
#' @param line [value]
#' @param ped [value]
#' @param n [value]
#' @param limit [value]
#' @param keep [value]
#' @return [value]
#' @details [fill in details here]
#' @examples # none
#' @export
getFirstPedLimit <- function(line, ped, n, limit, keep){
	# line = southCandidatesJM$Line; ped = southCandidatesJM$Pedigree; n = nJM; limit = 2; keep = keepNorth
	# line <- paste0("line", 1:200); keep = c("line33", "line106")
	# ped <- sample(LETTERS, 200, prob = 1/(2:27), replace = TRUE); limit = 5; n = 50
	uniqPed <- unique(ped)
	keepLine <- which(line %in% keep)
	isTooMany <- list()
	for(i in uniqPed){
		isPedi <- which(ped == i)
		if(any(isPedi %in% keepLine)){
			limiti <- limit - sum(isPedi %in% keepLine)
		} else {
			limiti <- limit
		}
		isPediNoKeep <- isPedi[!isPedi %in% keepLine]
		if(length(isPediNoKeep) > limiti) {
			isTooMany[[i]] <- isPediNoKeep[{limiti+1}:length(isPediNoKeep)]
		}
	}
	names(isTooMany) <- NULL
	tooMany <- sort(unlist(isTooMany))
	sel <- {1:length(ped)}[-tooMany]
	# worseThanCutoff <- keepLine > sel[n] # cuttoff has to come first.
	# tooFar <- sum(worseThanCutoff)
	# n <- n - tooFar
	# sel <- c(sel[1:n], keepLine[worseThanCutoff])
	n <- n - length(keepLine)
	sel <- sort(c(sel[!sel %in% keepLine][1:n], keepLine))

	# line[sel]
	return(sel)
}
