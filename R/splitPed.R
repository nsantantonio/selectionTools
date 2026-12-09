#' splitPed function
#'
#' function to (do something)
#'
#' @param ped [value]
#' @return [value]
#' @details [fill in details here]
#' @examples # none
#' @export
splitPed <- function(ped) {
	if(grepl("\\/3\\/", ped)) {
		splitPed <- trimws(strsplit(ped, "\\/3\\/")[[1]])
	} else if(grepl("\\/\\/", ped)) {
		splitPed <- trimws(strsplit(ped, "\\/\\/")[[1]])
	} else {
		splitPed <- trimws(strsplit(ped, "\\/")[[1]])
		if(length(splitPed) > 2) {
			warning("malformed pedigree")
			message(splitPed)
		}
	}
	return(splitPed)
}
