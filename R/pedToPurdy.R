#' pedToPurdy function
#'
#' function to (do something)
#'
#' @param ped [value]
#' @param addSpace [value]. Default is TRUE
#' @return [value]
#' @details [fill in details here]
#' @examples # none
#' @export
pedToPurdy <- function(ped, addSpace = TRUE){
# ped = incPed
	if(addSpace) space <- " " else space <- ""
	join <- NULL
	for(i in 1:nrow(ped)){
		if(grepl("\\/", ped[i,2]) | grepl("\\/", ped[i,3])){
			join[i] <- paste0(space, "//", space)
		} else {
			join[i] <- paste0(space, "/", space)
		}
	}
	purdy <- paste0(ped[,2], join, ped[,3])
	purdy[purdy == " / "] <- ""
	purdy <- gsub("(\\S)\\/(\\S)", "\\1 / \\2", purdy)
	return(purdy)
}
