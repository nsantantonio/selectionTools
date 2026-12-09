#' cleanBarleyNames function
#'
#' function to (do something)
#'
#' @param lineNames [value]
#' @param rmSuffix [value]. Default is FALSE
#' @param presoak [value]. Default is FALSE
#' @param rmParen [value]. Default is FALSE
#' @return [value]
#' @details [fill in details here]
#' @examples # none
#' @export
cleanBarleyNames <- function(lineNames, rmSuffix = FALSE, presoak = FALSE, rmParen = FALSE){
	# lineNames <- c(barley21$Line, barley22$Line)
	suffix <- c("LX", "NA", "LA", "SA", "2R", "6R", "WS", "Dec.", "DEC")
	
	lineNames <- gsub(paste(paste0("\\s*\\((", suffix, ")\\)\\s*$"), collapse = "|"), paste0(" ", paste0("\\", 1:length(suffix), collapse = "")), lineNames)
	if(rmSuffix){
		lineNames <- gsub(paste0("\\s*_*", paste0(suffix, "$"), collapse = "|"), "", lineNames)
	} else {
		lineNames <- gsub(paste0("\\s*", paste0("(", suffix, ")$"), collapse = "|"), paste0("_", paste0("\\", 1:length(suffix), collapse = "")), lineNames)
	}
	if(presoak & rmSuffix) lineNames <- cleanBarleyNames(lineNames, presoak = FALSE)
	lineNames <- gsub("_{2,}", "_", lineNames)
	if(rmParen) lineNames <- gsub("\\(.*\\)$", "", lineNames)
	lineNames
}
