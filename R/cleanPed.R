#' cleanPed function
#'
#' function to (do something)
#'
#' @param ped [value]
#' @return [value]
#' @details [fill in details here]
#' @examples # none
#' @export
cleanPed <- function(ped){

	gsub("\\s*\\(.*?\\)|\\s*\\[.*?\\]|\\s*\\{.*?\\}", "", ped)
	gsub("")
}
