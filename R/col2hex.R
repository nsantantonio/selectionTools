#' col2hex function
#'
#' function to (do something)
#'
#' @param col [value]
#' @return [value]
#' @details [fill in details here]
#' @examples # none
#' @export
col2hex <- function(col){
	rgbval <- col2rgb(col)
	return(rgb(rgbval[1,], rgbval[2,], rgbval[3,], maxColorVal = 255))
}
