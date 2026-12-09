#' T3ize function
#'
#' function to (do something)
#'
#' @param x [value]
#' @return [value]
#' @details [fill in details here]
#' @examples # none
#' @export
T3ize <- function(x){
	rmSpace <- function(xx){
		len <- length(xx)
		if(length(xx) == 1) return(xx)		
		lpos <- nchar(xx[1])
		l <- substr(xx[1], lpos, lpos)
		s <- substr(xx[2], 1, 1)
		bothNum <- grepl("[0-9]", l) & grepl("[0-9]", s)
		bothChar <- grepl("[A-z]", l) & grepl("[A-z]", s)
		if(bothNum | bothChar) adapter <- "_" else adapter <- ""
		xx12 <- paste(xx[1], xx[2], sep = adapter)
		if(len > 2) xx <- c(xx12, xx[3:len]) else xx <- xx12
		rmSpace(xx)
	}
	x <- toupper(x)
	x <- gsub("\"|\'|\`|,", "_", x)
	x <- gsub("__", "_", x)
	x <- trimws(x)
	xsplit <- strsplit(x, split = " ")
	xsplit <- lapply(xsplit, function(xx) xx[xx != ""])
	sapply(xsplit, rmSpace)
}
