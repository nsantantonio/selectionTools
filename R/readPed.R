#' readPed function
#'
#' function to (do something)
#'
#' @param fileName [value]
#' @param sep field separator. Default is \code{"\\t"} (tab)
#' @param makeParentRecords [value]. Default is TRUE
#' @param rmws [value]. Default is TRUE
#' @param orderFounders [value]. Default is TRUE
#' @param checkOrder [value]. Default is TRUE
#' @param uniqPed [value]. Default is TRUE
#' @return [value]
#' @details [fill in details here]
#' @examples # none
#' @export
readPed <- function(fileName, sep = "\t", makeParentRecords = TRUE, rmws = TRUE, orderFounders = TRUE, checkOrder = TRUE, uniqPed = TRUE) {
	getMissPars <- function(par, line){
		parNM <- par[par != ""]
		pedL <- t(sapply(unique(parNM[!parNM %in% line]), function(x) c(x, "", "")))
		rownames(pedL) <- NULL
		pedL
	} 
	ped <- readLines(fileName)
	if(rmws) ped <- gsub(" ", "", ped)
	if(uniqPed) ped <- unique(ped)
	pedLines <- lapply(lapply(ped, strsplit, split = sep), "[[", 1)
	len <- sapply(pedLines, length)
	isAlias <- len > 3
	aliases <- pedLines[isAlias]
	pedLines[len < 3] <- lapply(pedLines[len < 3], function(x) c(x, ""))
	pedMat <- do.call(rbind, pedLines[!isAlias])
	if(makeParentRecords){
		p1s <- getMissPars(par = pedMat[,2], line = pedMat[,1])
		pedMat <- rbind(pedMat, p1s)

		p2s <- getMissPars(par = pedMat[,3], line = pedMat[,1])
		pedMat <- rbind(pedMat, p2s)
	}
	if(orderFounders){
		isFounder1 <- pedMat[, 2] == ""
		isFounder2 <- pedMat[, 3] == ""
		isTC <- grepl("\\/\\/", pedMat[, 1])
		isSC  <- grepl("\\/", pedMat[, 1]) & !isTC

		# isTC1 <- grepl("\\/\\/", pedMat[, 2])
		# isTC2 <- grepl("\\/\\/", pedMat[, 3])
		# isSC1  <- grepl("\\/", pedMat[, 2]) & !isTC1
		# isSC2 <- grepl("\\/", pedMat[, 3]) & !isTC2

		# pedMat <- rbind(pedMat[isFounder1 & isFounder2,],
		# 				pedMat[isFounder1 & !isFounder2,],
		# 				pedMat[!isFounder1 & isFounder2,],
		# 				pedMat[!isFounder1 & !isFounder2,])
		pedMat <- rbind(pedMat[isFounder1 & isFounder2,],
						pedMat[isFounder1 & !isFounder2 & !isTC & !isSC,],
						pedMat[!isFounder1 & isFounder2 & !isTC & !isSC,],
						pedMat[isFounder1 & !isFounder2 & isSC,],
						pedMat[!isFounder1 & isFounder2 & isSC,],
						pedMat[!isFounder1 & !isFounder2 & isSC,],
						pedMat[!isFounder1 & !isFounder2 & isTC,],
						pedMat[isFounder1 & !isFounder2,],
						pedMat[!isFounder1 & isFounder2,],
						pedMat[!isFounder1 & !isFounder2 & !isSC & !isTC,])
		tail(pedMat)
	}
	if(checkOrder){
		report <- TRUE
		allInd <- unique(c(pedMat))
		allInd <- allInd[allInd != ""]
		for(i in allInd){
			whichi <- which(pedMat == i, arr.ind = TRUE)
			whichInd <- whichi[whichi[,"col"] == 1, "row"]
			if(any(whichi[whichi[, "col"] > 1, "row"] < whichInd)){
				if(report) {
					message("The following parents were out of order:")
					report <- FALSE
				}
				print(i)
				firstLine <- min(whichi[,"row"])
				pedtail <- firstLine:nrow(pedMat)
				pedtail <- pedtail[pedtail != whichInd]
				pedMat <- rbind(pedMat[1:{firstLine - 1},], pedMat[whichInd,], pedMat[pedtail, ])
			}	
		}
		# message("out of order!")
	}
	return(pedMat)
}
