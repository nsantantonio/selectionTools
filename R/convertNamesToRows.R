#' convertNamesToRows function
#'
#' function to (do something)
#'
#' @param nameMat [value]
#' @param unknown [value]. Default is ""
#' @param sortped [value]. Default is FALSE
#' @return [value]
#' @details [fill in details here]
#' @examples # none
#' @export
convertNamesToRows <- function(nameMat, unknown = "", sortped = FALSE){
  nameMat[nameMat == unknown] <- "0"
  nameToRow <- 1:nrow(nameMat)
  names(nameToRow) <- nameMat[,1]
  parVecToRow <- function(parVec){
    rowID <- integer(length(parVec))
    rowID[parVec != "0"] <- nameToRow[parVec[parVec != "0"]]
    return(rowID)
  }
  parNum <- cbind(nameToRow, parVecToRow(nameMat[,2]), parVecToRow(nameMat[,3]))
  if(sortped) parNum <- parNum[order(parNum[, 2], parNum[, 3], parNum[, 1]),]
  return(parNum)
}
