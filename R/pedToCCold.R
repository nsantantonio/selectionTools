#' pedToCCold function
#'
#' function to (do something)
#'
#' @param threeColPed [value]
#' @param ffounder [value]. Default is NULL
#' @param inbred [value]. Default is TRUE
#' @return [value]
#' @details [fill in details here]
#' @examples # none
#' @export
pedToCCold <- function(threeColPed, ffounder = NULL, inbred = TRUE){
  pedToNum <- function(threeCol){
    # threeCol <- threeColPed
    getWhichInd <- function(x) {
      z <- which(x == threeCol[,1])
      if(!length(z)){
      z <- 0
      } 
      return(z)
    }
    indNo <- 1:nrow(threeCol)
    sireNo <- sapply(threeCol[,2], getWhichInd)
    damNo <- sapply(threeCol[,3], getWhichInd)
    threeCol[sireNo[[1]],]
    names(sireNo) <- NULL
    names(damNo) <- NULL
    num <- cbind(indNo, sireNo, damNo)
    rownames(num) <- threeCol[,1]
    return(num)
  }
  # if(is.data.frame(threeColPed)) threeColPed <- as.matrix(threeColPed)
  # x <- pedToNum(threeColPed)
  if(any(duplicated(threeColPed[[1]]))) threeColPed <- cleanRepeat(threeColPed)
  threeColPed <- sortPedigree(threeColPed)
  threeColPed <- pedToNum(threeColPed)
  n <- nrow(threeColPed)
  cc <- matrix(0, n, n, dimnames = list(rownames(threeColPed), rownames(threeColPed)))
  if(!is.null(ffounder)){
    diag(cc)[1:length(ffounder)] <- ffounder
  } else {
    if(inbred) fiifounder <- 1 else fiifounder <- 0.5
    cc[1, 1] <- fiifounder
  }
  for (i in 2:n){
    s <- threeColPed[i, 2]
    d <- threeColPed[i, 3]
    il1 <- i - 1
    if(s){
      srow <- cc[s, 1:il1]
    } else {
      srow <- rep(0, il1)
    }
    if(d) {
      drow <- cc[d, 1:il1]
    } else {
      drow <- rep(0, il1)
    }
    fij <- (srow + drow) / 2
    if(i > length(ffounder)){
      if(inbred) fii <- 1 else fii <- 0.5
    } else {
      fii <- cc[i,i]
    }
    if(s > 0 & d > 0 & !inbred){
      fii <- fii + cc[s,d] / 2
    }
    cc[1:il1, i] <- fij
    cc[i, 1:il1] <- fij
    cc[i,i] <- fii
  }
  return(cc)
}
