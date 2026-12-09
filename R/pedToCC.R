#' pedToCC function
#'
#' function to (do something)
#'
#' @param threeColPed [value]
#' @param founderF [value]. Default is NULL
#' @param inbred [value]. Default is TRUE
#' @return [value]
#' @details [fill in details here]
#' @examples # none
#' @export
pedToCC <- function(threeColPed, founderF = NULL, inbred = TRUE){
  # threeColPed <- pedToA; founderF <- NULL; inbred = TRUE
 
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

  pedToNum <- function(threeCol){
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
    names(sireNo) <- NULL
    names(damNo) <- NULL
    num <- cbind(indNo, sireNo, damNo)
    rownames(num) <- threeCol[,1]
    return(num)
  }
    makeThreeColPedFromPurdy <- function(purdy){
        splitPurdy <- lapply(purdy[grep("/", purdy)], splitPed)
        threeColPurdy <- data.frame(cbind(purdy, do.call(rbind, splitPurdy)))
        names(threeColPurdy) <- c("Line", "Female", "Male")
        return(threeColPurdy)
    }

  cleanRepeat <- function(threeColPed){
    # this is because some foundrs have pedigrees somewhere
    dupPed <- threeColPed[threeColPed$Line %in% threeColPed$Line[duplicated(threeColPed$Line)],]
    for(i in dupPed$Line){
        # will use first unique pedigree. no warning is shown for this behavior
        threeColPed[threeColPed$Line == i, "Female"] <- unique(dupPed[{dupPed$Line == i & !dupPed$Female %in% "" & !dupPed$Male %in% ""}, "Female"])[1]
        threeColPed[threeColPed$Line == i, "Male"] <- unique(dupPed[{dupPed$Line == i & !dupPed$Female %in% "" & !dupPed$Male %in% ""}, "Male"])[1]   
    }     
    threeColPed <- unique(threeColPed) 
    threeColPed <- rbind(threeColPed[{threeColPed$Female %in% "" & threeColPed$Male %in% ""},], 
                    threeColPed[!{threeColPed$Female %in% "" & threeColPed$Male %in% ""},])
    return(threeColPed)
	}

  if(any(duplicated(threeColPed[[1]]))) threeColPed <- cleanRepeat(threeColPed)

  threeColPed <- sortPedigree(threeColPed)

  if(inbred) fii <- 1 else fii <- 0.5
  if(is.null(founderF)){
      whichFounder <- which(is.na(threeColPed[, 2]) & is.na(threeColPed[, 3]))
      if (!all(whichFounder %in% 1:max(whichFounder))) stop("founders must be at begining of the three col pedigree!")
      founderF <- rep(fii, length(whichFounder))
  }

  ped <- pedToNum(unique(threeColPed))
  nFounder <- length(founderF)
  n <- nrow(ped)
  cc <- matrix(0, n, n)
  rownames(cc) <- rownames(ped)
  colnames(cc) <- rownames(ped)
  diag(cc)[1:nFounder] <- 0.5 * (1 + founderF)
  fii 

  for(i in {nFounder+1}:n){
    # i = 4
    cc[i,1:{i-1}] <-  colMeans(cc[ped[i,2:3],1:{i-1}])
    cc[1:{i-1}, i] <- cc[i,1:{i-1}]
    FD <- cc[ped[i,2], ped[i,3]]
    cc[i,i] <- fii * (1 + FD)
  }
  return(cc)
}
