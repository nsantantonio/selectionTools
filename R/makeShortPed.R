#' makeShortPed function
#'
#' function to (do something)
#'
#' @param tr [value]
#' @return [value]
#' @details [fill in details here]
#' @examples # none
#' @export
makeShortPed <- function(tr) {

	if(class(tr) == "trialDesign"){
		linePed <- data.frame(Line = tr@Line, Pedigree = tr@Pedigree)
	} else if(is.data.frame(tr)){
		linePed <- tr[c("Line", "Pedigree")]
	}

	write.table(linePed, paste0("tempPed.txt"), sep = ",", row.names = FALSE, col.names = FALSE, quote = FALSE)
	system(paste0("python3 ~/Dropbox/pedigreeParser/parsePed.py -f tempPed.txt -o tempPed -p -r ',\\s*F[0-9]{1,2}' \\\" -t ','"))

	# ped <- read.table("SRWIncLinePed.ped")
	ped <- readPed(paste0("tempPed.ped"), sep = ",", makeParentRecords = FALSE, rmws = FALSE, orderFounders = FALSE, checkOrder = FALSE, uniqPed = FALSE)
	system(paste0("rm tempPed.*"))
	# wow this was a real pain in the ass!!!!
	pedNotInInc <- ped[!ped[,1] %in% SRWIncreases$Line,]
	pedInInc <- ped[ped[,1] %in% SRWIncreases$Line,]
	dim(SRWIncreases)
	dim(pedNotInInc)
	dim(pedInInc)
	# all(pedInInc[,1] == SRWIncreases$Line)
	pedL <- list()
	i <- 1
	while(i <= nrow(SRWIncreases)){
		# print(i)
		if(pedInInc[i,1] == SRWIncreases$Line[i]) {
			pedL[[i]] <- pedInInc[i,]
			i <- i + 1 
			# print(i)
		} else {
			# print(c(pedInInc[i,1], SRWIncreases$Line[i]))
			pedInInc <- pedInInc[-i,]
		}
	}

	incPed <- do.call(rbind, pedL)
	all(incPed[,1] == SRWIncreases$Line)

	SRWIncreases$shortPedigree <- pedToPurdy(incPed)
}
