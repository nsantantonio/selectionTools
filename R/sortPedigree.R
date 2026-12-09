#' sortPedigree function
#'
#' function to (do something)
#'
#' @param ped [value]
#' @return [value]
#' @details [fill in details here]
#' @examples # none
#' @export
sortPedigree <- function(ped) {
  # 1. Clean data: Treat empty strings as NAs
  ped[ped == ""] <- NA
  
  # 2. Identify implicit founders (parents not listed in the Line column)
  all_parents <- unique(c(ped$Female, ped$Male))
  all_parents <- all_parents[!is.na(all_parents)] # Remove NAs from the search list
  
  missing_founders <- all_parents[!(all_parents %in% ped$Line)]
  
  # 3. Add them to the pedigree matrix
  if (length(missing_founders) > 0) {
    founder_rows <- data.frame(
      Line   = missing_founders,
      Female = NA,
      Male   = NA,
      stringsAsFactors = FALSE
    )
    # Bind the new founders to the original pedigree
    ped <- rbind(founder_rows, ped)
  }
  
  # 4. Proceed with the topological sort
  sorted_lines <- c()
  remaining_ped <- ped
  
  while(nrow(remaining_ped) > 0) {
    # Check if parents are either unknown (NA) OR already sorted
    female_ready <- is.na(remaining_ped$Female) | (remaining_ped$Female %in% sorted_lines)
    male_ready   <- is.na(remaining_ped$Male)   | (remaining_ped$Male %in% sorted_lines)
    
    # Identify who is ready in this pass
    ready_individuals <- remaining_ped$Line[female_ready & male_ready]
    
    # Safety check for pedigree loops
    if(length(ready_individuals) == 0) {
      stop("Pedigree contains a circular loop! Sorting cannot finish.")
    }
    
    # Add them to our sorted list and remove from the remaining pile
    sorted_lines <- c(sorted_lines, ready_individuals)
    remaining_ped <- remaining_ped[!(remaining_ped$Line %in% ready_individuals), , drop = FALSE]
  }
  
  # 5. Reorder the complete pedigree based on our new sorted list
  sorted_ped <- ped[match(sorted_lines, ped$Line), ]
  rownames(sorted_ped) <- NULL # Clean up row names
  
  return(sorted_ped)
}
