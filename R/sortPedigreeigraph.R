#' sortPedigreeigraph function
#'
#' function to (do something)
#'
#' @param ped [value]
#' @return [value]
#' @details [fill in details here]
#' @examples # none
#' @export
sortPedigreeigraph <- function(ped) {
  ped[ped == ""] <- NA
  
  # 1. Create a list of directed edges from parents to offspring
  edges_female <- data.frame(from = ped$Female, to = ped$Line)
  edges_male   <- data.frame(from = ped$Male,   to = ped$Line)
  
  # Combine and filter out NAs (founders don't have incoming edges)
  all_edges <- rbind(edges_female, edges_male)
  all_edges <- all_edges[!is.na(all_edges$from) & !is.na(all_edges$to), ]
  
  # 2. Create the graph. We pass all unique lines as vertices so founders aren't dropped
  g <- graph_from_data_frame(
    d = all_edges, 
    vertices = data.frame(name = unique(ped$Line)), 
    directed = TRUE
  )
  
  # 3. Perform a topological sort
  sorted_nodes <- names(topo_sort(g, mode = "out"))
  
  # 4. Reorder the original pedigree
  sorted_ped <- ped[match(sorted_nodes, ped$Line), ]
  rownames(sorted_ped) <- NULL
  
  return(sorted_ped)
}
