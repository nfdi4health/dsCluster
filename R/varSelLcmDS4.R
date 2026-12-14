#'
#' @title Renumbers the clusters of one study to the common numbering
#' @description Fourth step of \code{ds.varSelLcm} with several studies: replaces the study's own cluster numbers by the numbers the client-side function matched across the studies.
#' @details With several studies, \code{ds.varSelLcm} runs four steps: \code{varSelLcmDS1} clusters each study on its own and returns a summary per cluster; \code{varSelLcmDS2} clusters each study again, together with data simulated from the other studies' summaries, so that the studies find comparable clusters; \code{varSelLcmDS3} returns the summary of these final clusters; and \code{varSelLcmDS4} renumbers the clusters to the numbering the client-side function matched across the studies. The function reads the server-side object \code{cluster_pre} that \code{varSelLcmDS2} created. The result is assigned to the server-side under the name given as \code{newobj} in \code{ds.varSelLcm}.
#' @param num.clust the number of clusters
#' @param final_match_char the study's cluster numbers and the common cluster numbers they are matched to, as one comma-separated character string
#' @param final_colnames_char the column names of that matching table, as one comma-separated character string
#' @return a vector with the common cluster number of each observation.
#' @author Florian Schwarz for the German Institute of Human Nutrition
#' @export
#'

varSelLcmDS4 <- function(num.clust, final_match_char, final_colnames_char = c("results_values", "Matching")){
  
  
  
  final_match_char_vect <- as.numeric(unlist(strsplit(final_match_char, split = ",")))
  final_colnames <- unlist(strsplit(final_colnames_char, split = ","))
  
  final_match <- as.data.frame(matrix(data = final_match_char_vect, nrow = num.clust))
  colnames(final_match) <- final_colnames
  
  cluster_pre <- internal_loadServersideObject("cluster_pre")[[1]]
  
  
  cluster_post <- c()
  for (r in 1:length(cluster_pre)){
    
    cluster_post[r] <- final_match$Matching[which(final_match$results_values == cluster_pre[r])]
    
  }
  
  
  #extra_obj <- data.frame(df, cluster_pre, cluster_post)
  
  return(cluster_post)
  
}

