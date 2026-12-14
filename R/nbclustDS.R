#'
#' @title Determines optimal number of clusters for dataset
#' @description This function is similar to the R function 'NBClust' from the NBClust package
#' @details The function uses partitioning methods to find optimal numbers of clusters for a given dataset.
#' @param df.name is a string character of the data set and can be either a matrix or data frame
#' @param diss is a string character with the name of a dissimilarity structure (type 'dist') on the server-side, or NULL if the dissimilarity is to be calculated with the \code{distance} method
#' @param distance specifies the method for the distance matrix calculation and can be either 'euclidean', 'maximum', 'manhattan', 'canberra', 'binary' or 'minkowski'
#' @param min.nc specifies the minimum number of clusters
#' @param max.nc specifies the maximum number of clusters
#' @param method describes the clustering method and can be either "ward.D2", "single", "complete", "average", "mcquitty", "median", "centroid", "kmeans" or "ward.D"
#' @param index describes the clustering index and can be either "kl", "ch", "hartigan", "ccc", "scott", "marriot", "trcovw", "tracew", "friedman", "rubin", "cindex", "db", "silhouette", "duda", "pseudot2", "beale", "ratkowsky", "ball", "ptbiserial", "gap", "frey", "mcclain", "gamma", "gplus", "tau", "dunn", "hubert", "sdindex", "dindex", "sdbw", "all" or "alllong"         
#' @param alphaBeale value for "beale" clustering index
#' @param seed is an integer number for random start point
#' @return the result of \code{NbClust} without the best partition: a list with the values of the indices
#' (\code{All.index}), their critical values where the indices have them (\code{All.CriticalValues}) and the
#' number of clusters each index proposes (\code{Best.nc}). The best partition (\code{Best.partition}) is the
#' cluster number of every individual and never leaves the server.
#' @author Florian Schwarz for the German Institute of Human Nutrition
#' @importFrom NbClust NbClust
#' @export
#' 


nbclustDS <- function(df.name, diss, distance, min.nc, max.nc, method, index, alphaBeale, seed){
  
  
  df.name <- internal_loadServersideObject(df.name, permitted.classes = c("data.frame", "matrix"))

  # the dissimilarity structure is given by its name, like the data set
  if(!is.null(diss)){
    diss <- internal_loadServersideObject(diss, permitted.classes = c("dist"))
  }
  
  
  # The indices for the number of clusters
  set.seed(seed)
  result <- NbClust::NbClust(data = df.name, diss = diss, distance = distance, min.nc = min.nc, max.nc = max.nc, method = method, index = index, alphaBeale = alphaBeale)

  # The best partition is the cluster number of every individual: it stays on the server
  output <- result[names(result) != "Best.partition"]

  return(output)


}

# AGGREGATE function
# nbclustDS

