################################################################################
##############Helper function that extracts relevant dissimilarity matrices#####
################################################################################

# Calculates the D0 and D1 dissimilarity matrices for a given vector of
# sf geometries and matrix of covariates. 

###############
####Inputs#####
###############

# geometry - A vector of geometries obtained from the sf library. 
# X - the matrix of covariate data
# cov.distance - The covaraite dissimilarity measure (see ?dist for all options)
# sp.distance - The spatial dissimilarity measure can be either centroid, neighbourhood or geodesic.
#                - centroid is the Euclidean distance between the centroids of each of the locations. 
#                - neighbour is the binary neighbourhood dissimilarity measure which indicates 
#                  whether or not two areas share a common border
#                - geodesic  is the geodesic distance i.e the minimum number of borders between two regions. 

#############
###Outputs###
#############

# D0 - covariate dissimilarity matrix
# D1 - Spatial dissimilarity matrix


##################
#####Function#####
##################

###Required packages###

library(igraph)
library(spdep)

get.dissimilarity.matrices <- function(geometry, X, cov.distance, sp.distance){
  X <- as.matrix(X) #Safety - if only one covariate is used
  N <- nrow(X)
  
  geometry <- st_transform(geometry, crs = 27700) #corresponds to British national grid
  
  ########################################
  #####Covariate dissimilarity matrix#####
  ########################################
  D0 <- as.matrix(dist(X, method = cov.distance))
  
  #######################################
  #####Spatial dissimilarity matrix######
  #######################################
  
  ##Neighbourhood dissimilarity##
  
  if(sp.distance=="neighbourhood"){
    #Creating neighbourhood matrix#
    nb.list <- poly2nb(geometry, row.names = NULL, queen = FALSE)
    W.cb <- nb2mat(nb.list, style = "B")
    
    #Calculating D1#
    A <- matrix(1, N,N)
    diag(A) <- 0
    
    D1 <- A-W.cb
  }
  
  ##Geodesic distance##
  if(sp.distance=="geodesic"){
    #Creating neighbourhood matrix#
    nb.list <- poly2nb(geometry, row.names = NULL, queen = FALSE)
    W.cb <- nb2mat(nb.list, style = "B")
    
    graph <- graph_from_adjacency_matrix(W.cb) #Producing a graph from the binary neighbourhood matrix
    
    D1 <- distances(graph) #Calculating the distance as the shortest path between points
  }
  
  ##Centroid distance##
  if(sp.distance=="centroid"){
    coords.centroid <- st_coordinates(st_centroid(geometry)) #Obtaining the centroid of each location
    D1 <-  as.matrix(dist(coords.centroid, method = "euclidean")) #Calculating the Euclidean distance between each pair of centroids
  }
 return(list(D0 = D0, D1 = D1)) 
}

