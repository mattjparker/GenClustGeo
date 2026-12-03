################################################################################
#################Function to obtain clusters for a given hclust output##########
################################################################################

# Returns to the user the non-contiguous and spatially contiguous cluster lables, from
# an object of class `hclust` and a specified number of clusters. 

############
###Inputs###
############

# hclust.obj - An object of the class "hclust" which can be obtained from
#               the genclustgeo function.

# K - The desired number of non-contiguous clusters.

# geometry -  A vector of geometries obtained from the sf library. 

#############
###Outputs###
#############

# @non.contig.clusters - The K non-contiguous cluster labels
# @contig.clusters - The K_c spatially contiguous cluster labels. 


##################
###Dependencies###
##################

source("functions/function_make.contig.clusters.R")

###############
###Function####
###############

get.clusters <- function(hclust.obj, K, geometry){
  non.contig.clusters <- cutree(hclust.obj, k = K)
  contig.clusters <- make.contig.clusters(non.contig.clusters = non.contig.clusters, 
                                          geometry = geometry)
  result <- list(non.contig.clusters = non.contig.clusters, contig.clusters = contig.clusters)
  return(result)
}
