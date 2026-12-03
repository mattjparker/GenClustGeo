################################################################################
##############Function to turn non-contiguous clusters into spatial ones #######
################################################################################

#  Uses geometries from the sf library to turn the non-contiguous cluster labels 
#  into a vector of spatially contiguous clusters.

###############
####Inputs#####
###############

# non.contig.clusters - A  vector which has an indexing of non contiguous clusters.
# geometry -  A vector of geometries obtained from the sf library. 

##Outputs## 

#- sp.contig.clusters (a vector containing the indexes of the spatially contiguous 
#                      clusters)

##################
#####Function#####
##################

##Required packages##
library(spdep)

make.contig.clusters <- function(non.contig.clusters,geometry){
  ##Creating a data frame to store the non-contiguous clusters and geometry##
  data.sf <- st_sf(non.contig.id = non.contig.clusters, 
                   geometry = geometry)
  
  N <- nrow(data.sf) #Number of observations
  
  data.sf$contig.id <- rep(NA, N) # To store the spatially contiguous cluster id
  data.sf$obs.num <- 1:N #To track the current clusters.
  
  clus.ids <- unique(non.contig.clusters) #The non-contiguous cluster labels. 
  K <- length(clus.ids) #The number of non-contiguous clusters
  
  cluster.number <- 1 #Current number to label the contiguous clusters
  
  ###################################################
  ##for-loop to obtain spatially contigous clusters##
  ###################################################
  for(i in 1:K){
    ##############################################
    ###Checking if cluster is not a singleton#####
    ##############################################
    if(sum(data.sf$non.contig.id==clus.ids[i])>1){
      #subset to just areas in the current cluster
      sf.temp <- data.sf[data.sf$non.contig.id==clus.ids[i], ] #subsetting to areas just in the current cluster

      #####Compute the number of connected components####
      nb.temp <- suppressWarnings(poly2nb(sf.temp, queen = FALSE)) 
      connected.temp <- n.comp.nb(nb.obj=nb.temp)  
      n.connected <- connected.temp$nc #Number of contig clusters 
                                       
      
      clusters.temp <- data.frame(clusters=connected.temp$comp.id, 
                                  obs.num=sf.temp$obs.num) 
      
      ##################################
      ##Assigning a spatial cluster id##
      ##################################
      for(j in 1:n.connected){
        temp <- clusters.temp[clusters.temp$clusters==j, ] 
        
        data.sf$contig.id[which(data.sf$obs.num %in% temp$obs.num)] <- cluster.number
        
        cluster.number <- cluster.number + 1 #Updating the cluster number
      }
    }
    ##############################################
    ###If cluster is a singleton##################
    ##############################################
    else{
      data.sf$contig.id[data.sf$non.contig.id==clus.ids[i]]  <- cluster.number
      cluster.number <- cluster.number + 1 #Updating the cluster number
    }
  }
  return(data.sf$contig.id)
}
  
