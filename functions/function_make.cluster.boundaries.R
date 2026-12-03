################################################################################
#########Function to create cluster boundaries for leaflet maps#################
################################################################################

# Function that creates a data frame of cluster boundaries to be used for 
# maps. 

###############
####Inputs#####
###############

# geometry - A vector of geometries obtained from the sf library. 
# clusters - A vector containing cluster ids

#############
###Outputs###
#############

# geometry.df - An object of class sf and data.frame with a column contains 
#                 the cluster boundaries.

##Dependencies##
library(spdep)
library(tidyverse)

make.cluster.boundaries <- function(geometry, clusters){
  #Making a new sf object with the spatial cluster ids and geometry# 
  clus.df <- st_sf(clusters = clusters, geometry)
  
  #Making the boundary data frame# 
  geometry.df <- clus.df %>% 
    group_by(clusters) %>%
    summarise() %>%
    st_boundary() 
  return(geometry.df)
}
