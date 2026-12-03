################################################################################
########Example illustrating how to use GenClustGeo#############################
################################################################################

#Loading required functions#
source("functions/function_get.dissimilarity.matrices.R") 
source("functions/function_genclustgeo.R")
source("functions/function_get.clusters.R")
source("functions/function_make.cluster.boundaries.R")

#Loading Glasgow data#
load("data/glasgow.data.RData")


#Required packages#
library(tidyverse)
library(spdep)
library(leaflet)
library(RColorBrewer)

########################################
#Calculating the dissimilarity matrices# 
########################################

# We use Euclidean distance for the covariate dissimilarity measure 
# and the neighbourhood dissimilarity measure for the spatial dissimilarity 
# measure. 

# As mentioned in the paper, we are only using one covaraite for the clustering
# the SPR. 

dissimilariry.matrices <- get.dissimilarity.matrices(geometry = glasgow.data$geometry, 
                                                     X = glasgow.data$SPR.BVB, 
                                                     cov.distance = "euclidean", 
                                                     sp.distance = "neighbourhood")
##########################
#Obtaining the clustering#
##########################

# Ward's covariate linkage is used. 

# As recommended in the paper we used the connectedness spatial linkage 
# which is obtained by using neighbourhood dissimilarity and Single linkage
# as the spatial linkage measure. 

# alpha=0.1 is used based on results from the simulation study. 

clustering <- genclustgeo(D0 = dissimilariry.matrices$D0, 
                          D1 = dissimilariry.matrices$D1, 
                          alpha = 0.1, 
                          cov.linkage = "Ward", 
                          sp.linkage = "Single", 
                          scale = TRUE)

##########################
##Plot of the dendrogram##
##########################

plot(clustering, hang = -1, labels = FALSE) #To plot the cluster dendrogram


#########################
#Cutting into 3 clusters#
#########################

# We use 3 clusters because of the epidemiological application, this was
# also reasonable from the non-spatial clustering dendeogram considered in 
# the paper. 

clus3.sol <- get.clusters(hclust.obj = clustering, K = 3, 
                          geometry = glasgow.data$geometry) 


#######################
##Analysis of Results##
#######################

length(unique(clus3.sol$contig.clusters)) #Number of spatially contiguous clusters.

#Plot of the SPR coloured by clusters #
plot(glasgow.data$SPR.BVB, col = clus3.sol$non.contig.clusters, 
     ylab = "SPR") 


#Leaflet plot of the spatial clusters#

glasgow.data <- st_transform(glasgow.data, crs = "EPSG:4326") #Changing data to long-lat

colours.plot <- colorNumeric(palette = "YlOrRd", glasgow.data$SPR.BVB, 
                             reverse = FALSE) #Colours for plotting

clus.boundary.df <- make.cluster.boundaries(geometry = glasgow.data$geometry, 
                                            clusters = clus3.sol$non.contig.clusters) #df with cluster boundaries

leaflet()  %>%  
  addTiles()  %>% 
  addPolygons(data = glasgow.data, fillColor = ~colours.plot(glasgow.data$SPR.BVB), 
              color = "grey", weight = 1, fillOpacity = 0.6) %>%
  addPolylines(data = clus.boundary.df, color = "slateblue", weight = 4, dashArray = "10,5", 
               fillOpacity = 0.9, group = "clusters") %>%
  addLegend(pal = colours.plot, values = glasgow.data$SPR.BVB, 
            opacity = 1, title = "SPR") %>%
  addScaleBar(position = "bottomleft") 

