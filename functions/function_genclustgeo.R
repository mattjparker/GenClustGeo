################################################################################
########################GenClustgeo function####################################
################################################################################

# Performs spatially adjusted hierarchical clustering using the GenClustgeo 
# algorithm. 

###############
####Inputs#####
###############

# D0 - The dissimilarity matrix from the p covariates, 
#      which can be obtained from the output of get.dissimilarity.matrices.

# D1 - The dissimilarity matrix from the N spatial locations, 
#      which can be obtained from the output of get.dissimilarity.matrices 

# alpha - The value of the mixing parameter alpha in [0,1].

# cov.linkage - The chosen covariate linkage measure, which can be: 
#               Single, Complete, Ward, Centroid or Average. 

# sp.linkage - The chosen spatial linkage measure, which can be Ward or Single. 
#              The latter, when used in conjunction with the neighbourhood 
#              dissimilarity measure is what we use in the paper and is termed 
#              the connectedness linkage.

#
# scale -  Whether or not the covariate and spatial dissimilarity matrices D0 and 
#          D1 should be rescaled by dividing them by their maximum value. 
#          Defaults to  TRUE. 
###############
####Outputs####
###############

# The function outputs an object of the class hclust 
# with the following components: 

# merge - An (N-1) x 2 matrix where each row indicates the clusters that have 
#         been merged at each stage of the algorithm. A minus sign ``-" 
#         indicates that the cluster is a singleton. 
        
# height - A vector of length N-1 indicating the value of the linkage measure 
#          at which the clusters are merged. 

# labels - Labels for each of the observations indicated by the row/column names of 
#          D0 and D1. If left blank, the labels will be the observation numbers. 
        
# order - A suitable order of the observations for plotting the dendrogram. 

###############
####Function###
###############
genclustgeo <- function(D0, D1, alpha, cov.linkage, sp.linkage, scale=TRUE){
  ############################
  #Defining necessary objects#
  ############################
  
  #Number of observations#
  if(!is.null(D0)){
  N <- nrow(D0) 
  } else {
  N <- nrow(D1)
  }
  
  #Labels#
  if(!is.null(D0)){
  labels <- attr(as.dist(D0), "Labels") 
  } else {
  labels <- attr(as.dist(D1), "Labels") 
  }
  
  cluster.size <- rep(1, N) #Vector to store the size of each of the clusters
  
  height <- rep(0,N-1) #Vector to store the value of the linkage measure at which clusters are merged
  
  cluster.label <- seq(from = -1, to = -N, by = -1) #Labels to identify each of the initial singleton clusters
  
  cluster.label.dissim.store <- 1:N #Labels to update the dissimilarity matrix
  
  merge <- matrix(NA, nrow = N-1, ncol = 2) #Matrix that stores which clusters are merged at each stage
  
  #List to store the order to plot the dendorogram#  
  order.list <- rep(list(0), N)
  
  for(i in 1:N){
    order.list[[i]] <- i
  }
  
  #Rescaling the dissimilarity matrices#
  if(scale == TRUE && !is.null(D0)){
    D0 <- D0/max(D0)
  }
  
  if(scale == TRUE && !is.null(D1)){
    D1 <- D1/max(D1)
  }
  
  ####################################
  ###Initialising covaraite linkage###
  ####################################
  
  if(!is.null(cov.linkage)){
    if(cov.linkage=="Ward"){  
        delta0 <- 1/2 * (D0^2) #Initialization for Ward
       }else{ 
        delta0 <- D0 #Initialization for any other linkage 
       }
  }
  
  if(is.null(cov.linkage)){
    delta0 <- 0
  }
  
  ##############################
  #Initialising spatial Linkage#
  ##############################
  
  if(sp.linkage=="Ward" && !is.null(sp.linkage)){
    delta1 <- 1/2 * (D1^2)
    }  
  
  if(sp.linkage=="Single" && !is.null(sp.linkage)){
    delta1 <- D1
  }
  
  if(is.null(sp.linkage)){
    delta1 <- 0
  }
  
  ##############################
  ###For-loop to carryout AHC###
  ##############################
  for(i in 1:(N-1)){
    ##################################
    ####Updating dissimilarity matrix#
    ##################################
    if(i > 1){
    #########################################################    
    ###delta0 calculation for different covariate linkages### 
    #########################################################
      
    #Ward's Linkage#
    if(cov.linkage == "Ward" && !is.null(cov.linkage)){  
      lw.D0.denominator <- cluster.size[join.1] + cluster.size[join.2] + cluster.size 
      
      lw.D0.theta1 <- (cluster.size + cluster.size[join.1])/lw.D0.denominator
      lw.D0.theta2 <- (cluster.size + cluster.size[join.2])/lw.D0.denominator
      lw.D0.beta <- - cluster.size/lw.D0.denominator
      lw.D0.gamma <-  0
    }
   
    #Centroid Linkage#
    if(cov.linkage == "Centroid" && !is.null(cov.linkage)){
      lw.D0.denominator <- cluster.size[join.1] + cluster.size[join.2]
      lw.D0.theta1 <- cluster.size[join.1]/lw.D0.denominator
      lw.D0.theta2 <- cluster.size[join.2]/lw.D0.denominator
      lw.D0.beta <- -(cluster.size[join.1] * cluster.size[join.2])/(lw.D0.denominator)^2
      lw.D0.gamma <- 0
    }  
      
    #Average Linkage#
      if(cov.linkage == "Average" && !is.null(cov.linkage)){
        lw.D0.denominator <- cluster.size[join.1] + cluster.size[join.2]
        lw.D0.theta1 <- cluster.size[join.1]/lw.D0.denominator
        lw.D0.theta2 <- cluster.size[join.2]/lw.D0.denominator
        lw.D0.beta <- 0
        lw.D0.gamma <- 0
      }   
    
    #Single Linkage# 
      if(cov.linkage == "Single" && !is.null(cov.linkage)){
        lw.D0.theta1 <- 1/2
        lw.D0.theta2 <- 1/2
        lw.D0.beta <- 0
        lw.D0.gamma <- -1/2
      }    
    
    #Complete Linkage# 
    if(cov.linkage == "Complete" && !is.null(cov.linkage)){
        lw.D0.theta1 <- 1/2
        lw.D0.theta2 <- 1/2
        lw.D0.beta <- 0
        lw.D0.gamma <- 1/2
      }    

   
    ############### 
    #delta0 update#
    ###############
    
    #LW Calculation for delta0#
    if(!is.null(cov.linkage)){
    lw.D0.calc <- (lw.D0.theta1 * delta0[join.1, ]) + (lw.D0.theta2 * delta0[join.2,]) + 
                  (lw.D0.beta * delta0[join.1,join.2]) + (lw.D0.gamma * abs(delta0[join.1,] - delta0[join.2,]))  
      
      
    delta0[min(join.1,join.2),] <- lw.D0.calc
    delta0[,min(join.1,join.2)] <- lw.D0.calc
    }
    
    #######################################################
    ###delta1 calculation for different spatial linkages###
    #######################################################
    
    #Wards Linkage#
    if(sp.linkage=="Ward" && !is.null(sp.linkage)){
      lw.D1.denominator <- cluster.size[join.1] + cluster.size[join.2] + cluster.size 
      lw.D1.theta1 <- (cluster.size + cluster.size[join.1])/lw.D1.denominator
      lw.D1.theta2 <- (cluster.size + cluster.size[join.2])/lw.D1.denominator
      lw.D1.beta <- - cluster.size/lw.D1.denominator
      lw.D1.gamma <-  0
    }
      
    ##Connectedness Linkage##  
    if(sp.linkage=="Single" && !is.null(sp.linkage)){ 
      lw.D1.theta1 <- 1/2
      lw.D1.theta2 <- 1/2
      lw.D1.beta <- 0
      lw.D1.gamma <- -1/2
    }  
    
    ######################
    ####delta 1 update####
    ######################
    
    if(!is.null(sp.linkage)){
    
    lw.D1.calc <- (lw.D1.theta1 * delta1[join.1, ]) + (lw.D1.theta2 * delta1[join.2,]) + 
      (lw.D1.beta * delta1[join.1,join.2]) + (lw.D1.gamma * abs(delta1[join.1,] - delta1[join.2,]))
    
    delta1[min(join.1,join.2),] <- lw.D1.calc
    delta1[,min(join.1,join.2)] <- lw.D1.calc
    }

    ###Order list update###
    order.list[[min(join.1,join.2)]] <- current_order
    
    ###Cluster size update###
    for(j in 1:N){
      cluster.size[j] <- sum(cluster.label.dissim.store==j)
      } 
    }
  
    ##Calculating the dissimilarity matrix##
    dissimilarity.matrix <- (1-alpha) * delta0 + (alpha) * delta1
    dissimilarity.matrix[upper.tri(dissimilarity.matrix, diag = TRUE)] <- max(dissimilarity.matrix) + 1 
    
    
    #Ensuring that points in the same cluster aren't compared#
    dissimilarity.matrix[cluster.size==0,] <- max(dissimilarity.matrix)
    dissimilarity.matrix[,cluster.size==0] <- max(dissimilarity.matrix)
    
    ##Finding which clusters are the most similar#
    height[i] <- min(dissimilarity.matrix)
    similar <- which(dissimilarity.matrix==height[i], arr.ind = TRUE)
    
    choice <- similar[sample(x = 1:nrow(similar), size = 1),]
    choice <- sort(choice) #To keep labels in the right order
  
    join.1 <- choice[1]
    join.2 <- choice[2]

    merge[i,] <- cluster.label[choice] #Adding the rows that are being merged
    
    #Update the cluster labels for dissimilarity matrix# 
    cluster.label.dissim.store[cluster.label.dissim.store==join.1] <- min(join.1,join.2)
    cluster.label.dissim.store[cluster.label.dissim.store==join.2] <- min(join.1,join.2)
    
    #Updating the cluster labels for merge matrix# 
    cluster.label[cluster.label==merge[i,1]] <- i
    cluster.label[cluster.label==merge[i,2]] <- i
    
    #Current cluster order#
    current_order <- c(order.list[[join.1]],order.list[[join.2]])
  }
  result <- list(merge = merge, height = height, labels = labels, order = current_order)
  class(result) <- "hclust"
  return(result)
}
