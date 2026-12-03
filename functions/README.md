# Functions used for analysis

The functions used for analysis are shown here, details of each individual function are contained in their specific files, an overview of each of the functions is:

- `get.dissimilarity.matrices` - Obtains the covariate and spatial dissimilarity matrices $\mathbf{D}_0$ and $\mathbf{D}_1$ using the specified covariate and spatial dissimilarity measures.

- `genclustgeo` - This function implements the GenClustGeo algorithm for a given covariate and spatial dissimilarity matrix, covariate and spatial linkage measure, and a value of $\alpha$ and returns an object of class `hclust`.

- `get.clusters` - Using the output from the GenClustGeo algorithm (or any object of class `hclust`) and a vector of geometries obtained from the `sf` library, this function provides the non-contiguous and spatially contiguous cluster labels for a clustering of $K$ clusters.

- `make.contig.clusters` - Using a vector of non-contiguous cluster labels and vector of geometries this function returns the spatially contiguous cluster labels.

- `make.cluster.boundaries` - This function uses a vector of cluster labels and a vector geometries to obtain a data frame with the cluster boundaries for producing maps of spatial clusters.
