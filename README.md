# Supplementary code for: *TOWARDS MORPHOLOGICAL NEUTRALITY IN SPATIAL CLUSTERING: EXPOSING AND CORRECTING CLUMPINESS BIAS IN CLUSTGEO*

This directory contains code to implement the GenClustGeo algorithm and analyse the motivating data of self-reported bad health from across Glasgow and contains the following:

- `data` - The data on self-reported bad health from across Glasgow used for analysis.

- `functions` - The functions used for analysis which are documented in their respective files.

- `genclustgeo-app` - The files and script to run the shiny app which illustrates the spatial clusters found by the GenClustGeo and ClustGeo algorithms for different values of $\alpha$ on the map of the SPR of bad health across Glasgow.

- `example.analysis.R` - An R script that demonstrates the GenClustGeo algorithm applied to the motivating data that demonstrates how to use the supplied functions and also how to plot the spatial clusters using `leaflet`.
