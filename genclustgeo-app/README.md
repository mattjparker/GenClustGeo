# Code to run `shiny` app

This directory contains the files to run the `shiny` app which illustrates the spatial clusters found by the GenClustGeo and ClustGeo algorithms for different values of $\alpha$ on the map of the SPR of poor health across Glasgow. The files included are:

- `app.R` - An R script that contains the code to run the `shiny` app.

- `clusters.RData` - List containing the non-contiguous clusters for ClustGeo and GenClustGeo algorithms for a given value of $\alpha$ (from 0 to 1 with a step size of 0.1) which are used for plotting the `leaflet` map.

- `kc.RData` - Matrix which stores the number of spatially contiguous clusters for the ClustGeo and GenClustGeo algorithms.

- `glasgow.data.RData` - The data of self reported bad health from across Glasgow described in the `data` folder.
