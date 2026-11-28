# ==============================================================
# H01  Libraries
# ==============================================================

# ```{r setup, include=FALSE}
# knitr::opts_chunk$set(echo = TRUE)
# ```


#Libraries

library(data.table)   # like pandas
library(dplyr)        # tidy manipulation
library(lubridate)    # datetime handling
library(ncdf4)        # for NetCDF files
library(raster)       # for grids
library(geosphere)    # haversine distances
library(tidyr)        # reshaping (like pd.melt)
library(ggplot2) 
require(reticulate)
#Sys.setenv(RETICULATE_PYTHON="/usr/local/bin/python3.10")
