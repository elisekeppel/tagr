library(bangarang)
# library(boot)
library(data.table)

# library(DescTools)
library(devtools)
library(dplyr)
library(flextable)
library(ggplot2)
library(ggspatial)
# library(graphics)
library(gridExtra)
library(hms)
library(knitr)
# library(leaflet)
library(lubridate)
library(magrittr)
library(marmap)
library(metR)
library(pacea)
library(patchwork)
# library(ggpubr)
library(raster)
library(RColorBrewer)
library(rnaturalearth)
library(rnaturalearthdata)
# library(rstudioapi)
library(sf)
# library(solartime)
library(tidyverse)
# library(truncnorm)
library(units)



cemore <- "C:/Users/keppele/Documents/GitHub/cemore/cemore"
devtools::load_all(cemore)

# loaded old version of rgeos still in my library
# devtools::load_all("C:/Users/keppele/Documents/R/win-library/4.4/rgeos")

# downloaded shipstrike pkg zip file from https://api.github.com/repos/ericmkeen/shipstrike
# devtools::load_all('C:/users/keppele/documents/github/shipstrike/')

# dir <- "C:/users/keppele/documents/cemore/analysis/ship_strike"
cemore.dir <- "C:/users/keppele/documents/cemore/analysis/cemore_analysis"
dsm.dir <- "C:/users/keppele/documents/cemore/analysis/cemore_sdm"

# install_github("https://github.com/ropensci/maptools.git")
# load_all("C:/users/keppele/documents/github/maptools")
