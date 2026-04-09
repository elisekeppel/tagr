#### Load Libraries and Functions ####
pkgTest <- function(x)
{
  if (!require(x,character.only = TRUE))
  {
    install.packages(x,dep=TRUE)
    if(!require(x,character.only = TRUE)) stop("Package not found")
  }
}
pkgTest("tidyverse")
pkgTest("ncdf4")
pkgTest("chron")
pkgTest("lattice")
pkgTest("oce")
pkgTest("raster")
pkgTest("lubridate")

#### Process GEBCO_2020 Bathy Data ####  
# GEBCO_2020 Grid provides global coverage on a 15 arc-second grid (NOAA ETOPO1 was only 1 arc-minute)
#   At 38 deg N, 15 arc-seconds is ~365m or .365km.
# Find this file:
# "gebco_2020_n51.875711380012575_s21.52089312530333_w-132.52603158070204_e-108.35611507012007.nc"
bathyNCname <- file.choose()

# Jenn: This is another way to import the GEBCO data, but I find working with the raster (below) to be 
#  faster and easier. I leave this in case you decide to pursue other options
# gebco <- readGEBCO.bathy(file=bathyNCname, resolution=1) 
# gebcof = fortify.bathy(gebco)

# Create a Raster Layer of HiRes Bathymetry
bathy_raster <- raster(bathyNCname, varname = "elevation")


## Extract High-Resolution Bathymetry ##
# To extract from the raster layer, you must first convert your dataframe with Lats & Longs into
#  a spatial points dataframe. 
data_Sub <- locationDataset %>% filter(!is.na(Lat),!is.na(Long)) # Make sure every record has a location
xy <- coordinates(cbind(data_Sub$Long, data_Sub$Lat)) # Create the coordinates for the spatial points
dataSP <- SpatialPointsDataFrame(xy, data_Sub, proj4string = CRS("+proj=longlat +ellps=WGS84 +no_defs"), match.ID = FALSE)
### Extract Values ### 
depth_Values <- raster::extract(bathy_raster,dataSP, cellnumbers = TRUE)
colnames(depth_Values) <- c('rasterCellD','botDepth')
# combine into a single dataframe
outputDF <- cbind(as.data.frame(dataSP),depth_Values)