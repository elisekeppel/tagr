# EK: Apr 7, 2026
# This isthe script copied from pacea and modified to do the interpolation of
# roms bccm output env cov data to 2024 for just cemore study area

# Using here to rerun with full data completed to 2025!!

# There are now 8 files as the 2 for velocity are now included

# Labeelled my edits with # EK edit 2025

# Haven't figured out vel yet
#-------------------------------------------------------------------------------

# Interpolating the data for the full BCCM grid, not just inshore_poly and
# offshore_poly. ...-full-to-2024.r is including the updated model outputs to
# the end of 2024 from Angelica.

# Copying roms-data-interpolation-full.R to then edit, based on
#  hotssea-data-interpolation.R in which worked out the parallel stuff.

# From Angelica's email (5/11/2025):


## There are 8 files:  6 are similar to the ones I sent you before and the 2 other have surface and bottom velocities, as we discussed.
## bcc42_era5glo12r6_mon1993to2024_avg0to40m_TSOpH.nc has average values in the upper 40 m.
## bcc42_era5glo12r6_mon1993to2024_avg40to100m_TSOpH.nc has average values from 40 to 100 m.
## bcc42_era5glo12r6_mon1993to2024_avg100mtoBot_TSOpH.nc has average values below 100 m
## bcc42_era5glo12r6_mon1993to2024_surTSOpH.nc has the same surface values as before
## bcc42_era5glo12r6_mon1993to2024_botTSOpH.nc has the same bottom values as before
## bcc42_era5glo12r6_mon1993to2024_zInt_PT.nc has depth-integrated values of
##  primary production as before but, for phytoplankton I replaced the
##  depth-integrated values with the average value in the upper layer which I
##  think it is more meaningful and easy to compare to observations

## The other 2 files:
## bcc42_era5glo12r6_mon1993to2024_surVel and bcc42_era5glo12r6_mon1993to2024_botVel have the surface and bottom velocities, respectively.

## The TSOpH files have the following variable names are: temp (=temperature in oC), salt (=salinity), Oxygen (=dissolved oxygen in mmol-oxygen m-3), and pH values.
## The PT file has two variables: total phytoplankton biomass (phytoplankton in mmol-nitrogen m-3), and PTproduction (total primary production in gC m-2 d-1)
## The Vel files have the u (=x component of velocity in m/s), v(=y component of
##   velocity in m/s) and angle (=grid angle of rotation from east to y in
##   radians). Note: if you prefer to include the u_northward and v_eastward, you
##   will need to rotate the values using the angle.
## In addition all files have the following variables: lat_rho and lon_rho (the
##   latitude and longitude of the center of the model grid), mask_rho (a mask for
##   model grids that are on land=0 and ocean=1), and ocean_time (time in days
##   since 1-Jan-1970)
## This time, I did not masked any region of the model but, instead I am
##   including the mask file that I used previously, which mask the areas where
##   the model is questionable due to the relatively coarse resolution (nearshore
##   regions, SoG, JdF and inlets). Although, I think it is important to let users
##   know that the model output is likely garbage in inlets and nearshore areas,
##   depending on the application, users might want to include some region of the
##   SoG and JdF, which are less of a problem. They could also decide to use all
##   regions despite the warning.


# Below is from -full.R, need to adapt for full-to-2024.

# Run with option <- 1 then option <- 2.
# 1/11/24 overnight:
# Full option 1 took 10 hours to do all 20 files. Using 6 cores. pH files all
# got made last, but each depth range is its own file (so pH should have got
# made with the others), so I'm thinking memory got too full and those got
# reserved to the end. So if do again maybe just do 4 cores. CPUE was maxed out,
# and memory still 12Gb used after it finished (I thought things were cleaned
# up). Ah, each R session is still open, I forget to add the closing parallel thing.
# Full option 2:
# Only two files, think took about 2 hours each. Not sure why not parallel though.

# From hotssea-data-interpolation.R, think these ideas still hold, but sticking
# with filename stuff that Travis did for first bccm variables.
# Filenames that we save to (as .rds in pacea-data/data-bccm-full/) do need to match what we're calling them in pacea, but can have
#  version number at the end.

# To clarify, there are:
#  - .nc files as saved by Angelica. Have more than one variable in them
# (unlike hotssea). Greig.
#  - .rds files that get saved to pacea-data/data-bccm-full/ with filename <object_name>-01.rds for
#       version number.
#  - <object_name> when loaded from pacea-data/data-bccm-full and loaded into R using
#   <object_name>()
#  - object names must then be added to bccm_data_full for download functions TODO

rm(list=ls(all="T"))
library(data.table)
library(devtools)
library(dplyr)
library(terra)
library(gstat)
library(sf)
library(stars)
library(ncdf4)
library(ggplot2)
library(concaveman)
library(parallel)
library(foreach)

sf_use_s2(FALSE)  # remove spherical geometry (s2) for sf operations

# load pacea
load_all()

# Set up parallel cluster (from https://www.blasbenito.com/post/02_parallelizing_loops_with_r/)

num_cores <- parallel::detectCores() - 2   # Think memory might get limited if
# do too many
# Create the cluster
my_cluster <- parallel::makeCluster(
  num_cores,
  type = "PSOCK")

# Register it to be used by %dopar%
doParallel::registerDoParallel(cl = my_cluster)

# Set up directories

pacea_dir <- here::here()   # Will give local pacea/
# pacea_data_dir <- paste0("../pacea-data/data-bccm-full/")  # Where to save .rds
pacea_data_dir <- paste0("pacea-data/data-bccm-full/")  # Where to save .rds # EK edit
# files. Then uploading to Zenodo, not
# commiting those to GitHub.

# TODO add in mkdir if it's not already there.

#####
# START - load data to environment

# transform bc_coast
tbc <- bc_coast

# convert to multilinestring
tbc.line <- st_cast(tbc, "MULTILINESTRING")

#####
# PARAMETERS


# bccm raw data folder
# raw_dir <-"bccm-output-to-2024"
raw_dir <-"bccm-output-to-2025" # EK edit 2025

# Do OPTION 1 or 2 or 3. Then re-run.
# option 1 = temp, sal, oxygen, ph
# option 2 = phytoplankton
# option 3 = velocity
option <- 1

# OPTION 1 FOR LOOPING THROUGH VARIABLES FOR EACH DEPTH
# loop variables
if(option == 1){
  
  nc_filenames <- list.files(paste0(pacea_dir,
                                    "/data-raw/roms/bccm-raw-data/", raw_dir, "/"),
                             # pattern = "TSOpH.nc") # EK edit
                             pattern = "TSOpH")
  
  jvars <- c("temp", "salt", "Oxygen", "pH")
  
  # index table
  vars_fullname <- c("temperature", "salinity", "oxygen", "pH")
  vars_units <- c("Temperature (\u00B0C)",
                  "Salinity (ppt)",
                  "Dissolved oxygen content (mmol-oxygen m^-3)",
                  "pH")
  jvars_table <- cbind(jvars, vars_fullname, vars_units)
}

# OPTION 2 FOR LOOPING THROUGH ONLY SURFACE VARIABLES (PRIMARY PRODUCTION)
# loop variables
if(option == 2){
  nc_filenames <- list.files(paste0(pacea_dir,
                                    "/data-raw/roms/bccm-raw-data/", raw_dir, "/"),
                             # pattern = "zInt_PT_v2.nc")
                             pattern = "zInt_PT.nc") # EK edit 2025
  
  jvars <- c("phytoplankton", "PTproduction")
  
  # index table
  vars_fullname <- c("phytoplankton", "primaryproduction")
  vars_units <- c("Phytoplankton (mmol-nitrogen m^-2)",
                  "Total primary production (gC m^-2 d^-1)")
  jvars_table <- cbind(jvars, vars_fullname, vars_units)
}

# OPTION 3 FOR VELOCITY (CURRENTS)
# loop variables
if(option == 3){
  nc_filenames <- list.files(paste0(pacea_dir,
                                    "/data-raw/roms/bccm-raw-data/", raw_dir, "/"),
                             pattern = "Vel.nc")
  jvars <- c("angle", "u", "v")
  
  # index table
  vars_fullname <- c("angle", "u_currentvelocity", "v_currentvelocity")
  vars_units <- c("Angle rotation (radians)", "Eastward Current velocity (m/s)", "Northward Current velocity (m/s)")
  jvars_table <- cbind(jvars, vars_fullname, vars_units)
}



# function argument
llnames <- c("x", "y")
nmax <- 4

# column names. See hotssea-data-interpolation.R for automated version (if
# there's a time_counter in the .nc file).
# EK edit:
# cnames <- paste(rep(1993:2024, each=12), 1:12, sep="_")
# cnames <- paste(rep(2020:2024, each=12), 1:12, sep="_")
cnames <- paste(rep(2025, each=12), 1:12, sep="_") #

# version of data update
version <- "02"

# processing times output
proctimes <- vector()

# # surface mask layer
# snc_dat <- nc_open(paste0(pacea_dir,
#                           "/data-raw/roms/bccm-raw-data/", raw_dir, 
#                           # "/bcc42_era5glo12r6_mon1993to2024_surTSOpH.nc")) # EK edit
#                           "/bcc42_era5glo12r6_mon1993to2024_surTSOpH_v3.nc"))
# snc_lon <- as.vector(ncvar_get(snc_dat, "lon_rho"))
# snc_lat <- as.vector(ncvar_get(snc_dat, "lat_rho"))
# svar <- as.vector(ncvar_get(snc_dat, "temp", count = c(-1, -1, 1)))
# 
# sdat <- data.frame(x = snc_lon, y = snc_lat, value = svar) %>%
#   st_as_sf(coords = c("x", "y"), crs = "EPSG:4326") %>%
#   st_transform(crs = "EPSG:3005")
# 
# sroms_cave <- sdat %>%
#   na.omit() %>%
#   concaveman::concaveman()
# sroms_buff <- sdat %>%
#   na.omit() %>%
#   st_geometry() %>%
#   st_buffer(dist = 2000) %>%
#   st_union() %>%
#   st_as_sf()
# 
# nc_close(snc_dat)
# rm(snc_dat, snc_lon, snc_lat, svar, sdat)
# END parameters
#####

# Loop through all files, saving to an .rds (so nothing output from each loop)
foreach(i = 1:length(nc_filenames)) %dopar% {
  i <- 5
  this_filename <- nc_filenames[i]
  print(this_filename)
  devtools::load_all()                 # Else get error in not finding %>%
  
  nc_dat <- ncdf4::nc_open(paste0(pacea_dir,
                                  "/data-raw/roms/bccm-raw-data/", raw_dir, "/",
                                  this_filename)) # 2024/2025 data list of 15
  
  # load lon-lat and mask layers from netcdf
  nc_lon <- as.vector(ncdf4::ncvar_get(nc_dat, "lon_rho"))
  nc_lat <- as.vector(ncdf4::ncvar_get(nc_dat, "lat_rho"))
  
  # depth from file name
  if(substr(this_filename, 27, 29) %in% c("bot", "sur")){
    ti <- substr(this_filename, 27, 29)
    if(ti == "bot") {ti <- "bottom"} else {ti <- "surface"}
  } else if(this_filename %like% "zInt"){
    ti <- "zInt"
  } else {
    ti <- strsplit(substr(this_filename, 27, nchar(this_filename)), "_")[[1]][1]
  }
  
  for(j in jvars) {
    # j <- jvars[2]
    start <- Sys.time()
    print(j)
    nc_var <- ncdf4::ncvar_get(nc_dat, j) # 1,161,120 2025; 37,155,840 to 2024
    nc_varmat <- apply(nc_var, 3, c)
    
    # put sst into dataframe and sf object
    dat <- data.frame(x = nc_lon, y = nc_lat) %>% cbind(nc_varmat) # EK edit: 96760 x 386
    print(paste0("nrow(dat) = ", nrow(dat)))
    dat_sf <- sf::st_as_sf(dat,
                           coords = c("x", "y"),
                           # crs = "EPSG:4326")
                           crs = "EPSG:4326") # EK edit
    
    tdat_sf <- sf::st_transform(dat_sf,
                                crs = "EPSG: 3005")
    
    # EK edit:
    # if(any(is.na(tdat_sf))) {tdat_sf <- tdat_sf[,1:375]}
    # any(is.na(tdat_sf))
    # 12 * (2024-1993+1) + 3 == ncol(tdat_sf) # 12 months * count of years in dataset should equal the number of columns + 3 for geometry, x and y columns
    # colSums(is.na(tdat_sf)) # all seem to have the same number of na's (except none in geometry column)
    # rowSums(is.na(tdat_sf)) # just certain rows
    # plot(tdat_sf[which(!rowSums(is.na(tdat_sf))==0),]$geometry) # looks like land 
    # plot(tdat_sf[which(rowSums(is.na(tdat_sf))==0),]$geometry) # everything but land 
    # so the empty values are just all the land values, so remove them
    tdat_sf <- tdat_sf[which(rowSums(is.na(tdat_sf))==0),] # 75243 x 385 to 2024; 75243 x 13 2025
    print(paste0("nrow(tdat_sf) after na.rm = ", nrow(tdat_sf)))
    
    # create polygon for cropping ROMS data
    # EK edit: crop down to cemore study area first
    my.dir <- "C:/users/keppele/documents/cemore/analysis/cemore_sdm"
    # study.area <- read_sf(file.path(my.dir,"shapefiles/study.area.shp"))  # 5025 km^2
    # coast_lr <- sf::read_sf(file.path(my.dir,"shapefiles/coast_lr.shp")) # 
    study.area5 <- sf::read_sf(file.path(my.dir,"shapefiles/study.area5.shp")) # cemore study area plus 5 km buffer cropped out land
    # tdat_sf <- tdat_sf %>% sf::st_intersection(study.area5) %>% dplyr::select(-FID)
    tdat_sf <- tdat_sf[study.area5,] # 894 to 2024; 735 in 2025
    print(paste0("nrow(tdat_sf) after tdat_sf[study.area5,] = ", nrow(tdat_sf)))
    
    # tdat_sf <- tdat_sf[,c(325:385)]
    print(paste0("ncol(tdat_sf) after tdat_sf[,c(1,2, 327:387),] = ", ncol(tdat_sf)))
    
    
    # roms_cave <- tdat_sf %>%
    #   na.omit() %>%
    #   concaveman::concaveman()
    # roms_buff <- tdat_sf %>%
    #   na.omit() %>%
    #   sf::st_geometry() %>%
    #   sf::st_buffer(dist = 2000) %>%
    #   sf::st_union() %>%
    #   sf::st_as_sf()
    # EK edit
    # st_crs(roms_buff2)
    # ggplot() + 
    #   geom_sf(data = tdat_sf)
    #   # geom_sf(data = roms_buff) +
    #   geom_sf(data = roms_buff2, colour = "red")
    
    # interpolate data
    # 2 km res
    # output2 <- point2rast(data = tdat_sf, spatobj = inshore_poly, loc = llnames, cellsize = 2000, nnmax = nmax, as = "SpatRast")
    # 6 km res
    # output6 <- point2rast(data = tdat_sf, spatobj = offshore_poly, loc = llnames, cellsize = 6000, nnmax = nmax, as = "SpatRast")
    # 2x2 on full domain
    
    # Took maybe an hour for temp, avg0to40m. Should be the same for any though I
    # think. Think it's doing over the whole grid, even interpolating over land. For
    # which there isn't tons. 200,000 cellsize took about 4 mins for each
    # complete file.
    # EK edit:
    # ggplot()+geom_sf(data = coast_lr)+ geom_sf(data = bccm_hotssea_poly, colour = "blue", fill =NA)
    output2_full <- point2rast(data = tdat_sf,
                               # spatobj = bccm_hotssea_poly,
                               spatobj = study.area5, # EK edit: use my shp
                               loc = llnames,
                               cellsize = 2000,
                               nnmax = nmax,
                               as = "SpatRast")
    ############################################################################
    # START point2rast_interpolation.R
    ############################################################################
    # data = tdat_sf
    # spatobj = study.area5 # EK edit: use my shp
    # loc = llnames
    # cellsize = 2000
    # nnmax = nmax
    # as = "SpatRast"
    # ROUTINE - point2rast
    # interpolates coordinate point data from dataframe, matrix, or spatial object (sf, sp)
    #  to raster (terra)
    # arguments: data = spatial object point data, dataframe, or matrix
    #            spatobj = spatial object or extent for raster grid 
    #            loc = vector of coordinate names in dataframe or matrix of coordinate values; optional where coordinates are implicit in data (e.g. sf)
    #            cellsize = vector specifying grid cell resolution
    #            nnmax = max nearest neighbour values to interpolate from
    #            as = output as SpatRaster or SpatVector
    # 
    # output: SpatRaster or SpatVector
    #  
    # requires: terra, gstat
    # 
    
    # point2rast <- function(data, spatobj, loc = c("x", "y"), cellsize, nnmax = 4, 
    #                        as = c("SpatRast","SpatVect")) {
    #   
    #   # WARNING: cellsize error
    #   stopifnot("must provide cellsize value" = exists("cellsize"))
    #   stopifnot("must specify valid value for 'as'" = as %in% c("SpatRast", "SpatVect"))
    #   
    #   # if data are entered in as single vector, convert to matrix
    #   if(!length(dim(data))) { data <- as.matrix(data) }
    #   
    #   # if dataframe or matrix
    #   if(!any(sapply(c("sf", "Spatial"), function(cl) is(data, cl)))) {
    #     
    #     # loc must be specified as vector of column names or matrix/dataframe of coordinates
    #     # if loc is a vector specifying column names
    #     if(!length(dim(loc))){
    #       
    #       stopifnot("loc vector must of be of length==2 " = length(loc)==2)
    #       stopifnot("loc names not found in data" = loc %in% names(data))
    #       
    #       coords <- setNames(as.data.frame(data[, loc]), c("x", "y"))
    #       
    #       tdat <- as.data.frame(data[, -which(colnames(data) %in% loc), drop=F])
    #       
    #     } else { # if loc is a matrix of coordinates
    #       
    #       stopifnot("loc data must be a matrix or dataframe of two columns" = 
    #                   length(dim(loc)) == 2 & dim(loc)[2] == 2)
    #       stopifnot("loc data is not of equal length to data" = nrow(data) == nrow(loc))
    #       
    #       coords <- setNames(as.data.frame(loc), c("x", "y"))
    #       
    #       tdat <- as.data.frame(data[, !colnames(data) %in% colnames(loc)])
    #     }
    #   }
    #   
    #   # if data are spatial, can get loc from the geometry/coordinates 
    #   #   TEST OUT SPATIAL DATA THAT ARE !POINTS (E.G. LINE, POLYGON)
    #   #   also test SpatVector file
    #   
    #   #   TEST TO CHECK THAT crs ARE THE SAME BETWEEN DATA AND POLYGON
    #   
    #   if(is(data, "Spatial")) {
    #     
    #     coords <- setNames(as.data.frame(data)[,c("coords.x1", "coords.x2")], c("x", "y"))
    #     
    #     tdat <- as.data.frame(data)[, names(data), drop=F]    
    #   }
    #   if(is(data, "sf")) {
    #     
    #     coords <- setNames(as.data.frame(matrix(unlist(data$geometry), ncol=2, byrow=T)), c("x", "y"))
    #     
    #     tdat <- as.data.frame(data)[, -which(names(data) == "geometry")]
    #   }
    #   
    #   # test if coordinates fall within extent of spatobj
    #   tbb <- terra::ext(spatobj)
    #   if(!any(coords$x >= tbb$xmin & coords$x <= tbb$xmax & 
    #           coords$y >= tbb$ymin & coords$y <= tbb$ymax)) {
    #     warning("loc coordinates within spatobj extent = 0; check crs or extent of spatobj")
    #   }
    #   
    #   # create empty raster based on spatial object
    #   # EK edit:
    #   # r <- rast(ext(spatobj), res = c(cellsize), crs = crs(spatobj))
    #   grid.ext <- readRDS(paste0("C:/users/keppele/documents/cemore/analysis/ship_strike/grid/processing/grid_study_area_5k_buff_extent", ".rds"))
    #   temp <- terra::rast(terra::vect(grid.ext), res=2000)
    #   r <- terra::rasterize(terra::vect(grid.ext), temp, field = "grid.id")
    #   
    #   ## WARNING for number of cells; check resolution units
    #   
    #   ## nn interpolation
    #   nn.pred <- apply(tdat, 2, FUN = nnfit, r=r, loc=loc, coords=coords, nnmax=nnmax)
    #   
    #   xyz <- cbind(
    #     as.data.frame(suppressWarnings(terra::crds(r))),
    #     r[["grid.id"]],
    #     nn.pred)
    #   
    #   if(as[1]=="SpatRast"){
    #     spat <- terra::rast(xyz, type="xyz", crs = terra::crs(r))
    #   } 
    #   if(as[1]=="SpatVect"){
    #     spat <- terra::vect(xyz, geom = c("x", "y"), crs = terra::crs(r))
    #   } 
    #   
    #   return(spat)
    # }
    # 
    # # SUBROUTINE
    # # nearest neighbour model for point2rast sub routine 
    # nnfit <- function(x, r, loc, coords, nnmax) {
    #   xdat <- na.omit(data.frame(xvar = as.vector(x), coords))
    #   
    #   f <- paste0("xvar", " ~ 1")
    #   lf <- paste0("~", paste(loc, collapse = "+"))
    #   
    #   gs <- gstat::gstat(formula = xvar~1, locations = ~x+y, data = xdat, nmax = nnmax, set=list(idp = 0))
    #   nn <- terra::interpolate(r, gs, debug.level=0)
    #   return(as.vector(nn$var1.pred))
    # }
    # 
    ############################################################################
    # END point2rast_interpolation.R
    ############################################################################
    
    ## > output2_full
    ## class       : SpatRaster
    ## dimensions  : 710, 651, 324  (nrow, ncol, nlyr)
    ## resolution  : 2000, 2000  (x, y)
    ## extent      : 108882.9, 1410883, -165260, 1254740  (xmin, xmax, ymin, ymax)
    ## coord. ref. : NAD83 / BC Albers (EPSG:3005)
    ## source(s)   : memory
    ## names       :         1,        2,        3,         4,         5,         6, ...
    ## min values  :  4.572711, 5.013850, 5.028921,  5.877672,  7.549509,  9.270278, ...
    ## max values  : 10.229637, 9.604419, 9.817786, 10.668157, 12.789614, 13.939012, ...
    ## > dim(output2_full)
    ## [1] 710 651 324
    
    
    # crop out grid cells with polygon masks
    #    t2_sf2 <- output2 %>%
    #      mask(bccm_eez_poly) %>%
    #      mask(inshore_poly) %>%
    #     stars::st_as_stars() %>%  ## check here for converting to points (not raster)
    #      st_as_sf()
    
    # Quick:
    # EK edit:
    # output2_full <- spat 
    t2_sf2_full <- output2_full %>%
      #      mask(bccm_eez_poly) %>%
      #      mask(inshore_poly) %>%
      stars::st_as_stars() %>%  ## check here for converting to points (not raster)
      sf::st_as_sf()
    
    
    ## t2_sf6 <- output6 %>%
    ##   mask(bccm_eez_poly) %>%
    ##   mask(offshore_poly) %>%
    ##   stars::st_as_stars() %>%
    ##   st_as_sf()
    
    # _full - not sure if need any of this, don't think so
    # mask 2k grid with 6k grid, then combine grids
    #    t2_sf26a <- t2_sf2[!st_intersects(st_union(t2_sf6), t2_sf2, sparse=FALSE, prepared=TRUE),] %>%
    #      rbind(t2_sf2[st_intersects(st_union(t2_sf6), t2_sf2, sparse=FALSE, prepared=TRUE),]) %>%
    #      rbind(t2_sf6)
    
    
    
    # Still don't understand the reason for four here:
    #dim(t2_sf2_full)
    #> [1] 462210    325
    
    # 1. use roms_cave TODO change that name plus some of these
    # EK edit:
    # t2_sf26b <- t2_sf2_full[roms_cave,]
    # #> dim(t2_sf26b)
    # # > [1] 164454    325
    # 
    # # 2. use roms_buff to get haida gwaii outline and shore
    # t2_sf26b <- t2_sf26b[roms_buff,]
    # #dim(t2_sf26b)
    # #[1] 161025    325
    # 
    # # 3. use default surface roms_cave
    # t2_sf26b <- t2_sf26b[sroms_cave,]
    # # same dim
    # # 4. use default surface roms_buff
    # t2_sf26 <- t2_sf26b[sroms_buff,]
    # # same dim
    predgrid.full.cell <- readRDS("C:/users/keppele/documents/cemore/analysis/ship_strike/grid/processing/predgrid.full.cells.rds")
    mask.predgrid <- predgrid.full.cell %>% sf::st_union()
    t2_sf26 <- t2_sf2_full[mask.predgrid,]
    # print("plot output")
    # plot(t2_sf26[2])
    
    # data should have 41,288 grid cells
    # if(nrow(t2_sf26) != 41288){
    #   out.msg <- paste0(as.symbol(t2_sf26), " nrows = ", nrow(get(obj_name)),
    #                     ". nrows not equal to 13,377,312...wrangle to long format (or somethinig else) failed.")
    #   stop(out.msg)
    # }
    
    # assign column names as year_month
    # EK edit:
    names(t2_sf26)[1:(ncol(t2_sf26) - 1)] <- c("grid.id", cnames[1:(ncol(t2_sf26) - 2)])
    # names(t2_sf26)[which(!names(t2_sf26) %in% c("x", "y"))] <- c(cnames, "geometry")#[1:(ncol(temp) - 1)]
    
    # covert to long format data - Don't do long format as it is too big
    # t3_sf26 <- t2_sf26 %>%
    #   tidyr::pivot_longer(cols = !last_col(), cols_vary = "slowest", names_to = "date", values_to = "value")  %>%
    #   mutate(year = substr(date, 1, 4),
    #          month = substr(date, 6, 7)) %>%
    #   dplyr::select(-date) %>%
    #   relocate(value, .after = last_col()) %>%
    #   relocate(geometry, .after = last_col())
    
    # round to 6 decimal places to reduce file size
    # t3_sf26[, "value"] <- t3_sf26$value %>% # for long format
    #   round(digits = 6)
    # EK edit: 
    # t3_sf26 <- t2_sf26 %>%
    #   sf::st_drop_geometry() %>%
    #   round(digits = 6) %>%
    #   sf::st_as_sf(geometry = sf::st_geometry(t2_sf26))
    t3_sf26 <- t2_sf26 %>% dplyr::mutate_if(is.numeric, round, 6)
    
    # assign pacea class
    class(t3_sf26) <- c("pacea_st", "sf", "tbl_df", "tbl", "data.frame")
    
    # assign units attribute
    attr(t3_sf26, "units") <- jvars_table[which(jvars_table[, 1] == j), 3]
    
    attr(t3_sf26, "bccm_full") <- TRUE  # To then use to automatically
    # extend the plotting
    
    # name file and write data
    tj <- jvars_table[which(jvars_table[, 1] == j), 2]
    if(ti == "zInt"){
      obj_name <- paste("bccm", tj, "full", sep = "_")
    } else {
      # obj_name <- paste("bccm", ti, tj, "full", sep = "_")
      obj_name <- paste("bccm", ti, tj, "full", sep = "_")
    }
    
    filename <- paste0(pacea_data_dir,
                       obj_name,
                       "_",
                       version,
                       ".rds")
    
    assign(obj_name, t3_sf26)
    
    # Doesn't actually save as .rds file, but sticking with Travis's
    # conventions.
    
    ## SAVE NOT WORKING - SO JOIN TO 2024 DATA - THOSE ORIGINAL RDS'S I CREATED IN FEB ARE ALSO BROKEN, SO USE THE PACEA LOADING BELOW
    do.call("save", list(as.name(obj_name), file = filename, compress = "xz"))
    
    # filesize is now 150Mb for 1993-2024 (up from 120mb). Ugh. 4x the existing ones., took 2 hours to process (TODO
    # close .nc files like Andrea said). sum(is.na(...)) is 0. So efficiently
    # saved.
    
    end <- Sys.time()
    jtime <- end-start
    print(jtime)
    names(jtime) <- paste(ti, tj, sep="_")
    proctimes <- c(proctimes, jtime)
    
    # remove files
    rm(dat, dat_sf, tdat_sf,
       # roms_cave, roms_buff,
       # output2, output6,
       # t2_sf2, t2_sf6,
       t2_sf26,
       output2_full, t2_sf2_full,
       # t2_sf26a, t2_sf26b, 
       t3_sf26,
       nc_var, nc_varmat)
    # rm(list = obj_name)
    gc()
  }
  ncdf4::nc_close(nc_dat)
}

parallel::stopCluster(cl = my_cluster)


################################################
# Rename
################################################
path<-           file.path("C:/users/keppele/documents/github/PACea/pacea-data/data-bccm-full/")
# path<-file.path("C:/users/keppele/documents/github/PACea/pacea-data/")
new.folder.name<-file.path("C:/users/keppele/documents/github/PACea/pacea-data/data-bccm-full/")
# new.folder.name<-paste("C:/Users/keppele/AppData/Local/pacea/Cache/bccm_full/")

old <- list.files(path, include.dirs = FALSE, recursive = TRUE, full.names = TRUE, pattern = "\\.rds")
oldfiles <-list.files(path,include.dirs = FALSE, recursive = TRUE, full.names = FALSE, pattern = "\\.rds")
head(old)
head(oldfiles)

##Create the list of new names
new.files<-paste(gsub("bccm_100mtoBot", "bccm_avg100mtoBot", oldfiles), sep="")
head(new.files)

new <- paste(new.folder.name, new.files,sep="/")
head(new)

##Run##Run##Run rename from old to new. Warning: you cannot undo this!
file.rename(old, new) #may take a while with thousands of recordings, don't close R.
# file.copy(old, new.files) #may take a while with thousands of recordings, don't close R.


################################################
# Loop through and combine
################################################
path2024 <-           file.path("C:/users/keppele/documents/github/PACea/pacea-data/data-bccm-full2024/")
path2025 <-           file.path("C:/users/keppele/documents/github/PACea/pacea-data/data-bccm-full/")


# new.folder.name<-file.path("C:/users/keppele/documents/github/PACea/pacea-data/data-bccm-full/")
# new.folder.name<-paste("C:/Users/keppele/AppData/Local/pacea/Cache/bccm_full/")

old <- list.files(path2024, include.dirs = FALSE, recursive = TRUE, full.names = TRUE, pattern = "\\.rds")
x <- old[[1]]
x
x <- tempfile("pacea-data/data-bccm-full2024/bccm_avg0to40m_oxygen_full_01", fileext = ".rds")
y <- readRDS(x)
getwd()
y <- readRDS(file = "C:/users/keppele/documents/github/pacea/pacea-data/data-bccm-full2024/bccm_avg0to40m_oxygen_full_01.rds")


oldfiles <-list.files(path,include.dirs = FALSE, recursive = TRUE, full.names = FALSE, pattern = "\\.rds")
head(old)
head(oldfiles)

##Create the list of new names
new.files<-paste(gsub("bccm_100mtoBot", "bccm_avg100mtoBot", oldfiles), sep="")
head(new.files)

new <- paste(new.folder.name, new.files,sep="/")
head(new)

##Run##Run##Run rename from old to new. Warning: you cannot undo this!
file.rename(old, new) #may take a while with thousands of recordings, don't close R.
# file.copy(old, new.files) #may take a while with thousands of recordings, don't close R.

################################################
################################################
# Move to AppData folder
################################################
path<-file.path("C:/users/keppele/documents/github/PACea/pacea-data/data-bccm-full/")
new.folder.name<-paste("C:/Users/keppele/AppData/Local/pacea/Cache/bccm_full/")

old <- list.files(path, include.dirs = FALSE, recursive = TRUE, full.names = TRUE, pattern = "\\.rds")
oldfiles <-list.files(path,include.dirs = FALSE, recursive = TRUE, full.names = FALSE, pattern = "\\.rds")
head(old)
head(oldfiles)

##Create the list of new names
new.files<-paste(new.folder.name,
                 # gsub("04", "01", 
                 oldfiles#)
                 , sep="")

head(new.files)

# new <- paste(path,new.files,sep="/")

##Run rename from old to new. Warning: you cannot undo this!
# file.rename(old, new) #may take a while with thousands of recordings, don't close R.
file.copy(old, new.files) #may take a while with thousands of recordings, don't close R.

################################################
pp        <- bccm_primaryproduction_full() %>% 
  left_join(st_drop_geometry(bccm_primaryproduction_full))

ph        <- bccm_phytoplankton_full() %>% 
  left_join(st_drop_geometry(bccm_phytoplankton_full))

o2.0.40   <- bccm_avg0to40m_oxygen_full() %>% 
  left_join(st_drop_geometry(bccm_avg0to40m_oxygen_full))
# pH - H in object name needs to be capitalized ;) EK edit 2025
ph.0.40   <- bccm_avg0to40m_ph_full() %>% 
  left_join(st_drop_geometry(`bccm_avg0to40m_pH_full`))
sa.0.40   <- bccm_avg0to40m_salinity_full() %>% 
  left_join(st_drop_geometry(bccm_avg0to40m_salinity_full))
tm.0.40   <- bccm_avg0to40m_temperature_full() %>% 
  left_join(st_drop_geometry(bccm_avg0to40m_temperature_full))

o2.40.100 <- bccm_avg40to100m_oxygen_full() %>% 
  left_join(st_drop_geometry(bccm_avg40to100m_oxygen_full))
ph.40.100 <- bccm_avg40to100m_ph_full() %>% 
  left_join(st_drop_geometry(bccm_avg40to100m_pH_full))
sa.40.100 <- bccm_avg40to100m_salinity_full() %>% 
  left_join(st_drop_geometry(bccm_avg40to100m_salinity_full))
tm.40.100 <- bccm_avg40to100m_temperature_full() %>% 
  left_join(st_drop_geometry(bccm_avg40to100m_temperature_full))

o2.100.b  <- bccm_avg100mtoBot_oxygen_full() %>% 
  left_join(st_drop_geometry(bccm_avg100mtoBot_oxygen_full))
ph.100.b  <- bccm_avg100mtoBot_ph_full() %>% 
  left_join(st_drop_geometry(bccm_avg100mtoBot_pH_full))
sa.100.b  <- bccm_avg100mtoBot_salinity_full() %>% 
  left_join(st_drop_geometry(bccm_avg100mtoBot_salinity_full))
tm.100.b  <- bccm_avg100mtoBot_temperature_full() %>% 
  left_join(st_drop_geometry(bccm_avg100mtoBot_temperature_full))

o2.b      <- bccm_bottom_oxygen_full() %>% 
  left_join(st_drop_geometry(bccm_bottom_oxygen_full))
ph.b      <- bccm_bottom_ph_full() %>% 
  left_join(st_drop_geometry(bccm_bottom_pH_full))
sa.b      <- bccm_bottom_salinity_full() %>% 
  left_join(st_drop_geometry(bccm_bottom_salinity_full))
tm.b      <- bccm_bottom_temperature_full() %>% 
  left_join(st_drop_geometry(bccm_bottom_temperature_full))

o2.s      <- bccm_surface_oxygen_full() %>% 
  left_join(st_drop_geometry(bccm_surface_oxygen_full))
ph.s      <- bccm_surface_ph_full() %>% 
  left_join(st_drop_geometry(bccm_surface_pH_full))
sa.s      <- bccm_surface_salinity_full() %>% 
  left_join(st_drop_geometry(bccm_surface_salinity_full))
tm.s      <- bccm_surface_temperature_full() %>% 
  left_join(st_drop_geometry(bccm_surface_temperature_full))

save(
  pp       ,
  ph       ,
  o2.0.40  ,
  ph.0.40  ,
  sa.0.40  ,
  tm.0.40  ,
  o2.40.100,
  ph.40.100,
  sa.40.100,
  tm.40.100,
  o2.100.b ,
  ph.100.b ,
  sa.100.b ,
  tm.100.b ,
  o2.b     ,
  ph.b     ,
  sa.b     ,
  tm.b     ,
  o2.s     ,
  ph.s     ,
  sa.s     ,
  tm.s     , file = "C:/users/keppele/documents/cemore/analysis/ship_strike/data/pacea2025.Rdata")
names(pp1)
nrow(pp1) # 1768 x 386

ggplot() +
  geom_sf(data = pp1, aes(fill = `2024_12`))
# 
# pp1 <- bccm_primaryproduction_full(version = "01")
# names(pp1)
# pp2 <- readRDS("pacea-data/data-bccm-full/bccm_primaryproduction_full_01.rds")
# pp2 <- readRDS("pacea-data/data-bccm-full/bccm_surface_temperature_full_02.rds")
