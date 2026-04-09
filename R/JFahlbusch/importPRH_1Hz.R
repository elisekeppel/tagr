#### Import PRH Overview ####
# This script imports the 1Hz PRH (exported from Matlab), Dive and GPS data for
# all deployments in a specified folder.
# 
# James Fahlbusch
# Cascadia Research Collective
# Version 20250430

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
pkgTest("lubridate")

# for the BW data
pkgTest("geosphere")
pkgTest("fossil")
pkgTest("move")
pkgTest("R.matlab")
pkgTest("openxlsx")
pkgTest("signal")
pkgTest("oce") # for moon Angle calculation

# Finds Sunrise and sunset times
# install.packages("maptools") - nope
# devtools::install_github("ropensci/maptools") - nope
# https://stackoverflow.com/questions/77511849/i-have-obtained-some-error-trying-to-install-maptools-in-rstudio
# install.packages("maptools", repos = "https://packagemanager.posit.co/cran/2023-10-13") - yup (deprecated 2023)

source("./R/JFahlbusch/find_Astronomical.R")
# Finds Point to Point metrics
source("./R/JFahlbusch/pt2pt_fxns.R")
# Finds Vertical Velocity
source("./R/JFahlbusch/tagtools_fxns.R")
# pkgTest("metR") # note: getNOAA.bathy was not working, but an alternate version on github is used here
source('./R/JFahlbusch/getNOAAbathy.R')
source('./R/JFahlbusch/find_dives2.R')

#### Global Variables ####
# This assumes all deployments are in GMT -7 timezone
# If that is not true, you need to use a table to pull the offset by ID
tzOffset <- 'Etc/GMT+7' 
# Default CRS for Lat/Long data
lat_longCRS <- "+proj=longlat +ellps=WGS84 +datum=WGS84 +no_defs"
# Find locations withinTime minutes (15) of the start of the dive
# Selects the nearest to the start of a dive
withinTime <- 15 # number of minutes +- to search for locations
# Depth in meters to be considered a dive
minDiveDepth <- 5 

#### Process PRH & GPS Data ####

# Select a file in the folder containing the cetacean data
# Some alternatives for getting the directory path and filenames for our folder of tag data.
#filename <- file.choose() 
# filename <- "./Data_Raw/MnData/Mn240913-TDR20 1Hzprh.mat"
# pathChoice <- dirname(filename) 
pathChoice <- "./data/DataRaw/MnData"
# This imports all PRH files in the directory chosen
filenames <- list.files(path = pathChoice, pattern = "* 1Hzprh.mat", 
                        all.files = FALSE, full.names = TRUE, recursive = FALSE, ignore.case = TRUE)

# Create an empty dataframe to hold all the 1 hz data for all animals
dataset1hz = data.frame() 
# Create an empty dataframe to hold all the dive data for all animals
diveDataset = data.frame() 
# Create an empty dataframe to hold all the location data for all animals
locDataset = data.frame() 

# Iteratively import files from each deployment and create columns for sorting and processing.
for(i in 1:length(filenames)) {
  # Determine deployment ID from filename (used throughout)
  depid <- str_split(basename(filenames[i])," 1Hzprh.mat")[[1]][1]
  cat(paste0("\nProcessing: ",  depid)) 
  ## Import 1Hz prh exported from matlab ## 
  prh1hzData <- readMat(filenames[i]) 
  prh1hzData_DF <- data.frame(p=prh1hzData$p,DN=prh1hzData$DN,
                              LL=prh1hzData$Light,Temp=prh1hzData$T,
                              pitch = prh1hzData$pitch,roll=prh1hzData$roll,
                              head = prh1hzData$head, speedJJ = prh1hzData$speedJJ,
                              speedFn = prh1hzData$speedFN,
                              tagon = prh1hzData$tagon)
  prh1hzData_DF$pitch <- prh1hzData_DF$pitch*(180/pi) # Convert pitch to degrees
  prh1hzData_DF$roll <- prh1hzData_DF$roll*(180/pi) # Convert roll to degrees
  prh1hzData_DF$depid <- depid 
  prh1hzData_DF$tzOffset <- tzOffset
  
  # Create proper datetime fields (dttz is the datetime in local time)
  ## print fractional seconds
  options(digits.secs=2)
  prh1hzData_DF$dttz <- round_date(as.POSIXct((prh1hzData_DF$DN - 719529)*86400, origin = "1970-01-01", tz = 'GMT'),unit="second")
  prh1hzData_DF$dttz <- force_tz(prh1hzData_DF$dttz, tzOffset)
  # make a UTC Datetime column
  prh1hzData_DF$dt <- prh1hzData_DF$dttz
  attr(prh1hzData_DF$dt, "tzone") <- "GMT" # Set TZ to GMT
  # Reorder the columns
  prh1hzData_DF <- prh1hzData_DF %>% dplyr::select(depid, dttz,dt, everything(),-DN)
  # determine Tagon and Tagoff times (GMT) based on the sensor data
  tagon <- min(prh1hzData_DF$dttz[prh1hzData_DF$tagon==1])
  tagoff <- max(prh1hzData_DF$dttz[prh1hzData_DF$tagon==1])
  cat(paste0("\nTagon: ",  tagon))
  cat(paste0("\nTagoff: ",  tagoff))
  cat(paste0("\nDuration: ", round(difftime(tagoff,tagon,tz=tzOffset,units = "hours"),2)," hours"  ))
  
  # Check to see if a corrected depth was included in the prhfile
  if(exists("Depth",prh1hzData)){
    prh1hzData_DF$p_Orig <- prh1hzData_DF$p
    pnew <- data.frame(p=prh1hzData$Depth)
    prh1hzData_DF$p <- round(pnew$p,1)
    rm(pnew)
  }
  # Filter 1Hz data to  Tag_on Period (and remove trailing NaN's at the end)
  prh1hzData_DF <- prh1hzData_DF[prh1hzData_DF$tagon == 1 & !is.nan(prh1hzData_DF$p),]
  
  ## Dives and Surfacings (dives > minDiveDepth meters) ##
  # find_dives in tagtools returns 4 values per dive
  # startI, endI, maxDepth, maxDepthI
  dives <- find_dives2(p = prh1hzData_DF$p, mindepth =  minDiveDepth,sampling_rate = 1, 
                       surface = 2.5, findall = TRUE)
  # dives <- do.call(cbind.data.frame, prh1hzData$dives)
  colnames(dives) <- c('startI', 'endI', 'maxDepth', 'maxDepthI')
  # check that dive start is after previous dive end
  dives <- dives %>% 
    mutate(swap = if_else(endI > lead(startI),1,0 ),
           startInew  = if_else(lag(swap)==1,lag(endI), startI),
           endInew = if_else(swap == 1,lead(startI),endI))
  dives$startInew[1] = dives$startI[1]
  dives$endInew[length(dives$startI)] = dives$endI[length(dives$startI)]
  dives <- dives %>% 
    mutate(startI = startInew,
           endI = endInew) %>% 
    dplyr::select(-swap,-startInew,-endInew)
  
  #determine datetime of dives
  dives$dtStart <- prh1hzData_DF$dt[dives$startI]
  dives$dtEnd <- prh1hzData_DF$dt[dives$endI]
  dives$dttzStart <- prh1hzData_DF$dttz[dives$startI]
  dives$dttzEnd <- prh1hzData_DF$dttz[dives$endI]
  dives$DiveNum <- seq.int(nrow(dives))
  dives <- dives %>% 
    # dive duration in min
    mutate(dive_Duration = (endI-startI)/60,
           depid = depid) 
  
  # Surfacings are the periods between the end of a dive and the start of the next
  # startI, endI (NOTE: these are post-dive surfacings)
  # surfs <- as.data.frame(prh1hzData$surfs)
  # colnames(surfs) <- c('surf_startI', 'surf_endI')
  # # depending on tag type, pre-deployment time may be identified as a surfacing
  # if(length(surfs$surf_startI)>length(dives$DiveNum)){
  #   surfs <- surfs[-c(1),]
  # }
  surfs <- data.frame('surf_startI' = dives$endI,
                      'surf_endI' = c(dives$startI[2:length(dives$startI)], NA))
  # surfs <- surfs %>% 
  #   mutate(same = if_else(endI == lead(startI),1,0 )
  #   )
  surfs <- surfs %>% 
    mutate(surf_Duration = (surf_endI-surf_startI)/60) # surface duration in min
  # determine datetime of surfacings
  surfs$surf_dtStart <- prh1hzData_DF$dt[surfs$surf_startI]
  surfs$surf_dtEnd <- prh1hzData_DF$dt[surfs$surf_endI]
  surfs$surf_DiveNum <- seq.int(nrow(surfs))
  # join Surface interval to dives
  dives <- left_join(dives,surfs, by = c("DiveNum"= "surf_DiveNum"))
  # Reorder the columns
  dives <- dives %>% dplyr::select(depid, DiveNum, everything())
  
  ## Import Movement Data ##
  # Note: The location nearest to the dive start time is selected,
  # but the search time for positions is 10 min, meaning some locations
  # could be associated with multiple dives. 10 min seems to be a reasonable span
  fnLocs <- list.files(
    path = pathChoice,
    pattern = paste0("^", depid, ".*", "SDAFilter", ".*\\.csv$"),
    full.names = TRUE
  )
  ## Import GPS data ##
  whaleLocs <- suppressMessages(
    suppressWarnings(
      read_csv(fnLocs,col_types=cols(col_double(),DateTimeUTC = col_datetime(format = ""),
                                     Lat = col_double(),Long = col_double(),lc = col_double()))))
  # check that dt imported properly to GMT time
  if(is.null(attr(whaleLocs$DateTimeUTC, "tzone"))){
    whaleLocs$DateTimeUTC <- as.POSIXct(strptime(whaleLocs$DateTimeUTC,format="%m/%d/%Y %H:%M:%S"), tz = 'GMT')
  }
  # Make a UTC datetime column
  whaleLocs$dt <- whaleLocs$DateTimeUTC %>% round_date(unit="second")
  # attr(whaleLocs$dt, "tzone")
  # make a Local Datetime column
  whaleLocs$dttz <- whaleLocs$dt
  attr(whaleLocs$dttz, "tzone") <- tzOffset # Set TZ to Local Time
  whaleLocs <- whaleLocs %>% dplyr::filter(!is.na(Lat))
  whaleLocs$locNum <- seq(1:length(whaleLocs$dttz)) # create a column for joining Later
  whaleLocs$depid <- depid # add deployment ID
  whaleLocs$tzOffset <- tzOffset
  # Reorder the columns
  whaleLocs <- whaleLocs %>% dplyr::select(depid, locNum,dttz,dt,tzOffset, Lat,Long)
  
  # filter to include positions that overlap with dive data (tagonT, tagoffT)
  whaleLocs <- whaleLocs %>% 
    dplyr::filter(dttz >= tagon - minutes(withinTime),
                  dttz <= tagoff + minutes(withinTime))
  ## Calculate time differences between locations (lead and lag)
  whaleLocs <- whaleLocs %>% 
    arrange(dttz) %>% 
    # time difference between consecutive points
    mutate(time_Diff_lag = as.numeric(pt2pt.back.duration(dttz,output.units='mins')),
           time_Diff_lead = as.numeric(pt2pt.duration(dttz,output.units='mins')))
  
  # Reorder the columns
  whaleLocs <- whaleLocs %>% dplyr::select(depid, locNum,dttz, everything())
  
  # Attach Location data to Dives
  # Attach GPS Data to Dives
  dives$Lat <- NA
  dives$Long <- NA
  dives$locNum <- NA # To be used later as a unique identifier
  dives$locClosest <- NA # Nearest location number
  dives$locTimeDif <- NA # Time diff in minutes to the nearest location
  dives$knownPosGap <- NA # Gap between lead and lag positions
  
  # Find locations withinTime minutes (15) of the start of the dive
  # Note: Can be before or after start of dive (since positions can occur on Initial surfacing
  # as well and terminal dives)
  for(k in 1:dim(dives)[1]){
    temp<- whaleLocs %>% 
      # filter locations withinTime min, before the start of the dive
      dplyr::filter(dives$dtStart[k] >= min(whaleLocs$dt),
                    abs(difftime(dives$dtStart[k],
                                 whaleLocs$dt, units = "secs")) <= (60*withinTime)) %>% 
      
      # calculate the time difference and arrange smallest first
      mutate(tDif = abs(as.numeric(difftime(dives$dtStart[k], .$dt, units = "secs")/60))) %>% 
      arrange(tDif) 
    if(dim(temp)[1] != 0){
      # select the location nearest to the dive start time
      dives$Lat[k] <- temp$Lat[1]
      dives$Long[k] <- temp$Long[1]
      dives$locNum[k] <- as.character(temp$locNum[1])
      dives$locClosest[k] <- as.character(temp$locNum[1])
      dives$locTimeDif[k] <- temp$tDif[1]
      if(dives$dtStart[k] > temp$dt[1]){
        dives$knownPosGap[k] <- temp$time_Diff_lead[1]
      }else{
        dives$knownPosGap[k] <- temp$time_Diff_lag[1]
      }
      
    }
  }
  rm(k)
  dives <- dives %>% 
    group_by(locNum) %>% 
    arrange(locTimeDif) %>% 
    mutate(locRep = if_else(n()==1 ,0,1),
           locPriority = seq(1,n(),by=1)) %>% 
    ungroup()   %>% 
    arrange(dttzStart) 
  dives$locRep[is.na(dives$Lat)] <- as.numeric(NA)
  dives$locPriority[is.na(dives$Lat)] <- as.numeric(NA)
  
  # Interpolate between locations that are < withintime minutes apart (i.e. 15min gap)
  if(sum(dives$locRep,na.rm=TRUE)>0 & length(dives$dttzStart[!is.na(dives$locRep) & 
                                                             dives$locRep==1 & 
                                                             dives$locPriority > 1 &
                                                             dives$knownPosGap < withinTime &
                                                             dives$dttzStart > min(whaleLocs$dttz)& 
                                                             dives$dttzStart < max(whaleLocs$dttz)])>0){
    ## Create interpolated locations for missing dives
    #  Note: local time used as the timestamps
    locsMove <- move::move(x=whaleLocs$Long, y=whaleLocs$Lat, time=whaleLocs$dttz, proj=CRS("+proj=longlat +ellps=WGS84 +datum=WGS84 +no_defs"),
                           data=whaleLocs, animal=whaleLocs$depid, sensor='unknown')
    ## Create an interpolated location dataframe using only the time for repeated locations
    #  from the previous step. This means that all of these locations were within (withinTime) minutes
    #   Note: Times must be in between the first and last for the interpolation to work
    #         local time used as the timestamps
    locsInterpolated <- interpolateTime(locsMove,
                                        time = dives$dttzStart[!is.na(dives$locRep) & 
                                                                 dives$locRep==1 & 
                                                                 dives$locPriority > 1 &
                                                                 dives$knownPosGap < withinTime &
                                                                 dives$dttzStart > min(whaleLocs$dttz)& 
                                                                 dives$dttzStart < max(whaleLocs$dttz)],
                                        spaceMethod='greatcircle')
    # plot to make sure it looks ok
    plot(locsMove, col="red",pch=20, main="Interpolated Positions")
    points(locsInterpolated)
    #Convert to Dataframe
    locsInterpolated_DF <- as.data.frame(locsInterpolated)
    locsInterpolated_DF$locNum <- as.character(as.numeric(row.names(locsInterpolated_DF))+.1)
    # Reorder the columns
    locsInterpolated_DF <- locsInterpolated_DF %>% 
      dplyr::select(depid,locNum,timestamps,coords.x1, coords.x2)
    colnames(locsInterpolated_DF) <- c("depid","locNum2","dttzStart","longInt","latInt")
    
    # join and select interpolated position for dives missing a location
    dives <- dives %>% 
      left_join(dplyr::select(locsInterpolated_DF,depid,locNum2,dttzStart,latInt,longInt),by=c("depid","dttzStart")) %>% 
      mutate(Lat = if_else(!is.na(latInt),latInt,Lat),
             Lat = if_else(!is.na(locRep) & locRep==1 & locPriority > 1 & is.na(latInt),as.numeric(NA),Lat),
             Long = if_else(!is.na(longInt),longInt,Long),
             Long = if_else(!is.na(locRep) & locRep==1 & locPriority >1 & is.na(longInt),as.numeric(NA),Long),
             locNum = if_else(is.na(locNum2),locNum,paste0(locNum,".",as.character(locPriority)))) %>% 
      dplyr::select(-longInt, -latInt,-locNum2) 
    
    rm(locsInterpolated, locsInterpolated_DF)
  }
  
  # This cleans up Lat/Longs for cases that do not have any interpolation
  dives <- dives %>% 
    mutate(Lat = if_else(!is.na(locRep) & locRep==1 & locPriority > 1 & !str_detect(locNum,'\\.'),as.numeric(NA),Lat),
           Long = if_else(!is.na(locRep) & locRep==1 & locPriority >1 & !str_detect(locNum,'\\.'),as.numeric(NA),Long)) %>% 
    dplyr::select(-locRep)
  dives$locNum[is.na(dives$Lat)] <- as.character(NA)
  # red plot should look like the deployment map (grey)
  # some segments will be missing because dives are a subset (>10m)
  plot(whaleLocs$Long,whaleLocs$Lat, col="grey",type="l",
       ylim=c(min(whaleLocs$Lat),max(whaleLocs$Lat)), 
       xlim=c(min(whaleLocs$Long),max(whaleLocs$Long)),
       xlab="Longitude",ylab="Latitude")
  points(dives$Long,dives$Lat,col="red",pch = 20)
  cat(paste0("\n# Dives: ",  length(dives$depid))) 
  cat(paste0("\n# With Locations: ",  sum(!is.na(dives$Lat)))) 
  cat(paste0("\n# Interpolated Positions (< ", withinTime, " mins of 2 known pos): ",  sum(!is.na(dives$Lat)&str_detect(dives$locNum,'\\.')))) 
  
  # Add interpolated locations to locDataset
  locsInt <- dives %>% 
    dplyr::filter(!is.na(dives$Lat)&str_detect(dives$locNum,'\\.')) %>% 
    mutate( tzOffset = tzOffset, time_Diff_lag = NA, time_Diff_lead=NA, Source = "Interpolated") %>% 
    dplyr::select(depid,locNum, dttz=dttzStart,dt=dtStart, tzOffset, Lat, Long,time_Diff_lag, time_Diff_lead, Source)
  whaleLocs <- whaleLocs %>% 
    mutate(Source = "GPS") %>% 
    rbind(locsInt) %>% 
    arrange(dttz)
  
  ## Calculate Distance and Speed Metrics (only for dives with locations)
  diveDistMetrics <- dives %>% 
    dplyr::filter(!is.na(locNum)) %>% 
    # differences between consecutive points (backward)
    mutate(diveTimeDif_locs = pt2pt.back.duration(dttzStart,output.units='mins'),
           diveDist_locs = pt2pt.back.distance(Lat,Long)/1000, # Dist in KM
           diveSPD_locs = pt2pt.speed(diveDist_locs,diveTimeDif_locs/60), # KM/hr
           diveDIR_locs = pt2pt.back.direction(Lat,Long)) # degrees
  # join metrics to dives
  dives <- left_join(dives,dplyr::select(diveDistMetrics,DiveNum,
                                         diveTimeDif_locs,diveDist_locs, diveSPD_locs, diveDIR_locs), by = "DiveNum")
  rm(diveDistMetrics)
  
  ## Attach Dive Metrics to Dives
  dives$bottomPhaseStartdttz <- as.POSIXct(NA)
  dives$bottomPhaseEnddttz <- as.POSIXct(NA)
  dives$bottomPhase <- NA # length in seconds of Bottom Phase of dive
  dives$descentRate <- NA # m/s, start of dive to start of bottom phase
  dives$descentRateSD <- NA
  dives$descentPitch <- NA # degrees, mean pitch for descent period
  dives$descentPitchSM <- NA # degrees, mean smoothed pitch for descent period
  dives$ascentRate <- NA # m/s, end of bottom phase to end of dive
  dives$ascentRateSD <- NA
  dives$ascentPitch <- NA # degrees, mean pitch for ascent period
  dives$ascentPitchSM <- NA # degrees, mean smoothed pitch for ascent period
  
  # Calculate Bottom Phase and Ascent/Descent Metrics 
  for(k in 1:dim(dives)[1]){
    # Determine Bottom Phase Start and End
    temp <- prh1hzData_DF %>% 
      dplyr::filter(dt >=  dives$dtStart[k] & dt <=  dives$dtEnd[k])
    temp$pSmooth <- RcppRoll::roll_mean(temp$p,n=10,fill = NA)
    temp$pSmoothDif <- c(NA,diff(temp$pSmooth))
    temp$pitchSmooth <- RcppRoll::roll_mean(temp$pitch,n=10,fill = NA)
    botS <- temp %>% 
      dplyr::filter(pSmooth>minDiveDepth,pSmoothDif<0) %>% 
      summarize(botS = first(dttz)) %>% .$botS
    botE <- temp %>% 
      dplyr::filter(pSmooth>minDiveDepth,pSmoothDif>0) %>% 
      summarize(botE = last(dttz)) %>% .$botE
    # plot(temp$dttz,temp$pSmooth)
    # points(botS,10,col="red")
    # points(botE,10,col="blue")
    # ggplot(data=temp)+geom_line(aes(x=dttz,y=-p))+geom_line(aes(x=dttz, y=pitch),color='red')+geom_line(aes(x=dttz, y=pitchSmooth),color='green')
    # Excludes shallow and v shaped dives
    if(!is.na(botS) & !is.na(botE) & botS<botE){
      depRate <- depth_rate(temp$p, 1)
      dives$bottomPhaseStartdttz[k] <- botS
      dives$bottomPhaseEnddttz[k] <- botE
      dives$bottomPhase[k] <- as.numeric(difftime(botE,botS, units = "secs")/60)
      dives$descentRate[k] <- mean(depRate[temp$dttz<botS],na.rm=TRUE)
      dives$descentRateSD[k] <- sd(depRate[temp$dttz<botS],na.rm=TRUE)
      dives$descentPitch[k] <- mean(temp$pitch[temp$dttz<botS],na.rm=TRUE)
      dives$descentPitchSM[k] <- mean(temp$pitchSmooth[temp$dttz<botS],na.rm=TRUE)
      dives$ascentRate[k] <- abs(mean(depRate[temp$dttz>botE],na.rm=TRUE))
      dives$ascentRateSD[k] <- sd(depRate[temp$dttz>botE],na.rm=TRUE)
      dives$ascentPitch[k] <- mean(temp$pitch[temp$dttz>botE],na.rm=TRUE)
      dives$ascentPitchSM[k] <- mean(temp$pitchSmooth[temp$dttz>botE],na.rm=TRUE)
      rm(depRate)
    }
    rm(temp,botS,botE)
  }
  rm(k)
  
  # Save individual data to overall dataset
  if(i==1){
    dataset1hz <- prh1hzData_DF # save the 1Hz data
    diveDataset <- dives # save the dives
    locDataset = whaleLocs
  } else{
    dataset1hz <- rbind(dataset1hz,prh1hzData_DF)
    diveDataset <- rbind(diveDataset,dives)
    locDataset <- rbind(locDataset,whaleLocs)
  } 
  rm( prh1hzData_DF, prh1hzData)
  rm(tagon, tagoff, depid, locsInt)
} 
rm(fnLocs,pathChoice,i, surfs, dives, whaleLocs, filenames,  locsMove)

## Save Intermediate Dataframe s##
# Check for NAs
sapply(diveDataset, function(x) sum(is.na(x)))
## Save diveDataset to reload later
## Note: This dataframe has all dives, not just those with Locations
save(diveDataset,file=paste0("./data/Data_Processed/diveDataset.RData"))
## Save dataset1hz for Cast processing 
save(dataset1hz, file=paste0("./data/Data_Processed/dataset1hz.RData"))
## Save locDataset
save(locDataset, file=paste0("./data/Data_Processed/locDataset.RData"))



#### Create Hourly Data ####
# This hourly dataset is used for calculation of solar and lunar elevation since some animals 
#  have gaps in GPS data. A yearday mean Lat/Long is used for Solar and Lunar. 

SummaryDataset <- data.frame()
# Iteratively import files from each deployment and create columns for sorting and processing.
for(i in 1:length(unique(diveDataset$depid))) {
  whaleLocs <- diveDataset %>% dplyr::filter(depid == unique(diveDataset$depid)[i])
  # determine deployment ID from filename (used throughout)
  depid <- unique(diveDataset$depid)[i]
  cat(paste0("\nProcessing: ",  depid))
  ## Add binning variables (in local time)
  whaleLocs$yday = yday(whaleLocs$dttzStart)
  whaleLocs$hr = hour(whaleLocs$dttzStart)
  ## Summarize Movement by hour
  whaleLocsSum <- whaleLocs %>% 
    mutate(hour_Bucket = floor_date(whaleLocs$dttzStart,unit="hour")) %>% 
    group_by(yday, hr) %>% 
    summarize(numDives = n(),
              numPositions = sum(!is.na(Lat)),
              meanLat = if_else(sum(!is.na(Lat))==0,as.numeric(NA),mean(Lat, na.rm=TRUE)),
              meanLong = if_else(sum(!is.na(Lat))==0,as.numeric(NA),mean(Long, na.rm=TRUE)),
              .groups = "drop")
  # Find beginning and end times of deployment (Local Time)
  startHour <- min(floor_date(whaleLocs$dttzStart,unit="hour"))
  endHour <- max(floor_date(whaleLocs$dttzStart, unit="hour"))
  ## Create a dataframe of all hours (including those without lunges or locations)
  hr_local <- seq(startHour,endHour,by = "1 hours")
  allHours <- as.data.frame(hr_local)
  allHours$hr <- hour(allHours$hr_local)
  allHours$yday <- yday(allHours$hr_local)
  allHours$depid <- depid
  allHours$tzOffset <- tzOffset
  # make a UTC Datetime column
  allHours$hr_UTC <- allHours$hr_local
  attr(allHours$hr_UTC, "tzone") <- "GMT" # Set TZ to Local
  # Reorder the columns
  allHours <- allHours %>% dplyr::select(depid, hr_local,hr_UTC, everything())
  ## Join data 
  allHours <- left_join(allHours,whaleLocsSum, by = c("yday", "hr"))
  if(sum(is.na(allHours$meanLat))>0){
    # only interpolate from known locations
    whaleLocsSub <- whaleLocs %>% dplyr::filter(!is.na(Lat))
    ## Create interpolated locations for missing hours
    #  Note: local time used as the timestamps
    locsMove <- move(x=whaleLocsSub$Long, y=whaleLocsSub$Lat, time=whaleLocsSub$dttzStart, proj=CRS("+proj=longlat +ellps=WGS84 +datum=WGS84"),
                     data=whaleLocsSub, animal=whaleLocsSub$depid, sensor='unknown')
    ## Create an interpolated location dataframe with 30 minute intervals
    #   Note: Times must be in between the first and last for the interpolation to work
    #         local time used as the timestamps
    locsInterpolated <- interpolateTime(locsMove, 
                                        time = seq(min(ceiling_date(whaleLocsSub$dttzStart,unit="hour"))+1800, 
                                                   max(floor_date(whaleLocsSub$dttzStart, unit="hour"))-1800, by = "1 hour"), 
                                        spaceMethod='greatcircle')
    locsInterpolated_DF <- as.data.frame(locsInterpolated)
    locsInterpolated_DF$hr <- hour(locsInterpolated_DF$timestamps)
    locsInterpolated_DF$yday <- yday(locsInterpolated_DF$timestamps)
    # Reorder the columns
    locsInterpolated_DF <- locsInterpolated_DF %>% dplyr::select(depid,timestamps, yday, hr,coords.x1, coords.x2)
    colnames(locsInterpolated_DF) <- c("depid","dttzStart", "yday","hr","Long","Lat")
    # plot to make sure it looks ok
    plot(locsMove, col="red",pch=20)
    points(locsInterpolated)
    
    # join and select interpolated position for hours missing a location
    allHours <- allHours %>% 
      left_join(dplyr::select(locsInterpolated_DF,depid, yday,hr,Lat,Long),by=c("depid","yday","hr")) %>% 
      mutate(meanLat = if_else(is.na(meanLat),Lat,meanLat),
             meanLong = if_else(is.na(meanLong),Long,meanLong)) %>% 
      dplyr::select(-Long, -Lat)
    
    rm(locsInterpolated, locsInterpolated_DF, whaleLocsSub, locsMove)
  }
  ## Simple movement stats
  dailySummary <- allHours %>% 
    group_by(yday) %>%
    summarize(ydayMeanLat = mean(meanLat,na.rm=TRUE),
              ydayMeanLong = mean(meanLong,na.rm=TRUE)) %>% 
    # If there are no positions, use the previous day's mean
    # There were only 2 days missing from dataset, alternative is to use dep mean
    mutate(ydayMeanLat = if_else(is.nan(ydayMeanLat)| is.na(ydayMeanLat),lag(ydayMeanLat),ydayMeanLat),
           ydayMeanLong = if_else(is.nan(ydayMeanLong)| is.na(ydayMeanLong),lag(ydayMeanLong),ydayMeanLong),
           ydayMeanLat = if_else(is.nan(ydayMeanLat)| is.na(ydayMeanLat),last(ydayMeanLat[!is.nan(ydayMeanLat)]),ydayMeanLat),
           ydayMeanLong = if_else(is.nan(ydayMeanLong)| is.na(ydayMeanLong),last(ydayMeanLong[!is.nan(ydayMeanLong)]),ydayMeanLong))
  
  # Get mean daily location for Sunrise/Sunset Calculation
  allHours <- left_join(allHours,
                        dplyr::select(dailySummary, yday, ydayMeanLat, ydayMeanLong),
                        by = 'yday' )
  
  #Find Sunrise and sunset times
  astro_data <- find_Astronomical(allHours$ydayMeanLong,
                                  allHours$ydayMeanLat,
                                  allHours$hr_local)
  
  allHours <- left_join(allHours,dplyr::select(astro_data,-long,-lat,-solarnoon), 
                        by = c('hr_local' ="dttz"))
  rm(astro_data)
  
  ma <- oce::moonAngle(allHours$hr_UTC, longitude = allHours$ydayMeanLong, latitude = allHours$ydayMeanLat, useRefraction = TRUE)
  allHours$moonAltitude <- ma$altitude
  allHours$moonFraction <- ma$illuminatedFraction
  #  The fractional part of which is 0 for new moon, 1/4 for first quarter, 1/2 for full moon, and 3/4 for last quarter.
  allHours$moonPhase <- ma$phase- floor(ma$phase)
  allHours$moonDiameterDEG <- ma$diameter
  allHours$moonDistanceKM <- ma$distance
  
  # Save individual data to overall dataset
  if(i==1){
    SummaryDataset <- allHours
  } else{
    SummaryDataset <- rbind(SummaryDataset,allHours)
  } 
  rm(whaleLocs, whaleLocsSum, allHours)
  rm(depid,startHour,endHour,hr_local, ma, dailySummary)
}

# Create Cycle and Period for grouping
SummaryDataset <- SummaryDataset %>%
  arrange(depid, hr_local) %>%    
  group_by(depid) %>% 
  mutate(period =  cumsum(replace_na(lag(astronomical) != astronomical, 1)),
         periodDN =  cumsum(replace_na(lag(night) != night, 1)),
         cycle = floor((period-1) / 4)+1,
         cycleDN = floor((periodDN-1) / 2)+1) %>% 
  ungroup()
## Save Summary
save(SummaryDataset, file="./data/Data_Processed/SummaryDataset.RData")

#### Solar and Lunar ####
## Add solar and Lunar data to Dive and Location datasets
# For Dives we use a mean location for each yday (calculated above) since not all dives have a location

diveDataset_Astro <- diveDataset %>% 
  mutate(hr = hour(dttzStart),
         yday = yday(dttzStart)) %>% 
  left_join(dplyr::select(SummaryDataset,depid,yday,hr,meanLat,meanLong, ydayMeanLat,ydayMeanLong), 
            by = c("depid", "yday", "hr") )


#Find Sunrise and sunset times
astro_dataD <- find_Astronomical(diveDataset_Astro$ydayMeanLong[!is.na(diveDataset_Astro$ydayMeanLong)],
                                 diveDataset_Astro$ydayMeanLat[!is.na(diveDataset_Astro$ydayMeanLong)],
                                 diveDataset_Astro$dttzStart[!is.na(diveDataset_Astro$ydayMeanLong)])
astro_dataLocs <- find_Astronomical(locDataset$Long,locDataset$Lat,locDataset$dttz)

# Add solar data to Dives/Locs
diveDataset_Astro <- left_join(diveDataset_Astro,astro_dataD, by = c('dttzStart' = 'dttz', 'ydayMeanLong'='long', 'ydayMeanLat'='lat'))
locDataset_Astro <- cbind(locDataset,astro_dataLocs)
##Find Lunar Angle
maD <- oce::moonAngle(diveDataset_Astro$dtStart[!is.na(diveDataset_Astro$ydayMeanLong)], 
                      longitude = diveDataset_Astro$ydayMeanLong[!is.na(diveDataset_Astro$ydayMeanLong)], 
                      latitude = diveDataset_Astro$ydayMeanLat[!is.na(diveDataset_Astro$ydayMeanLat)], useRefraction = TRUE)
maD<-data.frame(depid = diveDataset_Astro$depid[!is.na(diveDataset_Astro$ydayMeanLong)],
                time = maD$time, moonAltitude= maD$altitude,moonFraction = maD$illuminatedFraction,
                moonPhase = maD$phase- floor(maD$phase),moonDiameterDEG = maD$diameter,moonDistanceKM = maD$distance)
maL <- oce::moonAngle(locDataset$dttz, 
                      longitude = locDataset$Long, 
                      latitude = locDataset$Lat, useRefraction = TRUE)
maL<-data.frame(moonAltitude= maL$altitude,moonFraction = maL$illuminatedFraction,
                moonPhase = maL$phase- floor(maL$phase),moonDiameterDEG = maL$diameter,moonDistanceKM = maL$distance)
# Add Lunar data to Dives
diveDataset_Astro <- left_join(diveDataset_Astro,maD, by = c('depid'='depid','dtStart' ="time"))
locDataset_Astro <- cbind(locDataset_Astro,maL)

#cleanup
rm(astro_dataD,astro_dataLocs,maD, maL)

##Save diveDataset_Astro to reload later
save(diveDataset_Astro,file=paste0("./data/Data_Processed/diveDataset_Astro.RData"))
save(locDataset_Astro,file=paste0("./data/Data_Processed/locDataset_Astro"))


#### Process Lunge Data ####
# Note: this will search for all lunge files in a folder, import/process them
# and append them to dives 
# Load the Processed 1 Hz and Dive Data (if not already)
if(!exists("diveDataset_Astro")){
  load(,file="./data/Data_Processed/diveDataset_Astro.RData")
}
if(!exists("dataset1hz")){
  load(file="./data/Data_Processed/dataset1hz.RData")
}

# pathChoice <- dirname(filename) 
pathChoice <- "./data/DataRaw/MnData"
# This imports all PRH files in the directory chosen
filenames <- list.files(path = pathChoice, pattern = "*lunges.mat", 
                        all.files = FALSE, full.names = TRUE, recursive = FALSE, ignore.case = TRUE)
# Create an empty dataframe to hold all the 1 hz data for all animals
lungeDataset = data.frame() 
# Iteratively import files from each deployment and create columns for sorting and processing.
for(i in 1:length(filenames)) {
  # Determine deployment ID from filename (used throughout)
  dep <- str_split(basename(filenames[i]),"lunges.mat")[[1]][1] %>% str_remove("_")
  cat(paste0("\nProcessing: ",  dep)) 
  temp1Hz <- dataset1hz %>% dplyr::filter(.$depid==dep)
  tempDives <- diveDataset_Astro %>% dplyr::filter(.$depid==dep)
  ## Load Lunges ##
  lunges = readMat(filenames[i])
  lungeDT <- round_date(as.POSIXct((lunges$LungeDN - 719529)*86400, origin = "1970-01-01", tz = 'GMT'),unit = "seconds")
  lunge_dttz  <- force_tz(lungeDT,tzone=tzOffset) # Force TZ
  # attr(lunge_dttz, "tzone") #Check tz
  lungeDF <- as.data.frame(lunge_dttz)
  lungeDF$depid <- dep
  lungeDF <- lungeDF %>% dplyr::select(depid,everything())
  lungeDF$lunge_dt <- lungeDF$lunge_dttz
  attr(lungeDF$lunge_dt, "tzone") <- 'GMT'
  lungeDF$lungeDepth <- as.numeric(lunges$LungeDepth)
  lungeDF$lungeC <- lunges$LungeC
  rm(lunge_dttz, lungeDT)
  # add tz_Offset
  lungeDF$tzOffset <- tzOffset
  
  # Filter Lunges
  lungeDF <- lungeDF %>% 
    # Make sere lunges overlap with Aux data (depth,etc)
    dplyr::filter(lunge_dt >= min(temp1Hz$dt), lunge_dt <= max(temp1Hz$dt)) %>% 
    # Select only High-Confidence Lunges Detected
    dplyr::filter(lungeC == 3) %>% 
    dplyr::select(-lungeC) # remove unneeded columns
  # Reorder the columns
  lungeDF <- lungeDF %>% dplyr::select(depid, lunge_dttz,lunge_dt, everything())
  # Find Lunge Temps and LL
  lungeDF$LungeLL <- NA
  lungeDF$LungeTemp <- NA
  lungeDF$LungeLLmax10s <- as.numeric(NA)
  if(str_detect(dep,pattern="TDR")){
    for(ii in 1:length(lungeDF$lunge_dttz)){
      ptemp <- temp1Hz %>% 
        dplyr::filter(dt == lungeDF$lunge_dt[ii]) %>% 
        dplyr::select(LL, Temp) 
      lungeDF$LungeLL[ii] <- ptemp$LL
      lungeDF$LungeTemp[ii] <- ptemp$Temp
      lungeDF$LungeLLmax10s[ii] <- temp1Hz %>% 
        dplyr::filter(dt >= lungeDF$lunge_dt[ii]-seconds(10),
                      dt < lungeDF$lunge_dt[ii]+seconds(10)) %>% 
        summarize(max(LL)) %>% as.numeric
      rm(ptemp)
    }
    rm(ii)
  }
  
  # Attach Foraging Data to Dives
  tempDives$LungeCount <- 0
  tempDives$meanLungeDepth <- NA
  tempDives$sdLungeDepth <- NA
  tempDives$meanLungeLL <- NA
  tempDives$sdLungeLL <- NA
  tempDives$meanLungeLLmax10s <- NA
  tempDives$sdLungeLLmax10s <- NA
  tempDives$meanLungeTemp <- NA
  tempDives$sdLungeTemp <- NA
  tempDives$meanILI <- NA # Inter Lunge Interval
  tempDives$sdILI <- NA
  tempDives$firstLunge_dttz <- as.POSIXct(NA) 
  tempDives$lastLunge_dttz <- as.POSIXct(NA) 
  tempDives$SurfaceLungeCount <- 0 # number of lunges that occur during the surface period
  
  # Find lunges between start and end of dive and 
  for(k in 1:dim(tempDives)[1]){
    # Attach Lunges to Dives
    temp <- lungeDF %>% 
      dplyr::filter(lunge_dt >  tempDives$dtStart[k] & lunge_dt <=  tempDives$dtEnd[k]) 
    if(dim(temp)[1] != 0){
      tempDives$LungeCount[k] <- dim(temp)[1]
      tempDives$meanLungeDepth[k] <- mean(temp$lungeDepth)
      tempDives$sdLungeDepth[k] <- sd(temp$lungeDepth)
      tempDives$meanLungeLL[k] <- mean(temp$LungeLL)
      tempDives$sdLungeLL[k] <- sd(temp$LungeLL)
      tempDives$meanLungeLLmax10s[k] <- mean(temp$LungeLLmax10s)
      tempDives$sdLungeLLmax10s[k] <- sd(temp$LungeLLmax10s)
      tempDives$meanLungeTemp[k] <- mean(temp$LungeTemp)
      tempDives$sdLungeTemp[k] <- sd(temp$LungeTemp)
      tempDives$firstLunge_dttz[k] <- min(temp$lunge_dttz) 
      tempDives$lastLunge_dttz[k] <- max(temp$lunge_dttz)
      # Inter Lunge Interval (only on dives with more than 1 lunge)
      if(dim(temp)[1] > 0){
        tempDives$meanILI[k] <- mean(pt2pt.back.duration(temp$lunge_dt,output.units='secs'),na.rm=TRUE) 
        tempDives$sdILI[k] <- sd(pt2pt.back.duration(temp$lunge_dt,output.units='secs'),na.rm=TRUE)
      }
    }
    rm(temp)
    # Attach Surface Lunges to Dives
    # Note: some lunges occur during the surface series and need to be accounted for
    temp <- lungeDF %>% 
      dplyr::filter(lunge_dt >  tempDives$surf_dtStart[k] & lunge_dt <=  tempDives$surf_dtEnd[k]) 
    if(dim(temp)[1] != 0){
      tempDives$SurfaceLungeCount[k] <- dim(temp)[1]
    }
    rm(temp)
  }
  rm(k)
  # make sure 1 lunge dives have a SD of 0
  tempDives$sdLungeDepth[tempDives$LungeCount==1] <- 0
  tempDives$sdLungeLL[tempDives$LungeCount==1] <- 0
  tempDives$sdLungeLLmax10s[tempDives$LungeCount==1] <- 0
  tempDives$sdLungeTemp[tempDives$LungeCount==1] <- 0
  
  
  tempDives %>% 
    dplyr::filter(LungeCount>0) %>% 
    summarize(Foraging = n(),
              Not_Foraging = length(tempDives$DiveNum)-n())
  
  cat(paste0("\n# Total # Lunges: ",  length(lungeDF$lunge_dttz))) 
  cat(paste0("\n# Associated with Dives: ",  sum(tempDives$LungeCount))) 
  cat(paste0("\n# Surface Lunges: ",  sum(tempDives$SurfaceLungeCount))) 
  
  # Save individual data to overall dataset
  if(i==1){
    diveDataset_F <- tempDives # save the dives
    lungeDataset <- lungeDF
  } else{
    diveDataset_F <- rbind(diveDataset_F,tempDives)
    lungeDataset <- rbind(lungeDataset,lungeDF)
  } 
  rm(lungeDF)
  rm(lunges, dep)
} 
rm(pathChoice,i, filenames)
## Add dive data to lunge dataset
lungeDataset_Temp <- data.frame()
for(i in 1:length(unique(lungeDataset$depid))){
  ID <- unique(lungeDataset$depid)[i]  
  cat(paste0(ID,"\n"))
  dive_Sub <- diveDataset %>% 
    dplyr::filter(depid == unique(lungeDataset$depid)[i])
  lunge_Sub <- lungeDataset %>% 
    dplyr::filter(depid == unique(lungeDataset$depid)[i])
  # For each dive, join dive data to lunges
  for(j in dive_Sub$DiveNum){
    d_Sub <- dive_Sub %>% dplyr::filter(DiveNum == j)
    lTemp <- lunge_Sub %>% 
      dplyr::filter(lunge_dttz >= d_Sub$dttzStart,lunge_dttz < d_Sub$dttzEnd)
    if(length(lTemp$depid)>0){
      lTemp$DiveNum <- j
      lTemp$dive_Duration <- d_Sub$dive_Duration
      lTemp$dive_Start <- d_Sub$dttzStart
      lTemp$dive_End <- d_Sub$dttzEnd
      lTemp$SurfaceLunge <- 0
      lungeDataset_Temp <- rbind(lungeDataset_Temp,lTemp)
    }
    # Deal with Surface Lunges
    lTempSurf <- lunge_Sub %>% 
      dplyr::filter(lunge_dttz >= d_Sub$dttzEnd,lunge_dttz < d_Sub$surf_dtEnd)
    if(length(lTempSurf$depid)>0){
      lTempSurf$DiveNum <- j
      lTempSurf$dive_Duration <- NA
      lTempSurf$dive_Start <- NA
      lTempSurf$dive_End <- NA
      lTempSurf$SurfaceLunge <- 1
      lungeDataset_Temp <- rbind(lungeDataset_Temp,lTempSurf)
    }
    
    rm(d_Sub,lTemp,lTempSurf)
  }
  rm(ID,dive_Sub,lunge_Sub)
}
# Add dive data to lunge dataset
lungeDataset  <- left_join(lungeDataset,dplyr::select(lungeDataset_Temp,depid,lunge_dttz,DiveNum:SurfaceLunge), by = c("depid", "lunge_dttz"))
rm(lungeDataset_Temp)
#   
# Add dive data to lunge dataset
diveDataset_Feeding  <- left_join(diveDataset,dplyr::select(diveDataset_F,depid,DiveNum, LungeCount:SurfaceLungeCount), by = c("depid", "DiveNum"))
rm(diveDataset_F)

## Save Lunge Dataset 
save(lungeDataset, file=paste0("./data/Data_Processed/lungeDataset.RData"))
## Save Dive Dataset with Feeding Information
save(diveDataset_Feeding, file=paste0("./data/Data_Processed/diveDataset_Feeding.RData"))



