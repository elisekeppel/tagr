
# find_Astronomical <- function(longitude, latitude, datetime_Local) {
# create a check if length datetime_local is the same as long and lat
# if long lat are 1, repeat that value, else use full length
library(maptools)
library(sp)

longitude <- locDataset$Long
latitude <- locDataset$Lat
datetime_Local <- locDataset$dttz

if(length(latitude) == length(longitude) & length(latitude) == length(datetime_Local)){
  data <- data.frame(dttz = datetime_Local,
                     long = longitude,
                     lat = latitude)
} else{
  data <- data.frame(dttz = datetime_Local,
                     long = rep(longitude, length(datetime_Local)),
                     lat = rep(latitude, length(datetime_Local)))
}


# create Spatial Points object of Sakhalvasho coordinates
crds <- cbind(data$long, data$lat)
data$crds <- sp::SpatialPoints(crds,proj4string=sp::CRS("+proj=longlat +datum=WGS84"))
# crds <- sp::SpatialPoints(crds,proj4string=sp::CRS("+proj=longlat +datum=WGS84"))
# data$crds <- crds

# create Date object to pass to sunriset function
dates <- gsub('-', '/', as.character(lubridate::date(data$dttz)))
data$dates <- as.POSIXct(dates,tz=attr(data$dttz, "tzone") )  
# calculate sunrise times
data$dawn <- crepuscule(data$crds, data$dates, solarDep=12, direction=c("dawn"),POSIXct.out=TRUE)[,2]
data$srise <- sunriset(data$crds, data$dates, direction=c("sunrise"),POSIXct.out=TRUE)[,2]
# Calculate Dawn,Sunrise, Sunset and Dusk times
data$sset <- sunriset(data$crds, data$dates, direction=c("sunset"),POSIXct.out=TRUE)[,2]
data$dusk <- crepuscule(data$crds, data$dates, solarDep=12, direction=c("dusk"),POSIXct.out=TRUE)[,2]

# Calculate solar position (altitude)
data$solarpos <- solarpos(data$crds, data$dttz)[,2]
data$solarnoon <- solarnoon(data$crds, data$dttz,POSIXct.out=TRUE)[,2]
# Remove coordinates
drops <- c("dates","crds")
data <- data[ , !(names(data) %in% drops)]
# Determine if point is during night or day
# Note: this includes crepuscular with daytime
data$night <- ifelse(hms::as.hms(data$dttz, tz=attr(data$dttz, "tzone")) < hms::as.hms(data$dawn, tz=attr(data$dttz, "tzone")) | hms::as.hms(data$dttz, tz=attr(data$dttz, "tzone")) > hms::as.hms(data$dusk, tz=attr(data$dttz, "tzone")),'night','day')
# Determine if day night dusk or dawn
data$astronomical <- 
  ifelse(hms::as.hms(data$dttz, tz=attr(data$dttz, "tzone")) > hms::as.hms(data$srise, tz=attr(data$dttz, "tzone")) & hms::as.hms(data$dttz, tz=attr(data$dttz, "tzone")) < hms::as.hms(data$sset, tz=attr(data$dttz, "tzone")),'day', 
  ifelse(hms::as.hms(data$dttz, tz=attr(data$dttz, "tzone")) < hms::as.hms(data$srise, tz=attr(data$dttz, "tzone")) & hms::as.hms(data$dttz, tz=attr(data$dttz, "tzone")) > hms::as.hms(data$dawn, tz=attr(data$dttz, "tzone")),'dawn',
  ifelse(hms::as.hms(data$dttz, tz=attr(data$dttz, "tzone")) < hms::as.hms(data$dusk, tz=attr(data$dttz, "tzone"))  & hms::as.hms(data$dttz, tz=attr(data$dttz, "tzone")) > hms::as.hms(data$sset, tz=attr(data$dttz, "tzone")) ,'dusk','night')))
x <- return(data)
}
