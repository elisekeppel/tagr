#### Data Summary/Plots #### - from James Fahlbusch - in Lisa's tag data onedrive folder
# downloaded from Lisa's onenote data folder:
# https://can01.safelinks.protection.outlook.com/?url=https%3A%2F%2F1drv.ms%2Ff%2Fc%2F1132f7bdf6ace28a%2FEkEL8oCJecNLqekW8dWmHYgBgORsm1cfKuU3eUWY5Oi_Cw%3Fe%3Do2YfXR&data=05%7C02%7CElise.Keppel%40dfo-mpo.gc.ca%7C7f9c5580e6bd48b5865908dd88e78bc8%7C1594fdaea1d94405915d011467234338%7C0%7C0%7C638817250262024957%7CUnknown%7CTWFpbGZsb3d8eyJFbXB0eU1hcGkiOnRydWUsIlYiOiIwLjAuMDAwMCIsIlAiOiJXaW4zMiIsIkFOIjoiTWFpbCIsIldUIjoyfQ%3D%3D%7C0%7C%7C%7C&sdata=Glw5rHZAyIPG2qS7vDKug0z%2F9fl1Ov%2FNJkXdDu9H6ps%3D&reserved=0

# This script shows a few examples of plotting the imported tag data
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
pkgTest("rnaturalearth")
# pkgTest("maptools")
# for the BW data
# pkgTest("geosphere")
# pkgTest("tagtools")
# pkgTest("fossil")
# pkgTest("ggmap")
# pkgTest("maps")
pkgTest("rnaturalearthdata")
pkgTest("sf")
pkgTest("ggspatial")
pkgTest("marmap")
# pkgTest("mapdata")
pkgTest("metR")

# pkgTest("metR") # note: getNOAA.bathy was not working, but an alternate version on github is used here
source('R/JFahlbusch/getNOAAbathy.R')


## Load Data ####
if(!exists("diveDataset_Astro")){
  load(,file="./Data_Processed/diveDataset_Astro.RData")
}
if(!exists("dataset1hz")){
  load(file="./Data_Processed/dataset1hz.RData")
}
if(!exists("locDataset_Astro")){
  load(,file="./Data_Processed/locDataset_Astro.RData")
}
if(!exists("SummaryDataset")){
  load(,file="./Data_Processed/SummaryDataset.RData")
}

locDataset %<>% filter(Long > -130, Lat < 54) %>% # remove points on the north coast
  mutate(year = year(dttz), month = month(dttz), hour = hour(dttz), time_category = 
           case_when(
             between(hour, 0,  6)  ~ "early am",
             between(hour, 6,  12) ~ "late am",
             between(hour, 12, 18) ~ "early pm",
             between(hour, 18, 24) ~ "late pm"
           ))
unique(locDataset$year)
diveDataset %<>% filter(Long > -130, Lat < 54) # remove points on the north coast

## Make sure the spatial data look right
b = getNOAA.bathy(lon1 = min(locDataset$Long-3,na.rm=TRUE), lon2 = max(locDataset$Long+3,na.rm=TRUE), lat1 =max(locDataset$Lat+3,na.rm=TRUE), lat2 = min(locDataset$Lat-3,na.rm=TRUE),resolution = 1)
# convert bathymetry to data frame
bf = fortify.bathy(b)
world <- ne_countries(scale = "large", returnclass = "sf")


# Plot All tracks on a map
ggplot()+
  geom_sf(data=world)+
  
  coord_sf(xlim = c(min(diveDataset$Long,na.rm = TRUE)-.5, max(diveDataset$Long,na.rm = TRUE)+.5), 
           ylim = c(min(diveDataset$Lat,na.rm = TRUE)-.5, max(diveDataset$Lat,na.rm = TRUE)+.5), expand = FALSE) +
  # add 200m contour
  geom_contour(data = bf, 
               aes(x=x, y=y, z=z),
               #breaks=c(-100,-200,-300,-400),
               breaks=c(-200),
               size=c(0.4),
               colour="darkgrey", show.legend = FALSE) +
  #geom_text_contour(data = bf, aes(x=x, y=y,z = z),breaks=c(-100,-200,-300,-400), 
  geom_text_contour(data = bf, aes(x=x, y=y,z = z),breaks=c(-200), 
                    show.legend = FALSE, size = 2.2, alpha = .6, nudge_y = -.002) +
  geom_path(data=locDataset,
            aes(x=Long,y=Lat, color=depid),size=1.25) +
  scale_color_discrete(name="Deployment")+
  annotation_scale(location = "bl", width_hint = 0.5) + 
  xlab("Longitude") + 
  ylab("Latitude") + 
  theme(panel.grid.major = element_line(color = gray(.5), linetype = "dashed", size = 0.5), panel.background = element_rect(fill = "aliceblue"))


# Distribution of depths with mean line weighted by individual
dataset1hz %>% 
  group_by(depid) %>% 
  mutate(weight = 1/(n()*length(unique(dataset1hz$depid)))) %>% 
  ungroup() %>% 
  ggplot()+
  geom_density(aes(y=-p,group=depid,color=depid))+
  geom_density(aes(y=-p,weight=weight),size=2)+
  scale_color_discrete(name="Deployment")+
  theme_bw()

