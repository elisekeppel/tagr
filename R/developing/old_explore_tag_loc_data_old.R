################################################################################
################################################################################
# EXPLORE TAG DATA
################################################################################
################################################################################

rm(list = ls(all = T))
dir <- "C:/users/keppele/documents/cemore/analysis/ship_strike"
source(file.path(dir,"R/1_load_data.R"))

# load("data/dataset1hz.RData")
# load("data/diveDataset_Astro.RData")
# load("data/diveDataset_Feeding.RData")
# load("data/diveDataset.RData")
load(file.path(dir, "data/Data_Processed/locDataset.RData")) # 10982 x 10 oct 21, 41 depids, Sept 2024 = 3 deps in north coast
# load("data/lungeDataset.RData")
# load("data/SummaryDataset.RData")

################################################################################
# LOCATION DATA
################################################################################

#-------------------------------------------------------------------------------
class(locDataset) # df
dim(locDataset) # 4353   10
unique(locDataset$depid) %>% length() # 28 as of Oct 3, 41 as of Oct 21
names(locDataset)
# "depid"          "locNum"         "dttz"           "dt"             "tzOffset"       "Lat"            "Long"          
# "time_Diff_lag"  "time_Diff_lead" "Source"        
# "depid"          "locNum"         "dttz"           "dt"             "tzOffset"       "Lat"            "Long"          
# "time_Diff_lag"  "time_Diff_lead" "Source"         "year"           "month"          "hour"           "time_category" 

#-------------------------------------------------------------------------------
# Data outside of cemore study area (ie. north coast Sept 2024)
#-------------------------------------------------------------------------------
# z <- unique(locDataset[which(locDataset$Long > -130),]$depid)
# y <- locDataset[which(locDataset$depid %in% z),]

locDataset %<>% 
  # filter(Long > -130, Lat < 54) %>% # remove points on the north coast
  mutate(year = as.factor(year(dttz)), 
         month = month.abb[month(dttz)], 
         my = paste(month, year), 
         hour = hour(dttz), 
         Hour = as.factor(hour),
         time_category = 
           case_when(
             between(hour, 0,  6)  ~ "early am",
             between(hour, 6,  12) ~ "late am",
             between(hour, 12, 18) ~ "early pm",
             between(hour, 18, 24) ~ "late pm"
           ),
         area = case_when(
           Long  > -130 ~ "cemore",
           !Long > -130 ~ "northcoast"
         ))
# locDatasetdplyr::filter(Long > -130, Lat < 54) # remove points on the north coast 

unique(locDataset$depid) %>% length() # 28 as of Oct 3, 41 as of Oct 21 (38 in cemore primary study area)

dim(locDataset) # 10982   17
names(locDataset)
# "depid"          "locNum"         "dttz"           "dt"             "tzOffset"       "Lat"            "Long"          
# "time_Diff_lag"  "time_Diff_lead" "Source"         "year"           "month"          "hour"           "time_category" 


locDataset.sf <- locDataset %>% 
  st_as_sf(coords = c("Long", "Lat"), crs = 4326) %>% 
  st_transform(crs = 3005)
saveRDS(locDataset.sf, file.path(dir, "data/processing", paste0("locDataset.sf", ".rds")))

# taglines.sf <- locDataset %>%
#   st_as_sf(coords = c("Long", "Lat"), crs = 4326) %>% 
#   group_by(depid) %>%
#   dplyr::summarize(do_union=FALSE) %>%
#   sf::st_cast("LINESTRING")
taglines.sf <- locDataset %>%
  mutate(lon = Long, lat = Lat) %>% 
  get_more_lines(grouping_vars = c("depid"))


library("rnaturalearthdata")
world <- ne_countries(scale = "large", returnclass = "sf")

ggplot()+
  geom_sf(data=world)+
  # geom_sf(data = coast_lr) +
  geom_sf(data = tss, colour = "yellow", fill = "yellow", alpha = 0.5) +
  coord_sf(xlim = c(min(diveDataset$Long,na.rm = TRUE)-.5, max(diveDataset$Long,na.rm = TRUE)+.5),
           ylim = c(min(diveDataset$Lat,na.rm = TRUE)-.5, max(diveDataset$Lat,na.rm = TRUE)+.5), expand = FALSE) +
  geom_path(data=locDataset, aes(x=Long,y=Lat, colour = depid), linewidth=1.25) +
  xlab("Longitude") + 
  ylab("Latitude") + 
  theme(panel.grid.major = element_line(color = gray(.5), linetype = "dashed", size = 0.5), 
        panel.background = element_rect(fill = "aliceblue"))
ggsave("exploration/tag data extent cemore only.png")



unique(locDataset$year) #  2021 2022 2023; oct 21 2017 2018 2019 2020 2021 2022 2023 2024 2025
unique(locDataset$month) #  "Aug" "Jul" "Oct" "Sep"; oct 21 also June
unique(locDataset$hour) %>% order() # 1  2  3  4  5  6  7  8  9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24  
unique(locDataset$depid) %>% length() # 41

locDataset %>% distinct(year, month, depid) %>% group_by(year, month) %>% summarise(n())
# oct 21
# year  month `n()`
# <fct> <chr> <int>
# 2017  Sep       1
# 2018  Sep       1
# 2019  Aug       1
# 2020  Sep       8
# 2021  Aug       8 2
# 2021  Jun       5 5
# 2022  Jul       6
# 2022  Oct       3
# 2023  Sep       3
# ***2024  Sep    3 3 - north coast
# 2025  Aug       2

loc.data.sum <- locDataset %>% group_by(year, month, depid) %>% 
  summarise(
    hours_on = round(difftime(max(dttz), min(dttz), units = "hours"), 1),
    secs_on = round(difftime(max(dttz), min(dttz), units = "secs"), 0)) %>% print(n = "all")
# year  month depid          hours_on   secs_on    
# <fct> <chr> <chr>          <drtn>     <drtn>     
#  2017  Sep   mn170910-1      3.0 hours  10936 secs
#  2018  Sep   mn180924-1      3.3 hours  11783 secs
#  2019  Aug   mn190827-1      4.4 hours  16020 secs
#  2020  Sep   Mn200904-TDR20 69.3 hours 249646 secs
#  2020  Sep   Mn200905-TDR21 86.2 hours 310333 secs
#  2020  Sep   Mn200905-TDR22 89.3 hours 321554 secs
#  2020  Sep   Mn200905-TDR23 48.6 hours 174962 secs
#  2020  Sep   Mn200905-TDR24  8.4 hours  30183 secs
#  2020  Sep   mn200903-2      6.1 hours  21946 secs
#  2020  Sep   mn200905-2      3.2 hours  11423 secs
#  2020  Sep   mn200907-2      3.7 hours  13221 secs
#  2021  Aug   Mn210823-TDR20 34.2 hours 123072 secs 1
#  2021  Aug   Mn210823-TDR21 70.6 hours 254036 secs
#  2021  Aug   Mn210823-TDR22 27.1 hours  97607 secs
#  2021  Aug   Mn210823-TDR23 31.6 hours 113813 secs
#  2021  Aug   Mn210824-TDR24 51.5 hours 185524 secs
#  2021  Aug   Mn210824-TDR25  8.8 hours  31528 secs 1
#  2021  Aug   Mn210824-TDR26 17.8 hours  64227 secs
#  2021  Aug   Mn210824-TDR29  3.4 hours  12274 secs
#  2021  Jun   Mn210607-TDR20 10.9 hours  39105 secs 1
#  2021  Jun   Mn210607-TDR21 41.2 hours 148497 secs 1
#  2021  Jun   Mn210608-TDR23 67.8 hours 243955 secs 1
#  2021  Jun   Mn210608-TDR24 64.7 hours 232875 secs 1
#  2021  Jun   Mn210608-TDR25  1.1 hours   4070 secs 1
#  2022  Jul   Mn220722-CAT70  9.9 hours  35704 secs
#  2022  Jul   Mn220722-CAT71  6.8 hours  24588 secs
#  2022  Jul   Mn220722-TDR20  8.4 hours  30163 secs
#  2022  Jul   Mn220722-TDR22  5.2 hours  18604 secs
#  2022  Jul   Mn220723-TDR21  8.0 hours  28905 secs
#  2022  Jul   Mn220723-TDR23  4.1 hours  14775 secs
#  2022  Oct   Mn221017-TDR20 11.8 hours  42365 secs
#  2022  Oct   Mn221017-TDR21  1.1 hours   4096 secs
#  2022  Oct   Mn221018-TDR23  2.7 hours   9615 secs
#  2023  Sep   Mn230907-TDR20 12.4 hours  44646 secs
#  2023  Sep   Mn230909-TDR23  0.3 hours    947 secs
#  2023  Sep   Mn230909-TDR24  6.6 hours  23719 secs
#  ***2024  Sep   Mn240909-TDR22  7.1 hours  25692 secs
#  ***2024  Sep   Mn240909-TDR24  6.6 hours  23939 secs
#  ***2024  Sep   Mn240913-TDR20 12.4 hours  44686 secs
#  2025  Aug   Mn250812-TDR22  5.8 hours  20873 secs
#  2025  Aug   Mn250812-TDR24  2.0 hours   7043 secs

saveRDS(loc.data.sum, "summary tables/loc.data.hrs.on.rds")
write.csv(loc.data.sum, "summary tables/loc.data.hrs.on.csv")

saveRDS(locDataset, file.path(dir, "data/processing", paste0("locDataset", ".rds")))

locDataset %<>% dplyr::filter(Long > -130, Lat < 54) # remove points on the north coast 10809
saveRDS(locDataset, file.path(dir, "data/processing", paste0("locDataset_cemore", ".rds")))

# ## Make sure the spatial data look right
b = getNOAA.bathy(lon1 = min(locDataset$Long-3,na.rm=TRUE), lon2 = max(locDataset$Long+3,na.rm=TRUE), lat1 =max(locDataset$Lat+3,na.rm=TRUE), lat2 = min(locDataset$Lat-3,na.rm=TRUE),resolution = 1)
# convert bathymetry to data frame
bf = fortify.bathy(b)

## Make sure the spatial data look right
# b = getNOAA.bathy(lon1 = min(y$Long-3,na.rm=TRUE), lon2 = max(y$Long+3,na.rm=TRUE), lat1 =max(y$Lat+3,na.rm=TRUE), lat2 = min(y$Lat-3,na.rm=TRUE),resolution = 1)
# # convert bathymetry to data frame
# bf = fortify.bathy(b)


coast.lr4326 <- coast.lr %>% st_transform(crs = 4326)
coast_hr4326 <- coast.hr %>% st_transform(crs = 4326)
# Plot All tracks on a map
plot_track <- function(x, 
                       coast = world,
                       colour_by,
                       alpha = 1,
                       title = NULL, # = paste(depid) 
                       # line_by, 
                       facet_by = NULL,
                       ncol = NULL,
                       save = F,
                       plot = T
){
  depid <- unique(x$depid)
  # title = paste(depid, title)
  # depid <- deparse(substitute(x))
  
  if(!is.null(title)) title = paste(title)
  if(is.null(title))  title = paste(depid)
  
  # print(min(x$Lat,na.rm = TRUE))
  if(unique(x$area == "cemore")){
    coords <- coord_sf(xlim = c(-127, -122.5), ylim = c(48, 51), expand = FALSE)
  }
  if(!unique(x$area == "cemore")){
    coords <- coord_sf(xlim = c(min(x$Long,na.rm = TRUE)-0.25, max(x$Long,na.rm = TRUE)+0.25),
                       ylim = c(min(x$Lat,na.rm = TRUE)-0.1, max(x$Lat,na.rm = TRUE)+0.1), expand = FALSE)
  }
  
  g <- ggplot()+
    geom_sf(data=coast) +
    # geom_sf(data = tss, colour = "yellow", fill = "yellow", alpha = 0.5) +
    coords +
    
    # add 200m contour
    geom_contour(data = bf,
                 aes(x=x, y=y, z=z),
                 breaks=c(-100,-200,-300,-400),
                 # breaks=c(-200),
                 size=c(0.4),
                 colour="darkgrey", show.legend = FALSE) +
    geom_text_contour(data = bf, aes(x=x, y=y,z = z),breaks=c(-100,-200,-300,-400),
                      # geom_text_contour(data = bf, aes(x=x, y=y,z = z),breaks=c(-200),
                      show.legend = FALSE, size = 2.2, alpha = .6, nudge_y = -.002) +
    geom_path(data=x,
              aes(x=Long,y=Lat, 
                  colour = .data[[colour_by]]
                  # colour = fHour
                  # linetype = .data[[line_by]]
              ),
              alpha = alpha,
              size=2) +
    
    scale_color_discrete(name=colour_by)+
    annotation_scale(location = "bl", width_hint = 0.5) + 
    # xlab("Longitude") + 
    # ylab("Latitude") + 
    theme(panel.grid.major = element_line(color = gray(.5), linetype = "dashed", size = 0.5), 
          panel.background = element_rect(fill = "aliceblue")
          # legend.position = "bottom"
    ) +# coord.ext +
    ggtitle(title)
  if(is.null(ncol)) ncol <- NA
  if(!is.null(facet_by)) g <- g + facet_wrap(.~.data[[facet_by]], ncol = ncol)
  
  filename <- paste("plots/individual deployment tracklines/", title, ".png", sep = "")
  print(filename)
  if(save) ggsave(filename, plot = g)
  if(plot) g
}


# plot_track(y, coast = coast_hr4326, colour_by = "depid", title = "North coast HW tag tracks", save = F, plot = T, alpha = 1)

# one plot of all cemore study area deps coloured by year
plot_track(locDataset, colour_by = "year", title = "All_deps_by_year", save = T, plot = T, alpha = 1)
plot_track(locDataset, colour_by = "depid", title = "All_deps_by_depid", save = T, alpha = 0.4, plot = F)
plot_track(locDataset, colour_by = "depid", facet_by = "my", title = "Month-year_deps_by_depid", save = T, plot = F, alpha = 0.4, ncol = 2)
plot_track(locDataset, colour_by = "Hour", facet_by = "depid", title = "All_deps_faceted", save = T, plot = F, alpha = 1)
plot_track(locDataset, colour_by = "time_category", facet_by = "depid", title = "All_deps_faceted", save = T, plot = F, alpha = 1, ncol = 6)

#######################
# WHAT ABOUT ADDING IN PLACE IN TIDAL CYCLE??
#######################
nc_depids <- unique(locDataset[which(!locDataset$area == "cemore"),]$depid)# %>% as.list()
depids <- unique(locDataset[which(locDataset$area == "cemore"),]$depid)# %>% as.list()

depids <- unique(locDataset$depid)
l <- split(locDataset, locDataset$depid)

# THESE DON'T WORK
# map(l, plot_track, colour_by = "Hour", save = T, plot = F, alpha = 0.4, title = "_hour")
# map(l, plot_track, colour_by = "Hour", save = T, plot = F, alpha = 0.4)
# map(l, plot_track)

# THIS WORK
# plot_track(l[[1]], colour_by = "Hour", title = "_hour", save = T, alpha = 0.4, plot = F)
x <- l[[2]]
plot_track(x, colour_by = "Hour",  save = F, plot = T, alpha = 0.4)

# TRIED DIFFERENT LIST CREATION
# l <- list()
# l <- lst()
# for(i in seq_along(depids)){
#   x <- locDataset[which(locDataset$depid == depids[i]),]
#   print(unique(x$depid))
#   l[[i]] <- x}

# ??? \_0_/ ???

# SO... LOOP...
for(i in seq_along(depids)){
  x <- locDataset[which(locDataset$depid == depids[i]),]
  print(unique(x$depid))
  plot_track(x, colour_by = "Hour",  save = T, plot = F, alpha = 0.4)
}

# library(patchwork)
# p2021 + p2022 + p2023 + plot_layout(ncol = 1)
# ggsave("plots/tracklines/yearly_tracklines.png")


