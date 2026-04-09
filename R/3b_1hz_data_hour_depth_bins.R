################################################################################
################################################################################
# EXPLORE TAG DATA
# Get sum times of each depid, each depid + hour bin, each depid + astro, each depid + day/night
# (for denominators of proportion bins)
################################################################################
################################################################################

rm(list = ls(all = T))

dir <- "C:/users/keppele/documents/cemore/analysis/ship_strike"
# source(file.path(dir, "R/0_Setup.R"))
source(file.path(dir, "R/1_load_data.R"))

# load("data/diveDataset_Feeding.RData")
load(file.path(dir, "data/Data_Processed/dataset1hz.RData")) # 3207165 - dec15 3218622, still broken, now another tag has the dups as well
# load(file.path(dir, "data/Data_Processed/diveDataset_Astro.RData")) # 10982 x 26 - obj name is actually locDataset_Astro
# load("data/lungeDataset.RData")
# load("data/SummaryDataset.RData")

# (cemore only)
# locDataset <- readRDS(file.path(dir, "data/processing", paste0("locDataset_cemore", ".rds"))) # 10809
locDataset <- readRDS(file.path(dir, "data/processing_locdata", paste0("locDataset", ".rds"))) # 10982

################################################################################
################################################################################
# Checking 1 hz overall data
################################################################################
################################################################################
dup <- dataset1hz %>% group_by(depid, dttz) %>% summarise(n = n()) %>% dplyr::filter(n > 1) # 4755 SAME AS NOV 5 DATA
sum.1hz <- dataset1hz %>% group_by(depid) %>% 
  summarise(
    start_date = date(min(dttz)),
    end_date = date(max(dttz)),
    start_time = as_hms(min(dttz)),
    end_time = as_hms(max(dttz)),
    days = round(difftime(max(dttz), min(dttz), units = "days"), 0),
    hours = round(difftime(max(dttz), min(dttz), units = "hours"), 0),
    n(),
    dup.dttz = sum(duplicated(dttz)))
# 41 x 9
# compare against master datasheet


################################################################################
# DISCOVERED ISSUE NOV 5 - DEPID Mn220722-TDR20 has 2 rows for 4755 timestamps (with different depths, speds, pitch, etc.)
################################################################################
dup <- dataset1hz %>% group_by(depid, dttz) %>% summarise(n = n()) %>% dplyr::filter(n > 1) # 4755
# dup.id <- unique(dup$depid) # just one depid "Mn220722-TDR20"
# dup.rows <- dataset1hz[which(dataset1hz$depid %in% dup.id & dataset1hz$dttz %in% unique(dup$dttz)),] # 9510 (only one dup of each)
# dup.dep <- dataset1hz[which(dataset1hz$depid == dup.id),] # view the whole deployment (30860 x 13)
# unique(date(dup.dep$dttz)) # "2022-07-22"
# 
# dataset1hz %>% group_by(depid) %>% mutate(test = c(0,diff(dttz))) %>%
#   summarize(x = sum(test==1,na.rm=T), y = n() , errors = (x-y)) %>%
#   print(n="all")
# ggplot()+
#   geom_sf(data = coast.lr.crop) +
#   geom_sf(data=p[which(p$depid == "Mn220722-TDR20"),], aes(colour = depid), linewidth=1.25) +
#   theme(panel.grid.major = element_line(color = gray(.5), linetype = "dashed", size = 0.5), 
#         panel.background = element_rect(fill = "aliceblue"),
#         legend.position = "bottom")
# ggsave(paste0("plots/tag data w errors mn220722-tdr20.png"), width = 7.5, height = 7.5)
################################################################################
# CHECK THE UPDATED DATA ON LISA'S ONDRIVE DEC15 (UPLOADED NOV 20)
################################################################################
# dup <- dataset1hz %>% group_by(depid, dttz) %>% summarise(n = n()) %>% dplyr::filter(n > 1) # 7538
# dup.id <- unique(dup$depid) # STILL depid "Mn220722-TDR20" NOW ALSO mn190826-1; both in cemore area, both non-cats tags
# dup.rows <- dataset1hz[which(dataset1hz$depid %in% dup.id & dataset1hz$dttz %in% unique(dup$dttz)),] # 15076 (only one dup of each)
# dup.dep <- dataset1hz[which(dataset1hz$depid == dup.id),] # view the whole deployment (30860 x 13)
# unique(date(dup.dep$dttz)) # "2019-08-26" "2022-07-22"
# p <- locDataset %>%
#   st_as_sf(coords = c("Long", "Lat"), crs = 4326) %>%
#   st_transform(crs = 3005)
# dataset1hz %>% group_by(depid) %>% mutate(test = c(0,diff(dttz))) %>%
#   summarize(x = sum(test==1,na.rm=T), y = n() , errors = (x-y)) %>%
#   print(n="all")
# ggplot()+
#   geom_sf(data = coast.lr.crop) +
#   geom_sf(data=p[which(p$depid %in% c("Mn220722-TDR20", "mn190826-1")),], aes(colour = depid), linewidth=1.25) +
#   theme(panel.grid.major = element_line(color = gray(.5), linetype = "dashed", linewidth = 0.5),
#         panel.background = element_rect(fill = "aliceblue"),
#         legend.position = "bottom")
# ggsave(paste0("plots/tag data w errors mn220722-tdr20 and mn190826-1.png"), width = 7.5, height = 7.5)

################################################################################
# TRY OCT 21 DOWNLOADED DATA FROM LISA'S ONDRIVE - SEEMS TO HAVE SIMILAR SIZE 1HZ FILE
################################################################################
# dup2 <- dataset1hz %>% group_by(depid, dttz) %>% summarise(n = n()) %>% dplyr::filter(n > 1) # 4755 SAME AS NOV 5 DATA

################################################################################
# TRY OCT 3 DOWNLOADED DATA FROM LISA'S ONDRIVE - SEEMS TO HAVE SIMILAR SIZE 1HZ FILE
################################################################################
# dup3 <- dataset1hz %>% group_by(depid, dttz) %>% summarise(n = n()) %>% dplyr::filter(n > 1) # 4755 SAME AS NOV 5 DATA
# 
# *** to be fixed ***
#   *** EK found error : duplications of many but not all records in one depid ***
#   *** Lisa and James found error in rounding of timestamps and will fix for that depid ***
#   # remove Mn220722-TDR20 for now
#   dataset1hz <- dataset1hz[which(!dataset1hz$depid == "Mn220722-TDR20"),] # 3,176,305
# locDataset <- locDataset[which(!locDataset$depid == "Mn220722-TDR20"),] # 10920
# sum(is.na(dataset1hz)) + sum(is.na(locDataset)) 6088291 + 5058 = 6093349
colSums(is.na(dataset1hz))
# depid     dttz       dt        p       LL     Temp    pitch     roll     head  speedJJ  speedFn    tagon tzOffset 
# 0        0        0        0        0        0      816      816  3053888      179  3094336        0        0 
colSums(is.na(locDataset))
# depid         locNum           dttz             dt       tzOffset            Lat           Long 
# 0              0              0              0              0              0              0 
# time_Diff_lag time_Diff_lead         Source           year         f.year          month      month_abb 
# 2540           2540              0              0              0              0              0 
# my           hour           Hour  time_category           area         region 
# 0              0              0              0              0              0 
# locDataset_Astro <- locDataset_Astro[which(!locDataset_Astro$depid == "Mn220722-TDR20"),] # 10920
# dup <- dataset1hz %>% group_by(depid, dttz) %>% summarise(n = n()) %>% dplyr::filter(n > 1) # none

################################################################################
################################################################################
# Lisa and James found this: (emailed Nov 7) and are to rerun prh code and downsampling
################################################################################
################################################################################
# •	There are no duplicate raw files to account for this.  Mn220722_TDR20 isn't duplicated
# •	The processing script writes over files and doesn't append to them so not clearing my
# workspace shouldn't be an issue.  
# •	the issue is a time rounding error with the decimal seconds near half a minute 
# rounding down instead of up.  SO there would be two records at 17 sec instead of
# one at 17sec and one at 18 sec.  The issue is in the PRH downsampling code in matlab.  
# James will fix the code and I'll rerun the PRH and downsample for that one tag. 
# That is so far the only tag I too have found with that issue. 
# 
################################################################################
# Jan 20, 2026 I can try to fix the seconds? or just remove second timestamps for now
################################################################################
# also, the timestamps alternate from skipping 2 secs to 11 secs throughout... why?
# Looks as though there was data recorded for another time period
# overlapping but on a different schedule

# dup.dep <- dataset1hz[which(dataset1hz$depid == dup.id),] %>% # view the whole deployment (30860 x 13)
#   mutate(lag = lag(dttz),
#          lag.diff = difftime(dttz, lag, units = "secs"))
# dup.rows <- dataset1hz %>% 
#   filter(depid %in% dup.id & dttz %in% unique(dup$dttz)) %>% # 15076 (only one dup of each)
#   mutate(lag = lag(dttz),
#          lag.diff = difftime(dttz, lag, units = "secs"))
# dup.dep %>%   arrange(depid, dttz) %>% 
#   group_by(depid, lag.diff) %>% summarise(n())
# dup.rows %>%   arrange(depid, dttz) %>% 
#   group_by(depid, lag.diff) %>% summarise(n())

# look at time stepping of other depids
depids <- unique(dataset1hz$depid)
dataset1hz %>% #filter(depid == depids[1]) %>% 
  arrange(depid, dttz) %>% 
  group_by(depid) %>% 
  mutate(lag.diff = difftime(dttz, lag(dttz), units = "secs")) %>% 
  group_by(depid, lag.diff) %>% summarise(n()) %>%
  filter(!is.na(lag.diff)) %>% print(n="all")
# they all step by 1 second other than the one of interest

# check dups in whole dataset
dataset1hz %>% #filter(depid == depids[1]) %>% 
  arrange(depid, dttz) %>% 
  group_by(depid) %>% summarise(dup.dttz = duplicated(dttz)) %>% 
  filter(dup.dttz == T)

# Looked at the dup.rows and dup.dep (all duplicated rows and the whole dataset from the depid with dups)
# Looks like the duped rows are filling the missing rows which follows what Lisa and James found 
# regarding the rounding error in downsampling
# so try to update the dttz timestamp for each dup:

# # test
# duplicated(dup.rows$dttz) %>% sum()
# dup.rows[which(duplicated(dup.rows[c('depid', 'dttz')])),] %>% nrow() 
# dup.rows[which(duplicated(dup.rows[c('depid', 'dttz')])),]$dttz <- dup.rows[which(duplicated(dup.rows[c('depid', 'dttz')])),]$dttz+1
# duplicated(dup.rows$dttz) %>% sum()
# 
# duplicated(dup.dep$dttz) %>% sum()
# dup.dep[which(duplicated(dup.dep[c('depid', 'dttz')])),] %>% nrow()
# dup.dep[which(duplicated(dup.dep[c('depid', 'dttz')])),]$dttz <- dup.dep[which(duplicated(dup.dep[c('depid', 'dttz')])),]$dttz+1
# duplicated(dup.dep$dttz) %>% sum()
# # seems to work ok

dataset1hz[which(duplicated(dataset1hz[c('depid', 'dttz')])),] %>% nrow()
dataset1hz[which(duplicated(dataset1hz[c('depid', 'dttz')])),]$dttz <- dataset1hz[which(duplicated(dataset1hz[c('depid', 'dttz')])),]$dttz+1
dataset1hz[which(duplicated(dataset1hz[c('depid', 'dttz')])),] %>% nrow()
saveRDS(dataset1hz, "data/processing_depdata/dataset1hz.rds")
# to remove the duplicated lines
# dep.data <- dep.data |> # 3202410 from 3207165
#   group_by(depid, dttz) %>%
#   slice_head(n = 1) %>%
#   ungroup()

################################################################################
################################################################################

################################################################################
################################################################################
# How is locdata? - just one timestamp replicated from one depid
################################################################################
################################################################################
# locDataset[which(duplicated(locDataset[c('depid', 'dttz')])),] %>% nrow()
# dup.loc <- locDataset[which(duplicated(locDataset[c('depid', 'dttz')])),]
# 
# dup.loc.depid <- unique(dup.loc$depid) # just one depid "mn200905-2"
# dup.loc.rows <- locDataset[which(locDataset$depid %in% dup.loc.depid & locDataset$dttz %in% unique(dup.loc$dttz)),] # 9510 (only one dup of each)
# dup.loc.dep <- locDataset[which(locDataset$depid == dup.loc.depid),] # view the whole deployment (30860 x 13)
# 
# # *** to fix ***
#   # remove one of the two lines for now - not a big change
#   
# dup.loc.id <- which(duplicated(locDataset[c('depid', 'dttz')]))
# # locDataset <- locDataset[c(1:(err.loc-1), (err.loc +1):nrow(locDataset)),] # 10919

locDataset <- locDataset[which(!duplicated(locDataset[c('depid', 'dttz')])),]
# locDataset_Astro <- locDataset_Astro[c(1:(err.loc-1), (err.loc +1):nrow(locDataset_Astro)),]
# dup.loc <- locDataset %>% group_by(depid, dttz) %>% summarise(n = n()) %>% dplyr::filter(n > 1) # none
saveRDS(locDataset, "data/processing_locdata/locDataset.rds") # 10981 x 20

################################################################################
################################################################################
# DIVE DATA - JF code
################################################################################
################################################################################
# diveDataset %<>% filter(Long > -130, Lat < 54) # remove points on the north coast

# class(dataset1hz) # df
# # View(dataset1hz)
# dim(dataset1hz) # 1116495      13
# names(dataset1hz)
# # "depid"    "dttz"     "dt"       "p"        "LL"       "Temp"     "pitch"   
# # "roll"     "head"     "speedJJ"  "speedFn"  "tagon"  "tzOffset"

# Distribution of depths with mean line weighted by individual
# dataset1hz %>%  # 2443230
#   group_by(depid) %>% 
#   mutate(weight = 1/(n()*length(unique(dataset1hz$depid)))) %>% 
#   ungroup() %>% 
#   ggplot()+
#   geom_density(aes(y=-p,group=depid,color=depid))+
#   geom_density(aes(y=-p,weight=weight),size=2)+
#   scale_color_discrete(name="Deployment")+
#   theme_bw()
#################################################
#################################################
# end of James' code
#################################################
#################################################

################################################################################
# 0a. Set up deployment data - create hour bins and depth bins
################################################################################
# dups fixed already above
dataset1hz <- readRDS(file.path("data/processing_depdata", paste0("dataset1hz", ".rds")))

dep.data <- dataset1hz %>%  # 3207165 x 22 ( 3176305 without Mn220722-TDR20)
  mutate(
    year = year(dttz),
    month = month(dttz),
    month_abb = month.abb[month],
    time = as_hms(dttz),
    depid = factor(depid),
    season = factor(dplyr::case_when(
      month %in% c(1:3) ~ "Winter",
      month %in% c(4:6) ~ "Spring",
      month %in% c(7:9) ~ "Summer",
      month %in% c(10:12)  ~ "Fall"
    ), levels = c("Winter", "Spring", "Summer", "Fall")),
    depth_bin12 = factor(case_when(
      p<12 ~ "shallow",
      p>=12 ~ "deep")),
    depth_bin20 = factor(case_when(
      p<20 ~ "shallow",
      p>=20 ~ "deep"))) %>% 
  arrange(year, month, depid, dttz) %>% 
  mutate(hour = hour(dttz),
         hr_bin = cut(dttz, breaks = "1 hour"),
         hr_bin = paste(depid, hr_bin, sep = "_"))
rownames(dep.data) <- c(1:nrow(dep.data))  

sum(is.na(dep.data)) # no dups 6150035
colSums(is.na(dataset1hz)) 
# depid     dttz       dt        p       LL     Temp    pitch     roll     head  speedJJ  speedFn    tagon tzOffset 
# 0        0        0        0        0        0      816      816  3053888      179  3094336        0        0 
colSums(is.na(dep.data)) 
# depid        dttz          dt           p          LL        Temp       pitch        roll        head     speedJJ     speedFn 
# 0           0           0           0           0           0         816         816     3053888         179     3094336 
# tagon    tzOffset        year       month   month_abb        time      season depth_bin12 depth_bin20        hour      hr_bin 
# 0           0           0           0           0           0           0           0           0           0           0 

################################################################################
################################################################################
# Join locdata to dep.data
################################################################################
################################################################################
locDataset <- readRDS(file.path("data/processing_locdata", paste0("locDataset", ".rds")))
dep.data.loc <- dep.data %>% left_join(locDataset %>% dplyr::select(depid, locNum, dttz, Lat, Long, area, region)) # 3207165 x 27
saveRDS(dep.data.loc, file.path("data/processing_depdata", paste0("dep.data.loc", ".rds")))
  
################################################################################
# Create interpolated locations for missing dives - from James' importPRH_1Hz.R script
################################################################################
# There are some large gaps in time between surface hits that cause missing lat/lons in dep.data
# James' importPRH_1Hz code has an interpolation step for dives - trying to adapt it here to fill gaps
# else assigning tags to regions proves quite challenging without location data for several hours for some depids!
dep.data.loc <- readRDS(file.path("data/processing_depdata", paste0("dep.data.loc", ".rds"))) # 3207165 x 27
locDataset <- readRDS(file.path("data/processing_locdata", paste0("locDataset", ".rds")))

k <- list()
for(i in unique(locDataset$depid)){
  cat(paste(i, "\n"))
  
  locs <- locDataset %>% filter(depid == i) %>% 
    dplyr::select(depid, locNum, dttz, Lat, Long, area)
  rownames(locs) <- c(1:nrow(locs))  
  
  deps <- dep.data.loc %>% filter(depid == i)
  deps.small <- deps %>%
    filter(is.na(Lat), dttz <= max(locs$dttz), dttz >= min(locs$dttz))
  
  #  Note: local time used as the timestamps
  print("locsMove")
  locsMove <- move::move(x=locs$Long, y=locs$Lat, time=locs$dttz, proj=CRS("+proj=longlat +ellps=WGS84 +datum=WGS84 +no_defs"),
                         data=locs, animal=locs$depid, sensor='unknown')
  ## Create an interpolated location dataframe using only the time for repeated locations
  #  from the previous step. This means that all of these locations were within (withinTime) minutes
  #   Note: Times must be in between the first and last for the interpolation to work
  #         local time used as the timestamps
  print("locsInterpolated")
  locsInterpolated <- move::interpolateTime(locsMove,
                                            time = deps.small$dttz,
                                            spaceMethod='greatcircle')
  # plot to make sure it looks ok
  # plot(locsMove, col="red",pch=20, main="Interpolated Positions")
  # points(locsInterpolated, cex = 0.1, col = alpha("blue", 0.5))

  #Convert to Dataframe
  locsInterpolated_DF <- as.data.frame(locsInterpolated)
  locsInterpolated_DF$locNum <- as.character(as.numeric(row.names(locsInterpolated_DF))+.1)
  # Reorder the columns
  locsInterpolated_DF <- locsInterpolated_DF %>% 
    dplyr::select(depid,locNum,timestamps,coords.x1, coords.x2)
  colnames(locsInterpolated_DF) <- c("depid","locNum2","dttz","longInt","latInt")
  
  # join and select interpolated position for deps missing a location
  print("join")
  k[[i]] <- deps %>%
    left_join(dplyr::select(locsInterpolated_DF,depid,locNum2,dttz,latInt,longInt),by=c("depid","dttz")) %>% 
    mutate(Lat = if_else(!is.na(latInt) &is.na(Lat),latInt,Lat),
           Long = if_else(!is.na(longInt)&is.na(Long),longInt,Long),
           locNum = if_else(is.na(locNum),locNum2, locNum)) %>% dplyr::select(-longInt, -latInt, -locNum2) 
  rm(locsInterpolated, locsInterpolated_DF, deps, deps.small)
}
dep.data.locs.interp <- list_rbind(k) # 3207165 x 27
dep.data.locs.interp %<>% dplyr::select(-c(area, region))

saveRDS(dep.data.locs.interp, file.path("data/processing_depdata", paste0("dep.data.locs.interp", ".rds"))) # 3207165 x 27
dep.data.locs.interp <- readRDS(file.path("data/processing_depdata", paste0("dep.data.locs.interp", ".rds"))) # 3207165 x 27

sum(is.na(dep.data.locs.interp$Lat)) # 84632

################################################################################
# Fill in blanks (at beginning and ends of deployments)
################################################################################
locs <- locDataset[,c(1, 2, 3, 6, 7)] # 5 columns: depid, locNum, dttz, lat, long # 10981 x 5

dep.data.t <- dep.data.locs.interp %>% as.data.table()
locs.t <- locs %>% as.data.table() # 3207165 x 25

setkey( dep.data.t, dttz )
setkey( locs.t, dttz )

loc.near <- locs.t[dep.data.t[which(is.na(dep.data.t$Lat))],
                            on = c("depid", "dttz"),
                            roll = "nearest"][] %>% as.data.frame() # 84632 x 28
loc.near.small <- loc.near %>% 
  dplyr::transmute(depid, dttz, Lat.near=Lat, Long.near=Long) %>% 
  arrange(depid, dttz)
loc.near.small$locNum.near = paste0("near.", 1:nrow(loc.near.small))
saveRDS(loc.near.small, file.path("data/processing_depdata", paste0("loc.near", ".rds")))
# dep.data.loc.near <- readRDS(file.path("data/processing_depdata", paste0("dep.data.loc.near", ".rds")))
sum(is.na(loc.near.small$Lat)) # 0

# join near to interp dataset
dep.data.loc.near <- dep.data.locs.interp %>% left_join(loc.near.small) %>% 
  mutate(Lat = if_else(is.na(Lat), Lat.near, Lat),
         Long = if_else(is.na(Long), Long.near, Long),
         locNum = if_else(is.na(locNum), locNum.near, locNum)) %>% 
  dplyr::select(-c(Lat.near, Long.near, locNum.near)) # 3207165 x 25
sum(is.na(dep.data.loc.near$Lat)) # 0
saveRDS(dep.data.loc.near, file.path("data/processing_depdata", paste0("dep.data.loc.near", ".rds")))

# plot(dep.data.locs.interp, col="red",pch=20, main="Interpolated Positions")
# points(dep.data.loc.near, cex = 0.1, col = alpha("blue", 0.5))

################################################################################
# 0b. Load astro dive data to bring in dusk, dawn, etc.
################################################################################
# --- Found that there are some large gaps in time between surface hits that cause missing crepuscular periods
# --- tried just joining locData (instead of locData_Astro) to bring in lat/lon by nearest time stamp, then run find_astro function
# --- didn't work, bad join, 
# turns out there are duplicate date-time stamps for depid Mn220722-TDR20 (see above for details) which messes up the join
# removed that depid for now (above)
# Previous method below

# done in previous 2 sections - just the rolling assigns the 'nearest' lat/lon which could be hours away, 
# Therefore, first joined rows with matching locdata timestamp, 
# then interpolated between locdata timestamps,
# then used rolling join for values before and after locdata

# locDataset <- locDataset[,c(1, 3, 6, 7)] %>% # 4 columns: depid, dttz, lat, long
#   arrange(depid, dttz)
# 
# dep.data %<>% as.data.table()
# locDataset %<>% as.data.table()
# 
# setkey( dep.data, dttz )
# setkey( locDataset, dttz )
# 
# dep.data <- locDataset[dep.data,
#                        on = c("depid", "dttz"),
#                        roll = "nearest"][] %>% as.data.frame() # 3176305
# dep.data <- dep.data[c(1:4, 6, 8:13, 16:24)]
# saveRDS(dep.data, file.path("data/processing", paste0("dep.data.locs", ".rds")))
# dep.data <- readRDS(file.path("data/processing", paste0("dep.data.locs", ".rds")))

################################################################################
# when joining locDataset instead of locDataset_Astro, have to run through
# one depid at a time for find_Astro() to also create depid column
################################################################################
dep.data.loc.near <- readRDS(file.path("data/processing_depdata", paste0("dep.data.loc.near", ".rds")))

k <- list()
for(i in unique(dep.data.loc.near$depid)){
  cat(paste(i, "\n"))
  data <- dep.data.loc.near[which(dep.data.loc.near$depid == i),]
  k[[i]] <- find_Astronomical(longitude = data$Long, latitude = data$Lat, datetime_Local = data$dttz) %>%
    mutate(depid = i)
}

dep.astro <- list_rbind(k)  # 3207165 x 12
saveRDS(dep.astro, file.path("data/processing_depdata", paste0("dep.astro.nodups", ".rds")))
dep.astro <- readRDS(file.path("data/processing_depdata", paste0("dep.astro.nodups", ".rds")))
sum(is.na(dep.astro)) # 0

dep.data.astro <- left_join(dep.data.loc.near, dep.astro) # 3207165 x 35
# mutate(
#     dawn = as_hms(dawn),
#     srise = as_hms(srise),
#     dusk = as_hms(dusk),
#     sset = as_hms(sset))

# Add regions to dep.data from 3a.R
locations <- readRDS(file.path(dir, "data/processing_locdata", paste0("locations", ".rds")))
dep.data.astro %<>% left_join(locations) # 3207165 x 40

saveRDS(dep.data.astro, file.path("data/processing_depdata", paste0("dep.data.astro", ".rds")))
dep.data.astro <- readRDS(file.path("data/processing_depdata", paste0("dep.data.astro", ".rds"))) # 3176305 x 32, 35 w locations

sum(is.na(dep.data.astro)) # 6150035
length(unique(dep.data.astro$depid))
colSums(is.na(dep.data.astro))




################################################################################
################################################################################
# 1. Summarize total tag-on times for each deployment
################################################################################
################################################################################
# loc.months <- readRDS(file.path(dir, "data/processing", paste0("loc.months", ".rds")))

sum.depid <- dep.data.astro %>% group_by( # 41
  depid, season, year, month, month_abb) %>%
  summarise(
    max_depid_depth = max(p),
    start_dep = min(dttz),
    end_dep = max(dttz),
    hours_depid = as.numeric(round(difftime(end_dep, start_dep, units = "hours"), 1)),
    mins_depid = as.numeric(round(difftime(end_dep, start_dep, units = "mins"), 1))
  ) %>% 
  left_join(locations) %>% 
  print(n = "all")
sum(is.na(sum.depid)) # 0

write.csv(sum.depid, paste0("summary tables/sum.depid", ".csv"), row.names = F)
saveRDS(sum.depid, file.path("data/processing_depdata", paste0("sum.depid", ".rds")))
# sum.depid <- readRDS(file.path("data/processing_depdata", paste0("sum.depid", ".rds")))

sum.depid %>% group_by(area, region) %>% 
  summarise(
    n.deps = n(),
    mean.dep.hrs = mean(hours_depid),
    sum.dep.hrs = sum(hours_depid)
  )
# area        region             n.deps mean.dep.hrs sum.dep.hrs
# <fct>       <chr>               <int>        <dbl>       <dbl>
#   1 salishsea   E JdF                   7         6.94        48.6
# 2 salishsea   Swiftsure              11        22.0        242. 
# 3 salishsea   Swiftsure and JdF       1        86.2         86.2
# 4 salishsea   Swiftsure and west      1        51.6         51.6
# 5 salishsea   W JdF                  17        25.4        431. 
# 6 northcoast  northcoast              3         9.27        27.8
# 7 northisland northisland             1         3.3          3.3

################################################################################
################################################################################
# 2. Summarise time in each continuous hr_bin sequence in each deployment
################################################################################
################################################################################
sum(is.na(dep.data.astro)) # 6150035
colSums(is.na(dep.data.astro))
sum.hr.bins <- dep.data.astro %>% # 932 x 11
  group_by(depid, area, region, hour, hr_bin) %>% # 932 unique depid x hr.bin ids
  summarise(start_hr_bin = min(dttz), 
            end_hr_bin = max(dttz),
            mins_hr_bin = as.numeric(round(difftime(end_hr_bin, start_hr_bin, units = "mins"), 1))) %>%
  ungroup() %>% 
  dplyr::select(-region) %>% 
  left_join(locations)
sum(is.na(sum.hr.bins)) # 0

saveRDS(sum.hr.bins, file.path("data/processing_depdata", paste0("sum.hr.bins", ".rds")))
# sum.hr.bins <- readRDS(file.path("data/processing_depdata", paste0("sum.hr.bins", ".rds")))

################################################################################
################################################################################
# 3. Get time in each depth_bin for each each hr_bin for each deployment
################################################################################
################################################################################
dep.data.astro <- readRDS(file.path("data/processing_depdata", paste0("dep.data.astro", ".rds"))) # 3207165 x 40

sum(is.na(dep.data.astro)) # 6150035
colSums(is.na(dep.data.astro))
# depid         dttz          Lat         Long            p         Temp        pitch         roll         head      speedJJ      speedFn         year 
# 0            0            0            0            0            0          816          816      3053888          179      3094336            0 
# month    month_abb         time       season  depth_bin12  depth_bin20         hour       hr_bin         area       region         long          lat 
# 0            0            0            0            0            0            0            0            0            0            0            0 
# srise         sset         dawn         dusk     solarpos    solarnoon        night astronomical 
# 0            0            0            0            0            0            0            0 
################################################################################
# 3a. Get sequences of continuous time in each depth_bin for each each hr_bin for each deployment
################################################################################

dep.data.depth.hr.bins <- dep.data.astro %>% arrange(depid, dttz)
dep.data.depth.hr.bins$dummy.id <- paste(dep.data.depth.hr.bins$depid, dep.data.depth.hr.bins$hr_bin, dep.data.depth.hr.bins$depth_bin12, sep="-")
n <- rle(dep.data.depth.hr.bins$dummy.id)$length #get number of records in each Status sequence 16588
dep.data.depth.hr.bins$seqid_12m <- rep(c(1:length(n)),n)
dep.data.depth.hr.bins$seqid_12m <- paste(dep.data.depth.hr.bins$depid, dep.data.depth.hr.bins$hr_bin, dep.data.depth.hr.bins$depth_bin12, dep.data.depth.hr.bins$seqid_12m, sep="-")
dep.data.depth.hr.bins$dummy.id <- NULL
lev <- unique(dep.data.depth.hr.bins$seqid_12m)
dep.data.depth.hr.bins$seqid_12m %<>% factor(levels = lev) # 16588

dep.data.depth.hr.bins %<>% arrange(depid, dttz)
dep.data.depth.hr.bins$dummy.id <- paste(dep.data.depth.hr.bins$depid, dep.data.depth.hr.bins$hr_bin, dep.data.depth.hr.bins$depth_bin20, sep="-")
n <- rle(dep.data.depth.hr.bins$dummy.id)$length #get number of records in each Status sequence 12355
dep.data.depth.hr.bins$seqid_20m <- rep(c(1:length(n)),n)
dep.data.depth.hr.bins$seqid_20m <- paste(dep.data.depth.hr.bins$depid, dep.data.depth.hr.bins$hr_bin, dep.data.depth.hr.bins$depth_bin20, dep.data.depth.hr.bins$seqid_20m, sep="-")
dep.data.depth.hr.bins$dummy.id <- NULL
lev <- unique(dep.data.depth.hr.bins$seqid_20m)
dep.data.depth.hr.bins$seqid_20m %<>% factor(levels = lev) # 12355

sum(is.na(dep.data.depth.hr.bins)) # 6150035
colSums(is.na(dep.data.depth.hr.bins))
# depid         dttz          Lat         Long            p         Temp        pitch         roll         head      speedJJ      speedFn         year 
# 0            0            0            0            0            0          816          816      3053888          179      3094336            0 
# month    month_abb         time       season  depth_bin12  depth_bin20         hour       hr_bin         area       region         long          lat 
# 0            0            0            0            0            0            0            0            0            0            0            0 
# srise         sset         dawn         dusk     solarpos    solarnoon        night astronomical    seqid_12m    seqid_20m 
# 0            0            0            0            0            0            0            0            0            0 

saveRDS(dep.data.depth.hr.bins, file.path("data/processing_depdata", paste0("dep.data.depth.hr.bins", ".rds"))) # 3207165 x 42 (until join sum.depth.hr.bins below)
# dep.data.depth.hr.bins <- readRDS(file.path("data/processing_depdata", paste0("dep.data.depth.hr.bins", ".rds"))) # 3176305 x 37

################################################################################
# 3b. Summarise time in each continuous depth_bin sequence in each hr_bin in each deployment 
################################################################################

depth.hr.seq.12m <- dep.data.depth.hr.bins %>% ungroup() %>% # 16588 
  group_by(depid, area, region, hr_bin, hour, depth_bin12, seqid_12m) %>%
  summarise(
    mins_in_seq = as.numeric(round(difftime(max(dttz), min(dttz), units = "mins"), 1))) %>%
  ungroup()

depth.hr.seq.20m <- dep.data.depth.hr.bins %>% ungroup() %>% # 12355
  group_by(depid, area, region, hr_bin, hour, depth_bin20, seqid_20m) %>%
  summarise(
    mins_in_seq = as.numeric(round(difftime(max(dttz), min(dttz), units = "mins"), 1))) %>%
  ungroup()

sum(is.na(depth.hr.seq.12m)) # 0
sum(is.na(depth.hr.seq.20m)) # 0

saveRDS(depth.hr.seq.12m, file.path("data/processing_depdata", paste0("depth.hr.seq.12m", ".rds")))
saveRDS(depth.hr.seq.20m, file.path("data/processing_depdata", paste0("depth.hr.seq.20m", ".rds")))

# depth.hr.seq.12m <- readRDS(file.path("data/processing_depdata", paste0("depth.hr.seq.12m", ".rds")))
# depth.hr.seq.20m <- readRDS(file.path("data/processing_depdata", paste0("depth.hr.seq.20m", ".rds")))

################################################################################
# 3c. Roll up total time within the shallow depth for each hr_bin in each deployment
################################################################################
sum.depth.hr.seq.12m <- depth.hr.seq.12m %>% # 1840 x 3
  group_by(hr_bin, depth_bin12) %>%
  summarise(mins_in_depth12_in_hr_bin = sum(mins_in_seq)) %>%
  ungroup()
sum.depth.hr.seq.20m <- depth.hr.seq.20m %>% # 1782 x 3
  group_by(hr_bin, depth_bin20) %>%
  summarise(mins_in_depth20_in_hr_bin = sum(mins_in_seq)) %>%
  ungroup()
saveRDS(sum.depth.hr.seq.12m, file.path("data/processing_depdata", paste0("sum.depth.hr.seq.12m", ".rds")))
saveRDS(sum.depth.hr.seq.20m, file.path("data/processing_depdata", paste0("sum.depth.hr.seq.20m", ".rds")))

# sum.depth.hr.seq.12m <- readRDS(file.path("data/processing_depdata", paste0("sum.depth.hr.seq.12m", ".rds")))
# sum.depth.hr.seq.20m <- readRDS(file.path("data/processing_depdata", paste0("sum.depth.hr.seq.20m", ".rds")))

################################################################################
# 3d. join to big dataset - and make proportion only for time in shallow depths to avoid accidentally rolling up prop in deep with shallow
################################################################################
sum.depth.hr.seq.12m.shallow <- sum.depth.hr.seq.12m %>% # only 931 not 932 - should have 932 hr bins
  filter(depth_bin12 == "shallow") %>% 
  dplyr::select(-depth_bin12)
sum.depth.hr.seq.20m.shallow <- sum.depth.hr.seq.20m %>% # only 931 not 932 - should have 932 hr bins
  filter(depth_bin20 == "shallow") %>% 
  dplyr::select(-depth_bin20)

sum(sum.depth.hr.seq.12m.shallow$mins_in_depth12_in_hr_bin) # 27186.3
sum(sum.depth.hr.seq.20m.shallow$mins_in_depth20_in_hr_bin) # 31148.1

dep.data.depth.hr.bins.prop <- dep.data.depth.hr.bins %>% 
  left_join(sum.depth.hr.seq.12m.shallow) %>% 
  left_join(sum.depth.hr.seq.20m.shallow) %>% 
  full_join(sum.hr.bins) %>%
  mutate(prop_in_depth12_in_hr_bin = round(mins_in_depth12_in_hr_bin/mins_hr_bin, 3)*100,
         prop_in_depth20_in_hr_bin = round(mins_in_depth20_in_hr_bin/mins_hr_bin, 3)*100) 
sum(is.na(dep.data.depth.hr.bins.prop)) # 6088291 // 6090735 after filtering for just shallow
# 6152479 after adding back in mn220722-tdr20 and shallow only

# One hr bin only had 10 min and was always deep, so gets lost when filtered by shallow only, no shallow time in this hour bin
# mn190827-1_2019-08-27 18:00:00
# SEE EXPLORATION BELOW
# this creates na's in big data when joining so change to zeros
dep.data.depth.hr.bins.prop[which(is.na(dep.data.depth.hr.bins.prop$mins_in_depth12_in_hr_bin)),]$mins_in_depth12_in_hr_bin <- 0
dep.data.depth.hr.bins.prop[which(is.na(dep.data.depth.hr.bins.prop$mins_in_depth20_in_hr_bin)),]$mins_in_depth20_in_hr_bin <- 0
dep.data.depth.hr.bins.prop[which(is.na(dep.data.depth.hr.bins.prop$prop_in_depth12_in_hr_bin)),]$prop_in_depth12_in_hr_bin <- 0
dep.data.depth.hr.bins.prop[which(is.na(dep.data.depth.hr.bins.prop$prop_in_depth20_in_hr_bin)),]$prop_in_depth20_in_hr_bin <- 0
sum(is.na(dep.data.depth.hr.bins.prop)) # back to 6088291 :)
# with full dataset now 6150035, as was sum(is.na(dep.data.depth.hr.bins)) above

x <- dep.data.depth.hr.bins.prop[,c("hr_bin", "mins_in_depth12_in_hr_bin", "mins_in_depth20_in_hr_bin")] %>% distinct()
sum(x$mins_in_depth12_in_hr_bin) # 27186.3
sum(x$mins_in_depth20_in_hr_bin) # 31148.1
# yay! same :)

saveRDS(dep.data.depth.hr.bins.prop, file.path(dir, "data/processing_depdata", paste0("dep.data.depth.hr.bins.prop", ".rds"))) # 3176305 x 44
# dep.data.depth.hr.bins.prop <- readRDS(file.path(dir, "data/processing_depdata", paste0("dep.data.depth.hr.bins.prop", ".rds")))

################################################################################
# 3e. Roll up summary
################################################################################
sum.depth.hr.seq.12m <- sum.depth.hr.seq.12m %>% rename(depth_bin = depth_bin12)
sum.depth.hr.seq.20m <- sum.depth.hr.seq.20m %>% rename(depth_bin = depth_bin20)

sum.depth.hr.bins <- left_join( 
  sum.depth.hr.seq.12m, 
  sum.depth.hr.seq.20m) %>%
  # dplyr::filter(depth_bin == "shallow") %>%
  full_join(sum.hr.bins) %>%
  mutate(prop_in_depth12_in_hr_bin = round(mins_in_depth12_in_hr_bin/mins_hr_bin, 3)*100,
         prop_in_depth20_in_hr_bin = round(mins_in_depth20_in_hr_bin/mins_hr_bin, 3)*100) %>% 
  left_join(sum.depid) #%>% 
# dplyr::select(-depth_bin) # 932
# sum.depth.hr.bins <- sum.depth.hr.bins[c("depid", "area", "region", "season", "year", "month", "month_abb", 
#                                          "start_dep","end_dep", "hours_depid", "mins_depid",
#                                          "hr_bin", "hour", "start_hr_bin", "end_hr_bin", "mins_hr_bin",  
#                                          "depth_bin",
#                                          "mins_in_depth12_in_hr_bin", "mins_in_depth20_in_hr_bin",
#                                          "prop_in_depth12_in_hr_bin", "prop_in_depth20_in_hr_bin")]
# 1840 x 25
sum(is.na(sum.depth.hr.bins)) # 116: whenever there are no values in the deep depths for an hour bin
colSums(is.na(sum.depth.hr.bins))

# replace NAs for shallow depth with zeros in sum.depth.hr.bins before joining
sum.depth.hr.bins[which(is.na(sum.depth.hr.bins$mins_in_depth20_in_hr_bin)),]$mins_in_depth20_in_hr_bin <- 0
sum.depth.hr.bins[which(is.na(sum.depth.hr.bins$prop_in_depth20_in_hr_bin)),]$prop_in_depth20_in_hr_bin <- 0

sum(is.na(sum.depth.hr.bins)) # 0
saveRDS(sum.depth.hr.bins, file.path(dir, "data/processing_depdata", paste0("sum.depth.hr.bins", ".rds")))
# sum.depth.hr.bins <- readRDS(file.path(dir, "data/processing_depdata", paste0("sum.depth.hr.bins", ".rds"))) # 922 of just shallow

################################################################################
################################################################################

sum.depth.hr.bins.shallow <- full_join(
  sum.depth.hr.seq.12m,
  sum.depth.hr.seq.20m) %>%
  dplyr::filter(depth_bin == "shallow") %>%
  full_join(sum.hr.bins) %>%
  mutate(prop_in_depth12_in_hr_bin = round(mins_in_depth12_in_hr_bin/mins_hr_bin, 3)*100,
         prop_in_depth20_in_hr_bin = round(mins_in_depth20_in_hr_bin/mins_hr_bin, 3)*100) %>% 
  left_join(sum.depid) # 932 x 25

sum(is.na(sum.depth.hr.bins.shallow)) # 5
colSums(is.na(sum.depth.hr.bins.shallow)) # all in one hr bin (mn190827-1_2019-08-27 18:00:00) 

# Look at location of this deployment
temp <- dep.data.depth.hr.bins[which(dep.data.depth.hr.bins$depid=="mn190827-1"),]
temp.sf <- locDataset[which(locDataset$depid=="mn190827-1"),] %>% 
  st_as_sf(coords = c("Long", "Lat"), crs = 4326) %>% 
  st_transform(crs = 3005)
ggplot() +
  geom_sf(data = coast.lr.crop) +
  geom_sf(data = temp.sf, aes(colour = as.character(hour(dttz))))
# Yep, in cemore area
ggsave(filename = file.path(dir, paste0("plots/mn2019_08_27-1/locdata_mn2019_08_27-1.png")), width = 14, height = 7)
# Look at depth/time for this deployment
ggplot(data = temp) +
  geom_path(aes(x = dttz, y = -p, group = date(dttz), colour = as.character(hour)))  + # , show.legend = F
  annotate("text", x = temp$dttz[nrow(temp)/2], y = -(max(temp$p)), 
           label = paste("~", round(difftime(max(temp$dttz), min(temp$dttz),  units = c("hours")), 1), "hours")) +
  theme(panel.background = element_rect(fill = "grey80"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank()) +
  ggtitle(paste(unique(temp$season), unique(temp$year)), paste("Tag:", unique(temp$depid))) +
  labs(x=NULL, y = "Depth (m)")
# only had 10 min in hr bin, and was always deep, so was lost when filtered by shallow only, no shallow time in this hour bin
ggsave(filename = file.path(dir, paste0("plots/mn2019_08_27-1/depth_profile_mn2019_08_27-1_by_hour.png")), width = 14, height = 7)

# replace NAs for shallow depth with zeros in sum.depth.hr.bins.shallow before joining
sum.depth.hr.bins.shallow[which(is.na(sum.depth.hr.bins.shallow$depth_bin)),]$mins_in_depth12_in_hr_bin <- 0
sum.depth.hr.bins.shallow[which(is.na(sum.depth.hr.bins.shallow$depth_bin)),]$mins_in_depth20_in_hr_bin <- 0
sum.depth.hr.bins.shallow[which(is.na(sum.depth.hr.bins.shallow$depth_bin)),]$prop_in_depth12_in_hr_bin <- 0
sum.depth.hr.bins.shallow[which(is.na(sum.depth.hr.bins.shallow$depth_bin)),]$prop_in_depth20_in_hr_bin <- 0
sum.depth.hr.bins.shallow[which(is.na(sum.depth.hr.bins.shallow$depth_bin)),]$depth_bin <- "shallow"

sum(is.na(sum.depth.hr.bins.shallow)) # 0
saveRDS(sum.depth.hr.bins.shallow, file.path(dir, "data/processing_depdata", paste0("sum.depth.hr.bins.shallow", ".rds")))
# sum.depth.hr.bins.shallow <- readRDS(file.path(dir, "data/processing_depdata", paste0("sum.depth.hr.bins.shallow", ".rds"))) # 922 of just shallow

sum(sum.depth.hr.bins.shallow$mins_in_depth12_in_hr_bin) # 27186.3
sum(sum.depth.hr.bins.shallow$mins_in_depth20_in_hr_bin) # 31148.1

################################################################################
# 3d. Roll up total time within the shallow depth (and deeper than it) for each deployment
################################################################################

sum.depth.hr.depid <- sum.depth.hr.bins %>% 
  group_by(depid) %>%
  summarise(mean_mins_in_depth12_hour = round(mean(mins_in_depth12_in_hr_bin), 1),
            mean_mins_in_depth20_hour = round(mean(mins_in_depth20_in_hr_bin), 1),
            mean_prop_in_depth12_hour = round(mean(prop_in_depth12_in_hr_bin), 1),
            mean_prop_in_depth20_hour = round(mean(prop_in_depth20_in_hr_bin), 1)) %>% 
  ungroup() %>% 
  left_join(sum.depid)
# 41 x 19

sum(is.na(sum.depth.hr.depid)) # 0
saveRDS(sum.depth.hr.depid, file.path(dir, "data/processing_depdata", paste0("sum.depth.hr.depid", ".rds")))
# sum.depth.hr.depid <- readRDS(file.path(dir, "data/processing_depdata", paste0("sum.depth.hr.depid", ".rds")))
