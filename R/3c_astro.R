
#----------------------------------------------------------------------------------------------------------------------
#----------------------------------------------------------------------------------------------------------------------
#----------------------------------------------------------------------------------------------------------------------
#----------------------------------------------------------------------------------------------------------------------

rm(list = ls(all = T))
dir <- "C:/users/keppele/documents/cemore/analysis/ship_strike"
# astro.data.dir <- file.path(dir, "data/astro")
# source(file.path(dir, "R/0_Setup.R"))
source(file.path(dir, "R/1_load_data.R"))
# load data from 3b
# load(file.path(dir, "data/processing/dep.data.Rdata"))

# From 3b
dep.data <- readRDS(file.path(dir, "data/processing_depdata", paste0("dep.data.astro", ".rds"))) # 3207165 x 40
sum.hr.bins <- readRDS(file.path("data/processing_depdata", paste0("sum.hr.bins", ".rds"))) # 932 x 11
dep.data.depth.hr.bins.prop <- readRDS(file.path(dir, "data/processing_depdata", paste0("dep.data.depth.hr.bins.prop", ".rds"))) # 3207165 x 49
sum.depth.hr.bins.shallow <- readRDS(file.path(dir, "data/processing_depdata", paste0("sum.depth.hr.bins.shallow", ".rds"))) # 932 of just shallow

################################################################################
# 1. Summarise astronomical times
################################################################################
# Get mean astro times and convert mean times back to HH:MM:SS format
# astro.sum <- dep.data %>%
#   # filter(season == "Spring") %>%
#   group_by(season, month
#            # depid
#   ) %>% 
#   summarise(
#     n = n(),
#     min.dawn  =  min(dawn),
#     max.dawn  =  max(dawn),
#     mean.dawn  =  mean(difftime(dawn, as_hms(00:00:00))),
#     min.srise =  min(srise),
#     max.srise =  max(srise),
#     mean.srise = mean(difftime(srise, as_hms(00:00:00))),
#     min.dusk  =  min(dusk),
#     max.dusk  =  max(dusk),
#     mean.dusk  =  mean(difftime(dusk, as_hms(00:00:00))),
#     min.sset  =  min(sset),
#     max.sset  =  max(sset),
#     mean.sset  =  mean(difftime(sset, as_hms(00:00:00)))
#   ) %>% 
#   mutate_if(is.difftime, as_hms) %>% 
#   print(n = "all")
# # write.csv(astro.sum, paste0("summary tables/depid.astro.times", ".csv"), row.names = F) # 3207166
# write.csv(astro.sum, paste0("summary tables/season.astro.times", ".csv"), row.names = F) # 3207166

################################################################################
################################################################################
# 2a. Summarise time in each astro category in each hr_bin in each deployment 
################################################################################
################################################################################
hr.bin.astro <- dep.data %>% ungroup() %>% # 1068 x 16 - rather than 932 (# hr_bins x 2 depth_bins) because sometimes more than one astro in an hr_bin)
  group_by(depid, hour, hr_bin, astronomical, night) %>%
  summarise(start_astro_hour = min(dttz),
            end_astro_hour = max(dttz),
            mins_astro_hour = as.numeric(round(difftime(end_astro_hour, start_astro_hour, units = "mins"), 1))) %>%
  arrange(depid, start_astro_hour) %>% ungroup() %>%
  left_join(sum.hr.bins) %>% 
  # mutate(prop.astro = round(mins_astro_hour/mins_hr_bin*100, 1)) %>% 
  ungroup()
# 1068 x 16

sum(is.na(hr.bin.astro)) # 0

saveRDS(hr.bin.astro, file.path("data/processing_astro", paste0("hr.bin.astro", ".rds"))) # 1068 x 16
# hr.bin.astro <- readRDS(file.path("data/processing_astro", paste0("hr.bin.astro", ".rds"))) # 1068 x 16

################################################################################
# 2b. Designate each hr_bin to an astro category based on >1, 5, 15, or 30 min of hour bin in astro period
################################################################################
hr_bins <- unique(dep.data$hr_bin) # 932
# library(RColorBrewer)
# display.brewer.all()
# display.brewer.pal(n = 5, name = "Blues")
blues <-RColorBrewer::brewer.pal(n = 5, name = "Blues")[c(3:5)]

# first look at how much time is spent in each astronomical period per hour
hr.bin.astro %>% ggplot() +
  geom_col(aes(x = depid, y = mins_astro_hour, colour = astronomical, fill = astronomical)) +
  scale_colour_manual(values = c(blues, "black")) +
  scale_fill_manual(values = c(blues, "black")) +
  theme(axis.text.x = element_text(angle = 45))
ggsave("plots/astronomical.png", height = 7.5, width = 7.5)

# column 'night' assigns 'day' to day, dusk and dawn, and assigns 'night' to 'night'
hr.bin.astro %>% ggplot() +
  geom_col(aes(x = depid, y = mins_astro_hour, colour = night, fill = night)) +
  scale_colour_manual(values = c(blues[2], "black")) +
  scale_fill_manual(values = c(blues[2], "black")) +
  theme(axis.text.x = element_text(angle = 45))
ggsave("plots/day.night.png", height = 7.5, width = 7.5)

# hr_bins that are split between more than one astro category
hr.bin.astro %>% group_by(hr_bin) %>% summarise(n = n()) %>% filter(n>1)
# hr_bin                                   n
# 1 Mn200904-TDR20_2020-09-04 19:00:00     2
# 2 Mn200904-TDR20_2020-09-04 21:00:00     2
# 3 Mn200904-TDR20_2020-09-05 05:00:00     2

# i <- "Mn200904-TDR20_2020-09-04 19:00:00"

# create columns to hold new astronomical designation based on minimum time in astro period within an hr_bin
hr.bin.astro$astro.01min <- hr.bin.astro$astronomical
hr.bin.astro$astro.05min <- hr.bin.astro$astronomical
hr.bin.astro$astro.15min <- hr.bin.astro$astronomical
hr.bin.astro$astro.30min <- hr.bin.astro$astronomical

for(i in hr_bins){
  if(nrow(hr.bin.astro[which(hr.bin.astro$hr_bin == i),]) >1){
    
    if(sum(hr.bin.astro[which(hr.bin.astro$hr_bin == i),]$astronomical == "dusk") == 1){
      if(hr.bin.astro[which(hr.bin.astro$hr_bin == i & hr.bin.astro$astronomical == "dusk"),]$mins_astro_hour > 1){
        hr.bin.astro[which(hr.bin.astro$hr_bin == i),]$astro.01min <-"dusk"
      }
      if(hr.bin.astro[which(hr.bin.astro$hr_bin == i & hr.bin.astro$astronomical == "dusk"),]$mins_astro_hour > 5){
        hr.bin.astro[which(hr.bin.astro$hr_bin == i),]$astro.05min <-"dusk"
      }
      if(hr.bin.astro[which(hr.bin.astro$hr_bin == i & hr.bin.astro$astronomical == "dusk"),]$mins_astro_hour > 15){
        hr.bin.astro[which(hr.bin.astro$hr_bin == i),]$astro.15min <-"dusk"
      }
      if(hr.bin.astro[which(hr.bin.astro$hr_bin == i & hr.bin.astro$astronomical == "dusk"),]$mins_astro_hour > 30){
        hr.bin.astro[which(hr.bin.astro$hr_bin == i),]$astro.30min <-"dusk"
      }
      
      hr.bin.astro[which(hr.bin.astro$hr_bin == i),]$mins_astro_hour <- hr.bin.astro[which(hr.bin.astro$hr_bin == i & hr.bin.astro$astronomical == "dusk"),]$mins_astro_hour
      # remove duplicate rows for each astronomical proportion of hour bins
      if(sum(hr.bin.astro[which(hr.bin.astro$hr_bin == i),]$astronomical == "dusk") == 1){
        hr.bin.astro <- hr.bin.astro[which(!(hr.bin.astro$hr_bin == i & hr.bin.astro$astronomical == "dusk")),]
      }
    }
    
    if(sum(hr.bin.astro[which(hr.bin.astro$hr_bin == i),]$astronomical == "dawn") == 1){
      if(hr.bin.astro[which(hr.bin.astro$hr_bin == i & hr.bin.astro$astronomical == "dawn"),]$mins_astro_hour > 1){
        hr.bin.astro[which(hr.bin.astro$hr_bin == i),]$astro.01min <-"dawn"
      }
      if(hr.bin.astro[which(hr.bin.astro$hr_bin == i & hr.bin.astro$astronomical == "dawn"),]$mins_astro_hour > 5){
        hr.bin.astro[which(hr.bin.astro$hr_bin == i),]$astro.05min <-"dawn"
      }
      if(hr.bin.astro[which(hr.bin.astro$hr_bin == i & hr.bin.astro$astronomical == "dawn"),]$mins_astro_hour > 15){
        hr.bin.astro[which(hr.bin.astro$hr_bin == i),]$astro.15min <-"dawn"
      }
      if(hr.bin.astro[which(hr.bin.astro$hr_bin == i & hr.bin.astro$astronomical == "dawn"),]$mins_astro_hour > 30){
        hr.bin.astro[which(hr.bin.astro$hr_bin == i),]$astro.30min <-"dawn"
      }
      
      hr.bin.astro[which(hr.bin.astro$hr_bin == i),]$mins_astro_hour <- hr.bin.astro[which(hr.bin.astro$hr_bin == i & hr.bin.astro$astronomical == "dawn"),]$mins_astro_hour
      # remove duplicate rows for each astonoimcal proportion of hour bins
      if(sum(hr.bin.astro[which(hr.bin.astro$hr_bin == i),]$astronomical == "dawn") == 1){
        hr.bin.astro <- hr.bin.astro[which(!(hr.bin.astro$hr_bin == i & hr.bin.astro$astronomical == "dawn")),]
      }
    }
  }
}
hr.bin.astro$orig.astronomical <- hr.bin.astro$astronomical
# now hr.bin.astro is 932 x 21 :) 

sum.hr.bins.astro <- hr.bin.astro %>%
  dplyr::select(-c(mins_astro_hour, start_astro_hour, end_astro_hour, astronomical)) # 932 x 17
sum(is.na(sum.hr.bins.astro)) # 0

sum.hr.bins.astro %<>% 
  mutate(
    crep01 = case_when(
      astro.01min  %in% c("dusk", "dawn") ~ "crep",
      !astro.01min %in% c("dusk", "dawn") ~ astro.01min),
    crep05 = case_when(
      astro.05min  %in% c("dusk", "dawn") ~ "crep",
      !astro.05min %in% c("dusk", "dawn") ~ astro.05min),
    crep15 = case_when(
      astro.15min  %in% c("dusk", "dawn") ~ "crep",
      !astro.15min %in% c("dusk", "dawn") ~ astro.15min),
    crep30 = case_when(
      astro.30min  %in% c("dusk", "dawn") ~ "crep",
      !astro.30min %in% c("dusk", "dawn") ~ astro.30min)) %>% 
  dplyr::select(depid, hr_bin, night, astro.01min, astro.05min, astro.15min, astro.30min, crep01, crep05, crep15, crep30, orig.astronomical)
sum(is.na(sum.hr.bins.astro)) # 0
# now hr.bin.astro is 932 x 12 
saveRDS(sum.hr.bins.astro, file.path(paste0("data/processing_astro/sum.hr.bins.astro", ".rds")))
# sum.hr.bins.astro <- readRDS(file.path(paste0("data/processing_astro/sum.hr.bins.astro", ".rds")))

# Join astro data to big data
dep.data.depth.hr.bins.prop.astro <- dep.data.depth.hr.bins.prop %>% left_join(dplyr::select(sum.hr.bins.astro, -night))
sum(is.na(dep.data.depth.hr.bins.prop.astro)) # no dup 6150035
sum(is.na(dep.data.depth.hr.bins.prop)) # no dup 6150035

saveRDS(dep.data.depth.hr.bins.prop.astro, file.path("data/processing_astro", paste0("dep.data.depth.hr.bins.prop.astro", ".rds")))
# dep.data.depth.hr.bins.prop.astro <- readRDS(file.path("data/processing_astro", paste0("dep.data.depth.hr.bins.prop.astro", ".rds")))

####################################################################################################
################################################################################
# ----- ERRORS ----- GO BACK UP AND TRY JOINING LOCDATA TO DEP.DATA AND RUNNING FIND_ASTRO.R
#     (INSTEAD OF JUST JOINING LOCDATA_ASTRO) TO GET LAT/LON AND ASTRO PERIODS INTO DATASET
################################################################################
################################################################################
### RUNNING FIND_ASTRO.R ON THE DEP.DATA (WITH LOCDATA JOINED) INSTEAD OF JOINING LOCDATA_ASTRO TO DEP.DATA FIXED THE ERRORS!!!
# HAD TO TEMPORARILY IGNORE DUP TIMESTAMP ISSUE BY REMOVING A DEPID, AND ONE DUP TIMESTAMP IN LOCDATA (NOT TOO IMP - DOESN'T CHANGE ASTRO TIME MUCH)

length(hr_bins) == nrow(hr.bins)
# [1] 932 vs. 935 - should be one per hr_bin = 932
unique(hr.bins$hr_bin) %>% length()
# [1] 932 = correct number of seqid_hr_bin
# currently 922 vs. 925

# astro.error <- hr.bins %>% mutate(date = date(start_astro_hour)) %>% group_by(depid, seqid_hr_bin, date) %>% summarise(n = n()) %>% dplyr::filter(n>1)
# nrow(astro.error)
# astro.error
# # seqid_hr_bin                               n
# # <fct>                                  <int>
# # 1 Mn200905-TDR21 2020-09-06 20:00:00 106     2
# # 2 Mn200905-TDR21 2020-09-07 06:00:00 116     2
# # 3 Mn240913-TDR20 2024-09-13 21:00:00 881     2
# astro.error.seqid <- astro.error$seqid_hr_bin %>% as.character()
# astro.error.details <- astro.hrs %>% dplyr::filter(seqid_hr_bin %in% astro.error.seqid) #%>% select(depid, seqid_hr_bin)
# unique(astro.error.details$depid)
# astro.error.details
# 
# ################################################################################
# # *** one (106) has crepuscular time < 1 hr and all within the same hour bin, so has three astronomical periods: day, dusk, night
# ################################################################################
# astro.hrs[which(astro.hrs$seqid_hr_bin == astro.error.seqid[1]),]
# # depid           hour hr_bin    astronomical season  year month month_abb start_astro_hour       end_astro_hour         mins_astro_hour secs_astro_hour seqid_hr_bin
# # 1 Mn200905-TDR21    20 2020-09-… day          Summer  2020     9 Sep       2020-09-06 20:00:00.00 2020-09-06 20:09:10.00             9.2             550 Mn200905-TD…
# # 2 Mn200905-TDR21    20 2020-09-… dusk         Summer  2020     9 Sep       2020-09-06 20:09:11.00 2020-09-06 20:58:16.00            49.1            2945 Mn200905-TD…
# # 3 Mn200905-TDR21    20 2020-09-… night        Summer  2020     9 Sep       2020-09-06 20:58:17.00 2020-09-06 20:59:59.00             1.7             102 Mn200905-TD…
# 
# # remove the duplicate row
# hr.bins <- hr.bins[which(!duplicated(hr.bins)),]
# saveRDS(hr.bins, file.path(dir, "data/processing", paste0("hr.bins", ".rds")))
# # hr.bins <- readRDS(file.path(dir, "data/processing", paste0("hr.bins", ".rds")))
# 
# ################################################################################
# # *** 2 instances (seqid_hr_bin 116 and 881) have no crepuscular time between 
# ################################################################################
# # night and day and day and night*** == too much time between surface datapoints, miss the dusk/dawn
# # --- create interpolated lat/lon for time of dawn/dusk
# astro.hrs[which(astro.hrs$seqid_hr_bin == astro.error.seqid[2]),]
# astro.hrs[which(astro.hrs$seqid_hr_bin == astro.error.seqid[3]),]
# 
# locData_astro116 <- locDataset_Astro[which(locDataset_Astro$depid == astro.error$depid[2] & date(locDataset_Astro$dttz) == astro.error$date[2]),]
# locData_astro881 <- locDataset_Astro[which(locDataset_Astro$depid == astro.error$depid[3] & date(locDataset_Astro$dttz) == astro.error$date[2]),]
# 
# dep.data.err116 <- dep.data.astro[which(dep.data.astro$seqid_hr_bin == astro.error.seqid[2]),]
# dep.data.err116 %>% group_by(seqid_hr_bin, Lat, Long, astronomical) %>% summarise(min(dttz), max(dttz))
# 
# x116 <- dep.data.astro %>% dplyr::filter(seqid_hr_bin == astro.error.seqid[2])
# 
# # # TO INTERPOLATE - FROM IMPORT.PRH FROM JF
# # locsMove <- move::move(x=whaleLocs$Long, y=whaleLocs$Lat, time=whaleLocs$dttz, proj=CRS("+proj=longlat +ellps=WGS84 +datum=WGS84 +no_defs"),
# #                        data=whaleLocs, animal=whaleLocs$depid, sensor='unknown')
# # ## Create an interpolated location dataframe using only the time for repeated locations
# # #  from the previous step. This means that all of these locations were within (withinTime) minutes
# # #   Note: Times must be in between the first and last for the interpolation to work
# # #         local time used as the timestamps
# # locsInterpolated <- interpolateTime(locsMove,
# #                                     time = dives$dttzStart[!is.na(dives$locRep) & 
# #                                                              dives$locRep==1 & 
# #                                                              dives$locPriority > 1 &
# #                                                              dives$knownPosGap < withinTime &
# #                                                              dives$dttzStart > min(whaleLocs$dttz)& 
# #                                                              dives$dttzStart < max(whaleLocs$dttz)],
# #                                     spaceMethod='greatcircle')
# # # plot to make sure it looks ok
# # plot(locsMove, col="red",pch=20, main="Interpolated Positions")
# # points(locsInterpolated)

####################################################################################################
################################################################################
sum.depth.hr.bins.shallow.astro <- sum.depth.hr.bins.shallow %>% full_join(sum.hr.bins.astro) # 932 x 35
saveRDS(sum.depth.hr.bins.shallow.astro, file.path("data/processing_astro", paste0("sum.depth.hr.bins.shallow.astro", ".rds")))
# sum.depth.hr.bins.shallow.astro <- readRDS(file.path("data/processing_astro", paste0("sum.depth.hr.bins.shallow.astro", ".rds")))

####################################################################################################
################################################################################

# Overall astronomical period for each hour recorded in the day

################################################################################
################################################################################
# 3a. Plot depids by astro bins
################################################################################
################################################################################
# proportion of time in each astro bin per deployment 
sum.hr.bins.astro %>% ggplot() +
  geom_histogram(data = sum.hr.bins.astro, aes(x = depid,  colour = astro.01min, fill = astro.01min), position = "stack", "count") +
  scale_colour_manual(values = c(blues, "black")) +
  scale_fill_manual(values = c(blues, "black")) +
  theme(axis.text.x = element_text(angle = 45))
ggsave(paste0("plots/astro/astro.01min", ".png"), height = 7.5, width = 7.5)

sum.hr.bins.astro %>% ggplot() +
  geom_histogram(data = sum.hr.bins.astro, aes(x = depid,  colour = astro.05min, fill = astro.05min), position = "stack", "count") +
  scale_colour_manual(values = c(blues, "black")) +
  scale_fill_manual(values = c(blues, "black")) +
  theme(axis.text.x = element_text(angle = 45))
ggsave(paste0("plots/astro/astro.05min", ".png"), height = 7.5, width = 7.5)

sum.hr.bins.astro %>% ggplot() +
  geom_histogram(data = sum.hr.bins.astro, aes(x = depid,  colour = astro.15min, fill = astro.15min), position = "stack", "count") +
  scale_colour_manual(values = c(blues, "black")) +
  scale_fill_manual(values = c(blues, "black")) +
  theme(axis.text.x = element_text(angle = 45))
ggsave(paste0("plots/astro/astro.15min", ".png"), height = 7.5, width = 7.5)

sum.hr.bins.astro %>% ggplot() +
  geom_histogram(data = sum.hr.bins.astro, aes(x = depid,  colour = astro.30min, fill = astro.30min), position = "stack", "count") +
  scale_colour_manual(values = c(blues, "black")) +
  scale_fill_manual(values = c(blues, "black")) +
  theme(axis.text.x = element_text(angle = 45))
ggsave(paste0("plots/astro/astro.30min", ".png"), height = 7.5, width = 7.5)

################################################################################
# day vs. night
sum.hr.bins.astro %>% ggplot() +
  geom_histogram(data = sum.hr.bins.astro, aes(x = depid,  colour = night, fill = night), position = "stack", "count") +
  scale_colour_manual(values = c(blues[2], "black")) +
  scale_fill_manual(values = c(blues[2], "black")) +
  theme(axis.text.x = element_text(angle = 45))
ggsave(paste0("plots/astro/night", ".png"), height = 7.5, width = 7.5)

################################################################################
# day vs. night vs. crep combined
sum.hr.bins.astro %>% ggplot() +
  geom_histogram(data = sum.hr.bins.astro, aes(x = depid,  colour = crep01, fill = crep01), position = "stack", "count") +
  scale_colour_manual(values = c(blues[c(1,2)], "black")) +
  scale_fill_manual(values = c(blues[c(1,2)], "black")) +
  theme(axis.text.x = element_text(angle = 45))
ggsave(paste0("plots/astro/astro.01min", ".png"), height = 7.5, width = 7.5)

sum.hr.bins.astro %>% ggplot() +
  geom_histogram(data = sum.hr.bins.astro, aes(x = depid,  colour = crep05, fill = crep05), position = "stack", "count") +
  scale_colour_manual(values = c(blues[c(1,2)], "black")) +
  scale_fill_manual(values = c(blues[c(1,2)], "black")) +
  theme(axis.text.x = element_text(angle = 45))
ggsave(paste0("plots/astro/astro.05min", ".png"), height = 7.5, width = 7.5)

sum.hr.bins.astro %>% ggplot() +
  geom_histogram(data = sum.hr.bins.astro, aes(x = depid,  colour = crep15, fill = crep15), position = "stack", "count") +
  scale_colour_manual(values = c(blues[c(1,2)], "black")) +
  scale_fill_manual(values = c(blues[c(1,2)], "black")) +
  theme(axis.text.x = element_text(angle = 45))
ggsave(paste0("plots/astro/astro.15min", ".png"), height = 7.5, width = 7.5)

sum.hr.bins.astro %>% ggplot() +
  geom_histogram(data = sum.hr.bins.astro, aes(x = depid,  colour = crep30, fill = crep30), position = "stack", "count") +
  scale_colour_manual(values = c(blues[c(1,2)], "black")) +
  scale_fill_manual(values = c(blues[c(1,2)], "black")) +
  theme(axis.text.x = element_text(angle = 45))
ggsave(paste0("plots/astro/astro.30min", ".png"), height = 7.5, width = 7.5)

sum.hr.bins.astro %>% group_by(night, orig.astronomical) %>% summarise(n())
# night orig.astronomical `n()`
# 1 day   dawn                  8
# 2 day   day                 637
# 3 day   dusk                  7
# 4 night night               280

dep.data.depth.hr.bins %>% group_by(night, astronomical) %>% summarise(n())
# night astronomical   `n()`
# <chr> <chr>          <int>
#   1 day   dawn          133889
# 2 day   day          2032056
# 3 day   dusk          191508
# 4 night night         849712

# So dawn, dusk and day combined to create day in day vs. night

# # plotting moved to their own files 3d:3g
