
################################################################################
################################################################################
# 4a. Summarise time in each night category in each hr_bin in each deployment 
################################################################################
################################################################################

dep.data.night <- readRDS(file.path("data/processing", paste0("dep.data.night.hr.bins.depth", ".rds"))) # 3207166 x 37
sum.dep.data.hr.bins <- readRDS(file.path("data/processing", paste0("sum.dep.data.hr.bins", ".rds"))) # 932 x 7

# don't need to get sequences since only can switch up to one time per night period per hr_bin
night.hrs <- dep.data.night %>% ungroup() %>% # 986 x 12 - 986 rather than 932 (# hr_bins) because sometimes more than one day/night in an hr_bin)
  group_by(depid, hour, hr_bin, night
           # season, year, month, month_abb
  ) %>%
  summarise(start_night_hour = min(dttz),
            end_night_hour = max(dttz),
            mins_night_hour = as.numeric(round(difftime(end_night_hour, start_night_hour, units = "mins"), 0))) %>%
  arrange(depid, start_night_hour) %>% ungroup() %>%
  left_join(sum.dep.data.hr.bins) %>% 
  mutate(prop.night = round(mins_night_hour/mins_hr_bin, 3)*100)

saveRDS(night.hrs, file.path("data/processing", paste0("night.hrs", ".rds"))) # 986

################################################################################
# 4b. Designate nightnomical period to each night category based on >1, 5, 10, or 30 min of hour bin in night period
################################################################################
hr_bins <- unique(sum.dep.data.hr.bins$seqid_hr_bin) # 922

# first look at how much time is spent in each day/nt period per hour
night.hrs %>% ggplot() +
  geom_col(data = night.hrs, aes(x = depid, y = mins_night_hour, colour = night, fill = night)) +
  theme(axis.text.x = element_text(angle = 45))
ggsave("plots/day.night.png", height = 7.5, width = 7.5)

# create columns to hold new nightnomical designation based on minimum time in night period within an hr_bin
sum.night.hrs <- night.hrs
sum.night.hrs$night.01min <- sum.night.hrs$night
sum.night.hrs$night.05min <- sum.night.hrs$night
sum.night.hrs$night.15min <- sum.night.hrs$night
sum.night.hrs$night.30min <- sum.night.hrs$night

for(i in hr_bins){
  if(nrow(sum.night.hrs[which(sum.night.hrs$seqid_hr_bin == i),]) >1){
    
    if(sum(sum.night.hrs[which(sum.night.hrs$seqid_hr_bin == i),]$night == "night") == 1){
      if(sum.night.hrs[which(sum.night.hrs$seqid_hr_bin == i & sum.night.hrs$night == "night"),]$mins_night_hour > 1){
        sum.night.hrs[which(sum.night.hrs$seqid_hr_bin == i),]$night.01min <-"night"
      }
      if(sum.night.hrs[which(sum.night.hrs$seqid_hr_bin == i & sum.night.hrs$night == "night"),]$mins_night_hour > 5){
        sum.night.hrs[which(sum.night.hrs$seqid_hr_bin == i),]$night.05min <-"night"
      }
      if(sum.night.hrs[which(sum.night.hrs$seqid_hr_bin == i & sum.night.hrs$night == "night"),]$mins_night_hour > 15){
        sum.night.hrs[which(sum.night.hrs$seqid_hr_bin == i),]$night.15min <-"night"
      }
      if(sum.night.hrs[which(sum.night.hrs$seqid_hr_bin == i & sum.night.hrs$night == "night"),]$mins_night_hour > 30){
        sum.night.hrs[which(sum.night.hrs$seqid_hr_bin == i),]$night.30min <-"night"
      }
      
      sum.night.hrs[which(sum.night.hrs$seqid_hr_bin == i),]$mins_night_hour <- sum.night.hrs[which(sum.night.hrs$seqid_hr_bin == i & sum.night.hrs$night == "night"),]$mins_night_hour
      # remove duplicate rows for each night proportion of hour bins
      if(sum(sum.night.hrs[which(sum.night.hrs$seqid_hr_bin == i),]$night == "night") == 1){
        sum.night.hrs <- sum.night.hrs[which(!(sum.night.hrs$seqid_hr_bin == i & sum.night.hrs$night == "night")),]
      }
    }
  }}
    
# sum.night.hrs <- sum.night.hrs %>% dplyr::select(-c(nightnomical, mins_night_hour, prop.night, start_night_hour, end_night_hour))
saveRDS(sum.night.hrs, file.path(dir, "data/processing", paste0("sum.night.hrs", ".rds")))
sum.night.hrs <- readRDS(file.path(dir, "data/processing", paste0("sum.night.hrs", ".rds")))

# Overall nightnomical period for each hour recorded in the day

# proportion of time in each night bin per deployment 
sum.night.hrs %>% ggplot() +
  geom_histogram(data = sum.night.hrs, aes(x = depid,  colour = night.01min, fill = night.01min), position = "stack", "count") +
  theme(axis.text.x = element_text(angle = 45))
ggsave(paste0("plots/night/night.01min", ".png"), height = 7.5, width = 7.5)

sum.night.hrs %>% ggplot() +
  geom_histogram(data = sum.night.hrs, aes(x = depid,  colour = night.05min, fill = night.05min), position = "stack", "count") +
  theme(axis.text.x = element_text(angle = 45))
ggsave(paste0("plots/night/night.05min", ".png"), height = 7.5, width = 7.5)

sum.night.hrs %>% ggplot() +
  geom_histogram(data = sum.night.hrs, aes(x = depid,  colour = night.15min, fill = night.15min), position = "stack", "count") +
  theme(axis.text.x = element_text(angle = 45))
ggsave(paste0("plots/night/night.15min", ".png"), height = 7.5, width = 7.5)

sum.night.hrs %>% ggplot() +
  geom_histogram(data = sum.night.hrs, aes(x = depid,  colour = night.30min, fill = night.30min), position = "stack", "count") +
  theme(axis.text.x = element_text(angle = 45))
ggsave(paste0("plots/night/night.30min", ".png"), height = 7.5, width = 7.5)


dep.data.astro.night <- dep.data.astro %>% left_join(sum.night.hrs) # from 34 to 41
dep.data.astro.night$orig.night <- dep.data.astro.night$night
dep.data.astro.night$orig.night <- NULL
saveRDS(dep.data.astro.night, file.path(dir, "data/processing", paste0("dep.data.astro.night", ".rds")))
# dep.data.astro.night <- readRDS(file.path(dir, "data/processing", paste0("dep.data.astro.night", ".rds")))
# 
# # NEXT STEPS - SEE HOW MUCH TIME IN EACH night BIN IS SPENT IN EACH DEPTH 
# # (SAME AS WAS DONE FOR SEEING HOW MUCH TIME IN EACH HOUR BIN WAS SPENT IN EACH DEPTH ABOVE)
# # Already have the amount of time in shallow depth in each hr_bin - now have the night's joined
# # in 4 ways (1, 5, 15 and 30 min cut-offs)
# # so roll up the already assigned times in each shallow_depth by hour, but group on each night definition
# ################################################################################
# ################################################################################
# # 4d. Summarise night data
# ################################################################################
# ################################################################################
# sum.night.hrs <- readRDS(file.path(dir, "data/processing", paste0("sum.night.hrs", ".rds"))) # 922 = 1 row per depid hr_bin
# sum.depth.bins.hrs <- readRDS(file.path(dir, "data/processing", paste0("sum.depth.bins.hrs", ".rds"))) # 1820 (922 of just shallow) = 1 row per depid hr_bin & depth_bin
# sum.depth.bins.hrs.night <- sum.depth.bins.hrs %>% # 1820
#   full_join(sum.night.hrs) %>% # 922
#   left_join(sum.depid) # 40 = 1 row per depid
# saveRDS(sum.depth.bins.hrs.night, file.path(dir, "data/processing", paste0("sum.depth.bins.hrs.night", ".rds")))
# # sum.depth.bins.hrs.night <- readRDS(file.path(dir, "data/processing", paste0("sum.depth.bins.hrs.night", ".rds")))
# 
# std.err <- function(x, na.rm = T) sd(x)/sqrt(length(x))
# # add up amount of time (minutes) in each depth bin in each night category per depid
# night30 <- sum.depth.bins.hrs.night %>% mutate(night=night.30min) %>% # 92 depid x night periods
#   dplyr::filter(depth_bin == "shallow") %>% 
#   group_by(depid, night, season, month, mins_depid) %>%
#   summarise(depid.mins.in.night.30min = round(sum(mins_hr_bin), 0), # minutes in night bin for each depid
#             mean.hrly.mins.12m.night.30min = mean(mins_p_hour_12m, na.rm = T), # mean minutes per hour in 12 m for each night in each depid
#             mean.hrly.mins.20m.night.30min = mean(mins_p_hour_20m, na.rm = T), # mean minutes per hour in 20 m for each night in each depid
#             sd.hrly.mins.12m.night.30min = sd(mins_p_hour_12m, na.rm = T),
#             sd.hrly.mins.20m.night.30min = sd(mins_p_hour_20m, na.rm = T),
#             se.hrly.mins.12m.night.30min = std.err(mins_p_hour_12m, na.rm = T),
#             se.hrly.mins.20m.night.30min = std.err(mins_p_hour_20m, na.rm = T),
#             mean.prop.hrly.12m.night.30min = mean(prop.depth.bin12), # mean proportion
#             mean.prop.hrly.20m.night.30min = mean(prop.depth.bin20)) %>% 
#   mutate(across(where(is.numeric), round, 0))
# 
# # night30 seems to have "depid mins in night 30" totalling more than the depid mins - CHECK
# # x <- sum.depth.bins.hrs.night %>% group_by(depid, mins_depid) %>%
# #   summarise(y = sum(mins_p_hour_12m), z = unique(mins_depid) - y, z/unique(mins_depid)*100) %>% 
# #   mutate(across(where(is.numeric), round, 0))
# # no prob to this point - off by ~ up to 1% due to rounding. can go back to secs instead of mins later
# # mins more intuitive for troubleshooting for now
# # AHA! It was just that shallow and deep were both in sum.depth.bins.hrs.night so duplicating - fixed
# # x <- night30 %>% group_by(depid, mins_depid) %>%
# #   summarise(y = sum(depid.mins.in.night.30min), z = unique(mins_depid) - y, z/unique(mins_depid)*100) %>% 
# #   mutate(across(where(is.numeric), round, 0))
# 
# night15 <- sum.depth.bins.hrs.night %>% mutate(night=night.15min) %>% # 93
#   dplyr::filter(depth_bin == "shallow") %>% 
#   group_by(depid, night, season, month, mins_depid) %>%
#   summarise(depid.mins.in.night.15min = round(sum(mins_hr_bin), 0), # minutes in night bin for each depid
#             mean.hrly.mins.12m.night.15min = mean(mins_p_hour_12m, na.rm = T), # mean minutes per hour in 12 m for each night in each depid
#             mean.hrly.mins.20m.night.15min = mean(mins_p_hour_20m, na.rm = T), # mean minutes per hour in 20 m for each night in each depid
#             sd.hrly.mins.12m.night.15min = sd(mins_p_hour_12m, na.rm = T),
#             sd.hrly.mins.20m.night.15min = sd(mins_p_hour_20m, na.rm = T),
#             se.hrly.mins.12m.night.15min = std.err(mins_p_hour_12m, na.rm = T),
#             se.hrly.mins.20m.night.15min = std.err(mins_p_hour_20m, na.rm = T),
#             mean.prop.hrly.12m.night.15min = mean(prop.depth.bin12), # mean proportion
#             mean.prop.hrly.20m.night.15min = mean(prop.depth.bin20)) %>% 
#   mutate(across(where(is.numeric), round, 0))
# 
# night5 <- sum.depth.bins.hrs.night %>% mutate(night=night.05min) %>% # 94
#   dplyr::filter(depth_bin == "shallow") %>% 
#   group_by(depid, night, season, month, mins_depid) %>%
#   summarise(depid.mins.in.night.5min = round(sum(mins_hr_bin), 0), # minutes in night bin for each depid
#             mean.hrly.mins.12m.night.5min = mean(mins_p_hour_12m, na.rm = T), # mean minutes per hour in 12 m for each night in each depid
#             mean.hrly.mins.20m.night.5min = mean(mins_p_hour_20m, na.rm = T), # mean minutes per hour in 20 m for each night in each depid
#             sd.hrly.mins.12m.night.5min = sd(mins_p_hour_12m, na.rm = T),
#             sd.hrly.mins.20m.night.5min = sd(mins_p_hour_20m, na.rm = T),
#             se.hrly.mins.12m.night.5min = std.err(mins_p_hour_12m, na.rm = T),
#             se.hrly.mins.20m.night.5min = std.err(mins_p_hour_20m, na.rm = T),
#             mean.prop.hrly.12m.night.5min = mean(prop.depth.bin12), # mean proportion
#             mean.prop.hrly.20m.night.5min = mean(prop.depth.bin20)) %>% 
#   mutate(across(where(is.numeric), round, 0))
# 
# night1 <- sum.depth.bins.hrs.night %>% mutate(night=night.01min) %>% # 95
#   dplyr::filter(depth_bin == "shallow") %>% 
#   group_by(depid, night, season, month, mins_depid) %>%
#   summarise(depid.mins.in.night.1min = round(sum(mins_hr_bin), 0), # minutes in night bin for each depid
#             mean.hrly.mins.12m.night.1min = mean(mins_p_hour_12m, na.rm = T), # mean minutes per hour in 12 m for each night in each depid
#             mean.hrly.mins.20m.night.1min = mean(mins_p_hour_20m, na.rm = T), # mean minutes per hour in 20 m for each night in each depid
#             sd.hrly.mins.12m.night.1min = sd(mins_p_hour_12m, na.rm = T),
#             sd.hrly.mins.20m.night.1min = sd(mins_p_hour_20m, na.rm = T),
#             se.hrly.mins.12m.night.1min = std.err(mins_p_hour_12m, na.rm = T),
#             se.hrly.mins.20m.night.1min = std.err(mins_p_hour_20m, na.rm = T),
#             mean.prop.hrly.12m.night.1min = mean(prop.depth.bin12), # mean proportion
#             mean.prop.hrly.20m.night.1min = mean(prop.depth.bin20)) %>% 
#   mutate(across(where(is.numeric), round, 0))
# 
# 
# # 95 rows of unique depid x night period, giving the mean number of minutes per hour and mean proportion of time per hour spent in each shallow depth bin per night per depid
# mean.min.depth.p.hr.p.night.p.depid <- full_join(night30, night15) %>% full_join(night5) %>% full_join(night1) #%>% # 95
# saveRDS(mean.min.depth.p.hr.p.night.p.depid, file.path(dir, "data/processing", paste0("mean.min.depth.p.hr.p.night.p.depid", ".rds")))
# mean.min.depth.p.hr.p.night.p.depid <- readRDS(file.path(dir, "data/processing", paste0("mean.min.depth.p.hr.p.night.p.depid", ".rds")))
# 
# 
# 
# save(dep.data,
#      sum.depid,
#      sum.dep.data.hr.bins,
#      dep.data.night,
#      sum.depth.bins.hrs,
#      sum.depth.bins.hrs.depid,
#      night.hrs,
#      hr_bins,
#      sum.night.hrs,
#      sum.depth.bins.hrs.night,
#      mean.min.depth.p.hr.p.night.p.depid,
#      
#      file=file.path(dir, "data/processing/depth.time.data.Rdata"))