
#----------------------------------------------------------------------------------------------------------------------
#----------------------------------------------------------------------------------------------------------------------
# ROLL UP SEQUENCES
#----------------------------------------------------------------------------------------------------------------------
#----------------------------------------------------------------------------------------------------------------------
# Get times of each depid * depth_bin, each depid + hour bin  * depth_bin, each depid + astro * depth_bin, each depid + day/night * depth_bin
# (for denominators of proportion bins)

rm(list = ls(all = T))
dir <- "C:/users/keppele/documents/cemore/analysis/ship_strike"

source(file.path(dir, "R/1_load_data.R"))


# load data from 3b
# sum.deploymenttime.depid <- readRDS(file.path("data/processing", paste0("sum.deploymenttime.depid", ".rds")))
sum.deploymenttime.depid <- readRDS(file.path("data/processing", paste0("sum.depid", ".rds")))
sum.dive.data.hr.bins <- readRDS(file.path("data/processing/before nov 13/", paste0("sum.dive.data.hr.bins", ".rds")))
sum.dive.data.astro <- readRDS(file.path("data/processing/before nov 13/", paste0("sum.dive.data.astro", ".rds")))
sum.dive.data.night <- readRDS(file.path("data/processing/before nov 13/", paste0("sum.dive.data.night", ".rds")))

# load data from 3c
dive.data <- readRDS(file.path("data/processing/before nov 13/", paste0("dive.data.hrs.astro.night", ".rds"))) # 3207166 x 39

dive.seq.12m.hrs <-   readRDS(file.path("data/processing/before nov 13/", paste0("dive.seq.12m.hrs", ".rds")))
dive.seq.20m.hrs <-   readRDS(file.path("data/processing/before nov 13/", paste0("dive.seq.20m.hrs", ".rds")))
dive.seq.12m.astro <- readRDS(file.path("data/processing/before nov 13/", paste0("dive.seq.12m.astro", ".rds")))
dive.seq.20m.astro <- readRDS(file.path("data/processing/before nov 13/", paste0("dive.seq.20m.astro", ".rds")))
dive.seq.12m.night <- readRDS(file.path("data/processing/before nov 13/", paste0("dive.seq.12m.night", ".rds")))
dive.seq.20m.night <- readRDS(file.path("data/processing/before nov 13/", paste0("dive.seq.20m.night", ".rds")))

################################################################################
################################################################################
# 1a. Get sequences of continuous time in day_astro in each deployment
################################################################################
################################################################################
# SEQ_ID will change every time depid and/or day/astro changes
dive.data %<>% arrange(depid, dttz)
dive.data$dummy.id <- paste(dive.data$depid, dive.data$astro, sep="-")
n <- rle(dive.data$dummy.id)$length #get number of records in each Status sequence 105
dive.data$seqid_astro <- rep(c(1:length(n)),n)
dive.data$seqid_astro <- paste(dive.data$depid, dive.data$astro, dive.data$seqid_astro)
dive.data$dummy.id <- NULL
lev <- unique(dive.data$seqid_astro)
dive.data$seqid_astro %<>% factor(levels = lev)

################################################################################
# 1b. Summarise time in each continuous day-astro sequence in each deployment
################################################################################
sum.dive.data.astro <- dive.data %>% group_by(depid, astro, seqid_astro) %>% # 105 unique depid x astronomical ids
  summarise(start_astro = min(dttz), end_astro = max(dttz),
            secs_in_astro = as.numeric(round(difftime(end_astro, start_astro, units = "secs"), 0))) %>%
  ungroup()
saveRDS(sum.dive.data.astro, file.path("data/processing/new", paste0("sum.dive.data.astro", ".rds")))
write.csv(sum.dive.data.astro, paste0("summary tables/sum.dive.data.astro", ".csv"), row.names = F)
sum.dive.data.astro <- readRDS(file.path("data/processing/new", paste0("sum.dive.data.astro", ".rds")))

saveRDS(dive.data, file.path("data/processing/new", paste0("dive.data.periods", ".rds")))
dive.data <- readRDS(file.path("data/processing/new", paste0("dive.data.periods", ".rds")))
#-----------------------------------


################################################################################
################################################################################
# 2a. Get sequences of continuous time in each depth_bin for each each day-night period for each deployment
################################################################################
################################################################################
# SEQ_ID will change every time depid, day-astro period and/or depth_bin changes
dive.data %<>% arrange(depid, dttz)
dive.data$dummy.id <- paste(dive.data$depid, dive.data$astro, dive.data$depth_bin12, sep="-")
n <- rle(dive.data$dummy.id)$length #get number of records in each Status sequence 15766
dive.data$seqid_12m_astro <- rep(c(1:length(n)),n)
dive.data$seqid_12m_astro <- paste(dive.data$depid, dive.data$astro, dive.data$depth_bin12, dive.data$seqid_12m_astro, sep="-")
dive.data$dummy.id <- NULL
lev <- unique(dive.data$seqid_12m_astro)
dive.data$seqid_12m_astro %<>% factor(levels = lev) # 15766

dive.data %<>% arrange(depid, dttz)
dive.data$dummy.id <- paste(dive.data$depid, dive.data$astro, dive.data$depth_bin20, sep="-")
n <- rle(dive.data$dummy.id)$length #get number of records in each Status sequence 11531
dive.data$seqid_20m_astro <- rep(c(1:length(n)),n)
dive.data$seqid_20m_astro <- paste(dive.data$depid, dive.data$astro, dive.data$depth_bin20, dive.data$seqid_20m_astro, sep="-")
dive.data$dummy.id <- NULL
lev <- unique(dive.data$seqid_20m_astro)
dive.data$seqid_20m_astro %<>% factor(levels = lev) # 11531

saveRDS(dive.data, file.path("data/processing/new", paste0("dive.data.hrs.astro.astro", ".rds")))

# dive.data <- readRDS(file.path("data/processing", paste0("dive.data.hrs.astro.astro", ".rds"))) # 3207166 x 39
unique(dive.data[c('depid', 'astro')]) %>% nrow() # 58 unique depid x hr_bins (= depid + date + hr of day)

################################################################################
# 2b. Summarise time in each continuous depth_bin sequence in each day-astro period in each deployment 
################################################################################
dive.seq.12m.astro <- dive.data %>% ungroup() %>% # 15766
  mutate(depth_bin = depth_bin12) %>%
  group_by(depid, astro, depth_bin, seqid_12m_astro,
           season, year, month, month_abb) %>%
  summarise(
    # max_seqid_depth = max(p),
            start_seq = min(dttz),
            end_seq = max(dttz),
            mins_in_seq.12m = as.numeric(round(difftime(end_seq, start_seq, units = "mins"), 1)),
            secs_in_seq12m = as.numeric(round(difftime(end_seq, start_seq, units = "secs"), 0))) %>%
  dplyr::select(-c(start_seq, end_seq)) %>% 
  arrange(depid, start_seq) %>% ungroup()

dive.seq.20m.astro <- dive.data %>% ungroup() %>% # 11531
  mutate(depth_bin = depth_bin20) %>%
  group_by(depid, astro, depth_bin, seqid_20m_astro,
           season, year, month, month_abb) %>%
  summarise(
    # max_seqid_depth = max(p),
            start_seq = min(dttz),
            end_seq = max(dttz),
            mins_in_seq.20m = as.numeric(round(difftime(end_seq, start_seq, units = "mins"), 1)),
            secs_in_seq.20m = as.numeric(round(difftime(end_seq, start_seq, units = "secs"), 0))) %>%
  # secs_in_seq_plus_1 = as.numeric(round(difftime(end_seq, start_seq, units = "secs"), 0)) + 1
  # mutate(prop.seqid.depid = round(secs_in_seq/secs_in_depid*100, 2)) %>%
  dplyr::select(-c(start_seq, end_seq)) %>% 
  arrange(depid, start_seq) %>% ungroup()

saveRDS(dive.seq.12m.astro, file.path("data/processing/new", paste0("dive.seq.12m.astro", ".rds")))
saveRDS(dive.seq.20m.astro, file.path("data/processing/new", paste0("dive.seq.20m.astro", ".rds")))

dive.seq.12m.astro <- readRDS(file.path("data/processing", paste0("dive.seq.12m.astro", ".rds")))
dive.seq.20m.astro <- readRDS(file.path("data/processing", paste0("dive.seq.20m.astro", ".rds")))


################################################################################
################################################################################
# 2a. Roll up total time within the shallow depth (and deeper than it) for each astro_bin in each deployment
################################################################################
################################################################################
sum.dive.seq.12m.astro <- dive.seq.12m.astro %>% # 1840
  group_by(depid, astronomical, depth_bin,
           season, year, month, month_abb) %>%
  summarise(mins_in_depth12_in_astro = sum(mins_in_seq),
            secs_in_depth12_in_astro = sum(secs_in_seq)) %>%
  dplyr::select(depid, astronomical, depth_bin,
                season, year, month, month_abb, mins_in_depth12_in_astro, secs_in_depth12_in_astro) %>%
  ungroup()

sum.dive.seq.20m.astro <- dive.seq.20m.astro %>%  # 1782
  group_by(depid, astronomical, depth_bin,
           season, year, month, month_abb) %>%
  summarise(mins_in_depth20_in_astro = sum(mins_in_seq),
            secs_in_depth20_in_astro = sum(secs_in_seq)) %>%
  dplyr::select(depid, astronomical, depth_bin,
                season, year, month, month_abb, mins_in_depth20_in_astro, secs_in_depth20_in_astro) %>%
  ungroup()

sum.depth.bins.astro <- full_join(sum.dive.seq.12m.astro, sum.dive.seq.20m.astro) %>%
  left_join(sum.dive.data.astro) %>% 
  mutate(prop.depth.bin12 = round(secs_in_depth12_in_astro/secs_in_astro, 3)*100,
         prop.depth.bin20 = round(secs_in_depth20_in_astro/secs_in_astro, 3)*100)# %>% 
# dplyr::filter(depth_bin == "shallow") %>%
# dplyr::select(-depth_bin) # 931
sum.hr.depth.bins <- sum.hr.depth.bins[c("depid", "year", "month", "month_abb", "season", 
                                         "hr_bin" , "astronomical", "start_hr_bin", "end_hr_bin", "secs_in_hr_bin", "depth_bin" ,                                             
                                         "mins_in_depth12_in_astronomical", "mins_in_depth20_in_astronomical", "secs_in_depth12_in_astronomical", "secs_in_depth20_in_astronomical",
                                         "prop.depth.bin12", "prop.depth.bin20")]
saveRDS(sum.hr.depth.bins, file.path(dir, "data/processing", paste0("sum.hr.depth.bins", ".rds")))
sum.hr.depth.bins <- readRDS(file.path(dir, "data/processing", paste0("sum.hr.depth.bins", ".rds"))) # 1840 (931 of just shallow)

################################################################################
# 2b. Roll up total time within the shallow depth (and deeper than it) for each deployment
################################################################################

sum.depid.hr.bins <- sum.hr.depth.bins %>% 
  group_by(depid, season, year, month, month_abb) %>%
  summarise(mean_mins_in_depth12_hour = round(mean(mins_in_depth12_in_hour), 1),
            mean_mins_in_depth20_hour = round(mean(mins_in_depth20_in_hour), 1),
            mean_secs_in_depth12_hour = round(mean(secs_in_depth12_in_hour), 1),
            mean_secs_in_depth20_hour = round(mean(secs_in_depth20_in_hour), 1),
            mean_prop_in_depth12_hour = round(mean(prop.depth.bin12), 1),
            mean_prop_in_depth20_hour = round(mean(prop.depth.bin20), 1)) %>% 
  ungroup() %>% 
  left_join(sum.deploymenttime.depid)
saveRDS(sum.depid.hr.bins, file.path(dir, "data/processing", paste0("sum.depid.hr.bins", ".rds")))
sum.depid.hr.bins <- readRDS(file.path(dir, "data/processing", paste0("sum.depid.hr.bins", ".rds")))

*** now summarise by season/month/area ***
  *** add in astronomical times
##################################################################################################
*** some of Mn200904-TDR20 has no time in time-date field dttz ***
  ##################################################################################################

#################################################
# 5. summarize total time and proportion of all tag data in each hour + depth bin
#################################################
total.seconds.data <- sum(sum.deploymenttime.depid$secs_in_depid) # 3207124 seconds

sum.depth.bins12 <- dive.seq.12m %>% 
  group_by(depth_bin12) %>% 
  summarise(secs_in_depth_bin12 = sum(secs_in_seq),
            mins_in_depth_bin12 = sum(mins_in_seq)) %>%
  mutate(prop.depth.bins12 = round(secs_in_depth_bin12/total.seconds.data*100, 2)) %>% print(n = "all")

sum.depth.bins20 <- dive.seq.20m %>% 
  group_by(depth_bin20) %>% 
  summarise(secs_in_depth_bin20 = sum(secs_in_seq),
            mins_in_depth_bin20 = sum(mins_in_seq)) %>%
  mutate(prop.depth.bins20 = round(secs_in_depth_bin20/total.seconds.data*100, 2)) %>% print(n = "all")


# sum(sum.depid$secs_in_depid) # 2443202
# sum(sum.depth$secs_in_depth_bin) # 2408524 - off by ~number of seqid's minus number of depids
# sum(sum.depid$mins_in_depid) # 40720.2
# sum(sum.depth$mins_in_depth_bin) # 40014.6 - off by ~720 min ~ 
# sum(sum.depid$hours_in_depid)# 678.6
# sum(sum.depth$hours_in_depth_bin)# 666.91

# saveRDS(sum.depth.bins, file.path("data/processing", paste0("sum.depth.bins", ".rds")))
# write.csv(sum.depth.bins, paste0("summary tables/sum.depth.bins", ".csv"), row.names = F)

# ggplot() +
#   geom_col(data = sum.depth.bins, aes(x = depth_bin, y = prop.depth.bins))

#################################################
# 6. summarize proportion of time in each depth_bin for each depid
#################################################

sum.depth.bins.depid.12m <- dive.seq.12m %>% # 112
  group_by(depid,
           season, year, month, month_abb,
           depth_bin12) %>% 
  summarise(secs_in_depth_bin12 = sum(secs_in_seq),
            mins_in_depth_bin12 = sum(mins_in_seq),
            hours_in_depth_bin12= round(mins_in_depth_bin12/60), 1) %>%
  left_join(sum.deploymenttime.depid) %>% 
  mutate(prop.depth.bins12 = round(secs_in_depth_bin12/secs_in_depid*100, 2))
head(sum.depth.bins.depid.12m)
sum.depth.bins.depid.12m %>% group_by(depid) %>% summarise(sum(prop.depth.bins12)) %>% print(n="all")

sum.depth.bins.depid.20m <- dive.seq.20m %>% # 112
  group_by(depid,
           season, year, month, month_abb,
           depth_bin20) %>% 
  summarise(secs_in_depth_bin20 = sum(secs_in_seq),
            mins_in_depth_bin20 = sum(mins_in_seq),
            hours_in_depth_bin20= round(mins_in_depth_bin20/60), 1) %>%
  left_join(sum.deploymenttime.depid) %>% 
  mutate(prop.depth.bins20 = round(secs_in_depth_bin20/secs_in_depid*100, 2),
         depth_bin = factor(case_when(
           depth_bin20 == "dep<20m" ~ "shallow",
           depth_bin20 == "dep>=20m" ~ "deep")))
head(sum.depth.bins.depid.20m)
sum.depth.bins.depid.20m %>% group_by(depid) %>% summarise(sum(prop.depth.bins20)) %>% print(n="all")

sum.depth.bins.depid <- full_join(sum.depth.bins.depid.12m, sum.depth.bins.depid.20m)
# sum(sum.depid$secs_in_depid) # 2443202
# sum(sum.depth.depid$secs_in_depth_bin) # 2408524 - off by ~number of seqid's minus number of depids
# sum(sum.depid$mins_in_depid) # 40720.2
# sum(sum.depth.depid$mins_in_depth_bin) # 40014.6 - off by ~720 min ~ 
# sum(sum.depid$hours_in_depid) # 678.6
# sum(sum.depth.depid$hours_in_depth_bin) # 666.91

saveRDS(sum.depth.bins.depid, file.path("data/processing", paste0("sum.depth.bins.depid", ".rds")))
write.csv(sum.depth.bins.depid, paste0("summary tables/sum.depth.bins.depid", ".csv"), row.names = F)

# ggplot() +
#   geom_col(data = sum.depth.bins.depid, 
#            aes(x = depid, y = prop.depth.bins, fill = depth_bin), 
#            position = "dodge") +
#   facet_wrap(.~season)
# 
# ggplot() +
#   geom_col(data = sum.depth.bins.depid, 
#            aes(x = depid, y = prop.depth.bins, fill = depth_bin), 
#            position = "dodge") +
#   facet_wrap(.~month_abb)

#################################################
# 7. summarize proportion of time in each depth_bin for each season
#################################################
# season.times <- sum.deploymenttime.depid %>% group_by(season) %>% summarise(secs_in_season = sum(secs_in_depid)) %>% print(n = "all")
# 
# sum.depth.bins.season <- dive.seq %>% 
#   group_by(
#     season, depth_bin
#     # depid, year,month, month_abb,
#   ) %>% 
#   summarise(secs_in_depth_bin = sum(secs_in_seq),
#             mins_in_depth_bin = sum(mins_in_seq),
#             hours_in_depth_bin= mins_in_depth_bin/60
#   ) %>%
#   left_join(season.times) %>% 
#   mutate(prop.depth.bins = round(secs_in_depth_bin/secs_in_season*100, 2)) %>% print(n = "all")
# sum.depth.bins.season %>% group_by(season) %>% summarise(sum(prop.depth.bins)) %>% print(n="all")
# 
# sum(sum.depid$secs_in_depid)
# # 2443202
# sum(sum.depth.season$secs_in_depth_bin)
# # 2408524 - off by ~number of seqid's minus number of depids
# sum(sum.depid$mins_in_depid)
# # 40720.2
# sum(sum.depth.season$mins_in_depth_bin)
# # 40014.6 - off by ~720 min ~ 
# sum(sum.depid$hours_in_depid)
# # 678.6
# sum(sum.depth.season$hours_in_depth_bin)
# # 666.91
# 
# ### all the same as sum.depth
# saveRDS(sum.depth.bins.season, file.path("data/processing", paste0("sum.depth.bins.season", ".rds")))
# write.csv(sum.depth.bins.season, paste0("summary tables/sum.depth.bins.season", ".csv"), row.names = F)
# 
# ggplot() +
#   geom_col(data = sum.depth.bins.season, 
#            aes(x = season, y = prop.depth.bins, fill = depth_bin), 
#            position = "dodge")

#################################################
# 8. summarize time and proportion of time in each depth_bin for each month
#################################################
# month.times <- sum.deploymenttime.depid %>% group_by(month, month_abb) %>% summarise(secs_in_month = sum(secs_in_depid)) %>% print(n = "all")
# 
# sum.depth.bins.month <- dive.seq %>% 
#   group_by(
#     month, month_abb,
#     depth_bin
#     # depid, year, season,
#   ) %>% 
#   summarise(secs_in_depth_bin = sum(secs_in_seq),
#             mins_in_depth_bin = sum(mins_in_seq),
#             hours_in_depth_bin= mins_in_depth_bin/60
#   ) %>%
#   left_join(month.times) %>% 
#   mutate(prop.depth.bins = round(secs_in_depth_bin/secs_in_month*100, 2)) %>% print(n = "all")
# 
# saveRDS(sum.depth.bins.month, file.path("data/processing", paste0("sum.depth.bins.month", ".rds")))
# write.csv(sum.depth.bins.month, paste0("summary tables/sum.depth.bins.month", ".csv"), row.names = F)
# 
# ggplot() +
#   geom_col(data = sum.depth.bins.month, 
#            aes(x = month_abb, y = prop.depth.bins, fill = depth_bin), 
#            position = "dodge") 