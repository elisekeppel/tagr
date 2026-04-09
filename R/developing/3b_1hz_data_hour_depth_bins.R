################################################################################
################################################################################
# EXPLORE TAG DATA
# Get sum times of each depid, each depid + hour bin, each depid + astro, each depid + day/night
# (for denominators of proportion bins)
################################################################################
################################################################################

rm(list = ls(all = T))

dir <- "C:/users/keppele/documents/cemore/analysis/ship_strike"
source(file.path(dir, "R/1_load_data.R"))

# load(file.path(dir, "data/Data_Processed/locDataset.RData")) # 10982
# load("data/diveDataset_Feeding.RData")
load(file.path(dir, "data/Data_Processed/dataset1hz.RData")) # 3207165
# load(file.path(dir, "data/Data_Processed/diveDataset_Astro.RData")) # 10982 x 26 - obj name is actually locDataset_Astro
# load("data/lungeDataset.RData")
# load("data/SummaryDataset.RData")

# (cemore only)
# locDataset <- readRDS(file.path(dir, "data/processing", paste0("locDataset_cemore", ".rds"))) # 10809

################################################################################
# DISCOVERED ISSUE NOV 5 - DEPID Mn220722-TDR20 has 2 rows for 4755 timestamps (with different depths, speds, pitch, etc.)
################################################################################
# dup <- dataset1hz %>% group_by(depid, dttz) %>% summarise(n = n()) %>% dplyr::filter(n > 1) # 4755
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

*** to fix ***
  *** EK found error : duplicaitons of many but not all records in one depid ***
  *** Lisa and James found error in rounding of timestamps and will fix for that depid ***
  # remove Mn220722-TDR20 for now
  dataset1hz <- dataset1hz[which(!dataset1hz$depid == "Mn220722-TDR20"),] # 3,176,305
locDataset <- locDataset[which(!locDataset$depid == "Mn220722-TDR20"),] # 10919
# locDataset_Astro <- locDataset_Astro[which(!locDataset_Astro$depid == "Mn220722-TDR20"),] # 10920
# dup <- dataset1hz %>% group_by(depid, dttz) %>% summarise(n = n()) %>% dplyr::filter(n > 1) # none

################################################################################
# How is locdata? - just one timestamp replicated from one depid
################################################################################
# dup.loc <- locDataset %>% group_by(depid, dttz) %>% summarise(n = n()) %>% dplyr::filter(n > 1) # just one
# dup.loc.id <- unique(dup.loc$depid) # just one depid "mn200905-2"
# dup.loc.rows <- locDataset[which(locDataset$depid %in% dup.loc.id & locDataset$dttz %in% unique(dup.loc$dttz)),] # 9510 (only one dup of each)
# dup.loc.dep <- locDataset[which(locDataset$depid == dup.loc.id),] # view the whole deployment (30860 x 13)
# unique(date(dup.loc.dep$dttz)) # "2020-09-05"

*** to fix ***
  # remove one of the two lines for now - not a big change
  
  err.locDataset <- locDataset[which(locDataset$dttz == "2020-09-05 11:11:51.00"),]
err.loc <- which(locDataset$dttz == "2020-09-05 11:11:51.00")[2]
locDataset <- locDataset[c(1:(err.loc-1), (err.loc +1):nrow(locDataset)),]
# locDataset_Astro <- locDataset_Astro[c(1:(err.loc-1), (err.loc +1):nrow(locDataset_Astro)),]
# dup.loc <- locDataset %>% group_by(depid, dttz) %>% summarise(n = n()) %>% dplyr::filter(n > 1) # none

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

dep.data <- dataset1hz %>%  # 3207165 x 22 - 3176305 without Mn220722-TDR20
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
  arrange(depid, dttz) %>% 
  mutate(hour = hour(dttz),
         hr_bin = cut(dttz, breaks = "1 hour"),
         hr_bin = paste(depid, hr_bin, sep = "_"))

rownames(dep.data) <- c(1:nrow(dep.data))  
dep.data <- dep.data %>% left_join(sum.depid[,c("depid", "area", "region")])

sum(is.na(dataset1hz))
sum(is.na(dep.data))

# filter for those in cemore area
# dep.data <- dep.data %>% filter(area == "salish sea")

################################################################################
# 0b. Load astro dive data to bring in dusk, dawn, etc.
################################################################################
# --- Found that there are some large gaps in time between surface hits that cause missing crepuscular periods
# --- tried just joining locData (instead of locData_Astro) to bring in lat/lon by nearest time stamp, then run find_astro function
# --- didn't work, bad join, 
# turns out there are duplicate date-time stamps for depid Mn220722-TDR20 (see above for details) which messes up the join
# removed that depid for now (above)
# Previous method below

locDataset <- locDataset[,c(1, 3, 6, 7)] %>% # 4 columns
  arrange(depid, dttz)

dep.data %<>% as.data.table()
locDataset %<>% as.data.table()

setkey( dep.data, dttz )
setkey( locDataset, dttz )

dep.data <- locDataset[dep.data,
                       on = c("depid", "dttz"),
                       roll = "nearest"][] %>% as.data.frame() # 3176305
dep.data <- dep.data[c(1:4, 6, 8:13, 16:26)]

# when joining locDataset instead of locDataset_Astro, have to run through one depid at a time for find_Astro() to also create depid column
k <- list()
for(i in unique(dep.data$depid)){
  cat(paste(i, "\n"))
  data <- dep.data[which(dep.data$depid == i),]
  k[[i]] <- find_Astronomical(longitude = data$Long, latitude = data$Lat, datetime_Local = data$dttz) %>%
    mutate(depid = i)
}

dep.astro <- list_rbind(k)  # 3176305 x 12
saveRDS(dep.astro, file.path("data/processing", paste0("dep.astro", ".rds")))
dep.astro <- readRDS(file.path("data/processing", paste0("dep.astro", ".rds")))

dep.data <- left_join(dep.data, dep.astro)
# mutate(
#     dawn = as_hms(dawn),
#     srise = as_hms(srise),
#     dusk = as_hms(dusk),
#     sset = as_hms(sset))
saveRDS(dep.data, file.path("data/processing", paste0("dep.data", ".rds")))
dep.data <- readRDS(file.path("data/processing", paste0("dep.data", ".rds"))) # 3176305 x 32
sum(is.na(dep.data)) # 6200387

dep.data.long <- dep.data %>% 
  pivot_longer(cols = c(depth_bin12, depth_bin20), names_to = "depth_bin", values_to = "shallow")
sum(is.na(dep.data.long)) # 12400774 
saveRDS(dep.data.long, file.path("data/processing", paste0("dep.data.long", ".rds"))) # 6352610 x 32
# dep.data.long <- readRDS(file.path("data/processing", paste0("dep.data.long", ".rds")))

################################################################################
################################################################################
# 1. Summarize total tag-on times for each deployment
################################################################################
################################################################################
sum.depid <- dep.data %>% group_by( # 41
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
sum(is.na(sum.depid))

write.csv(sum.depid, paste0("summary tables/sum.depid", ".csv"), row.names = F)
saveRDS(sum.depid, file.path("data/processing", paste0("sum.depid", ".rds")))
sum.depid <- readRDS(file.path("data/processing", paste0("sum.depid", ".rds")))

sum.depid %>% group_by(area, region) %>% 
  summarise(
    n.deps = n(),
    mean.dep.hrs = mean(hours_depid),
    sum.dep.hrs = sum(hours_depid)
  )
# area        region                n.deps mean.dep.hrs sum.dep.hrs
# <chr>       <chr>                  <int>        <dbl>       <dbl>
# 1 northcoast  NA                         3         9.27        27.8
# 2 northisland NA                         1         3.3          3.3
# 3 salishsea   E JdF                      7         6.94        48.6
# 4 salishsea   Swiftsure                 11        22.0        242. 
# 5 salishsea   Swiftsure and further      2        68.9        138. 
# 6 salishsea   W-Central JdF             17        25.4        431. 
################################################################################
################################################################################
# 2. Summarise time in each continuous hr_bin sequence in each deployment
################################################################################
################################################################################
hr.bins <- dep.data %>% # 922 x 2
  group_by(depid, hour, hr_bin) %>% # 932 unique depid x hr.bin ids
  summarise(start_hr_bin = min(dttz), 
            end_hr_bin = max(dttz),
            mins_hr_bin = as.numeric(round(difftime(end_hr_bin, start_hr_bin, units = "mins"), 1))) %>%
  ungroup()
sum(is.na(hr.bins))
saveRDS(hr.bins, file.path("data/processing", paste0("hr.bins", ".rds")))
# hr.bins <- readRDS(file.path("data/processing", paste0("hr.bins", ".rds")))

################################################################################
################################################################################
# 3a. Get sequences of continuous time in each depth_bin for each each hr_bin for each deployment
################################################################################
################################################################################
# dep.data <- readRDS(file.path("data/processing", paste0("dep.data", ".rds"))) # 3176305 x 32

dep.data.depth.bins <- dep.data %>% arrange(depid, dttz)
dep.data.depth.bins$dummy.id <- paste(dep.data.depth.bins$depid, dep.data.depth.bins$hr_bin, dep.data.depth.bins$depth_bin12, sep="-")
n <- rle(dep.data.depth.bins$dummy.id)$length #get number of records in each Status sequence 16465
dep.data.depth.bins$seqid_12m <- rep(c(1:length(n)),n)
dep.data.depth.bins$seqid_12m <- paste(dep.data.depth.bins$depid, dep.data.depth.bins$hr_bin, dep.data.depth.bins$depth_bin12, dep.data.depth.bins$seqid_12m, sep="-")
dep.data.depth.bins$dummy.id <- NULL
lev <- unique(dep.data.depth.bins$seqid_12m)
dep.data.depth.bins$seqid_12m %<>% factor(levels = lev) # 16465

dep.data.depth.bins %<>% arrange(depid, dttz)
dep.data.depth.bins$dummy.id <- paste(dep.data.depth.bins$depid, dep.data.depth.bins$hr_bin, dep.data.depth.bins$depth_bin20, sep="-")
n <- rle(dep.data.depth.bins$dummy.id)$length #get number of records in each Status sequence 12246
dep.data.depth.bins$seqid_20m <- rep(c(1:length(n)),n)
dep.data.depth.bins$seqid_20m <- paste(dep.data.depth.bins$depid, dep.data.depth.bins$hr_bin, dep.data.depth.bins$depth_bin20, dep.data.depth.bins$seqid_20m, sep="-")
dep.data.depth.bins$dummy.id <- NULL
lev <- unique(dep.data.depth.bins$seqid_20m)
dep.data.depth.bins$seqid_20m %<>% factor(levels = lev) # 12246

saveRDS(dep.data.depth.bins, file.path("data/processing/new", paste0("dep.data.depth.bins", ".rds")))

# # SEQ_ID will change every time depid, hour/hour_bin and/or depth_bin changes
dep.data.long.depth.bins <- dep.data.long %>% arrange(depid, depth_bin, dttz) %>%
  mutate(dummy.id = paste(depid, depth_bin, hr_bin, shallow, sep="-"))
n <- rle(dep.data.long.depth.bins$dummy.id)$length #get number of records in each sequence 28711
dep.data.long.depth.bins %<>% dplyr::select(-dummy.id) %>% 
  mutate(seqid_depth_hr_bin = paste(depid, depth_bin, hr_bin, shallow, rep(c(1:length(n)),n)),
         seqid_depth_hr_bin = factor(seqid_depth_hr_bin, levels = unique(seqid_depth_hr_bin)))
sum(is.na(dep.data.long.depth.bins)) # 12400774

saveRDS(dep.data.long.depth.bins, file.path("data/processing", paste0("dep.data.long.depth.bins", ".rds")))
# dep.data.long.depth.bins <- readRDS(file.path("data/processing", paste0("dep.data.long.depth.bins", ".rds"))) # 6352610 x 33

################################################################################
# 3b. Summarise time in each continuous depth_bin sequence in each hr_bin in each deployment 
################################################################################

##################################################################################
# FROM HERE
##############################################################################

