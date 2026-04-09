# Jan 15, 2026
# Troubleshooting why the tag that spans sw to ejdf
# doesn't plot the right split.lon in ejdf for part of the deployment (3d)

rm(list = ls(all = T))
dir <- "C:/users/keppele/documents/cemore/analysis/ship_strike"
astro.data.dir <- file.path(dir, "data/astro")
source(file.path(dir, "R/0_Setup.R"))
source(file.path(dir, "R/1_load_data.R"))
################################################################################
################################################################################
# from 3d
################################################################################
################################################################################

plot.dir <- "plots/astro"
plot.dir.crep20m <- file.path(plot.dir, "crep20m")
# sum.depth.hr.bins.shallow.astro <- readRDS(file.path("data/processing", paste0("sum.depth.hr.bins.shallow.astro", ".rds")))
################################################################################

# filter for within cemore area
dep.data.depth.hr.bins.prop.astro %<>% mutate(month_abb = factor(month_abb, levels = month.abb))
sum.depth.hr.bins.shallow.astro %<>% mutate(month_abb = factor(month_abb, levels = month.abb))

ss.big <- dep.data.depth.hr.bins.prop.astro %>%  # 3064209 x 59
  dplyr::select(-c(
    Temp, pitch, roll, head, speedJJ, speedFn, season, start_hr_bin, end_hr_bin, 
    srise, sset, dawn, dusk, solarpos, solarnoon, astronomical, orig.astronomical,
    astro.01min, astro.05min, astro.15min, crep01, crep05, crep15)) %>% 
  # ss <- sum.depth.hr.bins.shallow.astro %>%  # 887 x 38
  filter(area == "salishsea") %>%
  dplyr::select(-night) %>% 
  mutate(
    month_abb = factor(month_abb, levels = month.abb),
    night = case_when(
      crep30 == "night" ~ "night",
      !crep30 == "night" ~ "day"),
    region.grp = case_when(
      region %like% "Swiftsure" ~ "Swiftsure_plus",
      region %like% "JdF" ~ "JdF",
      !region %like% "Swiftsure" & !region %like% "JdF" ~ region
    ), region.jdf = case_when(
      region %like% "JdF" ~ "JdF",
      !region %like% "JdF" ~ region
    ),
    months.grp = factor(case_when(
      month %in% c(6,7) ~ "JunJul",
      month == 8 ~ "Aug",
      month %in% c(9,10) ~ "SepOct"),
      levels = c(
        "JunJul", "Aug","SepOct"
      )),
    crep30 = factor(crep30, levels = c("day", "crep", "night")))

# # These files already include the loc.new data from below for cutting by lon
# ss <- readRDS(file.path(dir, "data/processing", paste0("ss.for.plotting", ".rds")))
# ss.sf <- readRDS(file.path(dir, "data/processing", paste0("ss.sf", ".rds"))) # 39 rows cuz 36 depids, one of which is split in 3, one is split in 2
################################################################################
ss <- ss.big %>% 
  dplyr::select(area, region, depid, loc.short, depid.short, loc.depid,  # 887 x 20 :D
                year, month, month_abb, months.grp,
                hr_bin, mins_hr_bin,
                crep30, night,
                split.lon, loc.split, loc.new, region.grp,
                prop_in_depth12_in_hr_bin, prop_in_depth20_in_hr_bin) %>%
  distinct()

# try resetting the split.lon categories
ss.big %<>%
  mutate(split.lon = factor(case_when(
    # Long < -125.31 ~ "west",
    # Long < -124.6 ~ "sw",
    # Long > -123.8 ~ "e_jdf", #visual
    # Long > -124.695 ~ "wc_jdf"), levels = c("west", "sw", "wc_jdf", "e_jdf")))
    Long < -125.31 ~ "west",
    Long < -124.6 ~ "sw",
    Long < -123.8 ~ "wc_jdf", #visual
    !Long < -123.8 ~ "e_jdf"), levels = c("west", "sw", "wc_jdf", "e_jdf")))
# saveRDS(ss.big, file.path(dir, "data/processing", paste0("ss.big.split.lon", ".rds"))) # 3064209 x 36
ss <- ss.big %>% dplyr::select(hr_bin, loc.short,  split.lon) %>% distinct()
# ss %>% nrow()
# [1] 892
ind.hr <- ss[duplicated(ss$hr_bin),]$hr_bin
ss.big %>%
  filter(hr_bin %in% ind.hr) %>% 
  arrange(hr_bin) %>% 
  dplyr::select(hr_bin, loc.short, split.lon) %>% 
  distinct()
# hr_bin loc.short split.lon
# 1           Mn200905-TDR21_2020-09-06    sw_jdf    wc_jdf
# 2           Mn200905-TDR21_2020-09-06    sw_jdf     e_jdf
# 3  Mn200905-TDR21_2020-09-06 13:00:00    sw_jdf    wc_jdf
# 4  Mn200905-TDR21_2020-09-06 13:00:00    sw_jdf     e_jdf
# 5  Mn200905-TDR21_2020-09-06 23:00:00    sw_jdf        sw
# 6  Mn200905-TDR21_2020-09-06 23:00:00    sw_jdf    wc_jdf
# 7  Mn200905-TDR21_2020-09-07 10:00:00    sw_jdf        sw
# 8  Mn200905-TDR21_2020-09-07 10:00:00    sw_jdf    wc_jdf
# 9  Mn210824-TDR24_2021-08-24 15:00:00       sww      west
# 10 Mn210824-TDR24_2021-08-24 15:00:00       sww        sw
for(i in seq_along(ind.hr)){
  temp.hr <- ss.big %>% filter(hr_bin == ind.hr[i])
  diff.time <- temp.hr %>% group_by(hr_bin, split.lon) %>% 
    summarise(diff = difftime(max(dttz), min(dttz)))
  new.split.lon <- diff.time[which(diff.time$diff == max(diff.time$diff)),]$split.lon
  ss.big[which(ss.big$hr_bin == unique(temp.hr$hr_bin)),]$split.lon <- new.split.lon
}

ss.big %<>% 
  dplyr::select(-region) %>%
  left_join(locations) %>% 
  arrange(loc.short, split.lon) %>%
  mutate(loc.split = paste(loc.short, split.lon, sep = " "),
         loc.new = case_when(
           split.lon %in% c("west", "sw") ~ split.lon,
           split.lon %in% c("wc_jdf", "e_jdf")~ "jdf"))
saveRDS(ss.big, file.path(dir, "data/processing", paste0("ss.big.for.plotting", ".rds"))) # 3064209 x 36
ss <- ss.big %>% 
  dplyr::select(area, region, depid, loc.short, depid.short, loc.depid,  # 887 x 20 :D
                year, month, month_abb, months.grp,
                hr_bin, mins_hr_bin,
                crep30, night,
                split.lon, loc.split, loc.new, region.grp,
                prop_in_depth12_in_hr_bin, prop_in_depth20_in_hr_bin) %>%
  distinct()
saveRDS(ss, file.path(dir, "data/processing", paste0("ss.for.plotting", ".rds")))

ss.sf <- ss.big  %>%
  arrange(depid, dttz, split.lon) %>%
  mutate(date = date(dttz)) %>% 
  st_as_sf(coords = c("Long", "Lat"), crs = 4326) %>%
  st_transform(crs = 3005) %>%
  group_by(depid, area, year, month, month_abb, date, hour, hr_bin, loc.short, split.lon, loc.split, loc.new) %>%
  dplyr::summarize(do_union=FALSE) %>%
  sf::st_cast("LINESTRING")

ggplot() + 
  geom_sf(data = ss.sf, aes(colour = split.lon), show.legend = T)

# the tag spanning sw to ejdf is displaying wjdf in edf area
# missing coords for that area in original locDataset?

# Get depid
dep <- unique(ss[which(ss$loc.split=="sw_jdf wc_jdf"),]$depid)
dep
# [1] "Mn200905-TDR21"
sw_jdf.sf <- ss.sf %>% filter(depid == dep)
ggplot() + 
  geom_sf(data = sw_jdf.sf, aes(colour = split.lon), show.legend = T)

# make pt sf and plot pts
ss.sf.pt <- ss.big  %>%
  mutate(date = date(dttz)) %>% 
  filter(depid == dep) %>% 
  dplyr::select(depid, area, year, month, month_abb, date, hour, hr_bin, 
                loc.short, split.lon, loc.split, loc.new, Long, Lat) %>% 
  arrange(depid, split.lon) %>%
  st_as_sf(coords = c("Long", "Lat"), crs = 4326) %>%
  st_transform(crs = 3005)
ggplot() + 
  geom_sf(data = sw_jdf.sf, aes(colour = split.lon), show.legend = T) +
  geom_sf(data = ss.sf.pt, aes(colour = split.lon), show.legend = T, alpha = 0.5)
# yep, there are some large breaks in sat hits!

ggplot() + 
  geom_sf(data = sw_jdf.sf, aes(colour = factor(date)), show.legend = T, linewidth = 4) +
  ggnewscale::new_scale_colour() +
  geom_sf(data = ss.sf.pt, aes(colour = factor(hour)), show.legend = T, alpha = 0.5)

# why are there such LONG breaks without points?
# more than one deployment? poor satelite coverage?

# Check raw locData and 1 Hz data

################################################################################
################################################################################
# From 3a
################################################################################
################################################################################
# locDataset.sf <- readRDS(file.path(dir, "data/processing", paste0("locDataset.sf", ".rds")))
# locDatasetLines.sf <- readRDS(file.path(dir, "data/processing", paste0("locDatasetLines.sf", ".rds")))
# 
# locDataset <- locDataset.sf %>% st_drop_geometry() %>% 
#   mutate(lag.hr = dplyr::lag(hour), 
#          hr.diff = abs(hour-lag.hr))
# 
# load(file.path(dir, "data/Data_Processed/locDataset.RData")) # 10982 x 10 oct 21, 41 depids, Sept 2024 = 3 deps in north coast

########################
# loc data 
########################
locDataset <- readRDS(file.path(dir, "data/processing", paste0("locDataset", ".rds")))
locDataset <- locDataset %>%
  filter(depid %in% depids) %>% # only in salish sea and not "Mn220722-TDR20"
  arrange(depid, dttz) %>% 
  group_by(depid) %>% 
  mutate(date = date(dttz),
         lag.hr = dplyr::lag(hour), 
         hr.diff = abs(hour-lag.hr)) %>% 
  ungroup()

sum.loc <- locDataset %>%
  dplyr::filter(!hr.diff == 23) %>%
  group_by(depid) %>% 
  summarise(mx.h.df.loc = max(hr.diff, na.rm = T),
            mx.lg.loc = max(time_Diff_lag, na.rm = T),
            # max.lead.loc = max(time_Diff_lead, na.rm = T),
            start.loc = min(dttz), end.loc = max(dttz)) #%>% print(n = "all")

########################
# 1 Hz
########################
load(file.path(dir, "data/Data_Processed/dataset1hz.RData")) # 3207165 - dec15 3218622, still broken, now another tag has the dups as well
dataset1hz <- dataset1hz %>% 
  filter(depid %in% depids) %>% # only in salish sea and not "Mn220722-TDR20"
  arrange(depid, dttz) %>% 
  group_by(depid) %>% 
  mutate(date = date(dttz), 
         hour = hour(dttz), 
         lag.hr = dplyr::lag(hour), 
         hr.diff = abs(hour-lag.hr),
         # funcns from James in R/JFahlbusch/pt2pt_fxns.r
         time_Diff_lag = round(as.numeric(pt2pt.back.duration(dttz, output.units='mins')), 0),
         time_Diff_lead = round(as.numeric(pt2pt.duration(dttz, output.units='mins')), 0)) %>% 
  ungroup()

sum.1hz <- dataset1hz %>%
  dplyr::filter(!hr.diff == 23) %>%
  group_by(depid) %>% 
  summarise(mx.h.df1hz = max(hr.diff, na.rm = T),
            # mx.lg.1hz = max(time_Diff_lag, na.rm = T),
            # max.lead.1hz = max(time_Diff_lead, na.rm = T),
            start.1hz = min(dttz), end.1hz = max(dttz)) #%>% print(n = "all")
sum.loc.1hz <- sum.loc %>% full_join(sum.1hz) %>% #%>% print(n = "all")
  mutate(start.diff = round(as.numeric(difftime(start.loc,  start.1hz, units = "mins")), 0),
         end.diff   = round(as.numeric(difftime(end.loc, end.1hz, units = "mins")), 0)) %>% 
  arrange(desc(mx.lg.loc))
# no gaps in 1hz dataset
sum.loc.1hz %>% print(n = "all")
# depid        mx.h.df.loc mx.lg.loc start.loc           end.loc             mx.h.df1hz start.1hz           end.1hz             start.diff end.diff
# <chr>              <int>     <dbl> <dttm>              <dttm>                   <int> <dttm>              <dttm>                   <dbl>    <dbl>
#  1 Mn200905-TD…           8    480.   2020-09-05 10:05:06 2020-09-08 23:59:03          1 2020-09-05 09:48:11 2020-09-09 00:02:41         17       -4
#  2 Mn210608-TD…           7    412.   2021-06-08 15:42:32 2021-06-11 08:19:03          1 2021-06-08 15:37:01 2021-06-11 13:40:36          6     -322
#  3 Mn210607-TD…           7    398.   2021-06-07 17:13:44 2021-06-09 10:26:56          1 2021-06-07 17:08:12 2021-06-09 15:23:49          6     -297
#  4 Mn210608-TD…           5    300.   2021-06-08 14:23:52 2021-06-11 10:03:04          1 2021-06-08 14:12:01 2021-06-11 10:05:03         12       -2
#  5 Mn200905-TD…           5    253.   2020-09-05 10:54:47 2020-09-09 04:02:34          1 2020-09-05 10:43:02 2020-09-09 04:12:44         12      -10
#  6 mn190827-1             4    245    2019-08-27 14:05:00 2019-08-27 18:10:00          1 2019-08-27 13:42:58 2019-08-27 18:10:10         22        0
#  7 Mn200905-TD…           4    221.   2020-09-05 10:58:42 2020-09-07 11:34:19          1 2020-09-05 10:58:02 2020-09-07 14:58:17          1     -204
#  8 Mn200904-TD…           3    168.   2020-09-04 14:16:08 2020-09-07 11:35:21          1 2020-09-04 14:14:02 2020-09-07 11:36:41          2       -1
#  9 mn200903-2             2    132.   2020-09-03 10:28:20 2020-09-03 16:33:52          1 2020-09-03 10:18:08 2020-09-03 19:05:51         10     -152
# 10 Mn250812-TD…           2    109.   2025-08-12 15:23:57 2025-08-12 21:03:22          1 2025-08-12 14:40:33 2025-08-12 21:40:29         43      -37
# 11 mn170910-1             1     76.2  2017-09-10 11:35:14 2017-09-10 14:35:26          1 2017-09-10 11:28:43 2017-09-10 14:35:43          7        0
# 12 Mn220722-CA…           1     46.2  2022-07-22 14:32:04 2022-07-22 21:09:22          1 2022-07-22 14:06:33 2022-07-22 21:50:23         26      -41
# 13 Mn210824-TD…           1     43.9  2021-08-24 10:17:55 2021-08-26 13:48:18          1 2021-08-24 10:16:03 2021-08-26 13:49:23          2       -1
# 14 mn200907-2             1     36.8  2020-09-07 13:37:49 2020-09-07 16:41:21          1 2020-09-07 13:00:40 2020-09-07 16:43:27         37       -2
# 15 Mn220722-CA…           1     34    2022-07-22 11:04:50 2022-07-22 20:49:29          1 2022-07-22 10:50:20 2022-07-22 20:49:45         14        0
# 16 Mn210823-TD…           1     32.6  2021-08-23 13:35:44 2021-08-26 12:07:06          1 2021-08-23 13:26:01 2021-08-26 12:10:32         10       -3
# 17 Mn210607-TD…           1     27.3  2021-06-07 14:52:41 2021-06-08 01:42:07          1 2021-06-07 14:50:01 2021-06-08 01:49:44          3       -8
# 18 Mn221017-TD…           1     26.9  2022-10-17 12:29:50 2022-10-17 23:43:49          1 2022-10-17 12:20:09 2022-10-18 00:08:13         10      -24
# 19 Mn210823-TD…           1     22.0  2021-08-23 15:18:42 2021-08-24 22:53:01          1 2021-08-23 15:14:14 2021-08-24 22:54:32          4       -2
# 20 Mn200905-TD…           1     20.5  2020-09-05 12:22:01 2020-09-05 20:43:04          1 2020-09-05 12:12:02 2020-09-05 20:44:47         10       -2
# 21 Mn220723-TD…           1     19.9  2022-07-23 14:16:20 2022-07-23 22:15:16          1 2022-07-23 13:52:01 2022-07-23 22:20:04         24       -5
# 22 Mn210824-TD…           1     18.6  2021-08-24 11:46:43 2021-08-24 20:30:52          1 2021-08-24 11:44:01 2021-08-24 20:31:24          3       -1
# 23 Mn220722-TD…           1     16.7  2022-07-22 14:02:15 2022-07-22 18:56:39          1 2022-07-22 13:46:01 2022-07-22 18:58:11         16       -2
# 24 Mn220723-TD…           1     14.8  2022-07-23 15:29:44 2022-07-23 19:21:38          1 2022-07-23 15:15:01 2022-07-23 19:22:19         15       -1
# 25 Mn221017-TD…           1     14.0  2022-10-17 14:53:36 2022-10-17 15:53:22          1 2022-10-17 14:44:09 2022-10-17 16:00:28          9       -7
# 26 Mn210824-TD…           1     13.3  2021-08-24 12:50:07 2021-08-25 06:31:09          1 2021-08-24 12:37:01 2021-08-25 06:33:11         13       -2
# 27 Mn250812-TD…           1     13.3  2025-08-12 12:52:03 2025-08-12 14:40:24          1 2025-08-12 12:41:01 2025-08-12 14:51:09         11      -11
# 28 Mn230909-TD…           1     13.2  2023-09-09 14:00:04 2023-09-09 20:34:35          1 2023-09-09 13:48:44 2023-09-09 20:39:29         11       -5
# 29 Mn230907-TD…           1     12.9  2023-09-07 14:15:03 2023-09-08 02:31:28          1 2023-09-07 13:59:18 2023-09-08 02:34:42         16       -3
# 30 Mn230909-TD…           0     12.8  2023-09-09 15:41:51 2023-09-09 15:54:48          0 2023-09-09 15:41:25 2023-09-09 15:58:49          0       -4
# 31 Mn210824-TD…           1     12.2  2021-08-24 16:55:26 2021-08-24 20:19:00          1 2021-08-24 16:51:01 2021-08-24 20:20:06          4       -1
# 32 Mn210823-TD…           1     11.8  2021-08-23 12:46:11 2021-08-24 22:55:17          1 2021-08-23 12:44:10 2021-08-24 22:57:25          2       -2
# 33 Mn210823-TD…           1     10.4  2021-08-23 14:22:06 2021-08-24 17:27:25          1 2021-08-23 14:20:01 2021-08-24 17:27:47          2        0
# 34 Mn221018-TD…           1      9.42 2022-10-18 16:10:22 2022-10-18 18:41:32          1 2022-10-18 15:55:13 2022-10-18 18:48:51         15       -7
# 35 Mn210608-TD…           1      8.53 2021-06-08 11:26:03 2021-06-08 12:26:11          1 2021-06-08 11:18:01 2021-06-08 12:21:00          8        5
# 36 mn200905-2             1      6.98 2020-09-05 10:35:14 2020-09-05 13:45:23          1 2020-09-05 10:33:46 2020-09-05 13:49:02          1       -4

##############################
# check all gaps more than 30 min
##############################

# get end time per depid from 1 hz
ends <- sum.1hz %>% dplyr::select(depid, end.1hz) %>% distinct()
starts <- sum.1hz %>% dplyr::select(depid, start.1hz) %>% distinct()

max.diff <- 90
locDataset.x <- locDataset %>% left_join(ends) %>% left_join(starts) %>% 
  filter(dttz < end.1hz, dttz > start.1hz, abs(time_Diff_lag) > max.diff ) %>% 
  dplyr::select(time_Diff_lag, time_Diff_lead, depid, date, hour) %>% 
  distinct() %>% arrange(desc(time_Diff_lag), depid, date, hour)

# locDataset.y <- locDataset %>% left_join(ends) %>% left_join(starts) %>% 
#   filter(dttz < end.1hz, dttz > start.1hz, abs(time_Diff_lead) > max.diff)   %>% 
#   dplyr::select(time_Diff_lag, time_Diff_lead, depid, date, hour) %>% 
#   distinct() %>% arrange(desc(time_Diff_lead), depid, date, hour)
# 
# hist(locDataset$time_Diff_lag, breaks = 20)
hist(locDataset.x$time_Diff_lag, breaks = 20)
# hist(locDataset.y$time_Diff_lead)

depids.diff <- unique(locDataset.x$depid) # 6
length(depids.diff) # 10
depids.diff
# [1] "Mn200905-TDR21" "Mn210608-TDR24" "Mn210607-TDR21" "Mn210608-TDR23" "Mn200905-TDR22" "mn190827-1"    
# [7] "Mn200905-TDR23" "Mn200904-TDR20" "mn200903-2"     "Mn250812-TDR22"

locDataset.sum <- locDataset %>%
  filter(depid %in% depids.diff, time_Diff_lag > max.diff) %>% 
  group_by(depid, date, hr.diff, lag.hr, hour) %>% 
  summarise(n(), start = min(dttz), end = max(dttz), 
            max.diff.lag = round(max(time_Diff_lag, na.rm = T),0)) %>% 
  arrange(desc(max.diff.lag))
  # left_join(locDataset.x)
locDataset.sum1 <- locDataset.sum %>% filter(depid %in% depids.diff[1]) # 9am-5pm, 1pm-5pm, 5am-7am, 7pm-8pm
locDataset.sum2 <- locDataset.sum %>% filter(depid %in% depids.diff[2]) # 10am-5pm, 11am-5pm
locDataset.sum3 <- locDataset.sum %>% filter(depid %in% depids.diff[3]) # 10am-5pm
locDataset.sum4 <- locDataset.sum %>% filter(depid %in% depids.diff[4]) # 12pm-5pm, 2pm-5pm
locDataset.sum5 <- locDataset.sum %>% filter(depid %in% depids.diff[5]) # 12pm-5pm, 1pm-5pm, 2pm-5pm
locDataset.sum6 <- locDataset.sum %>% filter(depid %in% depids.diff[6]) # 2pm-6pm
locDataset.sum7 <- locDataset.sum %>% filter(depid %in% depids.diff[7]) # 1pm-5pm
locDataset.sum8 <- locDataset.sum %>% filter(depid %in% depids.diff[8]) # 2pm-5pm, 3pm-5pm
locDataset.sum9 <- locDataset.sum %>% filter(depid %in% depids.diff[9]) # 1pm-3pm
locDataset.sum10 <- locDataset.sum %>% filter(depid %in% depids.diff[10]) # 4pm-6pm

temp <- locDataset %>% filter(depid == dep & date == "2020-09-06") 
 # @ 903 am 48.21880  -123.3852
 # @ 503 pm 48.29310 -124.0900

locDataset.sum %>% print(n="all")
# depid          date       hr.diff lag.hr  hour `n()` start               end                 max.diff.lag
# <chr>          <date>       <int>  <int> <int> <int> <dttm>              <dttm>                     <dbl>
# 1 Mn200905-TDR21 2020-09-06       8      9    17     1 2020-09-06 17:03:09 2020-09-06 17:03:09          480
# 2 Mn210608-TDR24 2021-06-10       7     10    17     1 2021-06-10 17:00:35 2021-06-10 17:00:35          412
# 3 Mn210607-TDR21 2021-06-08       7     10    17     1 2021-06-08 17:00:45 2021-06-08 17:00:45          398
# 4 Mn210608-TDR24 2021-06-09       6     11    17     1 2021-06-09 17:06:08 2021-06-09 17:06:08          339
# 5 Mn210608-TDR23 2021-06-10       5     12    17     1 2021-06-10 17:02:06 2021-06-10 17:02:06          300
# 6 Mn200905-TDR22 2020-09-08       5     12    17     1 2020-09-08 17:01:55 2020-09-08 17:01:55          253
# 7 mn190827-1     2019-08-27       4     14    18     1 2019-08-27 18:10:00 2019-08-27 18:10:00          245
# 8 Mn200905-TDR21 2020-09-07       4     13    17     1 2020-09-07 17:01:47 2020-09-07 17:01:47          231
# 9 Mn200905-TDR23 2020-09-06       4     13    17     1 2020-09-06 17:04:12 2020-09-06 17:04:12          221
# 10 Mn200905-TDR22 2020-09-06       4     13    17     1 2020-09-06 17:05:00 2020-09-06 17:05:00          209
# 11 Mn200904-TDR20 2020-09-05       3     14    17     1 2020-09-05 17:02:25 2020-09-05 17:02:25          168
# 12 Mn210608-TDR23 2021-06-09       3     14    17     1 2021-06-09 17:01:28 2021-06-09 17:01:28          162
# 13 Mn200905-TDR22 2020-09-07       3     14    17     1 2020-09-07 17:00:04 2020-09-07 17:00:04          136
# 14 mn200903-2     2020-09-03       2     13    15     1 2020-09-03 15:59:14 2020-09-03 15:59:14          132
# 15 Mn250812-TDR22 2025-08-12       2     16    18     1 2025-08-12 18:31:25 2025-08-12 18:31:25          109
# 16 Mn200905-TDR21 2020-09-07       2      5     7     1 2020-09-07 07:06:18 2020-09-07 07:06:18          101
# 17 Mn200905-TDR21 2020-09-06       1     19    20     1 2020-09-06 20:56:11 2020-09-06 20:56:11           94
# 18 Mn200904-TDR20 2020-09-06       2     15    17     1 2020-09-06 17:07:06 2020-09-06 17:07:06           92


#-------------------------------------------------------------------------------
#-------------------------------------------------------------------------------
# Plot tracks to examine locations
#-------------------------------------------------------------------------------
#-------------------------------------------------------------------------------
# plot depids 
p <- locDatasetLines.sf %>% filter(area == "salishsea")

# temp remove "Mn220722-TDR20" which isn't correct in 1hz dataset
p %<>% filter(!depid == "Mn220722-TDR20")
length(unique(p$depid))
# [1] 36
depids <- unique(p$depid)

cols <- RColorBrewer::brewer.pal(8, "Paired")
ggplot(data=p)+
  geom_sf(data = coast.lr) +
  geom_sf(data=p, aes(colour = depid), linewidth=1.25) +
  scale_colour_manual(values = rep(cols,5))+
  theme(legend.position = "bottom") +
  total_ext

# just plot dep of interest
# choose how points are grouped into lines
temp.pts <- locDataset.sf %>% 
  filter(depid == dep) 
temp.pts %<>% # 719
  arrange(dttz) %>% 
  mutate(
    date = date(dttz),
    id = 1:nrow(temp.pts), 
         f.date = factor(date),
         lag.hr = dplyr::lag(hour), 
         hr.diff = abs(hour-lag.hr))

# plot by day
temp.d <- temp.pts %>% # 5
  # filter(date == "2020-09-05") %>% 
  group_by(depid, f.date, date) %>%
  dplyr::summarize(id = min(id), do_union=FALSE) %>%
  sf::st_cast("LINESTRING")

# deployment location
deployment.coords <- st_as_sf(data.frame(Lon = -124.07, Lat = 48.29016667),
                              coords = c("Lon", "Lat"),
                              crs = 4326)
ggplot()+
  geom_sf(data  = temp.d, aes(colour = date), linewidth=1.25) +
  # geom_sf(data  = temp.d, aes(colour = f.date), linewidth=1.25) +
  scale_colour_viridis_c(option = "H")+
  geom_sf(data = deployment.coords, colour = "red") +
  theme(legend.position = "bottom")
# check out the long blue line for day 2 = Sep 6

# plot satelite hits as points in order of overall time
ggplot()+
  geom_sf(data  = temp.pts, aes(colour = id), linewidth=1.25) +
  # geom_sf(data  = temp.hr, aes(colour = hour), linewidth=1.25) +
  scale_colour_viridis_c(option = "H")+
  theme(legend.position = "bottom")
# BIG jump from turquoise to neon green!

# plot by hours (have to include date!)
temp.hr <- temp.pts %>% # 77
  group_by(depid, date, f.date, hour, Hour) %>%
  dplyr::summarize(id = min(id), hr.diff = max(hr.diff), do_union=FALSE) %>%
  sf::st_cast("LINESTRING")

# plot date and hour to see time gaps
ggplot()+
  geom_sf(data  = temp.hr, aes(colour = f.date), linewidth=4) +
  scale_colour_manual(values = c("black", "grey", "red", "blue","green"), 
                      guide=guide_legend(ncol=2)) +
  ggnewscale::new_scale_colour() +
  geom_sf(data  = temp.hr, aes(colour = Hour), linewidth=1.25) +
  scale_colour_viridis_d(option = "H", 
                         guide=guide_legend(ncol=6)) +
  theme(legend.position = "bottom",
        legend.direction = "vertical")

temp.hr %>% st_drop_geometry() %>% distinct() %>% arrange(desc(hr.diff)) %>% 
  print(n="all")
# 8 hr gap sep 6th 9 am then 5 pm
# 2 hr gap sep 7th 5 am to 7 am
# 4 hr gap sep 7th 1pm to 5pm
# SATELITE DOWN? NEW DEPLOYMENT? ERROR IN PROCESSING?

locDataset %>% group_by(depid) %>% 
  summarise(max.diff = max(time_Diff_lag, na.rm = T)) %>%
  filter(max.diff > 120) %>% 
  print(n = "all")
# Oh dear, there are huge gaps for several tags...

temp.pts %>% 
  st_drop_geometry() %>% 
  mutate(date = date(dttz)) %>% 
  group_by(date, Hour) %>% 
  summarise(n()) %>% 
  print(n = "all")
