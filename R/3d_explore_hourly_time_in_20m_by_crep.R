# Plot boxplots of crep time within 20 m by time

#-------------------------------------------------------------------------------
# Load data and filter and wrangle to create ss.big. 
# Then scroll down to where ss.big is mentioned again and split.lon is created.
#-------------------------------------------------------------------------------

################################################################################
################################################################################
# 1. Overall
################################################################################
################################################################################

rm(list = ls(all = T))
dir <- "C:/users/keppele/documents/cemore/analysis/ship_strike"
# source(file.path(dir, "R/0_Setup.R"))
source(file.path(dir, "R/1_load_data.R"))
################################################################################

# plot.dir <- "plots/astro"
# plot.dir.crep20m <- file.path(plot.dir, "crep20m")
dep.data.depth.hr.bins.prop.astro <- readRDS(file.path("data/processing_astro", paste0("dep.data.depth.hr.bins.prop.astro", ".rds")))
# sum.depth.hr.bins.shallow.astro <- readRDS(file.path("data/processing_astro", paste0("sum.depth.hr.bins.shallow.astro", ".rds")))
################################################################################

# filter for within cemore area
dep.data.depth.hr.bins.prop.astro %<>% mutate(month_abb = factor(month_abb, levels = month.abb)) #%>% # 3207165 x 58
# filter(mins_hr_bin>30) # 3173879
# sum.depth.hr.bins.shallow.astro %<>% mutate(month_abb = factor(month_abb, levels = month.abb))

ss.big <- dep.data.depth.hr.bins.prop.astro %>%  
  dplyr::select(-c(
    Temp, pitch, roll, head, speedJJ, speedFn, season, start_hr_bin, end_hr_bin, 
    srise, sset, dawn, dusk, solarpos, solarnoon, astronomical, orig.astronomical,
    astro.01min, astro.05min, astro.15min, crep01, crep05, crep15)) %>% 
  filter(area == "salishsea") %>%
  dplyr::select(-night) %>%
  mutate(
    date = date(dttz),
    month_abb = factor(month_abb, levels = month.abb),
    # recreate night based on crep30 - originally, each night designation was assigned based on nearest available lat/lon loc.data point and timestamp, then < 30 min in dusk or dawn
    # now it's assigned based on crep assignment at timestamp and real lat/lon, or when NA then the interpolated lat/lon, then < 30 min in dusk/dawn
    night = case_when(
      crep30 == "night" ~ "night",
      !crep30 == "night" ~ "day"),
    nt_w_cr = case_when(
      crep30 == "day" ~ "day",
      !crep30 == "day" ~ "night"),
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
    crep30 = factor(crep30, levels = c("day", "crep", "night"))) %>% 
  arrange(year, month, depid, dttz)
# 3095069 x 41
unique(ss.big$depid) %>% length() # 37

# These files already include the loc.new data from below for cutting by lon
# ss <- readRDS(file.path(dir, "data/processing_astro", paste0("ss.for.plotting", ".rds")))
# ss.sf <- readRDS(file.path(dir, "data/processing_astro", paste0("ss.sf", ".rds"))) # 39 rows cuz 36 depids, one of which is split in 3, one is split in 2

unique(ss$area)
unique(ss$depid) %>% length() # 36

# overall
# tx <- aggregate(cbind(depid, hr_bin)~crep30+region+region.jdf+region.grp, ss, n_distinct)
tx <- aggregate(cbind(depid, hr_bin)~crep30, ss, n_distinct)
ss %>%
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")
ggsave(file.path(plot.dir.crep20m, paste0("1. crep20.overall", ".png")), height = 9, width = 12)

################################################################################
################################################################################
# 2. Regions
################################################################################
################################################################################
# region
ss %>% 
  group_by(region) %>% 
  summarise(depids  = length(unique(depid)),
            hr_bins = length(unique(hr_bin)))  
# region             depids hr_bins
# <chr>               <int>   <int>
#   1 E JdF                   6      46
# 2 Swiftsure              11     253
# 3 Swiftsure and JdF       1      88
# 4 Swiftsure and west      1      52
# 5 W-Central JdF          17     448

ss %>% 
  group_by(region, crep30) %>% 
  summarise(depids  = length(unique(depid)),
            hr_bins = length(unique(hr_bin)))
# region             crep30 depids hr_bins
# <chr>              <fct>   <int>   <int>
#   1 E JdF              day         6      43
# 2 E JdF              crep        2       3
# 3 Swiftsure          day        11     174
# 4 Swiftsure          crep        5      29
# 5 Swiftsure          night       5      50
# 6 Swiftsure and JdF  day         1      50
# 7 Swiftsure and JdF  crep        1       8
# 8 Swiftsure and JdF  night       1      30
# 9 Swiftsure and west day         1      30
# 10 Swiftsure and west crep        1       8
# 11 Swiftsure and west night       1      14
# 12 W-Central JdF      day        17     268
# 13 W-Central JdF      crep       12      38
# 14 W-Central JdF      night       9     142

tx <- aggregate(cbind(depid, hr_bin)~crep30+region, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~region)
ggsave(file.path(plot.dir.crep20m, paste0("crep20.region", ".png")), height = 9, width = 12)
# never have night for E jdf so must group with other jdf if using crep or day/night

#-------------------------------------------------------------------------------
# Group JdF
ss %>% 
  group_by(region.jdf) %>% 
  summarise(depids  = length(unique(depid)),
            hr_bins = length(unique(hr_bin)))
ss %>% 
  group_by(region.jdf, crep30) %>% 
  summarise(depids  = length(unique(depid)),
            hr_bins = length(unique(hr_bin)))

# region.jdf         depids hr_bins
# <chr>               <int>   <int>
#   1 JdF                    24     582
# 2 Swiftsure              11     253
# 3 Swiftsure and west      1      52

# region.jdf         crep30 depids hr_bins
# <chr>              <fct>   <int>   <int>
#   1 JdF                day        24     361
# 2 JdF                crep       15      49
# 3 JdF                night      10     172
# 4 Swiftsure          day        11     174
# 5 Swiftsure          crep        5      29
# 6 Swiftsure          night       5      50
# 7 Swiftsure and west day         1      30
# 8 Swiftsure and west crep        1       8
# 9 Swiftsure and west night       1      14

tx <- aggregate(cbind(depid, hr_bin)~crep30+region.jdf, ss, n_distinct)
ss %>% 
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~region.jdf, ncol = 2)
ggsave(file.path(plot.dir.crep20m, paste0("crep20.","region.jdf", ".png")), height = 9, width = 12)

#-------------------------------------------------------------------------------
# Group jdf vs sw
ss %>% 
  group_by(region.grp) %>% 
  summarise(depids  = length(unique(depid)),
            hr_bins = length(unique(hr_bin)))
ss %>% 
  group_by(region.grp, crep30) %>% 
  summarise(depids  = length(unique(depid)),
            hr_bins = length(unique(hr_bin)))

# region.grp     depids hr_bins
# <chr>           <int>   <int>
# 1 JdF                23     494
# 2 Swiftsure_plus     13     393

# region.grp     crep30 depids hr_bins
# <chr>          <chr>   <int>   <int>
# 1 JdF            crep       14      41
# 2 JdF            day        23     311
# 3 JdF            night       9     142
# 4 Swiftsure_plus crep        7      45
# 5 Swiftsure_plus day        13     254
# 6 Swiftsure_plus night       7      94

tx <- aggregate(cbind(depid, hr_bin)~crep30+region.grp, ss, n_distinct)

ss %>% 
  ggplot() +
  # geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~region.grp, ncol = 2)
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "region.grp", ".png")), height = 9, width = 12)


################################################################################
################################################################################
#3.  Months
################################################################################
################################################################################
ss %>% 
  group_by(month) %>% 
  summarise(depids  = length(unique(depid)),
            hr_bins = length(unique(hr_bin)))
ss %>% 
  group_by(month, crep30) %>% 
  summarise(depids  = length(unique(depid)),
            hr_bins = length(unique(hr_bin)))

# month depids hr_bins
# <dbl>  <int>   <int>
# 1     6      5     201
# 2     7      5      40
# 3     8     11     270
# 4     9     12     356
# 5    10      3      20

# month crep30 depids hr_bins
# <dbl> <chr>   <int>   <int>
# 1     6 crep        4      26
# 2     6 day         5     132
# 3     6 night       4      43
# 4     7 crep        2       3
# 5     7 day         5      37
# 6     8 crep        7      26
# 7     8 day        11     171
# 8     8 night       6      73
# 9     9 crep        7      29
# 10     9 day        12     212
# 11     9 night       5     115
# 12    10 crep        1       2
# 13    10 day         3      13
# 14    10 night       1       5

# should group sept/oct (only 1 crep and night depid, 2 crep hr bins in oct) and jun/july (only 3 crep hr bins)
tx <- aggregate(cbind(depid, hr_bin)~crep30+month_abb+loc.short, ss, n_distinct)

ss %>% 
  ggplot() +
  # geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot(aes(x = month_abb,  y = prop_in_depth20_in_hr_bin, fill = loc.short)) +
  geom_text(data = tx, aes(x = month_abb, y=105,label = depid, colour = loc.short), 
            position = position_dodge2(width = 1)) +
  geom_text(data = tx, aes(x = month_abb, y=-2,label = hr_bin, colour = loc.short),
            position = position_dodge2(width = 1)) +
  facet_wrap(.~crep30, ncol = 2)
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "month", ".png")), height = 12, width = 9)

#-------------------------------------------------------------------------------
# Group months
ss %>% 
  group_by(months.grp) %>% 
  summarise(depids  = length(unique(depid)),
            hr_bins = length(unique(hr_bin)))
ss %>% 
  group_by(months.grp, crep30) %>% 
  summarise(depids  = length(unique(depid)),
            hr_bins = length(unique(hr_bin)))

# months.grp depids hr_bins
# <fct>       <int>   <int>
# 1 JunJul         10     241
# 2 Aug            11     270
# 3 SepOct         15     376

# months.grp crep30 depids hr_bins
# <fct>      <chr>   <int>   <int>
# 1 JunJul     crep        6      29
# 2 JunJul     day        10     169
# 3 JunJul     night       4      43
# 4 Aug        crep        7      26
# 5 Aug        day        11     171
# 6 Aug        night       6      73
# 7 SepOct     crep        8      31
# 8 SepOct     day        15     225
# 9 SepOct     night       6     120
tx <- aggregate(cbind(depid, hr_bin)~crep30+months.grp, ss, n_distinct)

ss %>% ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~months.grp)
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "months.grp", ".png")), height = 9, width = 12)


################################################################################
################################################################################
# 4. Region x months
################################################################################
################################################################################
ss %>% 
  group_by(month, region) %>% 
  summarise(depids  = length(unique(depid)),
            hr_bins = length(unique(hr_bin)))
ss %>% 
  group_by(month, region, crep30) %>% 
  summarise(depids  = length(unique(depid)),
            hr_bins = length(unique(hr_bin))) %>% print(n="all")
# month region                depids hr_bins
# <dbl> <chr>                  <int>   <int>
# 1     6 Swiftsure                  5     201
# 2     7 E JdF                      5      40
# 3     8 E JdF                      1       6
# 4     8 Swiftsure                  3      34
# 5     8 Swiftsure and further      1      52
# 6     8 W-Central JdF              6     178
# 7     9 Swiftsure                  3      18
# 8     9 Swiftsure and further      1      88
# 9     9 W-Central JdF              8     250
# 10    10 W-Central JdF              3      20

# month region                crep30 depids hr_bins
# <dbl> <chr>                 <chr>   <int>   <int>
# 1     6 Swiftsure             crep        4      26
# 2     6 Swiftsure             day         5     132
# 3     6 Swiftsure             night       4      43
# 4     7 E JdF                 crep        2       3
# 5     7 E JdF                 day         5      37
# 6     8 E JdF                 day         1       6
# 7     8 Swiftsure             crep        1       3
# 8     8 Swiftsure             day         3      24
# 9     8 Swiftsure             night       1       7
# 10     8 Swiftsure and further crep        1       8
# 11     8 Swiftsure and further day         1      30
# 12     8 Swiftsure and further night       1      14
# 13     8 W-Central JdF         crep        5      15
# 14     8 W-Central JdF         day         6     111
# 15     8 W-Central JdF         night       4      52
# 16     9 Swiftsure             day         3      18
# 17     9 Swiftsure and further crep        1       8
# 18     9 Swiftsure and further day         1      50
# 19     9 Swiftsure and further night       1      30
# 20     9 W-Central JdF         crep        6      21
# 21     9 W-Central JdF         day         8     144
# 22     9 W-Central JdF         night       4      85
# 23    10 W-Central JdF         crep        1       2
# 24    10 W-Central JdF         day         3      13
# 25    10 W-Central JdF         night       1       5
tx <- aggregate(cbind(depid, hr_bin)~crep30+month+region, ss, n_distinct)

ss %>% 
  ggplot() +
  # geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(month~region, ncol = 2)
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "month.x.region", ".png")), height = 12, width = 9)

# group months
tx <- aggregate(cbind(depid, hr_bin)~crep30+months.grp+region, ss, n_distinct)

ss %>% 
  ggplot() +
  # geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(months.grp~region)
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "months.grp.x.region", ".png")), height = 12, width = 9)

#-------------------------------------------------------------------------------
# group jdf
tx <- aggregate(cbind(depid, hr_bin)~crep30+month+region.jdf, ss, n_distinct)

ss %>% 
  ggplot() +
  # geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(month~region.jdf, ncol = 2)
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "month.x.region.jdf", ".png")), height = 9, width = 12)

#-------------------------------------------------------------------------------
# group regions
tx <- aggregate(cbind(depid, hr_bin)~crep30+month+region.grp, ss, n_distinct)

ss %>% 
  ggplot() +
  # geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(month~region.grp, ncol = 2)
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "month.x.region.grp", ".png")), height = 9, width = 12)

tx <- aggregate(cbind(depid, hr_bin)~crep30+months.grp+region.grp, ss, n_distinct)
#-------------------------------------------------------------------------------
# group months and region.jdf
tx <- aggregate(cbind(depid, hr_bin)~crep30+months.grp+region.jdf, ss, n_distinct)

ss %>% 
  ggplot() +
  # geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(months.grp~region.jdf, ncol = 2)
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "months.grp.x.region.jdf", ".png")), height = 9, width = 12)
#-------------------------------------------------------------------------------
# group months and regions

tx <- aggregate(cbind(depid, hr_bin)~crep30+months.grp+region.grp, ss, n_distinct)

ss %>% 
  ggplot() +
  # geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(months.grp~region.grp, ncol = 2)
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "months.grp.x.region.grp", ".png")), height = 9, width = 12)

# SLIGHT DROP jUNE TO JULY TO AUG IN DAYTIME SHALLOW PROP (EVERYWHERE)
# INCREASE IN SEP, OCT
# NIGHT : JUNE IT'S HIGHER, jULY UNKNOWN, aUG LOWER IN jDF AND SW, sWIFTSURE PLUS NIGHT IS HIGHER AGAIN
# SO, TREND OVER MONTHS IN DAY : SLIGHT DECREASE IN DAY PROP FROM JUN/JUL TO AUG TO SEP/OCT EVERYWHERE
# AND TREND OVER NIGHT :HIGH IN JUNE, LOW IN AUG (EXCEPT SWIFT AND FURTHER), HIGH IN SEP/OCT

# therefore, group jun/jul, group sep/oct, group e/w jdf, don't group swiftsure + 

################################################################################
################################################################################
# 5. CLIP West of SWIFTSURE and sw/wjdf/ejdf
################################################################################
################################################################################
# # split between swiftsure and jdf
ss.big %>% group_by(loc.short) %>% 
  summarise(w.lim = as.character(min(Long)), e.lim = as.character(max(Long)))
# loc.short w.lim             e.lim       
# <fct>     <chr>             <chr>       
# 1 sw_w      -126.1697         -124.9479   
# 2 sw        -125.3096         -124.692  -> so sw  max west == -125.31
# 3 sw_jdf    -124.910700101962 -123.2718 
# 4 wjdf      -124.4939         -123.8304908 -> wjdf max west == -124.6
# 5 ejdf      -123.744555555556 -123.3857   -> ejdf max west == -123.8
# 
# # update locations
locations.ss <- readRDS(file.path(dir, "data/processing_locdata", paste0("locations", ".rds"))) %>% # 41 x 6
  filter(area == "salishsea") # 37 x 6
# dep.data.depth.hr.bins.prop.astro2 <- dep.data.depth.hr.bins.prop.astro %>% dplyr::select(-region) %>% left_join(locations)
# saveRDS(dep.data.depth.hr.bins.prop.astro, file.path(dir, "data/processing_astro", paste0("dep.data.depth.hr.bins.prop.astro", ".rds")))
# dep.data.depth.hr.bins.prop.astro %>% group_by(depid, area, region) %>% summarise(n())
# dep.data.depth.hr.bins.prop.astro2 %>% group_by(depid, area, region) %>% summarise(n())

# Mn200905-TDR21 had issue with splitting at lon as it was split during an 8 hour spatial data gap
# NOPE: made the halfway timestamp at the lon of the e/w jdf split to clip
#  - no longer needed since interpolating lat/lons instead of assigning previous one
# NOPE add point to split this tag on that crosses between w and e jdf during an 8 hr loc data gap
# No longer need this since I interpolated the lat/longs
# ss.big[which(ss.big$depid == "Mn200905-TDR21" &
#                ss.big$date == "2020-09-06" &
#                ss.big$time == hms("13:00:00")),]$Long <- -123.9

ss.big %<>% # 3095069 x 41
  mutate(
    split.lon = factor(case_when(
      Long < -125.31 ~ "west",
      Long < -124.6 ~ "sw",
      Long < -123.80 ~ "wjdf",
      !Long < -123.80 ~ "ejdf"), levels = c("west", "sw", "wjdf", "ejdf")))

ss.check <- ss.big %>% 
  filter(mins_hr_bin > 14) %>% # HERE: this isn't right - need to recalculate time in each seg since I split the hr_bins by lon
  dplyr::select(depid, hr_bin, loc.short,  split.lon, night, crep30) %>% distinct() 
# 902 x 6; 883 w mins cut at 15; 866 w mins cut at 30

# Try moving cut bw e/w jdf to -123.75
ss.big %<>% # 3095069 x 41
  mutate(
    split.lon = factor(case_when(
      # Long < min(ss.big[which(ss.big$loc.short == "sw"),]$lon) ~ "west",
      Long < -125.37 ~ "west",
      # Long < min(ss.big[which(ss.big$loc.short == "wjdf"),]$lon) ~ "sw",
      Long < -124.56 ~ "sw",
      # Long < max(ss.big[which(ss.big$loc.short == "wjdf"),]$lon) ~ "wjdf",
      # !Long < max(ss.big[which(ss.big$loc.short == "wjdf"),]$lon) ~ "ejdf",
      Long < -123.82 ~ "wjdf",
      !Long < -123.82 ~ "ejdf"),
    levels = c("west", "sw", "wjdf", "ejdf")))

ss.check <- ss.big %>% 
  filter(mins_hr_bin > 14) %>% # HERE: this isn't right - need to recalculate time in each seg since I split the hr_bins by lon
  dplyr::select(depid, hr_bin, Region, loc.short, split.lon, night, crep30) %>% distinct() 
# 902 x 6; 883 w mins cut at 14; 866 w mins cut at 30

n_distinct(dep.data.depth.hr.bins.prop.astro$hr_bin) # 932
n_distinct(ss.big$hr_bin) # 897
n_distinct(ss.check$hr_bin) # 861 - now 878 w mins_hr_bin > 14

n_distinct(dep.data.depth.hr.bins.prop.astro$depid) # 41
n_distinct(ss.big$depid) # 37
n_distinct(ss.check$depid) # 36 - now 37 w mins_hr_bin > 14

# one depid is lost due to <30 min in any hr bins - none lost w mins_hr_bin > 14
ss.big %>% filter(!depid %in% unique(ss.check$depid)) %>% 
  dplyr::select(depid) %>% distinct() # Mn230909-TDR23

################################################################################
# check how mins in hr bin affects prop
################################################################################

# hist(ss$mins_hr_bin, breaks = 60)
# hist(ss$prop_in_depth20_in_hr_bin)
# ggplot() +
#   geom_jitter(data = ss, 
#               aes(x = mins_hr_bin, y = prop_in_depth20_in_hr_bin,
#                   colour = split.lon),
#               width = 5) +
#   scale_colour_viridis_d(option = "D") #+
# theme(panel.background = element_rect("white"))
# 
# df <- ss
# df$hr_bin_random <- sample(df$hr_bin)  # Shuffle the order of x axis
# 
# ggplot() +
#   geom_jitter(data = df, aes(
#     x = mins_hr_bin, 
#     y = prop_in_depth20_in_hr_bin,
#     colour = mins_hr_bin),
#     width = 5) +
#   scale_colour_viridis_c(option = "D") 
# ggsave("plots/mins_hr_bin/mins_hr_bin_vs_prop_20m.png")
# ggplot() +
#   geom_jitter(data = df, aes(
#     x = hr_bin_random, 
#     y = prop_in_depth20_in_hr_bin,
#     colour = mins_hr_bin),
#     width = 5) +
#   scale_colour_viridis_c(option = "D") #+
# ggsave("plots/mins_hr_bin/mins_hr_bin_vs_prop_20m_random.png")
# 
# min(ss[which(ss$mins_hr_bin == 60),]$prop_in_depth20_in_hr_bin)
# # 17.3
# ss[which(ss$prop_in_depth20_in_hr_bin<17.2),]$mins_hr_bin
# # 10.2 11.8 14.0  8.0  4.8
# 
# ggplot() +
#   geom_jitter(data = df, aes(
#     x = mins_hr_bin, 
#     y = prop_in_depth12_in_hr_bin,
#     colour = mins_hr_bin),
#     width = 5) +
#   scale_colour_viridis_c(option = "D") 
# ggsave("plots/mins_hr_bin/mins_hr_bin_vs_prop_12m.png")
# 
# ggplot() +
#   geom_jitter(data = df, aes(
#     x = hr_bin_random, 
#     y = prop_in_depth12_in_hr_bin,
#     colour = mins_hr_bin),
#     width = 5) +
#   scale_colour_viridis_c(option = "D") #+
# ggsave("plots/mins_hr_bin/mins_hr_bin_vs_prop_12m_random.png")
# 
# min(ss[which(ss$mins_hr_bin == 60),]$prop_in_depth12_in_hr_bin)
# # 16.2
# ss[which(ss$prop_in_depth12_in_hr_bin<16.1),]$mins_hr_bin
# # 10.2 11.8 14.0  8.0  4.8
# 
# #-------------------------------------------------------------------------------
# # so cut off mins_hr_bin > 15 min
# # Fixed above
# #-------------------------------------------------------------------------------

################################################################################
# what about hr bins cut by splitting long deps
# Try to clip between hours...
################################################################################

# Find lat/lon on the hour to split by instead:
# Fixed lon splitting above

# Feb 19 Check if can clip on the hour to reduce lost data due to cutting hr bins by lon
ss.big %>% dplyr::select(depid, hr_bin) %>% distinct() %>% nrow() # 897 hr bins in ss only
ss.big %>% dplyr::select(depid, hr_bin, split.lon) %>% distinct() %>% nrow() # 902 when split long deps
# 5 ADDITIONAL SEGS

ss.check %>% dplyr::select(hr_bin) %>% distinct() %>% nrow() # 878
ss.check %>% dplyr::select(hr_bin, split.lon) %>% distinct() %>% nrow() # 883
# STILL 5 ADDITIONAL SEGS AFTER REMOVAL OF 15 MIN HR BINS

ss.check %>% nrow()
# 897
# 892 after splitting the two large deployments crossing regions
# 965 if keep original night in / 929 after splitting large deps - recreated night based on crep30 above
# 902; 
# 866 after removing < 30 min hr bin data
# 883 removing < 15 min hr bins

# which depids are affected by split.lon?
x <- ss.big %>%
  mutate(hr_bin_split.lon = paste0(hr_bin, split.lon)) %>%
  dplyr::group_by(depid) %>% 
  summarise(n.hr.bins = length(unique(hr_bin)),
            n.hr.bin.split.lon = length(unique(hr_bin_split.lon))) %>% 
  mutate(diff = n.hr.bin.split.lon - n.hr.bins) # 37

ind.dep <- x[which(x$diff>0),]$depid # 2
# [1] "Mn200905-TDR21" "Mn210824-TDR24"
a.big <- ss.big %>% filter(depid %in% c(ind.dep)) %>% 
  dplyr::select(depid, hr_bin, dttz, lat, long, split.lon) # 496074
sf.big <- a.big %>% 
  sf::st_as_sf(coords = c("long", "lat"), crs = 4326) %>% 
  group_by(depid, hr_bin, split.lon) %>% 
  dplyr::summarize(n = n(), start=min(dttz),end=max(dttz), round(difftime(end, start), 0), do_union=FALSE) %>%
  sf::st_cast("LINESTRING") %>% ungroup() %>% as.data.frame() %>%
  sf::st_as_sf() # 145 x 6

# Get just hours that are split 
y <- ss.big %>% 
  dplyr::group_by(depid) %>%
  mutate(n.hr.bins = length(unique(hr_bin))) %>% 
  dplyr::group_by(depid, hr_bin, loc.short, n.hr.bins, mins_hr_bin) %>% 
  summarise(n.split.lon = length(unique(split.lon)), n= n(), min.lon = min(long), max.lon = max(long)) # 897 x 6
z <- y %>% 
  dplyr::filter(n.split.lon > 1) %>% distinct()
# depid          hr_bin                      n.hr.bins mins_hr_bin n.split.lon     n
#   1 Mn200905-TDR21 Mn200905-TDR21_2020-09-06          88          60           2  3600
# 2 Mn200905-TDR21 Mn200905-TDR21_2020-09-06 …        88          60           2  3600
# 3 Mn200905-TDR21 Mn200905-TDR21_2020-09-06 …        88          60           2  3600
# 4 Mn200905-TDR21 Mn200905-TDR21_2020-09-07 …        88          60           2  3600
# 5 Mn210824-TDR24 Mn210824-TDR24_2021-08-24 …        52          60           2  3600

unique(z$depid) %>% length() # 2
unique(z$hr_bin) %>% length() # 5

ind.hr <- z$hr_bin
a <- ss.big %>% filter(hr_bin %in% c(ind.hr)) %>% 
  dplyr::select(depid, hr_bin, dttz, lat, long, split.lon, loc.short) # 18000 x 7
sf <- a %>% 
  group_by(depid, hr_bin, split.lon) %>% 
  mutate(west = min(long), east = max(long)) %>% 
  group_by(depid, hr_bin, split.lon, west, east) %>% 
  sf::st_as_sf(coords = c("long", "lat"), crs = 4326) %>% 
  dplyr::summarize(n=n(), start=min(dttz),end=max(dttz), time = as.numeric(round(difftime(end, start), 0)), do_union=FALSE) %>%
  sf::st_cast("LINESTRING") %>% ungroup() %>% as.data.frame() %>%
  sf::st_as_sf()
b <- sf %>% st_drop_geometry() %>% dplyr::select(-depid)
b
# hr_bin split.lon                     west                     east    n               start                 end time
# 1           Mn200905-TDR21_2020-09-06      wjdf -123.8221999999999951569 -123.8200144950815086986  197 2020-09-06 00:00:00 2020-09-06 00:03:16    3
# 2           Mn200905-TDR21_2020-09-06      ejdf -123.8199940695501624077 -123.7858571409342545167 3403 2020-09-06 00:03:17 2020-09-06 00:59:59   57
# 3  Mn200905-TDR21_2020-09-06 13:00:00      wjdf -123.8200562266440414305 -123.8200073581574116588    3 2020-09-06 13:59:57 2020-09-06 13:59:59    2
# 4  Mn200905-TDR21_2020-09-06 13:00:00      ejdf -123.8199829239177631734 -123.7321332000404652263 3597 2020-09-06 13:00:00 2020-09-06 13:59:56   60
# 5  Mn200905-TDR21_2020-09-06 22:00:00        sw -124.5739294616954282446 -124.5600066039131803564  415 2020-09-06 22:53:05 2020-09-06 22:59:59    7
# 6  Mn200905-TDR21_2020-09-06 22:00:00      wjdf -124.5599729755009832388 -124.4614806530173609644 3185 2020-09-06 22:00:00 2020-09-06 22:53:04   53
# 7  Mn200905-TDR21_2020-09-07 11:00:00        sw -124.6022901365304704768 -124.5600060643710804698 3116 2020-09-07 11:00:00 2020-09-07 11:51:55   52
# 8  Mn200905-TDR21_2020-09-07 11:00:00      wjdf -124.5599939781052682974 -124.5557182405720766383  484 2020-09-07 11:51:56 2020-09-07 11:59:59    8
# 9  Mn210824-TDR24_2021-08-24 15:00:00      west -125.3747149100379516540 -125.3700282436936532804  168 2021-08-24 15:57:12 2021-08-24 15:59:59    3
# 10 Mn210824-TDR24_2021-08-24 15:00:00        sw -125.3699996800448133172 -125.3076529054278012154 3432 2021-08-24 15:00:00 2021-08-24 15:57:11   57

# plot each known area a colour, hr bins of interest in other colours, one dep at a time
sf.list <- sf %>% split(f = ~hr_bin)

# Make sf for plotting all regions other than the big deps
sf.all <- ss.big %>% filter(!depid %in% ind.dep) %>% 
  sf::st_as_sf(coords = c("long", "lat"), crs = 4326) %>% 
  group_by(depid, loc.short) %>% 
  # group_by(depid, hr_bin) %>% #, split.lon) %>% 
  dplyr::summarize(n = n(), start=min(dttz),end=max(dttz), round(difftime(end, start), 0), do_union=FALSE) %>%
  sf::st_cast("LINESTRING") %>% ungroup() %>% as.data.frame() %>%
  sf::st_as_sf() # 35 x 7

ggplot() + 
  geom_sf(data = coast.lr.crop) +
  geom_sf(data = sf.all, aes(colour = loc.short), linewidth = 3) +
  scale_colour_viridis_d() +
  ggnewscale::new_scale_colour() +
  geom_sf(data = sf.big, aes(colour = depid), linewidth = 2) +
  scale_colour_viridis_d(option = "B") +
  ggnewscale::new_scale_colour() +
  # geom_sf(data = sf.list[[1]], aes(colour = split.lon), linewidth = 1) +
  geom_sf(data = sf, aes(colour = split.lon), linewidth = 1) +
  scale_colour_manual(values = c("blue", "red", "blue", "red"))
ggsave("plots/mins_hr_bin/split_hr_bins.png", height = 7, width = 10)

# Set lat/lon on the hour to split by instead:

ss.big$Region <- ss.big$split.lon
ss.big[which(ss.big$hr_bin == ind.hr[[1]]),]$Region <- "ejdf"
ss.big[which(ss.big$hr_bin == ind.hr[[2]]),]$Region <- "ejdf"
ss.big[which(ss.big$hr_bin == ind.hr[[3]]),]$Region <- "wjdf"
ss.big[which(ss.big$hr_bin == ind.hr[[4]]),]$Region <- "sw"
ss.big[which(ss.big$hr_bin == ind.hr[[5]]),]$Region <- "sw"

# ------------ Check ----------------------
# before fix: 902/883 (5 extra)
ss.big %>% dplyr::select(depid, hr_bin, split.lon) %>% distinct() %>% nrow() 
ss.check %>% dplyr::select(depid, hr_bin, split.lon) %>% distinct() %>% nrow()
# after fix: 897/878 :D Yay!!
ss.big %>% dplyr::select(depid, hr_bin, Region) %>% distinct() %>% nrow()
ss.check %>% dplyr::select(depid, hr_bin, Region) %>% distinct() %>% nrow()

################################################################################
# no dups when remove the <30 min hr bins so don't need this chunk to fix dups anymore
# ind.hr <- ss[duplicated(ss$hr_bin),]$hr_bin
# ss.big %>%
#   filter(hr_bin %in% ind.hr) %>%
#   arrange(hr_bin) %>%
#   dplyr::group_by(hr_bin, loc.short, split.lon) %>%
#   summarise(min.lon=as.character(min(Long)), max.lon = as.character(max(Long)),
#             diff = difftime(max(dttz), min(dttz)))
# 
# for(i in seq_along(ind.hr)){
#   temp.hr <- ss.big %>% filter(hr_bin == ind.hr[i])
#   diff.time <- temp.hr %>% group_by(hr_bin, split.lon) %>%
#     summarise(diff = difftime(max(dttz), min(dttz)))
#   new.split.lon <- diff.time[which(diff.time$diff == max(diff.time$diff)),]$split.lon
#   ss.big[which(ss.big$hr_bin == unique(temp.hr$hr_bin)),]$split.lon <- new.split.lon
# }
################################################################################

ss.big %<>% # 3095069 x 42
  arrange(year, month, depid, dttz) %>% 
  mutate(
    loc.split = paste(loc.short, Region, sep = " "),
    RegGrp3 = factor(case_when(
      Region %in% c("west", "sw") ~ "sw_w",
      Region %in% c("wjdf", "ejdf")~ Region), levels = c("sw_w", "wjdf", "ejdf")),
    RegGrp2 = factor(case_when(
      Region %in% c("west", "sw") ~ "sw_w",
      Region %in% c("wjdf", "ejdf")~ "jdf"), levels = c("sw_w", "jdf")),
    MonGrp4 = factor(case_when(
      !month_abb %in% c("Sep", "Oct") ~ month_abb,
      month_abb %in% c("Sep", "Oct") ~ "Sep/Oct"),
      levels = c("Jun", "Jul", "Aug", "Sep/Oct")),
    MonGrp3 = factor(case_when(
      month_abb %in% c("Jun", "Jul") ~ "Jun/Jul",
      month_abb %in% c("Sep", "Oct") ~ "Sep/Oct",
      month_abb == "Aug" ~ "Aug"),
      levels = c("Jun/Jul", "Aug", "Sep/Oct")),
    MonGrp2 = factor(case_when(
      month_abb == "Aug" ~ "Aug",
      !month_abb == "Aug" ~ "Jun/Jul/Sep/Oct"),
      levels = c("Aug", "Jun/Jul/Sep/Oct")),
    Depid = depid, 
    Region   = factor(Region, levels = c("west", "sw", "wjdf", "ejdf")), 
    Month = month_abb, Year = year, Crep = crep30, Night = night)
# 3095069 x 52

ss.big$month_abb %<>% droplevels()
ss.big$Month %<>% droplevels()

ss <- ss.big %>% # 897 hr bins for just salish sea; 902 rows after splitting large deps and removing dups - 866 after removing < 30 min hour bins
  filter(mins_hr_bin > 14) %>%
  dplyr::select(area, Region, depid, Depid, loc.short, depid.short, loc.depid,  # 887 x 30 :D
                Year, Month, # split.lon,
                date, hr_bin, mins_hr_bin,
                Crep, Night, nt_w_cr, astro.30min,
                loc.split, RegGrp3, RegGrp2, MonGrp4, MonGrp3, MonGrp2, 
                prop_in_depth12_in_hr_bin, prop_in_depth20_in_hr_bin) %>%
  distinct() #%>% 
# mutate(
#   crep = factor(case_when(
#     crep30 == "day" ~ "d",
#     crep30 == "crep" ~ "c", 
#     crep30 == "night" ~ "n"), levels = c("d", "c", "n")),
#   month_abb2 = 
#     factor(case_when(
#       month == 6 ~ "Jn",
#       month == 7 ~ "Jl", 
#       month == 8 ~ "Au",
#       month == 9 ~ "S",
#       month == 10 ~ "O"), levels = c('Jn', 'Jl', 'Au', 'S', 'O')))

# ss.big.for.cm <- ss.big %>% filter(mins_hr_bin > 30) %>% dplyr::select(Depid, dttz, Crep, Night, lat, long, RegGrp2, mins_hr_bin)
# saveRDS(ss.big.for.cm, file.path(dir, "data/processing_astro", paste0("ss.big.for.cm", ".rds"))) # 3 066 040 x 8
# ss.big.for.cm <- readRDS(file.path(dir, "data/shared", paste0("ss.big.for.cm", ".rds")))

# ss %>% filter(depid == dep, date == "2020-09-06") %>% group_by(hr_bin, split.lon) %>% summarise(n()) %>% print(n = "all")
saveRDS(ss, file.path(dir, "data", paste0("ss.Region", ".rds"))) # 878 x 23
saveRDS(ss.big, file.path(dir, "data", paste0("ss.big.Region", ".rds"))) # 3095069 x 53
# ss.big <- readRDS(file.path(dir, "data", paste0("ss.big.Region", ".rds")))
# ss <- readRDS(file.path(dir, "data", paste0("ss.Region", ".rds")))

ss.sf <- ss.big  %>%  # 3095069 down to 883 x 15
  filter(mins_hr_bin>14) %>% 
  arrange(Depid, dttz, split.lon) %>%
  st_as_sf(coords = c("Long", "Lat"), crs = 4326) %>%
  st_transform(crs = 3005) %>%
  group_by(Depid, area, Year, Month, month_abb, 
           loc.short, loc.split, RegGrp3, RegGrp2, Region, date, hour, Crep, astro.30min, Night, nt_w_cr) %>%
  dplyr::summarize(do_union=FALSE) %>%
  sf::st_cast("LINESTRING")

saveRDS(ss.sf, file.path(dir, "data", paste0("ss.sf.Region", ".rds"))) # 878 x 12
# ss.sf <- readRDS(file.path(dir, "data", paste0("ss.sf.Region", ".rds")))

locations.ss <- ss %>% 
  distinct(Depid, area, Region, loc.short, depid.short, loc.depid, loc.split, RegGrp3, RegGrp2)
saveRDS(locations.ss, file.path(dir, "data", paste0("locations.ss", ".rds"))) # 40 x 9
length(unique(ss.big$depid)) # 37
length(unique(ss$depid)) # 37!!

# # why only 36 depids now? does one depid have less than 30 min in any/all hour(s)?
# # ALL better now :)
# a <- unique(ss.big$depid)
# b <- unique(ss$depid)
# a[which(!a %in% b)]
# # "Mn230909-TDR23"
# c <- ss.big[which(ss.big$depid == "Mn230909-TDR23"),]
# 
# sum.depid <- readRDS(file.path(dir, "data/processing_depdata", paste0("sum.depid", ".rds")))
# View(sum.depid)
# 
# load(file.path(dir, "data/Data_Processed/dataset1hz.RData"))
# dataset1hz %>% filter(depid == "Mn230909-TDR23") %>% group_by(depid) %>% 
#   #   summarise(min(dttz), max(dttz))
#   # depid          `min(dttz)`         `max(dttz)`        
#   # 1 Mn230909-TDR23 2023-09-09 15:41:24 2023-09-09 15:58:49
#   
#   load(file.path(dir, "data/Data_Processed/locDataset.RData"))
# locDataset %>% filter(depid == "Mn230909-TDR23") %>% group_by(depid) %>% 
#   summarise(min(dttz), max(dttz))
# # depid          `min(dttz)`         `max(dttz)`        
# #   1 Mn230909-TDR23 2023-09-09 15:39:01 2023-09-09 15:54:48
# 
# # hm, yep, an entire deployment is removed
# # Instead of cutting any hours with <30 minutes to remove unrealistically high proportions at depth (ie. never at surface)
# #    see if there is an informative pattern with effects on prop time in surface waters relative to mins hr bin

# SEE ABOVE WHERE PLOTTED MINS IN HR BIN AGAINST THE PROP IN SURFACE WATERS AND FOUND SOME ZERO OR NEAR ZERO 
# PROP FOR MINS IN HR BIN < 14


################################################################################
################################################################################
# OTHER TROUBLESHOOTING
################################################################################
################################################################################
# x <- ss.big[which(ss.big$loc.split=="sw_jdf wc_jdf"),]# x <- ss.big[which(ss.big$loc.sNightplit=="sw_jdf wc_jdf"),]
# dep <- "Mn200905-TDR21"
# x <- ss.big[which(ss.big$depid==dep),]
# # x <- ss.big[which(ss.big$depid==dep & ss.big$date == "2020-09-06"),]
# unique(x$depid)
# # x.lines <- ss.sf[which(ss.sf$depid=="Mn200905-TDR21"),]
# x.pt <- x %>% # 77
#   filter(date == "2020-09-06") %>% 
#   mutate(
#     # date = date(dttz),
#          f.date = factor(date),
#          Hour = as.factor(hour)) %>% 
#   arrange(depid, dttz, split.lon) %>%
#   st_as_sf(coords = c("Long", "Lat"), crs = 4326) %>% 
#   st_transform(crs = 3005)
# 
# x.lines <- x.pt %>% 
#   # group_by(depid, area, year, month, month_abb, loc.short, split.lon, loc.split, loc.new, date, hr_bin) %>%
#   group_by(depid, date, f.date, hour, Hour, split.lon) %>%
#   dplyr::summarize(do_union=FALSE) %>%
#   sf::st_cast("LINESTRING")
# 
# ggplot() + 
#   geom_sf(data = coast.lr) +
#   geom_sf(data = x.lines, aes(colour = split.lon), show.legend = T, linewidth =2) + coord.tag.ext
# 
# ggplot() + 
#   geom_sf(data = x.pt, aes(colour = split.lon), show.legend = T)

# ggplot()+
#   geom_sf(data  = x.lines, aes(colour = split.lon), linewidth=4) +
#   scale_colour_manual(values = c("black", "grey", "red", "blue","green"), 
#                       guide=guide_legend(ncol=2)) +
#   ggnewscale::new_scale_colour() +
#   geom_sf(data  = x.pt, aes(colour = Hour)) +
#   scale_colour_viridis_d(option = "H", 
#                          guide=guide_legend(ncol=6)) +
#   theme(legend.position = "bottom",
#         legend.direction = "vertical")
