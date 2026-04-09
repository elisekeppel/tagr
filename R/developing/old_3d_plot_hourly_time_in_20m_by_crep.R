# Plot boxplots of crep time within 20 m by time

################################################################################
################################################################################
# 1. Overall
################################################################################
################################################################################

rm(list = ls(all = T))
dir <- "C:/users/keppele/documents/cemore/analysis/ship_strike"
astro.data.dir <- file.path(dir, "data/astro")
source(file.path(dir, "R/0_Setup.R"))
source(file.path(dir, "R/1_load_data.R"))
################################################################################

plot.dir <- "plots/astro"
plot.dir.crep20m <- file.path(plot.dir, "crep20m")
sum.depth.hr.bins.shallow.astro <- readRDS(file.path("data/processing", paste0("sum.depth.hr.bins.shallow.astro", ".rds")))
################################################################################

# filter for within cemore area
dep.data.depth.hr.bins.prop.astro %<>% mutate(month_abb = factor(month_abb, levels = month.abb))
sum.depth.hr.bins.shallow.astro %<>% mutate(month_abb = factor(month_abb, levels = month.abb))

ss.big <- dep.data.depth.hr.bins.prop.astro %>%  # 3064209 x 59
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

# These files already include the loc.new data from below for cutting by lon
ss <- readRDS(file.path(dir, "data/processing", paste0("ss.for.plotting", ".rds")))
ss.sf <- readRDS(file.path(dir, "data/processing", paste0("ss.sf", ".rds"))) # 39 rows cuz 36 depids, one of which is split in 3, one is split in 2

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
# 5. CHECK CUTTING West of SWIFTSURE and sw/wjdf/ejdf
################################################################################
################################################################################
# # split between swiftsure and jdf
sw <- ss.big %>% filter(loc.short == "sw")
min(sw$Long) # -125.309 # west limit of sw
max(sw$long) # -124.692 # east limit of sw
#cut off west of jdf
wjdf <-  # 3064209 x 50 %>% filter(loc.short == "wc_jdf")
  min(wjdf$Long) # -124.4939 == west limit of w jdf
max(wjdf$Long) # -123.8305 == east limit of w jdf
# max(temp2$long) # -124.9155
ejdf <-  # 3064209 x 50 %>% filter(loc.short == "e_jdf")
  min(ejdf$Long) # -123.7446 == west boundary of e jdf
max(ejdf$Long) # -123.4059 == east boundary of w jdf
# 
# # update locations
locations <- readRDS(file.path(dir, "data/processing", paste0("locations", ".rds")))
dep.data.depth.hr.bins.prop.astro %<>% dplyr::select(-region) %>% left_join(locations)
saveRDS(dep.data.depth.hr.bins.prop.astro, file.path(dir, "data/processing", paste0("dep.data.depth.hr.bins.prop.astro", ".rds")))

ss.big %<>%
  dplyr::select(-region) %>%
  left_join(locations) %>% 
  mutate(split.lon = factor(case_when(
    Long < -125.31 ~ "west",
    Long < -124.6 ~ "sw",
    Long > -123.8 ~ "e_jdf", #visual
    Long > -124.695 ~ "wc_jdf"), levels = c("west", "sw", "wc_jdf", "e_jdf"))) %>%
  arrange(loc.short, split.lon) %>%
  mutate(loc.split = paste(loc.short, split.lon, sep = " "),
         loc.new = case_when(
           split.lon %in% c("west", "sw") ~ split.lon,
           split.lon %in% c("wc_jdf", "e_jdf")~ "jdf"))
saveRDS(ss.big, file.path(dir, "data/processing", paste0("ss.big.for.plotting", ".rds"))) # 3064209 x 59

ss.sf <- ss.big  %>%
  st_as_sf(coords = c("Long", "Lat"), crs = 4326) %>%
  st_transform(crs = 3005) %>%
  group_by(depid, area, year, month, month_abb, loc.short, split.lon, loc.split, loc.new) %>%
  dplyr::summarize(do_union=FALSE) %>%
  sf::st_cast("LINESTRING")
saveRDS(ss.sf, file.path(dir, "data/processing", paste0("ss.sf", ".rds"))) # 39 x 10

ss <- ss.big %>% dplyr::select(area, region, depid, loc.short, depid.short, loc.depid,  # 892 (was 887, but split the two big ones so now 892); 955 if keep night in - recreate night based on crep30
                               year, month, month_abb, months.grp, 
                               hr_bin, mins_hr_bin,
                               crep30,
                               night, 
                               split.lon, loc.split, loc.new, 
                               region.grp, months.grp,
                               prop_in_depth12_in_hr_bin, prop_in_depth20_in_hr_bin) %>%
  distinct()
saveRDS(ss, file.path(dir, "data/processing", paste0("ss.for.plotting", ".rds")))

# locations.new <- ss %>% distinct(depid, area, region, loc.short, depid.short, loc.depid, split.lon, loc.split, loc.new)
# saveRDS(locations.new, file.path(dir, "data/processing", paste0("locations.new", ".rds"))) # 39 x 9
# length(unique(ss$depid)) # 36

ggplot() + geom_sf(data = ss.sf, aes(colour = loc.short)) + coord.tag.ext
ggsave(file.path("plots/locations", paste0("regions.", "loc.short", ".png")), height = 9, width = 12)
ggplot() + geom_sf(data = ss.sf, aes(colour = split.lon)) + coord.tag.ext
ggsave(file.path("plots/locations", paste0("regions.", "split.lon", ".png")), height = 9, width = 12)
ggplot() + geom_sf(data = ss.sf, aes(colour = loc.split)) + coord.tag.ext
ggsave(file.path("plots/locations", paste0("regions.", "loc.split", ".png")), height = 9, width = 12)

ss %>% group_by(loc.short) %>% summarise(length(unique(depid)), length(unique(hr_bin)))
# loc.short `length(unique(depid))` `length(unique(hr_bin))`
# 1 sww                             1                       52
# 2 sw                             11                      253
# 3 sw_jdf                          1                       88
# 4 wc_jdf                         17                      448
# 5 e_jdf                           6                       46
ss %>% group_by(split.lon) %>% summarise(length(unique(depid)), length(unique(hr_bin)))
# split.lon `length(unique(depid))` `length(unique(hr_bin))`
# <fct>                       <int>                    <int>
#   1 west                            1                       47
# 2 sw                             13                      271
# 3 wc_jdf                         18                      514
# 4 e_jdf                           7                       60
ss %>% group_by(loc.short, split.lon, loc.split) %>% summarise(length(unique(depid)), length(unique(hr_bin)))
# loc.short split.lon loc.split     `length(unique(depid))` `length(unique(hr_bin))`
# <fct>     <fct>     <fct>                           <int>                    <int>
#   1 sww       west      sww west                            1                       47
# 2 sww       sw        sww sw                              1                        6
# 3 sw        sw        sw sw                              11                      253
# 4 sw_jdf    sw        sw_jdf sw                           1                       12
# 5 sw_jdf    wc_jdf    sw_jdf wc_jdf                       1                       66
# 6 sw_jdf    e_jdf     sw_jdf e_jdf                        1                       14
# 7 wc_jdf    wc_jdf    wc_jdf wc_jdf                      17                      448
# 8 e_jdf     e_jdf     e_jdf e_jdf                         6                       46
ss %>% group_by(split.lon, month_abb) %>% summarise(length(unique(depid)), length(unique(hr_bin)))
# split.lon month_abb `length(unique(depid))` `length(unique(hr_bin))`
# <fct>     <fct>                       <int>                    <int>
# 1 west      Aug                             1                       47
# 2 sw        Jun                             5                      201
# 3 sw        Aug                             4                       40
# 4 sw        Sep                             4                       30
# 5 wc_jdf    Aug                             6                      178
# 6 wc_jdf    Sep                             9                      316
# 7 wc_jdf    Oct                             3                       20
# 8 e_jdf     Jul                             5                       40
# 9 e_jdf     Aug                             1                        6
# 10 e_jdf     Sep                            1                       14
ss %>% group_by(month_abb, loc.split) %>% summarise(length(unique(depid)), length(unique(hr_bin)))
# month_abb loc.split     `length(unique(depid))` `length(unique(hr_bin))`
# <fct>     <fct>                           <int>                    <int>
#   1 Jun       sw sw                               5                      201
# 2 Jul       e_jdf e_jdf                         5                       40
# 3 Aug       sww west                            1                       47
# 4 Aug       sww sw                              1                        6
# 5 Aug       sw sw                               3                       34
# 6 Aug       wc_jdf wc_jdf                       6                      178
# 7 Aug       e_jdf e_jdf                         1                        6
# 8 Sep       sw sw                               3                       18
# 9 Sep       sw_jdf sw                           1                       12
# 10 Sep       sw_jdf wc_jdf                       1                       66
# 11 Sep       sw_jdf e_jdf                        1                       14
# 12 Sep       wc_jdf wc_jdf                       8                      250
# 13 Oct       wc_jdf wc_jdf                       3                       20
ss %>% group_by(months.grp, split.lon) %>% summarise(length(unique(depid)), length(unique(hr_bin)))
# months.grp split.lon `length(unique(depid))` `length(unique(hr_bin))`
# <fct>      <fct>                       <int>                    <int>
# 1 JunJul     sw                              5                      201
# 2 JunJul     e_jdf                           5                       40
# 3 Aug        west                            1                       47
# 4 Aug        sw                              4                       40
# 5 Aug        wc_jdf                          6                      178
# 6 Aug        e_jdf                           1                        6
# 7 SepOct     sw                              4                       30
# 8 SepOct     wc_jdf                         12                      336
# 9 SepOct     e_jdf                           1                       14

ss %>% group_by(months.grp, loc.split) %>% summarise(length(unique(depid)), length(unique(hr_bin)))
# months.grp loc.split     `length(unique(depid))` `length(unique(hr_bin))`
# <fct>      <fct>                           <int>                    <int>
# 1 JunJul     sw sw                               5                      201
# 2 JunJul     e_jdf e_jdf                         5                       40
# 3 Aug        sww west                            1                       47
# 4 Aug        sww sw                              1                        6
# 5 Aug        sw sw                               3                       34
# 6 Aug        wc_jdf wc_jdf                       6                      178
# 7 Aug        e_jdf e_jdf                         1                        6
# 8 SepOct     sw sw                               3                       18
# 9 SepOct     sw_jdf sw                           1                       12
# 10 SepOct     sw_jdf wc_jdf                       1                       66
# 11 SepOct     sw_jdf e_jdf                        1                       14
# 12 SepOct     wc_jdf wc_jdf                      11                      270

# Summ:
# june sw most tags a bit more time in shallow at night than in day
# july jdf, no nights
# aug jdf night a bit less time in shallow
# aug sw same ?
# aug west of swiftsure - much more time in shallow at night
# sep/oct jdf more time in shallow at night than day
# sep/oct sw reverse - more time in shallow during day
# overall monthly trend of june more time at night in shallow, july? aug less time in shallow at night, sep/oct back to more except swiftsure



################################################################################
################################################################################
# 6. Regions after splitting by lon
################################################################################
################################################################################
# region
ss %>% 
  group_by(split.lon) %>% 
  summarise(depids  = length(unique(depid)),
            hr_bins = length(unique(hr_bin)))
ss %>% 
  group_by(split.lon, crep30) %>% 
  summarise(depids  = length(unique(depid)),
            hr_bins = length(unique(hr_bin)))
# split.lon depids hr_bins
# <fct>      <int>   <int>
# 1 west           1      47
# 2 sw            13     271
# 3 wc_jdf        18     514
# 4 e_jdf          7      60

# split.lon crep30 depids hr_bins
# <fct>     <fct>   <int>   <int>
# 1 west      day         1      25
# 2 west      crep        1       8
# 3 west      night       1      14
# 4 sw        day        13     184
# 5 sw        crep        6      30
# 6 sw        night       6      57
# 7 wc_jdf    day        18     309
# 8 wc_jdf    crep       13      43
# 9 wc_jdf    night      10     162
# 10 e_jdf     day         7      50
# 11 e_jdf     crep        3       5
# 12 e_jdf     night       1       5

tx <- aggregate(cbind(depid, hr_bin)~crep30+split.lon, ss, n_distinct)

comp.plots <- "plots/comp.20m.depth.factors"
ss %>% 
  ggplot(aes(x = split.lon,  y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot(notch = T) +
  # geom_text(data = tx, aes(x = split.lon, y=105,label = depid), colour = "blue")+
  # geom_text(data = tx, aes(x = split.lon, y=-2,label = hr_bin), colour = "red")+
  stat_boxplot(geom = "text", y = 0, label = after_stat(n_distinct(hr_bin))) +
  facet_wrap(.~crep30)
ggsave(file.path(comp.plots, paste0("crep20.", "split.lon", ".png")), height = 9, width = 12)

tx <- aggregate(cbind(depid, hr_bin)~crep30+loc.depid + loc.split, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin, fill = loc.split)) +
  # geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(loc.split~loc.depid)
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "loc.split.depid", ".png")), height = 9, width = 12)
# west separate : more time in surface in crep than sw
# sw ok to combine from sww depid  (only day) and swjdf depid (upward trend crep>day>night)
# sw separate months (jun, aug, sep)
# wjdf aug day is higher than night often, oct and sep have lower time in surface in day
# ejdf only one with night, sep, and it is sim to wjdf 
# keep w and e jdf together, separate grouped months

# one panel per deployment, facetted by depid also labelled by loc.short coloured by split.lon
tx <- aggregate(cbind(depid, hr_bin)~crep30+loc.depid + loc.short, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin, fill = split.lon)) +
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(loc.short~loc.depid)
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "loc.short.depid.col.split.lon", ".png")), height = 9, width = 12)

# ORDERED depid, colour by split.lon
tx <- aggregate(cbind(depid, hr_bin)~loc.depid, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = fct_reorder(.f=loc.depid, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE), 
                   y = prop_in_depth20_in_hr_bin, fill = split.lon)) +
  geom_text(data = tx, aes(x = loc.depid, y=-2,label = hr_bin), colour = "red")+
  theme(axis.text = element_text(angle = 45, hjust = 1))
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "depid.col.split.lon", ".png")), height = 9, width = 12)

# depid, colour by split.lon, facet crep
# NOT ORDERED
# would prefer them ordered for easier visualization
tx <- aggregate(cbind(depid, hr_bin)~crep30+loc.depid, ss, n_distinct)
ss %>% 
  ggplot() +
  # geom_boxplot(aes(x = loc.depid, 
  geom_boxplot(aes(x = fct_reorder(.f=loc.depid, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE), 
                   y = prop_in_depth20_in_hr_bin, fill = split.lon)) +
  facet_wrap(.~crep30, ncol = 1, scales = "free_x") +
  geom_text(data = tx, aes(x = loc.depid, y=-2,label = hr_bin), colour = "red")+
  theme(axis.text = element_text(angle = 45, hjust = 1))
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "crep.depid.col.split.lon", ".png")), height = 9, width = 12)

# ORDERED WITHIN FACETS
# but has new x axis combined label with depid and crep
# ss %>%
#   # drop_na() %>%
#   ggplot() +
#   geom_boxplot(aes(
#     # x = fct_reorder(.f=loc.depid, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE),
#     x = tidytext::reorder_within(loc.depid, prop_in_depth20_in_hr_bin, crep30, .na_rm = TRUE),
#     y = prop_in_depth20_in_hr_bin, fill = split.lon)) +
#   facet_wrap(.~crep30, ncol = 1, scales = "free_x") +
#   theme(axis.text = element_text(angle = 45, hjust = 1))

# not ORDERED WITHIN FACETS
# ss %>% 
#   mutate(
#     value_order = median(prop_in_depth20_in_hr_bin),
#     .by = c(crep30, loc.depid)
#   ) |>
#   arrange(crep30, value_order, loc.depid) |>
#   mutate(
#     group = interaction(crep30, loc.depid, split.lon),
#     group = forcats::fct_inorder(group)
#   ) |>
#   ggplot(aes(
#     y = prop_in_depth20_in_hr_bin,
#     fill = split.lon,
#     x = fct_reorder(loc.depid, prop_in_depth20_in_hr_bin, .fun = median, .na_rm = TRUE),
#     group = group
#   )) +
#   
#   geom_boxplot(alpha = 1) +
#   facet_wrap(~crep30, scales = "free_x") +
#   theme_bw()

# not ORDERED WITHIN FACETS
# ss %>%
#   mutate(
#     value_order = median(prop_in_depth20_in_hr_bin),
#     .by = c(crep30, loc.depid)
#   ) |>
#   arrange(crep30, value_order) |>
#   mutate(
#     group = interaction(crep30, loc.depid),
#     group = forcats::fct_inorder(group)
#   ) |>
#   ggplot(aes(
#     y = prop_in_depth20_in_hr_bin,
#     fill = split.lon,
#     # x = fct_reorder(loc.depid, prop_in_depth20_in_hr_bin, .fun = median, .na_rm = TRUE),
#     x = loc.depid,
#     group = group
#   )) +
# 
#   geom_boxplot(alpha = 1) +
#   facet_wrap(~crep30, scales = "free_x") +
#   theme_bw()

# this works but the depids aren't aligned
tx <- aggregate(cbind(depid, hr_bin)~crep30+loc.depid + split.lon, ss, n_distinct)

ss %>% 
  mutate(loc.depid.ordered = paste(crep30, loc.depid, sep="_")) %>% 
  ggplot(aes(x = fct_reorder(loc.depid.ordered, prop_in_depth20_in_hr_bin, median),
             # x = tidytext::reorder_within(loc.depid, prop_in_depth20_in_hr_bin, crep30, median), same result
             y = prop_in_depth20_in_hr_bin, 
             fill = split.lon))+
  geom_boxplot()+
  # geom_text(data = tx, aes(x = loc.depid, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(~crep30, 
             # can unfree the scales within facet layer so they align closer, but still not quite
             scales='free_x',
             ncol=1) +
  theme(axis.text = element_text(angle = 45, hjust = 1))
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "ordered.by.prop.facet.crep.col.split.lon", ".png")), height = 9, width = 12)

# need to first add lines for NA's - not sure about this approach
# temp <- ss %>% 
#   group_by(split.lon, loc.depid, crep30) %>% 
#   summarise(n=n()) %>% ungroup() %>% 
#   pivot_wider(id_cols =c(split.lon, loc.depid), names_from = crep30, values_from = n) %>% 
#   pivot_longer(cols = c(day, crep, night), names_to = "crep30") %>% 
#   dplyr::select(-value) %>% mutate(extended = "now incl na lines for missing night and crep")
# ss2 <- ss %>% full_join(temp)
# 
# ss3 <- ss %>% 
#   dplyr::select(split.lon, loc.depid, crep30, prop_in_depth20_in_hr_bin) %>% 
#   mutate(loc.depid = as.character(loc.depid)) %>% 
#   group_by(crep30, loc.depid) %>%
#   mutate(mn=mean(prop_in_depth20_in_hr_bin)) %>% ungroup() %>% 
#   arrange(crep30, mn) %>% 
#   mutate(loc.depid = factor(loc.depid, levels = unique(loc.depid)))
# unique(ss$loc.depid)
# unique(ss3$loc.depid)
# tx <- aggregate(cbind(depid, hr_bin)~loc.depid+crep30, ss, n_distinct)

# facet crep  --  colour by months
ss %>% 
  mutate(loc.depid.ordered = paste(crep30, loc.depid, sep="_")) %>% 
  ggplot(aes(x = fct_reorder(loc.depid.ordered, prop_in_depth20_in_hr_bin, median),
             y = prop_in_depth20_in_hr_bin, 
             fill = month_abb))+
  geom_boxplot()+
  facet_wrap(~crep30, 
             scales='free_x',
             ncol=1) +
  theme(axis.text = element_text(angle = 45, hjust = 1))
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "ordered.by.prop.facet.crep.col.month", ".png")), height = 9, width = 12)

# facet crep --- colour by months grouped
ss %>% 
  mutate(loc.depid.ordered = paste(crep30, loc.depid, sep="_")) %>% 
  ggplot(aes(x = fct_reorder(loc.depid.ordered, prop_in_depth20_in_hr_bin, median),
             y = prop_in_depth20_in_hr_bin, 
             fill = months.grp))+
  geom_boxplot()+
  facet_wrap(~crep30, 
             scales='free_x',
             ncol=1) +
  theme(axis.text = element_text(angle = 45, hjust = 1))
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "ordered.by.prop.facet.crep.col.month.grp", ".png")), height = 9, width = 12)


# facet by crep and split.lon -- colour months grouped
ss %>% 
  mutate(loc.depid.ordered = paste(crep30, split.lon, loc.depid, sep="_")) %>% 
  ggplot(aes(x = fct_reorder(loc.depid.ordered, prop_in_depth20_in_hr_bin, median),
             y = prop_in_depth20_in_hr_bin, 
             fill = months.grp))+
  geom_boxplot()+
  facet_wrap(crep30~split.lon, 
             scales='free_x',
             nrow=3) +
  theme(axis.text = element_text(angle = 45, hjust = 1))
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "ordered.by.prop.facet.crep.splitlon.col.month.grp", ".png")), height = 9, width = 12)

# facet by crep and months grouped -- colour  split.lon
ss %>% 
  mutate(loc.depid.ordered = paste(crep30, months.grp, loc.depid, sep="_")) %>% 
  ggplot(aes(x = fct_reorder(loc.depid.ordered, prop_in_depth20_in_hr_bin, median),
             y = prop_in_depth20_in_hr_bin, 
             fill = split.lon))+
  geom_boxplot()+
  facet_wrap(crep30~months.grp, 
             scales='free_x',
             nrow=3) +
  theme(axis.text = element_text(angle = 45, hjust = 1))
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "ordered.by.prop.facet.crep.month.grp.col.splitlon", ".png")), height = 9, width = 12)

#-------------------------------------------------------------------------------

tx <- aggregate(cbind(depid, hr_bin)~crep30+month_abb + loc.split+split.lon, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin, fill = split.lon)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(month_abb~loc.split, nrow = 2)+
  theme(legend.position = "bottom")
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "loc.split.month.split.lon", ".png")), height = 9, width = 12)

tx <- aggregate(cbind(depid, hr_bin)~crep30+month_abb + loc.new, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin, fill = month_abb)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(loc.new~month_abb, nrow = 2)+
  theme(legend.position = "bottom")
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "loc.new.month", ".png")), height = 9, width = 12)
# jun and july similar though jun is sw and jul is ejdf
# west is diff than all, but similar to sep wjdf (time at surface dips in day)
# aug sw and ejdf can combine and wjdf - not much diff crep, day night
# sep oct  wjdf dips in day
# probably just do by day vs. night
#-------------------------------------------------------------------------------

ss %>% 
  group_by(loc.new, crep30, months.grp) %>% 
  summarise(depids  = length(unique(depid)),
            hr_bins = length(unique(hr_bin)))
# loc.new crep30 depids hr_bins
# <chr>   <chr>   <int>   <int>
# 1 jdf     crep       15      48
# 2 jdf     day        24     358
# 3 jdf     night      10     166
# 4 sw      crep        6      30
# 5 sw      day        13     184
# 6 sw      night       6      57
# 7 west    crep        1       8
# 8 west    day         1      25
# 9 west    night       1      14

tx <- aggregate(cbind(depid, hr_bin)~crep30+months.grp + loc.new, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin, fill = months.grp)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(loc.new~months.grp, nrow = 2)+
  theme(legend.position = "bottom")
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "loc.new.months.grp", ".png")), height = 9, width = 12)

# loc.months <- ss %>% distinct(depid, area, hr_bin,
#                               # loc.short, depid.short, loc.depid, 
#                               # split.lon, loc.split,
#                               loc.new, months.grp)
# saveRDS(loc.months, file.path(dir, "data/processing", paste0("loc.months", ".rds")))

################################################################################
################################################################################

################################################################################
################################################################################

# HOW MUCH TIME IN EACH ASTRO BIN IS SPENT IN EACH DEPTH 
# Already have the amount of time in shallow depth in each hr_bin - now have the astro's joined
# in 4 ways (1, 5, 15 and 30 min cut-offs)
# so roll up the already assigned times in each shallow_depth by hour, but group on each astro definition
################################################################################
################################################################################
# 7a. Combine astro and depth x hr bin data
################################################################################
################################################################################

# sum.depth.hr.bins <- readRDS(file.path(dir, "data/processing", paste0("sum.depth.hr.bins", ".rds"))) # 922 of just shallow
# sum.hr.bins.astro
# loc.months <- readRDS(file.path(dir, "data/processing", paste0("loc.months", ".rds"))) # 890x5
# sum.hr.bins.astro <- readRDS(file.path(astro.data.dir, paste0("sum.hr.bins.astro", ".rds")))

sum.data <- sum.depth.hr.bins.shallow %>% full_join(sum.hr.bins.astro) %>% # 925 x 33
  left_join(loc.months)
sum(is.na(sum.data)) # 70
colSums(is.na(sum.data)) # all sd and se columns are NA for crep periods that only contain one hr_bin

saveRDS(sum.data, file.path(dir, "data/processing", paste0("sum.data", ".rds")))

sum.data.ss <- sum.data%>% filter(area == "salishsea") # 890 x 33
sum(is.na(sum.data.ss)) # 0
saveRDS(sum.data.ss, file.path(dir, "data/processing", paste0("sum.data.ss", ".rds")))

sum.data.ss30 <- sum.data.ss %>%  # 890x31
  dplyr::select(-c(astro.01min, astro.05min, astro.15min, crep01, crep05, crep15)) 
sum(is.na(sum.data.ss30)) #0
colSums(is.na(sum.data.ss30)) # all sd and se columns are NA for crep periods that only contain one hr_bin

saveRDS(sum.data.ss30, file.path(dir, "data/processing", paste0("sum.data.ss30", ".rds")))
# sum.data.long <- sum.data %>%  # 3688
#   pivot_longer(cols = c(astro.01min, astro.05min, astro.15min, astro.30min),
#                names_to = "astro.cutoff", values_to = "astro") %>%  # 3548 ss only
#   filter(astro.cutoff=="astro.30min") %>% 
#   dplyr::select(-c(crep01, crep05, crep15)) #922
# sum(is.na(sum.data.long)) #4900; 3920 ss only - na's for other astros; 0 for only astro30
# colSums(is.na(sum.data.long))
# 
# saveRDS(sum.data.long, file.path(dir, "data/processing", paste0("sum.data.long", ".rds")))
# sum.data.long <- readRDS(file.path(dir, "data/processing", paste0("sum.data.long", ".rds")))

std.err <- function(x, na.rm = T) sd(x)/sqrt(length(x))

################################################################################
################################################################################
# 7b. Average amount of time (minutes) in each depth bin in each astro category per depid
################################################################################
################################################################################
mn.mph.p.crep.p.dep <- sum.data.ss30 %>%  # 77 x 19
  group_by(area, loc.new, months.grp, depth_bin, depid, mins_depid, crep30) %>%
  summarise(depid.mins.crep = sum(mins_hr_bin, na.rm = T), # minutes in crep bin for each depid
            n.hr.bins=n(),
            mean.hrly.mins.12 = mean(mins_in_depth12_in_hr_bin, na.rm = T),
            sd.hrly.mins.12= sd(mins_in_depth12_in_hr_bin, na.rm = T),
            se.hrly.mins.12 = std.err(mins_in_depth12_in_hr_bin, na.rm = T),
            mean.prop.hrly.12 = mean(prop_in_depth12_in_hr_bin, na.rm = T), # mean proportion
            sd.prop.hrly.12 = sd(prop_in_depth12_in_hr_bin, na.rm = T),
            
            mean.hrly.mins.20 = mean(mins_in_depth20_in_hr_bin, na.rm = T),
            sd.hrly.mins.20= sd(mins_in_depth20_in_hr_bin, na.rm = T),
            se.hrly.mins.20 = std.err(mins_in_depth20_in_hr_bin, na.rm = T),
            mean.prop.hrly.20 = mean(prop_in_depth20_in_hr_bin, na.rm = T), # mean proportion
            sd.prop.hrly.20 = sd(prop_in_depth20_in_hr_bin, na.rm = T)
  ) %>%  # mean proportion
  mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
sum(is.na(mn.mph.p.crep.p.dep)) # 42
colSums(is.na(mn.mph.p.crep.p.dep)) # all sd and se columns are NA for crep periods that only contain one hr_bin

saveRDS(mn.mph.p.crep.p.dep, file.path(dir, "data/processing", paste0("mn.mph.p.crep.p.dep", ".rds")))
# mn.mph.p.crep.p.dep <- readRDS(file.path(dir, "data/processing", paste0("mn.mph.p.crep.p.dep", ".rds")))

################################################################################
################################################################################
# 7c. Rolled up amount of time (minutes) in each depth bin in each crep category
# --- just in salish sea and for crep.30min
################################################################################
################################################################################
# All depids combined

mn.mph.p.crep <- mn.mph.p.crep.p.dep %>% 
  # filter(!depid == "Mn221017-TDR21") %>% # 92 depid x crep periods
  group_by(area, depth_bin, crep30) %>%
  summarise(
    n.depids=n(),
    n.hr.bins=sum(n.hr.bins),
    mn.mn.hrly.mins.12 = mean(mean.hrly.mins.12, na.rm = T), 
    sd.mn.hrly.mins.12 = sd(mean.hrly.mins.12, na.rm = T),
    se.mn.hrly.mins.12 = std.err(mean.hrly.mins.12, na.rm = T),
    mn.mn.prop.hrly.12 = mean(mean.prop.hrly.12), # mean proportion
    sd.mn.prop.hrly.12 = sd(mean.prop.hrly.12),
    
    mn.mn.hrly.mins.20 = mean(mean.hrly.mins.20, na.rm = T), 
    sd.mn.hrly.mins.20 = sd(mean.hrly.mins.20, na.rm = T),
    se.mn.hrly.mins.20 = std.err(mean.hrly.mins.20, na.rm = T),
    mn.mn.prop.hrly.20 = mean(mean.prop.hrly.20), # mean proportion
    sd.mn.prop.hrly.20 = sd(mean.prop.hrly.20)
  ) %>%  # mean proportion
  mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
sum(is.na(mn.mph.p.crep)) # 0
saveRDS(mn.mph.p.crep, file.path(dir, "data/processing", paste0("mn.mph.p.crep", ".rds")))
mn.mph.p.crep %>% write.csv(paste0("summary tables/mn.mph.p.crep", ".csv"))

# per loc.new
mn.mph.p.crep.loc.new <- mn.mph.p.crep.p.dep %>% 
  # filter(!depid == "Mn221017-TDR21") %>% # 92 depid x crep periods
  # group_by(area, loc.new, months.grp, depth_bin, depid, mins_depid, crep30) %>%
  group_by(area,loc.new, depth_bin, crep30) %>%
  summarise(
    n.depids=n(),
    n.hr.bins=sum(n.hr.bins),
    mn.mn.hrly.mins.12 = mean(mean.hrly.mins.12, na.rm = T), 
    sd.mn.hrly.mins.12 = sd(mean.hrly.mins.12, na.rm = T),
    se.mn.hrly.mins.12 = std.err(mean.hrly.mins.12, na.rm = T),
    mn.mn.prop.hrly.12 = mean(mean.prop.hrly.12), # mean proportion
    sd.mn.prop.hrly.12 = sd(mean.prop.hrly.12),
    
    mn.mn.hrly.mins.20 = mean(mean.hrly.mins.20, na.rm = T), 
    sd.mn.hrly.mins.20 = sd(mean.hrly.mins.20, na.rm = T),
    se.mn.hrly.mins.20 = std.err(mean.hrly.mins.20, na.rm = T),
    mn.mn.prop.hrly.20 = mean(mean.prop.hrly.20), # mean proportion
    sd.mn.prop.hrly.20 = sd(mean.prop.hrly.20)
  ) %>%  # mean proportion
  mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
sum(is.na(mn.mph.p.crep.loc.new)) # 18
colSums(is.na(mn.mph.p.crep.loc.new)) # all sd and se columns are NA for crep periods that only contain one hr_bin

saveRDS(mn.mph.p.crep.loc.new, file.path(dir, "data/processing", paste0("mn.mph.p.crep.loc.new", ".rds")))
mn.mph.p.crep.loc.new %>% write.csv(paste0("summary tables/mn.mph.p.crep.loc.new",".csv"))

# per months.grp
mn.mph.p.crep.mon.grp <- mn.mph.p.crep.p.dep %>% 
  # filter(!depid == "Mn221017-TDR21") %>% # 92 depid x crep periods
  # group_by(area, loc.new, months.grp, depth_bin, depid, mins_depid, crep30) %>%
  group_by(area, months.grp, depth_bin, crep30) %>%
  summarise(
    n.depids=n(),
    n.hr.bins=sum(n.hr.bins),
    mn.mn.hrly.mins.12 = mean(mean.hrly.mins.12, na.rm = T), 
    sd.mn.hrly.mins.12 = sd(mean.hrly.mins.12, na.rm = T),
    se.mn.hrly.mins.12 = std.err(mean.hrly.mins.12, na.rm = T),
    mn.mn.prop.hrly.12 = mean(mean.prop.hrly.12), # mean proportion
    sd.mn.prop.hrly.12 = sd(mean.prop.hrly.12),
    
    mn.mn.hrly.mins.20 = mean(mean.hrly.mins.20, na.rm = T), 
    sd.mn.hrly.mins.20 = sd(mean.hrly.mins.20, na.rm = T),
    se.mn.hrly.mins.20 = std.err(mean.hrly.mins.20, na.rm = T),
    mn.mn.prop.hrly.20 = mean(mean.prop.hrly.20), # mean proportion
    sd.mn.prop.hrly.20 = sd(mean.prop.hrly.20)
  ) %>%  # mean proportion
  mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
sum(is.na(mn.mph.p.crep.mon.grp)) # 0

saveRDS(mn.mph.p.crep.mon.grp, file.path(dir, "data/processing", paste0("mn.mph.p.crep.mon.grp", ".rds")))
mn.mph.p.crep.mon.grp %>% write.csv(paste0("summary tables/mn.mph.p.crep.mon.grp",".csv"))


# per months.grp x loc.new
mn.mph.p.crep.loc.new.x.mon.grp <- mn.mph.p.crep.p.dep %>% 
  # filter(!depid == "Mn221017-TDR21") %>% # 92 depid x crep periods
  # group_by(area, loc.new, months.grp, depth_bin, depid, mins_depid, crep30) %>%
  group_by(area, loc.new, months.grp, depth_bin, crep30) %>%
  summarise(
    n.depids=n(),
    n.hr.bins=sum(n.hr.bins),
    mn.mn.hrly.mins.12 = mean(mean.hrly.mins.12, na.rm = T), 
    sd.mn.hrly.mins.12 = sd(mean.hrly.mins.12, na.rm = T),
    se.mn.hrly.mins.12 = std.err(mean.hrly.mins.12, na.rm = T),
    mn.mn.prop.hrly.12 = mean(mean.prop.hrly.12), # mean proportion
    sd.mn.prop.hrly.12 = sd(mean.prop.hrly.12),
    
    mn.mn.hrly.mins.20 = mean(mean.hrly.mins.20, na.rm = T), 
    sd.mn.hrly.mins.20 = sd(mean.hrly.mins.20, na.rm = T),
    se.mn.hrly.mins.20 = std.err(mean.hrly.mins.20, na.rm = T),
    mn.mn.prop.hrly.20 = mean(mean.prop.hrly.20), # mean proportion
    sd.mn.prop.hrly.20 = sd(mean.prop.hrly.20)
  ) %>%  # mean proportion
  mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
sum(is.na(mn.mph.p.crep.loc.new.x.mon.grp)) # 42
colSums(is.na(mn.mph.p.crep.loc.new.x.mon.grp)) # 

saveRDS(mn.mph.p.crep.loc.new.x.mon.grp, file.path(dir, "data/processing", paste0("mn.mph.p.crep.loc.new.x.mon.grp", ".rds")))
mn.mph.p.crep.loc.new.x.mon.grp %>% write.csv(paste0("summary tables/mn.mph.p.crep.loc.new.x.mon.grp",".csv"))


################################################################################
################################################################################
# 7d. Average amount of time (minutes) in each depth bin in each astro category *** NOT PER DEPID
################################################################################
################################################################################
big.mn.mph.p.crep <- sum.data.ss30 %>%  # 3 x 15
  group_by(area, depth_bin, crep30) %>%
  summarise(mins.crep = sum(mins_hr_bin, na.rm = T), # minutes in crep bin OVERALL
            n.hr.bins=n(),
            mean.hrly.mins.12 = mean(mins_in_depth12_in_hr_bin, na.rm = T),
            sd.hrly.mins.12= sd(mins_in_depth12_in_hr_bin, na.rm = T),
            se.hrly.mins.12 = std.err(mins_in_depth12_in_hr_bin, na.rm = T),
            mean.prop.hrly.12 = mean(prop_in_depth12_in_hr_bin, na.rm = T), # mean proportion
            sd.prop.hrly.12 = sd(prop_in_depth12_in_hr_bin, na.rm = T),
            
            mean.hrly.mins.20 = mean(mins_in_depth20_in_hr_bin, na.rm = T),
            sd.hrly.mins.20= sd(mins_in_depth20_in_hr_bin, na.rm = T),
            se.hrly.mins.20 = std.err(mins_in_depth20_in_hr_bin, na.rm = T),
            mean.prop.hrly.20 = mean(prop_in_depth20_in_hr_bin, na.rm = T), # mean proportion
            sd.prop.hrly.20 = sd(prop_in_depth20_in_hr_bin, na.rm = T)
  ) %>%  # mean proportion
  mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
sum(is.na(big.mn.mph.p.crep)) # 0

saveRDS(big.mn.mph.p.crep, file.path(dir, "data/processing", paste0("big.mn.mph.p.crep", ".rds")))
big.mn.mph.p.crep %>% write.csv(paste0("summary tables/big.mn.mph.p.crep",".csv"))
# big.mn.mph.p.crep <- readRDS(file.path(dir, "data/processing", paste0("big.mn.mph.p.crep", ".rds")))

#-------------------------------------------------------------------------------
# loc.new
big.mn.mph.p.crep.loc.new <- sum.data.ss30 %>%  # 9 x 16
  # group_by(area, loc.new, months.grp, depth_bin, depid, crep30) %>%
  group_by(area, loc.new, depth_bin, crep30) %>%
  summarise(mins.crep = sum(mins_hr_bin, na.rm = T), # minutes in crep bin OVERALL
            n.hr.bins=n(),
            mean.hrly.mins.12 = mean(mins_in_depth12_in_hr_bin, na.rm = T),
            sd.hrly.mins.12= sd(mins_in_depth12_in_hr_bin, na.rm = T),
            se.hrly.mins.12 = std.err(mins_in_depth12_in_hr_bin, na.rm = T),
            mean.prop.hrly.12 = mean(prop_in_depth12_in_hr_bin, na.rm = T), # mean proportion
            sd.prop.hrly.12 = sd(prop_in_depth12_in_hr_bin, na.rm = T),
            
            mean.hrly.mins.20 = mean(mins_in_depth20_in_hr_bin, na.rm = T),
            sd.hrly.mins.20= sd(mins_in_depth20_in_hr_bin, na.rm = T),
            se.hrly.mins.20 = std.err(mins_in_depth20_in_hr_bin, na.rm = T),
            mean.prop.hrly.20 = mean(prop_in_depth20_in_hr_bin, na.rm = T), # mean proportion
            sd.prop.hrly.20 = sd(prop_in_depth20_in_hr_bin, na.rm = T)
  ) %>%  # mean proportion
  mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
sum(is.na(big.mn.mph.p.crep.loc.new)) # 0

saveRDS(big.mn.mph.p.crep.loc.new, file.path(dir, "data/processing", paste0("big.mn.mph.p.crep.loc.new", ".rds")))
big.mn.mph.p.crep.loc.new %>% write.csv(paste0("summary tables/big.mn.mph.p.crep.loc.new",".csv"))
# big.mn.mph.p.crep.loc.new <- readRDS(file.path(dir, "data/processing", paste0("big.mn.mph.p.crep.loc.new", ".rds")))

#-------------------------------------------------------------------------------
# months.grp
big.mn.mph.p.crep.mon.grp <- sum.data.ss30 %>%  # 9 x 16
  # group_by(area, loc.new, months.grp, depth_bin, depid, crep30) %>%
  group_by(area, months.grp, depth_bin, crep30) %>%
  summarise(mins.crep = sum(mins_hr_bin, na.rm = T), # minutes in crep bin OVERALL
            n.hr.bins=n(),
            mean.hrly.mins.12 = mean(mins_in_depth12_in_hr_bin, na.rm = T),
            sd.hrly.mins.12= sd(mins_in_depth12_in_hr_bin, na.rm = T),
            se.hrly.mins.12 = std.err(mins_in_depth12_in_hr_bin, na.rm = T),
            mean.prop.hrly.12 = mean(prop_in_depth12_in_hr_bin, na.rm = T), # mean proportion
            sd.prop.hrly.12 = sd(prop_in_depth12_in_hr_bin, na.rm = T),
            
            mean.hrly.mins.20 = mean(mins_in_depth20_in_hr_bin, na.rm = T),
            sd.hrly.mins.20= sd(mins_in_depth20_in_hr_bin, na.rm = T),
            se.hrly.mins.20 = std.err(mins_in_depth20_in_hr_bin, na.rm = T),
            mean.prop.hrly.20 = mean(prop_in_depth20_in_hr_bin, na.rm = T), # mean proportion
            sd.prop.hrly.20 = sd(prop_in_depth20_in_hr_bin, na.rm = T)
  ) %>%  # mean proportion
  mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
sum(is.na(big.mn.mph.p.crep.mon.grp)) # 0

saveRDS(big.mn.mph.p.crep.mon.grp, file.path(dir, "data/processing", paste0("big.mn.mph.p.crep.mon.grp", ".rds")))
big.mn.mph.p.crep.mon.grp %>% write.csv(paste0("summary tables/big.mn.mph.p.crep.mon.grp",".csv"))
# big.mn.mph.p.crep.mon.grp <- readRDS(file.path(dir, "data/processing", paste0("big.mn.mph.p.crep.mon.grp", ".rds")))


#-------------------------------------------------------------------------------
# loc.new x months.grp
big.mn.mph.p.crep.loc.data.mon.grp <- sum.data.ss30 %>%  # 9 x 16
  # group_by(area, loc.new, months.grp, depth_bin, depid, crep30) %>%
  group_by(area, loc.new, months.grp, depth_bin, crep30) %>%
  summarise(mins.crep = sum(mins_hr_bin, na.rm = T), # minutes in crep bin OVERALL
            n.hr.bins=n(),
            mean.hrly.mins.12 = mean(mins_in_depth12_in_hr_bin, na.rm = T),
            sd.hrly.mins.12= sd(mins_in_depth12_in_hr_bin, na.rm = T),
            se.hrly.mins.12 = std.err(mins_in_depth12_in_hr_bin, na.rm = T),
            mean.prop.hrly.12 = mean(prop_in_depth12_in_hr_bin, na.rm = T), # mean proportion
            sd.prop.hrly.12 = sd(prop_in_depth12_in_hr_bin, na.rm = T),
            
            mean.hrly.mins.20 = mean(mins_in_depth20_in_hr_bin, na.rm = T),
            sd.hrly.mins.20= sd(mins_in_depth20_in_hr_bin, na.rm = T),
            se.hrly.mins.20 = std.err(mins_in_depth20_in_hr_bin, na.rm = T),
            mean.prop.hrly.20 = mean(prop_in_depth20_in_hr_bin, na.rm = T), # mean proportion
            sd.prop.hrly.20 = sd(prop_in_depth20_in_hr_bin, na.rm = T)
  ) %>%  # mean proportion
  mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
sum(is.na(big.mn.mph.p.crep.loc.data.mon.grp)) # 6
colSums(is.na(big.mn.mph.p.crep.loc.data.mon.grp)) # all sd and se columns are NA for crep periods that only contain one hr_bin

saveRDS(big.mn.mph.p.crep.loc.data.mon.grp, file.path(dir, "data/processing", paste0("big.mn.mph.p.crep.loc.data.mon.grp", ".rds")))
big.mn.mph.p.crep.loc.data.mon.grp %>% write.csv(paste0("summary tables/big.mn.mph.p.crep.loc.data.mon.grp",".csv"))
# big.mn.mph.p.crep.loc.data.mon.grp <- readRDS(file.path(dir, "data/processing", paste0("big.mn.mph.p.crep.loc.data.mon.grp", ".rds")))



################################################################################
################################################################################
# 7e. FINAL Average amount of time (minutes) in each depth bin in each CREP category 
################################################################################
################################################################################
# loc.new x months.grp
sum.data.ss30.grps <- sum.data.ss30 %>% 
  mutate(grps = paste(months.grp, loc.new, sep = "_"),
         grps = factor(case_when(
           months.grp == "JunJul" ~ "JunJul",
           !months.grp == "JunJul" ~ grps),
           levels = c("JunJul",
                      "Aug_sw",
                      "Aug_west",
                      "Aug_jdf",
                      "SepOct_sw",
                      "SepOct_jdf"
           )))
saveRDS(sum.data.ss30.grps, file.path(dir, "data/processing", paste0("sum.data.ss30.grps", ".rds")))

sum.data.ss30.grps %>% group_by(grps) %>% summarise()
# grps      
# <fct>     
#   1 JunJul    
# 2 Aug_sw    
# 3 Aug_west  
# 4 Aug_jdf   
# 5 SepOct_sw 
# 6 SepOct_jdf

# not weighted # per grps
mn.mph.p.crep.p.dep.final <- sum.data.ss30.grps %>%  # 77 x 19
  group_by(area, grps, months.grp, depth_bin, depid, mins_depid, crep30) %>%
  summarise(depid.mins.crep = sum(mins_hr_bin, na.rm = T), # minutes in crep bin for each depid
            n.hr.bins=n(),
            mean.hrly.mins.12 = mean(mins_in_depth12_in_hr_bin, na.rm = T),
            sd.hrly.mins.12= sd(mins_in_depth12_in_hr_bin, na.rm = T),
            se.hrly.mins.12 = std.err(mins_in_depth12_in_hr_bin, na.rm = T),
            mean.prop.hrly.12 = mean(prop_in_depth12_in_hr_bin, na.rm = T), # mean proportion
            sd.prop.hrly.12 = sd(prop_in_depth12_in_hr_bin, na.rm = T),
            
            mean.hrly.mins.20 = mean(mins_in_depth20_in_hr_bin, na.rm = T),
            sd.hrly.mins.20= sd(mins_in_depth20_in_hr_bin, na.rm = T),
            se.hrly.mins.20 = std.err(mins_in_depth20_in_hr_bin, na.rm = T),
            mean.prop.hrly.20 = mean(prop_in_depth20_in_hr_bin, na.rm = T), # mean proportion
            sd.prop.hrly.20 = sd(prop_in_depth20_in_hr_bin, na.rm = T)
  ) %>%  # mean proportion
  mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
sum(is.na(mn.mph.p.crep.p.dep.final)) # 42
colSums(is.na(mn.mph.p.crep.p.dep.final)) # all sd and se columns are NA for crep periods that only contain one hr_bin

saveRDS(mn.mph.p.crep.p.dep.final, file.path(dir, "data/processing", paste0("mn.mph.p.crep.p.dep.final", ".rds")))


mn.mph.p.crep.final <- mn.mph.p.crep.p.dep.final %>%  # 18x17
  # filter(!depid == "Mn221017-TDR21") %>% # 92 depid x crep periods
  # group_by(area, loc.new, months.grp, depth_bin, depid, mins_depid, crep) %>%
  group_by(area, grps, months.grp, depth_bin, crep30) %>%
  summarise(
    n.depids=n(),
    n.hr.bins=sum(n.hr.bins),
    mn.mn.hrly.mins.12 = mean(mean.hrly.mins.12, na.rm = T), 
    sd.mn.hrly.mins.12 = sd(mean.hrly.mins.12, na.rm = T),
    se.mn.hrly.mins.12 = std.err(mean.hrly.mins.12, na.rm = T),
    mn.mn.prop.hrly.12 = mean(mean.prop.hrly.12), # mean proportion
    sd.mn.prop.hrly.12 = sd(mean.prop.hrly.12),
    
    mn.mn.hrly.mins.20 = mean(mean.hrly.mins.20, na.rm = T), 
    sd.mn.hrly.mins.20 = sd(mean.hrly.mins.20, na.rm = T),
    se.mn.hrly.mins.20 = std.err(mean.hrly.mins.20, na.rm = T),
    mn.mn.prop.hrly.20 = mean(mean.prop.hrly.20), # mean proportion
    sd.mn.prop.hrly.20 = sd(mean.prop.hrly.20)
  ) %>%  # mean proportion
  mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
sum(is.na(mn.mph.p.crep.final)) # 42
colSums(is.na(mn.mph.p.crep.final)) # 

saveRDS(mn.mph.p.crep.final, file.path(dir, "data/processing", paste0("mn.mph.p.crep.final", ".rds")))
mn.mph.p.crep.final %>% write.csv(paste0("summary tables/mn.mph.p.crep.final",".csv"))

plot.dir <- "plots/crep"
plot.dir.crep20m <- file.path(plot.dir, "crep20m")


# tx <- aggregate(cbind(mean.prop.hrly.20, depid, grps)~crep30, mn.mph.p.crep.p.dep.final, n_distinct)
tx <- mn.mph.p.crep.p.dep.final %>% group_by(crep30, grps) %>% 
  summarise(depids = length(unique(depid)), hr.bins = sum(n.hr.bins))
tx

mn.mph.p.crep.p.dep.final %>%
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = mean.prop.hrly.20, fill = months.grp)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depids), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr.bins), colour = "red") +
  facet_wrap(.~grps)+
  ggtitle("Mean +/- sd hourly minutes 20 m or shallower (mean of tag/depid means)", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
ggsave(file.path(plot.dir.crep20m, paste0("prop.20m.crep.final.grps.depid", ".png")), height = 7, width = 10)

# ggplot(data = mn.mph.p.crep.final,
#        aes(x = crep30, y = mn.mn.prop.hrly.20, colour = crep30, fill = crep30)) +
#   geom_col(position = "dodge") +
#   geom_errorbar(aes(ymin = mn.mn.prop.hrly.20 - sd.mn.prop.hrly.20,
#                     ymax = mn.mn.prop.hrly.20 + sd.mn.prop.hrly.20,
#                     group = crep30), position = "dodge") +
#   facet_wrap(.~grps) +
#   theme(axis.text.x = element_text(angle = 45)) +
#   ggtitle("Mean +/- sd hourly minutes 20 m or shallower (mean of mean by depid)", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
# ggsave(file.path(plot.dir.crep20m, paste0("prop.20m.crep.final.grps.depid", ".png")), height = 7, width = 10)

#-------------------------------------------------------------------------------
# 12 m
#-------------------------------------------------------------------------------

plot.dir <- "plots/crep"
plot.dir.crep12m <- file.path(plot.dir, "crep12m")


# tx <- aggregate(cbind(mean.prop.hrly.20, depid, grps)~crep30, mn.mph.p.crep.p.dep.final, n_distinct)
tx <- mn.mph.p.crep.p.dep.final %>% group_by(crep30, grps) %>% 
  summarise(depids = length(unique(depid)), hr.bins = sum(n.hr.bins))
tx

mn.mph.p.crep.p.dep.final %>%
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = mean.prop.hrly.12, fill = months.grp)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depids), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr.bins), colour = "red") +
  facet_wrap(.~grps)+
  ggtitle("Mean +/- sd hourly minutes 12 m or shallower (mean of tag/depid means)", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
ggsave(file.path(plot.dir.crep12m, paste0("prop.12m.crep.final.grps.depid", ".png")), height = 7, width = 10)

# ggplot(data = mn.mph.p.crep.final,
#        aes(x = crep30, y = mn.mn.prop.hrly.12, colour = crep30, fill = crep30)) +
#   geom_col(position = "dodge") +
#   geom_errorbar(aes(ymin = mn.mn.prop.hrly.12 - sd.mn.prop.hrly.12,
#                     ymax = mn.mn.prop.hrly.12 + sd.mn.prop.hrly.12,
#                     group = crep30), position = "dodge") +
#   facet_wrap(.~grps) +
#   theme(axis.text.x = element_text(angle = 45)) +
#   ggtitle("Mean +/- sd hourly minutes 12 m or shallower (mean of mean by depid)", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
# ggsave(file.path(plot.dir.crep12m, paste0("prop.12m.crep.final.grps.depid", ".png")), height = 7, width = 10)

#-------------------------------------------------------------------------------
# weighted (not by depid)
#-------------------------------------------------------------------------------
big.mn.mph.p.crep.final <- sum.data.ss30.grps %>%  # 9 x 16
  # group_by(area, loc.new, months.grp, depth_bin, depid, crep) %>%
  group_by(area, grps, depth_bin, crep30) %>%
  summarise(mins.crep = sum(mins_hr_bin, na.rm = T), # minutes in crep bin OVERALL
            n.hr.bins=n(),
            mean.hrly.mins.12 = mean(mins_in_depth12_in_hr_bin, na.rm = T),
            sd.hrly.mins.12= sd(mins_in_depth12_in_hr_bin, na.rm = T),
            se.hrly.mins.12 = std.err(mins_in_depth12_in_hr_bin, na.rm = T),
            mean.prop.hrly.12 = mean(prop_in_depth12_in_hr_bin, na.rm = T), # mean proportion
            sd.prop.hrly.12 = sd(prop_in_depth12_in_hr_bin, na.rm = T),
            
            mean.hrly.mins.20 = mean(mins_in_depth20_in_hr_bin, na.rm = T),
            sd.hrly.mins.20= sd(mins_in_depth20_in_hr_bin, na.rm = T),
            se.hrly.mins.20 = std.err(mins_in_depth20_in_hr_bin, na.rm = T),
            mean.prop.hrly.20 = mean(prop_in_depth20_in_hr_bin, na.rm = T), # mean proportion
            sd.prop.hrly.20 = sd(prop_in_depth20_in_hr_bin, na.rm = T)
  ) %>%  # mean proportion
  mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
sum(is.na(big.mn.mph.p.crep.final)) # 6

saveRDS(big.mn.mph.p.crep.final, file.path(dir, "data/processing", paste0("big.mn.mph.p.crep.final", ".rds")))
big.mn.mph.p.crep.final %>% write.csv(paste0("summary tables/big.mn.mph.p.crep.final",".csv"))
# big.mn.mph.p.crep.loc.data.mon.grp <- readRDS(file.path(dir, "data/processing", paste0("big.mn.mph.p.crep.loc.data.mon.grp", ".rds")))

tx <- sum.data.ss30.grps %>% group_by(crep30, grps) %>% 
  summarise(depids = length(unique(depid)), hr.bins = length(unique(hr_bin)))
tx

sum.data.ss30.grps %>%
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin, fill = months.grp)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depids), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr.bins), colour = "red") +
  facet_wrap(.~grps)+
  ggtitle("Mean +/- sd hourly minutes 20 m or shallower (mean of all hr bins)", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
ggsave(file.path(plot.dir.crep20m, paste0("prop.20m.crep.final.grps.overall", ".png")), height = 7, width = 10)

# ggplot(data = big.mn.mph.p.crep.final,
#        aes(x = crep30, y = mean.prop.hrly.20, colour = crep30, fill = crep30)) +
#   geom_col(position = "dodge") +
#   geom_errorbar(aes(ymin = mean.prop.hrly.20 - sd.prop.hrly.20,
#                     ymax = mean.prop.hrly.20 + sd.prop.hrly.20,
#                     group = crep30), position = "dodge") +
#   facet_wrap(.~grps) +
#   theme(axis.text.x = element_text(angle = 45)) +
#   # facet_wrap(months.grouped~grouped.region, nrow = 1) +
#   ggtitle("Mean +/- sd hourly minutes 20 m or shallower (overall mean)", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
# ggsave(file.path(plot.dir.crep20m, paste0("prop.20m.crep.final.grps.overall", ".png")), height = 7, width = 10)

#-------------------------------------------------------------------------------
# 12 m
#-------------------------------------------------------------------------------
plot.dir <- "plots/crep"
plot.dir.crep12m <- file.path(plot.dir, "crep12m")


tx <- sum.data.ss30.grps %>% group_by(crep30, grps) %>% 
  summarise(depids = length(unique(depid)), hr.bins = length(unique(hr_bin)))
tx

sum.data.ss30.grps %>%
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth12_in_hr_bin, fill = months.grp)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depids), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr.bins), colour = "red") +
  facet_wrap(.~grps)+
  ggtitle("Mean +/- sd hourly minutes 12 m or shallower (mean of all hr bins)", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
ggsave(file.path(plot.dir.crep12m, paste0("prop.12m.crep.final.grps.overall", ".png")), height = 7, width = 10)

# ggplot(data = big.mn.mph.p.crep.final,
#        aes(x = crep30, y = mean.prop.hrly.12, colour = crep30, fill = crep30)) +
#   geom_col(position = "dodge") +
#   geom_errorbar(aes(ymin = mean.prop.hrly.12 - sd.prop.hrly.12,
#                     ymax = mean.prop.hrly.12 + sd.prop.hrly.12,
#                     group = crep30), position = "dodge") +
#   facet_wrap(.~grps) +
#   theme(axis.text.x = element_text(angle = 45)) +
#   # facet_wrap(months.grouped~grouped.region, nrow = 1) +
#   ggtitle("Mean +/- sd hourly minutes 12 m or shallower (overall mean)", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
# ggsave(file.path(plot.dir.crep12m, paste0("prop.12m.crep.final.grps.overall", ".png")), height = 7, width = 10)

################################################################################
################################################################################
# sample size summary
################################################################################
################################################################################

sum.crep <- sum.data.ss30.grps %>% 
  group_by(grps) %>% 
  mutate(grps.depids = length(unique(depid)),
         grps.hr.bins = length(unique(hr_bin))) %>% 
  group_by(grps, crep30) %>%
  summarise(crep.depids = length(unique(depid)),
            crep.hr.bins = length(unique(hr_bin))) 
write.csv(sum.crep, "summary tables/sum.sample.sizes.crep.csv", row.names = F)

sum.night <- sum.data.ss30.grps %>% 
  group_by(night) %>% 
  mutate(grps.depids = length(unique(depid)),
         grps.hr.bins = length(unique(hr_bin))) %>% 
  group_by(grps, night) %>%
  summarise(night.depids = length(unique(depid)),
            night.hr.bins = length(unique(hr_bin))) 
write.csv(sum.night, "summary tables/sum.sample.sizes.night.csv", row.names = F)
