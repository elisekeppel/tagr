# Plot boxplots of night time within 20 m by time

################################################################################
################################################################################
# 1. Overall
################################################################################
################################################################################
plot.dir <- "plots/night"
plot.dir.night20m <- file.path(plot.dir, "night20m")

# These files already created in 3d and include the loc.new data from below for cutting by lon
ss <- readRDS(file.path(dir, "data/processing", paste0("ss.for.plotting", ".rds")))
ss.sf <- readRDS(file.path(dir, "data/processing", paste0("ss.sf", ".rds")))

# # # filter for within cemore area
# dep.data.depth.hr.bins.prop.night %<>% mutate(month_abb = factor(month_abb, levels = month.abb))
# ss <- dep.data.depth.hr.bins.prop.night %>%
#   filter(area == "salishsea") %>% # 3064209 x 50
#   mutate(region.grp = case_when(
#     region %like% "Swiftsure" ~ "Swiftsure_plus",
#     region %like% "JdF" ~ "JdF",
#     !region %like% "Swiftsure" & !region %like% "JdF" ~ region
#   ), region.jdf = case_when(
#     region %like% "JdF" ~ "JdF",
#     !region %like% "JdF" ~ region
#   ),
#   months.grp = factor(case_when(
#     month %in% c(6,7) ~ "JunJul",
#     month == 8 ~ "Aug",
#     month %in% c(9,10) ~ "SepOct"), 
#     levels = c(
#       "JunJul", "Aug","SepOct"
#     )))

unique(ss$area)
unique(ss$depid) %>% length() # 36

# overall
# tx <- aggregate(cbind(depid, hr_bin)~night+region+region.jdf+region.grp, ss, n_distinct)
tx <- aggregate(cbind(depid, hr_bin)~night, ss, n_distinct)
ss %>%
  ggplot() +
  geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
  geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")
ggsave(file.path(plot.dir.night20m, paste0("1. night20.overall", ".png")), height = 9, width = 12)
# 
# ################################################################################
# ################################################################################
# # 2. Regions
# ################################################################################
# ################################################################################
# # region
# ss %>% 
#   group_by(region) %>% 
#   summarise(depids  = length(unique(depid)),
#             hr_bins = length(unique(hr_bin)))
# # region                depids hr_bins
# # <chr>                  <int>   <int>
# # 1 E JdF                      6      46
# # 2 Swiftsure                 11     253
# # 3 Swiftsure and further      2     140
# # 4 W-Central JdF             17     448
# 
# ss %>% 
#   group_by(region, night) %>% 
#   summarise(depids  = length(unique(depid)),
#             hr_bins = length(unique(hr_bin)))
# # region                night depids hr_bins
# # <chr>                 <chr>   <int>   <int>
# # 1 E JdF                 night        2       3
# # 2 E JdF                 day         6      43
# # 3 Swiftsure             night        5      29
# # 4 Swiftsure             day        11     174
# # 5 Swiftsure             night       5      50
# # 6 Swiftsure and further night        2      16
# # 7 Swiftsure and further day         2      80
# # 8 Swiftsure and further night       2      44
# # 9 W-Central JdF         night       12      38
# # 10 W-Central JdF         day        17     268
# # 11 W-Central JdF         night       9     142
# 
# never have night for E jdf so must group with other jdf
tx <- aggregate(cbind(depid, hr_bin)~night+region, ss, n_distinct)

ss %>%
  ggplot() +
  geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
  geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~region)
ggsave(file.path(plot.dir.night20m, paste0("night20.region", ".png")), height = 9, width = 12)
# 
# #-------------------------------------------------------------------------------
# # Group JdF
# ss %>% 
#   group_by(region.jdf) %>% 
#   summarise(depids  = length(unique(depid)),
#             hr_bins = length(unique(hr_bin)))
# ss %>% 
#   group_by(region.jdf, night) %>% 
#   summarise(depids  = length(unique(depid)),
#             hr_bins = length(unique(hr_bin)))
# 
# # region.jdf            depids hr_bins
# # <chr>                  <int>   <int>
# # 1 JdF                       23     494
# # 2 Swiftsure                 11     253
# # 3 Swiftsure and further      2     140
# 
# # region.jdf            night depids hr_bins
# # <chr>                 <chr>   <int>   <int>
# # 1 JdF                   night       14      41
# # 2 JdF                   day        23     311
# # 3 JdF                   night       9     142
# # 4 Swiftsure             night        5      29
# # 5 Swiftsure             day        11     174
# # 6 Swiftsure             night       5      50
# # 7 Swiftsure and further night        2      16
# # 8 Swiftsure and further day         2      80
# # 9 Swiftsure and further night       2      44
# 
tx <- aggregate(cbind(depid, hr_bin)~night+region.jdf, ss, n_distinct)
ss %>%
  ggplot() +
  geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
  geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~region.jdf, ncol = 2)
ggsave(file.path(plot.dir.night20m, paste0("night20.","region.jdf", ".png")), height = 9, width = 12)
# 
# #-------------------------------------------------------------------------------
# # Group jdf vs sw
# ss %>% 
#   group_by(region.grp) %>% 
#   summarise(depids  = length(unique(depid)),
#             hr_bins = length(unique(hr_bin)))
# ss %>% 
#   group_by(region.grp, night) %>% 
#   summarise(depids  = length(unique(depid)),
#             hr_bins = length(unique(hr_bin)))
# 
# # region.grp     depids hr_bins
# # <chr>           <int>   <int>
# # 1 JdF                23     494
# # 2 Swiftsure_plus     13     393
# 
# # region.grp     night depids hr_bins
# # <chr>          <chr>   <int>   <int>
# # 1 JdF            night       14      41
# # 2 JdF            day        23     311
# # 3 JdF            night       9     142
# # 4 Swiftsure_plus night        7      45
# # 5 Swiftsure_plus day        13     254
# # 6 Swiftsure_plus night       7      94
# 
tx <- aggregate(cbind(depid, hr_bin)~night+region.grp, ss, n_distinct)

ss %>%
  ggplot() +
  # geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
  geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~region.grp, ncol = 2)
ggsave(file.path(plot.dir.night20m, paste0("night20.", "region.grp", ".png")), height = 9, width = 12)
# 
# 
# ################################################################################
# ################################################################################
# #3.  Months
# ################################################################################
# ################################################################################
# ss %>% 
#   group_by(month) %>% 
#   summarise(depids  = length(unique(depid)),
#             hr_bins = length(unique(hr_bin)))
# ss %>% 
#   group_by(month, night) %>% 
#   summarise(depids  = length(unique(depid)),
#             hr_bins = length(unique(hr_bin)))
# 
# # month depids hr_bins
# # <dbl>  <int>   <int>
# # 1     6      5     201
# # 2     7      5      40
# # 3     8     11     270
# # 4     9     12     356
# # 5    10      3      20
# 
# # month night depids hr_bins
# # <dbl> <chr>   <int>   <int>
# # 1     6 night        4      26
# # 2     6 day         5     132
# # 3     6 night       4      43
# # 4     7 night        2       3
# # 5     7 day         5      37
# # 6     8 night        7      26
# # 7     8 day        11     171
# # 8     8 night       6      73
# # 9     9 night        7      29
# # 10     9 day        12     212
# # 11     9 night       5     115
# # 12    10 night        1       2
# # 13    10 day         3      13
# # 14    10 night       1       5
# 
# should group sept/oct (only 1 night and night depid, 2 night hr bins in oct) and jun/july (only 3 night hr bins)
tx <- aggregate(cbind(depid, hr_bin)~night+month, ss, n_distinct)

ss %>%
  ggplot() +
  # geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
  geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~month, ncol = 2)
ggsave(file.path(plot.dir.night20m, paste0("night20.", "month", ".png")), height = 12, width = 9)

# #-------------------------------------------------------------------------------
# Group months
ss %>%
  group_by(months.grp) %>%
  summarise(depids  = length(unique(depid)),
            hr_bins = length(unique(hr_bin)))
ss %>%
  group_by(months.grp, night) %>%
  summarise(depids  = length(unique(depid)),
            hr_bins = length(unique(hr_bin)))
# months.grp depids hr_bins
# <fct>       <int>   <int>
#   1 JunJul         10     241
# 2 Aug            11     270
# 3 SepOct         15     376
 
# months.grp night depids hr_bins
# <fct>      <chr>  <int>   <int>
#   1 JunJul     day       10     208
# 2 JunJul     night      4      50
# 3 Aug        day       11     205
# 4 Aug        night      6      85
# 5 SepOct     day       15     266
# 6 SepOct     night      6     136

tx <- aggregate(cbind(depid, hr_bin)~night+months.grp, ss, n_distinct)

ss %>% ggplot() +
  geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
  geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~months.grp)
ggsave(file.path(plot.dir.night20m, paste0("night20.", "months.grp", ".png")), height = 9, width = 12)


################################################################################
################################################################################
# 4. Region x months
################################################################################
################################################################################
# ss %>% 
#   group_by(month, region) %>% 
#   summarise(depids  = length(unique(depid)),
#             hr_bins = length(unique(hr_bin)))
# ss %>% 
#   group_by(month, region, night) %>% 
#   summarise(depids  = length(unique(depid)),
#             hr_bins = length(unique(hr_bin))) %>% print(n="all")
# tx <- aggregate(cbind(depid, hr_bin)~night+month+region, ss, n_distinct)
# 
# ss %>% 
#   ggplot() +
#   # geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
#   geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
#   geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
#   geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")+
#   facet_wrap(month~region, ncol = 2)
# ggsave(file.path(plot.dir.night20m, paste0("night20.", "month.x.region", ".png")), height = 12, width = 9)

# group months
# tx <- aggregate(cbind(depid, hr_bin)~night+months.grp+region, ss, n_distinct)
# 
# ss %>% 
#   ggplot() +
#   # geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
#   geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
#   geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
#   geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")+
#   facet_wrap(months.grp~region)
# ggsave(file.path(plot.dir.night20m, paste0("night20.", "months.grp.x.region", ".png")), height = 12, width = 9)

#-------------------------------------------------------------------------------
# group jdf
# tx <- aggregate(cbind(depid, hr_bin)~night+month+region.jdf, ss, n_distinct)
# 
# ss %>% 
#   ggplot() +
#   # geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
#   geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
#   geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
#   geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")+
#   facet_wrap(month~region.jdf, ncol = 2)
# ggsave(file.path(plot.dir.night20m, paste0("night20.", "month.x.region.jdf", ".png")), height = 9, width = 12)

#-------------------------------------------------------------------------------
# group regions
# tx <- aggregate(cbind(depid, hr_bin)~night+month+region.grp, ss, n_distinct)
# 
# ss %>% 
#   ggplot() +
#   # geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
#   geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
#   geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
#   geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")+
#   facet_wrap(month~region.grp, ncol = 2)
# ggsave(file.path(plot.dir.night20m, paste0("night20.", "month.x.region.grp", ".png")), height = 9, width = 12)
# 
# tx <- aggregate(cbind(depid, hr_bin)~night+months.grp+region.grp, ss, n_distinct)
#-------------------------------------------------------------------------------
# group months and region.jdf
# tx <- aggregate(cbind(depid, hr_bin)~night+months.grp+region.jdf, ss, n_distinct)
# 
# ss %>% 
#   ggplot() +
#   # geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
#   geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
#   geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
#   geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")+
#   facet_wrap(months.grp~region.jdf, ncol = 2)
# ggsave(file.path(plot.dir.night20m, paste0("night20.", "months.grp.x.region.jdf", ".png")), height = 9, width = 12)
#-------------------------------------------------------------------------------
# group months and regions

# tx <- aggregate(cbind(depid, hr_bin)~night+months.grp+region.grp, ss, n_distinct)
# 
# ss %>% 
#   ggplot() +
#   # geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
#   geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
#   geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
#   geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")+
#   facet_wrap(months.grp~region.grp, ncol = 2)
# ggsave(file.path(plot.dir.night20m, paste0("night20.", "months.grp.x.region.grp", ".png")), height = 9, width = 12)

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
# done in 3d

################################################################################
################################################################################
# 6. Regions after splitting by lon
################################################################################
################################################################################
# region
ss %>% 
  group_by(split.lon, night) %>% 
  summarise(depids  = length(unique(depid)),
            hr_bins = length(unique(hr_bin)))
# split.lon night depids hr_bins
# <fct>     <chr>  <int>   <int>
#   1 west      day        1      33
# 2 west      night      1      18
# 3 sw        day       13     225
# 4 sw        night      6      66
# 5 wc_jdf    day       18     369
# 6 wc_jdf    night     10     183
# 7 e_jdf     day        7      55
# 8 e_jdf     night      1       6

tx <- aggregate(cbind(depid, hr_bin)~night+split.lon, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
  geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~split.lon)
ggsave(file.path(plot.dir.night20m, paste0("night20.", "split.lon", ".png")), height = 9, width = 12)

tx <- aggregate(cbind(depid, hr_bin)~night + loc.split, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin, fill = loc.split)) +
  geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(loc.split~depid, nrow = )
ggsave(file.path(plot.dir.night20m, paste0("night20.", "loc.split.depid", ".png")), height = 9, width = 12)

#-------------------------------------------------------------------------------

tx <- aggregate(cbind(depid, hr_bin)~night+month_abb + loc.split+split.lon, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin, fill = split.lon)) +
  geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(month_abb~loc.split, nrow = 2)+
  theme(legend.position = "bottom")
ggsave(file.path(plot.dir.night20m, paste0("night20.", "loc.split.month.split.lon", ".png")), height = 9, width = 12)

tx <- aggregate(cbind(depid, hr_bin)~night+month_abb + split.lon, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin, fill = split.lon)) +
  geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(month_abb~split.lon, nrow = 2)+
  theme(legend.position = "bottom")
ggsave(file.path(plot.dir.night20m, paste0("night20.", "month.split.lon", ".png")), height = 9, width = 12)

tx <- aggregate(cbind(depid, hr_bin)~night+month_abb + loc.new, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin, fill = month_abb)) +
  geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(loc.new~month_abb, nrow = 2)+
  theme(legend.position = "bottom")
ggsave(file.path(plot.dir.night20m, paste0("night20.", "loc.new.month", ".png")), height = 9, width = 12)

#-------------------------------------------------------------------------------

ss %>% 
  group_by(loc.new, night, months.grp) %>% 
  summarise(depids  = length(unique(depid)),
            hr_bins = length(unique(hr_bin)))
# loc.new night months.grp depids hr_bins
# <chr>   <chr> <fct>       <int>   <int>
#   1 jdf     day   JunJul          5      40
# 2 jdf     day   Aug             7     140
# 3 jdf     day   SepOct         12     243
# 4 jdf     night Aug             4      58
# 5 jdf     night SepOct          6     130
# 6 sw      day   JunJul          5     168
# 7 sw      day   Aug             4      33
# 8 sw      day   SepOct          4      24
# 9 sw      night JunJul          4      50
# 10 sw      night Aug             1       9
# 11 sw      night SepOct          1       7
# 12 west    day   Aug             1      33
# 13 west    night Aug             1      18

tx <- aggregate(cbind(depid, hr_bin)~night+months.grp + loc.new, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin, fill = months.grp)) +
  geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(loc.new~months.grp, nrow = 2)+
  theme(legend.position = "bottom")
ggsave(file.path(plot.dir.night20m, paste0("night20.", "loc.new.months.grp", ".png")), height = 9, width = 12)

################################################################################
################################################################################

################################################################################
################################################################################

################################################################################
################################################################################

# HOW MUCH TIME IN EACH night BIN IS SPENT IN EACH DEPTH 
# Already have the amount of time in shallow depth in each hr_bin - now have the night's joined
# in 4 ways (1, 5, 15 and 30 min cut-offs)
# so roll up the already assigned times in each shallow_depth by hour, but group on each night definition
################################################################################
################################################################################
# 7a. Combine night and depth x hr bin data
################################################################################
################################################################################
# done in 3d.

sum.data.ss30 <- readRDS(file.path(dir, "data/processing", paste0("sum.data.ss30", ".rds")))

# sum.data.long <- sum.data %>%  # 3688
#   pivot_longer(cols = c(night.01min, night.05min, night.15min, night.30min),
#                names_to = "night.cutoff", values_to = "night") %>%  # 3548 ss only
#   filter(night.cutoff=="night.30min") %>% 
#   dplyr::select(-c(night01, night05, night15)) #922
# sum(is.na(sum.data.long)) #4900; 3920 ss only - na's for other nights; 0 for only night30
# colSums(is.na(sum.data.long))
# 
# saveRDS(sum.data.long, file.path(dir, "data/processing", paste0("sum.data.long", ".rds")))
# sum.data.long <- readRDS(file.path(dir, "data/processing", paste0("sum.data.long", ".rds")))

std.err <- function(x, na.rm = T) sd(x)/sqrt(length(x))

################################################################################
################################################################################
# 7b. Average amount of time (minutes) in each depth bin in each night category per depid
################################################################################
################################################################################
mn.mph.p.night.p.dep <- sum.data.ss30 %>%  # 77 x 19
  group_by(area, loc.new, months.grp, depth_bin, depid, mins_depid, night) %>%
  summarise(depid.mins.night = sum(mins_hr_bin, na.rm = T), # minutes in night bin for each depid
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
sum(is.na(mn.mph.p.night.p.dep)) # 6
colSums(is.na(mn.mph.p.night.p.dep)) # all sd and se columns are NA for night periods that only contain one hr_bin

saveRDS(mn.mph.p.night.p.dep, file.path(dir, "data/processing", paste0("mn.mph.p.night.p.dep", ".rds")))
# mn.mph.p.night.p.dep <- readRDS(file.path(dir, "data/processing", paste0("mn.mph.p.night.p.dep", ".rds")))

################################################################################
################################################################################
# 7c. Rolled up amount of time (minutes) in each depth bin in each night category
# --- just in salish sea and for night.30min
################################################################################
################################################################################
# All depids combined

mn.mph.p.night <- mn.mph.p.night.p.dep %>% 
  # filter(!depid == "Mn221017-TDR21") %>% # 92 depid x night periods
  group_by(area, depth_bin, night) %>%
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
sum(is.na(mn.mph.p.night)) # 0
saveRDS(mn.mph.p.night, file.path(dir, "data/processing", paste0("mn.mph.p.night", ".rds")))
mn.mph.p.night %>% write.csv(paste0("summary tables/mn.mph.p.night", ".csv"))

# per loc.new
mn.mph.p.night.loc.new <- mn.mph.p.night.p.dep %>% 
  # filter(!depid == "Mn221017-TDR21") %>% # 92 depid x night periods
  # group_by(area, loc.new, months.grp, depth_bin, depid, mins_depid, night) %>%
  group_by(area,loc.new, depth_bin, night) %>%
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
sum(is.na(mn.mph.p.night.loc.new)) # 12
colSums(is.na(mn.mph.p.night.loc.new)) # all sd and se columns are NA for night periods that only contain one hr_bin

saveRDS(mn.mph.p.night.loc.new, file.path(dir, "data/processing", paste0("mn.mph.p.night.loc.new", ".rds")))
mn.mph.p.night.loc.new %>% write.csv(paste0("summary tables/mn.mph.p.night.loc.new",".csv"))

# per months.grp
mn.mph.p.night.mon.grp <- mn.mph.p.night.p.dep %>% 
  # filter(!depid == "Mn221017-TDR21") %>% # 92 depid x night periods
  # group_by(area, loc.new, months.grp, depth_bin, depid, mins_depid, night) %>%
  group_by(area, months.grp, depth_bin, night) %>%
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
sum(is.na(mn.mph.p.night.mon.grp)) # 0

saveRDS(mn.mph.p.night.mon.grp, file.path(dir, "data/processing", paste0("mn.mph.p.night.mon.grp", ".rds")))
mn.mph.p.night.mon.grp %>% write.csv(paste0("summary tables/mn.mph.p.night.mon.grp",".csv"))


# per months.grp x loc.new
mn.mph.p.night.loc.new.x.mon.grp <- mn.mph.p.night.p.dep %>% 
  # filter(!depid == "Mn221017-TDR21") %>% # 92 depid x night periods
  # group_by(area, loc.new, months.grp, depth_bin, depid, mins_depid, night) %>%
  group_by(area, loc.new, months.grp, depth_bin, night) %>%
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
sum(is.na(mn.mph.p.night.loc.new.x.mon.grp)) # 24
colSums(is.na(mn.mph.p.night.loc.new.x.mon.grp)) # 

saveRDS(mn.mph.p.night.loc.new.x.mon.grp, file.path(dir, "data/processing", paste0("mn.mph.p.night.loc.new.x.mon.grp", ".rds")))
mn.mph.p.night.loc.new.x.mon.grp %>% write.csv(paste0("summary tables/mn.mph.p.night.loc.new.x.mon.grp",".csv"))


################################################################################
################################################################################
# 7d. Average amount of time (minutes) in each depth bin in each night category *** NOT PER DEPID
################################################################################
################################################################################
big.mn.mph.p.night <- sum.data.ss30 %>%  # 3 x 15
  group_by(area, depth_bin, night) %>%
  summarise(mins.night = sum(mins_hr_bin, na.rm = T), # minutes in night bin OVERALL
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
sum(is.na(big.mn.mph.p.night)) # 0

saveRDS(big.mn.mph.p.night, file.path(dir, "data/processing", paste0("big.mn.mph.p.night", ".rds")))
big.mn.mph.p.night %>% write.csv(paste0("summary tables/big.mn.mph.p.night",".csv"))
# big.mn.mph.p.night <- readRDS(file.path(dir, "data/processing", paste0("big.mn.mph.p.night", ".rds")))

#-------------------------------------------------------------------------------
# loc.new
big.mn.mph.p.night.loc.new <- sum.data.ss30 %>%  # 9 x 16
  # group_by(area, loc.new, months.grp, depth_bin, depid, night) %>%
  group_by(area, loc.new, depth_bin, night) %>%
  summarise(mins.night = sum(mins_hr_bin, na.rm = T), # minutes in night bin OVERALL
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
sum(is.na(big.mn.mph.p.night.loc.new)) # 0

saveRDS(big.mn.mph.p.night.loc.new, file.path(dir, "data/processing", paste0("big.mn.mph.p.night.loc.new", ".rds")))
big.mn.mph.p.night.loc.new %>% write.csv(paste0("summary tables/big.mn.mph.p.night.loc.new",".csv"))
# big.mn.mph.p.night.loc.new <- readRDS(file.path(dir, "data/processing", paste0("big.mn.mph.p.night.loc.new", ".rds")))

#-------------------------------------------------------------------------------
# months.grp
big.mn.mph.p.night.mon.grp <- sum.data.ss30 %>%  # 9 x 16
  # group_by(area, loc.new, months.grp, depth_bin, depid, night) %>%
  group_by(area, months.grp, depth_bin, night) %>%
  summarise(mins.night = sum(mins_hr_bin, na.rm = T), # minutes in night bin OVERALL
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
sum(is.na(big.mn.mph.p.night.mon.grp)) # 0

saveRDS(big.mn.mph.p.night.mon.grp, file.path(dir, "data/processing", paste0("big.mn.mph.p.night.mon.grp", ".rds")))
big.mn.mph.p.night.mon.grp %>% write.csv(paste0("summary tables/big.mn.mph.p.night.mon.grp",".csv"))
# big.mn.mph.p.night.mon.grp <- readRDS(file.path(dir, "data/processing", paste0("big.mn.mph.p.night.mon.grp", ".rds")))


#-------------------------------------------------------------------------------
# loc.new x months.grp
big.mn.mph.p.night.loc.data.mon.grp <- sum.data.ss30 %>%  # 9 x 16
  # group_by(area, loc.new, months.grp, depth_bin, depid, night) %>%
  group_by(area, loc.new, months.grp, depth_bin, night) %>%
  summarise(mins.night = sum(mins_hr_bin, na.rm = T), # minutes in night bin OVERALL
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
sum(is.na(big.mn.mph.p.night.loc.data.mon.grp)) # 0
colSums(is.na(big.mn.mph.p.night.loc.data.mon.grp)) # all sd and se columns are NA for night periods that only contain one hr_bin

saveRDS(big.mn.mph.p.night.loc.data.mon.grp, file.path(dir, "data/processing", paste0("big.mn.mph.p.night.loc.data.mon.grp", ".rds")))
big.mn.mph.p.night.loc.data.mon.grp %>% write.csv(paste0("summary tables/big.mn.mph.p.night.loc.data.mon.grp",".csv"))
# big.mn.mph.p.night.loc.data.mon.grp <- readRDS(file.path(dir, "data/processing", paste0("big.mn.mph.p.night.loc.data.mon.grp", ".rds")))




################################################################################
################################################################################
# 7e. FINAL Average amount of time (minutes) in each depth bin in each night category 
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
mn.mph.p.night.p.dep.final <- sum.data.ss30.grps %>%  # 77 x 19
  group_by(area, grps, months.grp, depth_bin, depid, mins_depid, crep30) %>%
  summarise(depid.mins.night = sum(mins_hr_bin, na.rm = T), # minutes in night bin for each depid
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
sum(is.na(mn.mph.p.night.p.dep.final)) # 42
colSums(is.na(mn.mph.p.night.p.dep.final)) # all sd and se columns are NA for night periods that only contain one hr_bin

saveRDS(mn.mph.p.night.p.dep.final, file.path(dir, "data/processing", paste0("mn.mph.p.night.p.dep.final", ".rds")))


mn.mph.p.night.final <- mn.mph.p.night.p.dep.final %>%  # 18x17
  # filter(!depid == "Mn221017-TDR21") %>% # 92 depid x night periods
  # group_by(area, loc.new, months.grp, depth_bin, depid, mins_depid, night) %>%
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
sum(is.na(mn.mph.p.night.final)) # 42
colSums(is.na(mn.mph.p.night.final)) # 

saveRDS(mn.mph.p.night.final, file.path(dir, "data/processing", paste0("mn.mph.p.night.final", ".rds")))
mn.mph.p.night.final %>% write.csv(paste0("summary tables/mn.mph.p.night.final",".csv"))

plot.dir <- "plots/night"
plot.dir.night20m <- file.path(plot.dir, "night20m")


# tx <- aggregate(cbind(mean.prop.hrly.20, depid, grps)~crep30, mn.mph.p.night.p.dep.final, n_distinct)
tx <- mn.mph.p.night.p.dep.final %>% group_by(crep30, grps) %>% 
  summarise(depids = length(unique(depid)), hr.bins = sum(n.hr.bins))
tx

mn.mph.p.night.p.dep.final %>%
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = mean.prop.hrly.20, fill = months.grp)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depids), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr.bins), colour = "red") +
  facet_wrap(.~grps)+
  ggtitle("Mean +/- sd hourly minutes 20 m or shallower (mean of tag/depid means)", sub = "Hour bins were designated as nightuscular if > 30 minutes were within nightuscular time")
ggsave(file.path(plot.dir.night20m, paste0("prop.20m.night.final.grps.depid", ".png")), height = 7, width = 10)

# ggplot(data = mn.mph.p.night.final,
#        aes(x = crep30, y = mn.mn.prop.hrly.20, colour = crep30, fill = crep30)) +
#   geom_col(position = "dodge") +
#   geom_errorbar(aes(ymin = mn.mn.prop.hrly.20 - sd.mn.prop.hrly.20,
#                     ymax = mn.mn.prop.hrly.20 + sd.mn.prop.hrly.20,
#                     group = crep30), position = "dodge") +
#   facet_wrap(.~grps) +
#   theme(axis.text.x = element_text(angle = 45)) +
#   ggtitle("Mean +/- sd hourly minutes 20 m or shallower (mean of mean by depid)", sub = "Hour bins were designated as nightuscular if > 30 minutes were within nightuscular time")
# ggsave(file.path(plot.dir.night20m, paste0("prop.20m.night.final.grps.depid", ".png")), height = 7, width = 10)

#-------------------------------------------------------------------------------
# 12 m
#-------------------------------------------------------------------------------

plot.dir <- "plots/night"
plot.dir.night12m <- file.path(plot.dir, "night12m")


# tx <- aggregate(cbind(mean.prop.hrly.20, depid, grps)~crep30, mn.mph.p.night.p.dep.final, n_distinct)
tx <- mn.mph.p.night.p.dep.final %>% group_by(crep30, grps) %>% 
  summarise(depids = length(unique(depid)), hr.bins = sum(n.hr.bins))
tx

mn.mph.p.night.p.dep.final %>%
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = mean.prop.hrly.12, fill = months.grp)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depids), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr.bins), colour = "red") +
  facet_wrap(.~grps)+
  ggtitle("Mean +/- sd hourly minutes 12 m or shallower (mean of tag/depid means)", sub = "Hour bins were designated as nightuscular if > 30 minutes were within nightuscular time")
ggsave(file.path(plot.dir.night12m, paste0("prop.12m.night.final.grps.depid", ".png")), height = 7, width = 10)

# ggplot(data = mn.mph.p.night.final,
#        aes(x = crep30, y = mn.mn.prop.hrly.12, colour = crep30, fill = crep30)) +
#   geom_col(position = "dodge") +
#   geom_errorbar(aes(ymin = mn.mn.prop.hrly.12 - sd.mn.prop.hrly.12,
#                     ymax = mn.mn.prop.hrly.12 + sd.mn.prop.hrly.12,
#                     group = crep30), position = "dodge") +
#   facet_wrap(.~grps) +
#   theme(axis.text.x = element_text(angle = 45)) +
#   ggtitle("Mean +/- sd hourly minutes 12 m or shallower (mean of mean by depid)", sub = "Hour bins were designated as nightuscular if > 30 minutes were within nightuscular time")
# ggsave(file.path(plot.dir.night12m, paste0("prop.12m.night.final.grps.depid", ".png")), height = 7, width = 10)

#-------------------------------------------------------------------------------
# weighted (not by depid)
#-------------------------------------------------------------------------------
big.mn.mph.p.night.final <- sum.data.ss30.grps %>%  # 9 x 16
  # group_by(area, loc.new, months.grp, depth_bin, depid, night) %>%
  group_by(area, grps, depth_bin, crep30) %>%
  summarise(mins.night = sum(mins_hr_bin, na.rm = T), # minutes in night bin OVERALL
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
sum(is.na(big.mn.mph.p.night.final)) # 6

saveRDS(big.mn.mph.p.night.final, file.path(dir, "data/processing", paste0("big.mn.mph.p.night.final", ".rds")))
big.mn.mph.p.night.final %>% write.csv(paste0("summary tables/big.mn.mph.p.night.final",".csv"))
# big.mn.mph.p.night.loc.data.mon.grp <- readRDS(file.path(dir, "data/processing", paste0("big.mn.mph.p.night.loc.data.mon.grp", ".rds")))

tx <- sum.data.ss30.grps %>% group_by(crep30, grps) %>% 
  summarise(depids = length(unique(depid)), hr.bins = length(unique(hr_bin)))
tx

sum.data.ss30.grps %>%
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin, fill = months.grp)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depids), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr.bins), colour = "red") +
  facet_wrap(.~grps)+
  ggtitle("Mean +/- sd hourly minutes 20 m or shallower (mean of all hr bins)", sub = "Hour bins were designated as nightuscular if > 30 minutes were within nightuscular time")
ggsave(file.path(plot.dir.night20m, paste0("prop.20m.night.final.grps.overall", ".png")), height = 7, width = 10)

# ggplot(data = big.mn.mph.p.night.final,
#        aes(x = crep30, y = mean.prop.hrly.20, colour = crep30, fill = crep30)) +
#   geom_col(position = "dodge") +
#   geom_errorbar(aes(ymin = mean.prop.hrly.20 - sd.prop.hrly.20,
#                     ymax = mean.prop.hrly.20 + sd.prop.hrly.20,
#                     group = crep30), position = "dodge") +
#   facet_wrap(.~grps) +
#   theme(axis.text.x = element_text(angle = 45)) +
#   # facet_wrap(months.grouped~grouped.region, nrow = 1) +
#   ggtitle("Mean +/- sd hourly minutes 20 m or shallower (overall mean)", sub = "Hour bins were designated as nightuscular if > 30 minutes were within nightuscular time")
# ggsave(file.path(plot.dir.night20m, paste0("prop.20m.night.final.grps.overall", ".png")), height = 7, width = 10)

#-------------------------------------------------------------------------------
# 12 m
#-------------------------------------------------------------------------------
plot.dir <- "plots/night"
plot.dir.night12m <- file.path(plot.dir, "night12m")


tx <- sum.data.ss30.grps %>% group_by(crep30, grps) %>% 
  summarise(depids = length(unique(depid)), hr.bins = length(unique(hr_bin)))
tx

sum.data.ss30.grps %>%
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth12_in_hr_bin, fill = months.grp)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depids), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr.bins), colour = "red") +
  facet_wrap(.~grps)+
  ggtitle("Mean +/- sd hourly minutes 12 m or shallower (mean of all hr bins)", sub = "Hour bins were designated as nightuscular if > 30 minutes were within nightuscular time")
ggsave(file.path(plot.dir.night12m, paste0("prop.12m.night.final.grps.overall", ".png")), height = 7, width = 10)
