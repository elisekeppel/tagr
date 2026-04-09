# Plot boxplots of night time within 20 m by time

################################################################################
################################################################################
# 1. Overall
################################################################################
################################################################################
plot.dir <- "plots/astro"
plot.dir.night20m <- file.path(plot.dir, "night20m")
# # filter for within cemore area
dep.data.depth.hr.bins.prop.astro %<>% mutate(month_abb = factor(month_abb, levels = month.abb))
ss <- dep.data.depth.hr.bins.prop.astro %>%
  filter(area == "salishsea") %>% # 3064209 x 50
  mutate(region.grp = case_when(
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
    )))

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
# # never have night for E jdf so must group with other jdf
# tx <- aggregate(cbind(depid, hr_bin)~night+region, ss, n_distinct)
# 
# ss %>% 
#   ggplot() +
#   geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
#   geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
#   geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")+
#   facet_wrap(.~region)
# ggsave(file.path(plot.dir.night20m, paste0("night20.region", ".png")), height = 9, width = 12)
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
# tx <- aggregate(cbind(depid, hr_bin)~night+region.jdf, ss, n_distinct)
# ss %>% 
#   ggplot() +
#   geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
#   geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
#   geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")+
#   facet_wrap(.~region.jdf, ncol = 2)
# ggsave(file.path(plot.dir.night20m, paste0("night20.","region.jdf", ".png")), height = 9, width = 12)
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
# tx <- aggregate(cbind(depid, hr_bin)~night+region.grp, ss, n_distinct)
# 
# ss %>% 
#   ggplot() +
#   # geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
#   geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
#   geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
#   geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")+
#   facet_wrap(.~region.grp, ncol = 2)
# ggsave(file.path(plot.dir.night20m, paste0("night20.", "region.grp", ".png")), height = 9, width = 12)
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
# # should group sept/oct (only 1 night and night depid, 2 night hr bins in oct) and jun/july (only 3 night hr bins)
# tx <- aggregate(cbind(depid, hr_bin)~night+month, ss, n_distinct)
# 
# ss %>% 
#   ggplot() +
#   # geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
#   geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
#   geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
#   geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")+
#   facet_wrap(.~month, ncol = 2)
# ggsave(file.path(plot.dir.night20m, paste0("night20.", "month", ".png")), height = 12, width = 9)
# 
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

tx <- aggregate(cbind(depid, hr_bin)~night+depid.loc + loc.split, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin, fill = loc.split)) +
  geom_text(data = tx, aes(x = night, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = night, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(loc.split~depid.loc, nrow = )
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
