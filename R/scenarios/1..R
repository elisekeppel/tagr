# Plot boxplots of time within top 20 m by :
# - crepuscular time only
# - day/night only
# - 4 regions
# - 3 regions
# - months only
# - grouped months only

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

# plot.dir <- "plots/astro"
plot.dir.crep20m <- file.path(plot.dir, "crep20m")
sum.depth.hr.bins.shallow.astro <- readRDS(file.path("data/processing", paste0("sum.depth.hr.bins.shallow.astro", ".rds")))
################################################################################

# OBJECTS FOR SPLOTTING CREATED IN 3d
# sum.depth.hr.bins <- readRDS(file.path(dir, "data/processing", paste0("sum.depth.hr.bins", ".rds"))) # 922 of just shallow
# locations.new <- ss %>% distinct(depid, area, region, loc.short, depid.short, loc.depid, split.lon, loc.split, loc.new)
ss.big <- readRDS(file.path(dir, "data/processing", paste0("ss.big.for.plotting", ".rds"))) # 3064209 x 59
ss.sf <-  readRDS(file.path(dir, "data/processing", paste0("ss.sf", ".rds"))) # 39 x 10
ss <-     readRDS(file.path(dir, "data/processing", paste0("ss.for.plotting", ".rds")))

loc.short <- ggplot() + geom_sf(data = ss.sf, aes(colour = loc.short), linewidth = 2) + coord.tag.ext
loc.split <- ggplot() + geom_sf(data = ss.sf, aes(colour = loc.split), linewidth = 2) + coord.tag.ext
split.lon <- ggplot() + geom_sf(data = ss.sf, aes(colour = split.lon), linewidth = 2) + coord.tag.ext
loc.new   <- ggplot() + geom_sf(data = ss.sf, aes(colour = loc.new  ), linewidth = 2) + coord.tag.ext
loc.new2  <- ggplot() + geom_sf(data = ss.sf, aes(colour = loc.new2 ), linewidth = 2) + coord.tag.ext

ggsave(plot = loc.short, filename = file.path("plots", "tag_grouping_scenarios", "overall", paste0("loc.short", ".png")))
ggsave(plot = loc.split, filename = file.path("plots", "tag_grouping_scenarios", "overall", paste0("loc.split", ".png")))
ggsave(plot = split.lon, filename = file.path("plots", "tag_grouping_scenarios", "overall", paste0("split.lon", ".png")))
ggsave(plot = loc.new  , filename = file.path("plots", "tag_grouping_scenarios", "overall", paste0("loc.new", ".png")))
ggsave(plot = loc.new2 , filename = file.path("plots", "tag_grouping_scenarios", "overall", paste0("loc.new2", ".png")))

# Summ:
# june sw most tags a bit more time in shallow at night than in day
# july jdf, no nights
# aug jdf night a bit less time in shallow
# aug sw same ?
# aug west of swiftsure - much more time in shallow at night
# sep/oct jdf more time in shallow at night than day
# sep/oct sw reverse - more time in shallow during day
# overall monthly trend of june more time at night in shallow, july? aug less time in shallow at night, sep/oct back to more except swiftsure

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
# 2 sw            13     270
# 3 wc_jdf        18     512
# 4 e_jdf          7      58

# split.lon crep30 depids hr_bins
# <fct>     <fct>   <int>   <int>
# 1 west      day         1      25
# 2 west      crep        1       8
# 3 west      night       1      14
# 4 sw        day        13     183
# 5 sw        crep        6      30
# 6 sw        night       6      57
# 7 wc_jdf    day        18     308
# 8 wc_jdf    crep       13      43
# 9 wc_jdf    night      10     161
# 10 e_jdf     day         7      49
# 11 e_jdf     crep        3       5
# 12 e_jdf     night       1       4

################################################################################
################################################################################
# Overall - depids coloured by factors
################################################################################
################################################################################

comp.plots <- "new_plots/comp.20m.depth.factors"

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = fct_reorder(.f=loc.depid, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE), 
                   y = prop_in_depth20_in_hr_bin, fill = Region)) +
  geom_text(data = tx, aes(x = loc.depid, y=-2,label = hr_bin), colour = "red")+
  theme(axis.text = element_text(angle = 45, hjust = 1))
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "depid.col.split.lon", ".png")), height = 9, width = 12)
# most of ejdf at low end of time in shallow, sw in middle and high end, most of wjdf in middle, but widespread
