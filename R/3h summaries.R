# last worked on Nov 20, 2025

hr.bin.depth <- readRDS(file.path(dir, "data/processing_old", paste0("hr.bin.depth", ".rds"))) # 1842 (922 of just shallow) = 1 row per depid hr_bin & depth_bin
astro.hrs <- readRDS(file.path(dir, "data/processing_old/before nov 13", paste0("astro.hrs", ".rds"))) # 1058 x 13

sum.dep.data.hr.bins <- readRDS(file.path(dir, "data/processing_old/before nov 13", paste0("sum.dep.data.hr.bins", ".rds"))) # 922
hr.depth.mins.astro <- readRDS(file.path(dir, "data/processing_old/before nov 13", paste0("sum.depth.bins.hrs.astro", ".rds"))) # 1820

sum.depth.bins.hrs.depid <- readRDS(file.path(dir, "data/processing_old/before nov 13", paste0("sum.depth.bins.hrs.depid", ".rds"))) # 40
sum.depth.bins.hrs <- readRDS(file.path(dir, "data/processing_old/before nov 13", paste0("sum.depth.bins.hrs", ".rds"))) # 1820 x 11
sum.depth.bins.hrs.astro <- readRDS(file.path(dir, "data/processing_old/before nov 13", paste0("sum.depth.bins.hrs.astro", ".rds"))) # 1820 x 26

mean.min.depth.p.hr.p.astro.total <- readRDS(file.path(dir, "data/processing_old/before nov 13", paste0("mean.min.depth.p.hr.p.astro.total", ".rds"))) # 4 x 45
mean.min.depth.p.hr.p.astro.p.depid <- readRDS(file.path(dir, "data/processing_old/before nov 13", paste0("mean.min.depth.p.hr.p.astro.p.depid", ".rds"))) # 95 x 41
mean.min.depth.p.hr.p.astro <- readRDS(file.path(dir, "data/processing_old/before nov 13", paste0("mean.min.depth.p.hr.p.astro", ".rds"))) # 4x37

sum.depth.bins.hrs.astro <- readRDS(file.path(dir, "data/processing_old/before nov 13", paste0("sum.depth.bins.hrs.astro", ".rds"))) # 1820 x 26
sum.depth.bins.hrs.astro %<>% filter(depth_bin == "shallow") %>% # %>% #921
  arrange(depid, start_hr_bin) %>% 
  mutate(crep30 = case_when(
    astro.30min %in% c("dawn", "dusk") ~ "crep",
    !astro.30min %in% c("dawn", "dusk") ~ astro.30min),
    crep01 = case_when(
      astro.01min %in% c("dawn", "dusk") ~ "crep",
      !astro.01min %in% c("dawn", "dusk") ~ astro.01min),
    hr_bin = paste(depid, hr_bin, sep = "_")) %>% 
  left_join(sum.depid[c("depid", "loc.short", "loc.depid")]) %>% 
  filter(!is.na(loc.short))

sum.depth.bins.hrs.astro$month_abb <- factor(sum.depth.bins.hrs.astro$month_abb, levels = month.abb) # %>% #921

unique(sum.depth.bins.hrs.astro$loc.short)

# quick glimpse at # tags per daily period, month/season, and location/region
# sum.depth.bins.hrs.astro %>% group_by(astro.30min) %>% 
#   summarise(n.depids = length(unique(depid)),
#             n.hrs = sum(mins_hr_bin)/60)
# sum.depth.bins.hrs.astro %>% group_by(crep30) %>% 
#   summarise(n.depids = length(unique(depid)),
#             n.hrs = sum(mins_hr_bin)/60)
# sum.depth.bins.hrs.astro %>% group_by(night) %>% 
#   summarise(n.depids = length(unique(depid)),
#             n.hrs = sum(mins_hr_bin)/60)
# sum.depth.bins.hrs.astro %>% group_by(season) %>% 
#   summarise(n.depids = length(unique(depid)),
#             n.hrs = sum(mins_hr_bin)/60)
# sum.depth.bins.hrs.astro %>% group_by(month_abb) %>% 
#   summarise(n.depids = length(unique(depid)),
#             n.hrs = sum(mins_hr_bin)/60)
# sum.depth.bins.hrs.astro %>% group_by(loc) %>% 
#   summarise(n.depids = length(unique(depid)),
#             n.hrs = sum(mins_hr_bin)/60)

ss %>% group_by(Crep) %>% 
  summarise(n.depids = length(unique(depid)),
            n.hrs = sum(mins_hr_bin)/60)
# Crep  n.depids n.hrs
# <fct>    <int> <dbl>
# 1 day         37 541. 
# 2 crep        21  84.3
# 3 night       16 232. 

ss %>% group_by(Night) %>% 
  summarise(n.depids = length(unique(depid)),
            n.hrs = sum(mins_hr_bin)/60)
# Night n.depids n.hrs
# <chr>    <int> <dbl>
# 1 day         37  625.
# 2 night       16  232.

ss %>% group_by(nt_w_cr) %>% 
  summarise(n.depids = length(unique(depid)),
            n.hrs = sum(mins_hr_bin)/60)
# Night n.depids n.hrs
# <chr>    <int> <dbl>
# 1 day         37  625.
# 2 night       16  232.

ss %>% group_by(Month) %>% 
  summarise(n.depids = length(unique(depid)),
            n.hrs = sum(mins_hr_bin)/60)
# Month n.depids n.hrs
# <fct>    <int> <dbl>
# 1 Jun          5 196. 
# 2 Jul          6  43.5
# 3 Aug         11 259. 
# 4 Sep         12 343. 
# 5 Oct          3  15.7

ss %>% group_by(Region) %>%
  summarise(n.depids = length(unique(depid)),
            n.hrs = sum(mins_hr_bin)/60)
# Region n.depids n.hrs
# <fct>     <int> <dbl>
# 1 west          1  45.8
# 2 sw           13 260. 
# 3 wjdf         18 489. 
# 4 ejdf          8  61.8
################################################################################################################################################################
################################################################################################################################################################
# Overall by astro
################################################################################################################################################################
################################################################################################################################################################
# mean hourly time in shallow water (12 m and 20 m)
# all hours of data equal amongst whale despite deployment time

astro30 <- sum.depth.bins.hrs.astro %>% 
  mutate(astro = astro.30min,
         astro.cutoff = "astro30") %>% 
  group_by(astro.cutoff, astro) %>% 
  summarise(mean.shallow.12m = mean(mins_p_hour_12m, na.rm = T),
            sd.shallow.12m = sd(mins_p_hour_12m, na.rm = T),
            prop.shallow.12m = mean(mins_p_hour_12m/mins_hr_bin, na.rm = T),
            mean.shallow.20m = mean(mins_p_hour_20m, na.rm = T),
            sd.shallow.20m = sd(mins_p_hour_20m, na.rm = T),
            prop.shallow.20m = mean(mins_p_hour_20m/mins_hr_bin, na.rm = T),
            minutes = sum(mins_hr_bin), sum(mins_p_hour_12m),
  )

ggplot() +
  geom_col(data = astro30,
           aes(x = astro, y = mean.shallow.20m, colour = astro, fill = astro), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  ggtitle("Mean hourly minutes 20 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/astro.30.min.p.hr.20m", ".png"), height = 3, width = 3)


astro01 <- sum.depth.bins.hrs.astro %>%
  mutate(astro = astro.01min,
         astro.cutoff = "astro01") %>%
  group_by(astro.cutoff, astro) %>%
  summarise(mean.shallow.12m = mean(mins_p_hour_12m, na.rm = T),
            sd.shallow.12m = sd(mins_p_hour_12m, na.rm = T),
            prop.shallow.12m = mean(mins_p_hour_12m/mins_hr_bin, na.rm = T),
            mean.shallow.20m = mean(mins_p_hour_20m, na.rm = T),
            sd.shallow.20m = sd(mins_p_hour_20m, na.rm = T),
            prop.shallow.20m = mean(mins_p_hour_20m/mins_hr_bin, na.rm = T),
            minutes = sum(mins_hr_bin), sum(mins_p_hour_12m),
  )

ggplot() +
  geom_col(data = astro01,
           aes(x = astro, y = mean.shallow.20m, colour = astro, fill = astro), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  ggtitle("Mean hourly minutes 20 m or shallower", sub = "Hour bins were designated as crepuscular if > 01 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/astro.01.min.p.hr.20m", ".png"), height = 3, width = 3)

astro <- bind_rows(astro30, astro01)
write.csv(astro, paste0("summary tables/sum.mins.", "astro", ".csv"), row.names = F)

################################################################################
# Overall by crep
################################################################################

crep30 <- sum.depth.bins.hrs.astro %>% 
  mutate(crep = crep30,
         crep.cutoff = "crep30") %>% 
  group_by(crep.cutoff, crep) %>% 
  summarise(mean.shallow.12m = mean(mins_p_hour_12m, na.rm = T),
            sd.shallow.12m = sd(mins_p_hour_12m, na.rm = T),
            prop.shallow.12m = mean(mins_p_hour_12m/mins_hr_bin, na.rm = T),
            mean.shallow.20m = mean(mins_p_hour_20m, na.rm = T),
            sd.shallow.20m = sd(mins_p_hour_20m, na.rm = T),
            prop.shallow.20m = mean(mins_p_hour_20m/mins_hr_bin, na.rm = T),
            minutes = sum(mins_hr_bin), sum(mins_p_hour_12m),
  )

ggplot() +
  geom_col(data = crep30,
           aes(x = crep, y = mean.shallow.20m, colour = crep, fill = crep), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  ggtitle("Mean hourly minutes 20 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/crep.30.min.p.hr.20m", ".png"), height = 3, width = 3)


crep01 <- sum.depth.bins.hrs.astro %>%
  mutate(crep = crep01,
         crep.cutoff = "crep01") %>%
  group_by(crep.cutoff, crep) %>%
  summarise(mean.shallow.12m = mean(mins_p_hour_12m, na.rm = T),
            sd.shallow.12m = sd(mins_p_hour_12m, na.rm = T),
            prop.shallow.12m = mean(mins_p_hour_12m/mins_hr_bin, na.rm = T),
            mean.shallow.20m = mean(mins_p_hour_20m, na.rm = T),
            sd.shallow.20m = sd(mins_p_hour_20m, na.rm = T),
            prop.shallow.20m = mean(mins_p_hour_20m/mins_hr_bin, na.rm = T),
            minutes = sum(mins_hr_bin), sum(mins_p_hour_12m),
  )

ggplot() +
  geom_col(data = crep01,
           aes(x = crep, y = mean.shallow.20m, colour = crep, fill = crep), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  ggtitle("Mean hourly minutes 20 m or shallower", sub = "Hour bins were designated as crepuscular if > 01 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/crep.01.min.p.hr.20m", ".png"), height = 3, width = 3)

crep <- bind_rows(crep30, crep01)
write.csv(crep, paste0("summary tables/sum.mins.", "crep", ".csv"), row.names = F)

################################################################################
# Overall by night/day
################################################################################

night <- sum.depth.bins.hrs.astro %>% 
  group_by(night) %>% 
  summarise(mean.shallow.12m = mean(mins_p_hour_12m, na.rm = T),
            sd.shallow.12m = sd(mins_p_hour_12m, na.rm = T),
            prop.shallow.12m = mean(mins_p_hour_12m/mins_hr_bin, na.rm = T),
            mean.shallow.20m = mean(mins_p_hour_20m, na.rm = T),
            sd.shallow.20m = sd(mins_p_hour_20m, na.rm = T),
            prop.shallow.20m = mean(mins_p_hour_20m/mins_hr_bin, na.rm = T),
            minutes = sum(mins_hr_bin), sum(mins_p_hour_12m),
  )
ggplot() +
  geom_col(data = night,
           aes(x = night, y = mean.shallow.20m, colour = night, fill = night), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  ggtitle("Mean hourly minutes 20 m or shallower")
ggsave(paste0("plots/mins_depth_bins/night.30.min.p.hr.20m", ".png"), height = 3, width = 3)
write.csv(night, paste0("summary tables/sum.mins.", "night", ".csv"), row.names = F)

################################################################################
# Overall by location
################################################################################
loc <- sum.depth.bins.hrs.astro %>% 
  group_by(loc) %>% 
  summarise(mean.shallow.12m = mean(mins_p_hour_12m, na.rm = T),
            sd.shallow.12m = sd(mins_p_hour_12m, na.rm = T),
            prop.shallow.12m = mean(mins_p_hour_12m/mins_hr_bin, na.rm = T),
            mean.shallow.20m = mean(mins_p_hour_20m, na.rm = T),
            sd.shallow.20m = sd(mins_p_hour_20m, na.rm = T),
            prop.shallow.20m = mean(mins_p_hour_20m/mins_hr_bin, na.rm = T),
            minutes = sum(mins_hr_bin), sum(mins_p_hour_12m),
  )

ggplot() +
  geom_col(data = loc,
           aes(x = loc, y = mean.shallow.20m, colour = loc, fill = loc), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  ggtitle("Mean hourly minutes 20 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/loc.30.min.p.hr.20m", ".png"), height = 3, width = 3)
write.csv(loc, paste0("summary tables/sum.mins.", "loc", ".csv"), row.names = F)

################################################################################
# Overall by season
################################################################################
season <- sum.depth.bins.hrs.astro %>% 
  group_by(season) %>% 
  summarise(mean.shallow.12m = mean(mins_p_hour_12m, na.rm = T),
            sd.shallow.12m = sd(mins_p_hour_12m, na.rm = T),
            prop.shallow.12m = mean(mins_p_hour_12m/mins_hr_bin, na.rm = T),
            mean.shallow.20m = mean(mins_p_hour_20m, na.rm = T),
            sd.shallow.20m = sd(mins_p_hour_20m, na.rm = T),
            prop.shallow.20m = mean(mins_p_hour_20m/mins_hr_bin, na.rm = T),
            minutes = sum(mins_hr_bin), sum(mins_p_hour_12m),
  )

ggplot() +
  geom_col(data = season,
           aes(x = season, y = mean.shallow.20m, colour = season, fill = season), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  ggtitle("Mean hourly minutes 20 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/season.30.min.p.hr.20m", ".png"), height = 3, width = 3)
write.csv(season, paste0("summary tables/sum.mins.", "season", ".csv"), row.names = F)

################################################################################
# Overall by month
################################################################################
month_abb <- sum.depth.bins.hrs.astro %>% 
  group_by(month_abb) %>% 
  summarise(mean.shallow.12m = mean(mins_p_hour_12m, na.rm = T),
            sd.shallow.12m = sd(mins_p_hour_12m, na.rm = T),
            prop.shallow.12m = mean(mins_p_hour_12m/mins_hr_bin, na.rm = T),
            mean.shallow.20m = mean(mins_p_hour_20m, na.rm = T),
            sd.shallow.20m = sd(mins_p_hour_20m, na.rm = T),
            prop.shallow.20m = mean(mins_p_hour_20m/mins_hr_bin, na.rm = T),
            minutes = sum(mins_hr_bin), sum(mins_p_hour_12m),
  )

ggplot() +
  geom_col(data = month_abb,
           aes(x = month_abb, y = mean.shallow.20m, colour = month_abb, fill = month_abb), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  ggtitle("Mean hourly minutes 20 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/month_abb.30.min.p.hr.20m", ".png"), height = 3, width = 3)
write.csv(month_abb, paste0("summary tables/sum.mins.", "month_abb", ".csv"), row.names = F)

################################################################################################################################################################
################################################################################################################################################################
# And by location and astro
################################################################################################################################################################
################################################################################################################################################################
astro30.loc <- sum.depth.bins.hrs.astro %>%
  mutate(astro = astro.30min,
         astro.cutoff = "astro30") %>% 
  group_by(astro.cutoff, astro, loc) %>% 
  summarise(mean.shallow.12m = mean(mins_p_hour_12m, na.rm = T),
            sd.shallow.12m = sd(mins_p_hour_12m, na.rm = T),
            prop.shallow.12m = mean(mins_p_hour_12m/mins_hr_bin, na.rm = T),
            mean.shallow.20m = mean(mins_p_hour_20m, na.rm = T),
            sd.shallow.20m = sd(mins_p_hour_20m, na.rm = T),
            prop.shallow.20m = mean(mins_p_hour_20m/mins_hr_bin, na.rm = T),
            minutes = sum(mins_hr_bin), sum(mins_p_hour_12m),
  ) %>% arrange(astro, loc)

ggplot() +
  geom_col(data = astro30.loc,
           aes(x = loc, y = mean.shallow.20m, colour = astro, fill = astro), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  ggtitle("Mean hourly minutes 20 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/astro30.loc.min.p.hr.20m", ".png"), height = 3, width = 3)


astro01.loc <- sum.depth.bins.hrs.astro %>%
  mutate(astro = astro.01min,
         astro.cutoff = "astro01") %>% 
  group_by(astro.cutoff, astro, loc) %>% 
  summarise(mean.shallow.12m = mean(mins_p_hour_12m, na.rm = T),
            sd.shallow.12m = sd(mins_p_hour_12m, na.rm = T),
            prop.shallow.12m = mean(mins_p_hour_12m/mins_hr_bin, na.rm = T),
            mean.shallow.20m = mean(mins_p_hour_20m, na.rm = T),
            sd.shallow.20m = sd(mins_p_hour_20m, na.rm = T),
            prop.shallow.20m = mean(mins_p_hour_20m/mins_hr_bin, na.rm = T),
            minutes = sum(mins_hr_bin), sum(mins_p_hour_12m),
  ) %>% arrange(astro, loc)

ggplot() +
  geom_col(data = astro01.loc,
           aes(x = loc, y = mean.shallow.20m, colour = astro, fill = astro), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  ggtitle("Mean hourly minutes 20 m or shallower", sub = "Hour bins were designated as crepuscular if > 01 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/astro01.loc.min.p.hr.20m", ".png"), height = 3, width = 3)

# distance travelled might impact amount of time in shallow water (ie. not spending as much time feeding at depth) 
astro.loc <- bind_rows(astro30.loc, astro01.loc)
write.csv(astro.loc, paste0("summary tables/sum.mins.", "astro.loc", ".csv"), row.names = F)

################################################################################
# And by loc and crep
################################################################################
crep30.loc <- sum.depth.bins.hrs.astro %>%
  mutate(crep = crep30,
         crep.cutoff = "crep30") %>% 
  group_by(crep.cutoff, crep, loc) %>% 
  summarise(mean.shallow.12m = mean(mins_p_hour_12m, na.rm = T),
            sd.shallow.12m = sd(mins_p_hour_12m, na.rm = T),
            prop.shallow.12m = mean(mins_p_hour_12m/mins_hr_bin, na.rm = T),
            mean.shallow.20m = mean(mins_p_hour_20m, na.rm = T),
            sd.shallow.20m = sd(mins_p_hour_20m, na.rm = T),
            prop.shallow.20m = mean(mins_p_hour_20m/mins_hr_bin, na.rm = T),
            minutes = sum(mins_hr_bin), sum(mins_p_hour_12m),
  ) %>% arrange(crep, loc)

ggplot() +
  geom_col(data = crep30.loc,
           aes(x = loc, y = mean.shallow.20m, colour = crep, fill = crep), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  ggtitle("Mean hourly minutes 20 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/crep30.loc.min.p.hr.20m", ".png"), height = 3, width = 3)


crep01.loc <- sum.depth.bins.hrs.astro %>%
  mutate(crep = crep01,
         crep.cutoff = "crep01") %>% 
  group_by(crep.cutoff, crep, loc) %>% 
  summarise(mean.shallow.12m = mean(mins_p_hour_12m, na.rm = T),
            sd.shallow.12m = sd(mins_p_hour_12m, na.rm = T),
            prop.shallow.12m = mean(mins_p_hour_12m/mins_hr_bin, na.rm = T),
            mean.shallow.20m = mean(mins_p_hour_20m, na.rm = T),
            sd.shallow.20m = sd(mins_p_hour_20m, na.rm = T),
            prop.shallow.20m = mean(mins_p_hour_20m/mins_hr_bin, na.rm = T),
            minutes = sum(mins_hr_bin), sum(mins_p_hour_12m),
  ) %>% arrange(crep, loc)

ggplot() +
  geom_col(data = crep01.loc,
           aes(x = loc, y = mean.shallow.20m, colour = crep, fill = crep), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  ggtitle("Mean hourly minutes 20 m or shallower", sub = "Hour bins were designated as crepuscular if > 01 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/crep01.loc.min.p.hr.20m", ".png"), height = 3, width = 3)

# distance travelled might impact amount of time in shallow water (ie. not spending as much time feeding at depth) 
crep.loc <- bind_rows(crep30.loc, crep01.loc)
write.csv(crep.loc, paste0("summary tables/sum.mins.", "crep.loc", ".csv"), row.names = F)

################################################################################
# And by loc and night
################################################################################
loc.night <- sum.depth.bins.hrs.astro %>% 
  group_by(loc, night) %>% 
  summarise(mean.shallow.12m = mean(mins_p_hour_12m, na.rm = T),
            sd.shallow.12m = sd(mins_p_hour_12m, na.rm = T),
            prop.shallow.12m = mean(mins_p_hour_12m/mins_hr_bin, na.rm = T),
            mean.shallow.20m = mean(mins_p_hour_20m, na.rm = T),
            sd.shallow.20m = sd(mins_p_hour_20m, na.rm = T),
            prop.shallow.20m = mean(mins_p_hour_20m/mins_hr_bin, na.rm = T),
            minutes = sum(mins_hr_bin), sum(mins_p_hour_12m),
  )

ggplot() +
  geom_col(data = loc.night,
           aes(x = loc, y = mean.shallow.20m, colour = night, fill = night), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  ggtitle("Mean hourly minutes 20 m or shallower", sub = "Hour bins were designated as crepuscular if > 01 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/loc.night.min.p.hr.20m", ".png"), height = 3, width = 3)

write.csv(loc.night, paste0("summary tables/sum.mins.", "loc.night", ".csv"), row.names = F)


################################################################################
# And by loc and season
################################################################################
loc.season <- sum.depth.bins.hrs.astro %>% 
  group_by(loc, season) %>% 
  summarise(mean.shallow.12m = mean(mins_p_hour_12m, na.rm = T),
            sd.shallow.12m = sd(mins_p_hour_12m, na.rm = T),
            prop.shallow.12m = mean(mins_p_hour_12m/mins_hr_bin, na.rm = T),
            mean.shallow.20m = mean(mins_p_hour_20m, na.rm = T),
            sd.shallow.20m = sd(mins_p_hour_20m, na.rm = T),
            prop.shallow.20m = mean(mins_p_hour_20m/mins_hr_bin, na.rm = T),
            minutes = sum(mins_hr_bin), sum(mins_p_hour_12m),
  )

ggplot() +
  geom_col(data = loc.season,
           aes(x = loc, y = mean.shallow.20m, colour = season, fill = season), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  ggtitle("Mean hourly minutes 20 m or shallower")
ggsave(paste0("plots/mins_depth_bins/loc.season.min.p.hr.20m", ".png"), height = 3, width = 3)

ggplot() +
  geom_col(data = loc.season,
           aes(x = season, y = mean.shallow.20m, colour = loc, fill = loc), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  ggtitle("Mean hourly minutes 20 m or shallower")
ggsave(paste0("plots/mins_depth_bins/season.loc.min.p.hr.20m", ".png"), height = 3, width = 3)

write.csv(loc.season, paste0("summary tables/sum.mins.", "loc.season", ".csv"), row.names = F)

################################################################################
# And by season and astro
################################################################################
season.astro30 <- sum.depth.bins.hrs.astro %>% 
  mutate(astro = astro.30min,
         astro.cutoff = "astro30") %>% 
  group_by(astro.cutoff, astro, season) %>% 
  summarise(mean.shallow.12m = mean(mins_p_hour_12m, na.rm = T),
            sd.shallow.12m = sd(mins_p_hour_12m, na.rm = T),
            prop.shallow.12m = mean(mins_p_hour_12m/mins_hr_bin, na.rm = T),
            mean.shallow.20m = mean(mins_p_hour_20m, na.rm = T),
            sd.shallow.20m = sd(mins_p_hour_20m, na.rm = T),
            prop.shallow.20m = mean(mins_p_hour_20m/mins_hr_bin, na.rm = T),
            minutes = sum(mins_hr_bin), sum(mins_p_hour_12m),
  )

ggplot() +
  geom_col(data = season.astro30,
           aes(x = season, y = mean.shallow.20m, colour = astro, fill = astro), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  ggtitle("Mean hourly minutes 20 m or shallower", sub = "Hour bins were designated as crepuscular if > 01 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/astro30.season.min.p.hr.20m", ".png"), height = 3, width = 3)

season.astro01 <- sum.depth.bins.hrs.astro %>%
  mutate(astro = astro.01min,
         astro.cutoff = "astro01") %>% 
  group_by(astro.cutoff, astro, season) %>% 
  summarise(mean.shallow.12m = mean(mins_p_hour_12m, na.rm = T),
            sd.shallow.12m = sd(mins_p_hour_12m, na.rm = T),
            prop.shallow.12m = mean(mins_p_hour_12m/mins_hr_bin, na.rm = T),
            mean.shallow.20m = mean(mins_p_hour_20m, na.rm = T),
            sd.shallow.20m = sd(mins_p_hour_20m, na.rm = T),
            prop.shallow.20m = mean(mins_p_hour_20m/mins_hr_bin, na.rm = T),
            minutes = sum(mins_hr_bin), sum(mins_p_hour_12m),
  )
ggplot() +
  geom_col(data = season.astro01,
           aes(x = season, y = mean.shallow.20m, colour = astro, fill = astro), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  ggtitle("Mean hourly minutes 20 m or shallower", sub = "Hour bins were designated as crepuscular if > 01 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/astro01.season.min.p.hr.20m", ".png"), height = 3, width = 3)

season.astro <- bind_rows(season.astro30, season.astro01)
write.csv(season.astro, paste0("summary tables/sum.mins.", "astroseason.astro.loc", ".csv"), row.names = F)

################################################################################
# And by night and astro
################################################################################
night.astro30 <- sum.depth.bins.hrs.astro %>% 
  mutate(astro = astro.30min,
         astro.cutoff = "astro30") %>% 
  group_by(astro.cutoff, astro, night) %>% 
  summarise(mean.shallow.12m = mean(mins_p_hour_12m, na.rm = T),
            sd.shallow.12m = sd(mins_p_hour_12m, na.rm = T),
            prop.shallow.12m = mean(mins_p_hour_12m/mins_hr_bin, na.rm = T),
            mean.shallow.20m = mean(mins_p_hour_20m, na.rm = T),
            sd.shallow.20m = sd(mins_p_hour_20m, na.rm = T),
            prop.shallow.20m = mean(mins_p_hour_20m/mins_hr_bin, na.rm = T),
            minutes = sum(mins_hr_bin), sum(mins_p_hour_12m),
  )

ggplot() +
  geom_col(data = night.astro30,
           aes(x = night, y = mean.shallow.20m, colour = astro, fill = astro), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  ggtitle("Mean hourly minutes 20 m or shallower", sub = "Hour bins were designated as crepuscular if > 01 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/astro30.night.min.p.hr.20m", ".png"), height = 3, width = 3)

night.astro01 <- sum.depth.bins.hrs.astro %>%
  mutate(astro = astro.01min,
         astro.cutoff = "astro01") %>% 
  group_by(astro.cutoff, astro, night) %>% 
  summarise(mean.shallow.12m = mean(mins_p_hour_12m, na.rm = T),
            sd.shallow.12m = sd(mins_p_hour_12m, na.rm = T),
            prop.shallow.12m = mean(mins_p_hour_12m/mins_hr_bin, na.rm = T),
            mean.shallow.20m = mean(mins_p_hour_20m, na.rm = T),
            sd.shallow.20m = sd(mins_p_hour_20m, na.rm = T),
            prop.shallow.20m = mean(mins_p_hour_20m/mins_hr_bin, na.rm = T),
            minutes = sum(mins_hr_bin), sum(mins_p_hour_12m),
  )
ggplot() +
  geom_col(data = night.astro01,
           aes(x = night, y = mean.shallow.20m, colour = astro, fill = astro), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  ggtitle("Mean hourly minutes 20 m or shallower", sub = "Hour bins were designated as crepuscular if > 01 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/astro01.night.min.p.hr.20m", ".png"), height = 3, width = 3)
night.astro <- bind_rows(night.astro30, night.astro01)
write.csv(night.astro, paste0("summary tables/sum.mins.", "astronight.astro.loc", ".csv"), row.names = F)

################################################################################



################################################################################
# look at just time per month/season
sum.depth.bins.hrs.astro %>% group_by(season) %>% 
  summarise(sum(mins_hr_bin))
sum.depth.bins.hrs.astro %>% group_by(month_abb) %>% 
  summarise(sum(mins_hr_bin))

sum.depth.bins.hrs.astro %>% group_by(loc) %>% 
  summarise(sum(mins_hr_bin))

sum.depth.bins.hrs.astro %>% group_by(night) %>% 
  summarise(sum(mins_hr_bin))
sum.depth.bins.hrs.astro %>% group_by(astro.30min) %>% 
  summarise(sum(mins_hr_bin))
sum.depth.bins.hrs.astro %>% group_by(astro.01min) %>% 
  summarise(sum(mins_hr_bin))
sum.depth.bins.hrs.astro %>% group_by(crep30) %>% 
  summarise(sum(mins_hr_bin))
sum.depth.bins.hrs.astro %>% group_by(crep01) %>% 
  summarise(sum(mins_hr_bin))

sum.depth.bins.hrs.astro %>% group_by(season, night) %>% 
  summarise(sum(mins_hr_bin))
sum.depth.bins.hrs.astro %>% group_by(month_abb, night) %>% 
  summarise(sum(mins_hr_bin))
sum.depth.bins.hrs.astro %>% group_by(season, loc) %>% 
  summarise(sum(mins_hr_bin))
sum.depth.bins.hrs.astro %>% group_by(month_abb, loc) %>% 
  summarise(sum(mins_hr_bin))
################################################################################
depth.hrs <- readRDS("data/processing/before nov 13/depth.hrs.rds") 
depth.hrs <- readRDS("data/processing/dep.data.rds") 
dep.data.astro <- readRDS(file.path(paste0("data/processing/dep.data.astro", ".rds")))
load(file.path(paste0("data/processing/dep.data.astro", ".rdata")))
depids <- unique(depth.hrs$depid)
unique(depth.hrs$depid)

# scales::show_col(v)

scale_col_hrs <- function(...){
  ggplot2:::manual_scale(
    'colour', 
    values = setNames(
      as.vector(c(
        viridis::viridis(12), 
        rev(viridis::viridis(12, option = "A")))),
      as.vector(0:23)), 
    ...
  )
}
depth.hrs <- depth.astro %>% mutate(date = factor(date(dttz))) %>% left_join(sum.depid)
# plot depth v time for each depid
for(i in depids){
  d = depth.hrs[which(depth.hrs$depid == i),]
  loc = unique(depth.hrs[which(depth.hrs$depid == i),]$loc)
  
  ggplot(data = d) +
    geom_path(aes(x = dttz, y = -p, group = date, colour = hour))  + # , show.legend = F
    # scale_colour_manual(values = rep(v, n = length(unique(d$hour)))) +
    scale_col_hrs() +
    annotate("text", x = d$dttz[nrow(d)/2], y = -(max(d$p)), label = paste("~", round(difftime(max(d$dttz), min(d$dttz),  units = c("hours")), 1), "hours")) +
    theme(panel.background = element_rect(fill = "grey80")) +
    ggtitle(paste("Start time", i, as.character(min(d$dttz)), sep = ": "),
            paste("End time", i, as.character(max(d$dttz)), sep = ": "))
  ggsave(filename = paste0("plots/depth_profiles/depth_profile_", i, "_", loc,"_by_hour.png"), width = 14, height = 7)
}

depth.hrs.sum5 <- depth.hrs %>% group_by(depid, hr_bin, depth_bin5) %>% 
  summarise()

# add error bars
# join e and w jdf
# join the swiftsure + tags to swiftsure or split them?
#   plot tags alongside their lat/lon - get timestamp/hour bin for splitting
# plot depth dist facet-stacked for groups
# 
# tag on time for areas
# 
# min mean and max of indiv dep time by region + error/var (+ count)
# 
# 
# - colinearity and concurvity of static covs
# 
# detection funcs!!

#################################################################################
# holding
################################################################################
# 3b. Summarise time in each continuous depth_bin sequence in each hr_bin in each deployment 
################################################################################
################################################################################
# First to join to big dataset: (keep depth bin columns separate for each of 12m and 20m)
################################################################################
# so can join summary back to big dataset and not have NAs for hr bins with no deep water time
depth.hr.seq.12m <- dep.data.depth.hr.bins %>% ungroup() %>% # 16465, 
  group_by(depid, area, region, hr_bin, hour, depth_bin12, seqid_12m) %>%
  summarise(
    start_seq = min(dttz),
    end_seq = max(dttz),
    mins_in_seq = as.numeric(round(difftime(end_seq, start_seq, units = "mins"), 1))) %>%
  dplyr::select(-c(start_seq, end_seq)) %>% 
  ungroup()

depth.hr.seq.20m <- dep.data.depth.hr.bins %>% ungroup() %>% # 12246
  group_by(depid, area, region, hr_bin, hour, depth_bin20, seqid_20m) %>%
  summarise(
    start_seq = min(dttz),
    end_seq = max(dttz),
    mins_in_seq = as.numeric(round(difftime(end_seq, start_seq, units = "mins"), 1))) %>%
  dplyr::select(-c(start_seq, end_seq)) %>% 
  ungroup()

sum(is.na(depth.hr.seq.12m)) # 0
sum(is.na(depth.hr.seq.20m)) # 0

################################################################################
# 3c. Roll up total time shallow/deep for each hr_bin in each deployment for 12 m and 20 m  
#     and join to big dataset
################################################################################
sum.depth.hr.seq.12m <- depth.hr.seq.12m %>% # 1820
  group_by(depid, area, region, hr_bin, hour, depth_bin12) %>%
  summarise(mins_in_depth12_in_hr_bin = sum(mins_in_seq)) %>%
  ungroup()
sum.depth.hr.seq.20m <- depth.hr.seq.20m %>% # 1762
  group_by(depid, area, region, hr_bin, hour, depth_bin20) %>%
  summarise(mins_in_depth20_in_hr_bin = sum(mins_in_seq)) %>%
  ungroup()

dep.data.depth.hr.bins.prop <- dep.data.depth.hr.bins %>% 
  left_join(sum.depth.hr.seq.12m) %>% 
  left_join(sum.depth.hr.seq.20m) %>% 
  full_join(sum.hr.bins) %>%
  mutate(prop_in_depth12_in_hr_bin = round(mins_in_depth12_in_hr_bin/mins_hr_bin, 3)*100,
         prop_in_depth20_in_hr_bin = round(mins_in_depth20_in_hr_bin/mins_hr_bin, 3)*100) %>% 
  left_join(sum.depid)
saveRDS(dep.data.depth.hr.bins.prop, file.path(dir, "data/processing", paste0("dep.data.depth.hr.bins.prop", ".rds")))
# dep.data.depth.hr.bins.prop <- readRDS(file.path(dir, "data/processing", paste0("dep.data.depth.hr.bins.prop", ".rds")))
################################################################################
sum(is.na(depth.hr.seq.12m)) # 0
sum(is.na(depth.hr.seq.20m)) # 0

temp <- dep.data.depth.hr.bins %>% 
  full_join(sum.hr.bins) %>%
  group_by(hr_bin, depth_bin12, seqid_12m) %>%
  mutate(
    start_seq12 = min(dttz),
    end_seq12 = max(dttz),
    mins_in_seq12 = as.numeric(round(difftime(end_seq12, start_seq12, units = "mins"), 1))) %>% 
  group_by(hr_bin, depth_bin12) %>%
  mutate(mins_in_depth12_in_hr_bin = sum(mins_in_seq12),
         prop_in_depth12_in_hr_bin = round(mins_in_depth12_in_hr_bin/mins_hr_bin, 3)*100) %>% 
  ungroup() %>% 
  
  group_by(hr_bin, depth_bin20, seqid_20m) %>%
  mutate(
    start_seq20 = min(dttz),
    end_seq20 = max(dttz),
    mins_in_seq20 = as.numeric(round(difftime(end_seq20, start_seq20, units = "mins"), 1))) %>% 
  group_by(hr_bin, depth_bin20) %>%
  mutate(mins_in_depth20_in_hr_bin = sum(mins_in_seq20),
         prop_in_depth20_in_hr_bin = round(mins_in_depth20_in_hr_bin/mins_hr_bin, 3)*100) %>% 
  ungroup()


################################################################################
# 3c. Roll up total time shallow/deep for each hr_bin in each deployment for 12 m and 20 m  
#     and join to big dataset
################################################################################
sum.depth.hr.seq.12m <- depth.hr.seq.12m %>% # 1820
  mutate(depth_bin = depth_bin12) %>% 
  group_by(depid, area, region, hr_bin, hour, depth_bin) %>%
  summarise(mins_in_depth12_in_hr_bin = sum(mins_in_seq)) %>%
  full_join(sum.hr.bins) %>%
  mutate(prop_in_depth12_in_hr_bin = round(mins_in_depth12_in_hr_bin/mins_hr_bin, 3)*100) #%>% 
sum.depth.hr.seq.20m <- depth.hr.seq.20m %>% # 1762
  mutate(depth_bin = depth_bin20) %>% 
  group_by(depid, area, region, hr_bin, hour, depth_bin) %>%
  summarise(mins_in_depth20_in_hr_bin = sum(mins_in_seq)) %>%
  full_join(sum.hr.bins) %>%
  mutate(prop_in_depth20_in_hr_bin = round(mins_in_depth20_in_hr_bin/mins_hr_bin, 3)*100) #%>% 

dep.data.depth.hr.bins.prop2 <- dep.data.depth.hr.bins %>% 
  left_join(sum.depth.hr.bins)  # left_join(sum.depid)


################################################################################
################################################################################
# 3d. Then roll up for a summary

sum.depth.hr.seq.12m <- sum.depth.hr.seq.12m %>% mutate(depth_bin = depth_bin12)
sum.depth.hr.seq.20m <- sum.depth.hr.seq.20m %>% mutate(depth_bin = depth_bin20)

# sum.depth.hr.seq.12m <- depth.hr.seq.12m %>% # 1820
#   group_by(depid, area, region, hr_bin, hour, depth_bin) %>%
#   summarise(mins_in_depth12_in_hr_bin = sum(mins_in_seq)) %>%
#   ungroup()
# sum.depth.hr.seq.20m <- depth.hr.seq.20m %>% # 1762
#   group_by(depid, area, region, hr_bin, hour, depth_bin) %>%
#   summarise(mins_in_depth20_in_hr_bin = sum(mins_in_seq)) %>%
#   ungroup()

sum.depth.hr.bins <- full_join(sum.depth.hr.seq.12m, sum.depth.hr.seq.20m) %>%
  # dplyr::filter(depth_bin == "shallow") %>%
  # full_join(sum.hr.bins) %>%
  # mutate(prop_in_depth12_in_hr_bin = round(mins_in_depth12_in_hr_bin/mins_hr_bin, 3)*100,
  #        prop_in_depth20_in_hr_bin = round(mins_in_depth20_in_hr_bin/mins_hr_bin, 3)*100) %>%
  left_join(sum.depid) #%>% 
# dplyr::select(-depth_bin) # 922
sum.depth.hr.bins <- sum.depth.hr.bins[ c(
  # "depid", "area", "region", "season", "year", "month", "month_abb", 
  #                                         "start_dep","end_dep", "hours_depid", "mins_depid",
  "hr_bin", #"hour", "start_hr_bin", "end_hr_bin", "mins_hr_bin",   
  "depth_bin",
  "mins_in_depth12_in_hr_bin", "mins_in_depth20_in_hr_bin",
  "prop_in_depth12_in_hr_bin", "prop_in_depth20_in_hr_bin")]

sum.depth.hr.bins.shallow2 <- sum.depth.hr.bins %>% 
  filter(depth_bin == "shallow") 
# If only keep depth_bin == "shallow
sum(is.na(sum.depth.hr.bins)) # 4: all in one hr bin (mn190827-1_2019-08-27 18:00:00) only had 10 min in depid mn190827-1, and was always deep, so was cut off
colSums(is.na(sum.depth.hr.bins))
# depid                      area                    region                    season                      year                     month 
# 0                         0                         0                         0                         0                         0 
# month_abb                 start_dep                   end_dep               hours_depid                mins_depid                    hr_bin 
# 0                         0                         0                         0                         0                         0 
# hour              start_hr_bin                end_hr_bin               mins_hr_bin mins_in_depth12_in_hr_bin mins_in_depth20_in_hr_bin 
# 0                         0                         0                         0                         1                         1 
# prop.depth.bin12          prop.depth.bin20 
# 1                         1 
# Look at location of this deployment
temp <- dep.data.depth.hr.bins[which(dep.data.depth.hr.bins$depid=="mn190827-1"),]
temp.sf <- locDataset[which(locDataset$depid=="mn190827-1"),] %>% 
  st_as_sf(coords = c("Long", "Lat"), crs = 4326) %>% 
  st_transform(crs = 3005)
ggplot() +
  geom_sf(data = coast.lr.crop) +
  geom_sf(data = temp.sf, aes(colour = as.character(hour(dttz))))
ggsave(filename = file.path(dir, paste0("plots/mn2019_08_27-1/locdata_mn2019_08_27-1.png")), width = 14, height = 7)
# Look at depth/time for this deployment
ggplot(data = temp) +
  geom_path(aes(x = dttz, y = -p, group = date(dttz), colour = as.character(hour)))  + # , show.legend = F
  annotate("text", x = temp$dttz[nrow(temp)/2], y = -(max(temp$p)), 
           label = paste("~", round(difftime(max(temp$dttz), min(temp$dttz),  units = c("hours")), 1), "hours")) +
  theme(panel.background = element_rect(fill = "grey80"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank()) +
  ggtitle(paste(unique(temp$season), unique(temp$year)), paste("Tag:", unique(temp$depid))) +
  labs(x=NULL, y = "Depth (m)")
ggsave(filename = file.path(dir, paste0("plots/mn2019_08_27-1/depth_profile_mn2019_08_27-1_by_hour.png")), width = 14, height = 7)

# replace NAs for shallow depth with zeros in sum.depth.hr.bins before joining
sum.depth.hr.bins$mins_in_depth12_in_hr_bin <- sum.depth.hr.bins[which(sum.depth.hr.bins$depid == "mn2019_08_27-1" & 
                                                                         is.na(sum.depth.hr.bins$mins_in_depth12_in_hr_bin)),]$mins_in_depth12_in_hr_bin <- 0
sum.depth.hr.bins$mins_in_depth20_in_hr_bin <- sum.depth.hr.bins[which(sum.depth.hr.bins$depid == "mn2019_08_27-1" & 
                                                                         is.na(sum.depth.hr.bins$mins_in_depth20_in_hr_bin)),]$mins_in_depth20_in_hr_bin <- 0
sum.depth.hr.bins$prop.depth.bin12 <- sum.depth.hr.bins[which(sum.depth.hr.bins$depid == "mn2019_08_27-1" & 
                                                                is.na(sum.depth.hr.bins$prop.depth.bin12)),]$prop.depth.bin12 <- 0
sum.depth.hr.bins$prop.depth.bin20 <- sum.depth.hr.bins[which(sum.depth.hr.bins$depid == "mn2019_08_27-1" & 
                                                                is.na(sum.depth.hr.bins$prop.depth.bin20)),]$prop.depth.bin20 <- 0
sum(is.na(sum.depth.hr.bins)) # 0
saveRDS(dep.data.depth.hr.bins.prop, file.path(dir, "data/processing", paste0("dep.data.depth.hr.bins.prop", ".rds")))
# dep.data.depth.hr.bins.prop <- readRDS(file.path(dir, "data/processing", paste0("dep.data.depth.hr.bins.prop", ".rds")))

# If keep both of depth_bin == "shallow" and "deep"
ind <- sum.depth.hr.bins2[which(is.na(sum.depth.hr.bins2$mins_in_depth20_in_hr_bin)),]$hr_bin
temp <- sum.depth.hr.bins2[which(sum.depth.hr.bins2$hr_bin %in% c(ind)),]

saveRDS(sum.depth.hr.bins, file.path(dir, "data/processing", paste0("sum.depth.hr.bins", ".rds")))
sum.depth.hr.bins <- readRDS(file.path(dir, "data/processing", paste0("sum.depth.hr.bins", ".rds"))) # 922 of just shallow

# join to big dataset
dep.data.depth.hr.bins.prop <- dep.data.depth.hr.bins %>% left_join(sum.depth.hr.bins)
sum(is.na(dep.data.depth.hr.bins.prop)) # 6088291 same as dep.data

saveRDS(dep.data.depth.hr.bins.prop, file.path(dir, "data/processing", paste0("dep.data.depth.hr.bins.prop", ".rds")))
# dep.data.depth.hr.bins.prop <- readRDS(file.path(dir, "data/processing", paste0("dep.data.depth.hr.bins.prop", ".rds")))

################################################################################
# 3d. Roll up total time within the shallow depth (and deeper than it) for each deployment
################################################################################

################################################################################
################################################################################
# SAVING DEVELOPMENT CODE ;)
################################################################################
################################################################################

ss %>% 
  mutate(loc.depid.ordered = paste(Crep, month_abb, depid.short, sep="_"))%>% 
  group_by(depid.short, Crep, month_abb) %>%
  ggplot(aes(x = fct_reorder(loc.depid.ordered, prop_in_depth20_in_hr_bin, median), y = prop_in_depth20_in_hr_bin, fill = split.lon))+
  geom_boxplot() +
  facet_grid(Crep~month_abb, scales='free_x' ) +
  theme(axis.text = element_text(angle = 45, hjust = 1)) +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") 



depid.sum %>% 
  group_by(Month, Crep) %>%
  summarise("TagsGrp" = sum(n_distinct(depid)), "HrsGrp" = n_distinct(hr_bin)) %>% 
  flextable::flextable() %>%   
  merge_v(j = "Month") 

depid.sum %>% 
  group_by(Month, Night) %>%
  summarise("TagsGrp" = sum(n_distinct(depid)), "HrsGrp" = n_distinct(hr_bin)) %>% 
  flextable::flextable() %>%   
  merge_v(j = "Month") 

depid.sum %>% group_by(Month, Crep) %>%
  mutate("Tags" = n_distinct(depid), "Hrs" = n_distinct(hr_bin)) %>% 
  group_by(Month, Night) %>%
  mutate("TagsGrp" = n_distinct(depid), "HrsGrp" = n_distinct(hr_bin)) %>% 
  distinct(Month, Crep, Tags, Hrs, Night, TagsGrp, HrsGrp) %>%
  arrange(Month, Crep) %>% 
  flextable::flextable() %>% 
  merge_v(j = "Month") %>%
  merge_v(j = "Crep") %>%
  merge_v(j = "Tags") %>%
  merge_v(j = "Hrs") %>%
  merge_v(j = "Night") %>%
  merge_v(j = "TagsGrp") %>%
  merge_v(j = "HrsGrp") %>%
  theme_vanilla() %>%
  bold( bold = TRUE,part="header")  %>%
  flextable::width(j = NULL, width = 1, unit = "in")  %>%
  autofit()

depid.sum %>% 
  group_by(Region, Night) %>%
  mutate("TagsNt" = n_distinct(depid), "HrsNt" = n_distinct(hr_bin)) %>% 
  arrange(Region) %>% 
  group_by(Region, Crep, Night) %>%
  mutate("Tags" = n_distinct(depid), "Hrs" = n_distinct(hr_bin)) %>% 
  distinct(Region, Crep, Tags, Hrs, Night, TagsNt, HrsNt) %>% 
  arrange(Region, Crep) %>%
  flextable::flextable() %>%   
  merge_v(j = "Region") %>%
  merge_v(j = "Night") %>%
  merge_v(j = "TagsNt") %>%
  merge_v(j = "HrsNt") %>%
  theme_vanilla() %>%
  bold( bold = TRUE,part="header")  %>%
  flextable::width(j = NULL, width = 1, unit = "in")  %>%
  autofit()


knitr::asis_output("<br><br>")  # Adds vertical space in HTML

# crep x reg/reggrp
depid.sum %>% group_by(Crep, Region) %>%
  mutate("Tags" = n_distinct(depid), "Hrs" = n_distinct(hr_bin)) %>% 
  group_by(Crep, RegGrp) %>%
  mutate("TagsGrp" = n_distinct(depid), "HrsGrp" = n_distinct(hr_bin)) %>% 
  distinct(Crep, Region, Tags, Hrs, RegGrp, TagsGrp, HrsGrp) %>%
  arrange(Crep, Region) %>% 
  flextable::flextable() %>% 
  merge_v(j = "Crep") %>%
  merge_v(j = "Region") %>%
  merge_v(j = "Tags") %>%
  merge_v(j = "Hrs") %>%
  merge_v(j = "RegGrp") %>%
  merge_v(j = "TagsGrp") %>%
  merge_v(j = "HrsGrp") %>%
  theme_vanilla() %>%
  bold( bold = TRUE,part="header")  %>%
  flextable::width(j = NULL, width = 1, unit = "in")  %>%
  autofit()

############################################
cat('\\begin{center}')     
cat('\\begin{tabular}{ c c }')   
# cat('\\footnotesize')    
print(knitr::kable(sum.months, format = 'latex'))    
cat('&')     
# cat('\\footnotesize')   
print(knitr::kable(sum.regions, format = 'latex'))  
cat('\\end{tabular}') 
cat('\\end{center}')
#######################################


```{r singlefactor}
depid.sum <- ss.big %>% 
  filter(area == "salishsea") %>% 
  dplyr::select(month_abb, depid, crep30, night, split.lon, Reg3, Reg2) %>% 
  distinct() %>% 
  mutate(Depid = depid, Region = split.lon, Reg3 = Reg3, Reg2 = Reg2, 
         Month = month_abb, Crep = crep30, Night = night)
tt1 <- ttheme_minimal(
  core=list(bg_params = list(fill = c("white", "grey"), col=NA),
            fg_params=list(fontface=3)))

sum.months <- depid.sum %>% group_by(Month) %>%
  summarise("Tags" = sum(n_distinct(depid))) %>% 
  tableGrob(theme=tt1)
# flextable::flextable()  %>%
# flextable::theme_vanilla() %>%
# flextable::bold(bold = TRUE,part="header")  %>%
# bold(j = "Month") %>%
# autofit()

sum.regions <- depid.sum %>% group_by(Region) %>%
  summarise("Tags" = sum(n_distinct(depid))) %>% 
  tableGrob(theme=tt1)

gtable_combine(sum.months, sum.regions) %>% grid.arrange()

knitr::asis_output("<br><br>")  # Adds vertical space in HTML

sum.Reg3 <- depid.sum %>% group_by(Reg3) %>%
  summarise("Tags" = sum(n_distinct(depid))) %>% 
  tableGrob(theme=tt1)
sum.Reg2 <- depid.sum %>% group_by(Reg2) %>%
  summarise("Tags" = sum(n_distinct(depid))) %>% 
  tableGrob(theme=tt1)
gtable_combine(sum.Reg3, sum.Reg2) %>% grid.arrange()

knitr::asis_output("<br><br>")  # Adds vertical space in HTML

sum.crep <- depid.sum %>% group_by(Crep) %>%
  summarise("Tags" = sum(n_distinct(depid))) %>% 
  tableGrob(theme=tt1)
sum.night <- depid.sum %>% group_by(Night) %>%
  summarise("Tags" = sum(n_distinct(depid))) %>% 
  tableGrob(theme=tt1)
gtable_combine(sum.crep, sum.night) %>% grid.arrange()

```

```{r multifactor-tables}

sum.reg.mon <- depid.sum %>% group_by(Region, Month) %>%
  summarise("Tags" = sum(n_distinct(depid))) %>% 
  tableGrob(theme=tt1)
sum.reg3.mon <- depid.sum %>% group_by(Reg3, Month) %>%
  summarise("Tags" = sum(n_distinct(depid))) %>% 
  tableGrob(theme=tt1)
sum.reg2.mon <- depid.sum %>% group_by(Reg2, Month) %>%
  summarise("Tags" = sum(n_distinct(depid))) %>% 
  tableGrob(theme=tt1)
gtable_combine(sum.reg.mon, sum.reg3.mon, sum.reg2.mon) %>% grid.arrange()
knitr::asis_output("<br><br>")  # Adds vertical space in HTML

sum.reg.crep <- depid.sum %>% group_by(Region, Crep) %>%
  summarise("Tags" = sum(n_distinct(depid))) %>% 
  tableGrob(theme=tt1)
sum.reg3.crep <- depid.sum %>% group_by(Reg3, Crep) %>%
  summarise("Tags" = sum(n_distinct(depid))) %>% 
  tableGrob(theme=tt1)
sum.reg2.crep <- depid.sum %>% group_by(Reg2, Crep) %>%
  summarise("Tags" = sum(n_distinct(depid))) %>% 
  tableGrob(theme=tt1)
gtable_combine(sum.reg.crep, sum.reg3.crep, sum.reg2.crep) %>% grid.arrange()
knitr::asis_output("<br><br>")  # Adds vertical space in HTML

sum.reg.nt <- depid.sum %>% group_by(Region, Night) %>%
  summarise("Tags" = sum(n_distinct(depid))) %>% 
  tableGrob(theme=tt1)
sum.reg3.nt <- depid.sum %>% group_by(Reg3, Night) %>%
  summarise("Tags" = sum(n_distinct(depid))) %>% 
  tableGrob(theme=tt1)
sum.reg2.nt <- depid.sum %>% group_by(Reg2, Night) %>%
  summarise("Tags" = sum(n_distinct(depid))) %>% 
  tableGrob(theme=tt1)
gtable_combine(sum.reg.nt, sum.reg3.nt, sum.reg2.nt) %>% grid.arrange()
knitr::asis_output("<br><br>")  # Adds vertical space in HTML

sum.mon.crep <- depid.sum %>% group_by(Month, Crep) %>%
  summarise("Tags" = sum(n_distinct(depid))) %>% 
  tableGrob(theme=tt1)
sum.mon.nt <- depid.sum %>% group_by(Month, Night) %>%
  summarise("Tags" = sum(n_distinct(depid))) %>% 
  tableGrob(theme=tt1)
gtable_combine(sum.mon.crep, sum.mon.nt) %>% grid.arrange()
knitr::asis_output("<br><br>")  # Adds vertical space in HTML

```
# add following to end of rmd

# split.lon `length(unique(depid))` `length(unique(hr_bin))`
# <fct>                       <int>                    <int>
# 1 west                            1                       47
# 2 sw                             13                      270
# 3 wc_jdf                         18                      511
# 4 e_jdf                           8                       69
ss %>% group_by(loc.new) %>% summarise(length(unique(depid)), length(unique(hr_bin)))
# loc.new `length(unique(depid))` `length(unique(hr_bin))`
# <chr>                     <int>                    <int>
#   1 jdf                          25                      580
# 2 sw                           13                      270
# 3 west                          1                       47

ss %>% group_by(crep30) %>% summarise(length(unique(depid)), length(unique(hr_bin)))

# split.lon night `length(unique(depid))` `length(unique(hr_bin))`
# <fct>     <chr>                   <int>                    <int>
# 1 west      day                         1                       33
# 2 west      night                       1                       14
# 3 sw        day                        13                      213
# 4 sw        night                       6                       57
# 5 wjdf      day                        18                      350
# 6 wjdf      night                      10                      161
# 7 ejdf      day                         8                       65
# 8 ejdf      night                       1                        4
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

