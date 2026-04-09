
rm(list = ls(all = T))
dir <- "C:/users/keppele/documents/cemore/analysis/ship_strike"

source(file.path(dir, "R/1_load_data.R"))

load(file=file.path(dir, "data/processing/depth.time.data.Rdata"))

################################################################################
################################################################################
# Plot mean hourly minutes per day and night for each depid - no cresp
################################################################################
################################################################################
# Will have to get day/night for each hour in the same way as astro was assigned before (ie. >30 min )
sum.night <- sum.depth.bins.hrs.astro %>% 
  dplyr::filter(depth_bin == "shallow") %>% 
  group_by(depid, night, season, month, mins_depid) %>%
  summarise(depid.mins.in.night = round(sum(mins_hr_bin), 0), # minutes in astro bin for each depid
            mean.hrly.mins.12m.night = mean(mins_p_hour_12m, na.rm = T), # mean minutes per hour in 12 m for each astro in each depid
            mean.hrly.mins.20m.night = mean(mins_p_hour_20m, na.rm = T), # mean minutes per hour in 20 m for each astro in each depid
            sd.hrly.mins.12m.night = sd(mins_p_hour_12m, na.rm = T),
            sd.hrly.mins.20m.night = sd(mins_p_hour_20m, na.rm = T),
            se.hrly.mins.12m.night = std.err(mins_p_hour_12m, na.rm = T),
            se.hrly.mins.20m.night = std.err(mins_p_hour_20m, na.rm = T),
            mean.prop.hrly.12m.night = mean(prop.depth.bin12), # mean proportion
            mean.prop.hrly.20m.night = mean(prop.depth.bin20)) %>% 
  mutate(across(where(is.numeric), round, 0))

sum.night2 <- sum.depth.bins.hrs %>% 
  # dplyr::filter(depth_bin == "shallow") %>% 
  group_by(depid, night, 
           # season, month, mins_depid
           ) %>%
  summarise(depid.mins.in.night = round(sum(mins_hr_bin), 0), # minutes in astro bin for each depid
            mean.hrly.mins.12m.night = mean(mins_p_hour_12m, na.rm = T), # mean minutes per hour in 12 m for each astro in each depid
            mean.hrly.mins.20m.night = mean(mins_p_hour_20m, na.rm = T), # mean minutes per hour in 20 m for each astro in each depid
            sd.hrly.mins.12m.night = sd(mins_p_hour_12m, na.rm = T),
            sd.hrly.mins.20m.night = sd(mins_p_hour_20m, na.rm = T),
            se.hrly.mins.12m.night = std.err(mins_p_hour_12m, na.rm = T),
            se.hrly.mins.20m.night = std.err(mins_p_hour_20m, na.rm = T),
            mean.prop.hrly.12m.night = mean(prop.depth.bin12), # mean proportion
            mean.prop.hrly.20m.night = mean(prop.depth.bin20)) %>% 
  mutate(across(where(is.numeric), round, 0))
saveRDS(sum.night, file.path(dir, "data/processing", paste0("sum.night", ".rds")))
sum.night <- readRDS(file.path(dir, "data/processing", paste0("sum.night", ".rds")))
saveRDS(sum.night, file.path(dir, "data/processing", paste0("sum.night", ".rds")))
sum.night <- readRDS(file.path(dir, "data/processing", paste0("sum.night", ".rds")))
# 12m
################################################################################
# mean hourly minutes above 12 m per hour in each of day/night per depid + sd
ggplot(data = mean.min.depth.p.hr.p.astro.p.depid,
       aes(x = depid, y = mean.hrly.mins.12m.astro.30min, colour = astro, fill = astro)) +
  geom_col(position = "dodge") +
  geom_errorbar(aes(ymin = mean.hrly.mins.12m.astro.30min - sd.hrly.mins.12m.astro.30min,
                    ymax = mean.hrly.mins.12m.astro.30min + sd.hrly.mins.12m.astro.30min,
                    group = astro), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  # facet_wrap(.~month, nrow = 1) +
  ggtitle("Mean +/- sd hourly minutes 12 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/astro.30.min.sd.p.hr.12m", ".png"), height = 5, width = 10)

# mean hourly minutes above 12 m per hour in each astro bin per depid + se
ggplot(data = mean.min.depth.p.hr.p.astro.p.depid,
       aes(x = depid, y = mean.hrly.mins.12m.astro.30min, colour = astro, fill = astro)) +
  geom_col(position = "dodge") +
  geom_errorbar(aes(ymin = mean.hrly.mins.12m.astro.30min - se.hrly.mins.12m.astro.30min,
                    ymax = mean.hrly.mins.12m.astro.30min + se.hrly.mins.12m.astro.30min,
                    group = astro), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  # facet_wrap(.~month, ncol = 1) +
  ggtitle("Mean +/- se hourly minutes 12 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/astro.30.min.se.p.hr.12m", ".png"), height = 7.5, width = 7.5)

# mean proportion of time above 12 m per hour in each astro bin per depid
ggplot() +
  geom_col(data = mean.min.depth.p.hr.p.astro.p.depid,
           aes(x = depid, y = mean.prop.hrly.12m.astro.30min, colour = astro, fill = astro), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  # facet_wrap(.~month, ncol = 1) +
  # geom_text(aes(x =1, y=1,label = mean.min.depth.p.hr.p.astro.p.depid$mins_depid)) +
  ggtitle("Mean hourly proportion 12 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/astro.30.prop.p.hr.12m", ".png"), height = 7.5, width = 7.5)

# 20 m
################################################################################
# mean hourly minutes above 20 m per hour in each astro bin per depid +sd
ggplot(data = mean.min.depth.p.hr.p.astro.p.depid,
       aes(x = depid, y = mean.hrly.mins.20m.astro.30min, colour = astro, fill = astro)) +
  geom_col(position = "dodge") +
  geom_errorbar(aes(ymin = mean.hrly.mins.20m.astro.30min - sd.hrly.mins.20m.astro.30min,
                    ymax = mean.hrly.mins.20m.astro.30min + sd.hrly.mins.20m.astro.30min,
                    group = astro), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  # facet_wrap(.~month, ncol = 1) +
  ggtitle("Mean +/- sd hourly minutes 20 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/astro.30.min.sd.p.hr.20m", ".png"), height = 7.5, width = 7.5)

# mean hourly minutes above 20 m per hour in each astro bin per depid + sw
ggplot(data = mean.min.depth.p.hr.p.astro.p.depid,
       aes(x = depid, y = mean.hrly.mins.20m.astro.30min, colour = astro, fill = astro)) +
  geom_col(position = "dodge") +
  geom_errorbar(aes(ymin = mean.hrly.mins.20m.astro.30min - se.hrly.mins.20m.astro.30min,
                    ymax = mean.hrly.mins.20m.astro.30min + se.hrly.mins.20m.astro.30min,
                    group = astro), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  # facet_wrap(.~month, ncol = 1) +
  ggtitle("Mean +/- se hourly minutes 20 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/astro.30.min.se.p.hr.20m", ".png"), height = 7.5, width = 7.5)

# mean proportion of time above 20 m per hour in each astro bin per depid
ggplot() +
  geom_col(data = mean.min.depth.p.hr.p.astro.p.depid,
           aes(x = depid, y = mean.prop.hrly.20m.astro.30min, colour = astro, fill = astro), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  # facet_wrap(.~month, ncol = 1) +
  # geom_text(aes(x =1, y=1,label = mean.min.depth.p.hr.p.astro.p.depid$mins_depid)) +
  ggtitle("Mean hourly proportion 20 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/astro.30.prop.p.hr.20m", ".png"), height = 7.5, width = 7.5)

################################################################################
################################################################################
# eg. crep assigned in > 1 min of the hour was in crep
################################################################################
################################################################################

# 12 m
################################################################################
# mean hourly minutes above 12 m per hour in each astro bin per depid + sd
ggplot(data = mean.min.depth.p.hr.p.astro.p.depid,
       aes(x = depid, y = mean.hrly.mins.12m.astro.1min, colour = astro, fill = astro)) +
  geom_col(position = "dodge") +
  geom_errorbar(aes(ymin = mean.hrly.mins.12m.astro.1min - sd.hrly.mins.12m.astro.1min,
                    ymax = mean.hrly.mins.12m.astro.1min + sd.hrly.mins.12m.astro.1min,
                    group = astro), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  # facet_wrap(.~month, ncol = 1) +
  ggtitle("Mean +/- sd hourly minutes 12 m or shallower", sub = "Hour bins were designated as crepuscular if > 1 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/astro.1.min.sd.p.hr.12m", ".png"), height = 7.5, width = 7.5)

# mean hourly minutes above 12 m per hour in each astro bin per depid + se
ggplot(data = mean.min.depth.p.hr.p.astro.p.depid,
       aes(x = depid, y = mean.hrly.mins.12m.astro.1min, colour = astro, fill = astro)) +
  geom_col(position = "dodge") +
  geom_errorbar(aes(ymin = mean.hrly.mins.12m.astro.1min - se.hrly.mins.12m.astro.1min,
                    ymax = mean.hrly.mins.12m.astro.1min + se.hrly.mins.12m.astro.1min,
                    group = astro), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  # facet_wrap(.~month, ncol = 1) +
  ggtitle("Mean +/- se hourly minutes 12 m or shallower", sub = "Hour bins were designated as crepuscular if > 1 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/astro.1.min.se.p.hr.12m", ".png"), height = 7.5, width = 7.5)

# mean proportion of time above 12 m per hour in each astro bin per depid
ggplot() +
  geom_col(data = mean.min.depth.p.hr.p.astro.p.depid,
           aes(x = depid, y = mean.prop.hrly.12m.astro.1min, colour = astro, fill = astro), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  # facet_wrap(.~month, ncol = 1) +
  # geom_text(aes(x =1, y=1,label = mean.min.depth.p.hr.p.astro.p.depid$mins_depid)) +
  ggtitle("Mean hourly proportion 12 m or shallower", sub = "Hour bins were designated as crepuscular if > 1 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/astro.1.prop.p.hr.12m", ".png"), height = 7.5, width = 7.5)

# 20 m
################################################################################
# mean hourly minutes above 20 m per hour in each astro bin per depid +sd
ggplot(data = mean.min.depth.p.hr.p.astro.p.depid,
       aes(x = depid, y = mean.hrly.mins.20m.astro.1min, colour = astro, fill = astro)) +
  geom_col(position = "dodge") +
  geom_errorbar(aes(ymin = mean.hrly.mins.20m.astro.1min - sd.hrly.mins.20m.astro.1min,
                    ymax = mean.hrly.mins.20m.astro.1min + sd.hrly.mins.20m.astro.1min,
                    group = astro), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  # facet_wrap(.~month, ncol = 1) +
  ggtitle("Mean +/- sd hourly minutes 20 m or shallower", sub = "Hour bins were designated as crepuscular if > 1 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/astro.1.min.sd.p.hr.20m", ".png"), height = 7.5, width = 7.5)

# mean hourly minutes above 20 m per hour in each astro bin per depid + sw
ggplot(data = mean.min.depth.p.hr.p.astro.p.depid,
       aes(x = depid, y = mean.hrly.mins.20m.astro.1min, colour = astro, fill = astro)) +
  geom_col(position = "dodge") +
  geom_errorbar(aes(ymin = mean.hrly.mins.20m.astro.1min - se.hrly.mins.20m.astro.1min,
                    ymax = mean.hrly.mins.20m.astro.1min + se.hrly.mins.20m.astro.1min,
                    group = astro), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  # facet_wrap(.~month, ncol = 1) +
  ggtitle("Mean +/- se hourly minutes 20 m or shallower", sub = "Hour bins were designated as crepuscular if > 1 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/astro.1.min.se.p.hr.20m", ".png"), height = 7.5, width = 7.5)

# mean proportion of time above 20 m per hour in each astro bin per depid
ggplot() +
  geom_col(data = mean.min.depth.p.hr.p.astro.p.depid,
           aes(x = depid, y = mean.prop.hrly.20m.astro.1min, colour = astro, fill = astro), position = "dodge") +
  theme(axis.text.x = element_text(angle = 45)) +
  # facet_wrap(.~month, ncol = 1) +
  # geom_text(aes(x =1, y=1,label = mean.min.depth.p.hr.p.astro.p.depid$mins_depid)) +
  ggtitle("Mean hourly proportion 20 m or shallower", sub = "Hour bins were designated as crepuscular if > 1 minutes were within crepuscular time")
ggsave(paste0("plots/mins_depth_bins/astro.1.prop.p.hr.20m", ".png"), height = 7.5, width = 7.5)

################################################################################
# NEXT:
# PLOT PROPORTION IN 12 M / 20 M WITHOUT crep AND WITH DAY/NIGHT
# PLOT BY REGION
# PLOT BY HOUR OF DAY

# # sum.mins.p.astro.p.depid <- readRDS(file.path(dir, "data/processing", paste0("sum.mins.p.astro.p.depid", ".rds")))

#   full_join(sum.depid %>% dplyr::filter(!depid == "Mn220722-TDR20")) 
# 
# %>% 
#   group_by(depid) %>%
#   mutate(prop.depid.astro.30min = round(depid.mins.in.astro.30min/unique(mins_depid)*100, 1),
#          prop.depid.astro.15min = round(depid.mins.in.astro.15min/unique(mins_depid)*100, 1),
#          prop.depid.astro.05min = round(depid.mins.in.astro.05min/unique(mins_depid)*100, 1),
#          prop.depid.astro.01min = round(depid.mins.in.astro.01min/unique(mins_depid)*100, 1))
# 
# sum.mins.p.astro.total <- sum.mins.p.astro.p.depid %>% group_by(astro) %>% # 4
#   summarise(mins.in.astro.30min = sum(depid.mins.in.astro.30min, na.rm = T),
#             mins.in.astro.15min = sum(depid.mins.in.astro.15min, na.rm = T),
#             mins.in.astro.05min = sum(depid.mins.in.astro.05min, na.rm = T),
#             mins.in.astro.01min = sum(depid.mins.in.astro.01min, na.rm = T),
#             
#             prop.total.astro.30min = round(mins.in.astro.30min/sum(sum.depid$mins_depid)*100, 1),
#             prop.total.astro.15min = round(mins.in.astro.15min/sum(sum.depid$mins_depid)*100, 1),
#             prop.total.astro.05min = round(mins.in.astro.05min/sum(sum.depid$mins_depid)*100, 1),
#             prop.total.astro.01min = round(mins.in.astro.01min/sum(sum.depid$mins_depid)*100, 1))

# write.csv(sum.mins.p.astro.p.depid, paste0("summary tables/sum.mins.p.astro.p.depid", ".csv"), row.names = F)
# write.csv(sum.mins.p.astro.total, paste0("summary tables/sum.mins.p.astro.total", ".csv"), row.names = F)
saveRDS(sum.mins.p.astro.p.depid, file.path(dir, "data/processing", paste0("sum.mins.p.astro.p.depid", ".rds")))
# # sum.mins.p.astro.p.depid <- readRDS(file.path(dir, "data/processing", paste0("sum.mins.p.astro.p.depid", ".rds")))
saveRDS(sum.mins.p.astro.total, file.path(dir, "data/processing", paste0("sum.mins.p.astro.total", ".rds")))
# # sum.mins.p.astro.total <- readRDS(file.path(dir, "data/processing", paste0("sum.mins.p.astro.total", ".rds")))
