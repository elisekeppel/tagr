

# hr.depth.mins.crep <- readRDS(file.path(dir, "data/processing/before nov 13/", paste0("hr.depth.mins.crep", ".rds")))
# 
# save(dep.data,
#      sum.depid,
#      dep.crep,
#      dep.data.long,
#      gg.opts,
#      hr.bins,
#      hr.bin.depth.seq,
#      hr.bin.depth,
#      mn.hr.min.p.crep.depid,
#      hr.bin.depth.long,
#      
#      file = file.path(dir, "data/processing/dep.data.crep.Rdata"))
################################################################################
# --- just in salish sea and for crep.30min
################################################################################
# 
# sum.data.long.ss30 <- sum.data.long %>% 
#   filter(crep.cutoff == "crep.30min", area == "salishsea") # 887
# unique(sum.data.long.ss30$hr_bin) %>% length() # 887
# 
# # Average amount of time (minutes) in each depth bin in each crep category per depid
# mn.mph.p.crep.p.dep.ss30 <- sum.data.long.ss30 %>%  # 86 x 19
#   group_by(season, year,months.grp, area, night, region.grp, region, depth_bin, crep.cutoff, depid, mins_depid, crep) %>%
#   summarise(depid.mins.crep = sum(mins_hr_bin, na.rm = T), # minutes in crep bin for each depid
#             n.hr.bins=n(),
#             mean.hrly.mins.12 = mean(mins_in_depth12_in_hr_bin, na.rm = T),
#             sd.hrly.mins.12= sd(mins_in_depth12_in_hr_bin, na.rm = T),
#             se.hrly.mins.12 = std.err(mins_in_depth12_in_hr_bin, na.rm = T),
#             mean.prop.hrly.12 = mean(prop_in_depth12_in_hr_bin, na.rm = T), # mean proportion
#             sd.prop.hrly.12 = sd(prop_in_depth12_in_hr_bin, na.rm = T),
#             
#             mean.hrly.mins.20 = mean(mins_in_depth20_in_hr_bin, na.rm = T),
#             sd.hrly.mins.20= sd(mins_in_depth20_in_hr_bin, na.rm = T),
#             se.hrly.mins.20 = std.err(mins_in_depth20_in_hr_bin, na.rm = T),
#             mean.prop.hrly.20 = mean(prop_in_depth20_in_hr_bin, na.rm = T), # mean proportion
#             sd.prop.hrly.20 = sd(prop_in_depth20_in_hr_bin, na.rm = T)
#   ) %>%  # mean proportion
#   mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
# sum(is.na(mn.mph.p.crep.p.dep.ss30)) # 66
# colSums(is.na(mn.mph.p.crep.p.dep.ss30)) # all sd and se columns are NA for crep periods that only contain one hr_bin
# 
# saveRDS(mn.mph.p.crep.p.dep.ss30, file.path(dir, "data/processing", paste0("mn.mph.p.crep.p.dep.ss30", ".rds")))
# mn.mph.p.crep.p.dep.ss30 <- readRDS(file.path(dir, "data/processing", paste0("mn.mph.p.crep.p.dep.ss30", ".rds")))
# #-------------------------------------------
# mn.mph.p.night.p.dep.ss30 <- sum.data.long.ss30 %>%  # 86 x 19
#   group_by(season, year,months.grp, area, night, region.grp, region, depth_bin, depid, mins_depid) %>%
#   summarise(depid.mins.crep = sum(mins_hr_bin, na.rm = T), # minutes in crep bin for each depid
#             n.hr.bins=n(),
#             mean.hrly.mins.12 = mean(mins_in_depth12_in_hr_bin, na.rm = T),
#             sd.hrly.mins.12= sd(mins_in_depth12_in_hr_bin, na.rm = T),
#             se.hrly.mins.12 = std.err(mins_in_depth12_in_hr_bin, na.rm = T),
#             mean.prop.hrly.12 = mean(prop_in_depth12_in_hr_bin, na.rm = T), # mean proportion
#             sd.prop.hrly.12 = sd(prop_in_depth12_in_hr_bin, na.rm = T),
#             
#             mean.hrly.mins.20 = mean(mins_in_depth20_in_hr_bin, na.rm = T),
#             sd.hrly.mins.20= sd(mins_in_depth20_in_hr_bin, na.rm = T),
#             se.hrly.mins.20 = std.err(mins_in_depth20_in_hr_bin, na.rm = T),
#             mean.prop.hrly.20 = mean(prop_in_depth20_in_hr_bin, na.rm = T), # mean proportion
#             sd.prop.hrly.20 = sd(prop_in_depth20_in_hr_bin, na.rm = T)
#   ) %>%  # mean proportion
#   mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
# sum(is.na(mn.mph.p.night.p.dep.ss30)) # 6
# colSums(is.na(mn.mph.p.night.p.dep.ss30)) # all sd and se columns are NA for crep periods that only contain one hr_bin
# 
# saveRDS(mn.mph.p.night.p.dep.ss30, file.path(dir, "data/processing", paste0("mn.mph.p.night.p.dep.ss30", ".rds")))
# 
# 
# ################################################################################
# ################################################################################
# # 4c. Rolled up amount of time (minutes) in each depth bin in each crep category
# # --- just in salish sea and for crep.30min
# ################################################################################
# ################################################################################
# # All depids combined
# mn.mph.p.crep.ss30.all <- mn.mph.p.crep.p.dep.ss30 %>% 
#   # filter(!depid == "Mn221017-TDR21") %>% # 92 depid x crep periods
#   group_by(area, depth_bin, crep.cutoff, crep) %>%
#   summarise(
#     n.depids=n(),
#     n.hr.bins=sum(n.hr.bins),
#     mn.mn.hrly.mins.12 = mean(mean.hrly.mins.12, na.rm = T), 
#     sd.mn.hrly.mins.12 = sd(mean.hrly.mins.12, na.rm = T),
#     se.mn.hrly.mins.12 = std.err(mean.hrly.mins.12, na.rm = T),
#     mn.mn.prop.hrly.12 = mean(mean.prop.hrly.12), # mean proportion
#     sd.mn.prop.hrly.12 = sd(mean.prop.hrly.12),
#     
#     mn.mn.hrly.mins.20 = mean(mean.hrly.mins.20, na.rm = T), 
#     sd.mn.hrly.mins.20 = sd(mean.hrly.mins.20, na.rm = T),
#     se.mn.hrly.mins.20 = std.err(mean.hrly.mins.20, na.rm = T),
#     mn.mn.prop.hrly.20 = mean(mean.prop.hrly.20), # mean proportion
#     sd.mn.prop.hrly.20 = sd(mean.prop.hrly.20)
#   ) %>%  # mean proportion
#   mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
# sum(is.na(mn.mph.p.crep.ss30.all)) # 0
# saveRDS(mn.mph.p.crep.ss30.all, file.path(dir, "data/processing", paste0("mn.mph.p.crep.ss30.all", ".rds")))
# mn.mph.p.crep.ss30.all %>% write.csv("summary tables/mn.mph.p.crep.ss30.all.csv")
# 
# 
# # All depids combined
# mn.mph.p.night.ss30.all <- mn.mph.p.night.p.dep.ss30 %>% 
#   # filter(!depid == "Mn221017-TDR21") %>% # 92 depid x crep periods
#   group_by(night) %>%
#   summarise(
#     n.depids=n(),
#     n.hr.bins=sum(n.hr.bins),
#     mn.mn.hrly.mins.12 = mean(mean.hrly.mins.12, na.rm = T), 
#     sd.mn.hrly.mins.12 = sd(mean.hrly.mins.12, na.rm = T),
#     se.mn.hrly.mins.12 = std.err(mean.hrly.mins.12, na.rm = T),
#     mn.mn.prop.hrly.12 = mean(mean.prop.hrly.12), # mean proportion
#     sd.mn.prop.hrly.12 = sd(mean.prop.hrly.12),
#     
#     mn.mn.hrly.mins.20 = mean(mean.hrly.mins.20, na.rm = T), 
#     sd.mn.hrly.mins.20 = sd(mean.hrly.mins.20, na.rm = T),
#     se.mn.hrly.mins.20 = std.err(mean.hrly.mins.20, na.rm = T),
#     mn.mn.prop.hrly.20 = mean(mean.prop.hrly.20), # mean proportion
#     sd.mn.prop.hrly.20 = sd(mean.prop.hrly.20)
#   ) %>%  # mean proportion
#   mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
# sum(is.na(mn.mph.p.night.ss30.all)) # 0
# saveRDS(mn.mph.p.night.ss30.all, file.path(dir, "data/processing", paste0("mn.mph.p.night.ss30.all", ".rds")))
# mn.mph.p.night.ss30.all %>% write.csv("summary tables/mn.mph.p.night.ss30.all.csv")
# 
# # By region
# mn.mph.p.crep.ss30.reg <- mn.mph.p.crep.p.dep.ss30 %>% 
#   group_by(area, region, depth_bin, crep.cutoff, crep) %>%
#   summarise(
#     n.depids=n(),
#     n.hr.bins=sum(n.hr.bins),
#     mn.mn.hrly.mins.12 = mean(mean.hrly.mins.12, na.rm = T), 
#     sd.mn.hrly.mins.12 = sd(mean.hrly.mins.12, na.rm = T),
#     se.mn.hrly.mins.12 = std.err(mean.hrly.mins.12, na.rm = T),
#     mn.mn.prop.hrly.12 = mean(mean.prop.hrly.12), # mean proportion
#     sd.mn.prop.hrly.12 = sd(mean.prop.hrly.12),
#     
#     mn.mn.hrly.mins.20 = mean(mean.hrly.mins.20, na.rm = T), 
#     sd.mn.hrly.mins.20 = sd(mean.hrly.mins.20, na.rm = T),
#     se.mn.hrly.mins.20 = std.err(mean.hrly.mins.20, na.rm = T),
#     mn.mn.prop.hrly.20 = mean(mean.prop.hrly.20), # mean proportion
#     sd.mn.prop.hrly.20 = sd(mean.prop.hrly.20)
#   ) %>%  # mean proportion
#   mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
# sum(is.na(mn.mph.p.crep.ss30.reg)) # 0
# saveRDS(mn.mph.p.crep.ss30.reg, file.path(dir, "data/processing", paste0("mn.mph.p.crep.ss30.reg", ".rds")))
# 
# 
# # By grouped region and grouped month
# mn.mph.p.crep.ss30.reg.gm <- mn.mph.p.crep.p.dep.ss30 %>% 
#   group_by(area, months.grp,  region.grp, depth_bin, crep.cutoff, crep) %>%
#   summarise(
#     n.depids=n(),
#     n.hr.bins=sum(n.hr.bins),
#     mn.mn.hrly.mins.12 = mean(mean.hrly.mins.12, na.rm = T), 
#     sd.mn.hrly.mins.12 = sd(mean.hrly.mins.12, na.rm = T),
#     se.mn.hrly.mins.12 = std.err(mean.hrly.mins.12, na.rm = T),
#     mn.mn.prop.hrly.12 = mean(mean.prop.hrly.12), # mean proportion
#     sd.mn.prop.hrly.12 = sd(mean.prop.hrly.12),
#     
#     mn.mn.hrly.mins.20 = mean(mean.hrly.mins.20, na.rm = T), 
#     sd.mn.hrly.mins.20 = sd(mean.hrly.mins.20, na.rm = T),
#     se.mn.hrly.mins.20 = std.err(mean.hrly.mins.20, na.rm = T),
#     mn.mn.prop.hrly.20 = mean(mean.prop.hrly.20), # mean proportion
#     sd.mn.prop.hrly.20 = sd(mean.prop.hrly.20)
#   ) %>%  # mean proportion
#   mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
# sum(is.na(mn.mph.p.crep.ss30.reg.gm)) # 42
# saveRDS(mn.mph.p.crep.ss30.reg.gm, file.path(dir, "data/processing", paste0("mn.mph.p.crep.ss30.reg.gm", ".rds")))
# mn.mph.p.crep.ss30.reg.gm %>% write.csv("summary tables/mn.mph.p.crep.reg.months.csv")
# 
# # By grouped region and grouped month - DAY NIGHT
# mn.mph.p.crep.ss30.reg.gm.nt <- mn.mph.p.crep.p.dep.ss30 %>% 
#   group_by(area, months.grp, night,  region.grp, depth_bin) %>%
#   summarise(
#     n.depids=n(),
#     n.hr.bins=sum(n.hr.bins),
#     mn.mn.hrly.mins.12 = mean(mean.hrly.mins.12, na.rm = T), 
#     sd.mn.hrly.mins.12 = sd(mean.hrly.mins.12, na.rm = T),
#     se.mn.hrly.mins.12 = std.err(mean.hrly.mins.12, na.rm = T),
#     mn.mn.prop.hrly.12 = mean(mean.prop.hrly.12), # mean proportion
#     sd.mn.prop.hrly.12 = sd(mean.prop.hrly.12),
#     
#     mn.mn.hrly.mins.20 = mean(mean.hrly.mins.20, na.rm = T), 
#     sd.mn.hrly.mins.20 = sd(mean.hrly.mins.20, na.rm = T),
#     se.mn.hrly.mins.20 = std.err(mean.hrly.mins.20, na.rm = T),
#     mn.mn.prop.hrly.20 = mean(mean.prop.hrly.20), # mean proportion
#     sd.mn.prop.hrly.20 = sd(mean.prop.hrly.20)
#   ) %>%  # mean proportion
#   mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
# sum(is.na(mn.mph.p.crep.ss30.reg.gm.nt)) # 0
# saveRDS(mn.mph.p.crep.ss30.reg.gm.nt, file.path(dir, "data/processing", paste0("mn.mph.p.crep.ss30.reg.gm.nt", ".rds")))
# mn.mph.p.crep.ss30.reg.gm.nt %>% write.csv("summary tables/mn.mph.p.night.reg.months.csv")
# 
# # Grouped region
# mn.mph.p.crep.ss30.grp.reg <- mn.mph.p.crep.p.dep.ss30 %>% 
#   group_by(area, region.grp, depth_bin, crep.cutoff, crep) %>%
#   summarise(
#     n.depids=n(),
#     n.hr.bins=sum(n.hr.bins),
#     mn.mn.hrly.mins.12 = mean(mean.hrly.mins.12, na.rm = T), 
#     sd.mn.hrly.mins.12 = sd(mean.hrly.mins.12, na.rm = T),
#     se.mn.hrly.mins.12 = std.err(mean.hrly.mins.12, na.rm = T),
#     mn.mn.prop.hrly.12 = mean(mean.prop.hrly.12), # mean proportion
#     sd.mn.prop.hrly.12 = sd(mean.prop.hrly.12),
#     
#     mn.mn.hrly.mins.20 = mean(mean.hrly.mins.20, na.rm = T), 
#     sd.mn.hrly.mins.20 = sd(mean.hrly.mins.20, na.rm = T),
#     se.mn.hrly.mins.20 = std.err(mean.hrly.mins.20, na.rm = T),
#     mn.mn.prop.hrly.20 = mean(mean.prop.hrly.20), # mean proportion
#     sd.mn.prop.hrly.20 = sd(mean.prop.hrly.20)
#   ) %>%  # mean proportion
#   mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup() # 8 x 17
# sum(is.na(mn.mph.p.crep.ss30.grp.reg)) # 0
# saveRDS(mn.mph.p.crep.ss30.grp.reg, file.path(dir, "data/processing", paste0("mn.mph.p.crep.ss30.grp.reg", ".rds")))
# ################################################################################
# 
# # Season
# mn.mph.p.crep.ss30.seas <- mn.mph.p.crep.p.dep.ss30 %>% 
#   group_by(season, area, depth_bin, crep.cutoff, crep) %>%
#   summarise(
#     n.depids=n(),
#     n.hr.bins=sum(n.hr.bins),
#     mn.mn.hrly.mins.12 = mean(mean.hrly.mins.12, na.rm = T), 
#     sd.mn.hrly.mins.12 = sd(mean.hrly.mins.12, na.rm = T),
#     se.mn.hrly.mins.12 = std.err(mean.hrly.mins.12, na.rm = T),
#     mn.mn.prop.hrly.12 = mean(mean.prop.hrly.12), # mean proportion
#     sd.mn.prop.hrly.12 = sd(mean.prop.hrly.12),
#     
#     mn.mn.hrly.mins.20 = mean(mean.hrly.mins.20, na.rm = T), 
#     sd.mn.hrly.mins.20 = sd(mean.hrly.mins.20, na.rm = T),
#     se.mn.hrly.mins.20 = std.err(mean.hrly.mins.20, na.rm = T),
#     mn.mn.prop.hrly.20 = mean(mean.prop.hrly.20), # mean proportion
#     sd.mn.prop.hrly.20 = sd(mean.prop.hrly.20)
#   ) %>%  # mean proportion
#   mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup() # 8 x 17
# sum(is.na(mn.mph.p.crep.ss30.seas)) # 0
# saveRDS(mn.mph.p.crep.ss30.seas, file.path(dir, "data/processing", paste0("mn.mph.p.crep.ss30.seas", ".rds")))
# ################################################################################
# 
# # Season vs. Region
# mn.mph.p.crep.ss30.seas.reg.reg <- mn.mph.p.crep.p.dep.ss30 %>% 
#   group_by(season, region, area, depth_bin, crep.cutoff, crep) %>%
#   summarise(
#     n.depids=n(),
#     n.hr.bins=sum(n.hr.bins),
#     mn.mn.hrly.mins.12 = mean(mean.hrly.mins.12, na.rm = T), 
#     sd.mn.hrly.mins.12 = sd(mean.hrly.mins.12, na.rm = T),
#     se.mn.hrly.mins.12 = std.err(mean.hrly.mins.12, na.rm = T),
#     mn.mn.prop.hrly.12 = mean(mean.prop.hrly.12), # mean proportion
#     sd.mn.prop.hrly.12 = sd(mean.prop.hrly.12),
#     
#     mn.mn.hrly.mins.20 = mean(mean.hrly.mins.20, na.rm = T), 
#     sd.mn.hrly.mins.20 = sd(mean.hrly.mins.20, na.rm = T),
#     se.mn.hrly.mins.20 = std.err(mean.hrly.mins.20, na.rm = T),
#     mn.mn.prop.hrly.20 = mean(mean.prop.hrly.20), # mean proportion
#     sd.mn.prop.hrly.20 = sd(mean.prop.hrly.20)
#   ) %>%  # mean proportion
#   mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup() # 8 x 17
# sum(is.na(mn.mph.p.crep.ss30.seas.reg)) # 0
# saveRDS(mn.mph.p.crep.ss30.seas.reg, file.path(dir, "data/processing", paste0("mn.mph.p.crep.ss30.seas.reg", ".rds")))
# ################################################################################
# 
# 
# 
# # ggplot(data = mn.mph.p.night.ss30.all,
# #        aes(x = night, y = mn.mn.prop.hrly.12, colour = night, fill = night)) +
# #   geom_col(position = "dodge") +
# #   geom_errorbar(aes(ymin = mn.mn.prop.hrly.12 - sd.mn.prop.hrly.12,
# #                     ymax = mn.mn.prop.hrly.12 + sd.mn.prop.hrly.12,
# #                     group = night), position = "dodge") +
# #   theme(axis.text.x = element_text(angle = 45)) +
# #   # facet_wrap(months.grp~region.grp, nrow = 1) +
# #   ggtitle("Mean +/- sd hourly minutes 12 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
# # ggsave(paste0("plots/prop_12m_crep/prop.12m.night.compare.regions.months", ".png"), height = 5, width = 10)
# 
# # Region and grouped month - DAY NIGHT
# unique(mn.mph.p.crep.ss30.reg.gm.nt$months.grp)
# unique(mn.mph.p.crep.ss30.reg.gm.nt$region.grp)
# 
# 
# sum.means <- rbind(
#   # mn.mph.p.crep.ss30.all %>% mutate(region.grp = "all", months.grp = "all"),
#   mn.mph.p.crep.ss30.reg.gm.nt) %>% 
#   mutate(region.grp = factor(region.grp, levels = 
#                                c("all", 
#                                  # "Swiftsure_plus", "JdF",
#                                  "Swiftsure", "Swiftsure and further", "JdF"
#                                )),
#          months.grp = factor(months.grp, levels = c("all", "JunJul", "Aug", "SepOct")))
# 
# ggplot(data = sum.means,
#        aes(x = night, y = mn.mn.prop.hrly.12, colour = night, fill = night)) +
#   geom_col(position = "dodge") +
#   geom_errorbar(aes(ymin = mn.mn.prop.hrly.12 - sd.mn.prop.hrly.12,
#                     ymax = mn.mn.prop.hrly.12 + sd.mn.prop.hrly.12,
#                     group = night), position = "dodge") +
#   theme(axis.text.x = element_text(angle = 45)) +
#   facet_wrap(months.grp~region.grp, nrow = 1) +
#   ggtitle("Mean +/- sd hourly minutes 12 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
# ggsave(paste0("plots/prop_12m_crep/prop.12m.night.compare.regions.months", ".png"), height = 5, width = 10)
# 
# pivot_longer(cols = c(crep.01min, crep.05min, crep.15min, crep.30min),
#              names_to = "crep.cutoff", values_to = "crep") 
# 
# mn.mph.p.night.p.dep.ss30.12 <- mn.mph.p.night.p.dep.ss30 %>% 
#   mutate(depth = "12 m") %>% 
#   dplyr::select(depid, night, depth, mean =  mean.prop.hrly.12, sd = sd.prop.hrly.12)
# mn.mph.p.night.p.dep.ss30.20 <- mn.mph.p.night.p.dep.ss30 %>% 
#   mutate(depth = "20 m") %>% 
#   dplyr::select(depid, night, depth, mean = mean.prop.hrly.20, sd = sd.prop.hrly.20)
# temp <- rbind(mn.mph.p.night.p.dep.ss30.12, mn.mph.p.night.p.dep.ss30.20)
# 
# ggplot() +
#   geom_boxplot(data = temp, aes(x = night,  y = mean))+
#   facet_wrap(.~depth)+
#   labs(y = "Mean proportion of time within depth", x = NULL)
# ggsave(paste0("plots/crep/overall.12m.20m", ".png"), height = 9, width = 12)
# 
# 
# toplot <- mn.mph.p.crep.p.dep.ss30 %>% 
#   mutate(region.grp = factor(
#     region.grp, 
#     levels = c("all", "Swiftsure", "Swiftsure and further", "JdF")),
#     months.grp = factor(months.grp, levels = c("all", "JunJul", "Aug", "SepOct"))) 
# 
# ggplot() +
#   geom_boxplot(data = toplot, aes(x = night,  y = mean.prop.hrly.12)) +
#   facet_wrap(months.grp~region.grp, nrow = 1) 
# ggsave(paste0("plots/crep/grouped.months.and.regions.12m", ".png"), height = 9, width = 12)
# 
# ggplot() +
#   geom_boxplot(data = toplot, aes(x = night,  y = mean.prop.hrly.20)) +
#   facet_wrap(months.grp~region.grp, nrow = 1) 
# ggsave(paste0("plots/crep/grouped.months.and.regions.20m", ".png"), height = 9, width = 12)
# 
# toplot %>% group_by(months.grp, region.grp) %>% 
#   summarise(length(unique(depid)), sum(n.hr.bins)) %>% 
#   write.csv("summary tables/night.day.grouped.months.and.regions.csv")
# # months.grp region.grp        `length(unique(depid))` `sum(n.hr.bins)`
# # <fct>          <fct>                                   <int>            <dbl>
# # 1 JunJul         Swiftsure                                   5              201
# # 2 JunJul         JdF                                         5               40
# # 3 Aug            Swiftsure                                   3               34
# # 4 Aug            Swiftsure and further                       1               52
# # 5 Aug            JdF                                         7              184
# # 6 SepOct         Swiftsure                                   3               18
# # 7 SepOct         Swiftsure and further                       1               88
# # 8 SepOct         JdF                                        11              270
# 
# ################################################################################
# 
# sum.means <- rbind(
#   mn.mph.p.crep.ss30.all %>% mutate(region = "all"),
#   mn.mph.p.crep.ss30.reg,
#   mn.mph.p.crep.ss30.grp.reg %>% rename(region = region.grp)) %>% 
#   mutate(region = factor(region, levels = 
#                            c("all", 
#                              "Swiftsure_plus", "JdF",
#                              "Swiftsure", "Swiftsure and further", "W-Central JdF", "E JdF"
#                            )))
# 
# ggplot(data = sum.means,
#        aes(x = crep, y = mn.mn.prop.hrly.12, colour = crep, fill = crep)) +
#   geom_col(position = "dodge") +
#   geom_errorbar(aes(ymin = mn.mn.prop.hrly.12 - sd.mn.prop.hrly.12,
#                     ymax = mn.mn.prop.hrly.12 + sd.mn.prop.hrly.12,
#                     group = crep), position = "dodge") +
#   theme(axis.text.x = element_text(angle = 45)) +
#   facet_wrap(.~region, nrow = 1) +
#   ggtitle("Mean +/- sd hourly minutes 12 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
# ggsave(paste0("plots/prop_12m_crep/prop.12m.crep.compare.regions", ".png"), height = 5, width = 10)
# 
# 
# seas.means <- rbind(
#   mn.mph.p.crep.ss30.all %>% mutate(season = "all"),
#   mn.mph.p.crep.ss30.seas
# )
# ggplot(data = seas.means,
#        aes(x = crep, y = mn.mn.prop.hrly.12, colour = crep, fill = crep)) +
#   geom_col(position = "dodge") +
#   geom_errorbar(aes(ymin = mn.mn.prop.hrly.12 - sd.mn.prop.hrly.12,
#                     ymax = mn.mn.prop.hrly.12 + sd.mn.prop.hrly.12,
#                     group = crep), position = "dodge") +
#   theme(axis.text.x = element_text(angle = 45)) +
#   facet_wrap(~season, nrow = 1) +
#   ggtitle("Mean +/- sd hourly minutes 12 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
# ggsave(paste0("plots/prop_12m_crep/prop.12m.crep.compare.regions", ".png"), height = 5, width = 10)
# 
# mn.mph.p.crep.ss30.seas.reg
# 
# 
# seas.reg.means <- rbind(
#   mn.mph.p.crep.ss30.all %>% mutate(season = "all", region = "all"),
#   mn.mph.p.crep.ss30.seas.reg
# ) %>% mutate(season = factor(season, levels = c("all", "Spring", "Summer", "Fall")))
# ggplot(data = seas.reg.means,
#        aes(x = crep, y = mn.mn.prop.hrly.12, colour = crep, fill = crep)) +
#   geom_col(position = "dodge") +
#   geom_errorbar(aes(ymin = mn.mn.prop.hrly.12 - sd.mn.prop.hrly.12,
#                     ymax = mn.mn.prop.hrly.12 + sd.mn.prop.hrly.12,
#                     group = crep), position = "dodge") +
#   theme(axis.text.x = element_text(angle = 45)) +
#   facet_wrap(season~region, nrow = 1) +
#   # facet_wrap(region~season, nrow = 1) +
#   ggtitle("Mean +/- sd hourly minutes 12 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
# ggsave(paste0("plots/prop_12m_crep/prop.12m.crep.compare.regions", ".png"), height = 5, width = 10)
# 
# # TO HERE
