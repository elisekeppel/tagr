
# ################################################################################
# ################################################################################
# 3b. Plot boxplots of time in astro bins by region
# ################################################################################
# ################################################################################
# 
# # filter for within cemore area
# ss <- dep.data.depth.hr.bins.prop.astro %>% 
#   filter(area == "salishsea") # 3064209 x 50
# unique(ss$area)
# unique(ss$depid) %>% length() # 36
# 
# # overall
# tx <- aggregate(cbind(depid, hr_bin)~crep30, ss, n_distinct)
# ss %>% 
#   ggplot() +
#   geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
#   geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
#   geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")
# ggsave(paste0("plots/astro/1. overall", ".png"), height = 9, width = 12)
# 
# ################################################################################
# # region
# sum.hr.bins %>% 
#   filter(area == "salishsea") %>% 
#   group_by(region) %>% summarise(n())
# # region                `n()`
# #   1 E JdF                    46
# # 2 Swiftsure               253
# # 3 Swiftsure and further   140
# # 4 W-Central JdF           448
# 
# tx <- aggregate(cbind(depid, hr_bin)~crep30+region, ss, n_distinct)
# 
# ss %>% 
#   ggplot() +
#   geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
#   geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
#   geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
#   facet_wrap(.~region)
# ggsave(paste0("plots/astro/2. by region", ".png"), height = 9, width = 12)
# 
# #-------------------------------------------------------------------------------
# 
# # sw <- ss %>% filter(region %like% c("Swiftsure"))
# # jdf <- ss %>% filter(region %like% c("JdF"))
# # 
# # jdf %>% 
# #   ggplot() +
# #   geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
# #   geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
# #   geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
# #   facet_wrap(.~region)
# # ggsave(paste0("plots/astro/3. jdf w e", ".png"), height = 9, width = 12)
# # 
# # sw %>% 
# #   ggplot() +
# #   geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
# #   geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
# #   geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
# #   facet_wrap(.~region)
# # ggsave(paste0("plots/astro/4. sw vs swf", ".png"), height = 9, width = 12)
# #-------------------------------------------------------------------------------
# # 
# # swtf <- ss %>% filter(region == c("Swiftsure and further"))
# # swt <- ss %>% filter(region == c("Swiftsure"))
# # jdfw <- ss %>% filter(region %like% c("W-Central JdF"))
# # jdfe <- ss %>% filter(region %like% c("E JdF"))
# # 
# # tx <- aggregate(cbind(depid, hr_bin)~crep30, ss, n_distinct)
# # # tx <- aggregate(hr_bin~crep30, ss, n_distinct)
# # ss %>% count(depid, hr_bin)
# # swtf %>% 
# #   ggplot() +
# #   geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
# #   # geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
# #   geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
# #   facet_wrap(.~depid)
# # ggsave(paste0("plots/astro/5. swtf depid", ".png"), height = 9, width = 12)
# # 
# # swt %>% 
# #   ggplot() +
# #   geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
# #   geom_text(data = tx, aes(x = crep30, y=0,label = hr_bin), colour = "red")+
# #   facet_wrap(.~depid)
# # ggsave(paste0("plots/astro/6. swt depid", ".png"), height = 9, width = 12)
# # 
# # jdfw %>% 
# #   ggplot() +
# #   geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
# #   facet_wrap(.~depid)
# # ggsave(paste0("plots/astro/7. jdfw depid", ".png"), height = 9, width = 12)
# # 
# # jdfe %>% 
# #   ggplot() +
# #   geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
# #   facet_wrap(.~depid)
# # ggsave(paste0("plots/astro/8. jdfe depid", ".png"), height = 9, width = 12)
# 
# ################################################################################
# # time
# tx <- aggregate(cbind(depid, hr_bin)~crep30+season+month, ss, n_distinct)
# tx
# ss %>% 
#   ggplot() +
#   geom_boxplot(aes(x = crep30,  y = mins_in_depth20_in_hr_bin)) +
#   geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
#   geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
#   facet_wrap(.~season)
# ggsave(paste0("plots/astro/4. by season", ".png"), height = 9, width = 12)
# 
# ss %>% 
#   ggplot() +
#   geom_boxplot(aes(x = crep30,  y = mins_in_depth20_in_hr_bin)) +
#   geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
#   geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
#   facet_wrap(.~month)
# ggsave(paste0("plots/astro/5. by month", ".png"), height = 9, width = 12)
# 
# ss %>% group_by(month) %>% summarise(n())
# # 
# # jun <- ss %>% filter(month == 6)
# # jul <- ss %>% filter(month == 7)
# # aug <- ss %>% filter(month == 8)
# # sep <- ss %>% filter(month == 9)
# # oct <- ss %>% filter(month == 10)
# # 
# # jun %>% 
# #   ggplot() +
# #   geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
# #   facet_wrap(.~depid)
# # ggsave(paste0("plots/astro/10. jun depid", ".png"), height = 9, width = 12)
# # 
# # jul %>% 
# #   ggplot() +
# #   geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
# #   facet_wrap(.~depid)
# # ggsave(paste0("plots/astro/11. jul depid", ".png"), height = 9, width = 12)
# # 
# # aug %>% 
# #   ggplot() +
# #   geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
# #   facet_wrap(.~depid)
# # ggsave(paste0("plots/astro/12. aug depid", ".png"), height = 9, width = 12)
# # 
# # sep %>% 
# #   ggplot() +
# #   geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
# #   facet_wrap(.~depid)
# # ggsave(paste0("plots/astro/13. sep depid", ".png"), height = 9, width = 12)
# # 
# # oct %>% ggplot() +
# #   geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
# #   facet_wrap(.~depid)
# # ggsave(paste0("plots/astro/14. oct depid", ".png"), height = 9, width = 12)
# 
# #-------------------------------------------------------------------------------
# ss <- ss %>% mutate(months.grouped = factor(case_when(
#   month %in% c(6,7) ~ "JunJul",
#   month == 8 ~ "Aug",
#   month %in% c(9,10) ~ "SepOct"), 
#   levels = c(
#     "JunJul", "Aug","SepOct"
#   )))
# 
# tx <- aggregate(cbind(depid, hr_bin)~crep30+months.grouped, ss, n_distinct)
# 
# ss %>% ggplot() +
#   geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
#   geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
#   geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
#   facet_wrap(.~months.grouped)
# ggsave(paste0("plots/astro/6. months.grouped", ".png"), height = 9, width = 12)
# #-------------------------------------------------------------------------------
# ss %<>% mutate(grouped.region = case_when(
#   region %like% "Swiftsure" ~ "Swiftsure_plus",
#   region %like% "JdF" ~ "JdF",
#   !region %like% "Swiftsure" & !region %like% "JdF" ~ region
# ), region2 = case_when(
#   region %like% "JdF" ~ "JdF",
#   !region %like% "JdF" ~ region
# ))
# tx <- aggregate(cbind(depid, hr_bin)~crep30+months.grouped+region, ss, n_distinct)
# tx <- aggregate(cbind(depid, hr_bin)~crep30+grouped.region+months.grouped, ss, n_distinct)
# 
# ss %>% 
#   ggplot() +
#   # geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
#   geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
#   geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
#   geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
#   facet_wrap(grouped.region~months.grouped, ncol = 2)
# # facet_wrap(months.grouped~region, ncol = 2)
# ggsave(paste0("plots/astro/7. months.grouped.by.region2", ".png"), height = 12, width = 9)
# ggsave(paste0("plots/astro/8. month.region", ".png"), height = 9, width = 12)
# ggsave(paste0("plots/astro/9. grouped.month.region.grouped", ".png"), height = 9, width = 12)
# 
# ss %>% 
#   mutate(region = case_when(
#     region %like% "JdF" ~ "JdF",
#     !region %like% "JdF" ~ region
#   )) %>%
#   group_by(month, region) %>% 
#   summarise(length(unique(depid)),
#             length(unique(hr_bin)))
# 
# # month region                `length(unique(depid))` `length(unique(hr_bin))`
# # <dbl> <chr>                                   <int>                    <int>
# #   1     6 Swiftsure                                   5                      201
# # 2     7 JdF                                         5                       40
# # 3     8 JdF                                         7                      184
# # 4     8 Swiftsure                                   3                       34
# # 5     8 Swiftsure and further                       1                       52
# # 6     9 JdF                                         8                      250
# # 7     9 Swiftsure                                   3                       18
# # 8     9 Swiftsure and further                       1                       88
# # 9    10 JdF                                         3                       20
# tx <- aggregate(cbind(hr_bin)~month+depid, ss, n_distinct)
# *** to here ***
# ss %>% 
#   ggplot() +
#   geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin, fill = region)) +
#   geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
#   geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+# facet_wrap(months.grouped~region, ncol = 2)
#   facet_wrap(month~depid, nrow = 1)
# ggsave(paste0("plots/astro/17. MONTH.REGION.DAY.NIGHT", ".png"), height = 9, width = 12)
# ss %>% 
#   ggplot() +
#   geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin, fill = region)) +
#   geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
#   geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+# facet_wrap(months.grouped~region, ncol = 2)
#   facet_wrap(month~depid, nrow = 1)
# ggsave(paste0("plots/astro/17. GRP.REGION.MONTH.DAY.NIGHT", ".png"), height = 9, width = 12)
# ss %>% 
#   ggplot() +
#   geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin, fill = region)) +
#   geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
#   geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+# facet_wrap(months.grouped~region, ncol = 2)
#   facet_wrap(month~depid, nrow = 1)
# ggsave(paste0("plots/astro/17. depid.GRP.REGION.MONTH.DAY.NIGHT", ".png"), height = 9, width = 12)
# # SLIGHT DROP jUNE TO JULY TO AUG IN DAYTIME SHALLOW PROP (EVERYWHERE)
# # INCREASE IN SEP, OCT
# # NIGHT : JUNE IT'S HIGHER, jULY UNKNOWN, aUG LOWER IN jDF AND SW, sWIFTSURE PLUS NIGHT IS HIGHER AGAIN
# # SO, TREND OVER MONTHS IN DAY : SLIGHT DECREASE IN DAY PROP FROM JUN/JUL TO AUG TO SEP/OCT EVERYWHERE
# # AND TREND OVER NIGHT :HIGH IN JUNE, LOW IN AUG (EXCEPT SWIFT AND FURTHER), HIGH IN SEP/OCT
# 
# # therefore, group jun/jul, group sep/oct, group e/w jdf, don't group swiftsure + 
# 
# # CHECK CUTTING OFF SWIFTSURE OR BEYONE SWIFTSURE
# # split between swiftsure and jdf
# temp <- ss %>% filter(depid == "Mn210607-TDR20")
# # min(temp$Long) # -124.8751
# max(temp$long) # -124.692 == Eastern Swiftsure boundary
# #cut off west of jdf
# temp2 <- ss %>% filter(depid == "Mn210608-TDR24")
# min(temp2$Long) # -125.3096 == Western Swiftsure boundary
# # max(temp2$long) # -124.9155
# 
# ss <- ss %>% mutate(split = case_when(
#   Long < -125.31 ~ "West",
#   Long < -124.69 ~ "Swiftsure",
#   Long > -124.695 ~ "JdF"
# ))
# unique(ss$split)
# 
# ss.sf <- ss %>% st_as_sf(coords = c("Long", "Lat"), crs = 4326) %>% 
#   st_transform(crs = 3005) %>% 
#   group_by(depid, area, region, split, year, month) %>%
#   dplyr::summarize(do_union=FALSE) %>%
#   sf::st_cast("LINESTRING")
# 
# ggplot() +
#   # geom_sf(data = ss.sf, aes (colour = factor(month))) + 
#   geom_sf(data = ss.sf, aes (colour = )) + 
#   coord.tag.ext +
#   facet_wrap(.~split, ncol = 1)
# # theme(legend.position = "bottom")
# ggsave(paste0("plots/astro/18. split regions by swiftsure", ".png"), height = 10, width = 5)
# 
# ss %>% 
#   ggplot() +
#   geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin, fill = split)) +
#   # facet_wrap(months.grouped~region, ncol = 2)
#   facet_wrap(month~depid, nrow = 1)
# ggsave(paste0("plots/astro/17. split.MONTH.REGION.DAY.NIGHT", ".png"), height = 9, width = 12)
# 
# # Summ:
# # june sw most tags a bit more time in shallow at night than in day
# # july jdf, no nights
# # aug jdf night a bit less time in shallow
# # aug sw same ?
# # aug west of swiftsure - much more time in shallow at night
# # sep/oct jdf more time in shallow at night than day
# # sep/oct sw reverse - more time in shallow during day
# # overall monthly trend of june more time at night in shallow, july? aug less time in shallow at night, sep/oct back to more except swiftsure
# 
# 
# 
# # HOW MUCH TIME IN EACH ASTRO BIN IS SPENT IN EACH DEPTH 
# # Already have the amount of time in shallow depth in each hr_bin - now have the astro's joined
# # in 4 ways (1, 5, 15 and 30 min cut-offs)
# # so roll up the already assigned times in each shallow_depth by hour, but group on each astro definition
# ################################################################################
# ################################################################################
# # 7a. Combine astro and depth x hr bin data
# ################################################################################
# ################################################################################
# 
# # sum.depth.hr.bins <- readRDS(file.path(dir, "data/processing", paste0("sum.depth.hr.bins", ".rds"))) # 922 of just shallow
# # sum.hr.bins.astro
# 
# sum.data <- sum.depth.hr.bins.shallow %>% full_join(sum.hr.bins.astro) %>% # 922
#   mutate(grouped.region = case_when(
#     # region %like% "Swiftsure" ~ "Swiftsure_plus",
#     region %like% "JdF" ~ "JdF",
#     !region %like% "JdF" ~ region
#   ),
#   months.grouped = case_when(
#     month %in% c(6,7) ~ "JunJul",
#     month == 8 ~ "Aug",
#     month %in% c(9,10) ~ "SepOct"
#   ))
# unique(sum.data$grouped.region)
# saveRDS(sum.data, file.path(dir, "data/processing", paste0("sum.data", ".rds")))
# sum.data <- readRDS(file.path(dir, "data/processing", paste0("sum.data", ".rds")))
# 
# sum.data.long <- sum.data %>%  # 3688
#   pivot_longer(cols = c(astro.01min, astro.05min, astro.15min, astro.30min),
#                names_to = "astro.cutoff", values_to = "astro") 
# sum(is.na(sum.data.long))
# colSums(is.na(sum.data.long))
# 
# saveRDS(sum.data.long, file.path(dir, "data/processing", paste0("sum.data.long", ".rds")))
# sum.data.long <- readRDS(file.path(dir, "data/processing", paste0("sum.data.long", ".rds")))
# 
# std.err <- function(x, na.rm = T) sd(x)/sqrt(length(x))
# 
# ################################################################################
# ################################################################################
# # 4b. Average amount of time (minutes) in each depth bin in each astro category per depid
# ################################################################################
# ################################################################################
# mn.mph.p.astro.p.dep <- sum.data.long %>%  # 375 x 16
#   group_by(season, area, grouped.region, months.grouped, region, depth_bin, astro.cutoff, depid, mins_depid, astro) %>%
#   summarise(depid.mins.astro = sum(mins_hr_bin, na.rm = T), # minutes in astro bin for each depid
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
# sum(is.na(mn.mph.p.astro.p.dep)) # 162
# colSums(is.na(mn.mph.p.astro.p.dep)) # all sd and se columns are NA for astro periods that only contain one hr_bin
# 
# saveRDS(mn.mph.p.astro.p.dep, file.path(dir, "data/processing", paste0("mn.mph.p.astro.p.dep", ".rds")))
# mn.mph.p.astro.p.dep <- readRDS(file.path(dir, "data/processing", paste0("mn.mph.p.astro.p.dep", ".rds")))
# 
# # hr.depth.mins.astro <- readRDS(file.path(dir, "data/processing/before nov 13/", paste0("hr.depth.mins.astro", ".rds")))
# # 
# # save(dep.data,
# #      sum.depid,
# #      dep.astro,
# #      dep.data.long,
# #      gg.opts,
# #      hr.bins,
# #      hr.bin.depth.seq,
# #      hr.bin.depth,
# #      mn.hr.min.p.astro.depid,
# #      hr.bin.depth.long,
# #      
# #      file = file.path(dir, "data/processing/dep.data.astro.Rdata"))
# ################################################################################
# # --- just in salish sea and for astro.30min
# ################################################################################
# 
# sum.data.long.ss30 <- sum.data.long %>% 
#   filter(astro.cutoff == "astro.30min", area == "salishsea") # 887
# unique(sum.data.long.ss30$hr_bin) %>% length() # 887
# 
# # Average amount of time (minutes) in each depth bin in each astro category per depid
# mn.mph.p.astro.p.dep.ss30 <- sum.data.long.ss30 %>%  # 86 x 19
#   group_by(season, year,months.grouped, area, night, grouped.region, region, depth_bin, astro.cutoff, depid, mins_depid, astro) %>%
#   summarise(depid.mins.astro = sum(mins_hr_bin, na.rm = T), # minutes in astro bin for each depid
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
# sum(is.na(mn.mph.p.astro.p.dep.ss30)) # 66
# colSums(is.na(mn.mph.p.astro.p.dep.ss30)) # all sd and se columns are NA for astro periods that only contain one hr_bin
# 
# saveRDS(mn.mph.p.astro.p.dep.ss30, file.path(dir, "data/processing", paste0("mn.mph.p.astro.p.dep.ss30", ".rds")))
# mn.mph.p.astro.p.dep.ss30 <- readRDS(file.path(dir, "data/processing", paste0("mn.mph.p.astro.p.dep.ss30", ".rds")))
# #-------------------------------------------
# mn.mph.p.night.p.dep.ss30 <- sum.data.long.ss30 %>%  # 86 x 19
#   group_by(season, year,months.grouped, area, night, grouped.region, region, depth_bin, depid, mins_depid) %>%
#   summarise(depid.mins.astro = sum(mins_hr_bin, na.rm = T), # minutes in astro bin for each depid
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
# colSums(is.na(mn.mph.p.night.p.dep.ss30)) # all sd and se columns are NA for astro periods that only contain one hr_bin
# 
# saveRDS(mn.mph.p.night.p.dep.ss30, file.path(dir, "data/processing", paste0("mn.mph.p.night.p.dep.ss30", ".rds")))
# 
# 
# ################################################################################
# ################################################################################
# # 4c. Rolled up amount of time (minutes) in each depth bin in each astro category
# # --- just in salish sea and for astro.30min
# ################################################################################
# ################################################################################
# # All depids combined
# mn.mph.p.astro.ss30.all <- mn.mph.p.astro.p.dep.ss30 %>% 
#   # filter(!depid == "Mn221017-TDR21") %>% # 92 depid x astro periods
#   group_by(area, depth_bin, astro.cutoff, astro) %>%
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
# sum(is.na(mn.mph.p.astro.ss30.all)) # 0
# saveRDS(mn.mph.p.astro.ss30.all, file.path(dir, "data/processing", paste0("mn.mph.p.astro.ss30.all", ".rds")))
# mn.mph.p.astro.ss30.all %>% write.csv("summary tables/mn.mph.p.astro.ss30.all.csv")
# 
# 
# # All depids combined
# mn.mph.p.night.ss30.all <- mn.mph.p.night.p.dep.ss30 %>% 
#   # filter(!depid == "Mn221017-TDR21") %>% # 92 depid x astro periods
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
# mn.mph.p.astro.ss30.reg <- mn.mph.p.astro.p.dep.ss30 %>% 
#   group_by(area, region, depth_bin, astro.cutoff, astro) %>%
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
# sum(is.na(mn.mph.p.astro.ss30.reg)) # 0
# saveRDS(mn.mph.p.astro.ss30.reg, file.path(dir, "data/processing", paste0("mn.mph.p.astro.ss30.reg", ".rds")))
# 
# 
# # By grouped region and grouped month
# mn.mph.p.astro.ss30.reg.gm <- mn.mph.p.astro.p.dep.ss30 %>% 
#   group_by(area, months.grouped,  grouped.region, depth_bin, astro.cutoff, astro) %>%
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
# sum(is.na(mn.mph.p.astro.ss30.reg.gm)) # 42
# saveRDS(mn.mph.p.astro.ss30.reg.gm, file.path(dir, "data/processing", paste0("mn.mph.p.astro.ss30.reg.gm", ".rds")))
# mn.mph.p.astro.ss30.reg.gm %>% write.csv("summary tables/mn.mph.p.astro.reg.months.csv")
# 
# # By grouped region and grouped month - DAY NIGHT
# mn.mph.p.astro.ss30.reg.gm.nt <- mn.mph.p.astro.p.dep.ss30 %>% 
#   group_by(area, months.grouped, night,  grouped.region, depth_bin) %>%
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
# sum(is.na(mn.mph.p.astro.ss30.reg.gm.nt)) # 0
# saveRDS(mn.mph.p.astro.ss30.reg.gm.nt, file.path(dir, "data/processing", paste0("mn.mph.p.astro.ss30.reg.gm.nt", ".rds")))
# mn.mph.p.astro.ss30.reg.gm.nt %>% write.csv("summary tables/mn.mph.p.night.reg.months.csv")
# 
# # Grouped region
# mn.mph.p.astro.ss30.grp.reg <- mn.mph.p.astro.p.dep.ss30 %>% 
#   group_by(area, grouped.region, depth_bin, astro.cutoff, astro) %>%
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
# sum(is.na(mn.mph.p.astro.ss30.grp.reg)) # 0
# saveRDS(mn.mph.p.astro.ss30.grp.reg, file.path(dir, "data/processing", paste0("mn.mph.p.astro.ss30.grp.reg", ".rds")))
# ################################################################################
# 
# # Season
# mn.mph.p.astro.ss30.seas <- mn.mph.p.astro.p.dep.ss30 %>% 
#   group_by(season, area, depth_bin, astro.cutoff, astro) %>%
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
# sum(is.na(mn.mph.p.astro.ss30.seas)) # 0
# saveRDS(mn.mph.p.astro.ss30.seas, file.path(dir, "data/processing", paste0("mn.mph.p.astro.ss30.seas", ".rds")))
# ################################################################################
# 
# # Season vs. Region
# mn.mph.p.astro.ss30.seas.reg.reg <- mn.mph.p.astro.p.dep.ss30 %>% 
#   group_by(season, region, area, depth_bin, astro.cutoff, astro) %>%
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
# sum(is.na(mn.mph.p.astro.ss30.seas.reg)) # 0
# saveRDS(mn.mph.p.astro.ss30.seas.reg, file.path(dir, "data/processing", paste0("mn.mph.p.astro.ss30.seas.reg", ".rds")))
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
# #   # facet_wrap(months.grouped~grouped.region, nrow = 1) +
# #   ggtitle("Mean +/- sd hourly minutes 12 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
# # ggsave(paste0("plots/prop_12m_astro/prop.12m.night.compare.regions.months", ".png"), height = 5, width = 10)
# 
# # Region and grouped month - DAY NIGHT
# unique(mn.mph.p.astro.ss30.reg.gm.nt$months.grouped)
# unique(mn.mph.p.astro.ss30.reg.gm.nt$grouped.region)
# 
# 
# sum.means <- rbind(
#   # mn.mph.p.astro.ss30.all %>% mutate(grouped.region = "all", months.grouped = "all"),
#   mn.mph.p.astro.ss30.reg.gm.nt) %>% 
#   mutate(grouped.region = factor(grouped.region, levels = 
#                                    c("all", 
#                                      # "Swiftsure_plus", "JdF",
#                                      "Swiftsure", "Swiftsure and further", "JdF"
#                                    )),
#          months.grouped = factor(months.grouped, levels = c("all", "JunJul", "Aug", "SepOct")))
# 
# ggplot(data = sum.means,
#        aes(x = night, y = mn.mn.prop.hrly.12, colour = night, fill = night)) +
#   geom_col(position = "dodge") +
#   geom_errorbar(aes(ymin = mn.mn.prop.hrly.12 - sd.mn.prop.hrly.12,
#                     ymax = mn.mn.prop.hrly.12 + sd.mn.prop.hrly.12,
#                     group = night), position = "dodge") +
#   theme(axis.text.x = element_text(angle = 45)) +
#   facet_wrap(months.grouped~grouped.region, nrow = 1) +
#   ggtitle("Mean +/- sd hourly minutes 12 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
# ggsave(paste0("plots/prop_12m_astro/prop.12m.night.compare.regions.months", ".png"), height = 5, width = 10)
# 
# pivot_longer(cols = c(astro.01min, astro.05min, astro.15min, astro.30min),
#              names_to = "astro.cutoff", values_to = "astro") 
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
# ggsave(paste0("plots/astro/overall.12m.20m", ".png"), height = 9, width = 12)
# 
# 
# toplot <- mn.mph.p.astro.p.dep.ss30 %>% 
#   mutate(grouped.region = factor(
#     grouped.region, 
#     levels = c("all", "Swiftsure", "Swiftsure and further", "JdF")),
#     months.grouped = factor(months.grouped, levels = c("all", "JunJul", "Aug", "SepOct"))) 
# 
# ggplot() +
#   geom_boxplot(data = toplot, aes(x = night,  y = mean.prop.hrly.12)) +
#   facet_wrap(months.grouped~grouped.region, nrow = 1) 
# ggsave(paste0("plots/astro/grouped.months.and.regions.12m", ".png"), height = 9, width = 12)
# 
# ggplot() +
#   geom_boxplot(data = toplot, aes(x = night,  y = mean.prop.hrly.20)) +
#   facet_wrap(months.grouped~grouped.region, nrow = 1) 
# ggsave(paste0("plots/astro/grouped.months.and.regions.20m", ".png"), height = 9, width = 12)
# 
# toplot %>% group_by(months.grouped, grouped.region) %>% 
#   summarise(length(unique(depid)), sum(n.hr.bins)) %>% 
#   write.csv("summary tables/night.day.grouped.months.and.regions.csv")
# # months.grouped grouped.region        `length(unique(depid))` `sum(n.hr.bins)`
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
#   mn.mph.p.astro.ss30.all %>% mutate(region = "all"),
#   mn.mph.p.astro.ss30.reg,
#   mn.mph.p.astro.ss30.grp.reg %>% rename(region = grouped.region)) %>% 
#   mutate(region = factor(region, levels = 
#                            c("all", 
#                              "Swiftsure_plus", "JdF",
#                              "Swiftsure", "Swiftsure and further", "W-Central JdF", "E JdF"
#                            )))
# 
# ggplot(data = sum.means,
#        aes(x = astro, y = mn.mn.prop.hrly.12, colour = astro, fill = astro)) +
#   geom_col(position = "dodge") +
#   geom_errorbar(aes(ymin = mn.mn.prop.hrly.12 - sd.mn.prop.hrly.12,
#                     ymax = mn.mn.prop.hrly.12 + sd.mn.prop.hrly.12,
#                     group = astro), position = "dodge") +
#   theme(axis.text.x = element_text(angle = 45)) +
#   facet_wrap(.~region, nrow = 1) +
#   ggtitle("Mean +/- sd hourly minutes 12 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
# ggsave(paste0("plots/prop_12m_astro/prop.12m.astro.compare.regions", ".png"), height = 5, width = 10)
# 
# 
# seas.means <- rbind(
#   mn.mph.p.astro.ss30.all %>% mutate(season = "all"),
#   mn.mph.p.astro.ss30.seas
# )
# ggplot(data = seas.means,
#        aes(x = astro, y = mn.mn.prop.hrly.12, colour = astro, fill = astro)) +
#   geom_col(position = "dodge") +
#   geom_errorbar(aes(ymin = mn.mn.prop.hrly.12 - sd.mn.prop.hrly.12,
#                     ymax = mn.mn.prop.hrly.12 + sd.mn.prop.hrly.12,
#                     group = astro), position = "dodge") +
#   theme(axis.text.x = element_text(angle = 45)) +
#   facet_wrap(~season, nrow = 1) +
#   ggtitle("Mean +/- sd hourly minutes 12 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
# ggsave(paste0("plots/prop_12m_astro/prop.12m.astro.compare.regions", ".png"), height = 5, width = 10)
# 
# mn.mph.p.astro.ss30.seas.reg
# 
# 
# seas.reg.means <- rbind(
#   mn.mph.p.astro.ss30.all %>% mutate(season = "all", region = "all"),
#   mn.mph.p.astro.ss30.seas.reg
# ) %>% mutate(season = factor(season, levels = c("all", "Spring", "Summer", "Fall")))
# ggplot(data = seas.reg.means,
#        aes(x = astro, y = mn.mn.prop.hrly.12, colour = astro, fill = astro)) +
#   geom_col(position = "dodge") +
#   geom_errorbar(aes(ymin = mn.mn.prop.hrly.12 - sd.mn.prop.hrly.12,
#                     ymax = mn.mn.prop.hrly.12 + sd.mn.prop.hrly.12,
#                     group = astro), position = "dodge") +
#   theme(axis.text.x = element_text(angle = 45)) +
#   facet_wrap(season~region, nrow = 1) +
#   # facet_wrap(region~season, nrow = 1) +
#   ggtitle("Mean +/- sd hourly minutes 12 m or shallower", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
# ggsave(paste0("plots/prop_12m_astro/prop.12m.astro.compare.regions", ".png"), height = 5, width = 10)
# 
# # HERE
# 
# # sum.depth.bins.hrs.astro <- readRDS(file.path(dir, "data/processing/before nov 13/", paste0("sum.depth.bins.hrs.astro", ".rds")))
# # sum.hr.depth.mins.astro
# astro30.total <- sum.depth.bins.hrs.astro %>% 
#   mutate(astro=astro.30min)  %>%
#   filter(!depid == "Mn221017-TDR21") %>% # 92 depid x astro periods
#   group_by(
#     # depth_bin, astro.cutoff,
#     astro
#     # , mins_depid
#     ) %>%
#   summarise(depid.mins.in.astro.30min = round(sum(mins_hr_bin), 0), # minutes in astro bin for each depid
#             mean.hrly.mins.12m.astro.30min = mean(mins_p_hour_12m, na.rm = T), # mean minutes per hour in 12 m for each astro in each depid
#             mean.hrly.mins.20m.astro.30min = mean(mins_p_hour_20m, na.rm = T), # mean minutes per hour in 20 m for each astro in each depid
#             sd.hrly.mins.12m.astro.30min = sd(mins_p_hour_12m, na.rm = T),
#             sd.hrly.mins.20m.astro.30min = sd(mins_p_hour_20m, na.rm = T),
#             se.hrly.mins.12m.astro.30min = std.err(mins_p_hour_12m, na.rm = T),
#             se.hrly.mins.20m.astro.30min = std.err(mins_p_hour_20m, na.rm = T),
#             mean.prop.hrly.12m.astro.30min = mean(prop.depth.bin12), # mean proportion
#             mean.prop.hrly.20m.astro.30min = mean(prop.depth.bin20),
#             sd.prop.depth.bin12.astro.30min = sd(prop.depth.bin12, na.rm = T),
#             sd.prop.depth.bin20.astro.30min = sd(prop.depth.bin20, na.rm = T)) %>% 
#   mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
# 
# 
# astro15.total <- sum.depth.bins.hrs.astro %>% mutate(astro=astro.15min)  %>% filter(!depid == "Mn221017-TDR21") %>% # 93
#   dplyr::filter(depth_bin == "shallow") %>% 
#   group_by(astro) %>%
#   summarise(depid.mins.in.astro.15min = round(sum(mins_hr_bin), 0), # minutes in astro bin for each depid
#             mean.hrly.mins.12m.astro.15min = mean(mins_p_hour_12m, na.rm = T), # mean minutes per hour in 12 m for each astro in each depid
#             mean.hrly.mins.20m.astro.15min = mean(mins_p_hour_20m, na.rm = T), # mean minutes per hour in 20 m for each astro in each depid
#             sd.hrly.mins.12m.astro.15min = sd(mins_p_hour_12m, na.rm = T),
#             sd.hrly.mins.20m.astro.15min = sd(mins_p_hour_20m, na.rm = T),
#             se.hrly.mins.12m.astro.15min = std.err(mins_p_hour_12m, na.rm = T),
#             se.hrly.mins.20m.astro.15min = std.err(mins_p_hour_20m, na.rm = T),
#             mean.prop.hrly.12m.astro.15min = mean(prop.depth.bin12), # mean proportion
#             mean.prop.hrly.20m.astro.15min = mean(prop.depth.bin20),
#             sd.prop.depth.bin12.astro.15min = sd(prop.depth.bin12, na.rm = T),
#             sd.prop.depth.bin20.astro.15min = sd(prop.depth.bin20, na.rm = T)) %>% 
#   mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
# 
# astro5.total <- sum.depth.bins.hrs.astro %>% mutate(astro=astro.05min)  %>% filter(!depid == "Mn221017-TDR21") %>% # 94
#   dplyr::filter(depth_bin == "shallow") %>% 
#   group_by(astro) %>%
#   summarise(depid.mins.in.astro.5min = round(sum(mins_hr_bin), 0), # minutes in astro bin for each depid
#             mean.hrly.mins.12m.astro.5min = mean(mins_p_hour_12m, na.rm = T), # mean minutes per hour in 12 m for each astro in each depid
#             mean.hrly.mins.20m.astro.5min = mean(mins_p_hour_20m, na.rm = T), # mean minutes per hour in 20 m for each astro in each depid
#             sd.hrly.mins.12m.astro.5min = sd(mins_p_hour_12m, na.rm = T),
#             sd.hrly.mins.20m.astro.5min = sd(mins_p_hour_20m, na.rm = T),
#             se.hrly.mins.12m.astro.5min = std.err(mins_p_hour_12m, na.rm = T),
#             se.hrly.mins.20m.astro.5min = std.err(mins_p_hour_20m, na.rm = T),
#             mean.prop.hrly.12m.astro.5min = mean(prop.depth.bin12), # mean proportion
#             mean.prop.hrly.20m.astro.5min = mean(prop.depth.bin20),
#             sd.prop.depth.bin12.astro.5min = sd(prop.depth.bin12, na.rm = T),
#             sd.prop.depth.bin20.astro.5min = sd(prop.depth.bin20, na.rm = T)) %>% 
#   mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
# 
# astro1.total <- sum.depth.bins.hrs.astro %>% mutate(astro=astro.01min) %>% filter(!depid == "Mn221017-TDR21") %>% # 95
#   dplyr::filter(depth_bin == "shallow") %>% 
#   group_by(astro) %>%
#   summarise(depid.mins.in.astro = round(sum(mins_hr_bin), 0), # minutes in astro bin for each depid
#             mean.hrly.mins.12m.astro.1min = mean(mins_p_hour_12m, na.rm = T), # mean minutes per hour in 12 m for each astro in each depid
#             mean.hrly.mins.20m.astro.1min = mean(mins_p_hour_20m, na.rm = T), # mean minutes per hour in 20 m for each astro in each depid
#             sd.hrly.mins.12m.astro.1min = sd(mins_p_hour_12m, na.rm = T),
#             sd.hrly.mins.20m.astro.1min = sd(mins_p_hour_20m, na.rm = T),
#             se.hrly.mins.12m.astro.1min = std.err(mins_p_hour_12m, na.rm = T),
#             se.hrly.mins.20m.astro.1min = std.err(mins_p_hour_20m, na.rm = T),
#             mean.prop.hrly.12m.astro.1min = mean(prop.depth.bin12), # mean proportion
#             mean.prop.hrly.20m.astro.1min = mean(prop.depth.bin20),
#             sd.prop.depth.bin12.astro.1min = sd(prop.depth.bin12, na.rm = T),
#             sd.prop.depth.bin20.astro.1min = sd(prop.depth.bin20, na.rm = T)) %>% 
#   mutate(across(where(is.numeric), round, 0))
# 
# 
# # 95 rows of unique depid x astro period, giving the mean number of minutes per hour and mean proportion of time per hour spent in each shallow depth bin per astro per depid
# mean.min.depth.p.hr.p.astro.total <- full_join(astro30.total, astro15.total) %>% full_join(astro5.total) %>% full_join(astro1.total) #%>% # 95
# saveRDS(mean.min.depth.p.hr.p.astro.total, file.path(dir, "data/processing", paste0("mean.min.depth.p.hr.p.astro.total", ".rds")))
# mean.min.depth.p.hr.p.astro.total <- readRDS(file.path(dir, "data/processing", paste0("mean.min.depth.p.hr.p.astro.total", ".rds")))
# 
# ################################################################################
# ################################################################################
# ################################################################################
# ggplot() +
#   geom_point(data = dataset1hz, aes(x = p, y = speedJJ))
# 
# # get mean of depid astro mean min per hour
# astro30.12m <- mean.min.depth.p.hr.p.astro.p.depid[c("depid", "astro", "depid.mins.in.astro.30min", "mean.prop.hrly.12m.astro.30min")] %>% 
#   mutate(minimum.mins.in.astro = 30, depth.bin = 12)
# %>% filter(!depid == "Mn221017-TDR21") 
# astro30.20m <- mean.min.depth.p.hr.p.astro.p.depid[c("depid", "astro", "depid.mins.in.astro.30min", "mean.prop.hrly.20m.astro.30min")] %>% 
#   mutate(minimum.mins.in.astro = 30, depth.bin = 20)
# astro1.12m <- mean.min.depth.p.hr.p.astro.p.depid[c("depid", "astro", "depid.mins.in.astro.1min", "mean.prop.hrly.12m.astro.1min")] %>% 
#   mutate(minimum.mins.in.astro = 1, depth.bin = 12)
# astro1.20m <- mean.min.depth.p.hr.p.astro.p.depid[c("depid", "astro", "depid.mins.in.astro.1min", "mean.prop.hrly.20m.astro.1min")] %>% 
#   mutate(minimum.mins.in.astro = 1, depth.bin = 20)
# 
# sum.depid.astro30.12m <- astro30.12m %>% group_by(astro) %>% summarise(mn.depmean = mean(mean.prop.hrly.12m.astro.30min, na.rm = T), sd.depmean = sd(mean.prop.hrly.12m.astro.30min, na.rm = T)) 
# sum.depid.astro1.12m <- astro1.12m  %>% group_by(astro) %>% summarise(mn.depmean = mean(mean.prop.hrly.12m.astro.1min, na.rm = T), sd.depmean = sd(mean.prop.hrly.12m.astro.1min, na.rm = T))
# 
# sum.depid.astro30.20m <- astro30.20m %>% group_by(astro) %>% summarise(mn.depmean = mean(mean.prop.hrly.20m.astro.30min, na.rm = T), sd.depmean = sd(mean.prop.hrly.20m.astro.30min, na.rm = T))
# sum.depid.astro1.20m <- astro1.20m  %>% group_by(astro) %>% summarise(mn.depmean = mean(mean.prop.hrly.20m.astro.1min, na.rm = T), sd.depmean = sd(mean.prop.hrly.20m.astro.1min, na.rm = T))
# 
# # get overall mean of mean min per hour (not by depid)
# mean.min.depth.p.hr.p.astro.total %>% select(astro, mean = mean.prop.hrly.12m.astro.30min, sd = sd.prop.depth.bin12.astro.30min) %>% full_join(sum.depid.astro30.12m)
# mean.min.depth.p.hr.p.astro.total %>% select(astro, mean = mean.prop.hrly.12m.astro.1min,  sd = sd.prop.depth.bin12.astro.1min) %>% full_join(sum.depid.astro1.12m)
# mean.min.depth.p.hr.p.astro.total %>% select(astro, mean = mean.prop.hrly.20m.astro.30min, sd = sd.prop.depth.bin20.astro.30min) %>% full_join(sum.depid.astro30.20m)
# mean.min.depth.p.hr.p.astro.total %>% select(astro, mean = mean.prop.hrly.20m.astro.1min,  sd = sd.prop.depth.bin20.astro.1min) %>% full_join(sum.depid.astro1.20m)
# 
# 
# ################################################################################
# ################################################################################
# # 1a. Get sequences of continuous time in astro in each deployment
# ################################################################################
# ################################################################################
# # SEQ_ID will change every time depid and/or astro changes
# dive.data %<>% arrange(depid, dttz)
# dive.data$dummy.id <- paste(dive.data$depid, dive.data$astronomical, sep="-")
# n <- rle(dive.data$dummy.id)$length #get number of records in each Status sequence 175
# dive.data$seqid_astro <- rep(c(1:length(n)),n)
# dive.data$seqid_astro <- paste(dive.data$depid, dive.data$astronomical, dive.data$seqid_astro)
# dive.data$dummy.id <- NULL
# lev <- unique(dive.data$seqid_astro)
# dive.data$seqid_astro %<>% factor(levels = lev)
# 
# saveRDS(dive.data, file.path("data/processing", paste0("dive.data.hrs.astro", ".rds")))
# # dive.data <- readRDS(file.path("data/processing", paste0("dive.data.hrs.astro", ".rds")))
# 
# ################################################################################
# # 1b. Summarise time in each continuous astronomical sequence in each deployment
# ################################################################################
# sum.dive.data.astro <- dive.data %>% group_by(depid, astronomical, seqid_astro) %>% # 175 unique depid x astronomical ids
#   summarise(start_astro = min(dttz), end_astro = max(dttz),
#             secs_in_astro = as.numeric(round(difftime(end_astro, start_astro, units = "secs"), 0))) %>%
#   ungroup()
# saveRDS(sum.dive.data.astro, file.path("data/processing", paste0("sum.dive.data.astro", ".rds")))
# write.csv(sum.dive.data.astro, paste0("summary tables/sum.dive.data.astro", ".csv"), row.names = F)
# # sum.dive.data.astro <- readRDS(file.path("data/processing", paste0("sum.dive.data.astro", ".rds")))
# 
# 
# ################################################################################
# ################################################################################
# # 2a. Get sequences of continuous time in each depth_bin for each each astronomical period for each deployment
# ################################################################################
# ################################################################################
# # SEQ_ID will change every time depid, astronomical period and/or depth_bin changes
# dive.data %<>% arrange(depid, dttz)
# dive.data$dummy.id <- paste(dive.data$depid, dive.data$astronomical, dive.data$depth_bin12, sep="-")
# n <- rle(dive.data$dummy.id)$length #get number of records in each Status sequence 15835
# dive.data$seqid_12m_astro <- rep(c(1:length(n)),n)
# dive.data$seqid_12m_astro <- paste(dive.data$depid, dive.data$astronomical, dive.data$depth_bin12, dive.data$seqid_12m_astro, sep="-")
# dive.data$dummy.id <- NULL
# lev <- unique(dive.data$seqid_12m_astro)
# dive.data$seqid_12m_astro %<>% factor(levels = lev) # 15835
# 
# dive.data %<>% arrange(depid, dttz)
# dive.data$dummy.id <- paste(dive.data$depid, dive.data$astronomical, dive.data$depth_bin20, sep="-")
# n <- rle(dive.data$dummy.id)$length #get number of records in each Status sequence 11601
# dive.data$seqid_20m_astro <- rep(c(1:length(n)),n)
# dive.data$seqid_20m_astro <- paste(dive.data$depid, dive.data$astronomical, dive.data$depth_bin20, dive.data$seqid_20m_astro, sep="-")
# dive.data$dummy.id <- NULL
# lev <- unique(dive.data$seqid_20m_astro)
# dive.data$seqid_20m_astro %<>% factor(levels = lev) # 11601
# 
# saveRDS(dive.data, file.path("data/processing", paste0("dive.data.hrs.astro", ".rds")))
# 
# # dive.data <- readRDS(file.path("data/processing", paste0("dive.data.hrs.astro", ".rds"))) # 3207165 x 25
# unique(dive.data[c('depid', 'astronomical')]) %>% nrow() # 95 unique depid x hr_bins (= depid + date + hr of day)
# 
# ################################################################################
# # 2b. Summarise time in each continuous depth_bin sequence in each astonomical period in each deployment 
# ################################################################################
# dive.seq.12m.astro <- dive.data %>% ungroup() %>% # 15835
#   mutate(depth_bin = depth_bin12) %>%
#   group_by(depid, astronomical, depth_bin, seqid_12m_astro,
#            season, year, month, month_abb) %>%
#   summarise(max_seqid_depth = max(p),
#             start_seq = min(dttz),
#             end_seq = max(dttz),
#             mins_in_seq = as.numeric(round(difftime(end_seq, start_seq, units = "mins"), 1)),
#             secs_in_seq = as.numeric(round(difftime(end_seq, start_seq, units = "secs"), 0))) %>%
#   arrange(depid, start_seq) %>% ungroup()
# 
# dive.seq.20m.astro <- dive.data %>% ungroup() %>% # 11601
#   mutate(depth_bin = depth_bin20) %>%
#   group_by(depid, astronomical, depth_bin, seqid_20m_astro,
#            season, year, month, month_abb) %>%
#   summarise(max_seqid_depth = max(p),
#             start_seq = min(dttz),
#             end_seq = max(dttz),
#             mins_in_seq = as.numeric(round(difftime(end_seq, start_seq, units = "mins"), 1)),
#             secs_in_seq = as.numeric(round(difftime(end_seq, start_seq, units = "secs"), 0))) %>%
#   # secs_in_seq_plus_1 = as.numeric(round(difftime(end_seq, start_seq, units = "secs"), 0)) + 1
#   # mutate(prop.seqid.depid = round(secs_in_seq/secs_in_depid*100, 2)) %>%
#   arrange(depid, start_seq) %>% ungroup()
# 
# saveRDS(dive.seq.12m.astro, file.path("data/processing", paste0("dive.seq.12m.astro", ".rds")))
# saveRDS(dive.seq.20m.astro, file.path("data/processing", paste0("dive.seq.20m.astro", ".rds")))
# 
# # dive.seq.12m.astro <- readRDS(file.path("data/processing", paste0("dive.seq.12m.astro", ".rds")))
# # dive.seq.20m.astro <- readRDS(file.path("data/processing", paste0("dive.seq.20m.astro", ".rds")))
# 
# 
# ################################################################################
# ################################################################################
# # 3a. Roll up total time within the shallow depth (and deeper than it) for each astro period in each deployment
# ################################################################################
# ################################################################################
# sum.dive.seq.12m.astro <- dive.seq.12m.astro %>% # 190
#   group_by(depid, astronomical, depth_bin,
#            season, year, month, month_abb) %>%
#   summarise(mins_in_12m_in_astro = sum(mins_in_seq),
#             secs_in_12m_in_astro = sum(secs_in_seq)) %>%
#   dplyr::select(depid, astronomical, depth_bin,
#                 season, year, month, month_abb, mins_in_12m_in_astro, secs_in_12m_in_astro) %>%
#   ungroup()
# 
# sum.dive.seq.20m.astro <- dive.seq.20m.astro %>%  # 188
#   group_by(depid, astronomical, depth_bin,
#            season, year, month, month_abb) %>%
#   summarise(mins_in_20m_in_astro = sum(mins_in_seq),
#             secs_in_20m_in_astro = sum(secs_in_seq)) %>%
#   dplyr::select(depid, astronomical, depth_bin,
#                 season, year, month, month_abb, mins_in_20m_in_astro, secs_in_20m_in_astro) %>%
#   ungroup()
# 
# sum.depth.bins.astro <- full_join(sum.dive.seq.12m.astro, sum.dive.seq.20m.astro) %>% # 350
#   left_join(sum.dive.data.astro) %>% 
#   mutate(prop.depth.bin12.astro = round(secs_in_12m_in_astro/secs_in_astro, 3)*100,
#          prop.depth.bin20.astro = round(secs_in_20m_in_astro/secs_in_astro, 3)*100)# %>% 
# # dplyr::filter(depth == "shallow") %>%
# # dplyr::select(-depth) # 931
# sum.depth.bins.astro <- sum.depth.bins.astro[c("depid", "year", "month", "month_abb", "season", 
#                                                "astronomical", "start_astro", "end_astro", "secs_in_astro", "depth" ,                                             
#                                                "mins_in_12m_in_astro", "mins_in_20m_in_astro", "secs_in_12m_in_astro", "secs_in_20m_in_astro",
#                                                "prop.depth.bin12", "prop.depth.bin20")]
# saveRDS(sum.depth.bins.astro, file.path(dir, "data/processing", paste0("sum.depth.bins.astro", ".rds")))
# sum.depth.bins.astro <- readRDS(file.path(dir, "data/processing", paste0("sum.depth.bins.astro", ".rds"))) # 1840 (931 of just shallow)
# 
