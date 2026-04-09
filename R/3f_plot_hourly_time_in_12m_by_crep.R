# Plot boxplots of crep time within 12 m by time

################################################################################
################################################################################
# 1. Overall
################################################################################
################################################################################
plot.dir <- "plots/astro"
plot.dir.crep12m <- file.path(plot.dir, "crep12m")
# # filter for within cemore area
dep.data.depth.hr.bins.prop.astro %<>% mutate(month_abb = factor(month_abb, levels = month.abb))
ss <- dep.data.depth.hr.bins.prop.astro %>%
  filter(area == "salishsea") %>% # 3064129 x 50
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
# tx <- aggregate(cbind(depid, hr_bin)~crep30+region+region.jdf+region.grp, ss, n_distinct)
tx <- aggregate(cbind(depid, hr_bin)~crep30, ss, n_distinct)
ss %>%
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth12_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")
ggsave(file.path(plot.dir.crep12m, paste0("1. crep12.overall", ".png")), height = 9, width = 12)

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
# <chr>              <chr>   <int>   <int>
#   1 E JdF              crep        2       3
# 2 E JdF              day         6      43
# 3 Swiftsure          crep        5      29
# 4 Swiftsure          day        11     174
# 5 Swiftsure          night       5      50
# 6 Swiftsure and JdF  crep        1       8
# 7 Swiftsure and JdF  day         1      50
# 8 Swiftsure and JdF  night       1      30
# 9 Swiftsure and west crep        1       8
# 10 Swiftsure and west day         1      30
# 11 Swiftsure and west night       1      14
# 12 W-Central JdF      crep       12      38
# 13 W-Central JdF      day        17     268
# 14 W-Central JdF      night       9     142

# never have night for E jdf so must group with other jdf
tx <- aggregate(cbind(depid, hr_bin)~crep30+region, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth12_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~region)
ggsave(file.path(plot.dir.crep12m, paste0("crep12.region", ".png")), height = 9, width = 12)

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

tx <- aggregate(cbind(depid, hr_bin)~crep30+region.jdf, ss, n_distinct)
ss %>% 
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth12_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~region.jdf, ncol = 2)
ggsave(file.path(plot.dir.crep12m, paste0("crep12.","region.jdf", ".png")), height = 9, width = 12)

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

tx <- aggregate(cbind(depid, hr_bin)~crep30+region.grp, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth12_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~region.grp, ncol = 2)
ggsave(file.path(plot.dir.crep12m, paste0("crep12.", "region.grp", ".png")), height = 9, width = 12)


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


# should group sept/oct (only 1 crep and night depid, 2 crep hr bins in oct) and jun/july (only 3 crep hr bins)
tx <- aggregate(cbind(depid, hr_bin)~crep30+month, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth12_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~month, ncol = 2)
ggsave(file.path(plot.dir.crep12m, paste0("crep12.", "month", ".png")), height = 12, width = 9)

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


tx <- aggregate(cbind(depid, hr_bin)~crep30+months.grp, ss, n_distinct)

ss %>% ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth12_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~months.grp)
ggsave(file.path(plot.dir.crep12m, paste0("crep12.", "months.grp", ".png")), height = 9, width = 12)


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

tx <- aggregate(cbind(depid, hr_bin)~crep30+month+region, ss, n_distinct)

ss %>% 
  ggplot() +
  # geom_boxplot(aes(x = night,  y = prop_in_depth12_in_hr_bin)) +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth12_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(month~region, ncol = 2)
ggsave(file.path(plot.dir.crep12m, paste0("crep12.", "month.x.region", ".png")), height = 12, width = 9)

# group months
tx <- aggregate(cbind(depid, hr_bin)~crep30+months.grp+region, ss, n_distinct)

ss %>% 
  ggplot() +
  # geom_boxplot(aes(x = night,  y = prop_in_depth12_in_hr_bin)) +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth12_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(months.grp~region)
ggsave(file.path(plot.dir.crep12m, paste0("crep12.", "months.grp.x.region", ".png")), height = 12, width = 9)

#-------------------------------------------------------------------------------
# group jdf
tx <- aggregate(cbind(depid, hr_bin)~crep30+month+region.jdf, ss, n_distinct)

ss %>% 
  ggplot() +
  # geom_boxplot(aes(x = night,  y = prop_in_depth12_in_hr_bin)) +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth12_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(month~region.jdf, ncol = 2)
ggsave(file.path(plot.dir.crep12m, paste0("crep12.", "month.x.region.jdf", ".png")), height = 9, width = 12)

#-------------------------------------------------------------------------------
# group regions
tx <- aggregate(cbind(depid, hr_bin)~crep30+month+region.grp, ss, n_distinct)

ss %>% 
  ggplot() +
  # geom_boxplot(aes(x = night,  y = prop_in_depth12_in_hr_bin)) +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth12_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(month~region.grp, ncol = 2)
ggsave(file.path(plot.dir.crep12m, paste0("crep12.", "month.x.region.grp", ".png")), height = 9, width = 12)

tx <- aggregate(cbind(depid, hr_bin)~crep30+months.grp+region.grp, ss, n_distinct)
#-------------------------------------------------------------------------------
# group months and region.jdf
tx <- aggregate(cbind(depid, hr_bin)~crep30+months.grp+region.jdf, ss, n_distinct)

ss %>% 
  ggplot() +
  # geom_boxplot(aes(x = night,  y = prop_in_depth12_in_hr_bin)) +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth12_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(months.grp~region.jdf, ncol = 2)
ggsave(file.path(plot.dir.crep12m, paste0("crep12.", "months.grp.x.region.jdf", ".png")), height = 9, width = 12)
#-------------------------------------------------------------------------------
# group months and regions

tx <- aggregate(cbind(depid, hr_bin)~crep30+months.grp+region.grp, ss, n_distinct)

ss %>% 
  ggplot() +
  # geom_boxplot(aes(x = night,  y = prop_in_depth12_in_hr_bin)) +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth12_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(months.grp~region.grp, ncol = 2)
ggsave(file.path(plot.dir.crep12m, paste0("crep12.", "months.grp.x.region.grp", ".png")), height = 9, width = 12)


################################################################################
################################################################################
# 5. CHECK CUTTING West of SWIFTSURE and sw/wjdf/ejdf
################################################################################
################################################################################
# done in 3b.


################################################################################
################################################################################
# 6. Regions after splitting by lon
################################################################################
################################################################################

# done in 3b.

ss %<>% 
  mutate(split.lon = factor(case_when(
    Long < -125.31 ~ "west",
    Long < -124.6 ~ "sw",
    Long > -123.8 ~ "e_jdf", #visual
    Long > -124.695 ~ "wc_jdf"), levels = c("west", "sw", "wc_jdf", "e_jdf"))) %>% 
  dplyr::select(-region) %>% 
  left_join(locations) %>% 
  arrange(loc.short, split.lon) %>% 
  mutate(loc.split = paste(loc.short, split.lon, sep = " "),
         loc.new = case_when(
           split.lon %in% c("west", "sw") ~ split.lon,
           split.lon %in% c("wc_jdf", "e_jdf")~ "jdf"))
ss.sf <- ss  %>% 
  st_as_sf(coords = c("Long", "Lat"), crs = 4326) %>% 
  st_transform(crs = 3005) %>% 
  group_by(depid, area, year, month, month_abb, loc.short, split.lon, loc.split, loc.new) %>%
  dplyr::summarize(do_union=FALSE) %>%
  sf::st_cast("LINESTRING")

tx <- aggregate(cbind(depid, hr_bin)~crep30+split.lon, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth12_in_hr_bin)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~split.lon)
ggsave(file.path(plot.dir.crep12m, paste0("crep12.", "split.lon", ".png")), height = 9, width = 12)

tx <- aggregate(cbind(depid, hr_bin)~crep30+depid.loc + loc.split, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth12_in_hr_bin, fill = loc.split)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(loc.split~depid.loc, nrow = )
ggsave(file.path(plot.dir.crep12m, paste0("crep12.", "loc.split.depid", ".png")), height = 9, width = 12)


#-------------------------------------------------------------------------------

tx <- aggregate(cbind(depid, hr_bin)~crep30+month_abb + loc.split+split.lon, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth12_in_hr_bin, fill = split.lon)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(month_abb~loc.split, nrow = 2)+
  theme(legend.position = "bottom")
ggsave(file.path(plot.dir.crep12m, paste0("crep12.", "loc.split.month.split.lon", ".png")), height = 9, width = 12)

tx <- aggregate(cbind(depid, hr_bin)~crep30+month_abb + loc.new, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth12_in_hr_bin, fill = month_abb)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(loc.new~month_abb, nrow = 2)+
  theme(legend.position = "bottom")
ggsave(file.path(plot.dir.crep12m, paste0("crep12.", "loc.new.month", ".png")), height = 9, width = 12)

#-------------------------------------------------------------------------------

ss %>% 
  group_by(loc.new, crep30, months.grp) %>% 
  summarise(depids  = length(unique(depid)),
            hr_bins = length(unique(hr_bin)))

tx <- aggregate(cbind(depid, hr_bin)~crep30+months.grp + loc.new, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth12_in_hr_bin, fill = months.grp)) +
  geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(loc.new~months.grp, nrow = 2)+
  theme(legend.position = "bottom")
ggsave(file.path(plot.dir.crep12m, paste0("crep12.", "loc.new.months.grp", ".png")), height = 9, width = 12)

loc.months <- ss %>% distinct(depid, area, hr_bin,
                              # loc.short, depid.short, loc.depid, 
                              # split.lon, loc.split,
                              loc.new, months.grp)
saveRDS(loc.months, file.path(dir, "data/processing", paste0("loc.months", ".rds")))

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

# Done in 3d for crep
# sum.depth.hr.bins <- readRDS(file.path(dir, "data/processing", paste0("sum.depth.hr.bins", ".rds"))) # 922 of just shallow
# sum.hr.bins.astro

# sum.data <- sum.depth.hr.bins.shallow %>% full_join(sum.hr.bins.astro) %>% # 922x39
#   left_join(loc.months)
# sum(is.na(sum.data)) # 140
# colSums(is.na(sum.data)) # all sd and se columns are NA for crep periods that only contain one hr_bin
# 
# saveRDS(sum.data, file.path(dir, "data/processing", paste0("sum.data", ".rds")))
# 
# sum.data.ss <- sum.data%>% filter(area == "salishsea") # 890
# sum(is.na(sum.data.ss)) #0
# saveRDS(sum.data.ss, file.path(dir, "data/processing", paste0("sum.data.ss", ".rds")))
# 
# sum.data.ss30 <- sum.data.ss %>%  # 890x31
#   dplyr::select(-c(astro.01min, astro.05min, astro.15min, crep01, crep05, crep15)) 
# sum(is.na(sum.data.ss30)) #0
# colSums(is.na(sum.data.ss30)) # all sd and se columns are NA for crep periods that only contain one hr_bin
# 
# saveRDS(sum.data.ss30, file.path(dir, "data/processing", paste0("sum.data.ss30", ".rds")))
# sum.data.long <- sum.data %>%  # 3688
#   pivot_longer(cols = c(astro.01min, astro.05min, astro.15min, astro.30min),
#                names_to = "astro.cutoff", values_to = "astro") %>%  # 3548 ss only
#   filter(astro.cutoff=="astro.30min") %>% 
#   dplyr::select(-c(crep01, crep05, crep15)) #922
# sum(is.na(sum.data.long)) #4900; 3912 ss only - na's for other astros; 0 for only astro30
# colSums(is.na(sum.data.long))
# 
# saveRDS(sum.data.long, file.path(dir, "data/processing", paste0("sum.data.long", ".rds")))
# sum.data.long <- readRDS(file.path(dir, "data/processing", paste0("sum.data.long", ".rds")))

std.err <- function(x, na.rm = T) sd(x)/sqrt(length(x))

################################################################################
################################################################################
# 4b. Average amount of time (minutes) in each depth bin in each astro category per depid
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
            
            mean.hrly.mins.12 = mean(mins_in_depth12_in_hr_bin, na.rm = T),
            sd.hrly.mins.12= sd(mins_in_depth12_in_hr_bin, na.rm = T),
            se.hrly.mins.12 = std.err(mins_in_depth12_in_hr_bin, na.rm = T),
            mean.prop.hrly.12 = mean(prop_in_depth12_in_hr_bin, na.rm = T), # mean proportion
            sd.prop.hrly.12 = sd(prop_in_depth12_in_hr_bin, na.rm = T)
  ) %>%  # mean proportion
  mutate(across(where(is.numeric), \(x) round(x, 1))) %>% ungroup()
sum(is.na(mn.mph.p.crep.p.dep)) # 21
colSums(is.na(mn.mph.p.crep.p.dep)) # all sd and se columns are NA for crep periods that only contain one hr_bin

saveRDS(mn.mph.p.crep.p.dep, file.path(dir, "data/processing", paste0("mn.mph.p.crep.p.dep", ".rds")))
# mn.mph.p.crep.p.dep <- readRDS(file.path(dir, "data/processing", paste0("mn.mph.p.crep.p.dep", ".rds")))

################################################################################
################################################################################
# 4c. Rolled up amount of time (minutes) in each depth bin in each crep category
# --- just in salish sea and for crep.30min
################################################################################
################################################################################

# Already done in 3d.