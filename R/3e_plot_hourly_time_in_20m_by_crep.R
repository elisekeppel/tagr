# now done in ship_strike/scenarios/tag_grouping_scenarios_1.rmd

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

# plot.dir <- "plots/astro"
plot.dir.crep20m <- file.path(plot.dir, "crep20m")
sum.depth.hr.bins.shallow.astro <- readRDS(file.path("data/processing", paste0("sum.depth.hr.bins.shallow.astro", ".rds")))
################################################################################
ss <- readRDS(file.path(dir, "data/processing", paste0("ss.for.plotting", ".rds")))

# THIS CHUNK IS DONE IN 3d
# SS CREATED IN 3d.R

################################################################################
################################################################################
# 6. Regions after splitting by lon
################################################################################
################################################################################
# # region
# ss %>% 
#   group_by(Region) %>% 
#   summarise(depids  = length(unique(depid)),
#             hr_bins = length(unique(hr_bin)))
# ss %>% 
#   group_by(Region, Crep) %>% 
#   summarise(depids  = length(unique(depid)),
#             hr_bins = length(unique(hr_bin)))
# # Region depids hr_bins
# # <fct>      <int>   <int>
# # 1 west           1      47
# # 2 sw            13     270
# # 3 wc_jdf        18     512
# # 4 e_jdf          7      58
# 
# # Region Crep depids hr_bins
# # <fct>     <fct>   <int>   <int>
# # 1 west      day         1      25
# # 2 west      crep        1       8
# # 3 west      night       1      14
# # 4 sw        day        13     183
# # 5 sw        crep        6      30
# # 6 sw        night       6      57
# # 7 wc_jdf    day        18     308
# # 8 wc_jdf    crep       13      43
# # 9 wc_jdf    night      10     161
# # 10 e_jdf     day         7      49
# # 11 e_jdf     crep        3       5
# # 12 e_jdf     night       1       4
# 
# ################################################################################
# ################################################################################
# # Overall - depids coloured by factors
# ################################################################################
# ################################################################################
# 
comp.plots <- "new_plots/comp.20m.depth.factors"
# 
ss %>%
  ggplot() +
  geom_boxplot(aes(x = fct_reorder(.f=loc.depid, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE),
                   y = prop_in_depth20_in_hr_bin, fill = Region)) +
  # geom_text(data = tx, aes(x = loc.depid, y=-2,label = hr_bin), colour = "red")+
  theme(axis.text = element_text(angle = 45, hjust = 1))
# ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "depid.col.Region", ".png")), height = 9, width = 12)
# # most of ejdf at low end of time in shallow, sw in middle and high end, most of wjdf in middle, but widespread

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = fct_reorder(.f=loc.depid, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE), 
                   y = prop_in_depth20_in_hr_bin, fill = RegGrp2)) +
  geom_text(data = tx, aes(x = loc.depid, y=-2,label = hr_bin), colour = "red")+
  theme(axis.text = element_text(angle = 45, hjust = 1))
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "depid.col.RegGrp2", ".png")), height = 9, width = 12)
# jdf more on the low side, sw and west on high side

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = fct_reorder(.f=loc.depid, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE), 
                   y = prop_in_depth20_in_hr_bin, fill = month_abb)) +
  geom_text(data = tx, aes(x = loc.depid, y=-2,label = hr_bin), colour = "red")+
  theme(axis.text = element_text(angle = 45, hjust = 1))
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "depid.col.month_abb", ".png")), height = 9, width = 12)
# Jul on low side, and Oct, June and Aug on high side, Sep mid and high 

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = fct_reorder(.f=loc.depid, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE), 
                   y = prop_in_depth20_in_hr_bin, fill = months.grp)) +
  geom_text(data = tx, aes(x = loc.depid, y=-2,label = hr_bin), colour = "red")+
  theme(axis.text = element_text(angle = 45, hjust = 1))
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "depid.col.months.grp", ".png")), height = 9, width = 12)
# jun jul all across the board, spe Oct also, Aug mid and high


################################################################################
################################################################################
# Overall - grouped by factors
################################################################################
################################################################################

ss %>% group_by(Region) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ungroup() %>% 
  ggplot(aes(x = fct_reorder(.f=Region, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE), 
             y = prop_in_depth20_in_hr_bin)) +
  # aes(x = Region,  y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot(notch = T) +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(
    geom="text",
    fun = unique,
    aes(y=stage(n.depid, after_stat = 105),
        label = after_stat(y)), 
    colour = "blue"
  ) +
  labs(x = "Region")
# all are diff except west, increasing time in shallow from east to west, only 1 dep in west, not diff from sw
ggsave(file.path(comp.plots, paste0("crep20.", "Region", ".png")), height = 9, width = 12)

ss %>% group_by(RegGrp2) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ungroup() %>% 
  ggplot(aes(x = fct_reorder(.f=RegGrp2, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE), 
             y = prop_in_depth20_in_hr_bin)) +
  # aes(x = RegGrp2,  y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot(notch = T) +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(
    geom="text",
    fun = unique,
    aes(y=stage(n.depid, after_stat = 105),
        label = after_stat(y)), 
    colour = "blue"
  ) +
  labs(x = "RegGrp2")
# diff, increasing time in shallow from jdf to sw west
ggsave(file.path(comp.plots, paste0("crep20.", "RegGrp2", ".png")), height = 9, width = 12)

ss %>% group_by(Crep) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ungroup() %>% 
  ggplot(aes(x = fct_reorder(.f=Crep, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE), 
             y = prop_in_depth20_in_hr_bin)) +
  # aes(x = Crep,  y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot(notch = T) +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0), label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(
    geom="text",
    fun = unique,
    aes(y=stage(n.depid, after_stat = 105), label = after_stat(y)), 
    colour = "blue"
  ) +
  labs(x = "Crep")
# all diff
ggsave(file.path(comp.plots, paste0("crep20.", "just.crep", ".png")), height = 9, width = 12)

ss %>% group_by(month_abb) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ungroup() %>% 
  ggplot(aes(x = fct_reorder(.f=month_abb, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE), 
             y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot(notch = T) +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0), label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(
    geom="text",
    fun = unique,
    aes(y=stage(n.depid, after_stat = 105), label = after_stat(y)), 
    colour = "blue"
  ) +
  labs(x = "month_abb")
# Jul and Oct low, Sep overalps with oct, Aug and Jun high but diff
ggsave(file.path(comp.plots, paste0("crep20.", "month_abb", ".png")), height = 9, width = 12)

ss.grp %>% group_by(MonGrp) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ungroup() %>% 
  ggplot(aes(x = fct_reorder(.f=MonGrp, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE), 
             y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot(notch = T) +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0), label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(
    geom="text",
    fun = unique,
    aes(y=stage(n.depid, after_stat = 105), label = after_stat(y)), 
    colour = "blue"
  ) +
  labs(x = "MonGrp")
# Sep oct low, aug mid, jun jul higher but overlap w Aug
ggsave(file.path(comp.plots, paste0("crep20.", "MonGrp", ".png")), height = 9, width = 12)


################################################################################
################################################################################
# Facet by crep - colour by factors
################################################################################
################################################################################

ss %>% 
  mutate(loc.depid.ordered = paste(Crep, depid.short, sep="_")) %>% 
  group_by(depid.short, Crep, Region) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ggplot(aes(x = fct_reorder(loc.depid.ordered, prop_in_depth20_in_hr_bin, median),
             y = prop_in_depth20_in_hr_bin, 
             fill = Region))+
  geom_boxplot(notch = T) +
  facet_wrap(Crep~., 
             scales='free_x',
             nrow=3) +
  theme(axis.text = element_text(angle = 45, hjust = 1)) +
  labs(x = "depid") +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") 
# day: ejdf always low, w pretty high, wjdf spans across low ot high, sw high with some mid
# crep: ejdf high (only 2 deps), wjdf mid, sw mostly low, one high, w high
# night: none in ejdf, wjdf some low some high, sw some mid some high, w high
ggsave(file.path(comp.plots, paste0("crep20.", "depid.facet.crep.col.Region", ".png")), height = 9, width = 12)

ss %>% 
  mutate(loc.depid.ordered = paste(Crep, depid.short, sep="_")) %>% 
  group_by(depid.short, Crep, RegGrp2) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ggplot(aes(x = fct_reorder(loc.depid.ordered, prop_in_depth20_in_hr_bin, median),
             y = prop_in_depth20_in_hr_bin, 
             fill = RegGrp2))+
  geom_boxplot(notch = T) +
  facet_wrap(Crep~., 
             scales='free_x',
             nrow=3) +
  theme(axis.text = element_text(angle = 45, hjust = 1)) +
  labs(x = "depid") +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") 
# day: jdf low to high, sw and w only high
# crep: sw low and high, jdf all across
# night: sw west in middle, jdf all across
ggsave(file.path(comp.plots, paste0("crep20.", "depid.facet.crep.col.RegGrp2", ".png")), height = 9, width = 12)

ss %>% 
  mutate(loc.depid.ordered = paste(Crep, depid.short, sep="_")) %>% 
  # group_by(depid.short, Crep, Month) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ggplot(aes(x = fct_reorder(loc.depid.ordered, prop_in_depth20_in_hr_bin, median),
             y = prop_in_depth20_in_hr_bin, 
             fill = Month))+
  geom_boxplot(notch = T) +
  facet_wrap(Crep~., 
             scales='free_x',
             nrow=3) +
  theme(axis.text = element_text(angle = 45, hjust = 1)) +
  labs(x = "depid") +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") 
ggsave(file.path(comp.plots, paste0("crep20.", "depid.facet.crep.col.month", ".png")), height = 9, width = 12)
# day: jun high, jul low, Aug high, sep mid, oct low
# crep: jun low and one high, jul high, aug mid, sep low and mid, oct mid
# night: jun mid, jul none, aug low, sep mid high, oct high


################################################################################
################################################################################
# Facet by crep - grouped by factors
################################################################################
################################################################################

ss %>% 
  mutate(Region.reorder = paste(Crep, Region, sep="_")) %>% 
  group_by(Crep, Region, ) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ggplot(aes(x = fct_reorder(Region.reorder, prop_in_depth20_in_hr_bin, median),
             y = prop_in_depth20_in_hr_bin, 
             fill = MonGrp2)) +
  geom_boxplot(notch = F) +
  facet_wrap(Crep~Region, 
             scales='free_x',
             nrow=3) +
  theme(axis.text = element_text(angle = 45, hjust = 1)) +
  labs(x = "depid") +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") 
# day: ejdf always low, w pretty high, wjdf spans across low ot high, sw high with some mid
# crep: ejdf high (only 2 deps), wjdf mid, sw mostly low, one high, w high
# night: none in ejdf, wjdf some low some high, sw some mid some high, w high


###############
ss %>% 
  mutate(loc.depid.ordered = paste(Crep, month_abb, depid.short, sep="_")) %>% 
  group_by(depid.short, Crep, month_abb) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ggplot(aes(x = fct_reorder(loc.depid.ordered, prop_in_depth20_in_hr_bin, median),
             y = prop_in_depth20_in_hr_bin, 
             fill = Region))+
  geom_boxplot() +
  facet_wrap(Crep~., 
             scales='free_x',
             nrow=3) +
  theme(axis.text = element_text(angle = 45, hjust = 1)) +
  labs(x = "depid") +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") 
# ggsave(file.path(comp.plots, paste0("crep20.", "depid.facet.crep.col.Region", ".png")), height = 9, width = 12)

ss %>% 
  mutate(loc.depid.ordered = paste(Crep, month_abb, depid.short, sep="_")) %>% 
  group_by(depid.short, Crep, month_abb) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ggplot(aes(x = fct_reorder(loc.depid.ordered, prop_in_depth20_in_hr_bin, median),
             y = prop_in_depth20_in_hr_bin, 
             fill = Region))+
  geom_boxplot() +
  facet_wrap(Crep~., 
             scales='free_x',
             nrow=3) +
  theme(axis.text = element_text(angle = 45, hjust = 1)) +
  labs(x = "depid") +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") 
# ggsave(file.path(comp.plots, paste0("crep20.", "depid.facet.crep.col.Region", ".png")), height = 9, width = 12)

ss %>% 
  mutate(loc.depid.ordered = paste(Crep, month_abb, depid.short, sep="_")) %>% 
  group_by(depid.short, Crep, month_abb) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ggplot(aes(x = fct_reorder(loc.depid.ordered, prop_in_depth20_in_hr_bin, median),
             y = prop_in_depth20_in_hr_bin, 
             fill = Region))+
  geom_boxplot() +
  facet_grid(Crep~month_abb, 
             scales='free_x',
             ) +
  theme(axis.text = element_text(angle = 45, hjust = 1)) +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") 
# day: jul low, jun high, aug mid to high, sep mid to high, oct low and mid
# crep: jun mostly low w one high, jul high, aug mid to high, sep mid to high, oct high
# night: none in jul, aug mostly low one high, , wjdf some low some high, sw some low some high, w high
ggsave(file.path(comp.plots, paste0("crep20.", "depid.facet.crep.mon.col.reg", ".png")), height = 9, width = 12)

################################################################################
################################################################################
# Facet by crep - grouped by factors
################################################################################
################################################################################

ss %>% group_by(month_abb, Crep, Region) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ungroup() %>% 
  ggplot(
    # aes(x = fct_reorder(.f=month_abb, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE), 
    #          y = prop_in_depth20_in_hr_bin)) +
    aes(x = month_abb,  y = prop_in_depth20_in_hr_bin, fill = Region)) +
  geom_boxplot(notch = T) +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(
    geom="text",
    fun = unique,
    aes(y=stage(n.depid, after_stat = 105),
        label = after_stat(y)), 
    colour = "blue"
  )+
  facet_wrap(.~Crep, ncol = 1) +
  labs(x = "month_abb")
# day: July and oct low, sep may overlap with oct, Aug and Jun higher and overlap
# crep all the same
# night Aug low, jun sep oct high
ggsave(file.path(comp.plots, paste0("crep20.", "month_abb.facet.crep", ".png")), height = 9, width = 12)

ss %>% group_by(months.grp, Crep) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ungroup() %>% 
  ggplot(
    # aes(x = fct_reorder(.f=months.grp, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE), 
    #          y = prop_in_depth20_in_hr_bin)) +
    aes(x = months.grp,  y = prop_in_depth20_in_hr_bin, fill = months.grp)) +
  geom_boxplot(notch = T) +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(
    geom="text",
    fun = unique,
    aes(y=stage(n.depid, after_stat = 105),
        label = after_stat(y)), 
    colour = "blue"
  )+
  facet_wrap(.~Crep, ncol = 1) +
  labs(x = "months.grp")
# day: sep oct low, jun jul mid, aug high
# crep all overlap
# night Aug low, jun jul spe oct high and overlap
ggsave(file.path(comp.plots, paste0("crep20.", "months.grp.facet.crep", ".png")), height = 9, width = 12)

ss %>% group_by(Region, Crep) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ungroup() %>% 
  ggplot(
    aes(x = fct_reorder(.f=Region, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE),
        y = prop_in_depth20_in_hr_bin, fill = Region)) +
  # aes(x = Region,  y = prop_in_depth20_in_hr_bin, fill = Region)) +
  geom_boxplot(notch = T) +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(
    geom="text",
    fun = unique,
    aes(y=stage(n.depid, after_stat = 105),
        label = after_stat(y)), 
    colour = "blue"
  )+
  facet_wrap(.~Crep, ncol = 1) +
  labs(x = "Region")
# day: east low, then w jdf, then west, then sw
# crep: sw, bit overlap with wjdf, overlaps ejdf, west overlaps ejdf
# night: ejdf high then west and sw, then wjdf lowest, not overlapping
ggsave(file.path(comp.plots, paste0("crep20.", "Region.facet.crep", ".png")), height = 9, width = 12)

ss %>% group_by(RegGrp2, Crep) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ungroup() %>% 
  ggplot(
    aes(x = fct_reorder(.f=RegGrp2, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE),
        y = prop_in_depth20_in_hr_bin, fill = RegGrp2)) +
  # aes(x = RegGrp2,  y = prop_in_depth20_in_hr_bin, fill = RegGrp2)) +
  geom_boxplot(notch = T) +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(
    geom="text",
    fun = unique,
    aes(y=stage(n.depid, after_stat = 105),
        label = after_stat(y)), 
    colour = "blue"
  )+
  facet_wrap(.~Crep, ncol = 1) +
  labs(x = "RegGrp2")
# day: diff
# crep overlaps
# night close, maybe little overlap
ggsave(file.path(comp.plots, paste0("crep20.", "RegGrp2.facet.crep", ".png")), height = 9, width = 12)

################


################################################################################
################################################################################
# Facet by crep and one factor - grouped by other factors 
################################################################################
################################################################################

ss %>% group_by(month_abb, Region, Crep) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ungroup() %>% 
  ggplot(
    # aes(x = fct_reorder(.f=month_abb, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE), 
    #          y = prop_in_depth20_in_hr_bin)) +
    aes(x = month_abb,  y = prop_in_depth20_in_hr_bin, fill = month_abb)) +
  geom_boxplot(notch = T) +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(
    geom="text",
    fun = unique,
    aes(y=stage(n.depid, after_stat = 105),
        label = after_stat(y)), 
    colour = "blue"
  )+
  facet_wrap(Crep~Region, nrow = 3) +
  labs(x = "month_abb")
# day: July and oct low, sep may overlap with oct, Aug and Jun higher and overlap
# crep all the same
# night Aug low, jun sep oct high
ggsave(file.path(comp.plots, paste0("crep20.", "month_abb.facet.crep", ".png")), height = 9, width = 12)

ss %>% group_by(months.grp, Crep) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ungroup() %>% 
  ggplot(
    # aes(x = fct_reorder(.f=months.grp, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE), 
    #          y = prop_in_depth20_in_hr_bin)) +
    aes(x = months.grp,  y = prop_in_depth20_in_hr_bin, fill = months.grp)) +
  geom_boxplot(notch = T) +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(
    geom="text",
    fun = unique,
    aes(y=stage(n.depid, after_stat = 105),
        label = after_stat(y)), 
    colour = "blue"
  )+
  facet_wrap(.~Crep, ncol = 1) +
  labs(x = "months.grp")
# day: sep oct low, jun jul mid, aug high
# crep all overlap
# night Aug low, jun jul spe oct high and overlap
ggsave(file.path(comp.plots, paste0("crep20.", "months.grp.facet.crep", ".png")), height = 9, width = 12)

ss %>% group_by(Region, Crep) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ungroup() %>% 
  ggplot(
    aes(x = fct_reorder(.f=Region, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE),
        y = prop_in_depth20_in_hr_bin, fill = Region)) +
  # aes(x = Region,  y = prop_in_depth20_in_hr_bin, fill = Region)) +
  geom_boxplot(notch = T) +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(
    geom="text",
    fun = unique,
    aes(y=stage(n.depid, after_stat = 105),
        label = after_stat(y)), 
    colour = "blue"
  )+
  facet_wrap(.~Crep, ncol = 1) +
  labs(x = "Region")
# day: east low, then w jdf, then west, then sw
# crep: sw, bit overlap with wjdf, overlaps ejdf, west overlaps ejdf
# night: ejdf high then west and sw, then wjdf lowest, not overlapping
ggsave(file.path(comp.plots, paste0("crep20.", "Region.facet.crep", ".png")), height = 9, width = 12)

ss %>% group_by(RegGrp2, Crep) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ungroup() %>% 
  ggplot(
    aes(x = fct_reorder(.f=RegGrp2, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE),
        y = prop_in_depth20_in_hr_bin, fill = RegGrp2)) +
  # aes(x = RegGrp2,  y = prop_in_depth20_in_hr_bin, fill = RegGrp2)) +
  geom_boxplot(notch = T) +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(
    geom="text",
    fun = unique,
    aes(y=stage(n.depid, after_stat = 105),
        label = after_stat(y)), 
    colour = "blue"
  )+
  facet_wrap(.~Crep, ncol = 1) +
  labs(x = "RegGrp2")
# day: diff
# crep overlaps
# night close, maybe little overlap
ggsave(file.path(comp.plots, paste0("crep20.", "RegGrp2.facet.crep", ".png")), height = 9, width = 12)

################

ss %>% group_by(Region, Crep) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ungroup() %>% 
  ggplot(aes(x = Region,  y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot(notch = T) +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(
    geom="text",
    fun = unique,
    aes(y=stage(n.depid, after_stat = 105),
        label = after_stat(y)), 
    colour = "blue"
  )+
  facet_wrap(.~Crep) +
  labs(x = "Crep")

ggsave(file.path(comp.plots, paste0("crep20.", "Region.facet.crep", ".png")), height = 9, width = 12)

ss %>% group_by(Region, Crep) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ungroup() %>% 
  ggplot(aes(x = Region,  y = prop_in_depth20_in_hr_bin)) +
  geom_boxplot(notch = T) +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(
    geom="text",
    fun = unique,
    aes(y=stage(n.depid, after_stat = 105),
        label = after_stat(y)), 
    colour = "blue"
  )+
  facet_wrap(.~Crep)
ggsave(file.path(comp.plots, paste0("crep20.", "Region.facet.crep", ".png")), height = 9, width = 12)




# tx <- aggregate(cbind(depid, hr_bin)~Crep+Region, ss, n_distinct)
# 
# ss %>% 
#   ggplot(aes(x = Region,  y = prop_in_depth20_in_hr_bin)) +
#   geom_boxplot(notch = T) +
#   geom_text(data = tx, aes(x = Region, y=105,label = depid), colour = "blue")+
#   geom_text(data = tx, aes(x = Region, y=-2,label = hr_bin), colour = "red")+
#   # stat_boxplot(geom = "text", y = 0, label = after_stat(n_distinct(hr_bin))) +
#   facet_wrap(.~Crep)
# ggsave(file.path(comp.plots, paste0("crep20.", "Region", ".png")), height = 9, width = 12)

ss %>% group_by(Region, loc.depid, Crep) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ungroup() %>% 
  ggplot(aes(x = loc.depid,  y = prop_in_depth20_in_hr_bin, fill = Region)) +
  geom_boxplot(notch = F) +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  facet_wrap(Crep~Region, scales = "free_x") +
  theme(axis.text.x = element_text(angle = 45, vjust = 0.5))
ggsave(file.path(comp.plots, paste0("crep20.", "Region.depid.facet.crep", ".png")), height = 9, width = 12)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = fct_reorder(.f=loc.depid, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE), 
                   y = prop_in_depth20_in_hr_bin, fill = Region)) +
  geom_text(data = tx, aes(x = loc.depid, y=-2,label = hr_bin), colour = "red")+
  theme(axis.text = element_text(angle = 45, hjust = 1))
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "depid.col.Region", ".png")), height = 9, width = 12)


ss %>% 
  ggplot() +
  geom_boxplot(aes(x = fct_reorder(.f=loc.depid, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE), 
                   y = prop_in_depth20_in_hr_bin, fill = Region)) +
  geom_text(data = tx, aes(x = loc.depid, y=-2,label = hr_bin), colour = "red")+
  theme(axis.text = element_text(angle = 45, hjust = 1))
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "depid.col.Region", ".png")), height = 9, width = 12)


tx <- aggregate(cbind(depid, hr_bin)~Crep+loc.depid + Region, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = Crep,  y = prop_in_depth20_in_hr_bin, fill = Region)) +
  # geom_text(data = tx, aes(x = Crep, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = Crep, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(Region~loc.depid)
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "loc.split.depid", ".png")), height = 9, width = 12)
# west separate : more time in surface in crep than sw
# sw ok to combine from sww depid  (only day) and swjdf depid (upward trend crep>day>night)
# sw separate months (jun, aug, sep)
# wjdf aug day is higher than night often, oct and sep have lower time in surface in day
# ejdf only one with night, sep, and it is sim to wjdf 
# keep w and e jdf together, separate grouped months

# one panel per deployment, facetted by depid also labelled by loc.short coloured by Region
tx <- aggregate(cbind(depid, hr_bin)~Crep+loc.depid + loc.short, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = Crep,  y = prop_in_depth20_in_hr_bin, fill = Region)) +
  geom_text(data = tx, aes(x = Crep, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(loc.short~loc.depid)
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "loc.short.depid.col.Region", ".png")), height = 9, width = 12)

# ORDERED depid, colour by Region
tx <- aggregate(cbind(depid, hr_bin)~loc.depid, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = fct_reorder(.f=loc.depid, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE), 
                   y = prop_in_depth20_in_hr_bin, fill = Region)) +
  geom_text(data = tx, aes(x = loc.depid, y=-2,label = hr_bin), colour = "red")+
  theme(axis.text = element_text(angle = 45, hjust = 1))
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "depid.col.Region", ".png")), height = 9, width = 12)

# depid, colour by Region, facet crep
# NOT ORDERED
# would prefer them ordered for easier visualization
tx <- aggregate(cbind(depid, hr_bin)~Crep+loc.depid, ss, n_distinct)
ss %>% 
  ggplot() +
  # geom_boxplot(aes(x = loc.depid, 
  geom_boxplot(aes(x = fct_reorder(.f=loc.depid, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE), 
                   y = prop_in_depth20_in_hr_bin, fill = Region)) +
  facet_wrap(.~Crep, ncol = 1, scales = "free_x") +
  geom_text(data = tx, aes(x = loc.depid, y=-2,label = hr_bin), colour = "red")+
  theme(axis.text = element_text(angle = 45, hjust = 1))
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "crep.depid.col.Region", ".png")), height = 9, width = 12)

# ORDERED WITHIN FACETS
# but has new x axis combined label with depid and crep
# ss %>%
#   # drop_na() %>%
#   ggplot() +
#   geom_boxplot(aes(
#     # x = fct_reorder(.f=loc.depid, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE),
#     x = tidytext::reorder_within(loc.depid, prop_in_depth20_in_hr_bin, Crep, .na_rm = TRUE),
#     y = prop_in_depth20_in_hr_bin, fill = Region)) +
#   facet_wrap(.~Crep, ncol = 1, scales = "free_x") +
#   theme(axis.text = element_text(angle = 45, hjust = 1))

# not ORDERED WITHIN FACETS
# ss %>% 
#   mutate(
#     value_order = median(prop_in_depth20_in_hr_bin),
#     .by = c(Crep, loc.depid)
#   ) |>
#   arrange(Crep, value_order, loc.depid) |>
#   mutate(
#     group = interaction(Crep, loc.depid, Region),
#     group = forcats::fct_inorder(group)
#   ) |>
#   ggplot(aes(
#     y = prop_in_depth20_in_hr_bin,
#     fill = Region,
#     x = fct_reorder(loc.depid, prop_in_depth20_in_hr_bin, .fun = median, .na_rm = TRUE),
#     group = group
#   )) +
#   
#   geom_boxplot(alpha = 1) +
#   facet_wrap(~Crep, scales = "free_x") +
#   theme_bw()

# not ORDERED WITHIN FACETS
# ss %>%
#   mutate(
#     value_order = median(prop_in_depth20_in_hr_bin),
#     .by = c(Crep, loc.depid)
#   ) |>
#   arrange(Crep, value_order) |>
#   mutate(
#     group = interaction(Crep, loc.depid),
#     group = forcats::fct_inorder(group)
#   ) |>
#   ggplot(aes(
#     y = prop_in_depth20_in_hr_bin,
#     fill = Region,
#     # x = fct_reorder(loc.depid, prop_in_depth20_in_hr_bin, .fun = median, .na_rm = TRUE),
#     x = loc.depid,
#     group = group
#   )) +
# 
#   geom_boxplot(alpha = 1) +
#   facet_wrap(~Crep, scales = "free_x") +
#   theme_bw()

# this works but the depids aren't aligned
tx <- aggregate(cbind(depid, hr_bin)~Crep+loc.depid + Region, ss, n_distinct)

ss %>% 
  mutate(loc.depid.ordered = paste(Crep, loc.depid, sep="_")) %>% 
  ggplot(aes(x = fct_reorder(loc.depid.ordered, prop_in_depth20_in_hr_bin, median),
             # x = tidytext::reorder_within(loc.depid, prop_in_depth20_in_hr_bin, Crep, median), same result
             y = prop_in_depth20_in_hr_bin, 
             fill = Region))+
  geom_boxplot()+
  # geom_text(data = tx, aes(x = loc.depid, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(~Crep, 
             # can unfree the scales within facet layer so they align closer, but still not quite
             scales='free_x',
             ncol=1) +
  theme(axis.text = element_text(angle = 45, hjust = 1))
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "ordered.by.prop.facet.crep.col.Region", ".png")), height = 9, width = 12)

# need to first add lines for NA's - not sure about this approach
# temp <- ss %>% 
#   group_by(Region, loc.depid, Crep) %>% 
#   summarise(n=n()) %>% ungroup() %>% 
#   pivot_wider(id_cols =c(Region, loc.depid), names_from = Crep, values_from = n) %>% 
#   pivot_longer(cols = c(day, crep, night), names_to = "Crep") %>% 
#   dplyr::select(-value) %>% mutate(extended = "now incl na lines for missing night and crep")
# ss2 <- ss %>% full_join(temp)
# 
# ss3 <- ss %>% 
#   dplyr::select(Region, loc.depid, Crep, prop_in_depth20_in_hr_bin) %>% 
#   mutate(loc.depid = as.character(loc.depid)) %>% 
#   group_by(Crep, loc.depid) %>%
#   mutate(mn=mean(prop_in_depth20_in_hr_bin)) %>% ungroup() %>% 
#   arrange(Crep, mn) %>% 
#   mutate(loc.depid = factor(loc.depid, levels = unique(loc.depid)))
# unique(ss$loc.depid)
# unique(ss3$loc.depid)
# tx <- aggregate(cbind(depid, hr_bin)~loc.depid+Crep, ss, n_distinct)

# facet crep  --  colour by months
ss %>% 
  mutate(loc.depid.ordered = paste(Crep, loc.depid, sep="_")) %>% 
  ggplot(aes(x = fct_reorder(loc.depid.ordered, prop_in_depth20_in_hr_bin, median),
             y = prop_in_depth20_in_hr_bin, 
             fill = month_abb))+
  geom_boxplot()+
  facet_wrap(~Crep, 
             scales='free_x',
             ncol=1) +
  theme(axis.text = element_text(angle = 45, hjust = 1))
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "ordered.by.prop.facet.crep.col.month", ".png")), height = 9, width = 12)

# facet crep --- colour by months grouped
ss %>% 
  mutate(loc.depid.ordered = paste(Crep, loc.depid, sep="_")) %>% 
  ggplot(aes(x = fct_reorder(loc.depid.ordered, prop_in_depth20_in_hr_bin, median),
             y = prop_in_depth20_in_hr_bin, 
             fill = months.grp))+
  geom_boxplot()+
  facet_wrap(~Crep, 
             scales='free_x',
             ncol=1) +
  theme(axis.text = element_text(angle = 45, hjust = 1))
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "ordered.by.prop.facet.crep.col.month.grp", ".png")), height = 9, width = 12)


# facet by crep and Region -- colour months grouped
ss %>% 
  mutate(loc.depid.ordered = paste(Crep, Region, loc.depid, sep="_")) %>% 
  ggplot(aes(x = fct_reorder(loc.depid.ordered, prop_in_depth20_in_hr_bin, median),
             y = prop_in_depth20_in_hr_bin, 
             fill = months.grp))+
  geom_boxplot()+
  facet_wrap(Crep~Region, 
             scales='free_x',
             nrow=3) +
  theme(axis.text = element_text(angle = 45, hjust = 1))
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "ordered.by.prop.facet.crep.splitlon.col.month.grp", ".png")), height = 9, width = 12)

# facet by crep and months grouped -- colour  Region
ss %>% 
  mutate(loc.depid.ordered = paste(Crep, months.grp, loc.depid, sep="_")) %>% 
  ggplot(aes(x = fct_reorder(loc.depid.ordered, prop_in_depth20_in_hr_bin, median),
             y = prop_in_depth20_in_hr_bin, 
             fill = Region))+
  geom_boxplot()+
  facet_wrap(Crep~months.grp, 
             scales='free_x',
             nrow=3) +
  theme(axis.text = element_text(angle = 45, hjust = 1))
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "ordered.by.prop.facet.crep.month.grp.col.splitlon", ".png")), height = 9, width = 12)

#-------------------------------------------------------------------------------

tx <- aggregate(cbind(depid, hr_bin)~Crep+month_abb + loc.split+Region, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = Crep,  y = prop_in_depth20_in_hr_bin, fill = Region)) +
  geom_text(data = tx, aes(x = Crep, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = Crep, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(month_abb~loc.split, nrow = 2)+
  theme(legend.position = "bottom")
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "loc.split.month.Region", ".png")), height = 9, width = 12)

tx <- aggregate(cbind(depid, hr_bin)~Crep+month_abb + RegGrp2, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = Crep,  y = prop_in_depth20_in_hr_bin, fill = month_abb)) +
  geom_text(data = tx, aes(x = Crep, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = Crep, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(RegGrp2~month_abb, nrow = 2)+
  theme(legend.position = "bottom")
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "RegGrp2.month", ".png")), height = 9, width = 12)
# jun and july similar though jun is sw and jul is ejdf
# west is diff than all, but similar to sep wjdf (time at surface dips in day)
# aug sw and ejdf can combine and wjdf - not much diff crep, day night
# sep oct  wjdf dips in day
# probably just do by day vs. night
#-------------------------------------------------------------------------------

ss %>% 
  group_by(RegGrp2, Crep, months.grp) %>% 
  summarise(depids  = length(unique(depid)),
            hr_bins = length(unique(hr_bin)))
# RegGrp2 Crep depids hr_bins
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

tx <- aggregate(cbind(depid, hr_bin)~Crep+months.grp + RegGrp2, ss, n_distinct)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = Crep,  y = prop_in_depth20_in_hr_bin, fill = months.grp)) +
  geom_text(data = tx, aes(x = Crep, y=105,label = depid), colour = "blue")+
  geom_text(data = tx, aes(x = Crep, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(RegGrp2~months.grp, nrow = 2)+
  theme(legend.position = "bottom")
ggsave(file.path(plot.dir.crep20m, paste0("crep20.", "RegGrp2.months.grp", ".png")), height = 9, width = 12)

# loc.months <- ss %>% distinct(depid, area, hr_bin,
#                               # loc.short, depid.short, loc.depid, 
#                               # Region, loc.split,
#                               RegGrp2, months.grp)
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
  group_by(area, RegGrp2, months.grp, depth_bin, depid, mins_depid, Crep) %>%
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
  group_by(area, depth_bin, Crep) %>%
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

# per RegGrp2
mn.mph.p.crep.RegGrp2 <- mn.mph.p.crep.p.dep %>% 
  # filter(!depid == "Mn221017-TDR21") %>% # 92 depid x crep periods
  # group_by(area, RegGrp2, months.grp, depth_bin, depid, mins_depid, Crep) %>%
  group_by(area,RegGrp2, depth_bin, Crep) %>%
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
sum(is.na(mn.mph.p.crep.RegGrp2)) # 18
colSums(is.na(mn.mph.p.crep.RegGrp2)) # all sd and se columns are NA for crep periods that only contain one hr_bin

saveRDS(mn.mph.p.crep.RegGrp2, file.path(dir, "data/processing", paste0("mn.mph.p.crep.RegGrp2", ".rds")))
mn.mph.p.crep.RegGrp2 %>% write.csv(paste0("summary tables/mn.mph.p.crep.RegGrp2",".csv"))

# per months.grp
mn.mph.p.crep.mon.grp <- mn.mph.p.crep.p.dep %>% 
  # filter(!depid == "Mn221017-TDR21") %>% # 92 depid x crep periods
  # group_by(area, RegGrp2, months.grp, depth_bin, depid, mins_depid, Crep) %>%
  group_by(area, months.grp, depth_bin, Crep) %>%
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


# per months.grp x RegGrp2
mn.mph.p.crep.RegGrp2.x.mon.grp <- mn.mph.p.crep.p.dep %>% 
  # filter(!depid == "Mn221017-TDR21") %>% # 92 depid x crep periods
  # group_by(area, RegGrp2, months.grp, depth_bin, depid, mins_depid, Crep) %>%
  group_by(area, RegGrp2, months.grp, depth_bin, Crep) %>%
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
sum(is.na(mn.mph.p.crep.RegGrp2.x.mon.grp)) # 42
colSums(is.na(mn.mph.p.crep.RegGrp2.x.mon.grp)) # 

saveRDS(mn.mph.p.crep.RegGrp2.x.mon.grp, file.path(dir, "data/processing", paste0("mn.mph.p.crep.RegGrp2.x.mon.grp", ".rds")))
mn.mph.p.crep.RegGrp2.x.mon.grp %>% write.csv(paste0("summary tables/mn.mph.p.crep.RegGrp2.x.mon.grp",".csv"))


################################################################################
################################################################################
# 7d. Average amount of time (minutes) in each depth bin in each astro category *** NOT PER DEPID
################################################################################
################################################################################
big.mn.mph.p.crep <- sum.data.ss30 %>%  # 3 x 15
  group_by(area, depth_bin, Crep) %>%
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
# RegGrp2
big.mn.mph.p.crep.RegGrp2 <- sum.data.ss30 %>%  # 9 x 16
  # group_by(area, RegGrp2, months.grp, depth_bin, depid, Crep) %>%
  group_by(area, RegGrp2, depth_bin, Crep) %>%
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
sum(is.na(big.mn.mph.p.crep.RegGrp2)) # 0

saveRDS(big.mn.mph.p.crep.RegGrp2, file.path(dir, "data/processing", paste0("big.mn.mph.p.crep.RegGrp2", ".rds")))
big.mn.mph.p.crep.RegGrp2 %>% write.csv(paste0("summary tables/big.mn.mph.p.crep.RegGrp2",".csv"))
# big.mn.mph.p.crep.RegGrp2 <- readRDS(file.path(dir, "data/processing", paste0("big.mn.mph.p.crep.RegGrp2", ".rds")))

#-------------------------------------------------------------------------------
# months.grp
big.mn.mph.p.crep.mon.grp <- sum.data.ss30 %>%  # 9 x 16
  # group_by(area, RegGrp2, months.grp, depth_bin, depid, Crep) %>%
  group_by(area, months.grp, depth_bin, Crep) %>%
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
# RegGrp2 x months.grp
big.mn.mph.p.crep.loc.data.mon.grp <- sum.data.ss30 %>%  # 9 x 16
  # group_by(area, RegGrp2, months.grp, depth_bin, depid, Crep) %>%
  group_by(area, RegGrp2, months.grp, depth_bin, Crep) %>%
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
# RegGrp2 x months.grp
sum.data.ss30.grps <- sum.data.ss30 %>% 
  mutate(grps = paste(months.grp, RegGrp2, sep = "_"),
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
  group_by(area, grps, months.grp, depth_bin, depid, mins_depid, Crep) %>%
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
  # group_by(area, RegGrp2, months.grp, depth_bin, depid, mins_depid, crep) %>%
  group_by(area, grps, months.grp, depth_bin, Crep) %>%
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


# tx <- aggregate(cbind(mean.prop.hrly.20, depid, grps)~Crep, mn.mph.p.crep.p.dep.final, n_distinct)
tx <- mn.mph.p.crep.p.dep.final %>% group_by(Crep, grps) %>% 
  summarise(depids = length(unique(depid)), hr.bins = sum(n.hr.bins))
tx

mn.mph.p.crep.p.dep.final %>%
  ggplot() +
  geom_boxplot(aes(x = Crep,  y = mean.prop.hrly.20, fill = months.grp)) +
  geom_text(data = tx, aes(x = Crep, y=105,label = depids), colour = "blue")+
  geom_text(data = tx, aes(x = Crep, y=-2,label = hr.bins), colour = "red") +
  facet_wrap(.~grps)+
  ggtitle("Mean +/- sd hourly minutes 20 m or shallower (mean of tag/depid means)", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
ggsave(file.path(plot.dir.crep20m, paste0("prop.20m.crep.final.grps.depid", ".png")), height = 7, width = 10)

# ggplot(data = mn.mph.p.crep.final,
#        aes(x = Crep, y = mn.mn.prop.hrly.20, colour = Crep, fill = Crep)) +
#   geom_col(position = "dodge") +
#   geom_errorbar(aes(ymin = mn.mn.prop.hrly.20 - sd.mn.prop.hrly.20,
#                     ymax = mn.mn.prop.hrly.20 + sd.mn.prop.hrly.20,
#                     group = Crep), position = "dodge") +
#   facet_wrap(.~grps) +
#   theme(axis.text.x = element_text(angle = 45)) +
#   ggtitle("Mean +/- sd hourly minutes 20 m or shallower (mean of mean by depid)", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
# ggsave(file.path(plot.dir.crep20m, paste0("prop.20m.crep.final.grps.depid", ".png")), height = 7, width = 10)

#-------------------------------------------------------------------------------
# 12 m
#-------------------------------------------------------------------------------

plot.dir <- "plots/crep"
plot.dir.crep12m <- file.path(plot.dir, "crep12m")


# tx <- aggregate(cbind(mean.prop.hrly.20, depid, grps)~Crep, mn.mph.p.crep.p.dep.final, n_distinct)
tx <- mn.mph.p.crep.p.dep.final %>% group_by(Crep, grps) %>% 
  summarise(depids = length(unique(depid)), hr.bins = sum(n.hr.bins))
tx

mn.mph.p.crep.p.dep.final %>%
  ggplot() +
  geom_boxplot(aes(x = Crep,  y = mean.prop.hrly.12, fill = months.grp)) +
  geom_text(data = tx, aes(x = Crep, y=105,label = depids), colour = "blue")+
  geom_text(data = tx, aes(x = Crep, y=-2,label = hr.bins), colour = "red") +
  facet_wrap(.~grps)+
  ggtitle("Mean +/- sd hourly minutes 12 m or shallower (mean of tag/depid means)", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
ggsave(file.path(plot.dir.crep12m, paste0("prop.12m.crep.final.grps.depid", ".png")), height = 7, width = 10)

# ggplot(data = mn.mph.p.crep.final,
#        aes(x = Crep, y = mn.mn.prop.hrly.12, colour = Crep, fill = Crep)) +
#   geom_col(position = "dodge") +
#   geom_errorbar(aes(ymin = mn.mn.prop.hrly.12 - sd.mn.prop.hrly.12,
#                     ymax = mn.mn.prop.hrly.12 + sd.mn.prop.hrly.12,
#                     group = Crep), position = "dodge") +
#   facet_wrap(.~grps) +
#   theme(axis.text.x = element_text(angle = 45)) +
#   ggtitle("Mean +/- sd hourly minutes 12 m or shallower (mean of mean by depid)", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
# ggsave(file.path(plot.dir.crep12m, paste0("prop.12m.crep.final.grps.depid", ".png")), height = 7, width = 10)

#-------------------------------------------------------------------------------
# weighted (not by depid)
#-------------------------------------------------------------------------------
big.mn.mph.p.crep.final <- sum.data.ss30.grps %>%  # 9 x 16
  # group_by(area, RegGrp2, months.grp, depth_bin, depid, crep) %>%
  group_by(area, grps, depth_bin, Crep) %>%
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

tx <- sum.data.ss30.grps %>% group_by(Crep, grps) %>% 
  summarise(depids = length(unique(depid)), hr.bins = length(unique(hr_bin)))
tx

sum.data.ss30.grps %>%
  ggplot() +
  geom_boxplot(aes(x = Crep,  y = prop_in_depth20_in_hr_bin, fill = months.grp)) +
  geom_text(data = tx, aes(x = Crep, y=105,label = depids), colour = "blue")+
  geom_text(data = tx, aes(x = Crep, y=-2,label = hr.bins), colour = "red") +
  facet_wrap(.~grps)+
  ggtitle("Mean +/- sd hourly minutes 20 m or shallower (mean of all hr bins)", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
ggsave(file.path(plot.dir.crep20m, paste0("prop.20m.crep.final.grps.overall", ".png")), height = 7, width = 10)

# ggplot(data = big.mn.mph.p.crep.final,
#        aes(x = Crep, y = mean.prop.hrly.20, colour = Crep, fill = Crep)) +
#   geom_col(position = "dodge") +
#   geom_errorbar(aes(ymin = mean.prop.hrly.20 - sd.prop.hrly.20,
#                     ymax = mean.prop.hrly.20 + sd.prop.hrly.20,
#                     group = Crep), position = "dodge") +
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


tx <- sum.data.ss30.grps %>% group_by(Crep, grps) %>% 
  summarise(depids = length(unique(depid)), hr.bins = length(unique(hr_bin)))
tx

sum.data.ss30.grps %>%
  ggplot() +
  geom_boxplot(aes(x = Crep,  y = prop_in_depth12_in_hr_bin, fill = months.grp)) +
  geom_text(data = tx, aes(x = Crep, y=105,label = depids), colour = "blue")+
  geom_text(data = tx, aes(x = Crep, y=-2,label = hr.bins), colour = "red") +
  facet_wrap(.~grps)+
  ggtitle("Mean +/- sd hourly minutes 12 m or shallower (mean of all hr bins)", sub = "Hour bins were designated as crepuscular if > 30 minutes were within crepuscular time")
ggsave(file.path(plot.dir.crep12m, paste0("prop.12m.crep.final.grps.overall", ".png")), height = 7, width = 10)

# ggplot(data = big.mn.mph.p.crep.final,
#        aes(x = Crep, y = mean.prop.hrly.12, colour = Crep, fill = Crep)) +
#   geom_col(position = "dodge") +
#   geom_errorbar(aes(ymin = mean.prop.hrly.12 - sd.prop.hrly.12,
#                     ymax = mean.prop.hrly.12 + sd.prop.hrly.12,
#                     group = Crep), position = "dodge") +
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
  group_by(grps, Crep) %>%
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
