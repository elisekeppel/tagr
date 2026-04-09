# Feb 11 - see one note
# continuing from 2026-jan26-scenarios.R

# - Met with CM
# - Looked at CM's comparison of whale speed between 2 regions and day/night (on CM laptop)
# 	- Looked at corresponding comp of time in shallow depths
# 	- CM's speed comments were that there were two tags in jdf day that impacted the whole mean of that combo vs mean of
#     the other 3 factor combos

# what is the diff bw jdf day and the other three factor combos that brings down the "surface" time in the DAY
# does it make sense to have weighted overall mean - what is driving it, and what's the effect of that

################################################################################
################################################################################
# LOAD DATA
################################################################################
################################################################################

rm(list = ls(all = T))
dir <- "C:/users/keppele/documents/cemore/analysis/ship_strike"
comp.jdf.dir <- file.path("comp.jdf.day.w.other.grps")
# source(file.path(dir, "R/0_Setup.R"))
source(file.path(dir, "R/1_load_data.R"))

################################################################################
################################################################################

# SS CREATED IN 3d.R
# See r helpers ggplot reorder within facet w labels.R

# OVERALL MEAN
# overall mean x night
# overall mean x nt_w_cr

# DEPID MEANS
# depid mean x night
# depid mean x nt_w_cr

# MEAN OF MEANS
# MOM x night
# MOM x nt_w_cr

ss <- readRDS(file.path(dir, "data", paste0("ss.Region", ".rds")))

library(ggh4x)

cols <- c("yellow", "lightblue")
fils <-  c("grey60","pink")

# colour strips 
strip <- strip_themed(
  background_x = elem_list_rect(fill = cols),
  background_y = elem_list_rect(fill = fils))

################################################################################
# 1. Overall mean by Reg Grp 2 and Night
################################################################################
ss %>% group_by(Night, RegGrp2) %>% mutate(n.depid = n_distinct(depid)) %>% ungroup() %>% 
  ggplot(aes(x = RegGrp2,
             y = prop_in_depth20_in_hr_bin, 
             colour = Night, fill = RegGrp2)) +
  scale_colour_manual(values = cols) +
  scale_fill_manual(values = fils) +
  geom_boxplot(show.legend = F, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  # guides(fill = guide_legend(title=NULL, override.aes = list(colour = NA))) +
  facet_grid2(RegGrp2~Night,
              scales='free_x',
              independent = "x", strip = strip) +
  theme(axis.text.x = element_blank()) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.5, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.5, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Overall mean of all depids within factor combination")

ggsave( file.path(dir, comp.jdf.dir, paste0("overall.median.by.reggrp2.night", ".png")), height = 9, width = 12)

# 1 row
ss %>% group_by(Night, RegGrp2) %>% mutate(n.depid = n_distinct(depid)) %>% ungroup() %>% 
  ggplot(aes(x = RegGrp2,
             y = prop_in_depth20_in_hr_bin, 
             colour = Night, fill = RegGrp2)) +
  scale_colour_manual(values = cols) +
  scale_fill_manual(values = fils) +
  geom_boxplot(show.legend = F, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  # guides(fill = guide_legend(title=NULL, override.aes = list(colour = NA))) +
  facet_wrap2(Night~RegGrp2,
              scales='free_x', nrow = 1,
              # independent = "x", 
              strip = strip4) +
  theme(axis.text.x = element_blank()) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.5, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.5, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Overall mean of all depids within factor combination")

ggsave( file.path(dir, comp.jdf.dir, paste0("overall.median.by.reggrp2.night.1row", ".png")), height = 9, width = 12)

################################################################################
# 2. Overall mean by Reg Grp 2 and Night including crep
################################################################################
ss %>% group_by(nt_w_cr, RegGrp2) %>% mutate(n.depid = n_distinct(depid)) %>% ungroup() %>% 
  ggplot(aes(x = RegGrp2, y = prop_in_depth20_in_hr_bin, 
             colour = nt_w_cr, fill = RegGrp2)) +
  scale_colour_manual(values = cols) +
  scale_fill_manual(values = fils) +
  geom_boxplot(show.legend = F, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  # guides(fill = guide_legend(title=NULL, override.aes = list(colour = NA))) +
  facet_grid2(RegGrp2~nt_w_cr,
              scales='free_x',
              independent = "x", strip = strip) +
  theme(axis.text.x = element_blank()) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.5, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.5, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Overall mean of all depids within factor combination - Night with Crep")

ggsave( file.path(dir, comp.jdf.dir, paste0("overall.median.by.reggrp2.nt_w_cr", ".png")), height = 9, width = 12)

# 1 row

ss %>% group_by(nt_w_cr, RegGrp2) %>% mutate(n.depid = n_distinct(depid)) %>% ungroup() %>% 
  ggplot(aes(x = RegGrp2, y = prop_in_depth20_in_hr_bin, 
             colour = nt_w_cr, fill = RegGrp2)) +
  scale_colour_manual(values = cols) +
  scale_fill_manual(values = fils) +
  geom_boxplot(show.legend = F, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  # guides(fill = guide_legend(title=NULL, override.aes = list(colour = NA))) +
  facet_wrap2(nt_w_cr~RegGrp2,
              scales='free_x', nrow = 1,
              # independent = "x", 
              strip = strip4) +
  theme(axis.text.x = element_blank()) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.5, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.5, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Overall mean of all depids within factor combination - Night with Crep")

ggsave( file.path(dir, comp.jdf.dir, paste0("overall.median.by.reggrp2.nt_w_cr.1row", ".png")), height = 9, width = 12)

################################################################################
# 3. Depid mean by Reg Grp 2 and Night
################################################################################
ss %>% # group_by(depid.short, Night, RegGrp2) %>% mutate(n.depid = n_distinct(depid)) %>% ungroup() %>% 
  mutate(depid.short = reorder_within(
    depid.short,
    by = prop_in_depth20_in_hr_bin, 
    within = list(depid.short, RegGrp2, Night),
    fun = median)) %>% 
  ggplot(aes(x = depid.short,
             y = prop_in_depth20_in_hr_bin, 
             colour = Night, fill = RegGrp2)) +
  scale_colour_manual(values = cols) +
  scale_fill_manual(values = fils) +
  geom_boxplot(show.legend = F, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  scale_x_reordered() +  # labs(x = "depid") +
  # guides(fill = guide_legend(override.aes = list(colour = NA)),
  #        colour = guide_legend(title = NULL, override.aes = list(size = 2))) +
  facet_grid2(RegGrp2~Night,
              scales='free_x',
              independent = "x", strip = strip) + 
  theme(axis.text = element_text(angle = 45, hjust = 1)) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 0)),
               color="purple", size =3) + #, hjust = 0.5) +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 0)),
               color="blue", size = 3) + # hjust = -0.1, 
# stat_summary(geom="text",
#              fun = unique,
#              aes(y=stage(n.depid, after_stat = 105),
#                  label = after_stat(y)),
#              colour = "black")
  ggtitle("Depid means of all hr bins within depid x factor combination")

ggsave( file.path(dir, comp.jdf.dir, paste0("depid.median.by.reggrp2.night", ".png")), height = 9, width = 12)

################################################################################
# 4. Depid mean by Reg Grp 2 and nt_w_cr
################################################################################
ss %>% # group_by(depid.short, nt_w_cr, RegGrp2) %>% mutate(n.depid = n_distinct(depid)) %>% ungroup() %>% 
  mutate(depid.short = reorder_within(
    depid.short,
    by = prop_in_depth20_in_hr_bin, 
    within = list(depid.short, RegGrp2, nt_w_cr),
    fun = median)) %>% 
  ggplot(aes(x = depid.short,
             y = prop_in_depth20_in_hr_bin, 
             colour = nt_w_cr, fill = RegGrp2)) +
  scale_colour_manual(values = cols) +
  scale_fill_manual(values = fils) +
  geom_boxplot(show.legend = F, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  scale_x_reordered() +  # labs(x = "depid") +
  # guides(fill = guide_legend(override.aes = list(colour = NA)),
  #        colour = guide_legend(title = NULL, override.aes = list(size = 2))) +
  facet_grid2(RegGrp2~nt_w_cr,
              scales='free_x',
              independent = "x", strip = strip) + 
  theme(axis.text = element_text(angle = 45, hjust = 1)) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 0)),
               color="purple", size =3) + #, hjust = 0.5) +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 0)),
               color="blue", size = 3) + # hjust = -0.1, 
# stat_summary(geom="text",
#              fun = unique,
#              aes(y=stage(n.depid, after_stat = 105),
#                  label = after_stat(y)),
#              colour = "black")
  ggtitle("Depid means of all hr bins within depid x factor combination - Night w crep")

ggsave( file.path(dir, comp.jdf.dir, paste0("depid.median.by.reggrp2.nt_w_cr", ".png")), height = 9, width = 12)

################################################################################
ss %>% 
  ggplot() +
  geom_boxplot(aes(x = fct_reorder(.f=loc.depid, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE), 
                   y = prop_in_depth20_in_hr_bin, fill = RegGrp2)) +
  geom_text(data = tx, aes(x = loc.depid, y=-2,label = hr_bin), colour = "red")+
  theme(axis.text = element_text(angle = 45, hjust = 1), legend.position = "bottom") +
  labs(x = "Depid")
# if(save) ggsave( file.path(dir, comp.plots, paste0("crep20.", "Depid.col.reg2", ".png")), height = 9, width = 12)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = fct_reorder(.f=loc.depid, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE), 
                   y = prop_in_depth20_in_hr_bin, fill = Month)) +
  geom_text(data = tx, aes(x = loc.depid, y=-2,label = hr_bin), colour = "red")+
  theme(axis.text = element_text(angle = 45, hjust = 1), legend.position = "bottom") +
  labs(x = "Depid")
# if(save) ggsave( file.path(dir, comp.plots, paste0("crep20.", "Depid.col.Month", ".png")), height = 9, width = 12)

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = fct_reorder(.f=loc.depid, .x=prop_in_depth20_in_hr_bin, .na_rm = TRUE), 
                   y = prop_in_depth20_in_hr_bin, fill = MonGrp3)) +
  geom_text(data = tx, aes(x = loc.depid, y=-2,label = hr_bin), colour = "red")+
  theme(axis.text = element_text(angle = 45, hjust = 1), legend.position = "bottom") +
  labs(x = "Depid")
# if(save) ggsave( file.path(dir, comp.plots, paste0("crep20.", "Depid.col.MonGrp2", ".png")), height = 9, width = 12)
############################


################################################################################
# 5. MOM mean by Reg Grp 2 and Night
################################################################################

sum.ss <- ss %>% 
  # dplyr::select(depid.short, Night, RegGrp2,
  #               prop_in_depth20_in_hr_bin, mins_hr_bin) %>%
  group_by(Night, RegGrp2) %>%
  mutate(n.depid = n_distinct(depid.short),
         n.hr.bins = n_distinct(hr_bin)) %>% 
  group_by(depid.short, Night, RegGrp2, n.depid, n.hr.bins) %>% 
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin),
            time_on = sum(mins_hr_bin)) %>% 
  arrange(time_on) %>% ungroup()

# sum.ss %>% 
#   mutate(loc.depid.ordered = paste(RegGrp2, Night, sep="_"))%>% 
#   group_by(RegGrp2, Night) %>%
#   ggplot(aes(x = fct_reorder(loc.depid.ordered, mean_by_depid, median)))+
#   geom_boxplot(aes(y = mean_by_depid, fill = Night)) +
#   facet_grid(Night~RegGrp2, scales='free_x') +
#   theme(axis.text = element_blank(),
#         # element_text(angle = 45, hjust = 1), 
#         legend.position = "bottom") +
#   stat_summary(fun = length, geom = "text",
#                aes(y=stage(mean_by_depid, after_stat = 0),
#                    label = after_stat(y)),
#                vjust = -0.5, color="red") +
#   ggtitle("Mean of means of all hr bins within factor combination", "not weighted by depid")

sum.ss %>% #group_by(Night, RegGrp2) %>% mutate(n.hr.bins = n_distinct(depid)) %>% ungroup() %>% 
  ggplot(aes(x = RegGrp2,
             y = mean_by_depid, 
             colour = Night, fill = RegGrp2)) +
  scale_colour_manual(values = cols) +
  scale_fill_manual(values = fils) +
  geom_boxplot(show.legend = F, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  # guides(fill = guide_legend(title=NULL, override.aes = list(colour = NA))) +
  facet_grid2(RegGrp2~Night,
              scales='free_x',
              independent = "x", strip = strip) +
  theme(axis.text.x = element_blank()) +
  geom_text(aes(x=RegGrp2, y = 0, label = n.hr.bins), colour = "red") +
  # stat_summary(fun = length,
  #              geom = "text",
  #              aes(y=stage(n.hr.bins, after_stat = 0),
  #                  label = after_stat(y)),
  #              vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.5, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.5, color="blue") +
  stat_summary(geom="text",
               fun = length,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Mean of means of all hr bins within factor combination", "not weighted by depid")
ggsave( file.path(dir, comp.jdf.dir, paste0("MOM.median.by.reggrp2.night", ".png")), height = 9, width = 12)

# 1 row

sum.ss %>% #group_by(Night, RegGrp2) %>% mutate(n.hr.bins = n_distinct(depid)) %>% ungroup() %>% 
  ggplot(aes(x = RegGrp2,
             y = mean_by_depid, 
             colour = Night, fill = RegGrp2)) +
  scale_colour_manual(values = cols) +
  scale_fill_manual(values = fils) +
  geom_boxplot(show.legend = F, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  # guides(fill = guide_legend(title=NULL, override.aes = list(colour = NA))) +
  facet_wrap2(Night~RegGrp2,
              scales='free_x', nrow = 1,
              # independent = "x",
              strip = strip4) +
  theme(axis.text.x = element_blank()) +
  geom_text(aes(x=RegGrp2, y = 0, label = n.hr.bins), colour = "red") +
  # stat_summary(fun = length,
  #              geom = "text",
  #              aes(y=stage(n.hr.bins, after_stat = 0),
  #                  label = after_stat(y)),
  #              vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.5, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.5, color="blue") +
  stat_summary(geom="text",
               fun = length,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Mean of means of all hr bins within factor combination", "not weighted by depid")
ggsave( file.path(dir, comp.jdf.dir, paste0("MOM.median.by.reggrp2.night.1row", ".png")), height = 9, width = 12)

################################################################################
# 6. MOM : Overall mean by Reg Grp 2 and Night incl crep
################################################################################

sum.ss.nt.cr <- ss %>% 
  # dplyr::select(depid.short, nt_w_cr, RegGrp2,
  #               prop_in_depth20_in_hr_bin, mins_hr_bin) %>%
  group_by(nt_w_cr, RegGrp2) %>% 
  mutate(n.depid = n_distinct(depid.short),
         n.hr.bins = n_distinct(hr_bin)) %>% 
  group_by(depid.short, nt_w_cr, RegGrp2, n.depid, n.hr.bins) %>% 
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin),
            time_on = sum(mins_hr_bin)) %>% 
  arrange(time_on)

sum.ss.nt.cr %>% #group_by(nt_w_cr, RegGrp2) %>% mutate(n.depid = n_distinct(depid)) %>% ungroup() %>% 
  ggplot(aes(x = RegGrp2,
             y = mean_by_depid, 
             colour = nt_w_cr, fill = RegGrp2)) +
  scale_colour_manual(values = cols) +
  scale_fill_manual(values = fils) +
  geom_boxplot(show.legend = F, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  # guides(fill = guide_legend(title=NULL, override.aes = list(colour = NA))) +
  facet_grid2(RegGrp2~nt_w_cr,
              scales='free_x',
              independent = "x", strip = strip) +
  theme(axis.text.x = element_blank()) +
  geom_text(aes(x=RegGrp2, y = 0, label = n.hr.bins), colour = "red") +
  # stat_summary(fun = length,
  #              geom = "text",
  #              aes(y=stage(mean_by_depid, after_stat = 0),
  #                  label = after_stat(y)),
  #              vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.5, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.5, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Mean of means of all hr bins within factor combination - Night incl Crep", "not weighted by depid")

ggsave( file.path(dir, comp.jdf.dir, paste0("MOM.median.by.reggrp2.nt_w_cr", ".png")), height = 9, width = 12)

# 1 row

sum.ss.nt.cr %>% #group_by(nt_w_cr, RegGrp2) %>% mutate(n.depid = n_distinct(depid)) %>% ungroup() %>% 
  ggplot(aes(x = RegGrp2,
             y = mean_by_depid, 
             colour = nt_w_cr, fill = RegGrp2)) +
  scale_colour_manual(values = cols) +
  scale_fill_manual(values = fils) +
  geom_boxplot(show.legend = F, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_wrap2(nt_w_cr~RegGrp2,
              scales='free_x', nrow = 1,
              # independent = "x", 
              strip = strip4) +
  theme(axis.text.x = element_blank()) +
  geom_text(aes(x=RegGrp2, y = 0, label = n.hr.bins), colour = "red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.5, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.5, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Mean of means of all hr bins within factor combination - Night incl Crep", "not weighted by depid")

ggsave( file.path(dir, comp.jdf.dir, paste0("MOM.median.by.reggrp2.nt_w_cr.1row", ".png")), height = 9, width = 12)


################################################################################
# what is the diff bw jdf day and the other three factor combos that brings down the "surface" time in the DAY
# does it make sense to have weighted overall mean - what is driving it, and what's the effect of that
sample.size.night <- ss %>% 
  dplyr::select(depid, RegGrp2, Night, hr_bin) %>%
  group_by(RegGrp2, Night) %>%
  summarise(n_distinct(depid), n_distinct(hr_bin)) %>% print(n="all")
# RegGrp2 Night `n_distinct(depid)` `n_distinct(hr_bin)`
# 1 sw_w    day                    13                  243
# 2 sw_w    night                   7                   71
# 3 jdf     day                    25                  402
# 4 jdf     night                  10                  162
write.csv(sample.size.night, "summary tables/sample.size.night.csv", row.names = F)

sample.size.nt_w_cr <- ss %>% 
  dplyr::select(depid, RegGrp2, hr_bin, nt_w_cr) %>%
  group_by(RegGrp2, nt_w_cr) %>%
  summarise(n_distinct(depid), n_distinct(hr_bin)) %>% print(n="all")
# RegGrp2 nt_w_cr `n_distinct(depid)` `n_distinct(hr_bin)`
# 1 sw_w    day                      13                  205
# 2 sw_w    night                     7                  109
# 3 jdf     day                      25                  354
# 4 jdf     night                    15                  210
write.csv(sample.size.nt_w_cr, "summary tables/sample.size.nt_w_cr.csv", row.names = F)

ss %>% 
  group_by(RegGrp2, Night) %>% mutate(n.depid = n_distinct(depid.short)) %>% 
  ggplot(aes(x = RegGrp2, y = prop_in_depth20_in_hr_bin,
             fill = RegGrp2))+
  geom_boxplot() +
  facet_grid(RegGrp2~Night, scales='free_x') +
  theme(legend.position = "bottom") 


sum.grp2 <- ss %>% dplyr::select(
  depid.short, 
  Night, RegGrp2, MonGrp3,
  prop_in_depth20_in_hr_bin, mins_hr_bin) %>%
  # filter(depid %in% c("Mn210823-TDR20", "Mn210823-TDR22")
  group_by(depid.short, Night, RegGrp2, MonGrp3) %>% 
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin),
            time_on = sum(mins_hr_bin)) %>% 
  mutate_if(is.numeric, round, digits = 1) %>% 
  arrange() %>% ungroup()

sum.grp2 %>% 
  filter(RegGrp2 == "jdf", Night == "day", ) %>% 
  ggplot() +
  geom_point(aes(x = time_on, y = mean_by_depid, colour = MonGrp3))
ggsave("plots/examine aug jdf lower day prop/overall mean.png")

################################################################################
################################################################################
# B. try incl month grp 3
################################################################################
################################################################################

################################################################################
# 1b. Overall mean by Reg Grp 2 and Night, col by mon
################################################################################
ss %>% 
  group_by(Night, RegGrp2, MonGrp3) %>%
  mutate(n.depid = n_distinct(depid)) %>% ungroup() %>% 
  ggplot(aes(x = MonGrp3,
             y = prop_in_depth20_in_hr_bin, 
             fill = MonGrp3,
             colour = Night)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_grid2(RegGrp2~Night,
              scales='free_x',
              independent = "x", strip = strip) +
  theme(axis.text.x = element_blank()) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.1, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Overall median of all depids within factor combination within mongrp3")

ggsave( file.path(dir, comp.jdf.dir, paste0("overall.median.by.reggrp2.night.col.mongrp3", ".png")), height = 9, width = 12)

# 1 row
ss %>% group_by(Night, RegGrp2, MonGrp3) %>% mutate(n.depid = n_distinct(depid)) %>% ungroup() %>% 
  ggplot(aes(x = MonGrp3, y = prop_in_depth20_in_hr_bin, fill = MonGrp3, colour = Night)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_wrap2(Night~RegGrp2, # facet_grid2
              scales='free_x', nrow = 1, # independent = "x",
              strip = strip4) +
  theme(axis.text.x = element_blank()) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.1, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Overall median of all depids within factor combination within mongrp3")

ggsave(file.path(dir, comp.jdf.dir, paste0("overall.median.by.reggrp2.night.col.mongrp3.1row", ".png")), height = 9, width = 12)

################################################################################
# 2b. Overall mean by Reg Grp 2 and nt_w_cr, col by mon
################################################################################
ss %>% 
  group_by(nt_w_cr, RegGrp2, MonGrp3) %>%
  mutate(n.depid = n_distinct(depid)) %>% ungroup() %>% 
  ggplot(aes(x = MonGrp3,
             y = prop_in_depth20_in_hr_bin, 
             fill = MonGrp3,
             colour = nt_w_cr)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_grid2(RegGrp2~nt_w_cr,
              scales='free_x',
              independent = "x", strip = strip) +
  theme(axis.text.x = element_blank()) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.1, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Overall median of all depids within factor combination within mongrp3",
          "Night w Crep")

ggsave( file.path(dir, comp.jdf.dir, paste0("overall.median.by.reggrp2.nt_w_cr.col.mongrp3", ".png")), height = 9, width = 12)

# 1 row
ss %>% group_by(nt_w_cr, RegGrp2, MonGrp3) %>% mutate(n.depid = n_distinct(depid)) %>% ungroup() %>% 
  ggplot(aes(x = MonGrp3, y = prop_in_depth20_in_hr_bin, fill = MonGrp3, colour = nt_w_cr)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_wrap2(nt_w_cr~RegGrp2, # facet_grid2
              scales='free_x', nrow = 1, # independent = "x",
              strip = strip4) +
  theme(axis.text.x = element_blank()) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.1, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Overall median of all depids within factor combination within mongrp3")

ggsave(file.path(dir, comp.jdf.dir, paste0("overall.median.by.reggrp2.nt_w_cr.col.mongrp3.1row", ".png")), height = 9, width = 12)


################################################################################
# 3b. Depid mean by Reg Grp 2 and Night w col by mongrp3, col by mon
################################################################################
ss %>% group_by(depid.short, Night, RegGrp2, MonGrp3) %>% mutate(n.depid = n_distinct(depid)) %>% ungroup() %>% 
  mutate(depid.short = reorder_within(
    depid.short,
    by = prop_in_depth20_in_hr_bin, 
    within = list(depid.short, RegGrp2, Night, MonGrp3),
    fun = median)) %>% 
  ggplot(aes(x = depid.short,
             y = prop_in_depth20_in_hr_bin, 
             colour = Night, fill = MonGrp3)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  scale_x_reordered() +  # labs(x = "depid") +
  # guides(fill = guide_legend(override.aes = list(colour = NA)),
  #        colour = guide_legend(title = NULL, override.aes = list(size = 2))) +
  facet_grid2(RegGrp2~Night,
              scales='free_x',
              independent = "x", strip = strip) + 
  theme(axis.text = element_text(angle = 45, hjust = 1)) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 0)),
               color="purple", size =3) + #, hjust = 0.5) +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 0)),
               color="blue", size = 3) + # hjust = -0.1, 
  # stat_summary(geom="text",
  #              fun = unique,
  #              aes(y=stage(n.depid, after_stat = 105),
  #                  label = after_stat(y)),
  #              colour = "black")
  ggtitle("Depid means of all hr bins within depid x factor combination within mongrp3")

ggsave( file.path(dir, comp.jdf.dir, paste0("depid.median.by.reggrp2.night.col.mongrp3", ".png")), height = 9, width = 12)

################################################################################
# 4b. Depid mean by Reg Grp 2 and nt_w_cr w col by mongrp3
################################################################################
ss %>% group_by(depid.short, nt_w_cr, RegGrp2, MonGrp3) %>% mutate(n.depid = n_distinct(depid)) %>% ungroup() %>% 
  mutate(depid.short = reorder_within(
    depid.short,
    by = prop_in_depth20_in_hr_bin, 
    within = list(depid.short, RegGrp2, nt_w_cr, MonGrp3),
    fun = median)) %>% 
  ggplot(aes(x = depid.short,
             y = prop_in_depth20_in_hr_bin, 
             colour = nt_w_cr, fill = MonGrp3)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  scale_x_reordered() +  # labs(x = "depid") +
  # guides(fill = guide_legend(override.aes = list(colour = NA)),
  #        colour = guide_legend(title = NULL, override.aes = list(size = 2))) +
  facet_grid2(RegGrp2~nt_w_cr,
              scales='free_x',
              independent = "x", strip = strip) + 
  theme(axis.text = element_text(angle = 45, hjust = 1)) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 0)),
               color="purple", size =3) + #, hjust = 0.5) +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 0)),
               color="blue", size = 3) + # hjust = -0.1, 
  ggtitle("Depid means of all hr bins within depid x factor combination within mongrp3",
          "Night w Crep")

ggsave( file.path(dir, comp.jdf.dir, paste0("depid.median.by.reggrp2.nt_w_cr.col.mongrp3", ".png")), height = 9, width = 12)

################################################################################
# 5b. MOM mean by Reg Grp 2 and Night, col by mon
################################################################################

sum.ss.mon <- ss %>% 
  group_by(Night, RegGrp2, MonGrp3) %>%
  mutate(n.depid = n_distinct(depid.short),
         n.hr.bins = n_distinct(hr_bin)) %>% 
  group_by(depid.short, Night, RegGrp2, MonGrp3, n.depid, n.hr.bins) %>% 
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin),
            time_on = sum(mins_hr_bin)) %>% 
  arrange(time_on)

sum.ss.mon %>% group_by(Night, RegGrp2, MonGrp3) %>% mutate(n.depid = n_distinct(depid.short)) %>% ungroup() %>% 
  ggplot(aes(x = MonGrp3,
             y = mean_by_depid, 
             colour = Night, fill = MonGrp3)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_grid2(RegGrp2~Night,
              scales='free_x',
              independent = "x", strip = strip) +
  theme(axis.text.x = element_blank()) +
  geom_text(aes(x=MonGrp3, y = 0, label = n.hr.bins), colour = "red") +
  # stat_summary(fun = length,
  #              geom = "text",
  #              aes(y=stage(mean_by_depid, after_stat = 0),
  #                  label = after_stat(y)),
  #              vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.1, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.1, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Mean of means of all hr bins within factor combination and mongrp3", "not weighted by depid")
ggsave( file.path(dir, comp.jdf.dir, paste0("MOM.median.by.reggrp2.night.col.mongrp3", ".png")), height = 9, width = 12)

#1row

sum.ss.mon %>% group_by(Night, RegGrp2, MonGrp3) %>% mutate(n.depid = n_distinct(depid.short)) %>% ungroup() %>% 
  ggplot(aes(x = MonGrp3,
             y = mean_by_depid, 
             colour = Night, fill = MonGrp3)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_wrap2(Night~RegGrp2,
              scales='free_x',nrow = 1,
              # independent = "x",
              strip = strip4) +
  theme(axis.text.x = element_blank()) +
  geom_text(aes(x=MonGrp3, y = 0, label = n.hr.bins), colour = "red") +
  # stat_summary(fun = length,
  #              geom = "text",
  #              aes(y=stage(mean_by_depid, after_stat = 0),
  #                  label = after_stat(y)),
  #              vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.1, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.1, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Mean of means of all hr bins within factor combination and mongrp3", "not weighted by depid")
ggsave( file.path(dir, comp.jdf.dir, paste0("MOM.median.by.reggrp2.night.col.mongrp3.1row", ".png")), height = 9, width = 12)

################################################################################
# 6b. MOM mean by Reg Grp 2 and nt_w_cr, col by mon
################################################################################

sum.ss.nt.cr.mon <- ss %>% 
  # dplyr::select(depid.short, nt_w_cr, RegGrp2,
  #               prop_in_depth20_in_hr_bin, mins_hr_bin) %>%
  group_by(nt_w_cr, RegGrp2, MonGrp3) %>%
  mutate(n.depid = n_distinct(depid.short),
         n.hr.bins = n_distinct(hr_bin)) %>% 
  group_by(depid.short, nt_w_cr, RegGrp2, MonGrp3, n.depid, n.hr.bins) %>% 
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin),
            time_on = sum(mins_hr_bin)) %>% 
  arrange(time_on)

sum.ss.nt.cr.mon %>% group_by(nt_w_cr, RegGrp2, MonGrp3) %>% mutate(n.depid = n_distinct(depid.short)) %>% ungroup() %>% 
  ggplot(aes(x = MonGrp3,
             y = mean_by_depid, 
             colour = nt_w_cr, fill = MonGrp3)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_grid2(RegGrp2~nt_w_cr,
              scales='free_x',
              independent = "x", strip = strip) +
  theme(axis.text.x = element_blank()) +
  geom_text(aes(x=MonGrp3, y = 0, label = n.hr.bins), colour = "red") +
  # stat_summary(fun = length,
  #              geom = "text",
  #              aes(y=stage(mean_by_depid, after_stat = 0),
  #                  label = after_stat(y)),
  #              vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.1, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.1, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Mean of means of all hr bins within factor combination and mongrp3", "not weighted by depid - Night w Crep")
ggsave( file.path(dir, comp.jdf.dir, paste0("MOM.median.by.reggrp2.nt_w_cr.col.mongrp3", ".png")), height = 9, width = 12)

# 1 row

sum.ss.nt.cr.mon %>% group_by(nt_w_cr, RegGrp2, MonGrp3) %>% mutate(n.depid = n_distinct(depid.short)) %>% ungroup() %>% 
  ggplot(aes(x = MonGrp3,
             y = mean_by_depid, 
             colour = nt_w_cr, fill = MonGrp3)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_wrap2(nt_w_cr~RegGrp2,
              scales='free_x', nrow = 1,
              # independent = "x",
              strip = strip4) +
  theme(axis.text.x = element_blank()) +
  geom_text(aes(x=MonGrp3, y = 0, label = n.hr.bins), colour = "red") +
  # stat_summary(fun = length,
  #              geom = "text",
  #              aes(y=stage(mean_by_depid, after_stat = 0),
  #                  label = after_stat(y)),
  #              vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.1, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.1, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Mean of means of all hr bins within factor combination and mongrp3", "not weighted by depid - Night w Crep")
ggsave( file.path(dir, comp.jdf.dir, paste0("MOM.median.by.reggrp2.nt_w_cr.col.mongrp3.1row", ".png")), height = 9, width = 12)

################################################################################
################################################################################
# try incl month 2 grp
################################################################################
################################################################################

################################################################################
# 1b2. Overall mean by Reg Grp 2 and Night, col by mon
################################################################################
ss %>% 
  group_by(Night, RegGrp2, MonGrp2) %>%
  mutate(n.depid = n_distinct(depid)) %>% ungroup() %>% 
  ggplot(aes(x = MonGrp2,
             y = prop_in_depth20_in_hr_bin, 
             fill = MonGrp2,
             colour = Night)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_grid2(RegGrp2~Night,
              scales='free_x',
              independent = "x", strip = strip) +
  theme(axis.text.x = element_blank()) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.1, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Overall median of all depids within factor combination within MonGrp2")

ggsave( file.path(dir, comp.jdf.dir, "col.mongrp2", paste0("overall.median.by.reggrp2.night.col.MonGrp2", ".png")), height = 9, width = 12)

# 1 row
ss %>% 
  group_by(Night, RegGrp2, MonGrp2) %>%
  mutate(n.depid = n_distinct(depid)) %>% ungroup() %>% 
  ggplot(aes(x = MonGrp2,
             y = prop_in_depth20_in_hr_bin, 
             fill = MonGrp2,
             colour = Night)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_wrap2(Night~RegGrp2,
              scales='free_x', nrow = 1,
              # independent = "x",
              strip = strip4) +
  theme(axis.text.x = element_blank()) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.1, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Overall median of all depids within factor combination within MonGrp2")

ggsave( file.path(dir, comp.jdf.dir, "col.mongrp2", paste0("overall.median.by.reggrp2.night.col.MonGrp2.1row", ".png")), height = 9, width = 12)

################################################################################
# 2b2. Overall mean by Reg Grp 2 and nt_w_cr, col by mon
################################################################################
ss %>% 
  group_by(nt_w_cr, RegGrp2, MonGrp2) %>%
  mutate(n.depid = n_distinct(depid)) %>% ungroup() %>% 
  ggplot(aes(x = MonGrp2,
             y = prop_in_depth20_in_hr_bin, 
             fill = MonGrp2,
             colour = nt_w_cr)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_grid2(RegGrp2~nt_w_cr,
              scales='free_x',
              independent = "x", strip = strip) +
  theme(axis.text.x = element_blank()) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.1, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Overall median of all depids within factor combination within MonGrp2",
          "Night w Crep")

ggsave( file.path(dir, comp.jdf.dir, "col.mongrp2", paste0("overall.median.by.reggrp2.nt_w_cr.col.MonGrp2", ".png")), height = 9, width = 12)

# 1 row
ss %>% 
  group_by(nt_w_cr, RegGrp2, MonGrp2) %>%
  mutate(n.depid = n_distinct(depid)) %>% ungroup() %>% 
  ggplot(aes(x = MonGrp2,
             y = prop_in_depth20_in_hr_bin, 
             fill = MonGrp2,
             colour = nt_w_cr)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_wrap2(nt_w_cr~RegGrp2,
              scales='free_x', nrow = 1,
              # independent = "x",
              strip = strip4) +
  theme(axis.text.x = element_blank()) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.1, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Overall median of all depids within factor combination within MonGrp2",
          "Night w Crep")

ggsave( file.path(dir, comp.jdf.dir, "col.mongrp2", paste0("overall.median.by.reggrp2.nt_w_cr.col.MonGrp2.1row", ".png")), height = 9, width = 12)


################################################################################
# 3b2. Depid mean by Reg Grp 2 and Night w col by MonGrp2, col by mon
################################################################################
ss %>% group_by(depid.short, Night, RegGrp2, MonGrp2) %>% mutate(n.depid = n_distinct(depid)) %>% ungroup() %>% 
  mutate(depid.short = reorder_within(
    depid.short,
    by = prop_in_depth20_in_hr_bin, 
    within = list(depid.short, RegGrp2, Night, MonGrp2),
    fun = median)) %>% 
  ggplot(aes(x = depid.short,
             y = prop_in_depth20_in_hr_bin, 
             colour = Night, fill = MonGrp2)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  scale_x_reordered() +  # labs(x = "depid") +
  # guides(fill = guide_legend(override.aes = list(colour = NA)),
  #        colour = guide_legend(title = NULL, override.aes = list(size = 2))) +
  facet_grid2(RegGrp2~Night,
              scales='free_x',
              independent = "x", strip = strip) + 
  theme(axis.text = element_text(angle = 45, hjust = 1)) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 0)),
               color="purple", size =3) + #, hjust = 0.5) +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 0)),
               color="blue", size = 3) + # hjust = -0.1, 
  # stat_summary(geom="text",
  #              fun = unique,
  #              aes(y=stage(n.depid, after_stat = 105),
  #                  label = after_stat(y)),
  #              colour = "black")
  ggtitle("Depid means of all hr bins within depid x factor combination within MonGrp2")

ggsave( file.path(dir, comp.jdf.dir,  "col.mongrp2", paste0("depid.median.by.reggrp2.night.col.MonGrp2", ".png")), height = 9, width = 12)

################################################################################
# 4b2. Depid mean by Reg Grp 2 and nt_w_cr w col by MonGrp2
################################################################################
ss %>% group_by(depid.short, nt_w_cr, RegGrp2, MonGrp2) %>% mutate(n.depid = n_distinct(depid)) %>% ungroup() %>% 
  mutate(depid.short = reorder_within(
    depid.short,
    by = prop_in_depth20_in_hr_bin, 
    within = list(depid.short, RegGrp2, nt_w_cr, MonGrp2),
    fun = median)) %>% 
  ggplot(aes(x = depid.short,
             y = prop_in_depth20_in_hr_bin, 
             colour = nt_w_cr, fill = MonGrp2)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  scale_x_reordered() +  # labs(x = "depid") +
  # guides(fill = guide_legend(override.aes = list(colour = NA)),
  #        colour = guide_legend(title = NULL, override.aes = list(size = 2))) +
  facet_grid2(RegGrp2~nt_w_cr,
              scales='free_x',
              independent = "x", strip = strip) + 
  theme(axis.text = element_text(angle = 45, hjust = 1)) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 0)),
               color="purple", size =3) + #, hjust = 0.5) +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 0)),
               color="blue", size = 3) + # hjust = -0.1, 
  ggtitle("Depid means of all hr bins within depid x factor combination within MonGrp2",
          "Night w Crep")

ggsave( file.path(dir, comp.jdf.dir, "col.mongrp2", paste0("depid.median.by.reggrp2.nt_w_cr.col.MonGrp2", ".png")), height = 9, width = 12)

################################################################################
# 5b2. MOM mean by Reg Grp 2 and Night, col by mon
################################################################################

sum.ss.mon <- ss %>% 
  group_by(Night, RegGrp2, MonGrp2) %>%
  mutate(n.depid = n_distinct(depid.short),
         n.hr.bins = n_distinct(hr_bin)) %>% 
  group_by(depid.short, Night, RegGrp2, MonGrp2, n.depid, n.hr.bins) %>% 
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin),
            time_on = sum(mins_hr_bin)) %>% 
  arrange(time_on)

sum.ss.mon %>% group_by(Night, RegGrp2, MonGrp2) %>% mutate(n.depid = n_distinct(depid.short)) %>% ungroup() %>% 
  ggplot(aes(x = MonGrp2,
             y = mean_by_depid, 
             colour = Night, fill = MonGrp2)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_grid2(RegGrp2~Night,
              scales='free_x',
              independent = "x", strip = strip) +
  theme(axis.text.x = element_blank()) +
  geom_text(aes(x=MonGrp2, y = 0, label = n.hr.bins), colour = "red") +
  # stat_summary(fun = length,
  #              geom = "text",
  #              aes(y=stage(mean_by_depid, after_stat = 0),
  #                  label = after_stat(y)),
  #              vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.1, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.1, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Mean of means of all hr bins within factor combination and MonGrp2", "not weighted by depid")
ggsave( file.path(dir, comp.jdf.dir, "col.mongrp2", paste0("MOM.median.by.reggrp2.night.col.MonGrp2", ".png")), height = 9, width = 12)

# 1 row
sum.ss.mon %>% group_by(Night, RegGrp2, MonGrp2) %>% mutate(n.depid = n_distinct(depid.short)) %>% ungroup() %>% 
  ggplot(aes(x = MonGrp2,
             y = mean_by_depid, 
             colour = Night, fill = MonGrp2)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_wrap2(Night~RegGrp2,
              scales='free_x', nrow = 1,
              # independent = "x", 
              strip = strip4) +
  theme(axis.text.x = element_blank()) +
  geom_text(aes(x=MonGrp2, y = 0, label = n.hr.bins), colour = "red") +
  # stat_summary(fun = length,
  #              geom = "text",
  #              aes(y=stage(mean_by_depid, after_stat = 0),
  #                  label = after_stat(y)),
  #              vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.1, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.1, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Mean of means of all hr bins within factor combination and MonGrp2", "not weighted by depid")
ggsave( file.path(dir, comp.jdf.dir, "col.mongrp2", paste0("MOM.median.by.reggrp2.night.col.MonGrp2.1row", ".png")), height = 9, width = 12)


################################################################################
# 6b2. MOM mean by Reg Grp 2 and nt_w_cr, col by mon
################################################################################

sum.ss.nt.cr.mon <- ss %>% 
  # dplyr::select(depid.short, nt_w_cr, RegGrp2,
  #               prop_in_depth20_in_hr_bin, mins_hr_bin) %>%
  group_by(nt_w_cr, RegGrp2, MonGrp2) %>%
  mutate(n.depid = n_distinct(depid.short),
         n.hr.bins = n_distinct(hr_bin)) %>% 
  group_by(depid.short, nt_w_cr, RegGrp2, MonGrp2, n.depid, n.hr.bins) %>% 
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin),
            time_on = sum(mins_hr_bin)) %>% 
  arrange(time_on)

sum.ss.nt.cr.mon %>% group_by(nt_w_cr, RegGrp2, MonGrp2) %>% mutate(n.depid = n_distinct(depid.short)) %>% ungroup() %>% 
  ggplot(aes(x = MonGrp2,
             y = mean_by_depid, 
             colour = nt_w_cr, fill = MonGrp2)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_grid2(RegGrp2~nt_w_cr,
              scales='free_x',
              independent = "x", strip = strip) +
  theme(axis.text.x = element_blank()) +
  geom_text(aes(x=MonGrp2, y = 0, label = n.hr.bins), colour = "red") +
  # stat_summary(fun = length,
  #              geom = "text",
  #              aes(y=stage(mean_by_depid, after_stat = 0),
  #                  label = after_stat(y)),
  #              vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.1, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.1, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Mean of means of all hr bins within factor combination and MonGrp2", "not weighted by depid - Night w Crep")
ggsave( file.path(dir, comp.jdf.dir, "col.mongrp2", paste0("MOM.median.by.reggrp2.nt_w_cr.col.MonGrp2", ".png")), height = 9, width = 12)

# 1 row
sum.ss.nt.cr.mon <- ss %>% 
  # dplyr::select(depid.short, nt_w_cr, RegGrp2,
  #               prop_in_depth20_in_hr_bin, mins_hr_bin) %>%
  group_by(nt_w_cr, RegGrp2, MonGrp2) %>%
  mutate(n.depid = n_distinct(depid.short),
         n.hr.bins = n_distinct(hr_bin)) %>% 
  group_by(depid.short, nt_w_cr, RegGrp2, MonGrp2, n.depid, n.hr.bins) %>% 
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin),
            time_on = sum(mins_hr_bin)) %>% 
  arrange(time_on)

sum.ss.nt.cr.mon %>% group_by(nt_w_cr, RegGrp2, MonGrp2) %>% mutate(n.depid = n_distinct(depid.short)) %>% ungroup() %>% 
  ggplot(aes(x = MonGrp2,
             y = mean_by_depid, 
             colour = nt_w_cr, fill = MonGrp2)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_wrap2(nt_w_cr~RegGrp2,
              scales='free_x', nrow = 1,
              # independent = "x", 
              strip = strip4) +
  theme(axis.text.x = element_blank()) +
  geom_text(aes(x=MonGrp2, y = 0, label = n.hr.bins), colour = "red") +
  # stat_summary(fun = length,
  #              geom = "text",
  #              aes(y=stage(mean_by_depid, after_stat = 0),
  #                  label = after_stat(y)),
  #              vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.1, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.1, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Mean of means of all hr bins within factor combination and MonGrp2", "not weighted by depid - Night w Crep")
ggsave( file.path(dir, comp.jdf.dir, "col.mongrp2", paste0("MOM.median.by.reggrp2.nt_w_cr.col.MonGrp2.1row", ".png")), height = 9, width = 12)


################################################################################
################################################################################
# C. try depid x date
################################################################################
################################################################################

################################################################################
# 3c. Depid x ***DATE*** mean by Reg Grp 2 and Night w col by mongrp3, col by mon
################################################################################
ss$day <- day(ss$date)
ss %>% 
  mutate(depid.day = paste(depid.short, day)) %>% 
  # group_by(depid.day, Night, RegGrp2, MonGrp3) %>% mutate(n.day = n_distinct(depid)) %>% ungroup() %>% 
  mutate(depid.day = reorder_within(
    depid.day,
    by = prop_in_depth20_in_hr_bin, 
    within = list(depid.day, RegGrp2, Night, MonGrp3),
    fun = median)) %>% 
  ggplot(aes(x = depid.day,
             y = prop_in_depth20_in_hr_bin, 
             colour = Night, fill = MonGrp3)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  scale_x_reordered() +  # labs(x = "depid") +
  # guides(fill = guide_legend(override.aes = list(colour = NA)),
  #        colour = guide_legend(title = NULL, override.aes = list(size = 2))) +
  facet_grid2(RegGrp2~Night,
              scales='free_x',
              independent = "x", strip = strip) + 
  theme(axis.text = element_text(angle = 45, hjust = 1)) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 0)),
               color="purple", size =3) + #, hjust = 0.5) +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 0)),
               color="blue", size = 3) + # hjust = -0.1, 
  ggtitle("Depid x DAY means of all hr bins within depid x day x factor combination within mongrp3")

ggsave(file.path(dir, comp.jdf.dir, paste0("depid.DAY.median.by.reggrp2.night.col.mongrp3", ".png")), height = 9, width = 12)

################################################################################
# 4c. Depid mean by Reg Grp 2 and nt_w_cr w col by mongrp3
################################################################################
ss %>% 
  mutate(depid.day = paste(depid.short, day)) %>% 
  group_by(depid.day, nt_w_cr, RegGrp2, MonGrp3) %>% mutate(n.depid = n_distinct(depid)) %>% ungroup() %>% 
  mutate(depid.day = reorder_within(
    depid.day,
    by = prop_in_depth20_in_hr_bin, 
    within = list(depid.day, RegGrp2, nt_w_cr, MonGrp3),
    fun = median)) %>% 
  ggplot(aes(x = depid.day,
             y = prop_in_depth20_in_hr_bin, 
             colour = nt_w_cr, fill = MonGrp3)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d(option = "H") +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  scale_x_reordered() +  # labs(x = "depid") +
  # guides(fill = guide_legend(override.aes = list(colour = NA)),
  #        colour = guide_legend(title = NULL, override.aes = list(size = 2))) +
  facet_grid2(RegGrp2~nt_w_cr,
              scales='free_x',
              independent = "x", strip = strip) + 
  theme(axis.text = element_text(angle = 45, hjust = 1)) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 0)),
               color="purple", size =3) + #, hjust = 0.5) +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 0)),
               color="blue", size = 3) + # hjust = -0.1, 
  ggtitle("Depid x DAY means of all hr bins within depid x day x factor combination within mongrp3",
          "Night w Crep")

ggsave( file.path(dir, comp.jdf.dir, paste0("depid.DAY.median.by.reggrp2.nt_w_cr.col.mongrp3", ".png")), height = 9, width = 12)

################################################################################
# 5c. MOM mean by Reg Grp 2 and Night, col by mon
################################################################################

sum.ss.mon.day <- ss %>% 
  mutate(depid.day = paste(depid.short, day)) %>% 
  group_by(Night, RegGrp2, MonGrp3) %>%
  mutate(n.depid.day = n_distinct(depid.day),
         n.hr.bins = n_distinct(hr_bin)) %>% 
  group_by(depid.day, Night, RegGrp2, MonGrp3, n.depid.day, n.hr.bins) %>% 
  summarise(mean_by_depid_day = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid_day = sd(prop_in_depth20_in_hr_bin),
            time_on = sum(mins_hr_bin)) %>% 
  arrange(time_on)

sum.ss.mon.day %>% group_by(Night, RegGrp2, MonGrp3) %>% mutate(n.depid = n_distinct(depid.day)) %>% ungroup() %>% 
  ggplot(aes(x = MonGrp3,
             y = mean_by_depid_day, 
             colour = Night, fill = MonGrp3)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_grid2(RegGrp2~Night,
              scales='free_x',
              independent = "x", strip = strip) +
  theme(axis.text.x = element_blank()) +
  geom_text(aes(x=MonGrp3, y = 0, label = n.hr.bins), colour = "red") +
  # stat_summary(fun = length,
  #              geom = "text",
  #              aes(y=stage(mean_by_depid_day, after_stat = 0),
  #                  label = after_stat(y)),
  #              vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(mean_by_depid_day, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.1, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(mean_by_depid_day, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.1, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid.day, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Mean of means of all hr bins within factor combination and mongrp3 and DAY", "not weighted by depid")
ggsave( file.path(dir, comp.jdf.dir, paste0("MOM.DAY.median.by.reggrp2.night.col.mongrp3", ".png")), height = 9, width = 12)

################################################################################
# 6c. MOM DAY mean by Reg Grp 2 and nt_w_cr, col by mon
################################################################################

sum.ss.mon.day.nt_w_cr <- ss %>% 
  mutate(depid.day = paste(depid.short, day)) %>% 
  group_by(nt_w_cr, RegGrp2, MonGrp3) %>% 
  mutate(n.depid.day = n_distinct(depid.day),
         n.hr.bins = n_distinct(hr_bin)) %>% 
  group_by(depid.day, nt_w_cr, RegGrp2, MonGrp3, n.depid.day, n.hr.bins) %>% 
  summarise(mean_by_depid_day = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid_day = sd(prop_in_depth20_in_hr_bin),
            time_on = sum(mins_hr_bin)) %>% 
  arrange(time_on)

sum.ss.mon.day.nt_w_cr %>% group_by(nt_w_cr, RegGrp2, MonGrp3) %>% mutate(n.depid = n_distinct(depid.day)) %>% ungroup() %>% 
  ggplot(aes(x = MonGrp3,
             y = mean_by_depid_day, 
             colour = nt_w_cr, fill = MonGrp3)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_grid2(RegGrp2~nt_w_cr,
              scales='free_x',
              independent = "x", strip = strip) +
  theme(axis.text.x = element_blank()) +
  geom_text(aes(x=MonGrp3, y = 0, label = n.hr.bins), colour = "red") +
  # stat_summary(fun = length,
  #              geom = "text",
  #              aes(y=stage(mean_by_depid_day, after_stat = 0),
  #                  label = after_stat(y)),
  #              vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(mean_by_depid_day, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.1, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(mean_by_depid_day, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.1, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid.day, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Mean of means of all hr bins within factor combination and mongrp3 and DAY", "not weighted by depid - Night w Crep")
ggsave( file.path(dir, comp.jdf.dir, paste0("MOM.DAY.median.by.reggrp2.nt_w_cr.col.mongrp3", ".png")), height = 9, width = 12)


################################################################################
################################################################################
# D. try col by depid
################################################################################
################################################################################

################################################################################
# 3d. Depid x ***DATE*** mean by Reg Grp 2 and Night w col by mongrp3, col by mon
################################################################################
ss$day <- day(ss$date)
ss %>% 
  mutate(depid.day = paste(depid.short, day)) %>% 
  # group_by(depid.day, Night, RegGrp2, MonGrp3) %>% mutate(n.day = n_distinct(depid)) %>% ungroup() %>% 
  mutate(depid.day = reorder_within(
    depid.day,
    by = prop_in_depth20_in_hr_bin, 
    within = list(depid.day, RegGrp2, Night),
    fun = median)) %>% 
  ggplot(aes(x = depid.day,
             y = prop_in_depth20_in_hr_bin, 
             colour = Night, fill = depid.short)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d(option = "H") +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  scale_x_reordered() +  # labs(x = "depid") +
  # guides(fill = guide_legend(override.aes = list(colour = NA)),
  #        colour = guide_legend(title = NULL, override.aes = list(size = 2))) +
  facet_grid2(RegGrp2~Night,
              scales='free_x',
              independent = "x", strip = strip) + 
  theme(axis.text = element_text(angle = 45, hjust = 1)) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 0)),
               color="purple", size =3) + #, hjust = 0.5) +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 0)),
               color="blue", size = 3) + # hjust = -0.1, 
  ggtitle("Depid x DAY means of all hr bins within depid x day x factor combination within mongrp3")

ggsave( file.path(dir, comp.jdf.dir, paste0("depid.DAY.median.by.reggrp2.night.col.depidday", ".png")), height = 9, width = 12)

ss.day <- ss %>% mutate(depid.day = paste(depid.short, day))
ss.day %>% group_by(RegGrp2, Night) %>% summarise(n_distinct(depid.day))

################################################################################
# 4d. Depid x ***DATE*** mean by Reg Grp 2 and nt_w_cr w col by mongrp3, col by mon
################################################################################
ss %>% 
  mutate(depid.day = paste(depid.short, day)) %>% 
  # group_by(depid.day, nt_w_cr, RegGrp2, MonGrp3) %>% mutate(n.day = n_distinct(depid)) %>% ungroup() %>% 
  mutate(depid.day = reorder_within(
    depid.day,
    by = prop_in_depth20_in_hr_bin, 
    within = list(depid.day, RegGrp2, nt_w_cr),
    fun = median)) %>% 
  ggplot(aes(x = depid.day,
             y = prop_in_depth20_in_hr_bin, 
             colour = nt_w_cr, fill = depid.short)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d(option = "H") +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  scale_x_reordered() +  # labs(x = "depid") +
  # guides(fill = guide_legend(override.aes = list(colour = NA)),
  #        colour = guide_legend(title = NULL, override.aes = list(size = 2))) +
  facet_grid2(RegGrp2~nt_w_cr,
              scales='free_x',
              independent = "x", strip = strip) + 
  theme(axis.text = element_text(angle = 45, hjust = 1)) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 0)),
               color="purple", size =3) + #, hjust = 0.5) +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 0)),
               color="blue", size = 3) + # hjust = -0.1, 
  ggtitle("Depid x DAY means of all hr bins within depid x day x factor combination within mongrp3",
          "Night w Crep")

ggsave( file.path(dir, comp.jdf.dir, paste0("depid.DAY.median.by.reggrp2.nt_w_cr.col.depidday", ".png")), height = 9, width = 12)


################################################################################
################################################################################
# E. Include other regions
################################################################################
################################################################################
#  - accept that ejdf and wjdf can be combined
################################################################################
# 1e. dynamic
################################################################################

scales::show_col(cols)
cols6 <- c(rep("yellow", 3), rep("lightblue",3))
cols4 <- c(rep("yellow", 2), rep("lightblue",2))

fils3 <- c(fils, "lightgreen")
scales::show_col(fils3)

strip4 <- strip_themed(
  background_x = elem_list_rect(fill = cols4),
  background_y = elem_list_rect(fill = fils))

# 1 row
ss %>% group_by(Night, RegGrp2, MonGrp3) %>% mutate(n.depid = n_distinct(depid)) %>% ungroup() %>% 
  ggplot(aes(x = MonGrp3,
             y = prop_in_depth20_in_hr_bin, 
             colour = Night, fill = MonGrp3)) +
  scale_colour_manual(values = cols) +
  # scale_fill_manual(values = fils3) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  guides(fill = guide_legend(title=NULL, override.aes = list(colour = NA))) +
  facet_wrap2(Night~RegGrp2,
              scales='free_x', nrow = 2,
              # independent = "x", 
              strip = strip4) +
  theme(axis.text.x = element_blank()) +
  stat_summary(fun = length,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.5, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.5, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Overall mean of all depids within factor combination")

ggsave( file.path(dir, comp.jdf.dir, paste0("overall.median.by.reggrp2.night.1row", ".png")), height = 9, width = 12)
################################################################################


################################################################################
################################################################################
# 5b2. MOM mean by Reg Grp 2 and CREP , col by mon ; 
################################################################################
################################################################################

sum.ss.mon.cr <- ss %>% 
  group_by(Crep, RegGrp2, MonGrp2) %>%
  mutate(n.depid = n_distinct(depid.short),
         n.hr.bins = n_distinct(hr_bin)) %>% 
  group_by(depid.short, Crep, RegGrp2, MonGrp2, n.depid, n.hr.bins) %>% 
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin),
            time_on = sum(mins_hr_bin)) %>% 
  arrange(time_on)

# 1 row
scales::show_col(cols)
cols3 <- c("yellow", "lightgreen", "lightblue" )


strip6 <- strip_themed(
  background_x = elem_list_rect(fill = rep(cols3, each = 2)),
  background_y = elem_list_rect(fill = fils))

sum.ss.mon.cr %>% group_by(Crep, RegGrp2, MonGrp2) %>% mutate(n.depid = n_distinct(depid.short)) %>% ungroup() %>% 
  ggplot(aes(x = MonGrp2,
             y = mean_by_depid, 
             colour = Crep, fill = MonGrp2)) +
  scale_colour_manual(values = cols3) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_wrap2(Crep~RegGrp2,
              scales='free_x', nrow = 1,
              # independent = "x", 
              strip = strip6) +
  theme(axis.text.x = element_blank()) +
  geom_text(aes(x=MonGrp2, y = 0, label = n.hr.bins), colour = "red") +
  # stat_summary(fun = length,
  #              geom = "text",
  #              aes(y=stage(mean_by_depid, after_stat = 0),
  #                  label = after_stat(y)),
  #              vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.1, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.1, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Mean of means of all hr bins within factor combination and MonGrp2", "not weighted by depid")
ggsave( file.path(dir, "plots", comp.jdf.dir, "CREP", paste0("MOM.median.by.reggrp2.CREP.col.MonGrp2.1row", ".png")), height = 9, width = 12)


################################################################################
################################################################################
# 5b2. MOM mean by Reg Grp 2 and ASTRO , col by mon ; 
################################################################################
################################################################################

sum.ss.mon.ast <- ss %>% 
  group_by(astro.30min, RegGrp2, MonGrp2) %>%
  mutate(n.depid = n_distinct(depid.short),
         n.hr.bins = n_distinct(hr_bin)) %>% 
  group_by(depid.short, astro.30min, RegGrp2, MonGrp2, n.depid, n.hr.bins) %>% 
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin),
            time_on = sum(mins_hr_bin)) %>% 
  arrange(time_on)

# 1 row
scales::show_col(cols)
cols4 <- c("pink", "yellow", "lightblue","green" )


strip8 <- strip_themed(
  background_x = elem_list_rect(fill = rep(cols4, each = 2)),
  background_y = elem_list_rect(fill = fils))

sum.ss.mon.ast %>% group_by(astro.30min, RegGrp2, MonGrp2) %>% mutate(n.depid = n_distinct(depid.short)) %>% ungroup() %>% 
  ggplot(aes(x = astro.30min,
             y = mean_by_depid, 
             colour = astro.30min, fill = MonGrp2)) +
  scale_colour_manual(values = cols4) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_grid2(RegGrp2~MonGrp2,
              scales='free_x', #nrow = 1,
              independent = "x",
              strip = strip8) +
  theme(axis.text.x = element_blank()) +
  geom_text(aes(x=MonGrp2, y = 0, label = n.hr.bins), colour = "red") +
  # stat_summary(fun = length,
  #              geom = "text",
  #              aes(y=stage(mean_by_depid, after_stat = 0),
  #                  label = after_stat(y)),
  #              vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.1, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.1, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Mean of means of all hr bins within factor combination and MonGrp2", "not weighted by depid")
ggsave( file.path(dir, "plots", comp.jdf.dir, "astro.30min", paste0("MOM.median.by.reggrp2.astro.30min.col.MonGrp2.1row", ".png")), height = 9, width = 12)


################################################################################
################################################################################
# 5b2. Group dawn w nt and dusk w day
# MOM mean by Reg Grp 2 and ASTRO , col by mon ; 
################################################################################
################################################################################

ss %<>% 
  mutate(
    nt_w_dawn = case_when(
      astro.30min  %in% c("night", "dawn") ~ "night",
      !astro.30min %in% c("night", "dawn") ~ "day")) 

sum.ss.mon.nt.w.dn <- ss %>% 
  group_by(nt_w_dawn, RegGrp2, MonGrp2) %>%
  mutate(n.depid = n_distinct(depid.short),
         n.hr.bins = n_distinct(hr_bin)) %>% 
  group_by(depid.short, nt_w_dawn, RegGrp2, MonGrp2, n.depid, n.hr.bins) %>% 
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin),
            time_on = sum(mins_hr_bin)) %>% 
  arrange(time_on)

# 1 row
# scales::show_col(cols)
# cols4 <- c("pink", "yellow", "lightblue","green" )
# 
# strip8 <- strip_themed(
#   background_x = elem_list_rect(fill = rep(cols4, each = 2)),
#   background_y = elem_list_rect(fill = fils))

strip6 <- strip_themed(
  background_x = elem_list_rect(fill = rep(cols3, each = 2)),
  background_y = elem_list_rect(fill = fils))

sum.ss.mon.nt.w.dn %>% group_by(nt_w_dawn, RegGrp2, MonGrp2) %>% mutate(n.depid = n_distinct(depid.short)) %>% ungroup() %>% 
  ggplot(aes(x = MonGrp2,
             y = mean_by_depid, 
             colour = nt_w_dawn, fill = MonGrp2)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_wrap2(nt_w_dawn~RegGrp2,
              scales='free_x', nrow = 1,
              # independent = "x", 
              strip = strip4) +
  theme(axis.text.x = element_blank()) +
  geom_text(aes(x=MonGrp2, y = 0, label = n.hr.bins), colour = "red") +
  # stat_summary(fun = length,
  #              geom = "text",
  #              aes(y=stage(mean_by_depid, after_stat = 0),
  #                  label = after_stat(y)),
  #              vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.1, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.1, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Mean of means of all hr bins within factor combination and MonGrp2", "not weighted by depid - dawn w nt")
ggsave( file.path(dir, "plots", comp.jdf.dir, "CREP", paste0("MOM.median.by.reggrp2.nt_w_dawn.col.MonGrp2.1row.nt.w.dawn", ".png")), height = 9, width = 12)

################################################################################
################################################################################
# 5b2. Group dusk w nt and dawn w day
# MOM mean by Reg Grp 2 and ASTRO , col by mon ; 
################################################################################
################################################################################

ss %<>% 
  mutate(
    nt_w_dusk = case_when(
      astro.30min  %in% c("night", "dusk") ~ "night",
      !astro.30min %in% c("night", "dusk") ~ "day")) 

sum.ss.mon.nt.w.dn <- ss %>% 
  group_by(nt_w_dusk, RegGrp2, MonGrp2) %>%
  mutate(n.depid = n_distinct(depid.short),
         n.hr.bins = n_distinct(hr_bin)) %>% 
  group_by(depid.short, nt_w_dusk, RegGrp2, MonGrp2, n.depid, n.hr.bins) %>% 
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin),
            time_on = sum(mins_hr_bin)) %>% 
  arrange(time_on)

# 1 row
sum.ss.mon.nt.w.dn %>% group_by(nt_w_dusk, RegGrp2, MonGrp2) %>% mutate(n.depid = n_distinct(depid.short)) %>% ungroup() %>% 
  ggplot(aes(x = MonGrp2,
             y = mean_by_depid, 
             colour = nt_w_dusk, fill = MonGrp2)) +
  scale_colour_manual(values = cols) +
  scale_fill_viridis_d() +
  geom_boxplot(show.legend = T, box.linewidth = 0.75, median.linewidth = 1.5,
               box.colour = "black", whisker.colour = "black", outlier.colour = "black") + 
  labs(x = NULL) +
  facet_wrap2(nt_w_dusk~RegGrp2,
              scales='free_x', nrow = 1,
              # independent = "x", 
              strip = strip4) +
  theme(axis.text.x = element_blank()) +
  geom_text(aes(x=MonGrp2, y = 0, label = n.hr.bins), colour = "red") +
  # stat_summary(fun = length,
  #              geom = "text",
  #              aes(y=stage(mean_by_depid, after_stat = 0),
  #                  label = after_stat(y)),
  #              vjust = -0.5, color="red") +
  stat_summary(fun = mean,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = 1.1, color="purple") +
  stat_summary(fun = median,
               geom = "text",
               aes(y=stage(mean_by_depid, after_stat = y),
                   label = round(after_stat(y), 1)),
               hjust = -0.1, color="blue") +
  stat_summary(geom="text",
               fun = unique,
               aes(y=stage(n.depid, after_stat = 105),
                   label = after_stat(y)),
               colour = "black") +
  ggtitle("Mean of means of all hr bins within factor combination and MonGrp2", "not weighted by depid")
ggsave( file.path(dir, "plots", comp.jdf.dir, "CREP", paste0("MOM.median.by.reggrp2.nt_w_dusk.col.MonGrp2.1row", ".png")), height = 9, width = 12)

# try removing 
