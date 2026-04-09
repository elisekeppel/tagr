# During decision-making meeting with CM Jan 26, 2026
# She wasn't really following what I produced in the scenarios/tag_grouping_scenarios.Rmd
# She needs to see the combination she is curious about, then her next logical one. 

# 2 reg x crep
ss.save <- ss
ss %<>% filter(mins_hr_bin>30)
sum.grp.reg2.cr <- ss %>% 
  dplyr::select(depid, Region = split.lon, RegGrp2,
                # MonGrp3, 
                Crep = crep30,
                prop_in_depth20_in_hr_bin) %>% 
  group_by(RegGrp2,
           # MonGrp3,
           Crep) %>% 
  summarise(overall_mean = mean(prop_in_depth20_in_hr_bin), 
            overall_sd = sd(prop_in_depth20_in_hr_bin))  %>% 
  mutate(across(where(is.numeric), round))


sum.grp.reg2.cr.mom <- ss %>% 
  group_by(RegGrp2, 
           # MonGrp3, 
           Crep, depid) %>%
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin)) %>% 
  # group_by(RegGrp2, Crep) %>%
  summarise(mean_of_means = mean(mean_by_depid),
            sd_of_mean_by_depids = sd(mean_by_depid)) %>% 
  mutate(across(where(is.numeric), round))
############################

sum.grp.reg2.nt <- ss %>% 
  dplyr::select(depid, Region = split.lon, RegGrp2,
                # MonGrp3, 
                Night,
                prop_in_depth20_in_hr_bin) %>% 
  group_by(RegGrp2,
           # MonGrp3,
           Night) %>% 
  summarise(overall_mean = mean(prop_in_depth20_in_hr_bin), 
            overall_sd = sd(prop_in_depth20_in_hr_bin), n())  %>% 
  mutate(across(where(is.numeric), round))


sum.grp.reg2.nt.mom <- ss %>% 
  group_by(RegGrp2, 
           # MonGrp3, 
           Night, depid) %>%
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin)) %>% 
  # group_by(RegGrp2, Night) %>%
  summarise(mean_of_means = mean(mean_by_depid),
            sd_of_mean_by_depids = sd(mean_by_depid), n()) %>% 
  mutate(across(where(is.numeric), round))
write.csv()

ggplot(sum.grp, aes(x = RegGrp2, y = Crep, fill = overall_mean)) +
  geom_tile(color = "white") +
  geom_text(aes(label = overall_mean), color = "black", size = 4) +  # Add count labels
  scale_fill_viridis_c(direction = -1, option = "G", begin = 0.4, end = 1,
                       guide=guide_legend(nrow=1)) +
  # facet_wrap(~ Crep) +
  scale_y_discrete(limits = rev(levels(sum.grp$MonGrp3))) +
  labs(title = "Overall mean proportion", "for all hr bins across all tags",
       x = "RegGrp2",
       y = "MonGrp3",
       fill = "mean proportion of time in <20 m depth") +
  theme_minimal(base_size = 14) +
  theme(panel.grid = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom", legend.title.position = "top")
if(save) ggsave( file.path(dir, comp.plots, paste0("factor_combo_dep_prop_col_mon_grp_reg_grp", ".png")), width = 10, height = 7.5)

ggplot(sum.grp, aes(x = RegGrp2, y = Crep, fill = overall_mean)) +
  geom_tile(color = "white") +
  geom_text(aes(label = overall_mean), color = "black", size = 4) +  # Add count labels
  scale_fill_viridis_c(direction = -1, option = "G", begin = 0.4, end = 1,
                       guide=guide_legend(nrow=1)) +
  # facet_wrap(~ Crep) +
  scale_y_discrete(limits = rev(levels(sum.grp$MonGrp3))) +
  labs(title = "Overall mean proportion", "for all hr bins across all tags",
       x = "RegGrp2",
       y = "MonGrp3",
       fill = "mean proportion of time in <20 m depth") +
  theme_minimal(base_size = 14) +
  theme(panel.grid = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom", legend.title.position = "top")


ggplot(sum.grp.mom, aes(x = RegGrp2, y = Crep, fill = overall_mean)) +
  geom_tile(color = "white") +
  geom_text(aes(label = overall_mean), color = "black", size = 4) +  # Add count labels
  scale_fill_viridis_c(direction = -1, option = "G", begin = 0.4, end = 1,
                       guide=guide_legend(nrow=1)) +
  # facet_wrap(~ Crep) +
  scale_y_discrete(limits = rev(levels(sum.grp$MonGrp3))) +
  labs(title = "Overall mean proportion", "for all hr bins across all tags",
       x = "RegGrp2",
       y = "MonGrp3",
       fill = "mean proportion of time in <20 m depth") +
  theme_minimal(base_size = 14) +
  theme(panel.grid = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom", legend.title.position = "top")
########################

sum.grp.reg3 <- ss %>% 
  group_by(RegGrp3,
           # MonGrp3,
           # Crep
  ) %>% 
  summarise(overall_mean = mean(prop_in_depth20_in_hr_bin), 
            overall_sd = sd(prop_in_depth20_in_hr_bin))  %>% 
  mutate(across(where(is.numeric), round))

sum.grp.reg3.mom <- ss %>% 
  group_by(RegGrp3, 
           # MonGrp3, 
           depid) %>%
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin)) %>% 
  # group_by(RegGrp2, Crep) %>%
  summarise(mean_of_means = mean(mean_by_depid),
            sd_of_mean_by_depids = sd(mean_by_depid)) %>% 
  mutate(across(where(is.numeric), round))
########################

sum.grp.crep<- ss %>% 
  group_by(           Crep
  ) %>% 
  summarise(overall_mean = mean(prop_in_depth20_in_hr_bin), 
            overall_sd = sd(prop_in_depth20_in_hr_bin))  %>% 
  mutate(across(where(is.numeric), round))


sum.grp.crep.mom <- ss %>% 
  group_by(
           Crep, depid
  ) %>% 
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin)) %>% 
  # group_by(RegGrp2, MonGrp3, Crep, overall_mean) %>% 
  summarise(mean_of_means = mean(mean_by_depid),
            sd_of_mean_by_depids = sd(mean_by_depid)) %>% 
  mutate(across(where(is.numeric), round))


########################

sum.grp.mon <- ss %>% 
  group_by(Month,
  ) %>% 
  summarise(overall_mean = mean(prop_in_depth20_in_hr_bin), 
            overall_sd = sd(prop_in_depth20_in_hr_bin))  %>% 
  mutate(across(where(is.numeric), round))


sum.grp.mon.mom <- ss %>% 
  group_by(Month,depid
  ) %>% 
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin)) %>% 
  # group_by(RegGrp2, MonGrp3, Crep, overall_mean) %>% 
  summarise(mean_of_means = mean(mean_by_depid),
            sd_of_mean_by_depids = sd(mean_by_depid)) %>% 
  mutate(across(where(is.numeric), round))



########################

sum.grp.mon2.nt <- ss %>% 
  group_by(MonGrp2,
           Night
  ) %>% 
  summarise(overall_mean = mean(prop_in_depth20_in_hr_bin), 
            overall_sd = sd(prop_in_depth20_in_hr_bin))  %>% 
  mutate(across(where(is.numeric), round))


sum.grp.mon2.nt.mom <- ss %>% 
  group_by(MonGrp2,
           Night,depid
  ) %>% 
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin)) %>% 
  # group_by(RegGrp2, MonGrp3, Crep, overall_mean) %>% 
  summarise(mean_of_means = mean(mean_by_depid),
            sd_of_mean_by_depids = sd(mean_by_depid)) %>% 
  mutate(across(where(is.numeric), round))



########################

sum.grp.mon2.reg2.cr <- ss %>% 
  group_by(MonGrp2,
           Crep,
           RegGrp2
  ) %>% 
  summarise(overall_mean = mean(prop_in_depth20_in_hr_bin), 
            overall_sd = sd(prop_in_depth20_in_hr_bin))  %>% 
  mutate(across(where(is.numeric), round))


sum.grp.mon2.reg2.cr.mom <- ss %>% 
  group_by(MonGrp2,
           Crep,
           RegGrp2,depid
  ) %>% 
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin)) %>% 
  # group_by(RegGrp2, MonGrp3, Crep, overall_mean) %>% 
  summarise(mean_of_means = mean(mean_by_depid),
            sd_of_mean_by_depids = sd(mean_by_depid), n()) %>% 
  mutate(across(where(is.numeric), round))

####################################
sum.grp.mon2.reg2.nt <- ss %>% 
  group_by(MonGrp2,
           Night,
           RegGrp2
  ) %>% 
  summarise(overall_mean = mean(prop_in_depth20_in_hr_bin), 
            overall_sd = sd(prop_in_depth20_in_hr_bin))  %>% 
  mutate(across(where(is.numeric), round))


sum.grp.mon2.reg2.nt.mom <- ss %>% 
  group_by(MonGrp2,
           Night,
           RegGrp2,depid
  ) %>% 
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin)) %>% 
  # group_by(RegGrp2, MonGrp3, Crep, overall_mean) %>% 
  summarise(mean_of_means = mean(mean_by_depid),
            sd_of_mean_by_depids = sd(mean_by_depid), n()) %>% 
  mutate(across(where(is.numeric), round))

sum.grp.crep
sum.grp.crep.mom
sum.grp.mon
sum.grp.mon.mom
sum.grp.reg3
sum.grp.reg3.mom

sum.grp.reg2.cr
sum.grp.reg2.cr.mom
sum.grp.reg2.nt
sum.grp.reg2.nt.mom

sum.grp.mon2.nt
sum.grp.mon2.nt.mom

sum.grp.mon2.reg2.cr
sum.grp.mon2.reg2.cr.mom
sum.grp.mon2.reg2.nt
sum.grp.mon2.reg2.nt.mom


sum.grp <- ss %>% 
  dplyr::select(depid, Region = split.lon, RegGrp2, MonGrp2, Night,
                prop_in_depth20_in_hr_bin) %>%
  group_by(RegGrp2, MonGrp2, Night) %>% 
  mutate(overall_mean = mean(prop_in_depth20_in_hr_bin), 
         overall_sd = sd(prop_in_depth20_in_hr_bin)) %>% 
  group_by(RegGrp2, MonGrp2, Night, depid, overall_mean) %>% 
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin)) %>% 
  group_by(RegGrp2, MonGrp2, Night, overall_mean) %>% 
  summarise(mean_of_means = mean(mean_by_depid),
            sd_of_mean_by_depids = sd(mean_by_depid)) %>% 
  mutate(across(where(is.numeric), round))
# write.csv(sum.grp, file.path(dir, "comp.mean.methods.csv"), row.names = F)

ggplot(sum.grp, aes(x = RegGrp2, y = MonGrp2, fill = overall_mean)) +
  geom_tile(color = "white") +
  geom_text(aes(label = overall_mean), color = "black", size = 4) +  # Add count labels
  scale_fill_viridis_c(direction = -1, option = "G", begin = 0.4, end = 1,
                       guide=guide_legend(nrow=1)) +
  facet_wrap(~ Night) +
  scale_y_discrete(limits = rev(levels(sum.grp$MonGrp2))) +
  labs(title = "Overall mean proportion", "for all hr bins across all tags",
       x = "RegGrp2",
       y = "MonGrp2",
       fill = "mean proportion of time in <20 m depth") +
  theme_minimal(base_size = 14) +
  theme(panel.grid = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom", legend.title.position = "top")
if(save) ggsave( file.path(dir, comp.plots, paste0("factor_combo_dep_prop_col_mon_grp_reg_grp", ".png")), width = 10, height = 7.5)

ggplot(sum.grp, aes(x = RegGrp2, y = MonGrp2, fill = mean_of_means)) +
  geom_tile(color = "white") +
  geom_text(aes(label = mean_of_means), color = "black", size = 4) +  # Add count labels
  scale_fill_viridis_c(direction = -1, option = "G", begin = 0.4, end = 1,
                       guide=guide_legend(nrow=1)) +
  facet_wrap(~ Night) +
  scale_y_discrete(limits = rev(levels(sum.grp$MonGrp2))) +
  labs(title = "Mean of means", "(mean of the mean proportions by depid)",
       x = "RegGrp2",
       y = "MonGrp2",
       fill = "mean proportion of time in <20 m depth") +
  theme_minimal(base_size = 14) +
  theme(panel.grid = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom", legend.title.position = "top")
if(save) ggsave( file.path(dir, comp.plots, paste0("factor_combo_hrbin_prop_col_mon_grp_reg_grp", ".png")), width = 10, height = 7.5)

# boxplots
# combine oct with sep, and e with w jdf, sw with west - facet by crep
ss %>% 
  mutate(Nt.Reg2 = paste(Night, RegGrp2, sep="."))%>% 
  # filter(Crep == "day") %>% #, !Region == "west") %>% 
  ggplot(aes(x = fct_reorder(Nt.Reg2, prop_in_depth20_in_hr_bin, median), 
             y = prop_in_depth20_in_hr_bin,
             fill = RegGrp2))+
  geom_boxplot() +
  facet_grid(MonGrp2~Night, scales='free_x') +
  theme(axis.text.x = 
          # element_text(angle = 45, hjust = 1), 
          element_blank(),
        legend.position = "bottom") +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red")
if(save) ggsave( file.path(dir, comp.plots, paste0("crep20.", "depid.facet.crep.MonGrp2.col.reg", ".png")), height = 12, width = 9)

ss %>% 
  mutate(Nt.Reg2 = paste(Crep, RegGrp2, sep="."))%>% 
  # filter(Crep == "day") %>% #, !Region == "west") %>% 
  ggplot(aes(x = fct_reorder(Nt.Reg2, prop_in_depth20_in_hr_bin, median), 
             y = prop_in_depth20_in_hr_bin,
             fill = RegGrp2))+
  geom_boxplot() +
  facet_grid(MonGrp2~Crep, scales='free_x') +
  theme(axis.text.x = 
          # element_text(angle = 45, hjust = 1), 
          element_blank(),
        legend.position = "bottom") +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red")


ss %>% 
  mutate(reorder = paste(Night, Region, MonGrp3, sep="."))%>% 
  # filter(Night == "day") %>% #, !Region == "west") %>% 
  ggplot(aes(x = fct_reorder(reorder, prop_in_depth20_in_hr_bin, median), 
             y = prop_in_depth20_in_hr_bin,
             fill = Region))+
  geom_boxplot() +
  facet_grid(MonGrp3~Night, scales='free_x') +
  theme(axis.text.x = 
          # element_text(angle = 45, hjust = 1), 
          element_blank(),
        legend.position = "bottom") +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red")
################################################################################
# look at simple grouping boxplots with and without depid
################################################################################

ss %>% 
  # mutate(reorder = paste(Night, RegGrp2, MonGrp3, sep="."))%>% 
  # filter(Night == "day") %>% #, !Region == "west") %>% 
  ggplot(aes(x = RegGrp2,
             Night,
               # fct_reorder(reorder, prop_in_depth20_in_hr_bin, median), 
             y = prop_in_depth20_in_hr_bin,
             fill = RegGrp2))+
  geom_boxplot() +
  facet_grid(RegGrp2~Night, scales='free_x') +
  theme(axis.text.x = 
          # element_text(angle = 45, hjust = 1), 
          element_blank(),
        legend.position = "bottom") +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red")

ss %>% 
  group_by(RegGrp2) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ggplot(aes(x = RegGrp2, y = prop_in_depth20_in_hr_bin, fill = RegGrp2))+
  geom_boxplot() +
  facet_grid(.~Night, scales='free_x') +
  theme(axis.text.x = element_blank(), legend.position = "bottom")
ggsave("plots/Jan26/nt.reg2.png")


ss %>% 
  # group_by(MonGrp3, depid) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ggplot(aes(x = depid, y = prop_in_depth20_in_hr_bin, fill = MonGrp3))+
  geom_boxplot() +
  facet_grid(MonGrp3~Night, scales='free_x') +
  theme(axis.text.x = element_blank(), legend.position = "bottom")
ggsave("plots/Jan26/nt.mon3.png")


ss %>% 
  # group_by(Month, Region, Night) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ggplot(aes(x = Month, y = prop_in_depth20_in_hr_bin))+
  geom_boxplot() +
  facet_grid(.~Night, scales='free_x') +
  theme(legend.position = "bottom") 

ss %>% 
  group_by(MonGrp3, RegGrp2, Crep) %>% mutate(n.depid = n_distinct(depid)) %>% 
  ggplot(aes(x = MonGrp3, y = prop_in_depth20_in_hr_bin))+
  geom_boxplot() +
  facet_grid(RegGrp2~Crep, scales='free_x') +
  theme(legend.position = "bottom") 

####################################################

sum.grp2 <- ss %>% dplyr::select(
  depid.short, Month, Crep, prop_in_depth20_in_hr_bin) %>%
  group_by(depid.short, Month, Crep) %>% 
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin))

sum.grp2 %>% 
  mutate(loc.depid.ordered = paste(MonGrp3, Crep, sep="_"))%>% 
  group_by(MonGrp3, Crep) %>%
  ggplot(aes(x = fct_reorder(loc.depid.ordered, mean_by_depid, median)))+
  geom_boxplot(aes(y = mean_by_depid, fill = MonGrp3)) +
  facet_grid(Crep~MonGrp3, scales='free_x') +
  theme(axis.text = element_blank(),
        # element_text(angle = 45, hjust = 1), 
        legend.position = "bottom") +
  stat_summary(fun = length, geom = "text",
               aes(y=stage(mean_by_depid, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  ggtitle("Mean of means of all hr bins within factor combination", "not weighted by depid")

sum.grp2 <- ss %>% dplyr::select(
  depid.short, RegGrp2, Night, prop_in_depth20_in_hr_bin) %>%
  group_by(depid.short, RegGrp2, Night) %>% 
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin))
sum.grp2 %>% 
  # mutate(loc.depid.ordered = paste(RegGrp2, Night, sep="_"))%>%
  # group_by(RegGrp2, Night) %>%
  ggplot(aes(x = RegGrp2))+
  geom_boxplot(aes(y = mean_by_depid)) +
  facet_grid(Night~RegGrp2, scales='free_x') +
  theme(element_text(angle = 45, hjust = 1), 
        legend.position = "bottom") +
  stat_summary(fun = length, geom = "text",
               aes(y=stage(mean_by_depid, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red")


# sum.grp2 %>% 
  mutate(loc.depid.ordered = paste(MonGrp3, Crep, sep="_"))%>% 
  group_by(MonGrp3, Crep) %>%
  ggplot(aes(x = fct_reorder(loc.depid.ordered, mean_by_depid, median)))+
  geom_boxplot(aes(y = mean_by_depid, fill = MonGrp3)) +
  facet_grid(Crep~MonGrp3, scales='free_x') +
  theme(axis.text = element_blank(),
        # element_text(angle = 45, hjust = 1), 
        legend.position = "bottom") +
  stat_summary(fun = length, geom = "text",
               aes(y=stage(mean_by_depid, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  ggtitle("Mean of means of all hr bins within factor combination", "not weighted by depid")
if(save) ggsave( file.path(dir, comp.plots, paste0("crep20.", "comp.mean.of.means", ".png")), height = 12, width = 9)

  
  sum.grp2 <- ss %>% dplyr::select(
    depid.short, RegGrp2, Night, prop_in_depth20_in_hr_bin) %>%
    group_by(depid.short, RegGrp2, Night) %>% 
    summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
              sd_by_depid = sd(prop_in_depth20_in_hr_bin))
  sum.grp2 %>% 
    # mutate(reorder = paste(Night, RegGrp2, MonGrp3, sep="."))%>% 
    # filter(Night == "day") %>% #, !Region == "west") %>% 
    ggplot(aes(x = RegGrp2,
               # fct_reorder(reorder, prop_in_depth20_in_hr_bin, median), 
               y = mean_by_depid,
               fill = RegGrp2))+
    geom_boxplot() +
    facet_grid(.~Night, scales='free_x') +
    theme(axis.text.x = 
            # element_text(angle = 45, hjust = 1), 
            element_blank(),
          legend.position = "bottom") +
    stat_summary(fun = length, 
                 geom = "text",
                 aes(y=stage(mean_by_depid, after_stat = 0),
                     label = after_stat(y)),
                 vjust = -0.5, color="red")

  
  sum.grp2 <- ss %>% dplyr::select(
    depid.short, RegGrp2, Night, prop_in_depth20_in_hr_bin) %>%
    group_by(depid.short, RegGrp2, Night) %>% 
    summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
              sd_by_depid = sd(prop_in_depth20_in_hr_bin))
  sum.grp2 %>% 
    ggplot(aes(x = RegGrp2,
               # fct_reorder(reorder, prop_in_depth20_in_hr_bin, median), 
               y = mean_by_depid,
               fill = RegGrp2))+
    geom_boxplot() +
    facet_grid(.~Night, scales='free_x') +
    theme(axis.text.x = 
            # element_text(angle = 45, hjust = 1), 
            element_blank(),
          legend.position = "bottom") +
    stat_summary(fun = length, 
                 geom = "text",
                 aes(y=stage(mean_by_depid, after_stat = 0),
                     label = after_stat(y)),
                 vjust = -0.5, color="red")
  
  
  ss %>% 
    group_by(RegGrp2, Night) %>% mutate(n.depid = n_distinct(depid)) %>% 
    ggplot(aes(x = RegGrp2, y = prop_in_depth20_in_hr_bin),
           fill = RegGrp2)+
    geom_boxplot() +
    facet_grid(.~Night, scales='free_x') +
    theme(legend.position = "bottom") 
  
  ################################################################
  ##################################
 