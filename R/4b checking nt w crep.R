# Looking at effect on including crep with night (instead of with day as James' code does)

# ss.big %>% group_by(depid, 

ss$Night <- gsub("day.w.crep", "day", ss$Night)

ss.nt.crep <- ss %>% 
  mutate(nt.crep = case_when(
    Crep == "day" ~ "day",
    !Crep == "day" ~ "night"
  ))

table(ss.nt.crep$Night)
# day.w.crep      night 
# 631        235 

table(ss.nt.crep$nt.crep)
# day night.w.crep 
# 546          320 

####################################
overall.mean.prop.nt <- ss %>% 
  group_by(RegGrp2, Night) %>% 
  summarise(overall_mean = mean(prop_in_depth20_in_hr_bin), 
            overall_sd = sd(prop_in_depth20_in_hr_bin), n_overall = n())  %>% 
  mutate(across(where(is.numeric), round), version = "cr.w.day")

mom.prop.nt <- ss %>% 
  group_by(RegGrp2, Night, Depid) %>% 
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin)) %>% 
  group_by(RegGrp2, Night) %>% 
  summarise(mom = mean(mean_by_depid),
            sd_of_mom = sd(mean_by_depid), n_mom = n()) %>% 
  mutate(across(where(is.numeric), round), version = "cr.w.day")

overall.mean.prop.nt.w.crep <- ss.nt.crep %>% 
  group_by(RegGrp2, nt.crep) %>% 
  summarise(overall_mean = mean(prop_in_depth20_in_hr_bin), 
            overall_sd = sd(prop_in_depth20_in_hr_bin), n_overall = n())  %>% 
  mutate(across(where(is.numeric), round), version = "cr.w.nt")

mom.prop.nt.w.crep <- ss.nt.crep %>% 
  group_by(RegGrp2, nt.crep, Depid) %>% 
  summarise(mean_by_depid = mean(prop_in_depth20_in_hr_bin),
            sd_by_depid = sd(prop_in_depth20_in_hr_bin)) %>% 
  group_by(RegGrp2, nt.crep) %>% 
  summarise(mom = mean(mean_by_depid),
            sd_of_mom = sd(mean_by_depid), n_mom = n()) %>% 
  mutate(across(where(is.numeric), round), version = "cr.w.nt")
####################################

sum.nt <- overall.mean.prop.nt %>% full_join(mom.prop.nt)
sum.nt.w.crep <- overall.mean.prop.nt.w.crep %>% full_join(mom.prop.nt.w.crep) %>% rename(Night = nt.crep)

sum <- sum.nt %>% rbind(sum.nt.w.crep)
sum %>% 
  arrange(version, RegGrp2, Night)


# Diff between day/night within regions
sum %>% 
  arrange(version, RegGrp2) %>% 
  group_by(RegGrp2, version) %>% 
  mutate(diff_mean = diff(overall_mean),
         diff_sd = diff(overall_sd),
         diff_mom = diff(mom),
         diff_mom_sd = diff(sd_of_mom))
#   RegGrp2 Night overall_mean overall_sd n_overall version    mom sd_of_mom n_mom diff_mean diff_sd diff_mom diff_mom_sd
# 1 sw_w    day             62         24       237 cr.w.day    58        13    13        16      -3       17           3
# 2 sw_w    night           78         21        71 cr.w.day    75        16     7        16      -3       17           3
# 3 jdf     day             47         24       394 cr.w.day    40        15    24        20       5       27           9
# 4 jdf     night           67         29       164 cr.w.day    67        24    10        20       5       27           9
# 5 sw_w    day             63         24       199 cr.w.nt     59        14    13         9      -1       10           0
# 6 sw_w    night           72         23       109 cr.w.nt     69        14     7         9      -1       10           0
# 7 jdf     day             45         24       347 cr.w.nt     38        16    24        21       4       25           4
# 8 jdf     night           66         28       211 cr.w.nt     63        20    15        21       4       25           4
# sw_w: diff from 16 to 9, mom 17 to 10
# jdf: diff from 20 to 21, mom 27 to 25

# Diff between regions within day/night
sum %>% 
  arrange(version, Night) %>% 
  group_by(Night, version) %>% 
  mutate(diff_mean = diff(overall_mean),
         diff_sd = diff(overall_sd),
         diff_mom = diff(mom),
         diff_mom_sd = diff(sd_of_mom))
#   RegGrp2 Night overall_mean overall_sd n_overall version    mom sd_of_mom n_mom diff_mean diff_sd diff_mom diff_mom_sd
# 1 sw_w    day             62         24       237 cr.w.day    58        13    13       -15       0      -18           2
# 2 jdf     day             47         24       394 cr.w.day    40        15    24       -15       0      -18           2
# 3 sw_w    night           78         21        71 cr.w.day    75        16     7       -11       8       -8           8
# 4 jdf     night           67         29       164 cr.w.day    67        24    10       -11       8       -8           8
# 5 sw_w    day             63         24       199 cr.w.nt     59        14    13       -18       0      -21           2
# 6 jdf     day             45         24       347 cr.w.nt     38        16    24       -18       0      -21           2
# 7 sw_w    night           72         23       109 cr.w.nt     69        14     7        -6       5       -6           6
# 8 jdf     night           66         28       211 cr.w.nt     63        20    15        -6       5       -6           6
# day: diff from 15 to 18/ mom 18 to 21
# nt: diff from 11 to 6, mom 8 to 6

# Diff between crep combined with nt or day (combined factor groups)
sum %>% 
  arrange(RegGrp2, Night) %>% 
  group_by(RegGrp2, Night) %>% 
  mutate(diff_mean = diff(overall_mean),
         diff_sd = diff(overall_sd),
         diff_mom = diff(mom),
         diff_mom_sd = diff(sd_of_mom))
#   RegGrp2 Night overall_mean overall_sd n_overall version    mom sd_of_mom n_mom diff_mean diff_sd diff_mom diff_mom_sd
# 1 sw_w    day             62         24       237 cr.w.day    58        13    13         1       0        1           1
# 2 sw_w    day             63         24       199 cr.w.nt     59        14    13         1       0        1           1
# 3 sw_w    night           78         21        71 cr.w.day    75        16     7        -6       2       -6          -2
# 4 sw_w    night           72         23       109 cr.w.nt     69        14     7        -6       2       -6          -2
# 5 jdf     day             47         24       394 cr.w.day    40        15    24        -2       0       -2           1
# 6 jdf     day             45         24       347 cr.w.nt     38        16    24        -2       0       -2           1
# 7 jdf     night           67         29       164 cr.w.day    67        24    10        -1      -1       -4          -4
# 8 jdf     night           66         28       211 cr.w.nt     63        20    15        -1      -1       -4          -4
# sw_w day: diff from +1 to -6, mom same
# sw_w nt: diff from -2 to -4, mom -2 to -4


ss.nt.crep %>% 
  mutate(Nt.Reg2 = paste(Night, RegGrp2, sep="."))%>% 
  # filter(Crep == "day") %>% #, !Region == "west") %>% 
  ggplot(aes(x = fct_reorder(Nt.Reg2, prop_in_depth20_in_hr_bin, median), 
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
               vjust = -0.5, color="red") +
  labs(x="proportion in 20 m depth per hour") +
  ggtitle("Original with crep included with day")


ss.nt.crep %>% 
  mutate(Nt.Reg2 = paste(nt.crep, RegGrp2, sep="."))%>% 
  # filter(Crep == "day") %>% #, !Region == "west") %>% 
  ggplot(aes(x = fct_reorder(Nt.Reg2, prop_in_depth20_in_hr_bin, median), 
             y = prop_in_depth20_in_hr_bin,
             fill = RegGrp2))+
  geom_boxplot() +
  facet_grid(RegGrp2~nt.crep, scales='free_x') +
  theme(axis.text.x = 
          # element_text(angle = 45, hjust = 1), 
          element_blank(),
        legend.position = "bottom") +
  stat_summary(fun = length, 
               geom = "text",
               aes(y=stage(prop_in_depth20_in_hr_bin, after_stat = 0),
                   label = after_stat(y)),
               vjust = -0.5, color="red") +
  labs(x="proportion in 20 m depth per hour") +
  ggtitle("New with crep included with night")

################################################################################

ss.big %>% group_by(
  # night, night2,
  crep30, orig.astronomical) %>% summarise(n())

ss %>% group_by(
  # night, night2,
  Crep, Night
  # orig.astronomical
) %>% summarise(n())

################################################################################
# Original designations from James' function
################################################################################
dep.astro <- readRDS(file.path("data/processing", paste0("dep.astro.nodups", ".rds")))
dep.astro %>% class()
dep.astro %>% 
  # filter(area)
  group_by(astronomical, night) %>% summarise(n())
# astronomical night   `n()`
# <chr>        <chr>   <int>
#   1 dawn         day    133889
# 2 day          day   2032056
# 3 dusk         day    191508
# 4 night        night  849712


ss.big %>% group_by(
  orig.astronomical,
  night_wo_cr,
  # night2,
  # crep30,
  ) %>% summarise(n())
