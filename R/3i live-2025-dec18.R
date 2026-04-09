
tx <- aggregate(cbind(depid, hr_bin)~crep30+split.lon, ss, n_distinct)


unique(ss$split.lon)

ss <- ss %>% mutate(new.reg = case_when(
  split.lon %like% "jdf" ~ "jdf",
  !split.lon %like% "jdf" ~ "sw"
))

ss %>% 
  ggplot() +
  geom_boxplot(aes(x = crep30,  y = prop_in_depth20_in_hr_bin)) +
  # geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  # geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~new.reg)
ggsave(file.path("new plots", paste0("crep20.", "new.reg", ".png")), height = 9, width = 12)


ss %>% 
  ggplot() +
  geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin)) +
  # geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  # geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~new.reg)
ggsave(file.path("new plots", paste("night20", "new.reg", "png", sep = ".")), height = 9, width = 12)


ss2 %>% filter(month == 8) %>% 
  ggplot() +
  geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin, fill = split.lon)) +
  # geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  # geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~depid)
ggsave(file.path("new plots", paste("night20", "Aug.split.lon", "png", sep = ".")), height = 9, width = 12)


ss %>% filter(new.reg == "jdf") %>% 
  ggplot() +
  geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin))+#+, fill = split.lon)) +
  # geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  # geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~months.grp)
ggsave(file.path("new plots", paste("night20", "jdf.month.grps", "png", sep = ".")), height = 9, width = 12)



ss %>% filter(new.reg == "sw") %>% 
  ggplot() +
  geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin))+#+, fill = split.lon)) +
  # geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  # geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~months.grp)
ggsave(file.path("new plots", paste("night20", "sw.month.grps", "png", sep = ".")), height = 9, width = 12)




ss %>% filter(months.grp == "JunJul") %>% 
  ggplot() +
  geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin))+#+, fill = split.lon)) +
  # geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  # geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~new.reg)
ggsave(file.path("new plots", paste("night20", "JunJul.new.reg", "png", sep = ".")), height = 9, width = 12)


ss %>% filter(months.grp == "Aug") %>% 
  ggplot() +
  geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin))+#+, fill = split.lon)) +
  # geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  # geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~new.reg)
ggsave(file.path("new plots", paste("night20", "Aug.new.reg", "png", sep = ".")), height = 9, width = 12)


ss %>% filter(months.grp == "SepOct") %>% 
  ggplot() +
  geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin))+#+, fill = split.lon)) +
  # geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  # geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~new.reg)
ggsave(file.path("new plots", paste("night20", "SepOct.new.reg", "png", sep = ".")), height = 9, width = 12)


unique(ss2$new.reg)
ss %<>% mutate(new.grps = paste(new.reg, months.grp, sep ="_")
)


ss %>% #filter(ne == "SepOct") %>% 
  ggplot() +
  geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin))+#+, fill = split.lon)) +
  # geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  # geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(.~new.grps)
ggsave(file.path("new plots", paste("night20", "new.grps", "png", sep = ".")), height = 9, width = 12)


ss %>% #filter(ne == "SepOct") %>% 
  ggplot() +
  geom_boxplot(aes(x = night,  y = prop_in_depth20_in_hr_bin, fill = new.reg)) +
  # geom_text(data = tx, aes(x = crep30, y=105,label = depid), colour = "blue")+
  # geom_text(data = tx, aes(x = crep30, y=-2,label = hr_bin), colour = "red")+
  facet_wrap(months.grp~depid, nrow = 4)
ggsave(file.path("new plots", paste("night20", "months.grp", "depid.new.reg", "png", sep = ".")), height = 9, width = 12)


# Send to CM so she can use the same astro/crep for speed data
# ss %>% write.csv("data/shared/dep.data.depth.hr.bins.prop.astro.ss.csv")

ss <- dep.data.depth.hr.bins.prop.astro %>%
  filter(area == "salishsea") %>% # 3064209 x 50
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
temp <- ss %>% dplyr::select(depid, dttz, Lat, Long, p, speedJJ, speedFn, night, orig.astronomical, astro.30min, crep30)

temp %>% saveRDS("data/shared/dep.data.depth.hr.bins.prop.astro.ss.rds")
