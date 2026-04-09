################################################################################
# Jan 7 not sure I'll be using this anymore...
################################################################################

# FROM 3B.R
dep.data <- readRDS(file.path("data/processing", paste0("dep.data", ".rds"))) # 3176305 x 32

dep.data.long <- dep.data %>% 
  pivot_longer(cols = c(depth_bin12, depth_bin20), names_to = "depth_bin", values_to = "shallow")
sum(is.na(dep.data.long)) # 12400774 
saveRDS(dep.data.long, file.path("data/processing", paste0("dep.data.long", ".rds"))) # 6352610 x 32
# dep.data.long <- readRDS(file.path("data/processing", paste0("dep.data.long", ".rds")))


################################################################################
################################################################################
# 3. Get time in each depth_bin for each each hr_bin for each deployment
################################################################################
################################################################################
# dep.data <- readRDS(file.path("data/processing", paste0("dep.data", ".rds"))) # 3176305 x 32

################################################################################
# 3a. Get sequences of continuous time in each depth_bin for each each hr_bin for each deployment
################################################################################
# # SEQ_ID will change every time depid, hour/hour_bin and/or depth_bin changes
dep.data.long.depth.bins <- dep.data.long %>% arrange(depid, depth_bin, dttz) %>%
  mutate(dummy.id = paste(depid, depth_bin, hr_bin, shallow, sep="-"))
n <- rle(dep.data.long.depth.bins$dummy.id)$length #get number of records in each sequence 28711
dep.data.long.depth.bins %<>% dplyr::select(-dummy.id) %>% 
  mutate(seqid_depth_hr_bin = paste(depid, depth_bin, hr_bin, shallow, rep(c(1:length(n)),n)),
         seqid_depth_hr_bin = factor(seqid_depth_hr_bin, levels = unique(seqid_depth_hr_bin)))
sum(is.na(dep.data.long.depth.bins)) # 12400774

saveRDS(dep.data.long.depth.bins, file.path("data/processing", paste0("dep.data.long.depth.bins", ".rds")))
# dep.data.long.depth.bins <- readRDS(file.path("data/processing", paste0("dep.data.long.depth.bins", ".rds"))) # 6352610 x 33


################################################################################
# 3b. Summarise time in each continuous depth_bin sequence in each hr_bin in each deployment 
################################################################################
depth.hr.seq.long <- dep.data.long.depth.bins %>% ungroup() %>% # 14450 shallow only
  group_by(depid, depth_bin, hour, hr_bin, shallow, seqid_depth_hr_bin) %>%
  summarise(start_hr.depth.seq = min(dttz),
            end_hr.depth.seq = max(dttz),
            mins_hr.depth.seq = as.numeric(round(difftime(end_hr.depth.seq, start_hr.depth.seq, units = "mins"), 1))) %>%
  filter(shallow == "shallow") %>% dplyr::select(-c(shallow, seqid_depth_hr_bin)) %>%
  arrange(depid, depth_bin, start_hr.depth.seq) %>% ungroup()
sum(is.na(depth.hr.seq.long))

saveRDS(depth.hr.seq.long, file.path("data/processing", paste0("depth.hr.seq.long", ".rds")))

################################################################################
# 3c. Roll up the times within the shallow depth for each hr_bin in each deployment
################################################################################
sum.depth.hr.bins.long <- depth.hr.seq.long %>% # 1842
  group_by(depid, hour, hr_bin, depth_bin) %>%
  summarise(mins_shallow_p_hr = sum(mins_hr.depth.seq, na.rm = T)) %>% 
  ungroup() %>% 
  left_join(hr.bins) %>% 
  mutate(prop_shallow_p_hr = round(mins_shallow_p_hr/mins_hr_bin*100), 1)
sum(is.na(sum.depth.hr.bins.long))

sum.depth.hr.bins.long <- sum.depth.hr.bins.long[c("depid", "depth_bin" ,     
                               "hr_bin" , "hour", "start_hr_bin", "end_hr_bin",
                               "mins_hr_bin", "mins_shallow_p_hr", "prop_shallow_p_hr")]
saveRDS(sum.depth.hr.bins.long, file.path(dir, "data/processing", paste0("sum.depth.hr.bins.long", ".rds")))
# sum.depth.hr.bins.long <- readRDS(file.path(dir, "data/processing", paste0("sum.depth.hr.bins.long", ".rds"))) # 1840 (931 of just shallow)


################################################################################
# 3d. Roll up total time within the shallow depth (and deeper than it) for each deployment
################################################################################

sum.depth.hr.depid.long <- sum.depth.hr.bins.long %>% 
  group_by(depid, depth_bin) %>%
  summarise(mean_mins_in_depth_hour = round(mean(mins_shallow_p_hr), 1),
            mean_prop_in_depth_hour = round(mean(mins_shallow_p_hr), 1)) %>% 
  ungroup() %>% 
  left_join(sum.depid)
saveRDS(sum.depth.hr.depid.long, file.path(dir, "data/processing", paste0("sum.depth.hr.depid.long", ".rds")))
sum.depth.hr.depid.long <- readRDS(file.path(dir, "data/processing", paste0("sum.depth.hr.depid.long", ".rds")))
################################################################################
################################################################################

# save(dep.data,
#      sum.depid,
#      dep.astro,
#      dep.data.long,
#      gg.opts,
#      hr.bins,
#      hr.bin.depth.seq,
#      hr.bin.depth,
#      file = file.path(dir, "data/processing/dep.data.Rdata"))


################################################################################
################################################################################
# ASTRO WITH LONG DATA
################################################################################
################################################################################

dep.data.long <- dep.data.long %>% left_join(sum.hr.bins.astro) # from 32 to 39
dep.data.long$orig.astronomical <- dep.data.long$astronomical
dep.data.long$astronomical <- NULL
sum(is.na(dep.data.long))

saveRDS(dep.data.long, file.path(dir, "data/processing", paste0("dep.data.long", ".rds")))
# dep.data.long <- readRDS(file.path(dir, "data/processing", paste0("dep.data.long", ".rds")))
