################################################################################
################################################################################
# EXPLORE TAG DATA
################################################################################
################################################################################

rm(list = ls(all = T))
dir <- "C:/users/keppele/documents/cemore/analysis/ship_strike"
source(file.path(dir,"R/1_load_data.R"))

# load("data/dataset1hz.RData")
# load("data/diveDataset_Astro.RData")
# load("data/diveDataset_Feeding.RData")
# load("data/diveDataset.RData")
load(file.path(dir, "data/Data_Processed/locDataset.RData")) # 10982 x 10 oct 21, 41 depids, Sept 2024 = 3 deps in north coast
# load("data/lungeDataset.RData")
# load("data/SummaryDataset.RData")

################################################################################
# LOCATION DATA
################################################################################

#-------------------------------------------------------------------------------
# class(locDataset) # df
# dim(locDataset) # 4353   10
# unique(locDataset$depid) %>% length() # 28 as of Oct 3, 41 as of Oct 21
# names(locDataset)
# "depid"          "locNum"         "dttz"           "dt"             "tzOffset"       "Lat"            "Long"          
# "time_Diff_lag"  "time_Diff_lead" "Source"        
# "depid"          "locNum"         "dttz"           "dt"             "tzOffset"       "Lat"            "Long"          
# "time_Diff_lag"  "time_Diff_lead" "Source"         "year"           "month"          "hour"           "time_category" 

#-------------------------------------------------------------------------------
# Data outside of cemore study area (ie. north coast Sept 2024)
#-------------------------------------------------------------------------------
# z <- unique(locDataset[which(locDataset$Long > -130),]$depid)
# y <- locDataset[which(locDataset$depid %in% z),]

locDataset %<>%
  # filter(Long > -130, Lat < 54) %>% # remove points on the north coast
  mutate(
    year = year(dttz),
    f.year = as.factor(year),
    month = month(dttz),
         month_abb = factor(month.abb[month],
                        levels = c(month.abb)),
         my = paste(year, month_abb, sep = "_"),
         hour = hour(dttz),
         Hour = as.factor(hour),
         time_category =
           case_when(
             between(hour, 0,  6)  ~ "early am",
             between(hour, 6,  12) ~ "late am",
             between(hour, 12, 18) ~ "early pm",
             between(hour, 18, 24) ~ "late pm"
           ),
         area = factor(case_when(
           Long  > -126.5 ~ "salishsea",
           Long  > -130 ~ "northisland",
           !Long > -130 ~ "northcoast"
         ), levels = c("salishsea", "northcoast", "northisland"))) %>% 
  data.frame() %>% 
  arrange(year, month, depid, dttz)
# 10982 x 19

# locDataset %>% group_by(depid, area) %>% summarise(n()) %>% print(n="all")
# locDataset %>%
#   filter(area == "salishsea") %>%
#   group_by(year) %>% summarise(n()) %>% print(n="all")
# locDataset %>%
#   filter(area == "salishsea") %>%
#   group_by(month) %>% summarise(n()) %>% print(n="all")
# locDataset %>%
#   filter(area == "salishsea") %>%
#   group_by(year, month) %>% summarise(n()) %>% print(n="all")

saveRDS(locDataset, file.path(dir, "data/processing_locdata", paste0("locDataset", ".rds")))
locDataset <- readRDS(file.path(dir, "data/processing_locdata", paste0("locDataset", ".rds")))
# 10982 x 19

# # locDatasetdplyr::filter(Long > -130, Lat < 54) # remove points on the north coast 
# 
# unique(locDataset$depid) %>% length() # 28 as of Oct 3, 41 as of Oct 21 (38 in cemore primary study area)
# 
# dim(locDataset) # 10982   17
# names(locDataset)
# # "depid"          "locNum"         "dttz"           "dt"             "tzOffset"       "Lat"            "Long"          
# # "time_Diff_lag"  "time_Diff_lead" "Source"         "year"           "month"          "hour"           "time_category" 

#-------------------------------------------------------------------------------
#-------------------------------------------------------------------------------
# library("rnaturalearthdata")
# world <- ne_countries(scale = "large", returnclass = "sf")
# 
# # James' code - look at all tags
# ggplot()+
#   geom_sf(data=world)+
#   geom_sf(data = tss, colour = "yellow", fill = "yellow", alpha = 0.5) +
#   coord_sf(xlim = c(min(diveDataset$Long,na.rm = TRUE)-.5, max(diveDataset$Long,na.rm = TRUE)+.5),
#            ylim = c(min(diveDataset$Lat,na.rm = TRUE)-.5, max(diveDataset$Lat,na.rm = TRUE)+.5), expand = FALSE) +
#   geom_path(data=locDataset, aes(x=Long,y=Lat, colour = depid), linewidth=1.25) +
#   xlab("Longitude") + 
#   ylab("Latitude") + 
#   theme(panel.grid.major = element_line(color = gray(.5), linetype = "dashed", size = 0.5), 
#         panel.background = element_rect(fill = "aliceblue"))
# ggsave("exploration/tag data extent cemore only.png")
# There are a few in other locations - plot and teast them out and remove
#-------------------------------------------------------------------------------
#-------------------------------------------------------------------------------


#-------------------------------------------------------------------------------
#-------------------------------------------------------------------------------
# Get sf
#-------------------------------------------------------------------------------
#-------------------------------------------------------------------------------
locDataset.sf <- locDataset %>%
  mutate(date = date(dttz)) %>%
  st_as_sf(coords = c("Long", "Lat"), crs = 4326) %>%
  st_transform(crs = 3005)
# 10982 x 19
# st_crs(locDataset.sf)

saveRDS(locDataset.sf, file.path(dir, "data/processing_locdata", paste0("locDataset.sf", ".rds")))
locDataset.sf <- readRDS(file.path(dir, "data/processing_locdata", paste0("locDataset.sf", ".rds")))
# 10982 x 19

locDatasetLines.sf <- locDataset.sf %>%
  group_by(depid, area, year, my, month, month_abb, date, Hour) %>%
  dplyr::summarize(do_union=FALSE) %>%
  sf::st_cast("LINESTRING")
# 845 x 9
# st_crs(locDatasetLines.sf)

saveRDS(locDatasetLines.sf, file.path(dir, "data/processing_locdata", paste0("locDatasetLines.sf", ".rds")))
locDatasetLines.sf <- readRDS(file.path(dir, "data/processing_locdata", paste0("locDatasetLines.sf", ".rds")))
#-------------------------------------------------------------------------------

#-------------------------------------------------------------------------------
#-------------------------------------------------------------------------------
# Plot tracks to examine locations
#-------------------------------------------------------------------------------
#-------------------------------------------------------------------------------
# plot depids by year and month to see location for each deployment
ss.loc <- locDatasetLines.sf %>% filter(area == "salishsea")
# unique(p$depid)
# 
# g <- ggplot(data=ss.loc)+
#   # geom_sf(data = coast) +
#   xlab("Longitude") + 
#   ylab("Latitude") + 
#   theme(panel.grid.major = element_line(color = gray(.5), linetype = "dashed", linewidth = 0.5), 
#         panel.background = element_rect(fill = "aliceblue"),
#         legend.position = "bottom") +
#   annotate("text", x = 1110000, y = 440000, label = paste(nrow(p), " tags"))
# 
# # for CM US ship strike working group Dec 12, 2025
# # g + geom_sf(aes(colour = Month), linewidth=1.25) + total_ext
# # ggsave(paste0("plots/locations/tag data locations_col_Month.png"), width = 7.5, height = 7.5)
# # g + geom_sf(aes(colour = Year), linewidth=1.25) + total_ext
# # ggsave(paste0("plots/locations/tag data locations_col_Year.png"), width = 7.5, height = 7.5)
# # g + geom_sf(aes(colour = depid), linewidth=1.25) + total_ext
# # ggsave(paste0("plots/locations/tag data locations_col_depid.png"), width = 7.5, height = 7.5)
# 
# length(unique(p$depid))
# # temp remove "Mn220722-TDR20" which isn't correct in 1hz dataset
# # p %<>% filter(!depid == "Mn220722-TDR20")
# # length(unique(p$depid))
# p %>% st_drop_geometry %>% group_by(year, month) %>% summarise(n())
# cols <- RColorBrewer::brewer.pal(8, "Paired")

# temp <- locDataset.sf %>% filter(depid == "Mn200905-TDR21")
# temp %>% st_drop_geometry() %>% 
#   mutate(date = date(dttz)) %>% group_by(date, Hour) %>% 
#   summarise(n()) %>% print(n = "all")

# ggplot()+
#   geom_sf(data = coast.lr.crop) +
#   # geom_sf(data= locDataset.sf, aes(colour = factor(date(dttz))), linewidth=1.25) +
#   geom_sf(data=ss.loc, aes(colour = year), linewidth=1.25) +
#   # geom_sf(data=p[which(p$depid == "Mn220722-TDR20"),], aes(colour = depid), linewidth=1.25) +
#   # facet_grid(Year~month.abb[month])
#   # facet_wrap(year~month_abb) +
#   # scale_colour_manual(values = rep(cols,5))+
#   theme(panel.grid.major = element_line(color = gray(.5), linetype = "dashed", linewidth = 0.5), 
#         panel.background = element_rect(fill = "aliceblue"),
#         legend.position = "bottom") #+
#   # annotate("text", x = 1110000, y = 440000, label = paste(nrow(p), " tags")) +
#   # coast.lr.crop
# ggsave(paste0("plots/locations/tag data locations_col_depid.png"), width = 7.5, height = 7.5)
# facet_wrap(.~year, ncol = 1) +
# annotate("text", x = 1110000, y = 440000, label = paste("# deployments =", nrow(p), "\n in month-year")) +

# ggsave(paste0("plots/locations by month year/tag data locations_by_month_col_year.png"), width = 7.5, height = 7.5)
# ggsave(paste0("plots/locations by month year/tag data locations_by_month_col_depid.png"), width = 7.5, height = 7.5)
# ggsave(paste0("plots/locations by month year/tag data locations_by_year_col_month.png"), width = 7.5, height = 7.5)
# ggsave(paste0("plots/locations by month year/tag data locations_by_year_col_depid.png"), width = 7.5, height = 7.5)
# ggsave(paste0("plots/locations by month year/tag data locations_col_depid.png"), width = 7.5, height = 7.5)

# for(i in unique(p$my)){
#   ggplot()+
#     geom_sf(data = coast.hr) +
#     geom_sf(data=p[p$my == i,], aes(colour = depid), linewidth=1.25) +
#     xlab("Longitude") + 
#     ylab("Latitude") + 
#     theme(panel.grid.major = element_line(color = gray(.5), linetype = "dashed", size = 0.5), 
#           panel.background = element_rect(fill = "aliceblue"),
#           legend.position = "bottom") +# coord.tag.ext #+
#     annotate("text", x = 1110000, y = 440000, label = paste("# deployments =", nrow(p[p$my == i,]), "\n in", i))
#   ggsave(paste0("plots/locations by month year/tag data locations_", i, ".png"), width = 7.5, height = 7.5)
# }

#-------------------------------------------------------------------------------
#-------------------------------------------------------------------------------
# Assign locations
#-------------------------------------------------------------------------------
#-------------------------------------------------------------------------------
# ggplot()+
#   geom_sf(data = coast.lr.crop)  +
#   geom_sf(data=nc, aes(colour = area)) 
#   annotate("text", x = 1110000, y = 440000, label = paste(nrow(p)))

# add to diveData in 3b
locDataset <- locDataset %>%
  mutate(region = case_when(
    # 2017 Sep
    # depid == "mn170910-1" ~ "Central JdF",
    depid == "mn170910-1" ~ "W JdF",
    # 2019 Aug
    depid == "mn190827-1" ~ "E JdF",
    # 2020 Sep
    depid == "mn200903-2" ~ "Swiftsure",
    depid == "mn200905-2" ~ "Swiftsure",
    depid == "mn200907-2" ~ "Swiftsure",

    # depid == "Mn200905-TDR21" ~ "Swiftsure to E JdF",
    depid == "Mn200905-TDR21" ~ "Swiftsure and JdF",
    depid == "Mn200904-TDR20" ~ "W JdF",
    depid == "Mn200905-TDR22" ~ "W JdF",
    # depid == "Mn200905-TDR24" ~ "Central JdF",
    # depid == "Mn200905-TDR23" ~ "Central JdF",
    depid == "Mn200905-TDR24" ~ "W JdF",
    depid == "Mn200905-TDR23" ~ "W JdF",

    # 2021 Aug
    # depid == "Mn210824-TDR24" ~ "Swiftsure and further W",
    depid == "Mn210824-TDR24" ~ "Swiftsure and west",
    depid == "Mn210824-TDR25" ~ "Swiftsure",
    depid == "Mn210824-TDR26" ~ "Swiftsure",
    depid == "Mn210824-TDR29" ~ "Swiftsure",

    depid == "Mn210823-TDR20" ~ "W JdF",
    depid == "Mn210823-TDR21" ~ "W JdF",
    depid == "Mn210823-TDR22" ~ "W JdF",
    depid == "Mn210823-TDR23" ~ "W JdF",

    # 2021 Jun
    depid == "Mn210607-TDR20" ~ "Swiftsure",
    depid == "Mn210607-TDR21" ~ "Swiftsure",
    depid == "Mn210608-TDR23" ~ "Swiftsure",
    depid == "Mn210608-TDR24" ~ "Swiftsure",
    depid == "Mn210608-TDR25" ~ "Swiftsure",

    # 2022 Jul
    depid == "Mn220722-CAT70" ~ "E JdF",
    depid == "Mn220722-CAT71" ~ "E JdF",
    depid == "Mn220722-TDR20" ~ "E JdF",
    depid == "Mn220722-TDR22" ~ "E JdF",
    depid == "Mn220723-TDR21" ~ "E JdF",
    depid == "Mn220723-TDR23" ~ "E JdF",

    # 2022 Oct
    depid == "Mn221017-TDR20" ~ "W JdF",
    depid == "Mn221017-TDR21" ~ "W JdF",
    depid == "Mn221018-TDR23" ~ "W JdF",

    # 2023 Sep
    depid == "Mn230907-TDR20" ~ "W JdF",
    depid == "Mn230909-TDR23" ~ "W JdF",
    depid == "Mn230909-TDR24" ~ "W JdF",

    # 2025 Aug
    depid == "Mn250812-TDR22" ~ "W JdF",
    depid == "Mn250812-TDR24" ~ "W JdF"),
  region = case_when(
      area == "northcoast" ~ "northcoast",
      area == "northisland" ~ "northisland",
      area == "salishsea" ~ region
    )) %>% 
  arrange(year, month, depid, dttz)

saveRDS(locDataset, file.path(dir, "data/processing_locdata", paste0("locDataset", ".rds")))
locDataset <- readRDS(file.path(dir, "data/processing_locdata", paste0("locDataset", ".rds"))) # 10982
# 10982 x 20

# ggplot() + geom_sf(data = locDatasetLines.sf, aes(colour = loc.short)) + coord.tag.ext

locations <- locDataset %>% distinct(depid, area, region) %>% 
  mutate(loc.short = factor(case_when(
    region == "northcoast" ~ "nc",
    region == "northisland" ~ "ni",
    region == "Swiftsure and west" ~ "sw_w",
    region == "Swiftsure" ~ "sw",
    region == "Swiftsure and JdF" ~ "sw_jdf",
    region == "W JdF" ~ "wjdf",
    region == "E JdF" ~ "ejdf"
  ), levels = c("sw_w"   , "sw"  ,   "sw_jdf" ,"wjdf" ,    "ejdf" , "nc", "ni" )),
  depid.short = depid,
  depid.short = gsub("Mn", "", depid.short),
  depid.short = gsub("mn", "", depid.short),
  depid.short = gsub("TDR", "", depid.short),
  depid.short = gsub("CAT", "", depid.short),
  loc.depid = paste(loc.short, depid.short, sep = "_"))
# 41 x 6

unique(locations$loc.short)
unique(locations$depid.short)
unique(locations$loc.depid)

saveRDS(locations, file.path(dir, "data/processing_locdata", paste0("locations", ".rds")))
locations <- readRDS(file.path(dir, "data/processing_locdata", paste0("locations", ".rds")))

# locDataset.sf <- readRDS(file.path(dir, "data/processing_locdata", paste0("locDataset.sf", ".rds")))
# locDatasetLines.sf <- readRDS(file.path(dir, "data/processing_locdata", paste0("locDatasetLines.sf", ".rds")))

locDataset.sf %<>% left_join(locations) # 10982 x 23
locDatasetLines.sf %<>% left_join(locations) # 845 x 13

saveRDS(locDataset.sf, file.path(dir, "data/processing_locdata", paste0("locDataset.sf", ".rds")))
saveRDS(locDatasetLines.sf, file.path(dir, "data/processing_locdata", paste0("locDatasetLines.sf", ".rds")))

# locDataset.sf <- readRDS(file.path(dir, "data/processing_locdata", paste0("locDataset.sf", ".rds")))
# locDatasetLines.sf <- readRDS(file.path(dir, "data/processing_locdata", paste0("locDatasetLines.sf", ".rds")))

################################################################################
################################################################################
# 1. Plot locations
################################################################################
################################################################################
depid.cols <- rep(c(RColorBrewer::brewer.pal(12, "Paired"), "black"), 3)
tx <- ss.loc %>% data.frame() %>%
  dplyr::summarise(N = n_distinct(depid))
tx2 <- ss.loc %>% data.frame() %>% 
  dplyr::summarise(hrs = prettyNum(round(sum(hours_depid),0), big.mark=","))

ggplot() +
  geom_sf(data = coast.lr) +
  geom_sf(data=p, aes(colour = depid), linewidth=1.25) +
  scale_colour_manual(values = depid.cols) +
  theme(panel.grid.major = element_line(color = gray(.5), linetype = "dashed", size = 0.5), 
        panel.background = element_rect(fill = "aliceblue"),
        legend.position = "bottom") + coord.tag.ext +
  geom_text(data = tx, aes(x = 1150000, y = 398000, label = paste0(N, " deployments"))) +
  geom_text(data = tx2, aes(x = 1150000, y = 390000, label = paste0(hrs, " total hrs")))
ggsave(file.path(paste0("plots/locations/1. tag data all cemore deployments", ".png")), width = 7.5, height = 7.5)

################################################################################
# 2. By year
################################################################################
tx <- p %>% data.frame() %>% group_by(year) %>% 
  dplyr::summarise(N = n_distinct(depid))
tx2 <- p %>% data.frame() %>% group_by(year) %>% 
  dplyr::summarise(hrs = prettyNum(round(sum(hours_depid),0), big.mark=","))

ggplot() +
  geom_sf(data = coast.lr) +
  geom_sf(data=p, aes(colour = depid), linewidth=1.25) +
  scale_colour_manual(values = depid.cols) +
  theme(panel.grid.major = element_line(color = gray(.5), linetype = "dashed", size = 0.5), 
        panel.background = element_rect(fill = "aliceblue"),
        legend.position = "right") + coord.tag.ext +
  geom_text(data = tx, aes(x = 1150000, y = 398000, label = paste0(N, " deployments"))) +
  geom_text(data = tx2, aes(x = 1150000, y = 390000, label = paste0(hrs, " total hrs"))) +
  facet_wrap(.~year, ncol = 1)
ggsave(file.path(paste0("plots/locations/2.tag data all cemore deployments by year", ".png")), width = 7.5, height = 7.5)

################################################################################
# 3. By month
################################################################################
tx <- p %>% data.frame() %>% group_by(month) %>% 
  dplyr::summarise(N = n_distinct(depid))
tx2 <- p %>% data.frame() %>% group_by(month) %>% 
  dplyr::summarise(hrs = prettyNum(round(sum(hours_depid),0), big.mark=","))

ggplot() +
  geom_sf(data = coast.lr) +
  geom_sf(data=p, aes(colour = depid), linewidth=1.25) +
  scale_colour_manual(values = depid.cols) +
  theme(panel.grid.major = element_line(color = gray(.5), linetype = "dashed", size = 0.5), 
        panel.background = element_rect(fill = "aliceblue"),
        legend.position = "right") + coord.tag.ext +
  geom_text(data = tx, aes(x = 1150000, y = 398000, label = paste0(N, " deployments"))) +
  geom_text(data = tx2, aes(x = 1150000, y = 390000, label = paste0(hrs, " total hrs"))) +
  facet_wrap(.~month, ncol = 1)
ggsave(file.path(paste0("plots/locations/3.tag data all cemore deployments by month", ".png")), width = 7.5, height = 7.5)


################################################################################
# 4. JdF only - by month
################################################################################
p2 <- filter(p, loc %in% c("W JdF", "E JdF"))

tx <- p2 %>% data.frame() %>% group_by(month) %>% 
  dplyr::summarise(N = n_distinct(depid))
tx2 <- p2 %>% data.frame() %>% group_by(month) %>% 
  dplyr::summarise(hrs = prettyNum(round(sum(hours_depid),0), big.mark=","))

ggplot() +
  geom_sf(data = coast.lr) +
  geom_sf(data=p2, aes(colour = depid), linewidth=1.25) +
  scale_colour_manual(values = depid.cols) +
  theme(panel.grid.major = element_line(color = gray(.5), linetype = "dashed", size = 0.5), 
        panel.background = element_rect(fill = "aliceblue"),
        legend.position = "right") + coord.tag.ext +
  geom_text(data = tx, aes(x = 1150000, y = 398000, label = paste0(N, " deployments"))) +
  geom_text(data = tx2, aes(x = 1150000, y = 390000, label = paste0(hrs, " total hrs"))) +
  facet_wrap(.~month, ncol = 1)
ggsave(file.path(paste0("plots/locations/4.tag data JdF cemore deployments by month", ".png")), width = 7.5, height = 7.5)

################################################################################
# 5. JdF only - by year
################################################################################
p2 <- filter(p, loc %in% c("W JdF", "E JdF"))

tx <- p2 %>% data.frame() %>% group_by(year) %>% 
  dplyr::summarise(N = n_distinct(depid))
tx2 <- p2 %>% data.frame() %>% group_by(year) %>% 
  dplyr::summarise(hrs = prettyNum(round(sum(hours_depid),0), big.mark=","))

ggplot() +
  geom_sf(data = coast.lr) +
  geom_sf(data=p2, aes(colour = depid), linewidth=1.25) +
  scale_colour_manual(values = depid.cols) +
  theme(panel.grid.major = element_line(color = gray(.5), linetype = "dashed", size = 0.5), 
        panel.background = element_rect(fill = "aliceblue"),
        legend.position = "right") + coord.tag.ext +
  geom_text(data = tx, aes(x = 1150000, y = 398000, label = paste0(N, " deployments"))) +
  geom_text(data = tx2, aes(x = 1150000, y = 390000, label = paste0(hrs, " total hrs"))) +
  facet_wrap(.~year, ncol = 1)
ggsave(file.path(paste0("plots/locations/5.tag data JdF deployments by year", ".png")), width = 7.5, height = 7.5)

################################################################################
# 6. WC JdF only - by month
################################################################################
p3 <- filter(p, loc %in% c("W JdF"))

tx <- p3 %>% data.frame() %>% group_by(month) %>% 
  dplyr::summarise(N = n_distinct(depid))
tx2 <- p3 %>% data.frame() %>% group_by(month) %>% 
  dplyr::summarise(hrs = prettyNum(round(sum(hours_depid),0), big.mark=","))

ggplot() +
  geom_sf(data = coast.lr) +
  geom_sf(data=p3, aes(colour = depid), linewidth=1.25) +
  scale_colour_manual(values = depid.cols) +
  theme(panel.grid.major = element_line(color = gray(.5), linetype = "dashed", size = 0.5), 
        panel.background = element_rect(fill = "aliceblue"),
        legend.position = "right") + coord.tag.ext +
  geom_text(data = tx, aes(x = 1150000, y = 398000, label = paste0(N, " deployments"))) +
  geom_text(data = tx2, aes(x = 1150000, y = 390000, label = paste0(hrs, " total hrs"))) +
  facet_wrap(.~month, ncol = 1)
ggsave(file.path(paste0("plots/locations/6.tag data WC JdF deployments by month", ".png")), width = 7.5, height = 7.5)

################################################################################
# 7. WC JdF only - by year
################################################################################
p3 <- filter(p, loc %in% c("W JdF"))

tx <- p3 %>% data.frame() %>% group_by(year) %>% 
  dplyr::summarise(N = n_distinct(depid))
tx2 <- p3 %>% data.frame() %>% group_by(year) %>% 
  dplyr::summarise(hrs = prettyNum(round(sum(hours_depid),0), big.mark=","))

ggplot() +
  geom_sf(data = coast.lr) +
  geom_sf(data=p3, aes(colour = depid), linewidth=1.25) +
  scale_colour_manual(values = depid.cols) +
  theme(panel.grid.major = element_line(color = gray(.5), linetype = "dashed", size = 0.5), 
        panel.background = element_rect(fill = "aliceblue"),
        legend.position = "right") + coord.tag.ext +
  geom_text(data = tx, aes(x = 1150000, y = 398000, label = paste0(N, " deployments"))) +
  geom_text(data = tx2, aes(x = 1150000, y = 390000, label = paste0(hrs, " total hrs"))) +
  facet_wrap(.~year, ncol = 1)
ggsave(file.path(paste0("plots/locations/7.tag data WC JdF deployments by year", ".png")), width = 7.5, height = 7.5)


################################################################################
# 8. WC JdF only - by month and year
################################################################################
p3 <- filter(p, loc %in% c("W JdF"))

tx <- p3 %>% data.frame() %>% group_by(month, year) %>% 
  dplyr::summarise(N = n_distinct(depid))
tx2 <- p3 %>% data.frame() %>% group_by(month, year) %>% 
  dplyr::summarise(hrs = prettyNum(round(sum(hours_depid),0), big.mark=","))

ggplot() +
  geom_sf(data = coast.lr) +
  geom_sf(data=p3, aes(colour = depid), linewidth=1.25) +
  scale_colour_manual(values = depid.cols) +
  theme(panel.grid.major = element_line(color = gray(.5), linetype = "dashed", size = 0.5), 
        panel.background = element_rect(fill = "aliceblue"),
        legend.position = "right") + coord.tag.ext +
  geom_text(data = tx, aes(x = 1150000, y = 398000, label = paste0(N, " deployments"))) +
  geom_text(data = tx2, aes(x = 1150000, y = 390000, label = paste0(hrs, " total hrs"))) +
  facet_wrap(month~year, ncol = 1)
ggsave(file.path(paste0("plots/locations/8.tag data WC JdF deployments by month and year", ".png")), width = 7.5, height = 7.5)

################################################################################
# 9. All depids by new location label
################################################################################

tx <- p %>% data.frame() %>% group_by(loc) %>% 
  dplyr::summarise(N = n_distinct(depid))
tx2 <- p %>% data.frame() %>% group_by(loc) %>% 
  dplyr::summarise(hrs = prettyNum(round(sum(hours_depid),0), big.mark=","))

ggplot() +
  geom_sf(data = coast.lr) +
  geom_sf(data=p, aes(colour = depid), linewidth=1.25) +
  scale_colour_manual(values = depid.cols) +
  theme(panel.grid.major = element_line(color = gray(.5), linetype = "dashed", size = 0.5), 
        panel.background = element_rect(fill = "aliceblue"),
        legend.position = "right") + coord.tag.ext +
  geom_text(data = tx, aes(x = 1150000, y = 398000, label = paste0(N, " deployments"))) +
  geom_text(data = tx2, aes(x = 1150000, y = 390000, label = paste0(hrs, " total hrs"))) +
  facet_wrap(.~loc, ncol = 1)
ggsave(file.path(paste0("plots/locations/9.tag data all deployments by location", ".png")), width = 7.5, height = 7.5)



unique(locDataset$year) #  2021 2022 2023; oct 21 2017 2018 2019 2020 2021 2022 2023 2024 2025
unique(locDataset$month) #  "Aug" "Jul" "Oct" "Sep"; oct 21 also June
unique(locDataset$hour) %>% order() # 1  2  3  4  5  6  7  8  9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24  
unique(locDataset$depid) %>% length() # 41

locDataset %>% distinct(year, month, depid) %>% group_by(year, month) %>% summarise(n())
locDataset %>% group_by(depid, year, month, area) %>% summarise(n(), m=max(Lat)) %>% arrange(m) %>% print(n="all")

# oct 21# oct 21# oct 21
# year  month `n()`
# <fct> <chr> <int>
# 2017  Sep       1
# 2018  Sep       1
# 2019  Aug       1
# 2020  Sep       8
# 2021  Aug       8 2
# 2021  Jun       5 5
# 2022  Jul       6
# 2022  Oct       3
# 2023  Sep       3
# ***2024  Sep    3 3 - north coast
# 2025  Aug       2

loc.data.sum <- locDataset %>% group_by(Year, month, depid, area, region) %>% 
  summarise(
    hours_on = round(difftime(max(dttz), min(dttz), units = "hours"), 1),
    secs_on = round(difftime(max(dttz), min(dttz), units = "secs"), 0)) %>% print(n = "all")
# year  month depid          hours_on   secs_on    
# <fct> <chr> <chr>          <drtn>     <drtn>     
#  2017  Sep   mn170910-1      3.0 hours  10936 secs
#  2018  Sep   mn180924-1      3.3 hours  11783 secs
#  2019  Aug   mn190827-1      4.4 hours  16020 secs
#  2020  Sep   Mn200904-TDR20 69.3 hours 249646 secs
#  2020  Sep   Mn200905-TDR21 86.2 hours 310333 secs
#  2020  Sep   Mn200905-TDR22 89.3 hours 321554 secs
#  2020  Sep   Mn200905-TDR23 48.6 hours 174962 secs
#  2020  Sep   Mn200905-TDR24  8.4 hours  30183 secs
#  2020  Sep   mn200903-2      6.1 hours  21946 secs
#  2020  Sep   mn200905-2      3.2 hours  11423 secs
#  2020  Sep   mn200907-2      3.7 hours  13221 secs
#  2021  Aug   Mn210823-TDR20 34.2 hours 123072 secs 1
#  2021  Aug   Mn210823-TDR21 70.6 hours 254036 secs
#  2021  Aug   Mn210823-TDR22 27.1 hours  97607 secs
#  2021  Aug   Mn210823-TDR23 31.6 hours 113813 secs
#  2021  Aug   Mn210824-TDR24 51.5 hours 185524 secs
#  2021  Aug   Mn210824-TDR25  8.8 hours  31528 secs 1
#  2021  Aug   Mn210824-TDR26 17.8 hours  64227 secs
#  2021  Aug   Mn210824-TDR29  3.4 hours  12274 secs
#  2021  Jun   Mn210607-TDR20 10.9 hours  39105 secs 1
#  2021  Jun   Mn210607-TDR21 41.2 hours 148497 secs 1
#  2021  Jun   Mn210608-TDR23 67.8 hours 243955 secs 1
#  2021  Jun   Mn210608-TDR24 64.7 hours 232875 secs 1
#  2021  Jun   Mn210608-TDR25  1.1 hours   4070 secs 1
#  2022  Jul   Mn220722-CAT70  9.9 hours  35704 secs
#  2022  Jul   Mn220722-CAT71  6.8 hours  24588 secs
#  2022  Jul   Mn220722-TDR20  8.4 hours  30163 secs
#  2022  Jul   Mn220722-TDR22  5.2 hours  18604 secs
#  2022  Jul   Mn220723-TDR21  8.0 hours  28905 secs
#  2022  Jul   Mn220723-TDR23  4.1 hours  14775 secs
#  2022  Oct   Mn221017-TDR20 11.8 hours  42365 secs
#  2022  Oct   Mn221017-TDR21  1.1 hours   4096 secs
#  2022  Oct   Mn221018-TDR23  2.7 hours   9615 secs
#  2023  Sep   Mn230907-TDR20 12.4 hours  44646 secs
#  2023  Sep   Mn230909-TDR23  0.3 hours    947 secs
#  2023  Sep   Mn230909-TDR24  6.6 hours  23719 secs
#  ***2024  Sep   Mn240909-TDR22  7.1 hours  25692 secs
#  ***2024  Sep   Mn240909-TDR24  6.6 hours  23939 secs
#  ***2024  Sep   Mn240913-TDR20 12.4 hours  44686 secs
#  2025  Aug   Mn250812-TDR22  5.8 hours  20873 secs
#  2025  Aug   Mn250812-TDR24  2.0 hours   7043 secs

saveRDS(loc.data.sum, "summary tables/loc.data.hrs.on.rds")
write.csv(loc.data.sum, "summary tables/loc.data.hrs.on.csv")

saveRDS(locDataset, file.path(dir, "data/processing_locdata", paste0("locDataset", ".rds")))

locDataset %<>% dplyr::filter(Long > -130, Lat < 54) # remove points on the north coast 10809
saveRDS(locDataset, file.path(dir, "data/processing_locdata", paste0("locDataset_cemore", ".rds")))

# ## Make sure the spatial data look right
b = getNOAA.bathy(lon1 = min(locDataset$Long-3,na.rm=TRUE), lon2 = max(locDataset$Long+3,na.rm=TRUE), lat1 =max(locDataset$Lat+3,na.rm=TRUE), lat2 = min(locDataset$Lat-3,na.rm=TRUE),resolution = 1)
# convert bathymetry to data frame
bf = fortify.bathy(b)

## Make sure the spatial data look right
# b = getNOAA.bathy(lon1 = min(y$Long-3,na.rm=TRUE), lon2 = max(y$Long+3,na.rm=TRUE), lat1 =max(y$Lat+3,na.rm=TRUE), lat2 = min(y$Lat-3,na.rm=TRUE),resolution = 1)
# # convert bathymetry to data frame
# bf = fortify.bathy(b)


# coast_hr4326 <- coast.hr %>% st_transform(crs = 4326)
# Plot All tracks on a map
plot_track <- function(x, 
                       coast = world,
                       colour_by,
                       alpha = 1,
                       title = NULL, # = paste(depid) 
                       # line_by, 
                       facet_by = NULL,
                       ncol = NULL,
                       save = F,
                       plot = T
){
  depid <- unique(x$depid)
  # title = paste(depid, title)
  # depid <- deparse(substitute(x))
  
  if(!is.null(title)) title = paste(title)
  if(is.null(title))  title = paste(depid)
  
  # if(unique(x$area == "cemore")){
  #   coords <- coord_sf(xlim = c(-127, -122.5), ylim = c(48, 51), expand = FALSE)
  # }
  # if(!unique(x$area == "cemore")){
  coords <- coord_sf(xlim = c(min(x$Long,na.rm = TRUE)-0.5, max(x$Long,na.rm = TRUE)+0.5),
                     ylim = c(min(x$Lat,na.rm = TRUE)-0.2, max(x$Lat,na.rm = TRUE)+0.2), expand = FALSE)
  # }
  
  g <- ggplot()+
    geom_sf(data=coast)+
    # geom_sf(data = tss, colour = "yellow", fill = "yellow", alpha = 0.5) +
    
    coords +
    
    # add 200m contour
    geom_contour(data = bf, 
                 aes(x=x, y=y, z=z),
                 breaks=c(-100,-200,-300,-400),
                 # breaks=c(-200),
                 size=c(0.4),
                 colour="darkgrey", show.legend = FALSE) +
    geom_text_contour(data = bf, aes(x=x, y=y,z = z),breaks=c(-100,-200,-300,-400),
                      # geom_text_contour(data = bf, aes(x=x, y=y,z = z),breaks=c(-200),
                      show.legend = FALSE, size = 2.2, alpha = .6, nudge_y = -.002) +
    geom_path(data=x,
              aes(x=Long,y=Lat, 
                  colour = .data[[colour_by]]
                  # colour = fHour
                  # linetype = .data[[line_by]]
              ),
              alpha = alpha,
              size=2) +
    
    scale_color_discrete(name=colour_by)+
    annotation_scale(location = "bl", width_hint = 0.5) + 
    # xlab("Longitude") + 
    # ylab("Latitude") + 
    theme(panel.grid.major = element_line(color = gray(.3), linetype = "dashed", size = 0.5), 
          panel.background = element_rect(fill = "aliceblue")
          # legend.position = "bottom"
    ) +
    ggtitle(title)
  if(is.null(ncol)) ncol <- NA
  if(!is.null(facet_by)) g <- g + facet_wrap(.~.data[[facet_by]], ncol = ncol)
  
  filename <- paste("plots/individual deployment tracklines/", title, ".png", sep = "")
  print(filename)
  if(save) ggsave(filename, plot = g)
  if(plot) g
}
plot_track(x, colour_by = "Hour",  save = F, plot = T, alpha = 0.4)

# plot_track(y, coast = coast_hr4326, colour_by = "depid", title = "North coast HW tag tracks", save = F, plot = T, alpha = 1)

# one plot of all cemore study area deps coloured by year
plot_track(locDataset, colour_by = "year", title = "All_deps_by_year", save = T, plot = T, alpha = 1)
plot_track(locDataset, colour_by = "depid", title = "All_deps_by_depid", save = T, alpha = 0.4, plot = F)
plot_track(locDataset, colour_by = "depid", facet_by = "my", title = "Month-year_deps_by_depid", save = T, plot = F, alpha = 0.4, ncol = 2)
plot_track(locDataset, colour_by = "Hour", facet_by = "depid", title = "All_deps_faceted", save = T, plot = F, alpha = 1)
plot_track(locDataset, colour_by = "time_category", facet_by = "depid", title = "All_deps_faceted", save = T, plot = F, alpha = 1, ncol = 6)

#######################
# WHAT ABOUT ADDING IN PLACE IN TIDAL CYCLE??
#######################
depids <- unique(locDataset$depid)# %>% as.list()
l <- split(locDataset, locDataset$depid)

# DON'T WORK
# map(l, plot_track, colour_by = "Hour", save = T, plot = F, alpha = 0.4, title = "_hour")
# map(l, plot_track, colour_by = "Hour", save = T, plot = F, alpha = 0.4)
# map(l, plot_track)

# WORK
# plot_track(l[[1]], colour_by = "Hour", title = "_hour", save = T, alpha = 0.4, plot = F)
x <- l[[1]]
plot_track(x, colour_by = "Hour",  save = F, plot = T, alpha = 0.4)

# TRIED DIFFERENT LIST CREATION
# l <- list()
# l <- lst()
# for(i in seq_along(depids)){
#   x <- locDataset[which(locDataset$depid == depids[i]),]
#   print(unique(x$depid))
#   l[[i]] <- x}

# ??? \_0_/ ???

# SO... LOOP...
for(i in seq_along(depids)){
  x <- locDataset[which(locDataset$depid == depids[i]),]
  print(unique(x$depid))
  plot_track(x, colour_by = "Hour",  save = T, plot = F, alpha = 0.4)
}

# library(patchwork)
# p2021 + p2022 + p2023 + plot_layout(ncol = 1)
# ggsave("plots/tracklines/yearly_tracklines.png")



# # Diff in tag time on whale between loc and dive datasets
# sum(sum.depid$hours_depid) # 890.9
# sum(sum.depid$secs_depid)  # 3207124
# sum(loc.data.sum$hours_on)    # 665.4 hours
# sum(loc.data.sum$secs_on)     # 2395841
# 
# # Different tag-on time period from start time to end time (min time stamp to max time stamp) for individual tags
# # depid.times <- sum.depid %>% select(depid, hours_depid, mins_depid, secs_depid)
# div <- sum.depid %>% ungroup() %>% dplyr::select(depid, hours_depid, secs_depid)
# loc <- readRDS("summary tables/loc.data.hrs.on.rds") %>% ungroup() %>% dplyr::select(depid, hours_on, secs_on)
# 
# sum.diff.loc.div.time <- full_join(loc, div) %>%
#   mutate(diff_hours = hours_on - hours_depid, 
#          diff_secs = secs_on - secs_depid) %>% print(n = "all")
# write.csv(sum.diff.loc.div.time, paste0("summary tables/sum.diff.loc.div.time", ".csv"), row.names = F)
# 
# rm(div)
# rm(loc)

################################################################################
################################################################################
# EXPLORE TAG DATA
################################################################################
################################################################################

rm(list = ls(all = T))
dir <- "C:/users/keppele/documents/cemore/analysis/ship_strike"
source(file.path(dir, "R/1_load_data.R"))

# load("data/dataset1hz.RData")
# load("data/diveDataset_Astro.RData")
# load("data/diveDataset_Feeding.RData")
# load("data/diveDataset.RData")
# load("data/locDataset.RData")
# load("data/lungeDataset.RData")
# load("data/SummaryDataset.RData")

################################################################################
# created in 3b - new objects nov 13 - need to revise below
################################################################################
# 1. & 3. . dive data w depth bins to 5, 15, 30 and 30 m + and seqids based on depid and depth_bin
dive.data <- readRDS("data/processing_locdata/dive.data.hrs.rds") # 3207165 x 25 (41 tags)
head(dive.data)
unique(dive.data$depid) %>% length()
# 2. summarize total tag-on times for each deployment
sum.deploymenttime.depid <- readRDS(file.path("data/processing_locdata", paste0("sum.deploymenttime.depid", ".rds"))) # 41 x 11
# 3. Summarise time in each continuous hr_bin sequence in each deployment
sum.dive.data.hr.bins <- readRDS(file.path("data/processing_locdata", paste0("sum.dive.data.hr.bins", ".rds"))) # 932 x 7 (41 tags)
# 4. Summarise time in each continuous depth_bin sequence in each hr_bin in each deployment 
sum.hr.depth.bins <- readRDS(file.path(dir, "data/processing_locdata", paste0("sum.hr.depth.bins", ".rds")))
# 5a. Roll up total time within the shallow depth (and deeper than it) for each hr_bin in each deployment
sum.depth.bins.depid <- readRDS(file.path(dir, "data/processing_locdata", paste0("sum.depth.bins.depid", ".rds"))) # 931
# 5b. Roll up total time within the shallow depth (and deeper than it) for each deployment
sum.depid.hr.bins <- readRDS(file.path(dir, "data/processing_locdata", paste0("sum.depid.hr.bins", ".rds")))

# 7. summarize proportion of time in each depth_bin for each season
sum.depth.bins.season <- readRDS(file.path("data/processing_locdata", paste0("sum.depth.bins.season", ".rds")))

nrow(dive.data)

#################################################
#################################################
# 8. get sequences of hours for each deployment
#################################################
#################################################
# HOUR_ID will change every time depid and/or HOUR changes
# depth.hrs <- dive.data %>% filter(depid == depids[1]) %>% select(depid, dttz, depth_bin)
# depth.hrs <- data.frame(dive.data, hr_bin = cut(dive.data$dttz, breaks = "1 hour")) %>% 
#   arrange(depid, dttz)
# depth.hrs$dummy.id <- paste(depth.hrs$depid, depth.hrs$hr_bin,sep="-")
# n <- rle(depth.hrs$dummy.id)$length #get number of records in each sequence
# depth.hrs$seqid <- rep(c(1:length(n)),n)
# depth.hrs$seqid <- paste(depth.hrs$seqid, depth.hrs$depid, depth.hrs$hr_bin,sep="_")
# depth.hrs$dummy.id <- NULL
# lev <- unique(depth.hrs$seqid)
# depth.hrs$seqid %<>% factor(levels = lev)
# depth.hrs <- depth.hrs %>% 
#   mutate(hour = factor(hour),
#          date = date(dttz)) %>% arrange(depid, dttz)
# saveRDS(depth.hrs, "data/processing_locdata/depth.hrs.rds")
depth.hrs <- readRDS("data/processing_locdata/depth.hrs.rds") 

depids <- unique(dive.data$depid)
unique(depth.hrs$depid)

# scales::show_col(v)

scale_col_hrs <- function(...){
  ggplot2:::manual_scale(
    'colour', 
    values = setNames(
      as.vector(c(
        viridis::viridis(12), 
        rev(viridis::viridis(12, option = "A")))),
      as.vector(0:23)), 
    ...
  )
}
dep.data <- readRDS(file.path(dir, "data/processing_locdata", paste0("dep.data", ".rds"))) %>%  # 3176305 x 32
  mutate(date = date(dttz)) %>% filter(area == "salishsea")
depids <- unique(dep.data$depid)

# # plot depth v time for each depid
# for(i in depids){
#   d = depth.hrs[which(depth.hrs$depid == i),]
# 
#   ggplot(data = d) +
#     geom_path(aes(x = dttz, y = -p, group = date(dttz), colour = hour))  + # , show.legend = F
#     # scale_colour_manual(values = rep(v, n = length(unique(d$hour)))) +
#     scale_col_hrs() +
#     annotate("text", x = d$dttz[nrow(d)/2], y = -(max(d$p)), label = paste("~", round(difftime(max(d$dttz), min(d$dttz),  units = c("hours")), 1), "hours")) +
#     theme(panel.background = element_rect(fill = "grey80")) +
#     ggtitle(paste("Start time", i, as.character(min(d$dttz)), sep = ": "),
#             paste("End time", i, as.character(max(d$dttz)), sep = ": "))
#   ggsave(filename = paste0("plots/depth_profiles/depth_profile_", i, "_by_hour.png"), width = 14, height = 7)
# }

# plot depth v time for each depid - day vs night

for(i in depids){
  d = dep.data[which(dep.data$depid == i),]
  # d = dep.data[which(dep.data$depid == "Mn200905-TDR21"),]
  
  ggplot(data = d) +
    geom_path(aes(x = dttz, y = -p, group = date(dttz), colour = night))  + # , show.legend = F
    scale_colour_manual(values = c("purple", "darkblue"), name = "Day/Night") +
    annotate("text", x = d$dttz[nrow(d)/2], y = -(max(d$p)), 
             label = paste("~", round(difftime(max(d$dttz), min(d$dttz),  units = c("hours")), 1), "hours")) +
    theme(panel.background = element_rect(fill = "grey80"),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank()) +
    ggtitle(paste(unique(d$season), unique(d$year)), paste("Tag:", unique(d$depid))) +
    # paste("Start time: ", as.character(min(d$dttz)),
    #       "End time:", as.character(max(d$dttz)))) +
    labs(x=NULL, y = "Depth (m)")
  ggsave(filename = file.path(dir, paste0("plots/depth_profiles/day_night/depth_profile_", i, "_by_day_night.png")), width = 14, height = 7)
}


for(i in depids){
  d = dep.data[which(dep.data$depid == i),]
  
  ggplot(data = d) +
    geom_path(aes(x = dttz, y = -p, group = date, colour = night))  + # , show.legend = F
    scale_colour_manual(values = c("purple", "darkblue"), name = "Day/Night") +
    annotate("text", x = d$dttz[nrow(d)/2], y = -(max(d$p)), 
             label = paste("~", round(difftime(max(d$dttz), min(d$dttz),  units = c("hours")), 1), "hours")) +
    theme(panel.background = element_rect(fill = "grey80"),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank()) +
    ggtitle(paste(unique(d$season), unique(d$year)), paste("Tag:", unique(d$depid))) +
    # paste("Start time: ", as.character(min(d$dttz)),
    #       "End time:", as.character(max(d$dttz)))) +
    labs(x=NULL, y = "Depth (m)")
  # ggsave(filename = paste0("plots/depth_profiles/depth_profile_", i, "_by_day_night.png"), width = 14, height = 7)
}


depth.hrs.sum5 <- depth.hrs %>% group_by(depid, hr_bin, depth_bin5) %>% 
  summarise()


g <- ggplot(data=p)+
  geom_sf(data = coast) +
  theme(panel.grid.major = element_line(color = gray(.5), linetype = "dashed", linewidth = 0.5),
        panel.background = element_rect(fill = "aliceblue"),
        legend.position = "bottom",
        axis.text.x = element_text(angle = 0, vjust = 0.5),
        axis.text.y = element_text(angle = 90, )) +
  scale_x_continuous(breaks = seq(-126, -122, by = 1)) +
  scale_y_continuous(breaks = seq(48.2, 49.4, by = 0.4)) +
  annotate("text", x = 1107000, y = 440000, label = paste(nrow(p), " tags")) +
  labs(x=NULL, y = NULL)
# axis.text=element_blank(),


g + geom_sf(aes(colour = Month)) + total_ext
