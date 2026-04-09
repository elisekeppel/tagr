# rm(list = ls(all = T))
source(file.path(dir, "R/0_Setup.R"))

# load data 

#-------------------------------------------------------------------------------
# LOAD COASTLINE
#-------------------------------------------------------------------------------
coast <- read_sf("C:/users/keppele/documents/cemore/analysis/cemore_sdm/shapefiles/BC_AK_WA_union_polygon.shp") # incl WA AK
# coast_lr <- read_sf("C:/users/keppele/documents/cemore/analysis/cemore_sdm/shapefiles/coast_lr.shp") cropped to study area
coast_lr <- read_sf("C:/users/keppele/documents/cemore/analysis/cemore_sdm/shapefiles/BC_coast_UTM9.shp") # not cropped
# coast_hr <- read_sf("C:/users/keppele/documents/cemore/analysis/cemore_sdm/shapefiles/BC_AK_WA_union_polygon_study_area.shp") # hr

#-------------------------------------------------------------------------------
# load tag data 
#-------------------------------------------------------------------------------
load(file.path(dir, "data/Data_Processed_old/locDataset.RData"))

locDataset %<>% 
    filter(Long < -130) %>%
  mutate(year = as.factor(year(dttz)), 
         month = month.abb[month(dttz)], 
         my = paste(month, year), 
         hour = hour(dttz), 
         Hour = as.factor(hour))

g <- plot_track(locData_nc, coast = coast_hr4326, colour_by = "depid", title = "North coast HW tag tracks", save = T, plot = T, alpha = 1)

locData_nc_sf <- locData_nc %>%
  filter(Long < -130) %>%
  st_as_sf(coords = c("Long", "Lat"), crs = 4326)

################################################################################
################################################################################
# plot coast inset
################################################################################
################################################################################
coast4326 <- sf::read_sf(dsn = file.path(dir,"shapefiles"), layer = "BC_coast_UTM9", quiet = T) %>%
  st_transform(4326) %>% mutate(label=c(NA, "British Columbia\n Canada"))
# st_bbox(locData_nc_sf %>% st_buffer(20000) %>% st_transform(4326)) # for inset box
inset.coord <- ggplot2::coord_sf(xlim = c(-133, -127), ylim = c(52, 55), crs = sf::st_crs(4326), expand=F ,
                                 label_graticule = "")
# for box
xlim = c(min(x$Long,na.rm = TRUE)-0.25, max(x$Long,na.rm = TRUE)+0.25)
ylim = c(min(x$Lat,na.rm = TRUE)-0.1, max(x$Lat,na.rm = TRUE)+0.1)

inset <-
  ggplot(data=coast4326) +
  geom_sf(aes(fill=FIPS_CNTRY), linewidth=0.1, colour="grey50") +
  guides(fill="none") +
  scale_fill_manual(values=c("grey80", "grey87")) +
  theme(
    plot.background = element_blank(),
    plot.margin = margin(c(0,0,0,0), unit = "npc"),
    panel.background = element_rect("white"),
    panel.border = element_rect(fill=NA, colour="black"),
    # panel.border=element_rect(colour="black", fill="transparent"),
    # panel.background = element_blank(),
    # axis.text=element_blank(),
    # plot.margin = unit(c(0,0,-1,-1), "cm"),
    
    legend.position="inside",
    legend.position.inside=c(0.3, 0.11),
    legend.key.size = unit(0.5, 'cm'),
    legend.box.margin = margin(c(0,0,0,0), unit = "npc"),
    # legend.text=element_text(size=text_size)
    # plot.background = element_rect(colour="black", fill="white")
  ) +
  # metR::scale_x_longitude(breaks = seq(-128, -122, by = 1)) +
  # metR::scale_y_latitude(breaks = seq(47, 52, by = 1), name = "") +
    geom_rect(xmin = min(xlim), ymin = min(ylim), xmax = max(xlim), ymax = max(ylim), fill = NA, colour = "red", linewidth = 1) +
    # geom_text(data=(data.frame(label="British Columbia\nCanada",y=53.5,x=-124.5)), aes(x=x, y=y, label=label), size=3) +
  # geom_sf_text(aes(label=label), nudge_y = 1, size = 25.4 / 72.27 * 12) +
  inset.coord # + labs(y=element_blank(), x = element_blank())

inset
# ggsave(plot = inset, file.path("C:/users/keppele/documents/cemore/analysis/cemore_sdm/march/paper/figs/","sar_study_area_ss_inset_purple.png"), height=5, width = 5, units="in", dpi=400)
ggsave(plot = inset, file.path("plots/north_coast/","nc_inset.png"), height=5, width = 5, units="in", dpi=400)
# knitr::plot_crop(file.path("C:/users/keppele/documents/cemore/analysis/cemore_sdm/march/paper/figs/","sar_study_area_ss_inset_purple.png"))

################################################
################################################
# combine inset and main map - never mind ;) keeping it separate
################################################
################################################
library(cowplot)
full_plot <-
  g %>%
  ggdraw() +
  draw_plot({inset + inset.coord},
            x = -0.3, y = 0.6, height = 0.25,
            hjust = 0,
            vjust = 0) 
full_plot
