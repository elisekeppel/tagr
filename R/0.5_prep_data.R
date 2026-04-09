# Spatial data setup
study.area <- read_sf(file.path(cemore.dir, "shapefiles/Full_study_area_UTM9N.shp"))
st_crs(study.area) # 3156
study.area %<>% st_transform(crs = 3005)
st_crs(study.area) # 3005
study.area %<>% st_union() %>% st_sf()
study.area %>% saveRDS(file.path(dir, paste0("data/spatial/study.area", ".rds")))
plot(study.area$geometry)

study.area5 <-  st_buffer(study.area, dist=5000)
ext <- raster::extent(study.area5) 
ext %>% saveRDS(file.path(dir, paste0("data/spatial/ext", ".rds")))
# to create coords.ext

study.area5 %<>% st_union()  # faster for sf functions and plotting
study.area5 %>% saveRDS(file.path(dir, paste0("data/spatial/study.area5", ".rds")))

coord.ext <- coord_sf(xlim = ext[1:2], ylim = ext[3:4], crs = 3005)
attributes(coord.ext)
saveRDS(coord.ext, file.path(dir, paste0("data/spatial/cemore.surveys.coord.ext", ".rds")))


#############################################
# cemore tag area
st_crs(locDataset.sf)
x <- locDataset.sf %>% filter(area == "salishsea")# %>% st_transform(4326)
# ggplot(x)+geom_sf()
ext <- raster::extent(x)
saveRDS(ext, file.path(dir, paste0("data/spatial/cemore_tag_ext", ".rds")))

coord.tag.ext <- coord_sf(xlim = ext[1:2], ylim = ext[3:4], crs = 3005)
# st_crs(coord.ext)
# attributes(coord.ext)
saveRDS(coord.tag.ext, file.path(dir, paste0("data/spatial/cemore.tag.coord.ext", ".rds")))

#############################################
ext <- data.frame(x = c(coord.ext$limits$x, coord.tag.ext$limits$x),
                        y = c(coord.ext$limits$y, coord.tag.ext$limits$y))
total_lims <- c(min(total_ext$x), max(total_ext$x), min(total_ext$y), max(total_ext$y))
total_ext  <- coord_sf(xlim = total_lims[1:2], ylim = total_lims[3:4], crs = 3005)
saveRDS(total_ext, file.path(dir, paste0("data/spatial/total_ext", ".rds")))
################################################################################
################################################################################
# Month Years
################################################################################
################################################################################

monthYears <- 
  data.frame(month = c(c(8,9,10,11,12), rep(1:12, 5)),
             year = c(rep(2020, 5), rep(2021, 12), rep(2022, 12), rep(2023, 12), rep(2024, 12), rep(2025, 12))) %>% 
  # arrange(month) %>%
  mutate(month_abb = month.abb[month],
         month_abb = factor(month_abb, levels=unique(month_abb))) %>% 
  arrange(year, month) %>% 
  mutate(year=as.numeric(year),
         monthYear=paste0(month.abb[month], year),
         monthYear = factor(monthYear, levels = unique(monthYear)))

unique(monthYears$month)
unique(monthYears$monthYear) # 65

saveRDS(monthYears, "data/monthYears2025.rds")
