# trying out pkg with Keen's data
data(grid_kfs, package='shipstrike')
grid_kfs <- make_grid(xlims = c(-129.75, -128.5),
                      ylims = c(52.75, 54.1),
                      grid_int = 1.287)
bangarang::gg_kfs() + 
  geom_point(data=grid_kfs, mapping=aes(x=x, y=y), size=.5)

data(kfs_boundary)
kfs <- kfs_boundary
data(kfs_land)
land <- kfs_land

# Perform tests
newgrids <- data.frame(x = grid_kfs$x, y = grid_kfs$y)

# inKFS and inwater functions don't work
# newgrids$inkfs <- shipstrike:::inKFS(newgrids,kfs,toplot=TRUE)$inkfs
# newgrids$inwater <- inwater(newgrids,land,toplot=TRUE)$valid
# 
# # Update grid_kfs
# grid_kfs <-
#   newgrids %>%
#   dplyr::filter(inkfs == TRUE,
#                 inwater == TRUE)
# # Our spatial grid now looks like this:
#   
#   bangarang::gg_kfs() + 
#   geom_point(data=grid_kfs, mapping=aes(x=x, y=y), size=.5)

# this data is not in the pkg
# fn <- 'C:/users/keppele/documents/github/shipstrike/data-raw/AIS_2019_w_month.csv'
# df <- read.csv(fn)

data(ais_2014, package='shipstrike')
data(ais_2015, package='shipstrike')
data(ais_2018, package='shipstrike')
data(ais_2019, package='shipstrike')

data(ais, package='shipstrike')

ais <-
  ais_2019 %>%
  dplyr::filter(SOG > 3,
                SOG < 40,
                Length > 5,
                Length < 500) %>%
  dplyr::filter(Longitude >= -129.68,
                Longitude < -128.66,
                Latitude >= 52.8,
                Latitude < 53.55) %>%
  dplyr::select(vid = ID,
                type = Type,
                speed = SOG,
                length = Length,
                width = Beam,
                draft = Draught,
                datetime = UTC.Time,
                x = Longitude,
                y = Latitude) %>%
  dplyr::mutate(datetime = lubridate::ymd_hm(datetime, tz='UTC'))

# Fix obviously erroneous beam widths 
# using a length conversion factor of 0.125
# bads <- which(ais$width < 2)
# ais$width[bads] <- NA
# bads <- which(is.na(ais$width))
# if(length(bads)>0){ais$width[bads] <- ais$length[bads] * 0.125}
# 
# # Find invalid drafts
# # any draft 50% of length or deeper is invalid
# ld_ratio <- ais$draft / ais$length
# bads <- which(ld_ratio > 0.5)
# if(length(bads)>0){ais$draft[bads] <- NA}
# 
# # Any draft less than 0.2m is also invalid
# bads <- which(ais$draft < .2)
# if(length(bads)>0){ais$draft[bads] <- NA}
# 
# # Now fix invalid drafts
# # Use a 1-to-0.05 ratio as the conversion factor
# bads <- which(is.na(ais$draft))
# if(length(bads)>0){ais$draft[bads] <- ais$length[bads] * 0.05}

# Look at ais data
View(ais_2019)

nrow(ais_2019)
ais_2019$type %>% unique
# pool into just 10 types
ais_2019$vid %>% unique %>% length
ais_table(ais_2019) 

vgrid <- vessel_grid(grid_kfs, ais_2019)




