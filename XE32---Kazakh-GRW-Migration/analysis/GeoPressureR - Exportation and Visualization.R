###########################################
###Kazakh GRW GeoPressureR Visualization###
###########################################

#Load Saved Project

id <- "XE32"
setwd("C:/Users/je3301an/Work Folders/Desktop/PhD/Projects/GRW - Kazakh migration - 2024/GeoPressureTemplate-main/GeoPress-Kazakh-GRW-main")
library(GeoPressureR)
load("./data/interim/XE32.Rdata")

###

#############
#Export data#
#############

# Compute summary stats of altitude, grouped by stap_id
stap <- merge(
  tag$stap,
  data.frame(
    stap_id = sapply(split(pressurepath$stap_id, pressurepath$stap_id), median),
    alt_mean = sapply(split(pressurepath$altitude, pressurepath$stap_id), \(x) round(mean(x), 1)),
    alt_med = sapply(split(pressurepath$altitude, pressurepath$stap_id), \(x) round(median(x), 1)),
    alt_min = sapply(split(pressurepath$altitude, pressurepath$stap_id), \(x) round(min(x), 1)),
    alt_max = sapply(split(pressurepath$altitude, pressurepath$stap_id), \(x) round(max(x), 1))
  )
)

# The duration can also be computed with
#stap$duration <- round(stap2duration(stap), 2)

#write.csv(stap, glue::glue("./data/processed/{tag$param$id}/stap.csv"), row.names = FALSE)

###

# Export flights
pp_f <- pressurepath[pressurepath$stap_id != round(pressurepath$stap_id), ]
pp_f$stap_s <- floor(pp_f$stap_id)
pp_f$stap_t <- ceiling(pp_f$stap_id)

flight <- merge(
  stap2flight(tag$stap),
  data.frame(
    stap_s = sapply(split(pp_f$stap_s, pp_f$stap_s), median),
    stap_t = sapply(split(pp_f$stap_t, pp_f$stap_s), median),
    alt_mean = sapply(split(pp_f$altitude, pp_f$stap_s), \(x) round(mean(x), 1)),
    alt_med = sapply(split(pp_f$altitude, pp_f$stap_s), \(x) round(median(x), 1)),
    alt_min = sapply(split(pp_f$altitude, pp_f$stap_s), \(x) round(min(x), 1)),
    alt_max = sapply(split(pp_f$altitude, pp_f$stap_s), \(x) round(max(x), 1))
  )
)

#write.csv(flight, glue::glue("./data/processed/{tag$param$id}/flight.csv"), row.names = FALSE)

###

# Export Maps

#terra::writeRaster(rast.map(tag$map_pressure),
                   glue::glue("./data/processed/{tag$param$id}/map_pressure.tif"),
                   filetype = "GTiff", overwrite = TRUE
)
#terra::writeRaster(rast.map(marginal),
                   glue::glue("./data/processed/{tag$param$id}/map_marginal.tif"),
                   filetype = "GTiff", overwrite = TRUE
)

###

# Export Parameters (for reproducibility)

#write(jsonlite::toJSON(graph$param, auto_unbox = TRUE, pretty = TRUE, force = TRUE),
      file = glue::glue("./data/processed/{tag$param$id}/param.json")
)

###







###############
#Visualization#
###############

# MoveVis Animation

#devtools::install_github("16EAGLE/moveVis") #Install the package
library(moveVis)

path_most_likely$duration <- stap2duration(path_most_likely)

m <- df2move(path_most_likely,
             proj = "+init=epsg:4326 +proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0",
             x = "lon", y = "lat", time = "start", track_id = "j"
)

# Use midday position rather than midnight (while the bird could be flying)
m <- align_move(m, res = 24, unit = "hours", digit = 12)

# remove the long equipement and retrieval period duration
m <- subset_move(m,
                 from = max(min(m$time), tag$stap$end[1] - 3 * 60 * 60 * 24),
                 to = min(max(m$time), tail(tag$stap$start, 1) + 3 * 60 * 60 * 24)
)

# Create frames
frames <- frames_spatial(m, equidistant = TRUE, ext = raster::extent(tag$param$tag_set_map$extent)) |>
  add_labels(x = "lon", y = "lat") |> # add some customizations, such as axis labels
  add_timestamps(type = "label", size = 6) |>
  add_progress()


?frames_spatial

#Why doesn't this work?

#Plot one frame to check
plot(frames[[100]])

###

#




library(raster)
map_pressure<-"./data/processed/XE32/map_pressure.tif"
imported_raster=raster(map_pressure)

map_pressure <- raster("./data/processed/XE32/map_pressure.tif")

install.packages("tmap")
library(tmap)
tm_shape(map_pressure)+
  tm_raster()

