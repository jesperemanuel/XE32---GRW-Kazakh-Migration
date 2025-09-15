##### CREATE TAG #####

library(GeoPressureR)
packageVersion("GeoPressureR")
library(knitr)
library(tidyr)
library(leaflet)
library(ggplot2)
library(raster)
library(terra)
library(tidyterra)
library(ggplot2)

#check that config.yml has the name of the tag

# Choose the id
rm(list=ls())
id <- "F17"

# Set the directory to the project root
knitr::opts_knit$set(root.dir = "C:/Users/pa5772ma/OneDrive - Lund University/Lund PhD/
                     R tools/GeoPressureTemplate-3/Laniuscollurio/")


# id_acc columns: "Activity date & time" and	"Act score"
# id_press columns: "Date & time"	"Pressure [hPa]"

stopifnot(id == config::get("id", config = id))
#make sure there tag is included in the configuration:
tag <- tag_create(config::get("id", id),
                  crop_start = config::get("crop_start", id),
                  crop_end = config::get("crop_end", id)
)

tag
#Check that light tab is actually OK format and has some values

    # Light data must be continuous
    # solution: create missing timings with zero values and discard these later
    tag$light$date <- as.POSIXct(tag$light$date, format = "%Y-%m-%d %H:%M:%S")
    # Create a complete sequence of timestamps
    complete_data <- expand.grid(date = seq(min(tag$light$date), max(tag$light$date), by = "5 min"))

    # Merge the complete sequence with your original data
    tag_complete <- merge(complete_data, tag$light, all.x = TRUE)
    tag_complete$date <- as.POSIXct(tag_complete$date, format = "%Y-%m-%d %H:%M:%S")

    # Replace missing values with 0, this will be later ignored when identifying twilight
    tag_complete$value[is.na(tag_complete$value)] <- 0

    tag$light <- tag_complete
    tag
            #Alternative way of creating a tag
            #tag <- tag_create(id = id,  manufacturer = "lund",
            #directory = "./data/raw-tag/X0AA/",
            #acceleration_file = "X0AA_acc.xlsx",
            #pressure_file = "X0AA_press.xlsx")

            #alternative tag created
            #tag <- structure(list(param = param_create(id = id)), class = "tag")
            #X91Dpressure <- read.csv("data/raw-tag/91D/91Dpressure.csv", header = TRUE)
            #X91Dactoscore <- read.csv("data/raw-tag/91D/91Dactoscore.csv", header = TRUE)
            #tag$pressure <- data.frame(date = as.POSIXct(strptime(paste(X91Dpressure[,2]),
            #   tz = "UTC", format = "%d/%m/%Y %H:%M")), value = X91Dpressure[,3])
            #tag$acceleration <- data.frame(date = as.POSIXct(strptime(paste(X91Dactoscore[,2]),
            #   tz = "UTC", format = "%d/%m/%Y %H:%M")), value = X91Dactoscore[,3])

    plot(tag, type = "pressure")
    plot(tag, type = "acceleration")
    plot(tag, type = "light")

    plot(tag, type = "pressure", plot_plotly = F) +
      geom_vline(
        xintercept = c(as.POSIXct(config::get("crop_start", id)),
                       as.POSIXct(config::get("crop_end", id))),
        color = "red", lwd = 1
      )



#Use tag_label_write() to initiate the label (i.e., empty label)
# and create the label file to "./data/tag-label/id.csv".
#If Error in do_one(nmeth) : NA/NaN/Inf in foreign function call (arg 1), means that there is some missing data points
tag_label_write(tag)

#Open csv and edit on https://trainset.raphaelnussbaumer.com/.
#Read the exported file with tag_label_read() to update tag$pressure
#(and, when relevant, tag$acceleration), with a new label column.
#If "Error in which(tmp, arr.ind = TRUE) : argument to 'which' is not logical" is because of light data, create some dummy data
#Light tab is needed in the correct format and year (see nightingale 90E)
tag <- tag_label_read(tag)
kable(head(tag$pressure))
#Once I have the labeled file, do this to read the label and compute stationary periods.
#tag_label_auto(tag)
tag_label(tag)

#tag_label_stap() then creates the stationary periods based on these labels:
tag <- tag_label_stap(tag)
kable(head(tag$stap))
tag$stap

plot(tag, type = "pressure", quiet = FALSE)
#raw data (grey) and the pre-processed pressure timeseries of each stationary period (colored lines).
#The pre-processing aligns the raw timeseries data to the weather reanalysis pressure data by removing outliers
#and downscaling the resolution to 1hr falling on the exact hour.

#tag_update(tag)

    ###### Pressure map generation #####
tag <- tag_set_map(tag,
                   extent = config::get("extent", id),
                   scale = config::get("scale", id),
                   known = config::get("known", id),
                   include_min_duration = config::get("include_min_duration")
)

#This function computes a likelihood map for each stationary period based on pressure measurements.
tag <- geopressure_map(tag,
                       max_sample = config::get("max_sample"),
                       margin = config::get("margin"),
                       sd = config::get("sd", id),
                       log_linear_pooling_weight = \(n) 2*log(n) / n)

#plot(tag, type = "map_pressure_mse", plot_leaflet = FALSE)
#plot(tag, type = "map_pressure_mse", plot_leaflet = TRUE)
#plot(tag, type = "map_pressure_mask")
#plot(tag, type = "map_pressure")
plot(tag$map_pressure)
#plot(tag$map_pressure, path = tag2path(tag, interp = 2))
#plot(tag$map_pressure_mask)


        ###### LIGHT #####
      tag <- twilight_create(tag, twl_thr = NULL, twl_offset = )
      plot(tag, type = "twilight")
      twilight_label_write(tag)

      tag <- twilight_label_read(tag)
      plot(tag, type = "twilight")

      #Likelihood map for light
      tag <- geolight_map(tag, twl_calib_adjust = 2)

      barW <- median(diff(tag$param$twl_calib$x)) / 2
      plot(tag$param$twl_calib)
      rect(xleft = tag$param$twl_calib$x - barW, ybottom = 0, xright = tag$param$twl_calib$x + barW, ytop = tag$param$twl_calib$y, col = gray(0.5))
      lines(tag$param$twl_calib, col = "red")

      #check the calibration fit tag$param$twl_calib
      plot(tag, type = "map_light") #light probability
      plot(tag$map_pressure) #pressure probability only
      plot(tag, type = "map") #combination of pressure and light probability







##### Graph creating ####
#most time consuming function
graph <- graph_create(tag,
                      thr_likelihood = config::get("thr_likelihood", id), # percentile express
                      thr_gs = config::get("thr_gs", id) # km/h
                      )

      #use this with wind
#graph <- graph_set_movement(graph,
#                            method = "power", #method = "power" to use the Pmech approach
#                            bird = bird_create("Lanius collurio.", mass = 0.035),
#                            low_speed_fix = config::get("movement_low_speed_fix", id))

      #use this without wind
graph <- graph_set_movement(graph,
                            method = "gamma",
                            shape = 6,
                            scale = 7,
                            low_speed_fix = 15)

plot_graph_movement(graph)
#print(graph)


###### PLOT of the products #####
library(maps)
path_most_likely <- graph_most_likely(graph)
kable(path_most_likely)
PML <- plot_path(path_most_likely,  plot_leaflet = F)
PML

path_most_likely$duration <- round(stap2duration(tag$stap),2)
write.csv(path_most_likely, file = paste("./output/PathMostLikely/pathmostlikely_",id,".csv"))

sd <- tag$param$sd[1]
minduration <- config::get("include_min_duration")

ggsave(
  filename = paste("./output/_",id, "sd", sd, "minduration",minduration, ".pdf"),
  plot = PML,
  device = NULL,
  path = NULL,
  scale = 1,
  width = 80,
  height = 150,
  units = c("mm"),
  title = id,
  dpi = 400 )

##Marginal porbability map
marginal <- graph_marginal(graph)
plot(marginal,  path = path_most_likely)
#plot(marginal, path = path_most_likely, plot_leaflet = FALSE, add=TRUE)

#Only for checking probability, no editing:
geopressureviz(tag, marginal=marginal, path=path_most_likely)


#simulated paths
path_simulation <- graph_simulation(graph,
                                    nj = 5) # Number of simulation)
plot_path(path_simulation, plot_leaflet = F)







##### Pressurepath ######
# timeseries of pressure that a tag would record on a bird traveling along a specified path (most likely path).
path <- tag2path(tag)
pressurepath <- pressurepath_create(tag, path = path)

plot_pressurepath(pressurepath)
plot_pressurepath(pressurepath, type = "hist")
plot_pressurepath(pressurepath, type = "altitude")



#save all the products
save(tag,
     graph, # format(object.size(graph), units = "MB")
     pressurepath,
     path_most_likely,
     path_simulation,
     marginal,
     file = paste("./data/interim/_", id, "sd", sd, "minduration",minduration, ".RData")
)










##### EXport to open format
#load("./data/interim/91D.Rdata")
#load("C:/Users/pa5772ma/OneDrive - Lund University/Lund PhD/
#    R tools/GeoPressureTemplate-3/Laniuscollurio/data/interim/_X0AA sd 0.8 minduration 0 .RData")

altitude <- pressurepath2altitude(pressurepath)
# Compute summary stats of altitude, grouped by stap_id
stap <- merge(
  tag$stap,
  data.frame(
    stap_id = sapply(split(altitude$stap_id, altitude$stap_id), median),
    alt_mean = sapply(split(altitude$altitude, altitude$stap_id), \(x) round(mean(x), 1)),
    alt_med = sapply(split(altitude$altitude, altitude$stap_id), \(x) round(median(x), 1)),
    alt_min = sapply(split(altitude$altitude, altitude$stap_id), \(x) round(min(x), 1)),
    alt_max = sapply(split(altitude$altitude, altitude$stap_id), \(x) round(max(x), 1))
  )
)
# The duration can also be computed with
stap$duration <- round(stap2duration(tag$stap),2)
stap$latMostLikely <- path_most_likely$lat
stap$lonMostLikely <- path_most_likely$lon

head(stap)

# Merge the stap and tag$stap data frames based on stap_id
merged_stap <- path_most_likely #to be deleted
merged_stap <- merge(stap, path_most_likely, by = "stap_id", all.x = TRUE, all.y = FALSE)
merged_stap$start <- merged_stap$start.x
merged_stap$end <- merged_stap$end.x
merged_stap$duration <- round(stap2duration(merged_stap),2)

exclude_columns <- c("start.x", "start.y", "end.x", "end.y")
# Remove the unwanted columns
merged_stap <- merged_stap[, !(names(merged_stap) %in% exclude_columns)]
rm(exclude_columns)

head(merged_stap)


##### distance calc #####
#calcualte distances between points
library(geosphere)
#The Haversine formula calculates the great-circle distance between two points on the Earth's surface
#and the result is expressed in meters
calculate_distance <- function(lat1, lon1, lat2, lon2) {
  dist <- distHaversine(c(lon1, lat1), c(lon2, lat2))
  return(dist)
}

# Create an empty vector to store distance values
distance_values <- numeric(nrow(merged_stap))

for (i in 2:nrow(merged_stap)) {
  lat1 <- merged_stap$lat[i - 1]
  lon1 <- merged_stap$lon[i - 1]
  lat2 <- merged_stap$lat[i]
  lon2 <- merged_stap$lon[i]

  dist <- calculate_distance(lat1, lon1, lat2, lon2)

  # Store the calculated distance in the vector
  distance_values[i] <- dist
}

# Add the "distance" column to the dataframe
merged_stap$distance <- distance_values

# The first row will have NA for distance; you can set it to 0 if needed
merged_stap$distance[1] <- 0

#Save the file
write.csv(merged_stap, glue::glue("./data/processed/stationary", id, "sd", sd, "minduration",minduration,".csv"),
          row.names = FALSE)

  #Flight report
altitude_f <- altitude[altitude$stap_id == 0, ]
flight <- merge(
  stap2flight(tag$stap),
  data.frame(
    stap_s = sapply(split(altitude_f$stap_s, altitude_f$stap_s), median),
    alt_mean = sapply(split(altitude_f$altitude, altitude_f$stap_s), \(x) round(mean(x), 1)),
    alt_med = sapply(split(altitude_f$altitude, altitude_f$stap_s), \(x) round(median(x), 1)),
    alt_min = sapply(split(altitude_f$altitude, altitude_f$stap_s), \(x) round(min(x), 1)),
    alt_max = sapply(split(altitude_f$altitude, altitude_f$stap_s), \(x) round(max(x), 1))
  )
)

flight

write.csv(flight, glue::glue("./data/processed/flight", id, "sd", sd, "minduration",minduration,".csv")
          , row.names = FALSE)



##### Raster plotting ####
terra::writeRaster(rast.map(tag$map_pressure),
                   glue::glue("./data/processed/map_pressure.tif"),
                   filetype = "GTiff", overwrite = TRUE
)

terra::writeRaster (rast.map(marginal),
                   glue::glue("./data/processed/map_marginal.tif"),
                   overwrite = TRUE
)


#Marginal map probability ploted for all stopovers
rastermarginal <- rast.map(marginal)
rasterpress <- rast.map(tag$map_pressure)
names(rastermarginal) #Tells us how many
rastermarginal
dfmarginal <- terra::as.data.frame(rastermarginal, xy = T)
str(dfmarginal)

library(ggplot2)
library("tidyterra")
ggplot() +
  stat_spatraster(data = rastermarginal, aes())+
  facet_wrap(~lyr) +
  theme_minimal()

ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#15`))+
  #geom_spatraster(data = rastermarginal, aes(fill = `#5`), inherit.aes = TRUE)+
  theme_minimal()

plot2

#All stationary periods
plot1 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#1`), inherit.aes = TRUE)+
  theme_minimal()

plot2 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#2`), inherit.aes = TRUE)+
  theme_minimal()

plot3 <-ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#3`), inherit.aes = TRUE)+
  theme_minimal()

plot4 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#4`), inherit.aes = TRUE)+
  theme_minimal()

plot5 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#5`), inherit.aes = TRUE)+
  theme_minimal()

plot6 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#6`), inherit.aes = TRUE)+
  theme_minimal()

plot7 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#7`), inherit.aes = TRUE)+
  theme_minimal()

plot8 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#8`), inherit.aes = TRUE)+
  theme_minimal()

plot9 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#9`), inherit.aes = TRUE)+
  theme_minimal()

plot10 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#10`), inherit.aes = TRUE)+
  theme_minimal()

plot11 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#11`), inherit.aes = TRUE)+
  theme_minimal()

plot12 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#12`), inherit.aes = TRUE)+
  theme_minimal()

plot13 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#13`), inherit.aes = TRUE)+
  theme_minimal()

plot14 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#14`), inherit.aes = TRUE)+
  theme_minimal()

plot15 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#15`), inherit.aes = TRUE)+
  theme_minimal()

plot16 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#16`), inherit.aes = TRUE)+
  theme_minimal()

plot17 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#17`), inherit.aes = TRUE)+
  theme_minimal()

plot18 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#18`), inherit.aes = TRUE)+
  theme_minimal()

plot19 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#19`), inherit.aes = TRUE)+
  theme_minimal()

plot20 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#20`), inherit.aes = TRUE)+
  theme_minimal()

plot21 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#21`), inherit.aes = TRUE)+
  theme_minimal()

plot22 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#22`), inherit.aes = TRUE)+
  theme_minimal()

plot23 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#23`), inherit.aes = TRUE)+
  theme_minimal()

plot24 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#24`), inherit.aes = TRUE)+
  theme_minimal()

plot25 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#25`), inherit.aes = TRUE)+
  theme_minimal()

plot26 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#26`), inherit.aes = TRUE)+
  theme_minimal()

plot27 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#27`), inherit.aes = TRUE)+
  theme_minimal()

plot28 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#28`), inherit.aes = TRUE)+
  theme_minimal()

plot29 <- ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#29`), inherit.aes = TRUE)+
  theme_minimal()

plotly::subplot(
  plotly::ggplotly(plot1),
  plotly::ggplotly(plot2),
  plotly::ggplotly(plot3),
  plotly::ggplotly(plot4),
  plotly::ggplotly(plot5),
  plotly::ggplotly(plot6),
  plotly::ggplotly(plot7),
  plotly::ggplotly(plot8),
  plotly::ggplotly(plot9),
  plotly::ggplotly(plot10),
  plotly::ggplotly(plot11),
  plotly::ggplotly(plot12),
  plotly::ggplotly(plot13),
  plotly::ggplotly(plot14),
  plotly::ggplotly(plot15),
  plotly::ggplotly(plot16),
  plotly::ggplotly(plot17),
  plotly::ggplotly(plot18),
  plotly::ggplotly(plot19),
  plotly::ggplotly(plot20),
  plotly::ggplotly(plot21),
  plotly::ggplotly(plot22),
  plotly::ggplotly(plot23),
  plotly::ggplotly(plot24),
  plotly::ggplotly(plot25),
  plotly::ggplotly(plot26),
  plotly::ggplotly(plot27),
  plotly::ggplotly(plot28),
  plotly::ggplotly(plot29),
  nrows = 5, titleY = TRUE)


#comparisson between pressure probability and marginal probability:
ggplot() +
  geom_spatraster(data = rasterpress, aes(fill = `#7`), inherit.aes = TRUE)+
  theme_minimal()
ggplot() +
  geom_spatraster(data = rastermarginal, aes(fill = `#7`), inherit.aes = TRUE)+
  theme_minimal()

#This plots all the layers, but overwriting with 0 values on top of previous layers
ggplot() +
  geom_spatraster(data = rastermarginal$`#28`,  alpha = 1)+
  theme_minimal()

ggplot(rastermarginal, aes(x, y)) +
  geom_raster(aes(fill = `#3`), inherit.aes = TRUE)+
  theme_minimal()


ggplot() +
  stat_spatraster(data = rastermarginal)+
  facet_wrap(~ lyr)


##### MOVEVIS ####
library(moveVis)
library(move)
library(raster)

path_most_likely$duration <- stap2duration(path_most_likely)

m <- df2move(path_most_likely,
             proj = "+proj=longlat +datum=WGS84 +no_defs",
             x = "lon", y = "lat", time = "start", track_id = "j",
             removeDuplicatedTimestamps = TRUE)

# Use midday position rather than midnight (while the bird could be flying)
m <- align_move(m, res = 24, unit = "hours", digit = 12)

length(unique(timestamps(m)))

# remove the long equipement and retrival period duration
m <- subset_move(m,
                 from = max(min(m$time), tag$stap$end[1] - 3 * 60 * 60 * 24),
                 to = min(max(m$time), tail(tag$stap$start, 1) + 3 * 60 * 60 * 24)
)

length(unique(timestamps(m)))

get_maptypes()

m <- spTransform(m, crs("+init=epsg:3857"))

# Create frames
frames <- frames_spatial(m, equidistant = F, ext = NULL,
                         map_service = "osm", map_type = "streets") |>
  #add_labels(x = NULL, y = NULL) |> # add some customizations, such as axis labels
  add_timestamps(type = "label", size = 5) |>
  add_progress()

plot(frames[[100]])


frames <- frames_spatial(m, trace_show = TRUE, equidistant = FALSE,
                         map_service = "osm", map_type = "topographic")




animate_frames(frames, out_file = glue::glue("./output/movevis_{tag$param$id}.gif"), height = 1000, width = 1000, overwrite = T)






