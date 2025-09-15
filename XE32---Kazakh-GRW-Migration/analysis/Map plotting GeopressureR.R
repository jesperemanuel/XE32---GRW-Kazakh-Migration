##### Raster plotting ####
#https://github.com/Rafnuss/Val-Piora-Wheatear/blob/main/reports/figure_print.R#L219
#Modified from Pablo Macias Torres' script

#This scrip will plot marginal and most likely path together
library(GeoPressureR)
library(knitr)
library(tidyr)
library(leaflet)
library(ggplot2)
library(raster)
library(terra)
library(tidyterra)
library(ggrepel)
library(viridis)
library(dplyr)
library(khroma) #for colours
library(ggnewscale)
library(ggspatial)


#Start by loading the data of the bird wanted to be plotted
rm(list=ls())
id <- "XE32"
setwd("C:/Users/je3301an/Work Folders/Desktop/PhD/Projects/GRW - Kazakh migration - 2024/GeoPressureTemplate-main/GeoPress-Kazakh-GRW-main")
load("./data/interim/XE32.Rdata")

#Marginal map probability plotted for all stopovers
plot(marginal)
rastermarginal <- rast.map(marginal)
rastermarginal #It is a SpatRaster type of object, we convert it to data frame:
names(rastermarginal) #Tells us how many stopover there are
dfmarginal <- terra::as.data.frame(rastermarginal, xy = T)
str(dfmarginal)
#Now a in dfmarginal there are coordinates and the value for each stopover
# This Gather all stopover columns into a single column named 'value'
dfmarginal <- dfmarginal %>%
  gather(key = "column_name", value = "value", -x, -y)

# Remove the '#' character from the 'column_name' column & rename to stopover
dfmarginal$column_name <- gsub("#", "", dfmarginal$column_name)
dfmarginal <-  dfmarginal %>%
  rename(stopover = column_name)

str(dfmarginal)

#we remove all zero values in the prob of the marginal map:
dfmarginal$value[dfmarginal$value == 0] <- NA
dfmarginal <- na.omit(dfmarginal)
dfmarginal$stopover <- as.numeric(dfmarginal$stopover)

str(dfmarginal)

#I remove those points with very low prob
#az<-quantile(dfmarginal$value, probs = seq(0, 1, 0.1))
#az[10]
#dfmarginal$value[dfmarginal$value < az[10]] <- NA
#dfmarginal <- na.omit(dfmarginal)
#range(dfmarginal$value)

#We build the base map
p0 <- map_data("world") %>%
  ggplot(aes(long, lat)) +
  geom_polygon(aes(group = group), fill = "white", colour = "#A17FA1") +
  theme_void() +
  coord_cartesian(xlim = c(20, 77), ylim = c(-5, 55)) +
  theme(panel.background = element_rect(fill = "#E4F9FF"))
p0


#we merge both data sets, marginal probability and path most likely
path_most_likely$duration <- stap2duration(path_most_likely)
dfpath <- as.data.frame(path_most_likely)
dfpath <-  dfpath %>%
  rename(stopover = stap_id)
str(dfpath)

merged_df <- merge(dfpath, dfmarginal, by = "stopover", all.x = TRUE)
merged_df$value <- as.numeric(merged_df$value)
merged_df <- na.omit(merged_df)

merged_df <- merged_df %>%
  mutate(seasons = ifelse(start < as.POSIXct("2019-01-15"), "autumn", "spring")) #Label anything later than the given date as spring and before as autumn
str(merged_df)


#I subset the points to provide different colour schemes
spring_data <- merged_df %>% filter(seasons == "spring")
autumn_data <- merged_df %>% filter(seasons == "autumn")

#I try to create a standarised 0 to 1 values of the probabilities
range01 <- function(x){(x-min(x))/(max(x)-min(x))}
#I exclude the first known stopover with prob 1, and then add it
merged_df$values01 <- c(1, range01(merged_df[-1,]$value))
str(merged_df)

#eliminate rows with known deployed, recapture locations
merged_df <- merged_df[merged_df$values != 1, ]


###### Ploting marginal prob #####
#plotting pressure probabilities with colours by stopover
p <- p0 +
  geom_tile(data = merged_df, aes(x, y , fill = seasons, alpha = values01))+
  #scale_alpha(range = c(0, 1))+
  #scale_fill_stepsn(n.breaks = nrow(path_most_likely), #nrow(path_most_likely)/4
                    #colors = viridis::turbo(nrow(path_most_likely)),
                    #guide = "none")+ #guide_colorsteps(even.steps = T, show.limits = T)
  scale_alpha(range = c(0, 1), guide = F) + #Intensity of colouring 
  scale_fill_manual(values = c("#ad3100ff", "#f5a42aff"))
p





##### Plotting most likely path######
#I prepare the path most likely to plot it on top of the marinal probability map
path_most_likely$duration <- stap2duration(path_most_likely)
dfpath <- as.data.frame(path_most_likely)
#we remove missing rows:
dfpath <- na.omit(dfpath)
str(dfpath)
#different colours for spring and autumn migrations
dfpath <- dfpath %>%
  mutate(col = ifelse(start < as.POSIXct("2019-01-01"), "#ad3100ff", "#f5a42aff")) #Plot autumn and spring as different colours
str(dfpath)

# Replace the last occurrence of "#938059" in the `col` column; as for plotting later on
dfpath <- dfpath %>%
  mutate(col = replace(col, max(which(col == "#ad3100ff")), "#f5a42aff"))


#I get the dates of long stopovers
dfpath <- dfpath %>%
  mutate(
    dated = ifelse(duration > 5, as.POSIXct(start), NA),  #Plot dates of stopovers longer than X days of duration
    dated = ifelse(!is.na(dated), dated, NA)
    )
dfpath$dated <- as.POSIXct(dfpath$dated, origin = "1970-01-01")
dfpath$dated <- ifelse(!is.na(dfpath$dated), format(dfpath$dated, "%Y-%m-%d"), NA)

dfpath <- dfpath %>%
  mutate(
    dateend = ifelse(duration > 5, as.POSIXct(end), NA),
    dateend = ifelse(!is.na(dateend), dateend, NA)
  )
dfpath$dateend <- as.POSIXct(dfpath$dateend, origin = "1970-01-01")
dfpath$dateend <- ifelse(!is.na(dfpath$dateend), format(dfpath$dateend, "%Y-%m-%d"), NA)

dfpathtime <- dfpath
dfpathtime <- na.omit(dfpathtime)
str(dfpathtime)

dfpath$group <- 1:(nrow(dfpath))


##Trying to get labels to not overlap
    p1 <- p +
      geom_path(data = dfpath, aes(lon, lat, group = 1, colour = col, size = 2)) +
      scale_colour_identity() +
      geom_point(data = dfpath, aes(lon, lat, size = duration^(0.9)*2),pch = 21, fill = "black", col = "black", alpha = 0.3) +
      scale_size_continuous(range = c(1, 10), guide = "none") + # Adjust the range for point sizes
      ggrepel::geom_text_repel(data = dfpathtime, aes(x = ifelse((col == "#ad3100ff"),lon ,lon ), y = lat,
                                                      label = paste("start", dated)), size = 3, 
                               nudge_y = ifelse(dfpathtime$col == "#f5a42aff",  14, -14),                              
                              nudge_x = ifelse(dfpathtime$col == "#ad3100ff",  -6, -6)) +   #Position of labels
      ggrepel::geom_text_repel(data = dfpathtime, aes(x = ifelse((col == "#ad3100ff"),lon ,lon ), y = lat,
                                                     label = paste("end", dateend)), size = 3, 
                             nudge_y = ifelse(dfpathtime$col == "#f5a42aff",  12, -12),
                             nudge_x = ifelse(dfpathtime$col == "#ad3100ff",  -6, -6))  #Position of date labels




p1 <- p1+
  theme(legend.position = "none")+
  ggtitle(paste0( "Acrocephalus arundinaceus ",id))
p1

ggsave(filename = paste("./output/Terrain_mostlikelypath",id,".jpg"),
       plot = p1,
       width = 10, height = 8)

ggsave(filename = paste("./data/output/Terrain_mostlikelypath",tag$param$id,"new.pdf"),
       plot = p1,
       width = 10, height = 8)

ggsave(filename = paste("./output/figure_print/map_marginal_mostlikelypath",tag$param$id,"new.jpg"),
       plot = p1,
       width = 10, height = 8)







