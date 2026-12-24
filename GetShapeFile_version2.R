############# Script to get ascii file for netlogo ####################

#### set working directory ####
setwd("~/Dropbox/UNR_Research/Simulation_Model/Weather_Data/")

#### Load libraries ####
library(tidyverse)
library(sf)
library(ggplot2)
library(ggspatial)
library(raster)
packs <- list("tidyverse", "raster", "sf")
lapply(packs, require, character.only = T)
#### Read in lat long data ####
dat<-read.csv("latlong_prism.csv",header=FALSE) 
dat<-dat[-c(53),]# remove line 53 Elko Camp Ground, it is too far away from the other data points
# Transform to shape file
data <- dat %>%
  # Specify names of the lon/lat columns in the CSV to use to make geometry col
  st_as_sf(
    coords = c("V2", "V1"),
    crs = 4326
  )

example_points <- as(data, "Spatial")
example_raster <- raster(crs = crs(example_points), vals = 0,resolution = c(0.125, 0.125), ext = extent(c(-121, -116.75,38.25, 42.25))) %>% rasterize(example_points,.,field=1,fun="first",background=0) ### For resolution, I believe the unit is x y coordinates, so one unit of lat/long which is equivalent to approx. 111km so 0.125 = 13.875km x 13.875km

#### Testing adding new sub par habitat around good habitat ####
create_buffer<-matrix(1/9, nc=3, nr=3) # create matrix to buffer around main points
create_buffer[2,2]<-1 # want center cell to be 1 still
out<-focal(example_raster,w=create_buffer,pad=T,padValue=0) ### without options this adds NA's at the edge so need to add in pad and padvalue 


pdf("plot_good_habitat_test_2.pdf")
plot(out,useRaster=FALSE)
dev.off()

writeRaster(out,file="../good_bad_habitat_version2.asc",format="ascii")


r.pts <- rasterToPoints(out, spatial=TRUE)


# Assign coordinates to @data slot, display first 6 rows of data.frame
r.pts@data <- data.frame(r.pts@data, long=coordinates(r.pts)[,1],
                         lat=coordinates(r.pts)[,2])                         
head(r.pts@data) ## can use this to get the lat long for all the sites that are non-zero - print row number to keep track/order?
lat_long_data<-r.pts@data[which(r.pts@data$layer>0),]
out_csv<-cbind(lat_long_data$lat,lat_long_data$long,row.names(lat_long_data))
write.table(out_csv,"version2_prismlatlong.csv",sep=",",row.names=FALSE,col.names=FALSE,quote=FALSE)
write.table(lat_long_data,"lat_long_version2.csv",sep=",",row.names=TRUE,col.names=FALSE,quote = FALSE)


xyFromCell(out,10) ## this does the same thing as r.pts
## cell number should start being numbered from top left, then go left to right, top to bottom, the grid should be 34 by 32. 



