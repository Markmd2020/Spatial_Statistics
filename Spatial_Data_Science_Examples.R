######Spatial Data Science Examples#####

#Load libraries
library(sf)
library(terra)
library(gstat)
library(stars)
library(httr)
library(osmdata)
library(tmap)
library(leaflet)
library(deldir)
library(spdep)
library(spatialreg)
library(GWmodel)
library(ggplot2)
library(dplyr)
library(cubelyr)

#Create SF Object
p1 <- st_point(c(7.35, 52.42))
p2 <- st_point(c(7.22, 52.18))
p3 <- st_point(c(7.44, 52.19))
sfc <- st_sfc(list(p1, p2, p3), crs = 'OGC:CRS84')
st_sf(elev = c(33.2, 52.1, 81.2), 
      marker = c("Id01", "Id02", "Id03"), geom = sfc)

#Reading and Writing Raster Data
tif <- system.file("tif/L7_ETMs.tif", package = "stars")
(r <- read_stars(tif))
length(r)
class(r[[1]])
dim(r[[1]])
st_bbox(r)

#Writing Raster Data to Local Disk
tf <- tempfile(fileext = ".tif")
write_stars(r, tf)

#Subsetting Data
r[,1:100, seq(1, 250, 5), 4] |> dim()
r[,1:100, seq(1, 250, 5), 4, drop = TRUE] |> dim()
filter(r, x > 289000, x < 290000)
slice(r, band, 3)

#Cropping
b <- st_bbox(r) |>
  st_as_sfc() |>
  st_centroid() |>
  st_buffer(units::set_units(500, m))
r[b]

r[b] |> st_normalize() |> st_dimensions()
r[b, crop = FALSE]
st_crop(r, b)

aperm(r, c(3, 1, 2))

#Extracting point samples
set.seed(135)
pts <- st_bbox(r) |> st_as_sfc() |> st_sample(20)
(e <- st_extract(r, pts))

circles <- st_sample(st_as_sfc(st_bbox(r)), 3) |>
  st_buffer(500)
aggregate(r, circles, max)

#Predictive Model
rs <- split(r)
trn <- st_extract(rs, pts)
trn$cls <- rep("land", 20)
trn$cls[c(8, 14, 15, 18, 19)] <- "water"
model <- MASS::lda(cls ~ ., st_drop_geometry(trn))
pr <- predict(rs, model)