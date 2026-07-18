# further information at:
# https://www.reagro.org/recipes/access.html


# CLEAR ENVIRONMENT ------------------------------------------------------------

rm(list = ls())


# LOAD PACKAGES ----------------------------------------------------------------

library(terra)
library(sp)
library(geodata)
library(gdistance)


# SET DIRECTORY AND DEFINE PATH-------------------------------------------------

setwd("D:/Mes Donnees/0. Publi/1. HAFIZ/Analysis")
path = "D:/Mes Donnees/0. Publi/1. HAFIZ/Analysis/Data"


# LOAD DATA---------------------------------------------------------------------

all_lc = rast("Data/zwe_landcover_classes.tif")
zim_cities = read.csv("Data/zw.csv")

# from geodata
zim_alt = geodata::elevation_30s("Zimbabwe", path = path)
zim = geodata::gadm("ZWE", level = 1, path = path)
roads = geodata::osm("Zimbabwe", "highways", path = path)


# ELEVATION & SLOPE-------------------------------------------------------------

all_slope = terrain(zim_alt, v = "slope", unit = "radians", neighbors = 8)


# decay coefficient
decay = 1.5
slope_cost = exp(decay * tan(all_slope))
names(slope_cost) = "slope_cost"


# ROAD COST SURFACE-------------------------------------------------------------

roads = simplifyGeom(roads, tolerance = 0.01)


# assign travel cost to road classes
speed_lookup = c(
  primary   = 0.001,
  secondary = 0.0015,
  tertiary  = 0.002)

roads$speed = speed_lookup[roads$highway]


# rasterize roads
rd_cost = rasterize(roads, all_slope, field = roads$speed)


# LAND-COVER TRAVEL COST--------------------------------------------------------

# assign travel cost to land-cover classes
classes = sort(na.omit(unique(values(all_lc))))

rc = data.frame(from = classes, to = 0.02)

rc$to[rc$from %in% c(190,200)] = 0.01
rc$to[rc$from == 160] = 0.03
rc$to[rc$from %in% c(40,50,70)] = 0.04
rc$to[rc$from == 170] = 0.05
rc$to[rc$from == 210] = 0.11
rc$to[rc$from == 220] = 0.13

all_lc_cost = classify(all_lc, rc)


# LAND-COVER COST SURFACE-------------------------------------------------------

lc_cost = aggregate(all_lc_cost, 3, mean)
lc_cost = resample(lc_cost, all_slope)


# COMBINING ALL TRAVEL COSTS----------------------------------------------------

# combine cost layers
all_cost = c(rd_cost, lc_cost)
cost = min(all_cost,na.rm = TRUE) * slope_cost


# MARKET ACCESS-----------------------------------------------------------------

# load data
cost_raster = raster::raster(cost)
conductance = 1 / cost_raster

trans = transition(conductance, transitionFunction = mean, directions = 8)
trans = geoCorrection(trans, type = "c")


# CITIES------------------------------------------------------------------------

zim_cities = subset(zim_cities, population > 50000)

lat = zim_cities$lat
lon = zim_cities$lng

spCities = SpatialPoints(cbind(lon, lat),
  proj4string = CRS("+proj=longlat +datum=WGS84"))



# ACCESSIBILITY-----------------------------------------------------------------

Ac = accCost(trans, fromCoords = spCities)

AA = clamp(rast(Ac) / 60, lower = 0, upper = 24)

AA = crop(AA, zim)
AA = mask(AA, zim)


# PLOT--------------------------------------------------------------------------

plot(AA, main = "Market access (hr)", axes = FALSE, cex.main = 1.8)
lines(zim)
lines(roads)
points(spCities, col = "blue", pch = 20, cex = 1.5)
points(31.05337, -17.82772, pch = 21, bg = "orangered", cex = 2)
points(28.58333, -20.15000, pch = 21, bg = "orangered", cex = 2)


writeRaster(AA, "Data/zwe-market-access.tif", overwrite = TRUE)



