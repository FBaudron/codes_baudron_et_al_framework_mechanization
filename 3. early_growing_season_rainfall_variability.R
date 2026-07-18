# This script assumes that the daily GeoTIFF files have been downloaded
# and stored in the directory defined below, preserving the original
# CHIRPS filenames (e.g. chirps-v2.0.1981.11.01.tif).

# Download from:
# https://data.chc.ucsb.edu/products/CHIRPS-2.0/


# CLEAR ENVIRONMENT ------------------------------------------------------------

rm(list = ls())


# LOAD PACKAGES ----------------------------------------------------------------

library(terra)
library(geodata)


# SETTINGS----------------------------------------------------------------------

path = "D:/Mes Donnees/0. Publi/1. HAFIZ/Analysis/Data"
rain_dir = file.path(path, "rainfall")

years = 1982:2024


# AOI---------------------------------------------------------------------------

aoi = geodata::gadm(country = "ZWE", level = 0, path = tempdir())


# CHECK DATA--------------------------------------------------------------------

n_tif = length(list.files(rain_dir, pattern = "\\.tif$"))


# PROCESS YEARS-----------------------------------------------------------------

annual_cvs = list()

for (y in years) {
  files = c()
  # November and December of previous year
  for (m in c("11", "12")) {
    for (d in 1:3) {
      files = c(
        files,
        file.path(
          rain_dir,
          sprintf(
            "chirps-v2.0.%d.%s.%d.tif",
            y - 1,
            m,
            d)))}}
  # January of current year
  for (d in 1:3) {
    files = c(
      files,
      file.path(
        rain_dir,
        sprintf(
          "chirps-v2.0.%d.01.%d.tif",
          y,
          d)))}
  # Load rasters
  r = rast(files)
  r[r < 0] = NA
  # Annual coefficient of variation
  annual_mean = mean(r)
  annual_sd = app(
    r,
    sd,
    na.rm = TRUE)
  annual_cv = annual_sd / annual_mean
  annual_cvs[[as.character(y)]] = annual_cv
}


# LONG-TERM MEAN OF ANNUAL CVs--------------------------------------------------

cv_stack = rast(annual_cvs)
longterm_cv = mean(cv_stack, na.rm = TRUE)


# CROP AND MASK TO ZIMBABWE-----------------------------------------------------

longterm_cv = crop(longterm_cv, aoi)
longterm_cv = mask(longterm_cv,aoi)


# PLOT--------------------------------------------------------------------------

plot(longterm_cv, main = "Long-term Nov-Jan CV")
plot(aoi, add = TRUE)


# SAVE OUTPUT-------------------------------------------------------------------

writeRaster(longterm_cv, file.path(path, "zw-rainfall-cv.tif"), overwrite = TRUE)

