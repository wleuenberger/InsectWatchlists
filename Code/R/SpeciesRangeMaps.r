# Data from Mike regarding species ranges
# To get a specific species' range map, subset the shapefile to the binomial of interest (using "_" between genus and specific epithet). 

# Load packages
library(tidyverse)
library(terra)

s <- vect('Data/NA_ButterflyRangeMaps/na_rm_albers.shp')

Pj <- terra::subset(s, s$binomial == 'Papilio_joanae')
terra::writeVector(Pj, filename = 'Data/map_extract/papilio_joanae.shp')

El <- terra::subset(s, s$binomial == 'Erora_laeta')
terra::writeVector(El, filename = 'Data/map_extract/erora_laeta.shp')

Pc <- terra::subset(s, s$binomial == 'Pyrgus_centaureae')
terra::writeVector(Pc, filename = 'Data/map_extract/pyrgus_centaureae.shp')

# Amblyscirtes linda is inlcuded as Amblyscirtes aenus
Al <- terra::subset(s, s$binomial == 'Amblyscirtes_aenus')
terra::writeVector(Al, filename = 'Data/map_extract/amblyscirtes_aenus.shp')
Al <- terra::subset(s, s$binomial == 'Amblyscirtes_linda')
terra::writeVector(Al, filename = 'Data/map_extract/amblyscirtes_linda.shp')

Nm <- terra::subset(s, s$binomial == 'Neonympha_mitchellii')
terra::writeVector(Nm, filename = 'Data/map_extract/neonympha_mitchellii.shp')

Hd <- terra::subset(s, s$binomial == 'Hesperia_dacotae')
terra::writeVector(Hd, filename = 'Data/map_extract/hesperia_dacotae.shp')

Ed <- terra::subset(s, s$binomial == 'Erebia_discoidalis')
terra::writeVector(Ed, filename = 'Data/map_extract/erebia_discoidalis.shp')
