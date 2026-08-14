# Read in shapefiles and determine geographic range stats for butterflies

# Load packages
library(tidyverse)
library(magrittr)
# spatial packages
library(sf)
library(spData)  # us_states polygons
library(units)  # Nifty way to add units to columns

# List of shapefiles
HPCC <- TRUE
HPCC <- FALSE
if (HPCC == TRUE) {
    path = 'Y:/ButterflyWatchList/'
 } else {
    path = ''
}

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

# ggplot settings ####

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

# Which states are included
MWStates <- c('iowa', 'wisconsin', 'michigan', 'indiana', 
            'illinois', 'ohio', 'missouri', 'minnesota')
# Grab the polygon info for the above states
AllStates <- sf::st_as_sf(maps::map('state', plot = FALSE, fill = TRUE))
mw.states <- AllStates %>% 
    filter(ID %in% MWStates)

gsf_states <- geom_sf(data = us_states)
gsf_mwstates <- geom_sf(data = mw.states, fill = 'olivedrab3', col = 'black')

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

# Extract all files ####

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
{
  # Extract species files
  Path <- paste0(path, 'Data/map_extract')
  
  FileList <- list.files(path = Path, pattern = "*.shp")
  Files <- tibble(Path, FileList) %>%
    mutate(SpeciesNames =  str_remove(string = FileList, pattern = '.shp'),
           SpeciesNames = str_replace(SpeciesNames, '_', ' '),
           FullPath = paste0(Path, '/', FileList))
  SpeciesData <- tibble(SpeciesNames = Files$SpeciesNames,
                        iowa = NA, wisconsin = NA, michigan = NA, indiana = NA, 
                        illinois = NA, ohio = NA, missouri = NA, minnesota = NA)
}

# Asked chatgpt for functions - st_intersection and st_area were the result
# Calculate the area of the midwest
SpeciesData$MidwestArea <- st_area(mw.states) %>% sum
# Create new columns for species range area and intersection area
SpeciesData$RangeArea <- NA
SpeciesData$RangeArea %<>% set_units('m^2')
SpeciesData$IntersectArea <- NA
SpeciesData$IntersectArea %<>% set_units('m^2')

# Calculate which is further north and south
# Species' range or Midwestern region
SpeciesData$MWNorth <- NA
SpeciesData$MWNorthDist <- NA
SpeciesData$MWSouth <- NA
SpeciesData$MWSouthDist <- NA
# Find the most northern and most southern points of the Midwest
MWNorth <- st_coordinates(mw.states)[which.max(st_coordinates(mw.states)[,2]), ]
MWSouth <- st_coordinates(mw.states)[which.min(st_coordinates(mw.states)[,2]), ]
# Turn into sf objects
MWNorth <- st_sfc(st_point(c(MWNorth[1], MWNorth[2])), crs = st_crs(mw.states))
MWSouth <- st_sfc(st_point(c(MWSouth[1], MWSouth[2])), crs = st_crs(mw.states))
# Transform into UTM for calculations
MWNorthUTM <- st_transform(MWNorth, crs = 32616)
MWSouthUTM <- st_transform(MWSouth, crs = 32616)
# Grab just the latitude
MWNorthPt <- st_coordinates(MWNorthUTM)[2]
MWSouthPt <- st_coordinates(MWSouthUTM)[2]

# List to hold ggplots
gglist <- vector(mode = 'list', length = nrow(SpeciesData))

# nn.species <- 68  # HESMET / Cobweb skipper

for ( nn.species in 1:nrow(SpeciesData) ) {
    # Read in a shapefile
    # Plan to loop this later
    shapefile <- st_read(Files$FullPath[nn.species])
    speciesnames <- Files$SpeciesNames[nn.species]
    # View first few rows
    head(shapefile)
    # Plot
    # plot(shapefile)
    gsf_shapefile <- geom_sf(data = shapefile, 
                             fill = 'navy', col = 'black', alpha = 0.5)

    # st_join can do a lot of the stats we want
    # Put mw.states into WGS 84 (same as shapefile)
    mw.states %<>% st_transform(st_crs(shapefile))
    # NA's in iso3 for any joined this direction
    MW_Range <- st_join(mw.states, shapefile)
    # MW_Range

    # Join mw.states to range, then just look to see if the state is in ID or not
    Range_MW <- st_join(shapefile, mw.states)
    for ( nn.state in 1:length(MWStates) ) {
        SpeciesData[ nn.species, MWStates[nn.state] ] <- 
            MWStates[nn.state] %in% Range_MW$ID
    }

    # I think I need the intersection to calculate area
    # Asked chatgpt for functions - st_intersection and st_area were the result
    # Calculate range and intersection
    SpeciesData$RangeArea[nn.species] <- st_area(shapefile) %>% 
        sum %>% as.numeric
    SpeciesData$IntersectArea[nn.species] <- shapefile %>% 
        st_intersection(mw.states) %>% 
        st_area() %>% sum %>% as.numeric

    # Calculate which is further north and south
    # Calculate the Northern and Southern points for the species range
    RangeNorth <- st_coordinates(shapefile)[which.max(st_coordinates(shapefile)[,2]), ]
    RangeSouth <- st_coordinates(shapefile)[which.min(st_coordinates(shapefile)[,2]), ]
    # Turn into sf objects
    RangeNorth <- st_sfc(st_point(c(RangeNorth[1], RangeNorth[2])), crs = st_crs(shapefile))
    RangeSouth <- st_sfc(st_point(c(RangeSouth[1], RangeSouth[2])), crs = st_crs(shapefile))
    # Transform into UTM for calculations
    RangeNorthUTM <- st_transform(RangeNorth, crs = 32616)
    RangeSouthUTM <- st_transform(RangeSouth, crs = 32616)
    # Grab just the latitude
    RangeNorthPt <- st_coordinates(RangeNorthUTM)[2]
    RangeSouthPt <- st_coordinates(RangeSouthUTM)[2]

    SpeciesData$MWNorth[nn.species] <- max(st_coordinates(mw.states)[,2]) > 
        max(st_coordinates(shapefile)[,2])
    SpeciesData$MWNorthDist[nn.species] <- MWNorthPt - RangeNorthPt

    SpeciesData$MWSouth[nn.species] <- min(st_coordinates(mw.states)[,2]) < 
        min(st_coordinates(shapefile)[,2])
    SpeciesData$MWSouthDist[nn.species] <- MWSouthPt - RangeSouthPt

    gglist[[nn.species]] <- ggplot() +
    gsf_states +
    # gsf_mwstates +  # Comment to remove green shading
    dark_theme_minimal() +
    theme(panel.grid = element_blank()) +
    gsf_shapefile +
    ggtitle(label = paste0('Species: ', SpeciesData$SpeciesNames[nn.species], '; MW North: ', SpeciesData$MWNorth[nn.species], '; MW South: ', SpeciesData$MWSouth[nn.species]))

} 

# For presentation
# ggsave('Output/Figures/HESMET_NoMW.jpg', 
#     height = 3.5, width = 5, units = 'in')
# ggsave('Output/Figures/HESMET_wMW.jpg', 
#     height = 3.5, width = 5, units = 'in')

# Calculate proportional data 
# Do this after the species loop (so that it's only done once)
SpeciesData %<>% 
    mutate(MWProp = IntersectArea / MidwestArea,
           RangeProp = IntersectArea / RangeArea)
# MWProp = proportion of the Midwest that the species occurs in
# RangeProp = proportion of the species' range that is in the Midwest 
#   (Midwest responsibility score)

# Write to csv
# write.csv(SpeciesData, file = 'Data/Derived/SpeciesRangeData.csv',
#           row.names = FALSE)

# Save ggplots
# pdf(file = 'Output/Figures/SpeciesRangeMaps.pdf')
# for(nn.species in 1:length(gglist)) {
#     print(gglist[[nn.species]])
# }
# dev.off()









