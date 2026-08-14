# Consolidate BAMONA data and get it ready to look at range changes

# Load packages
library(tidyverse)
library(magrittr)
library(data.table)
library(lubridate)  # Dates and times
library(ggdark)  # Dark mode plots
library(spData)  # us_states polygons
library(sf)  # simple features (GIS)
library(readxl)  # Read in excel sheets
library(units)  # Set units in case_when

# ggplot settings ####

# Which states are included
MWStates <- c('iowa', 'wisconsin', 'michigan', 'indiana', 
            'illinois', 'ohio', 'missouri', 'minnesota')
# Grab the polygon info for the above states
AllStates <- sf::st_as_sf(maps::map('state', plot = FALSE, fill = TRUE))
mw.states <- AllStates %>% 
    filter(ID %in% MWStates)

gsf_states <- geom_sf(data = us_states)
gsf_mwstates <- geom_sf(data = mw.states, fill = 'darkgreen', col = 'black')
gsf_mwstates <- geom_sf(data = mw.states, fill = 'olivedrab3', col = 'black')
gsf_mwstates_white <- geom_sf(data = mw.states, fill = 'white', col = 'black')

# Quick function for grabbing the link of a particular record
PullLink <- function(Data = CleanedData, 
                     record_number, 
                     LinkToRecord) {
    Point <- Data  %>% 
        filter(RecordNumber == record_number) %>% 
        use_series(LinkToRecord)
    return(Point)
}

# Load from file ####
# Or create from files if the loading 
if ( file.exists('Data/Derived/BAMONA_Compiled.csv') ) {
    print('Reading file')
    BAMONA <- read_csv('Data/Derived/BAMONA_Compiled.csv')
} else {
    print('Executing code')
    # Read in one file
    BAMONAone <- read_csv('Data/BAMONA/bamona_data_10_23_2025.csv')
    BAMONAone$`Observation Date` %>% table
    BAMONAone$`Specimen Type` %>% table

    # Grab all the names of files
    file.list <- list.files(path = 'Data/BAMONA', pattern = 'bamona_data_10_2*')
    # Calephelis muticum (Swamp Metalmark) didn't get downloaded. Added later
    file.list %<>% append('bamona_data_11_12_2025.csv')
    file.listDec <- list.files(path = 'Data/BAMONA', pattern = 'bamona_data_12_18*')
    file.list %<>% append(file.listDec)

    # Read in all of the files into one dataset
    BAMONA <- do.call('rbind', lapply(file.list, FUN = function(file) {
        fread(paste0('Data/BAMONA/', file), header = TRUE)
    }))

    BAMONA$`Scientific Name` %>% table
    BAMONA$`Scientific Name` %>% unique %>% sort

    # Write to a new csv
    write.csv(BAMONA, file = 'Data/BAMONA/BAMONA_Compiled.csv', row.names = FALSE)
}

# Quick glance at data
BAMONA

# Rename columns for easier referencing (no spaces)
BAMONA %<>% 
    rename(RecordNumber = `Record Number`,
           ScientificName = `Scientific Name`,
           ObservationDate = `Observation Date`,
           VerifiedDate = `Verified Date`,
           SpecimenType = `Specimen Type`,
           OrganismType = `Organism Type`,
        #    Status
           Regions = `Region(s)`,
           Latitude = `Lat/Long`,
        #    Longitude, Precision,
           LocationNotes = `Location Notes`,
           ObservationNotes = `Observation Notes`,
        #    Submitter,
           DataSource = `Data Source`,
           PartnerProject = `Partner Project`,
           UpdatedDate = `Updated Date`,
           LinkToRecord = `Link to record`
           )

# Fix one odd data point - record indicates 1982 but date is listed as 0182
# https://www.butterfliesandmoths.org/sighting_details/289335
BAMONA$ObservationDate[BAMONA$RecordNumber == 289335]  <- '05/30/1982'
BAMONA$ObservationDate[BAMONA$RecordNumber == 287929]  # Don't know the date
BAMONA$ObservationDate[BAMONA$RecordNumber %in% c(513559, 513338, 513566) ]  <- '09/08/2010'
BAMONA$ObservationDate[BAMONA$RecordNumber == 1045866]  # Don't know the date
BAMONA$ObservationDate[BAMONA$RecordNumber == 917037]  # Don't know the date

# Remove points that don't make sense
BAMONA %<>% 
    # Remove the ones that are unclear on dates
    filter(!RecordNumber %in% c(287929, 1045866, 917037)) %>% 
    # Weird lat/long
    filter(RecordNumber != 549481)  

# Remove points without a Lat/Long
BAMONA %<>% 
    filter(!is.na(Latitude), !is.na(Longitude))

# Pull out the historical points
Historical <- BAMONA %>% 
    filter(SpecimenType == 'Historical')
# Historical %>% use_series(ObservationDate) %>% unique

# Some unknown date points are Specimens, Photographs, and Sightings
UnknownDate <- BAMONA %>% 
    filter(ObservationDate == 'unknown')
UnknownDate %>% dplyr::select(SpecimenType) %>% table
UnknownDate %>% 
    filter(SpecimenType == 'Photograph') 
UnknownDate %>% 
    filter(SpecimenType == 'Specimen') %>% 
    use_series(DataSource) %>% table
UnknownDate %>% 
    filter(SpecimenType == 'Sighting') %>% 
    use_series(DataSource) %>% table
UnknownDate$LinkToRecord[UnknownDate$RecordNumber == 421110]
# Remove all of these - not clear when they're from and it's not that many
UnknownDate %<>% 
    filter(SpecimenType == 'Historical')


KnownDate <- BAMONA %>% 
    filter(ObservationDate != 'unknown')
KnownDate %>% dplyr::select(SpecimenType) %>% table
KnownDate %<>% 
    mutate(ObservationDate = ObservationDate %>% mdy(),
           Year = year(ObservationDate))

# Sleuth out some with incorrect or very early dates
# Some typos, either corrected if reasonable or deleted if unsure
# KnownDate %>% slice_min(ObservationDate,n=10)
# BAMONA %>% filter(RecordNumber == 421521) %>% use_series(LinkToRecord)

KnownDate$Year %>% table

# Remove any data points from after 2025
# There's lots of recent data, so no need to go through and see if I can
# determine dates for these
# None are super rare species
KnownDate %<>% 
    filter(Year <= 2025)

ggplot(KnownDate, aes(x = Year)) +
    geom_bar() +
    dark_theme_bw(base_size = 18) +
    geom_vline(xintercept = 1992)

KnownDate %<>% 
    mutate(Time1992 = case_when(Year < 1992 ~ 'Historical', 
                                .default = 'Contemporary'),
           Time1992 = factor(Time1992, 
                             levels = c('Historical', 'Contemporary')))

ggplot(KnownDate, aes(x = Year)) +
    geom_bar() +
    dark_theme_bw(base_size = 18) +
    # geom_vline(xintercept = 1992) +
    facet_wrap(~ Time1992, scales = 'free')

KnownDate$Time1992 %>% table

# Remove Date column (all unknown) and add 1992 column to combine dataframes
UnknownDate$ObservationDate <- NULL
UnknownDate$Time1992 <- 'Historical'

# Already had downloaded most of the added species
# Not Erebia discoidalis
# Remove duplicates
KnownDate$ScientificName[duplicated(KnownDate)]
UnknownDate$ScientificName[duplicated(UnknownDate)]
KnownDate %<>% distinct
UnknownDate %<>% distinct

# Combine into one dataframe to move forward
CleanedData <- KnownDate %>% 
    bind_rows(UnknownDate)

# Make into sf object ####
# Remove points with a 0 in Lat/Long (just a couple)
CleanedData %<>% 
    filter(Longitude != 0,
           Latitude != 0)
# Change positive points in Longitude to negative
# Some Alabama points are in Tibet, for example
CleanedData %<>% 
    mutate(Longitude = case_when(Longitude > 0 ~ Longitude * -1,
                                 .default = Longitude))
CleanedData %>% slice_max(Longitude, n = 5)

CleanedData$Time1992 %>% table
CleanedData %>% 
    filter(Time1992 == 'Historical') %>% 
    summarize(NDated = (!is.na(ObservationDate)) %>% sum,
              NUndated = is.na(ObservationDate) %>% sum)
# Look at specific records
# PullLink(record_number = 549481)

# BAMONA displays points on google maps, which uses WGS84 (EPSG:4326)
# We'll assume it's that
CleanedData %<>% st_as_sf(coords = c('Longitude', 'Latitude'), crs = 4326)

# Put in the same CRS as the us_states polygon
CleanedData %<>% st_transform(st_crs(us_states))
mw.states %<>% st_transform(st_crs(us_states))

# Filter to the contiguous US data points only
USData <- CleanedData %>% 
    st_filter(us_states)
MWData <- CleanedData %>% 
    st_filter(mw.states)

# Number of points for the methods
USData$Time1992 %>% table
USData %>% 
    filter(Time1992 == 'Historical') %>% 
    summarize(NDated = (!is.na(ObservationDate)) %>% sum,
              NUndated = is.na(ObservationDate) %>% sum)
USData %>% 
    filter(Time1992 == 'Historical',
        is.na(ObservationDate)) %>% dim
USData %>% 
    filter(Time1992 == 'Historical',
        !is.na(ObservationDate)) %>% dim

# Make one polygon for US and MW for cropping
USStateOne <- us_states %>% st_union()
MWStateOne <- mw.states %>% st_union()

# Calculate convex hull around contemporary and historical points
# Hulls <- CleanedData %>% 
#     group_by(ScientificName, Time1992) %>% 
#     summarize(geometry = st_combine(geometry)) %>% 
#     st_convex_hull()
USConcaveHulls <- USData %>% 
    group_by(ScientificName, Time1992) %>% 
    summarize(geometry = st_combine(geometry)) %>% 
    st_concave_hull(ratio = 1) %>% 
    st_intersection(USStateOne)
# Just using MW data
# Commented out because we're cropping the USConcaveHulls to the MW instead
# MWConcaveHulls <- MWData %>% 
#     group_by(ScientificName, Time1992) %>% 
#     summarize(geometry = st_combine(geometry)) %>% 
#     st_concave_hull(ratio = 1) %>% 
#     st_intersection(MWStateOne)
# Use US data but crop to MW
MWConcaveHulls <- USConcaveHulls %>% 
    st_intersection(MWStateOne)    

USConcaveHulls$Area <- st_area(USConcaveHulls)
MWConcaveHulls$Area <- st_area(MWConcaveHulls)

BAMONAAreas <- USConcaveHulls %>% 
    as_tibble %>% 
    select(ScientificName, Time1992, Area) %>% 
    rename(US = Area)
MWAreas <- MWConcaveHulls %>% 
    as_tibble %>% 
    select(ScientificName, Time1992, Area) %>% 
    rename(MW = Area)
BAMONAAreas %<>% left_join(MWAreas)

BAMONAAreas %<>% 
    pivot_longer(cols = c(US, MW), 
                 names_to = 'Region', 
                 values_to = 'Area') %>% 
    pivot_wider(#id_cols = Time1992, 
                names_from = Time1992, 
                values_from = Area)

# Read in names to link with Alpha codes
Listings <- read_excel('Data/Listings/Listings.xlsx')
Listings <- Listings %>% 
    select(Species, ScientificName, CommonName, BAMONA)
# Read in additional species
Extra <- read_csv('Data/Listings/SpeciesFromDave.csv')
Names <- read_csv('FromChapterOne/Traits/BflyNames.csv')
Extra %<>% 
    left_join(Names[,c('UMD_Code','Common Name')], 
        by = c('CommonName' = 'Common Name'))
Extra %<>% 
    rename(Species = UMD_Code) %>% 
    mutate(Species = case_when(
        # Names from BflyNames that didn't match the common names
        ScientificName == 'Amblyscirtes linda' ~ 'AMBLIN',
        ScientificName == 'Lycaeides melissa samuelis' ~ 'S-LYSA',
        # Codes that I'm adding but are novel (don't belong to a different spp)
        ScientificName == 'Lycaeides idas nabokovi' ~ 'S-LYID',
        ScientificName == 'Pyrgus centaureae wyandot' ~ 'S-PYCE',
        ScientificName == 'Atrytone arogos iowa' ~ 'S-ATAR',
        .default = Species
    ))
Extra %<>% 
    mutate(BAMONA = ScientificName) %>% 
    select(Species, CommonName, ScientificName, BAMONA)
Listings %<>% 
    rbind(Extra)
BAMONAAreas %<>% 
    rename(BAMONASciName = ScientificName)
BAMONAAreas %<>% 
    mutate(BAMONASciName = BAMONASciName %>% str_to_sentence()) %>% 
    left_join(Listings, 
              by = join_by('BAMONASciName' == 'BAMONA'))

# Will need to figure out Dakota Skipper (Hesperia dacotae)
# Looks extirpated/not picked up on BAMONA
# Still extant but very rare; not in Chapter 1 either
# And Erebia mancinus (Taiga alpine)
# Taiga alpine looks like it's mainly in Canada, occasionally MN
BAMONAAreas %>% 
    filter(is.na(Contemporary) | is.na(Historical))

# Look for Hesperia dacotae in Contemporary
CleanedData %>% 
    filter(ScientificName == 'Hesperia dacotae',
           Time1992 == 'Contemporary') 
# There are points in US but not in MW
BAMONAAreas %<>% 
    mutate(Contemporary = case_when(BAMONASciName == 'Hesperia dacotae' &
                                        Region == 'MW' ~ 
                                        0 %>% set_units('m^2'), 
                                        .default = Contemporary))
BAMONAAreas %>% 
    filter(BAMONASciName == 'Hesperia dacotae')

# Look at Erebia mancinus
CleanedData %>% 
    filter(ScientificName == 'Erebia mancinus') %>% 
    ggplot() +
        gsf_states +
        geom_sf(aes(color = RecordNumber %>% as.factor))
# Only two historical points are in the continental US
# Both in MN. The area of two points is 0 since it's a line, not a polygon
# Probably just exclude this species from analyses; 
# can say that there's fewer observations in contemporary time

BAMONAAreas %<>% 
    mutate(RangeChange = Contemporary / Historical)

# Take a look - a few incrased, most stable, some down to zero
BAMONAAreas %>% 
    ggplot(aes(x = Region, y = RangeChange)) +
        geom_jitter() +
        dark_theme_bw()
# A few NA's - mostly in subspecies. 

# Save csv
# write.csv(BAMONAAreas,
#           file = 'Data/Derived/BAMONAAreas.csv',
#           row.names = FALSE)


# Make plots of contemporary and historical ranges
Spp <- USData$ScientificName %>% unique
Spp[!Spp %in% unique(MWData$ScientificName)]
# We don't need Limenitis arthemis arizonensis, so just use MWData names
Spp <- MWData$ScientificName %>% unique

# List to hold ggplots
gglistUS <- vector(mode = 'list', length = length(Spp))
gglistMW <- vector(mode = 'list', length = length(Spp))

HESMET <- which(Spp == 'Hesperia metea')
nn.species <- HESMET

for ( nn.species in 1:length(Spp) ) {
    # Pull out one species at a time
    # SppHulls <- Hulls %>% 
    #     filter(ScientificName == Spp[nn.species])
    USSppPts <- USData %>% 
        filter(ScientificName == Spp[nn.species])
    USSppConcave <- USConcaveHulls %>% 
        filter(ScientificName == Spp[nn.species])
    MWSppPts <- MWData %>% 
        filter(ScientificName == Spp[nn.species])
    MWSppConcave <- MWConcaveHulls %>% 
        filter(ScientificName == Spp[nn.species])
        
    gglistUS[[nn.species]] <- ggplot() +
        gsf_states +
        gsf_mwstates + 
        # geom_sf(data = SppHulls,
        #         aes(group = Time1992, fill = Time1992), alpha = 0.5) +
        geom_sf(data = USSppConcave,
                aes(group = Time1992, fill = Time1992), alpha = 0.5) +
        geom_sf(data = USSppPts,
                aes(group = Time1992, color = Time1992), alpha = 0.5) +
        dark_theme_bw(base_size = 14) +
        ggtitle(Spp[nn.species])
    gglistMW[[nn.species]] <- ggplot() +
        # gsf_states +
        gsf_mwstates_white + 
        # geom_sf(data = SppHulls,
        #         aes(group = Time1992, fill = Time1992), alpha = 0.5) +
        geom_sf(data = MWSppConcave,
                # aes(group = Time1992, fill = Time1992), alpha = 0.5) +
                aes(group = Time1992), alpha = 0.3, fill = 'navy') +
        geom_sf(data = MWSppPts,
                # aes(group = Time1992, color = Time1992), alpha = 0.5) +
                aes(group = Time1992), color = 'coral3') +
        dark_theme_minimal(base_size = 14) +
        theme(panel.grid = element_blank()) +
        facet_wrap(~Time1992) +
        ggtitle(Spp[nn.species])

}

# ggsave('Output/Figures/HESMET_RangeChange.jpg', 
#     height = 3.5, width = 6, units = 'in')


# Save ggplots
pdf(file = 'Output/Figures/BAMONAPolygons_US_1.pdf')
for(nn.species in 1:length(gglistUS)) {
    print(gglistUS[[nn.species]])
}
dev.off()
pdf(file = 'Output/Figures/BAMONAPolygons_MW_1_UsedUSPolygon.pdf')
for(nn.species in 1:length(gglistMW)) {
    print(gglistMW[[nn.species]])
}
dev.off()
