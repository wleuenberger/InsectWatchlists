# Butterfly conservation watchlist
# Wendy Leuenberger; leuenbe9@msu.edu

# Grab info from Chapter One
# Trends, probability decreasing, proportional population lost,
#  half-life (time until 50% more is lost)
source('Code/R/01_ChapterOneInfo.r')

# Load other packages
library(ggdark)
library(scales)
library(readxl)

# TODO 
ExtraSpp <- read_csv('Data/Listings/SpeciesFromDave.csv')
ExtraSpp %<>% 
    left_join(Names[,c('UMD_Code','Common Name')], 
        by = c('CommonName' = 'Common Name'))
ExtraSpp %<>% 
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

Rankings <- read_csv('Data/Listings/ConsolidatedVerdicts.csv')
Rankings %<>% rename(HighestRanking = FinalVerdict)
RankingsShort <- Rankings %>% 
    select(Species, ScientificName, HighestRanking) %>% 
    distinct
# Rankings <- read_csv('Data/Listings/Species from StatePlans.11.csv')
# Rankings <- Rankings[,1:56]
# Rankings %<>% 
    # filter(!is.na(Species), Species != 'NA')
# Rankings %<>% rename(HighestRanking = 'Highest Ranking')
# This file has non-breaking spaces and it's really weird encoding
# ChatGPT helped me change the spaces to regular spaces to fix the problem
# Without these conversions, the spaces aren't regular spaces
# Rankings %<>% 
#     mutate(ScientificName = ScientificName %>% 
#         enc2utf8() %>% 
#         gsub('\xa0', ' ', ., useBytes = TRUE))

# Change the regal fritillary to Imperiled instead of Extirpated
# Rankings %<>% 
#     mutate(HighestRanking = 
#         case_when(Species == 'SPEYIDA' & HighestRanking == 'Extirpated' ~ 'Imperiled',
#                   .default = HighestRanking))

# RankingsShort <- Rankings[,c('Species', 'ScientificName', 'HighestRanking')] %>% 
#     unique  # PROBYS is in twice, this removes the second duplicate entry
Trends %<>% left_join(RankingsShort)
ExtraSpp %<>% left_join(RankingsShort)

# Add new data
RangeSize <- read_csv('Data/species-range-areas.csv')
RangeSize %<>% 
    mutate(
        # Total range size in North America
        TotalRangeSize = mexico + usa + canada + alaska,
        # Match capitalization in Trends
        ScientificName = species %>% str_to_sentence) %>% 
    rename(USARangeSize = usa)
RangeSize %<>% 
    mutate(ScientificName = 
           case_when(species == 'lycaeides melissa' ~ 'Plebejus melissa',
                     species == 'parrhasius malbum' ~ 'Parrhasius m-album',
                     .default = ScientificName))

# Colias eurytheme and philodice are listed together on Trends.
# I think I should split them out on trends
# but here's a way to average range size if ever needed
COLSP <- RangeSize %>% 
    filter(species %in% c('colias eurytheme', 'colias philodice')) %>% 
    select(-'...1', -species, -ScientificName) %>% 
    colMeans() 
# Could then use add_row to RangeSize to add it back in 

# Separate out COL-SP here in Trends
Trends %>% filter(Species == 'COL-SP')
Trends %<>% 
    group_by(Species) %>% 
    filter(Species == 'COL-SP') %>% 
    mutate(ScientificName = 'Colias eurytheme') %>%
    # Append this row to the bottom of Trends 
    bind_rows(Trends, .)
# Change the name for the original row of COL-SP
Trends %<>% 
    mutate(ScientificName = 
            case_when(ScientificName == 'Colias eurytheme/philodice' ~ 'Colias philodice', .default = ScientificName))
# Take a look
Trends %>% filter(Species == 'COL-SP') # %>% View

# Take the quarter with the smallest range sizes
# Are all spp in the US?
# No. 666 species are in the US and Alaska
RangeSize %>% filter(USARangeSize == 0) %>% use_series(alaska)
RangeSize %>% filter(USARangeSize > 0 | alaska > 0) %>% summary
# Add marker for the smallest quarter of range sizes
# NOTE: this metric is out of the entire US/AK species, not just Midwest spp
RangeSize %<>% 
    filter(USARangeSize > 0 | alaska > 0) %>% 
    mutate(SmallRangeSize = case_when(TotalRangeSize <= quantile(TotalRangeSize, 0.25) ~ 'Smallest quartile', .default = ''))
# Comments from Eliza Grames:
# Attached is a spreadsheet with approximate species range area within Mexico, 
# the lower 48 states for the US, Canada, and Alaska. These are in
# *approximate* square kilometers since the area estimates are more biased the
# farther north you go. But, for doing relative things that are mostly focused
# in the lower 48 and with species that don't have super small ranges, it
# should be fine as a source of bias relative to all the other sources of bias.
# Citation:
# Grames, Eliza; Flynn, Megan; Edwards, Collin B.; Thogmartin, Wayne; Glassberg, Jeffrey A.; Forister, Matthew (2024). Integrated range maps for North American butterflies derived from expert opinion and relative predicted habitat suitability. figshare. Dataset. https://doi.org/10.6084/m9.figshare.22747928.v1

# Join together now based on ScientificName column
Trends %<>% left_join(RangeSize[,c('USARangeSize', 'TotalRangeSize',
                                   'ScientificName', 'SmallRangeSize')]) 
ExtraSpp %<>% left_join(RangeSize[,c('USARangeSize', 'TotalRangeSize',
                                   'ScientificName', 'SmallRangeSize')])
# write.csv(ExtraSpp[,c('ScientificName', 'CommonName', 'Species', 'Subspecies')],
#     file = 'Data/AdditionalSpp.csv',
#     row.names = FALSE)

# Check for NA's in range size 
# (if a species in Trends doesn't have a corresponding row in RangeSize)
NARangeSize <- Trends %>% 
    filter(is.na(TotalRangeSize))
# Stop if any are NA's
if(nrow(NARangeSize) > 0) {
    stop(message("Species has NA for TotalRangeSize"))
}
# The subspecies are NA for range size. That's fine
ExtraSpp %>% filter(is.na(TotalRangeSize))

# Trends %>% View
# Only two species, swamp meadowlark and Poweshiek skipperling have range sizes
# in the smallest quantile nationwide
# Makes sense - small range sizes are less likely to be found in any particular 
# place. And maybe more likely in more heterogenous habitat (e.g. mountains)
# What would we get if we took the smallest quantile of the Midwestern species?
# Kinda a hodgepodge
Trends %>% 
    filter(TotalRangeSize < quantile(TotalRangeSize, 0.25)) #%>% View()

# Add in SpeciesRangeData
# Includes data on what species are in which states, 
# Area of Midwest inhabited byt the species 
#   (proportional to MW and species range)
# WHether the MW is North or South of the species' range
SpeciesData  <- read_csv('Data/Derived/SpeciesRangeData.csv')
SpeciesData %<>% 
    mutate(
        # Match capitalization in Trends
        ScientificName = SpeciesNames %>% str_to_sentence) 
SpeciesData %<>% 
    mutate(ScientificName = 
           case_when(SpeciesNames == 'lycaeides melissa' ~ 'Plebejus melissa',
                     SpeciesNames == 'parrhasius malbum' ~ 'Parrhasius m-album',
                     .default = ScientificName))
SpeciesData$ScientificName[!SpeciesData$ScientificName %in% Trends$ScientificName]

#  Merge to Trends
Trends %<>% 
    left_join(SpeciesData)
ExtraSpp %<>% 
    left_join(SpeciesData)

# Read in Range Change information
# From BAMONA and BAMONA.r - historical vs. contemporary range sizes
BAMONAAreas <- read_csv('Data/Derived/BAMONAAreas.csv')
RangeChangePlot <- BAMONAAreas %>% 
    ggplot(aes(x = Region, y = RangeChange)) +
        geom_jitter(color = 'white') +
        dark_theme_bw() 
# RangeChangePlot
BAMONAAreas %>% 
    filter(is.na(RangeChange))
# Erebia mancinus won't work in analyses as it only has two historical points 
# in the continental US (aka a line with 0 area) and no contemporary points
# All others with NA's are subspecies or uncertain and can be ignored

# Some of these species will need to be added when we add the species in 
# from the other conservation plans. Some were subspecies so need tailored attn
BAMONAAreas %>% 
    filter(is.na(Species)) %>% 
    use_series(BAMONASciName) %>% unique

# Add RangeChange and other columns to Trends
BAMONAAreas %<>% 
    pivot_wider(names_from = 'Region', 
                values_from = c('Contemporary', 'Historical', 'RangeChange'))
BAMONAAreas %<>% 
    mutate(ContractedMost = case_when(
        RangeChange_MW < 
        quantile(BAMONAAreas$RangeChange_MW, 0.25, na.rm = TRUE) ~ 
        'Smallest quartile',
        .default = ''))
# Add Range contraction data to Trends
BAMONAAreas2 <- BAMONAAreas %>% 
    select(-Species, -CommonName)
Trends %<>% 
    left_join(BAMONAAreas2, by = 'ScientificName')
ExtraSpp %<>% left_join(BAMONAAreas2, by = 'ScientificName')


# Do the range change in the MW and US tell the same story?
RangeChangePlot <- Trends %>% 
    select(starts_with('RangeChange')) %>% 
    ggplot(aes(x = RangeChange_MW, y = RangeChange_US)) +
    geom_point() +
    theme_dark(base_size = 14)
# RangeChangePlot
RangeChangePlot <- ExtraSpp %>% 
    select(starts_with('RangeChange')) %>% 
    ggplot(aes(x = RangeChange_MW, y = RangeChange_US)) +
    geom_point() +
    theme_dark(base_size = 14)
# RangeChangePlot
# Similar, more pronounced in MW for a couple
Trends %>% 
    filter(is.na(RangeChange_MW))
ExtraSpp %>% 
    filter(is.na(RangeChange_MW))
BAMONAAreas %>% 
    filter(Species == 'COL-SP')
Trends %>% 
    filter(Species == 'COL-SP')
# write out to another csv for analyses
# write.csv(Trends, 
#           file = 'Data/Derived/TrendsPlus.csv',
#           row.names = FALSE)

# Merge new species before or after scaling?
MergeBefore <- TRUE
if(MergeBefore == TRUE){
    Trends %<>% 
        bind_rows(ExtraSpp)

    # Declining species according to Dave
    # Assign these a value of 0.75 (<50% of 1992 population remaining) others at 0.25 (roughly stable) until further info
    DecliningSpp <- c('PYRCEN', 'S-PYCE', 'NEONMIT', 'HESDAC', 'EREDI2', 'S-LYSA')
    OtherSpp <- ExtraSpp$Species[!ExtraSpp$Species %in% DecliningSpp]

    # Population Size metric
    PIFTrends <- Trends %>% 
        select(Species, ScientificName, CommonName,
            ends_with('real'),
            ProbDecreasing,
            ProportionRemaining,
            starts_with('HalfLife'),
            AUC_Abundance,
            TotalRangeSize, SmallRangeSize,
            RangeChange_US, RangeChange_MW,
            RangeProp, HighestRanking,
            MigrationVerdict, Voltinism, Overwinter, HostPlant
            )
    Abundances <- PIFTrends$AUC_Abundance %>% quantile(na.rm = TRUE)
    # Continuous
    PIFTrends %<>% 
        mutate(PopSize = rescale(log(AUC_Abundance), to = c(1, 0)),
            Prevalence = case_when(AUC_Abundance > Abundances[4] ~ 'Common',  
                                    .default = NA),
            DistributionSize = rescale(TotalRangeSize, to = c(1, 0)),
            RangeChange = rescale(RangeChange_MW, to = c(1, 0)),
            RangePlusChange = DistributionSize + RangeChange,
            RangeSizeChange = RangePlusChange %>% 
                    rescale(to = c(0, 1)),
            #    PropRemain1.1 = case_when(ProportionRemaining > 1.2 ~ 1.2, 
            #         .default = ProportionRemaining),
            #    PopulationTrend = rescale(PropRemain1.1, to = c(1, 0)),
            PopulationTrend = rescale(ProportionRemaining, to = c(1, 0)),
            Ranking =
                case_when(
                    HighestRanking == 'Secure' | HighestRanking == 'Extirpated' | is.na(HighestRanking) ~ 0,
                    HighestRanking == 'Vulnerable' ~ 0.5,
                    HighestRanking == 'Imperiled' ~ 1
                ),
            RangePlans = Ranking + RangeProp,
            MWResponsibility = rescale(RangePlans, to = c(0, 1))) %>% 
        mutate(
            # All are rare species, so are going to have a small population size
            # Assign a value of 0.75
            PopSize = case_when(
                Species %in% ExtraSpp$Species ~ 0.75,
                .default = PopSize
            ),
            # Give the species known to be declining a value of 0.75 
            # Assign the others a value of 0.25
            PopulationTrend = case_when(
                Species %in% DecliningSpp ~ 0.75,
                Species %in% OtherSpp ~ 0.25,
                .default = PopulationTrend
            )
            ) %>% 
        mutate(
            Composite = PopSize + RangeSizeChange + 
                PopulationTrend + MWResponsibility,
            PotentialRedList = 
                case_when(
                    Composite > 2 ~ 'Watch list', 
                    .default = ''),
            PotentialRedList = 
                case_when(
                    !PotentialRedList %in% c('Watch list') & 
                        ProportionRemaining <= 0.6 & 
                        ProbDecreasing >= 0.95 ~ 'Declining rapidly',
                    !PotentialRedList %in% c('Declining rapidly', 'Watch list') & 
                        Ranking > 0 ~ 'Listed elsewhere',
                    .default = PotentialRedList),
            #    PotentialRedList = case_when(
            #         PotentialRedList == 'Watch list (declining rapidly)' & 
            #             RangeSizeChange < 0.5 & 
            #             PopSize < 0.5 ~ 'Common and declining rapidly',
            #    .default = PotentialRedList)
            ) 
}

if(MergeBefore == FALSE){
    # Population Size metric
    PIFTrends <- Trends %>% 
        select(Species, ScientificName, CommonName,
            ends_with('real'),
            ProbDecreasing,
            ProportionRemaining,
            starts_with('HalfLife'),
            AUC_Abundance,
            TotalRangeSize, SmallRangeSize,
            RangeChange_US, RangeChange_MW,
            RangeProp, HighestRanking,
            MigrationVerdict, Voltinism, Overwinter, HostPlant
            )
    Abundances <- PIFTrends$AUC_Abundance %>% quantile(na.rm = TRUE)
    # Continuous
    PIFTrends %<>% 
        mutate(PopSize = rescale(log(AUC_Abundance), to = c(1, 0)),
            Prevalence = case_when(AUC_Abundance > Abundances[4] ~ 'Common',  
                                    .default = NA),
            DistributionSize = rescale(TotalRangeSize, to = c(1, 0)),
            RangeChange = rescale(RangeChange_MW, to = c(1, 0)),
            RangePlusChange = DistributionSize + RangeChange,
            RangeSizeChange = RangePlusChange %>% 
                    rescale(to = c(0, 1)),
            #    PropRemain1.1 = case_when(ProportionRemaining > 1.2 ~ 1.2, 
            #         .default = ProportionRemaining),
            #    PopulationTrend = rescale(PropRemain1.1, to = c(1, 0)),
            PopulationTrend = rescale(ProportionRemaining, to = c(1, 0)),
            Ranking =
                case_when(
                    HighestRanking == 'Secure' | is.na(HighestRanking) ~ 0,
                    HighestRanking == 'Vulnerable' ~ 0.5,
                    HighestRanking == 'Imperiled' ~ 1
                ),
            RangePlans = Ranking + RangeProp,
            MWResponsibility = rescale(RangePlans, to = c(0, 1))) %>% 
            mutate(
            Composite = PopSize + RangeSizeChange + 
                PopulationTrend + MWResponsibility,
            PotentialRedList = 
                case_when(
                    Composite > 2 ~ 'Watch list', 
                    .default = ''),
            PotentialRedList = 
                case_when(
                    !PotentialRedList %in% c('Watch list') & 
                        ProportionRemaining <= 0.6 & 
                        ProbDecreasing >= 0.95 ~ 'Declining rapidly',
                    !PotentialRedList %in% c('Declining rapidly', 'Watch list') & 
                        Ranking > 0 ~ 'Listed elsewhere',
                    .default = PotentialRedList),
            #    PotentialRedList = case_when(
            #         PotentialRedList == 'Watch list (declining rapidly)' & 
            #             RangeSizeChange < 0.5 & 
            #             PopSize < 0.5 ~ 'Common and declining rapidly',
            #    .default = PotentialRedList)
            ) 

    # Scale additional species
    PIFTrends$TotalRangeSize %>% summary
    ExtraSpp$TotalRangeSize %>% summary
    # Smallest range size is below the size from chapter one, so using case_when to reassign (give value of 1) in code
    MaxRangeSize <- max(ExtraSpp$TotalRangeSize, na.rm = TRUE)
    # Largest range is approx equivalent to 0.46 
    Ch1RangeClose <- PIFTrends$DistributionSize[which(abs(PIFTrends$TotalRangeSize - MaxRangeSize) == min(abs(PIFTrends$TotalRangeSize - MaxRangeSize)))]

    # Range change
    PIFTrends$RangeChange_MW %>% summary
    ExtraSpp$RangeChange_MW %>% summary
    # Smallest range size is essentially the same (0 vs. 0.00003) so should be fine
    MaxRangeChange <- max(ExtraSpp$RangeChange_MW, na.rm = TRUE)
    # Largest range is approx equivalent to 0.35 (this flips the scale - large = contracted, small = less contracted) 
    Ch1RangeChangeClose <- PIFTrends$RangeChange[which(abs(PIFTrends$RangeChange_MW - MaxRangeChange) == min(abs(PIFTrends$RangeChange_MW - MaxRangeChange)))]

    # Declining species according to Dave
    # Assign these a value of 0.75 (<50% of 1992 population remaining) others at 0.25 (roughly stable) until further info
    DecliningSpp <- c('PYRCEN', 'S-PYCE', 'NEONMIT', 'HESDAC', 'EREDI2')

    # # Average scores for secure, vulnerable, and imperiled
    # RankAve <- PIFTrends %>% 
    #     select(HighestRanking, MWResponsibility) %>% 
    #     group_by(HighestRanking) %>% 
    #     summarize(Mean = mean(MWResponsibility))
    # Midwestern Responsibility
    PIFTrends$RangeProp %>% summary
    ExtraSpp$RangeProp %>% summary
    # Has both larger and smaller proportions
    MinRangeProp <- min(PIFTrends$RangeProp)
    MaxRangeProp <- max(PIFTrends$RangeProp)

    # Perform calculations
    ExtraSpp %<>% 
        mutate(
            # All are rare species, so are going to have a small population size
            PopSize = 0.75,
            RangeRef = case_when(TotalRangeSize < min(PIFTrends$TotalRangeSize) ~ 
                min(PIFTrends$TotalRangeSize), 
                .default = TotalRangeSize),
            DistributionSize = rescale(RangeRef, to = c(1, Ch1RangeClose)),
            RangeChange = rescale(RangeChange_MW, to = c(1, Ch1RangeChangeClose)),
            RangePlusChange = DistributionSize + RangeChange,
            PopulationTrend = case_when(
                Species %in% DecliningSpp ~ 0.75, 
                .default = 0.25),
            Ranking =
                case_when(
                    HighestRanking == 'Secure' | is.na(HighestRanking) ~ 0,
                    HighestRanking == 'Vulnerable' ~ 0.5,
                    HighestRanking == 'Imperiled' ~ 1
                ),
            RangePlans = Ranking + RangeProp,        
            # MWResponsibility = case_when(
            #     HighestRanking == 'Imperiled' ~ 
            #         RankAve$Mean[RankAve$HighestRanking == 'Imperiled' & ! is.na(RankAve$HighestRanking)],
            #     HighestRanking == 'Vulnerable' ~ 
            #         RankAve$Mean[RankAve$HighestRanking == 'Vulnerable' & ! is.na(RankAve$HighestRanking)],
            #     HighestRanking == 'Secure' ~ 
            #         RankAve$Mean[RankAve$HighestRanking == 'Secure' & ! is.na(RankAve$HighestRanking)],
            #     is.na(HighestRanking) ~ RankAve$Mean[is.na(RankAve$HighestRanking)]
            # )
            )

    PIFTrends$RangePlusChange %>% summary
    ExtraSpp$RangePlusChange %>% summary
    MinRangePlusChange <- min(ExtraSpp$RangePlusChange, na.rm = TRUE)
    Ch1RangePlusChangeClose <- 
        PIFTrends$RangeSizeChange[which(abs(PIFTrends$RangePlusChange -
            MinRangePlusChange) == 
                min(abs(PIFTrends$RangePlusChange - MinRangePlusChange)))]

    PIFTrends$RangePlans %>% summary
    ExtraSpp$RangePlans %>% summary
    # Very similar max, leave as is. 
    # Min is lower, so reassign anything <0.29 to 0.29

    ExtraSpp %<>% 
        mutate(
            RangeSizeChange = RangePlusChange %>% 
                rescale(to = c(Ch1RangePlusChangeClose, 1)),
            RangePlansAdjust = case_when(
                RangePlans < min(PIFTrends$RangePlans) ~ min(PIFTrends$RangePlans),
                .default = RangePlans),
            MWResponsibility = rescale(RangePlansAdjust, to = c(0, 1)),
            Composite = PopSize + RangeSizeChange + 
                PopulationTrend + MWResponsibility,
            PotentialRedList = 
                case_when(
                    Composite > 2 ~ 'Watch list', 
                    .default = '')
    )# %>% 
        select(Species, PopSize, RangeSizeChange, PopulationTrend, 
            RangeProp, Ranking, RangePlans, RangePlansAdjust,
            MWResponsibility, Composite, PotentialRedList)
    PIFTrends %<>% 
        bind_rows(ExtraSpp %>% 
            select(Species, ScientificName, CommonName, 
                Subspecies, SubspeciesOf,
                TotalRangeSize, SmallRangeSize,
                RangeChange_US, RangeChange_MW,
                RangeProp, Ranking,
                HighestRanking, DistributionSize,
                PopSize, RangeSizeChange, PopulationTrend, 
                MWResponsibility, Composite, PotentialRedList#,
            #    MigrationVerdict, Voltinism, Overwinter, HostPlant
            )) 


}
PIFTrends %>% 
    # filter(PotentialRedList == 'Declining rapidly') %>% 
    filter(PotentialRedList == 'Watch list') %>% 
    # filter(PotentialRedList == 'Watch list (small population)') %>% 
    # filter(PotentialRedList == 'Common and declining rapidly') %>% 
    select(Species, PopSize, RangeSizeChange, PopulationTrend, MWResponsibility, PotentialRedList)

# How many species, not including subspecies, in each group?
PIFTrends %>% 
    filter(!is.na(Composite)) %>% 
    use_series(PotentialRedList) %>% 
    table

# How many ranked susceptible on all four metrics
PIFTrends %>% 
    filter(!is.na(Composite)) %>% 
    filter(PopSize >= 0.5,
        RangeSizeChange >= 0.5,
        PopulationTrend >= 0.5,
        MWResponsibility >= 0.5) %>% 
    select(Species, ScientificName, CommonName, 
        PopSize, RangeSizeChange, PopulationTrend, MWResponsibility,
        Composite, PotentialRedList) %>% 
    arrange(desc(Composite))

# How many watchlist species ranked susceptible on how many metrics
Bins <- PIFTrends %>% 
    filter(!is.na(Composite)) %>% 
    mutate(Bin_PopSize = ifelse(PopSize >= 0.5, 1, 0),
        Bin_Range = ifelse(RangeSizeChange >= 0.5, 1, 0),
        Bin_PopTrend = ifelse(PopulationTrend >= 0.5, 1, 0), 
        Bin_MWResp = ifelse(MWResponsibility >=0.5, 1, 0),
        Sum_Susceptible = 
            Bin_PopSize + Bin_Range + Bin_PopTrend + Bin_MWResp)
Bins %>%
    filter(Composite >= 2.00) %>% 
    # use_series(Sum_Susceptible) %>% table
    # filter(Sum_Susceptible == 1) %>% 
    select(starts_with('Bin')) %>% 
    colSums

# Top species in each category
PIFTrends %>% 
    filter(!is.na(Composite)) %>% 
    filter(
        PopSize == max(PopSize) |
        RangeSizeChange == max(RangeSizeChange) |
        PopulationTrend == max(PopulationTrend) |
        MWResponsibility == max(MWResponsibility)
    ) %>% 
    select(Species, ScientificName, CommonName,
        PopSize, RangeSizeChange, PopulationTrend, MWResponsibility,
        Composite) # %>% 
    # write.csv('Output/WatchList/ExampleSpp.csv', 
        # row.names = FALSE)

# Watch list species - rapidly declining
PIFTrends %>% 
    filter(PotentialRedList == 'Watch list') %>% 
    filter(ProportionRemaining <= 0.6 & ProbDecreasing >= 0.95)

# Non watchlist, rapidly declining
Bins %>% 
    filter(PotentialRedList != 'Watch list') %>% 
    filter(ProportionRemaining <= 0.6 & ProbDecreasing >= 0.95) %>%
    # How many have only trend (1) vs. more metrics 
    # use_series(Sum_Susceptible) %>% table
    filter(Sum_Susceptible > 1) %>% 
    # Which metrics
    select(Species, ScientificName, CommonName, starts_with('Bin'))

# Common Wood Nymph, Tawny-Edged Skipper
PIFTrends %>% 
    filter(Species %in% c('CERPEG', 'POLITHE')) %>% 
    select(Species, ScientificName, CommonName, 
        PopSize, RangeSizeChange, PopulationTrend, MWResponsibility)

# Imperiled species
PIFTrends %>% 
    filter(!is.na(Composite)) %>% 
    filter(HighestRanking == 'Imperiled') %>% 
    use_series(PotentialRedList) %>% table

# Table of Rankings versus Listings
PIFTrends %>% 
    filter(!is.na(Composite)) %>% 
    mutate(HighestRanking = case_when(
            is.na(HighestRanking) ~ 'Unranked',
        .default = HighestRanking),
        PotentialRedList = case_when(
            PotentialRedList == 'Listed elsewhere' ~ '',
            .default = PotentialRedList
        )) %>% 
    select(HighestRanking, PotentialRedList) %>% table 

# Common species rankings
PIFTrends %>% 
    filter(Prevalence == 'Common') %>% 
    filter(!is.na(Composite)) %>% 
    mutate(HighestRanking = case_when(
            is.na(HighestRanking) ~ 'Unranked',
        .default = HighestRanking),
        PotentialRedList = case_when(
            PotentialRedList == 'Listed elsewhere' ~ '',
            .default = PotentialRedList
        )) %>% 
    select(HighestRanking, PotentialRedList) %>% table 


# Look at the Olympia Marble
Rankings %>% filter(Species == 'EUCOLY')
# And Monarch
PIFTrends %>% 
    filter(Species == 'DANPLE') %>% 
    select(Species, ScientificName, CommonName, 
        PopSize, RangeSizeChange, PopulationTrend, MWResponsibility,
        Composite, PotentialRedList)

# Vulnerable species
PIFTrends %>% 
    filter(!is.na(Composite)) %>% 
    filter(HighestRanking == 'Vulnerable') %>% 
    arrange(Composite)

# Common species
PIFTrends %>% 
    filter(Prevalence == 'Common') %>% 
    # select(PotentialRedList) %>% table
    filter(PotentialRedList == 'Watch list')

# Aphrodite Fritillary
Rankings %>% filter(Species == "SPEYAPH")

# Correlations
PIFTrends %<>% 
    filter(!is.na(Composite))
cor.test(PIFTrends$PopSize, PIFTrends$RangeSizeChange)
cor.test(PIFTrends$PopSize, PIFTrends$PopulationTrend)
cor.test(PIFTrends$PopSize, PIFTrends$MWResponsibility)
cor.test(PIFTrends$RangeSizeChange, PIFTrends$PopulationTrend)
cor.test(PIFTrends$RangeSizeChange, PIFTrends$MWResponsibility)
cor.test(PIFTrends$PopulationTrend, PIFTrends$MWResponsibility)
PIFCors <- PIFTrends %>% 
    select(PopSize, RangeSizeChange, PopulationTrend, MWResponsibility) %>% 
    filter(complete.cases(.))
cor(PIFCors)
plot(PIFCors)


PIFTrends %>% 
    filter(Species == 'CALLIRU') %>% 
    select(Species, PopulationTrend, Composite, PotentialRedList)
PIFTrends %>% select(ProportionRemaining, PopulationTrend) %>% filter(PopulationTrend > 0.49 & PopulationTrend < 0.51)
# With a cut-off of 1.2, a PopulationTrend of 0.5 corresponded to 0.65 proportion remaining, seems too low
# Without a cut-off, a PopulationTrend of 0.5 corresponded to 0.81 proportion remaining, seems too low
PIFTrends %>% 
    select(Species, RangeProp, HighestRanking, Ranking, RangePlans, MWResponsibility) %>% 
    arrange(desc(MWResponsibility))

PIFTrends %>% 
    filter(PotentialRedList == 'Declining rapidly',
           Ranking > 0) %>% 
    select(Species, ScientificName, CommonName, HighestRanking)
PIFTrends %>% 
    filter(PotentialRedList != '', 
           Ranking == 0) %>% 
    select(Species, ScientificName, CommonName, HighestRanking, PotentialRedList) %>% 
    print(n = 36)
PIFTrends %>% 
    filter(Composite < 2, PotentialRedList == 'Watch list') %>% 
    select(HighestRanking) %>% table
PIFTrends %>% 
    mutate(HighestRanking = case_when(is.na(HighestRanking) ~ 'Unranked',
        .default = HighestRanking)) %>% 
    select(HighestRanking) %>% table 
SecureRankedHigh <- PIFTrends %>% 
    mutate(HighestRanking = case_when(is.na(HighestRanking) ~ 'Unranked',
        .default = HighestRanking)) %>% 
    filter(HighestRanking %in% c('Unranked', 'Secure')) %>% 
    filter(PotentialRedList != '') %>% 
    select(Species, ScientificName, CommonName, AUC_Abundance, 
           PopSize, SmallRangeSize, TotalRangeSize, DistributionSize, 
           RangeChange_MW, RangeSizeChange, ProportionRemaining,
           ProbDecreasing, PopulationTrend, 
           RangeProp, HighestRanking, Ranking, MWResponsibility,
        #    Composite, WatchList, Categories) %>% 
           Composite, PotentialRedList, Prevalence) %>% 
    arrange(desc(Composite)) 
SecureRankedHigh %>% summary
SecureRankedHigh$RangeProp %>% sort
library(FSA)
FSA::se(SecureRankedHigh$RangeProp)
PIFTrends %>% 
    filter(
        PotentialRedList %in% (SecureRankedHigh$PotentialRedList %>% unique),
        !Species %in% SecureRankedHigh$Species
    ) %>% summary
PIFTrends %>% 
    filter(
        PotentialRedList %in% (SecureRankedHigh$PotentialRedList %>% unique),
        !Species %in% SecureRankedHigh$Species
    ) %>% use_series(RangeProp) %>% FSA::se()

Secure <- PIFTrends %>% 
    mutate(HighestRanking = case_when(is.na(HighestRanking) ~ 'Unranked',
        .default = HighestRanking)) %>% 
    filter(HighestRanking %in% c('Unranked', 'Secure')) %>% 
    mutate(ListedBinary = case_when(PotentialRedList == '' ~ 'Unlisted', 
        .default = 'Listed'))
Secure %>% 
    group_by(PotentialRedList) %>% 
    filter(Species != 'S-PYCE') %>% 
    summarize(MeanPopSize = mean(PopSize),
        sePopSize = FSA::se(PopSize),
        MeanRangeSizeChange = mean(RangeSizeChange),
        seRangeSizeChange = FSA::se(RangeSizeChange),
        MeanPopulationTrend = mean(PopulationTrend),
        sePopulationTrend = FSA::se(PopulationTrend),
        MeanRangeProp = mean(RangeProp),
        seRangeProp = FSA::se(RangeProp),
        MeanMWResponsibility = mean(MWResponsibility),
        seMWResponsibility = FSA::se(MWResponsibility),
        MeanComposite = mean(Composite),
        seComposite = FSA::se(Composite))

SecureParams <- Secure %>% 
    select(Species, PotentialRedList, PopSize, RangeSizeChange, 
        PopulationTrend, MWResponsibility) %>% 
    pivot_longer(c(-Species, -PotentialRedList),
        values_to = 'Value', names_to = 'Parameter')
ggplot(SecureParams, 
    aes(x = PotentialRedList, y = Value, color = PotentialRedList)) +
    geom_boxplot() + 
    facet_wrap(~ Parameter,
        labeller = as_labeller(
            c(PopSize = 'Population size',
                RangeSizeChange = 'Distribution',
                PopulationTrend = 'Population trend',
                MWResponsibility = 'Regional responsibility')
        )) +
    dark_theme_bw(base_size = 18) +
    labs(y = 'Parameter Value (0 = low vulnerability, 1 = high vulnerability)')

PIFTrends %>% 
    mutate(HighestRanking = case_when(is.na(HighestRanking) ~ 'Unranked',
        .default = HighestRanking)) %>% 
    filter(Prevalence == 'Common') %>%
    # use_series(PopSize)  %>% sort %>% round(2)
    select(HighestRanking, PotentialRedList) %>% table
PIFTrends %>% 
    filter(PotentialRedList == 'Watch list', 
        Ranking == 0)
PIFTrends %>% 
    filter(PotentialRedList == 'Watch list') %>% 
    arrange(ProportionRemaining) 

# Watch list species - rapidly declining
PIFTrends %>% 
    filter(PotentialRedList == 'Watch list') %>% 
    filter(ProportionRemaining <= 0.6 & ProbDecreasing >= 0.95)
# Watch list species - not rapidly declining
PIFTrends %>% 
    filter(PotentialRedList == 'Watch list') %>% 
    filter(ProportionRemaining > 0.6 | ProbDecreasing < 0.95)
# Watch list species - NA
PIFTrends %>% 
    filter(PotentialRedList == 'Watch list') %>% 
    filter(is.na(ProportionRemaining))

WLNotDecreasing <- PIFTrends %>% 
    filter(PotentialRedList == 'Watch list') %>% 
    filter(ProportionRemaining > 0.6 | ProbDecreasing < 0.95) %>% 
    select(Species, ScientificName, CommonName, AUC_Abundance, 
           PopSize, SmallRangeSize, TotalRangeSize, DistributionSize, 
           RangeChange_MW, RangeSizeChange, ProportionRemaining,
           ProbDecreasing, PopulationTrend, 
           RangeProp, HighestRanking, Ranking, MWResponsibility,
        #    Composite, WatchList, Categories) %>% 
           Composite, PotentialRedList, Prevalence) %>% 
    arrange(desc(Composite))
WLNotDecreasing %>% 
    summary    
WLNotDecreasing$HighestRanking %>% table
WLNotDecreasing %>% 
    filter(HighestRanking == "Secure") %>% 
    select(CommonName, PopSize, RangeSizeChange, PopulationTrend, MWResponsibility)


# Categorical ####
# PIFTrends %<>% 
#     mutate(PopSize = cut(AUC_Abundance, 
#                          breaks = quantile(PIFTrends$AUC_Abundance, 
#                                            probs = seq(0, 1, length.out = 6)),
#                          include.lowest = TRUE,
#                          labels = 5:1),
#            PopSize = PopSize %>% as.character %>% as.numeric,
#            DistributionSize = cut(TotalRangeSize, 
#                                   breaks = quantile(PIFTrends$TotalRangeSize, 
#                                                     probs = seq(0, 1, 
#                                                         length.out = 5)),
#                                   include.lowest = TRUE,
#                                   labels = 4:1),
#            DistributionSize = as.character(DistributionSize),
#            DistributionSize = case_when(
#                 SmallRangeSize == 'Smallest quartile' ~ '5', 
#                 .default = DistributionSize),
#            DistributionSize = DistributionSize %>% as.numeric
# ) %>% 
#     mutate(
#         RangeSizeChange = 
#             case_when(# 5 in Range size (smallest quartile)
#                       DistributionSize == 5 & RangeChange_MW < 1.5 ~ 5,
#                       DistributionSize == 5 & RangeChange_MW >= 1.5 ~ 4,
#                     #   4 in range size
#                       DistributionSize == 4 & RangeChange_MW <= 0.85 ~ 5,
#                       DistributionSize == 4 & RangeChange_MW > 0.85 &
#                         RangeChange_MW < 1.5 ~ 4,
#                       DistributionSize == 4 & RangeChange_MW >= 1.5 ~ 3,
#                     #   3 in range size
#                       DistributionSize == 3 & RangeChange_MW <= 0.5 ~ 5,
#                       DistributionSize == 3 & RangeChange_MW > 0.5 &
#                         RangeChange_MW <= 0.85 ~ 4,
#                       DistributionSize == 3 & RangeChange_MW > 0.85 &
#                         RangeChange_MW < 1.5 ~ 3,
#                       DistributionSize == 3 & RangeChange_MW >= 1.5 ~ 2,
#                     #   2 in range size
#                       DistributionSize == 2 & RangeChange_MW <= 0.5 ~ 4,
#                       DistributionSize == 2 & RangeChange_MW > 0.5 &
#                         RangeChange_MW <= 0.85 ~ 3,
#                       DistributionSize == 2 & RangeChange_MW > 0.85 &
#                         RangeChange_MW < 1.5 ~ 2,
#                       DistributionSize == 2 & RangeChange_MW >= 1.5 ~ 1,
#                     # 1 in range size
#                       DistributionSize == 1 & RangeChange_MW <= 0.5 ~ 3,
#                       DistributionSize == 1 & RangeChange_MW > 0.5 &
#                         RangeChange_MW <= 0.85 ~ 2,
#                       DistributionSize == 1 & RangeChange_MW > 0.85 ~ 1)) %>% 
#     mutate(PopulationTrend = 
#         case_when(
#             ProportionRemaining <= 0.5 & ProbDecreasing >= 0.95 ~ 5,#90%CI
#             ProportionRemaining <= 0.5 & ProbDecreasing < 0.95 &
#                 ProbDecreasing >= 0.83 ~ 4, #66%CI
#             ProportionRemaining <= 0.5 & ProbDecreasing < 0.83 ~ 3,
#             # Next "row" based on PIF
#             ProportionRemaining > 0.5 & ProportionRemaining <= 0.85 &
#                 ProbDecreasing >= 0.83 ~ 4,
#             ProportionRemaining > 0.5 & ProportionRemaining <= 0.85 &
#                 ProbDecreasing < 0.83 ~ 3,
#             # Next row
#             ProportionRemaining > 0.85 & ProportionRemaining <= 1 & 
#                 ProbDecreasing >= 0.83 ~ 3,
#             ProportionRemaining > 0.85 & ProportionRemaining <= 1 & 
#                 ProbDecreasing < 0.83 ~ 2,
#             # Next row
#             ProportionRemaining > 1 & ProportionRemaining <= 1.5 & 
#                 ProbDecreasing <= 0.05 ~ 2,
#             ProportionRemaining > 1 & ProportionRemaining <= 1.5 & 
#                 ProbDecreasing > 0.05 & ProbDecreasing <= 0.17 ~ 3,
#             ProportionRemaining > 1 & ProportionRemaining <= 1.5 & 
#                 ProbDecreasing > 0.17 ~ 2,
#             # Next row
#             ProportionRemaining > 1.5 & ProbDecreasing <= 0.05 ~ 1,
#             ProportionRemaining > 1.5 & ProbDecreasing > 0.5 ~ 2 )) %>% 
#     mutate(PercentRange = 
#         cut(RangeProp, 
#             breaks = 5, labels = 1:5),
#         PercentRange = PercentRange %>% as.character %>% as.numeric) %>% 
#     mutate(Composite = PopSize + RangeSizeChange + PopulationTrend + PercentRange)
# PIFTrends %<>% 
#     mutate(
#         WatchList = case_when(
#             Composite >= 14 ~ 'Watch List', 
#             Composite == 13 & PopulationTrend == 5 ~ 'Watch List', 
#             .default = ''
#         ),
#         Categories = case_when(
#             Composite > 16 ~ 'Red Watch List', 
#             Composite == 16 & PopulationTrend == 5 ~ 'Red Watch List', 
#             WatchList == 'Watch List' & 
#                 (PopSize + RangeSizeChange) > 2 * PopulationTrend ~ 
#                 'Yellow Watch List Range/Size',
#             WatchList == 'Watch List' & 
#                 (PopSize + RangeSizeChange) == 2 * PopulationTrend &
#                 PopulationTrend == 5 ~
#                 'Yellow Watch List Range/Size',
#             WatchList == 'Watch List' & 
#                 2 * PopulationTrend > (PopSize + RangeSizeChange) ~
#                 'Yellow Watch List Decline',
#             WatchList == 'Watch List' & 
#                 2 * PopulationTrend == (PopSize + RangeSizeChange) &
#                 PopulationTrend == 5 ~
#                 'Yellow Watch List Decline',
#             WatchList != 'Watch List' &
#                 PopulationTrend == 5 &
#                 PopSize < 4 &
#                 RangeSizeChange < 4 ~ 
#                 'Common in Steep Decline',
#             .default = WatchList
#         )) #%>% 
#     # select(Species, ScientificName, CommonName, PopSize, RangeSizeChange, PopulationTrend, PercentRange, Composite, WatchList, Categories)  %>% 
#     # select(Categories) %>% table

    
PIFTrends %>% 
    select(Species, ScientificName, CommonName, PopSize, DistributionSize,
           RangeChange_MW, RangeSizeChange, ProportionRemaining, 
           ProbDecreasing, PopulationTrend,
           RangeProp, HighestRanking, Ranking, MWResponsibility,
           Composite) %>% 
    filter(Species %in% c('CALMUT', 'OARPOW'))

PIFTrends %>% 
    select(Species, ScientificName, CommonName, AUC_Abundance, 
           PopSize, SmallRangeSize, TotalRangeSize, DistributionSize, 
           RangeChange_MW, RangeSizeChange, ProportionRemaining,
           ProbDecreasing, PopulationTrend, 
           RangeProp, HighestRanking, Ranking, MWResponsibility,
        #    Composite, WatchList, Categories) %>% 
           Composite, PotentialRedList, Prevalence) %>% 
    arrange(desc(Composite)) %>% 
    write.csv('Output/WatchList/ContinuousWatchList.csv', 
              row.names = FALSE)

# Figures
ggPIF <- PIFTrends %>% 
    select(Species, ScientificName, CommonName, 
        PopSize, RangeSizeChange, PopulationTrend, MWResponsibility, 
        Composite, PotentialRedList, Prevalence)  %>% 
    mutate(PotentialRedList = case_when(PotentialRedList == '' ~ 'Not listed',
        .default = PotentialRedList),
        PotentialRedList = PotentialRedList %>% factor(levels = c("Watch list", "Declining rapidly", "Listed elsewhere", "Not listed"))) %>% 
    pivot_longer(cols = c(PopSize, RangeSizeChange, PopulationTrend, MWResponsibility),
        names_to = 'Vulnerability', values_to = 'Score') %>% 
    mutate(Vulnerability = Vulnerability %>% factor(levels = c("PopSize", "RangeSizeChange", "PopulationTrend", "MWResponsibility"
)))

ggplot(ggPIF, aes(x = Score, y = Composite, color = PotentialRedList)) +
    geom_point() +
    facet_wrap(~Vulnerability,
        labeller = as_labeller(
            c(PopSize = 'Population size',
                RangeSizeChange = 'Distribution',
                PopulationTrend = 'Population trend',
                MWResponsibility = 'Regional responsibility')
        )) +
    theme_bw(base_size = 18) +
    theme(panel.grid = element_blank()) +
    labs(
        x = 'Vulnerability (low to high)',
        y = 'Composite score',
        color = 'Listing status'
    )

ggsave(file = 'Output/Figures/ParameterComposite.jpg')

# Range size alone
PIFTrends %>% 
    ggplot(aes(x = TotalRangeSize, y = Composite, color = PotentialRedList)) + 
        geom_point() +
        dark_theme_bw(base_size = 14)

# Pop trend pop size
PIFTrends %>% 
    mutate(PotentialRedList = case_when(PotentialRedList == '' ~ 'Not listed',
        .default = PotentialRedList),
        PotentialRedList = PotentialRedList %>% factor(levels = c("Watch list", "Declining rapidly", "Listed elsewhere", "Not listed"))) %>% 
    ggplot(aes(x = PopSize, y = PopulationTrend, color = PotentialRedList)) +
        geom_point() +
        dark_theme_bw(base_size = 18) +
        labs(
            x = 'Population size (large to small)',
            y = 'Population trend (stable to declining)',
            color = 'Listing status'
        )
ggsave(file = 'Output/Figures/PopSizeTrend.jpg')
# Common but declining
PIFTrends %>% 
    select(Species, ScientificName, CommonName, AUC_Abundance, PopSize, SmallRangeSize, TotalRangeSize, DistributionSize, ProportionRemaining, ProbDecreasing, PopulationTrend, RangeProp, PercentRange, Composite) %>% 
    arrange(desc(Composite)) %>% 
    filter(PopulationTrend == 5, PopSize <= 2)
PIFTrends %>% 
    select(RangeProp) %>% 
    mutate(PercentRange = 
        cut(RangeProp, 
            breaks = 5, labels = 1:5)) 


PIFTrends$SmallRangeSize
Trends$AUC_Abundance
# Try cutting it into five bins and see what happens
# Chat GPT suggested the function
Trends$AUC_Abundance %>% cut(breaks = 5)  # Based on values, not a good fit
Trends$AUC_Abundance %>%
    cut(breaks = quantile(., probs = seq(0, 1, length.out = 6)),
        include.lowest = TRUE,
        labels = 5:1)
Trends$AUC_Abundance %>% quantile(probs = seq(0, 1, length.out = 6))

# WatchList attempt 1!
WatchList <- Trends %>% 
    select(Species, ScientificName, CommonName,
           ends_with('real'),
           ProbDecreasing,
           ProportionRemaining,
           starts_with('HalfLife'),
           AUC_Abundance,
           SmallRangeSize,
           MigrationVerdict, Voltinism, Overwinter, HostPlant
           )
# Community WatchList
CommunityWatchList <- CommunityTrends %>% 
    filter(MeanCompare == 'Mean') %>% 
    select(Name, 
           ends_with('real'),
           ProbDecreasing,
           ProportionRemaining,
           starts_with('HalfLife'))

# Create urgency score based on half-life
# Include if it's declining, less than 50 years, and check if the range of values is <50. If range >50, add an *
WatchList %<>% 
    mutate(Urgency = ifelse(HalfLife.est < 50 & HalfLife.est > 0, 
                            HalfLife.est %>% round(),
                            ''),
           Urgency = ifelse(Urgency != '' & HalfLifeRange > 50,
                            paste0(Urgency, '*'),
                            Urgency))
CommunityWatchList %<>% 
    mutate(Urgency = ifelse(HalfLife.est < 50 & HalfLife.est > 0, 
                            HalfLife.est %>% round(),
                            ''),
           Urgency = ifelse(Urgency != '' & HalfLifeRange > 50,
                            paste0(Urgency, '*'),
                            Urgency))

# Population size estimate
# NOTE: these numbers are model output and are not in any way 
#   representing the number of butterflies. They should be helpful 
#   in a relative sense of size, but not in absolute size.
WatchList %<>% 
    mutate(SmallPopSize = ifelse(AUC_Abundance < quantile(AUC_Abundance, 0.25),
                                 'Smallest quartile', ''))

# Synthesize for export
WatchListShort <- WatchList %>%
    select(Species, ScientificName, CommonName,
           trend.est.real, ProbDecreasing,
           ProportionRemaining, Urgency,
           SmallPopSize, SmallRangeSize,
           MigrationVerdict, Voltinism, Overwinter, HostPlant) %>% 
    mutate(trend.est.real = trend.est.real %>% round(2),
           ProportionRemaining = ProportionRemaining  %>% round(2)) %>% 
    arrange(trend.est.real)
CommunityWatchListShort <- CommunityWatchList %>%
    select(Name,
           trend.est.real, ProbDecreasing,
           ProportionRemaining, Urgency) %>% 
    mutate(trend.est.real = trend.est.real %>% round(2),
           ProportionRemaining = ProportionRemaining  %>% round(2))

# WatchListShort %>% View
# WatchList %>% View

# Save files - one formatted, one with all info
write.csv(WatchListShort,
          file = 'Output/WatchList/FormattedWatchList.csv',
          row.names = FALSE)
write.csv(WatchList, 
          file = 'Output/WatchList/LongWatchList.csv',
          row.names = FALSE)
write.csv(CommunityWatchListShort,
          file = 'Output/WatchList/FormattedCommunityWatchList.csv',
          row.names = FALSE)
write.csv(CommunityWatchList,
          file = 'Output/WatchList/LongCommunityWatchList.csv',
          row.names = FALSE)
