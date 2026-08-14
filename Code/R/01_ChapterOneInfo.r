# Butterfly conservation watchlist
# Wendy Leuenberger; leuenbe9@msu.edu
# Use information from ButterflyChapterOne to calculate trends, half-life, proportion lost
# Most percentage, etc. code is from ButterflyChapterOne/Code/R/Abundances.R

# Load packages
library(tidyverse)
library(magrittr)
library(pracma)  # trapz function

# Butterfly trend data from ChapterOne
# Copied into this repository
# Compare files in this directory to ChapterOne repository
# Source code for species traits
WatchListFiles <- c(
    # Butterfly trend data
    'FromChapterOne/AllIndividualSpp-Trends.RData',
    # Butterfly data each year
    'FromChapterOne/AllIndividualSpp-PlotData.RData',
    # Community level trends
    'FromChapterOne/Communities.RData',
    # Code file
    'FromChapterOne/Traits/SpeciesFunctionalTraits.R',
    # Trait groups
    'FromChapterOne/Traits/ButterflyTraitGroups.csv',
    # SBUS traits
    'FromChapterOne/Traits/sbus.traits_w_disturb.nov2023.csv',
    # Traits
    # 'FromChapterOne/Traits/TraitsButterfly.csv',
    # Names, including common names
    'FromChapterOne/Traits/BflyNames.csv'
)
ChapterOneFiles <- c(
    # Butterfly trend data
    '../ButterflyChapterOne/Output/12_AbundanceTrends/AllIndividualSpp-Trends.RData',
    # Butterfly data each year
    '../ButterflyChapterOne/Output/12_AbundanceTrends/AllIndividualSpp-PlotData.RData',
    # Community-level trends
    '../ButterflyChapterOne/Output/12_AbundanceTrends/Communities.RData',
    # Code file
    '../ButterflyChapterOne/Code/R/SpeciesFunctionalTraits.R',
    # Trait groups
    '../ButterflyChapterOne/Data/ButterflyTraitGroups.csv',
    # SBUS traits
    '../ButterflyChapterOne/Data/sbus.traits_w_disturb.nov2023.csv',
    # Traits
    # '../ButterflyChapterOne/Data/TraitsButterfly.csv',
    # Names, including common names
    '../ButterflyChapterOne/Data/BflyNames.csv'
)

# Calculate if WatchListFile is older than ChapterOneFile
# This way, we will know if revisions have changed ChapterOne
# Note - these might not work on everyone's computer
#   depends on relative file path of both ButterflyChapterOne
#   and ButterflyWatchList 

# Pull out timestamps from each file
WatchListFiles %<>% 
    file.info()
ChapterOneFiles %<>% 
    file.info()

# Compare times
Ch1Checks <- ChapterOneFiles$mtime - WatchListFiles$mtime > 0

# Force Ch1Checks to be FALSE so that the code below always runs
# Do this if you do are not Wendy and are running this code!
# Or if you're future Wendy and on a different computer
# Ch1Checks <- FALSE

if ( any(Ch1Checks == TRUE) ) {
    stop( 'Chapter One has been updated since the file was copied into the ButterflyWatchList repository' )
} else {
    print('Sourcing species functional traits')
    # source code file
    source('FromChapterOne/Traits/SpeciesFunctionalTraits.R')
    # Load objects
    print('Loading species trend and names data')
    # load trends
    load('FromChapterOne/AllIndividualSpp-Trends.RData')  # object: Trends
    load('FromChapterOne/AllIndividualSpp-PlotData.RData')  # object: PlotData
    load('FromChapterOne/Communities.RData')  # object: post.hoc.df
    CommunityTrends <- post.hoc.df  # Rename object
    # load BflyNames
    Names <- read_csv('FromChapterOne/Traits/BflyNames.csv')
}

# Add the functional group data to the trends
Trends %<>% left_join(Groups, join_by(Species == Code))

# Calculate if trends are significant or not
Trends %<>%
    mutate(
        DiffZero = ifelse(
        (Trends$trend.025 < 0 & Trends$trend.975 < 0) |
            (Trends$trend.025 > 0 & Trends$trend.975 > 0),
        'Different',
        'Not different'
        ),
        ProbDecreasing = 1 - trend.prob.pos
    )
CommunityTrends %<>% 
    mutate(
        DiffZero = ifelse(
        (trend.025 < 0 & trend.975 < 0) |
            (trend.025 > 0 & trend.975 > 0),
        'Different',
        'Not different'
        ),
        ProbDecreasing = 1 - trend.prob.pos
    )

# Look at one species with exact CI's on the line
Trends %>%
    filter(trend.prob.pos == 0.025 |
                trend.prob.pos == 0.975)
CommunityTrends %>% 
    filter(trend.prob.pos == 0.025 |
                trend.prob.pos == 0.975)
# ATRARO should be considered decreasing (97.5 is -0.0002)
Trends %>%
    summarize(
        Increasing = sum(trend.prob.pos > 0.975),
        Decreasing = sum(trend.prob.pos <= 0.025),
        Stable = sum(DiffZero == 'Not different')
    )


# Number Increasing, Stable, Decreasing
NumberTrends <- Trends %>%
    group_by(Group) %>%
    summarize(
        Increasing = sum(trend.prob.pos > 0.975),
        Decreasing = sum(trend.prob.pos <= 0.025),
        Stable = sum(DiffZero == 'Not different')
    )
# All spp combined

NumberCommunityTrends <- CommunityTrends %>% 
    filter(MeanCompare == 'Mean') %>% 
    group_by(Name) %>% 
    summarize(
        Increasing = sum(trend.prob.pos > 0.975),
        Decreasing = sum(trend.prob.pos <= 0.025),
        Stable = sum(DiffZero == 'Not different')
    )


# Need to transform from the covariates to the percent change
# See how the transformation works with some numbers
Transform <- tibble(LogTrend = seq(-0.05, 0.05, by = 0.01))
Transform %>%
    mutate(ExpTrend = exp(LogTrend),
           Percent = (ExpTrend - 1) * 100)

# Put trends on real scale and times 100 for figures
Trends %<>%
    mutate(
        trend.025.real = (exp(trend.025) - 1) * 100,
        trend.est.real = (exp(trend.est) - 1) * 100,
        trend.975.real = (exp(trend.975) - 1) * 100
    )
CommunityTrends %<>% 
    mutate(
        trend.025.real = (exp(trend.025) - 1) * 100,
        trend.est.real = (exp(trend.est) - 1) * 100,
        trend.975.real = (exp(trend.975) - 1) * 100
    )

# Calculate proportion remaining after 32 years (1992 - 2023)
# Used as the 2023 component of the FannedTrends object/plot 
Trends %<>% 
    mutate(ProportionRemaining = (1 + trend.est.real / 100) ^ 32)
CommunityTrends %<>% 
    mutate(ProportionRemaining = (1 + trend.est.real / 100) ^ 32)

# Calculate trends for credible intervals for discussion thoughts
Trends %>% 
    filter(Species %in% c('OARPOW', 'HESMET')) %>% 
    mutate(PropRemain.025 = (1 + trend.025.real / 100) ^ 32,
        PropRemain.975 = (1 + trend.975.real / 100) ^ 32) %>% 
    select(Species, starts_with('Prop'))

# Make into tibble for tidyverse ease
Trends %<>% as_tibble
CommunityTrends %<>% as_tibble

# Some species codes have a bunch of subspecies linked to them 
# These get a row each of duplicated results 
# Custom pull out all but the common name we're interested in 
CommonNames <- Names %>% 
    select('Common Name', UMD_Code) %>% 
    distinct() %>% 
    # filter(UMD_Code != 'CALLGRY' |
    #         `Common Name` == 'Juniper Hairstreak')
    filter(!(UMD_Code %in% c('CALLGRY', 
                             'CELLAD',
                             'COETUL',
                             'ERYJUV',
                             'LYCADOR',
                             'PAPPOL',
                             'PIENAP', 
                             'POLYFAU',
                             'SPEYATL')) | 
            `Common Name` %in% c('Juniper Hairstreak',
                                 'Spring Azure',
                                 'Common Ringlet',
                                 "Juvenal's Duskywing",
                                 'Dorcas Copper',
                                 'Black Swallowtail',
                                 'Mustard White',
                                 'Green Comma',
                                 'Atlantis Fritillary')) %>% 
    rename(CommonName = 'Common Name')

# Check to make sure each species has only one common name associated
Trends %>% 
    select(Species) %>% 
    left_join(CommonNames,
              join_by(Species == UMD_Code)) %>% 
    group_by(Species) %>% 
    filter(n()>1)

# Add in common names
Trends %<>% 
    left_join(CommonNames,
              join_by(Species == UMD_Code))

# Calculate half-life/urgency: estimated years until 
# an additional 50% of the pop is lost
Trends %<>% 
    mutate(HalfLife.est = (log(0.5) / log(1 + trend.est.real / 100)),
           HalfLife.025 = (log(0.5) / log(1 + trend.025.real / 100)),
           HalfLife.975 = (log(0.5) / log(1 + trend.975.real / 100)),
           HalfLifeRange = HalfLife.975 - HalfLife.025)
CommunityTrends %<>% 
    mutate(HalfLife.est = (log(0.5) / log(1 + trend.est.real / 100)),
           HalfLife.025 = (log(0.5) / log(1 + trend.025.real / 100)),
           HalfLife.975 = (log(0.5) / log(1 + trend.975.real / 100)),
           HalfLifeRange = HalfLife.975 - HalfLife.025)

# Output a list of species names to get range blobs from Eliza/Chris
JustSpecies <- Trends %>% 
    select(Species, ScientificName) %>% 
    add_row(Species = 'COLEU2',
            ScientificName = 'Colias eurytheme') %>% 
    add_row(Species = 'COLPHI',
            ScientificName = 'Colias philodice')
# write.csv(JustSpecies,
#           file = 'Output/WatchList/SpeciesList.csv',
#           row.names = FALSE)

# Relative abundance
## Total abundance per species 
SppAbundances <- PlotData %>%
    mutate(RealScaleMedian = exp(Median)) %>%
    group_by(Species) %>%
    summarize(AUC_Abundance = trapz(x = year, y = RealScaleMedian))
  
SppAbundances %<>%
    arrange(AUC_Abundance) %>%
    mutate(AUC_Sum = cumsum(AUC_Abundance),
           SmallToLarge = 1:nrow(SppAbundances))

Trends %<>% 
    left_join(SppAbundances[,c('Species', 'AUC_Abundance')])
