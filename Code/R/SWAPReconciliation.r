# SWAPs got updated around the end of 2025. 
# Some plans (Wisconsin) were previously updated
# Some plans (Michigan, Missouri) do not have updated plans available yet
# Others have both available
# Let's write code to assess species statuses according to each plan
# Use code to recategorize species as imperiled, vulnerable, or stable 
# New plans can be used to validate our approach

# Load other packages
library(tidyverse)
library(magrittr)
library(scales)
library(readxl)

# Read in original listings
Rankings <- read_csv('Data/Listings/Species from StatePlans.11.csv')
# This file has non-breaking spaces and it's really weird encoding
# ChatGPT helped me change the spaces to regular spaces to fix the problem
# Without these conversions, the spaces aren't regular spaces
Rankings %<>% 
    mutate(ScientificName = ScientificName %>% 
        enc2utf8() %>% 
        gsub('\xa0', ' ', ., useBytes = TRUE),
        CommonName = CommonName %>% 
        enc2utf8() %>% 
        gsub('\xa0', ' ', ., useBytes = TRUE),
        Concern_Level_Final = Concern_Level_Final %>% 
        enc2utf8() %>% 
        gsub('\xa0', ' ', ., useBytes = TRUE))

# Create one column out of the RSGCN columns

# Original process
# RSGCN <- Rankings %>% 
#     filter(!is.na(RSGCN_Final)) %>% 
#     select(Species, ScientificName, CommonName,
#         # MWRSGCN columns
#         RSGCN_Final, Regional_Responsibility_Final, 
#             Responsibility_Overriding_Factor, Concern_Level_Final,
#         )
# RSGCN %<>% 
#     mutate(RSGCN_Verdict = case_when(RSGCN_Final == 'RSGCN' ~ 'Vulnerable',
#         .default = NA),
#         RSGCN_Verdict = case_when(
#             Concern_Level_Final %in% c('High', 'Very High') ~ 'Imperiled', 
#             .default = RSGCN_Verdict))
# RSGCN %>% View

# Final decision (in original object)
Rankings %<>% 
    mutate(RSGCN_Verdict = case_when(RSGCN_Final == 'RSGCN' ~ 'Vulnerable',
        .default = NA),
        RSGCN_Verdict = case_when(
            Concern_Level_Final %in% c('High', 'Very High') ~ 'Imperiled', 
            .default = RSGCN_Verdict))

RankingsLong <- Rankings %>% 
    select(Species, ScientificName, CommonName,
        # IUCN Red List
        IUCN, 
        # Endangered Species Act
        # ESA, 
        # MWRSGCN columns
        RSGCN_Verdict,
        # SWAP listings
        IA_Listing, IL_Listing, IN_Listing, MI_Listing, 
        MN_Listing, MO_Listing, WI_Listing, OH_Listing) %>% 
    pivot_longer(!c(Species, ScientificName, CommonName),
        names_to = 'Listing', values_to = 'Label') 

# Typo for Cobweb skipper. 2015 IL is supposed to be ST (threatened)
RankingsLong %<>% 
    mutate(Label = case_when(
        Species == 'HESMET' & Listing == 'IL_Listing' ~ 'ST',
        .default = Label
    ))

Originals <- tibble(Listing = RankingsLong$Listing %>% unique)
Originals %<>% 
    mutate(Version = 
        case_when(
            Listing %in% c('IUCN') ~ NA,
            Listing == 'RSGCN_Verdict' ~ 2015,
            Listing == 'WI_Listing' ~ 2025,
            Listing %in% c('IA_Listing', 'MI_Listing', 'MN_Listing', 
                'MO_Listing', 'OH_Listing') ~ 2015,
            # IL was 2015 or maybe 2005, not 100% sure
            Listing == 'IL_Listing' ~ 2015, 
            # IN was not clearly dated, presumed 2015
            Listing == 'IN_Listing' ~ 2015)
        )

# Add this metadata column back to the rankings dataframe
RankingsLong %<>% 
    left_join(Originals)
RankingsLong %>% 
    head

ESA_Verdicts <- tibble()

AllOriginalRankings <- RankingsLong %>% 
    filter(!is.na(Label)) %>% 
    select(Listing, Label, Version) %>% 
    distinct %>% 
    arrange(Listing)
# write.csv(AllOriginalRankings,
#     file = 'Data/Listings/AllOriginalRankings.csv', 
#     row.names = FALSE)
RankingsLong %>% 
    # Not in IN SWAP, but mentioned in IN part of RSGCN
    # filter(Label == 'WL')
    # SPC = Species of special concern
    # filter(Label == 'SLL-SPC')
    # Possibly extirpated; both are endangered in Wisconsin
    filter(Label == 'SH')

OriginalVerdicts <- read_csv('Data/Listings/AllOriginalRankings_PlusVerdicts.csv')
RankingsLong %<>% 
    left_join(OriginalVerdicts)# %>% 
    # filter(!is.na(Label)) #%>% 
    #View

# Read in new state plan information
IA_2025 <- read_excel('Data/Listings/Species from StatePlans.11.xlsx',
    sheet = 'Iowa')
IA_2025 %<>% 
    mutate(Verdict = case_when(
        WL_20260422 == 'SGCN' ~ 'Vulnerable',
        WL_20260422 == 'Not SGCN' & 
            (is.na(Notes) | Notes != 'Extirpated') ~ 'Stable',
        Notes == 'Extirpated' ~ 'Extirpated' 
        ),
        Listing = 'IA_Listing',
        Version = 2025)
IA_2025 %<>% 
    rename(Label = WL_20260422)

IL_2025 <- read_excel('Data/Listings/Species from StatePlans.11.xlsx',
    sheet = 'Illinois')
IL_2025 %<>% 
    filter(!is.na(IL_New)) %>% 
    mutate(
        Verdict = case_when(
            grepl('S1', IL_New) ~ 'Imperiled',
            grepl('SE', IL_New) ~ 'Imperiled',
            grepl('ST', IL_New) ~ 'Vulnerable',
            grepl('S2', IL_New) ~ 'Imperiled'
        ),
        Verdict = case_when(
            # Classify the uncertain ones more conservatively
            grepl('S1S3', IL_New) ~ 'Vulnerable',
            grepl('S2S3', IL_New) ~ 'Vulnerable',
            .default = Verdict
        ),
        Listing = 'IL_Listing',
        Version = 2025
    )
# Check on the uncertain labels
# IL_2025 %>% 
#     select(IL_New, Verdict) %>% distinct %>% View
IL_2025 %<>% 
    rename(Label = IL_New,
        ScientificName = `Scientific Name`,
        CommonName = `Common Name`)


IN_2025 <- read_excel('Data/Listings/Species from StatePlans.11.xlsx',
    sheet = 'Indiana')
IN_2025 %<>% 
    rename(ScientificName = `Scientific Name`,
        CommonName = `Common Name`) %>% 
    mutate(Listing = 'IN_Listing', 
        Version = 2025)
IN_2025 %<>% 
    mutate(Verdict = case_when(
        IN_Status_2025 == 'Endangered' ~ 'Imperiled',
        IN_Status_2025 == 'Threatened' ~ 'Vulnerable',
        .default = 'Stable'
    ))
IN_2025 %<>% 
    rename(Label = IN_Status_2025)

MI_2025 <- read_excel(
    'Data/Listings/2025-2035 MI SWAP/PDFs for Sharing Mar 2026/Appendix 1. SGCN list.xlsx',
    skip = 5
    )
MI_2025 %<>% 
    filter(`Sub-Taxa` == 'Butterflies and Moths') %>% 
    filter(
        # Remove moths by various names
        !grepl('moth', Common_Name),
        !grepl('Moth', Common_Name),
        !grepl('underwing', Common_Name),
        !grepl('dart', Common_Name),
        !grepl('relic', Common_Name),
        !grepl('Eucosma', Common_Name),
        !grepl('cutworm', Common_Name),
        !grepl('merolonche', Common_Name),
        !grepl('brocade', Common_Name),
        !grepl('sphinx', Common_Name),
        !grepl('oncocnemis', Common_Name),
        !grepl('sympistis', Common_Name),
        !grepl('xestia', Common_Name),
        !grepl('pygarctia', Common_Name),
        !grepl('brachionyncha', Common_Name),
        !grepl('borer', Common_Name)
    )
MI_2025 %<>%     
    mutate(
        Verdict = case_when(
            Status_2019 == 'E' ~ 'Imperiled',
            .default = 'Vulnerable'
        ),
    Listing = 'MI_Listing',
    Version = 2025
    )
MI_2025 %<>% 
    rename(Label = Status_2019,
        ScientificName = Scientific_Name,
        CommonName = Common_Name)

MN_2025 <- read_excel('Data/Listings/Minnesota 2025 List of SGCN and SNI.xlsx', 
    sheet = 'Animal SGCN & SNI')
MN_2025 %<>% 
    filter(
        # Just pull out Leps
        Taxa == 'Butterflies, Moths (Class Insecta; Order Lepidoptera)',
        # All butterflies in the dataset have common names 
        # Based on WL read-through and knowing our species
        !is.na(`Common Name`)
    ) %>% 
    filter(
        # Remove moths by various names
        !grepl('moth', `Common Name`),
        !grepl('underwing', `Common Name`),
        !grepl('borer', `Common Name`)
    ) %>% 
    filter(
        # Let's remove the Species in Need of Information (SNI) 
        # as they aren't watchlist yet
        `SGCN/SNI` == 'SGCN',
        # Similarly, remove 'SU species - Unrankable
        # Species that MN has compiled data and considered, but inadequate 
        # information is available
        `S-rank` != 'SU'
    )
MN_2025$`S-rank` %>% unique
MN_2025 %>% 
    filter(`S-rank` == 'SH')
MN_2025 %>% 
    filter(`S-rank` == 'SU')
MN_2025 %>% 
    filter(`S-rank` == 'S5')
MN_2025 %>% 
    filter(`S-rank` == 'S1')    
MN_2025 %>% 
    filter(`S-rank` == 'S2')
MN_2025 %>% 
    filter(`S-rank` == 'S3')
MN_2025 %<>% 
    mutate(
        Verdict = case_when(
            `S-rank` %in% c('S1', 'S2') ~ 'Imperiled',
            `S-rank` %in% c('S3') ~ 'Vulnerable',
            # `S-rank` %in% c('S4', 'S5') ~ 'Secure',
            # Monarch is SGCN despite S5, rank as vulnerable
            # Due to decline, other listings
            `S-rank` %in% c('S4', 'S5') &
                `SGCN/SNI` == 'SGCN' ~ 'Vulnerable',
            `S-rank` == 'SH' &
                (!is.na(`Listing Status`) & 
                    grepl('S-END', `Listing Status`)) ~ 'Imperiled',
            `S-rank` == 'SH' &
                (is.na(`Listing Status`) | 
                    grepl('S-THR', `Listing Status`)) ~ 'Vulnerable',
            ),
        Listing = 'MN_Listing',
        Version = 2025
        ) 
MN_2025 %<>% 
    rename(Label = `SGCN/SNI`,
        ScientificName = `Scientific Name`,
        CommonName = `Common Name`)
# Quick look at verdicts and info leading to them.
# MN_2025 %>% 
#     select(`Scientific Name`, `Common Name`, `S-rank`, `Listing Status`, Verdict) %>% 
#     print(n = 28)

MO_2015_2020 <- read_excel('Data/Listings/Species from StatePlans.11.xlsx',
    sheet = 'Missouri')
MO_2015_2020 %<>% 
    mutate(
        Verdict = case_when(
            StateRank %in% c('S1', 'S2') ~ 'Imperiled',
            # Uncertain
            StateRank == 'SU' ~ NA,
            # All others (S2S3, S2S4, S3, S5 but characteristic species)
            # List as vulnerable as they're being watched
            .default = 'Vulnerable'
        ),
        Listing = 'MO_Listing',
        Version = Year
    )
MO_2015_2020 %<>% 
    rename(Label = StateRank)

OH_2025 <- read_excel('Data/Listings/Species from StatePlans.11.xlsx',
    sheet = 'Ohio')
OH_2025 %<>% 
    mutate(
        Verdict = case_when(
            OH_Status == 'Endangered' ~ 'Imperiled',
            OH_Status %in% c('Threatened', 'Species of Concern', 'Special Interest') ~ 'Vulnerable',
            OH_Status == 'Extirpated' ~ 'Extirpated'
        ),
        Listing = 'OH_Listing',
        Version = 2025
    ) 
OH_2025 %<>% 
    rename(Label = OH_Status,
        ScientificName = `Scientific Name`,
        CommonName = `Common Name`)

WI_2020_2025 <- read_excel('Data/Listings/Species from StatePlans.11.xlsx',
    sheet = 'Wisconsin')
WI_2020_2025 %<>% 
    mutate(
        Verdict = case_when(
            WWAP == 'SGCN' ~ 'Vulnerable',
            .default = NA
        ),
        Listing = 'WI_Listing'
    )
WI_2020_2025 %<>% 
    rename(Label = WWAP)

Columns <- c('CommonName', 'ScientificName', 
    'Listing', 'Version', 'Label', 'Verdict')
Updated <- IL_2025[,Columns] %>% 
    bind_rows(IN_2025[,Columns]) %>% 
    bind_rows(IA_2025[,Columns]) %>% 
    bind_rows(MI_2025[,Columns]) %>% 
    bind_rows(MN_2025[,Columns]) %>% 
    bind_rows(MO_2015_2020[,Columns]) %>% 
    bind_rows(OH_2025[,Columns]) %>% 
    bind_rows(WI_2020_2025[,Columns])

# Change some scientific names
Updated %<>% 
    mutate(
        ScientificName = gsub('aphrodite aphrodite', 'aphrodite', ScientificName),
        ScientificName = gsub('muticum', 'mutica', ScientificName),
        ScientificName = gsub('Lethe (Satyrodes)', 'Satyrodes', ScientificName),
        ScientificName = gsub(' (Artogeia)', '', ScientificName),
        ScientificName = gsub('caros', 'peckius', ScientificName),
        ScientificName = gsub('Pyrisitia', 'Eurema', ScientificName),
        ScientificName = gsub('Heraclides', 'Papilio', ScientificName),
        ScientificName = gsub('Pterourus', 'Papilio', ScientificName),
        ScientificName = gsub('Colias eurytheme', 'Colias eurytheme/philodice', ScientificName),
        ScientificName = gsub('Colias philodice', 'Colias eurytheme/philodice', ScientificName),
        ScientificName = gsub('Zerene', 'Colias', ScientificName),
        ScientificName = gsub('Tharsalea', 'Lycaena', ScientificName),
        ScientificName = gsub('hypophlaeas', 'phlaeas', ScientificName),
        ScientificName = gsub('Callophyrs', 'Callophrys', ScientificName),
        ScientificName = gsub('Cupido', 'Everes', ScientificName),
        ScientificName = gsub('Argynnis', 'Speyeria', ScientificName),
        ScientificName = gsub('Atryonopsis', 'Atrytonopsis', ScientificName),
        ScientificName = gsub('hiann', 'hianna', ScientificName),
        ScientificName = gsub('hiannaa', 'hianna', ScientificName),
        ScientificName = gsub('Atryone', 'Atrytone', ScientificName),
        ScientificName = gsub('Atyrone', 'Atrytone', ScientificName),
        ScientificName = gsub('Gesta', 'Erynnis', ScientificName),
        ScientificName = gsub('Incisalia', 'Callophrys', ScientificName),
        ScientificName = gsub('Lethe anthedon', 'Enodia anthedon', ScientificName),
        ScientificName = gsub('Pyrgus wyandot', 'Pyrgus centaureae', ScientificName),
        ScientificName = gsub('phaeton phaeton', 'phaeton', ScientificName),
        ScientificName = gsub('mitchellii mitchellii', 'mitchellii', ScientificName)
    )  

RankingsLong
Updated
# A couple additional species aren't in RankingsLong, add them here
AddSpp <- tibble(Species = c('EREDI2', 'PYRCEN'),
    ScientificName = c('Erebia discoidalis', 'Pyrgus centaureae'))

Spp <- RankingsLong %>% 
    select(Species, ScientificName) %>% 
    distinct %>% 
    filter(!is.na(Species)) %>% 
    bind_rows(AddSpp)

# Can remove all the species that don't have a Species code
Updated %<>% 
    left_join(Spp) %>% 
    filter(!is.na(Species))

# Remove the 2015 rows from updated before adding them
Updated %<>% 
    filter(Version != 2015)

# Remove the NA rows for simplicity
RankingsNotNA <- RankingsLong %>% 
    filter(!is.na(Verdict))
# Let's just grab IUCN and ESA and RSGCN
# Actually ignore that ESA column - add ESA in afterwards
NotStates <- RankingsNotNA %>% 
    filter(Listing %in% c('IUCN', 'RSGCN_Verdict'))
    # filter(Listing %in% c('IUCN', 'ESA', 'RSGCN_Verdict'))

# All the updated ones
RankingsAll <- 
    NotStates %>% 
    bind_rows(Updated)

# Look at the species that are extirpated somewhere
# See if any are extirpated everywhere
# If they are, that's tricky, if not, ignore extirpated and use the other categories
ExtirpatedSpp <- RankingsAll %>% 
    filter(Verdict == 'Extirpated')
RankingsAll %>% 
    filter(Species %in% ExtirpatedSpp$Species) %>% 
    select(Species, Verdict) %>% 
    distinct %>% 
    arrange(Species) %>% 
    select(Species) %>%
    table
# Yes Common Ringlet COETUL is extirpated from IA (but fine in other states) 
# Ignore this one, it's listed as not SGCN
RankingsAll %>% 
    filter(Species == 'COETUL')

# Add VANVIR to IUCN
RankingsAll$Species[RankingsAll$ScientificName == 'Vanessa virginiensis' & 
    RankingsAll$Listing == 'IUCN']  <- 'VANVIR'

# The two species that are NA's aren't in the later dataset
RankingsAll %<>% 
    filter(!is.na(Species)) %>% 
    filter(!is.na(Verdict))

# Test it out on a sample
OneSpp <- RankingsAll %>% 
    filter(Species == 'LYCAHEL' | Species == 'CELLAD' | Species == 'DANPLE')
OneSpp %>% 
    group_by(Species) %>% 
    mutate(FinalVerdict = ifelse(any(Verdict == 'Imperiled'), 'Imperiled', 
        ifelse(any(Verdict == 'Vulnerable'), 'Vulnerable', 'Secure')))

# Looks good!
Verdicts <- RankingsAll %>% 
    group_by(Species) %>% 
    mutate(FinalVerdict = ifelse(any(Verdict == 'Imperiled'), 'Imperiled', 
        ifelse(any(Verdict == 'Vulnerable'), 'Vulnerable', 
        ifelse(any(Verdict == 'Extirpated'), 'Extirpated', 'Secure')))) %>% 
    arrange(Species)

# Take a look
# Verdicts %>% 
#     select(Species, Verdict, FinalVerdict, Label) %>% 
#     View

#  A few species to inspect
Verdicts %>% 
    filter(Species == 'ATRYHIA')
# S2 SGCN in Minnesota = imperiled
Verdicts %>% filter(Species == 'OARPOW')
# Extirpated from IN, showing up as stable.
# Don't worry about it - imperiled or vulnerable by everywhere else
Verdicts %>% filter(Species == 'POLIMYS')
# Illinois lists Long Dash as S1S3, which, with the S1 comes out as imperiled
# But S1S3 implies uncertainty... maybe vulnerable is better? 
# Other places have it stable

# To use, consolidate and get one row per species
Verdicts %>% 
    select(Species, ScientificName, FinalVerdict) %>% 
    distinct

# Leave this information together to save though
# write.csv(Verdicts, 
#     file = 'Data/Listings/ConsolidatedVerdicts.csv',
#     row.names = FALSE)

# Compare to original listings
Rankings %<>% rename(HighestRanking = 'Highest Ranking')

AddVerdicts <- Verdicts %>% 
    select(Species, FinalVerdict) %>% 
    distinct

Rankings %>% 
    left_join(AddVerdicts) %>% 
    select(Species, ScientificName, CommonName, HighestRanking, FinalVerdict) %>% 
    mutate(Same = HighestRanking == FinalVerdict) %>% 
    arrange(Same) # %>% 
    # write.csv(file = 'Data/Listings/VerdictComparison.csv', row.names = FALSE)

# Downlisted spp
Updated %>% 
    # Check for Atlantis fritillary
    # filter(grepl('Fritillary', CommonName))
    # Dorcas copper
    # filter(grepl('Copper', CommonName))
    # Brown elfin V->NA
    # Henry's Elfin V->S
    # filter(grepl('Elfin', CommonName))
    # Juniper and Red-banded Hairstreaks V->S
    # filter(grepl('Hairstreak', CommonName))
    # filter(grepl('Gemmed', CommonName))
    # filter(grepl('Pearly', CommonName))
    # filter(grepl('Indigo', CommonName))
    # filter(grepl('Sleepy Duskywing', CommonName))
    # filter(grepl('Zebra', CommonName))
    # filter(grepl('Carolina', CommonName))
    # filter(grepl('Gray', CommonName))
    # filter(grepl('Glassywing', CommonName))
    # filter(grepl('Hickory Hairstreak', CommonName))
    filter(grepl('Cloudywing', CommonName))
    # filter(grepl('Aphrodite', CommonName))
    # filter(grepl('Striped Hairstreak', CommonName))

RankingsLong %>% 
    # CALLHEN Just IA in 2015, which now says Not SGCN
    # filter(CommonName == "Henry's Elfin")
    # CALYCEC Just IN in 2015, which now isn't listed
    # filter(CommonName == "Red-banded Hairstreak")
    # CALLGRY Just WI which was the NatureServe and not listing
    # filter(CommonName == "Juniper Hairstreak")
    # Gemmed Satyr no longer listed in IN
    # filter(CommonName == "Gemmed Satyr")
    # ENOANT no longer listed in IN
    # filter(CommonName == "Northern Pearly-eye")
    # Not listing reasons unless notable anymore
    # filter(CommonName == "Wild Indigo Duskywing")
    # filter(CommonName == "Sleepy Duskywing")
    # filter(CommonName == "Zebra Swallowtail")
    # filter(CommonName == "Carolina Satyr")
    # filter(CommonName == "Gray Copper")
    # filter(CommonName == "Little Glassywing")
    # filter(CommonName == "Hickory Hairstreak")
    # filter(CommonName == "Striped Hairstreak")
    # filter(CommonName == "Aphrodite Fritillary")
    filter(CommonName == "Northern Cloudywing")

# Iowa delisted a bunch, updating how WI was included changed a bunch,
# Indiana changed some (delisted)

# I am good with the changes 5/29/2026

# Check the endangered species 
# ESA_Verdicts <- Rankings %>% filter(Listing == 'ESA')
# Rankings %>% 
#     filter(Species %in% ESA_Verdicts$Species) %>% 
#     arrange(Species) #%>% View
# no species' rank is influenced by the current ESA column
# But I'm not sure where the info in the current column comes from
# It doesn't match the ESA listings
# We should have:
#  Mitchell's Satyr (endangered)
#  Poweshiek Skipperling (endangered)
#  Dakota Skipper (threatened)
#  if subspecies (which we aren't): Karner Blue (endangered)
