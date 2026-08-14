library(dplyr)
library(stringr)
library(readr)
library(magrittr)
library(tidyverse)
library(readxl)
install.packages("janitor")
 # reading in data and filtering species
ESA_Species_Search_Results <- read_csv("Data/Listings/ESA Species Search Results.csv")
ESA_Species_Search_Results %<>% rename(CommonName = "Common Name")
  filtered_df <- filter(ESA_Species_Search_Results,
                        grepl("butterfly", CommonName, ignore.case = TRUE))
write.csv(filtered_df, "ESA.Butterfly.Species.Present",row.names=FALSE)
  #reading in data and filtering species
Midwest_RSGCN_Grid_view <- read_csv("Data/Listings/Midwest\ RSGCN-Grid\ view.csv")
  filtered_df2 <- filter(Midwest_RSGCN_Grid_view, grepl("Butterflies and skippers", Subtaxon, ignore.case=TRUE))
  write.csv(filtered_df2, "Midwest.RSGCN.Butterfly.Species.Present", row.names=FALSE)
  df1 <- filtered_df
  df2 <- Listings

common_names <- read_excel('Data/Listings/common_names.xlsx')  
common_names <- filter(common_names, language=="English")
taxonomy <- read_csv('Data/Listings/taxonomy.csv')
  taxonomy %<>% left_join(common_names)
  
  

  # reading in data and filtering species
IUCN_Species_Search_Results <- read_csv("Data/Listings/IUCN Assessments.csv")
  filtered_df3 <- filter(IUCN_Species_Search_Results,
                        grepl("english", language, ignore.case = TRUE))
  #Joining common_names with filtered_df3
joined_data<-left_join(filtered_df3,common_names, by="scientificName")


# Joins plans

# Read in Listings.xlsx Tab 1 (read_xl function specify the sheet/tab)

# Add the RSGCN species - full_join
# Make sure it has all species from both lists

# Same for ESA - except we don't care about ESA species that aren't in Listings or RSGCN. Left_join

# GOAL: 1 list with all species in the study

# Then add IUCN data to the list with all species.
# Left_join (Listings first, then IUCN in arguments)

# Check for duplicate rows 
# Duplicate Species (ALPHA IDs)

#joining together all data so far
temp_joined_data<-left_join(joined_data,filtered_df2,by = c("name"="Common_Name"))
final_join_data<-left_join(temp_joined_data, filtered_df,by=c("name"="CommonName"))

