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
write.csv(filtered_df, "Data/Derived/ESA.Butterfly.Species.Present",row.names=FALSE)
  #reading in data and filtering species
Midwest_RSGCN_Grid_view <- read_csv("Data/Listings/Midwest RSGCN-Grid view.csv")
# Wendy's computer
Midwest_RSGCN_Grid_view <- read_csv("Data/Listings/Midwest_RSGCN_Grid_view.csv")

  filtered_df2 <- filter(Midwest_RSGCN_Grid_view, grepl("Butterflies and skippers", Subtaxon, ignore.case=TRUE))
  write.csv(filtered_df2, "Data/Derived/Midwest.RSGCN.Butterfly.Species.Present", row.names=FALSE)
  df1 <- filtered_df

# Wendy added
Listings <- read_excel('Data/Listings/Listings.xlsx')
common_names <- read_excel('Data/Listings/common_names.xlsx')
  
  # I think this line can be deleted; if so, can delete where I loaded Listings
  df2 <- Listings  
  
  common_names <- filter(common_names, language=="English")
  
  # reading in data and filtering species
  IUCN_Species_Search_Results <- read_csv("Data/Listings/IUCN Assessments.csv")
  filtered_df3 <- filter(IUCN_Species_Search_Results,
                         grepl("english", language, ignore.case = TRUE))
  #Joining common_names with filtered_df3
  joined_data<-left_join(filtered_df3,common_names, by="scientificName")
 
   #reading in listings
species_listings <- read_excel("Data/Listings/Listings.xlsx",sheet=1)
  #joining RSGCN data and listings
RSGCN_Listings_data <- full_join(species_listings, filtered_df2, by=c("CommonName"="Common_Name"))
  #joining RSGCN_Listings_data and ESA species
RSGCN_Listings_ESA_data <- left_join(RSGCN_Listings_data, filtered_df, by="CommonName")

  #joining RSGCN_Listings_ESA_data and IUCN species 
Final_joined_data <- left_join(RSGCN_Listings_ESA_data,joined_data, by=c("CommonName"="name"))

Final_joined_data %>% 
  select(ScientificName, CommonName, RSGCN_Final, redlistCategory) #%>% View
Priorities <- Final_joined_data %>% 
  select(ScientificName, CommonName, RSGCN_Final, redlistCategory) %>% 
  filter(!is.na(RSGCN_Final) | !is.na(redlistCategory)) %>% 
  filter(!is.na(RSGCN_Final) | redlistCategory != 'Least Concern') 
# write.csv(Priorities, 
#           file = 'Data/Listings/PrioritySpecies.csv')

# Wendy comments
# Lots of NA's in redlistCategory. Can you spot check and see if they are true NA's or if the names are different and they didn't merge correctly?

# The Migratory Monarch Butterfly is listed as Vulnerable.
# See if you can find them in the data and add it to our dataframe

# filtered_df with the ESA listings doesn't have information about what the listing category is. I think we just have the Karner Blue and Mitchell's Satyr from that list. Can you add an ESA_Listing column to filtered_df with the ESA category