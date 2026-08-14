# InsectWatchlists



## Repository Directory

1. [Code](Code): Contains all code files used for the project
2. [Data](Data): Contains publicly available data files use for the project

-------------------------------------------------------------------------------

## R Code and Workflow

## Code

### Workflow
1. [01_ChapterOneInfo.r]: Comparison of files to chapter one files if stored locally, to ensure up to date results at the beginning of the project. If running this repository without those data, uncomment the line that says `Ch1Checks <- FALSE` so that the `else` part of the `ifelse` statement always runs. 

### Miscellaneous code

1. [Eliza]: Files for Eliza to work on; not all referenced files are present in the repository.

## Data
Some data are proprietary and cannot be shared without permissions. I am still working out which ones and am erring on the side of caution for which ones are released.

### Processed data from Leuenberger et al., 2025 
1. [AllIndividualSpp-Trends.RData]: Trend estimate, credible intervals, species information, trait information for each species, proportion remaining, etc. Model output from integrated community model in Leuenberger et al. 2025.
2. [AllIndividualSpp-PlotData.RData]: Median, mean, year, and species. Model output from integrated community model in Leuenberger et al. 2025.  
3. [Communities.RData]: Results from regression models comparing trends for functional groups of butterflies (e.g. Migrants compared to Residents). Contains trends, credible intervals, proportion overlapping zero, etc.

### Trait data
4. [BflyNames.csv](FromChapterOne\Traits\BflyNames.csv): Contains family, NABA Code (`UMD_Code`), scientific name, common name, and additional information about each species in the NABA dataset. 
2. [ButterflyTraitGroups.csv](FromChapterOne\Traits\ButterflyTraitGroups.csv): Collation of butterfly traits and groupings. Includes a count of observations, but those numbers are not the final count. 
4. [TraitsButterfly.csv](FromChapterOne\Traits\TraitsButterfly.csv): Trait data from Mike and Elise Larsen, used to check a couple of overwintering stages (diapause).
5. [sbus.traits_w_disturb.nov2023.csv](FromChapterOne\Traits\sbus.traits_w_disturb.nov2023.csv): Trait data with overwintering codes, from Mike and Elise Larsen as well. 

### Covariate data
1. [CountyCovariates_percOpenNoWaterNoUrb.csv](Data/CountyCovariates_percOpenNoWaterNoUrb.csv): County-level data on proportion of open land, excluding water and urban land covers.
2. [totalSites_propOpen_noWaternoUrb.csv](Data/totalSites_propOpen_noWaternoUrb.csv): Site-level data on proportion of open land, excluding water and urban land covers. Includes location ID and program.

### Miscellaneous data
1. [BflyNames.csv](Data/BflyNames.csv): Contains family, NABA Code (`UMD_Code`), scientific name, common name, and additional information about each species in the NABA dataset. 
2. [ButterflyTraitGroups.csv](Data/ButterflyTraitGroups.csv): Initial functional trait groupings for butterfly species, based on LepTraits and expert knowledge. Split species into four groups: migratory, resident univoltine, resident generalist, and resident specialist. Includes a count of observations, but those numbers are not the final count. 
3. [traits_w_disturb.nov2023.csv](Data/traits_w_disturb.nov2023.csv): Trait data from Mike and Elise Larsen, used for overwintering (diapause) data. 
4. [TraitsButterfly.csv](https://github.com/zipkinlab/Leuenberger_etal_2025_PNAS/blob/main/Data/TraitsButterfly.csv): Trait data from Mike and Elise Larsen, used to check a couple of overwintering stages (diapause).
5. [CountyKey.RData](Data/CountyKey.RData): County indicator and county name, used to keep track of which county is which during post-processing. Originally created in [TryModel_spAbundance.R](Code/R/TryModel_spAbundance.R), line 214 (commented out)

## Data availability statement:
Covariate data and data regarding names and groups are available. Butterfly data are proprietary and were obtained from the North American Butterfly Association (https://www.naba.org/), the Iowa Butterfly Survey Network (https://www.reimangardens.com/collections/insects/iowa-butterfly-survey-network/), the Illinois Butterfly Monitoring Network (https://bfly.org/), the Michigan Butterfly Network (https://michiganbutterfly.org/) and the Ohio Lepidopterists (http://www.ohiolepidopterists.org/). These data may be available upon reasonable request to LR and with permission from the aforementioned programs.

## Code availability statement: 
Code needed to run analyses (R scripts) is available at this GitHub repository: https://github.com/wleuenberger/ButterflyCommunityTrends.
