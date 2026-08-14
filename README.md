# InsectWatchlists



## Repository Directory

1. [Code](Code): Contains all code files used for the project
2. [Data](Data): Contains publicly available data files use for the project

-------------------------------------------------------------------------------

## R Code and Workflow

## Code

### Data preparation
1. [01_ChapterOneInfo.r]: Comparison of files to chapter one files if stored locally, to ensure up to date results at the beginning of the project. If running this repository without those data, uncomment the line that says `Ch1Checks <- FALSE` so that the `else` part of the `ifelse` statement always runs. 
2. [SWAPReconciliation.r]: Several state wildlife action plans were updated during this study (around the end of 2025). This code walked through the updated lists and made sure we used the correct versions. It outputted ConsolidatedVerdicts.csv as the file to use for conservation rankings.
3. [SpeciesRangeMaps.r]: From Mike Belitz. Calculates ranges for particular species that I didn't get from Eliza Grames
4. [Shapefiles.r]: Calculate geographic range statistics for butterflies. 
5. [BAMONA.r]: Consolidate and clean data from Butterflies and Moths of North America 

### Watchlist creation
1. [CreateWatchList.r]: Compiles all the information to rank species by conservation risk. Cleans species names as needed from as some different information is pulled in.
 - Takes chapter one information
 - Adds conservation rankings
 - Adds range statistics
 - Separates out *Colias* spp. 
 - Combine trends and species range data
 - Add in range change (historical to contemporary)
 - Rescale values to between 0 (low risk) and 1 (high risk) to represent conservation risk, sometimes with multiple pieces of information
 - Consolidate multiple metrics into an overall score
 - Explore species and patterns for summaries and figures
 - Run correlations among conservation risk metrics
 - Output watchlist as csv for formatting and inclusion in manuscript
2. [RangeChange.r]: Regressions comparing conservation metrics and composite score among functional groups of butterflies. 
3. [CommunityWatchList.r]: Graphs output from functional group comparisons of butterfly metrics. Species plots like the waffle plot as well. 


### Miscellaneous code

1. [Eliza]: Files for Eliza to work on; not all referenced files are present in the repository.

## Data
Some data are proprietary and cannot be shared without permissions. I am still working out which ones and am erring on the side of caution for which ones are released.

### Conservation plan data
1. [ConsolidatedVerdicts.csv]: Compiled list of conservation plan verdicts, harmonized according to our imperiled/vulnerable/stable categories. Created by SWAPReconciliations.r
1. [Species from StatePlans.11.xlsx]: Compiled list of several different plans - Midwest RSGCN, ESA, IUCN, State wildlife action plans.

### Processed data from Leuenberger et al., 2025 
1. [AllIndividualSpp-Trends.RData]: Trend estimate, credible intervals, species information, trait information for each species, proportion remaining, etc. Model output from integrated community model in Leuenberger et al. 2025.
2. [AllIndividualSpp-PlotData.RData]: Median, mean, year, and species. Model output from integrated community model in Leuenberger et al. 2025.  
3. [Communities.RData]: Results from regression models comparing trends for functional groups of butterflies (e.g. Migrants compared to Residents). Contains trends, credible intervals, proportion overlapping zero, etc.

### Trait data
4. [BflyNames.csv](FromChapterOne\Traits\BflyNames.csv): Contains family, NABA Code (`UMD_Code`), scientific name, common name, and additional information about each species in the NABA dataset. 
2. [ButterflyTraitGroups.csv](FromChapterOne\Traits\ButterflyTraitGroups.csv): Collation of butterfly traits and groupings. Includes a count of observations, but those numbers are not the final count. 
4. [TraitsButterfly.csv](FromChapterOne\Traits\TraitsButterfly.csv): Trait data from Mike and Elise Larsen, used to check a couple of overwintering stages (diapause).
5. [sbus.traits_w_disturb.nov2023.csv](FromChapterOne\Traits\sbus.traits_w_disturb.nov2023.csv): Trait data with overwintering codes, from Mike and Elise Larsen as well. 


## Data availability statement:
Most butterfly data are proprietary and I am working out which can be posted. 

## Code availability statement: 
Code needed to run analyses (R scripts) is available at this GitHub repository: 
