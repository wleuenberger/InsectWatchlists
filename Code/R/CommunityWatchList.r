# Community-oriented (functional group) watchlist

# load packages
library(tidyverse)
library(MetBrewer)
library(ggwaffle)
library(emojifont)
library(ggpubr)
library(cowplot)

# Grab info from Chapter One
# Trends, probability decreasing, proportional population lost,
#  half-life (time until 50% more is lost)
source('Code/R/01_ChapterOneInfo.r')
CommunityTrends

# Load data
# Results from analyses regarding range change, area, and proportion MW
RangeChangeResults <- read_csv('Output/RangeChangeResults.csv')
RangeChangeResults
RangeChangeResults %<>% 
    filter(Level != 'sigma') %>% 
    select(variable, median, prop_less_0, prop_great_0,
        q2.5, q97.5, 
           Response, Comparison, Level) %>% 
    mutate(MeanCompare = 
        case_when(variable %in% 
            c('alpha', 'mu_1', 'A', 'L', 'P', 'PL', 'E') ~ 'Mean', 
            .default = 'Compare'),
        Level = case_when(Comparison == 'Overwinter' ~ variable, 
                          .default = Level)) %>%  
    select(-variable) %>% 
    pivot_wider(
        values_from = c(median, prop_less_0, prop_great_0, q2.5, q97.5), 
                names_from = Response) %>% 
    mutate(Level = case_when(Comparison == 'Overwinter' &
        Level == 'alpha' ~ 'A', .default = Level)) 
RangeChangeResults %<>% 
    mutate(
        Name = case_when(
            Comparison == 'Residency' & Level == 'Resident' ~ 'Residents',
            Comparison == 'Residency' & Level == 'Migrant' ~ 'Migratory',
            Comparison == 'Residency' & Level == 'Comparison' ~ 
                'Migratory - Residents',
            Comparison == 'Voltinism' & Level == 'Univoltine' ~ 'Univoltine',
            Comparison == 'Voltinism' & Level == 'Multivoltine' ~ 
                'Multivoltine',
            Comparison == 'Voltinism' & Level == 'Comparison' ~ 
                'Multivoltine - Univoltine',
            Comparison == 'Specialty' & Level == 'Generalist' ~ 'Generalists',
            Comparison == 'Specialty' & Level == 'Specialist' ~ 'Specialists',
            Comparison == 'Specialty' & Level == 'Comparison' ~ 
                'Generalists - Specialists',
            Comparison == 'Prevalence' & Level == 'Rare' ~ 'Rare',
            Comparison == 'Prevalence' & Level == 'Common' ~ 'Common',
            Comparison == 'Prevalence' & Level == 'Comparison' ~ 
                'Common - Rare',
            Comparison == 'Overwinter' & Level == 'E' ~ 'OverwinterEgg',
            Comparison == 'Overwinter' & Level == 'A' ~ 'OverwinterAdult',
            Comparison == 'Overwinter' & Level == 'P' ~ 'OverwinterPupa',
            Comparison == 'Overwinter' & Level == 'PL' ~ 'OverwinterPL',
            Comparison == 'Overwinter' & Level == 'L' ~ 'OverwinterLarva',
            Comparison == 'Overwinter' & Level == 'E_A' ~ 
                'OverwinterEgg - OverwinterAdult',
            Comparison == 'Overwinter' & Level == 'L_A' ~ 
                'OverwinterLarva - OverwinterAdult',
            Comparison == 'Overwinter' & Level == 'P_A' ~ 
                'OverwinterPupa - OverwinterAdult',
            Comparison == 'Overwinter' & Level == 'PL_A' ~ 
                'OverwinterPL - OverwinterAdult',
            Comparison == 'Overwinter' & Level == 'L_E' ~ 
                'OverwinterLarva - OverwinterEgg',
            Comparison == 'Overwinter' & Level == 'P_E' ~ 
                'OverwinterPupa - OverwinterEgg',
            Comparison == 'Overwinter' & Level == 'PL_E' ~ 
                'OverwinterPL - OverwinterEgg',
            Comparison == 'Overwinter' & Level == 'P_L' ~ 
                'OverwinterPupa - OverwinterLarva',
            Comparison == 'Overwinter' & Level == 'PL_L' ~ 
                'OverwinterPL - OverwinterLarva',
            Comparison == 'Overwinter' & Level == 'P_PL' ~ 
                'OverwinterPupa - OverwinterPL'
        ))

CommunityTrends$Name

CommunityWL <- CommunityTrends %>% left_join(RangeChangeResults)

CommunityWL %<>% 
    arrange(desc(Comparison), ProportionRemaining) %>% 
    select(Name, MeanCompare, trend.est.real, 
           ProportionRemaining, ProbDecreasing, 
           Comparison, 
           starts_with('median'), starts_with('prop'), starts_with('q')) %>%
    mutate(ProportionRemaining = case_when(MeanCompare == 'Compare' ~ NA,
                                           .default = ProportionRemaining)) 

# CommunityWL %>% View

# CommunityWL %>% 
#     write_csv(file = 'Output/WatchList/CommunityWL.csv')


# WatchList scores plot
ContinuousWatchList <- read_csv('Output/WatchList/ContinuousWatchList.csv')
# Read in overall means from Stan (with credible intervals)
OverallMeans <- read_csv('Output/Means.csv')
OverallMeans %<>% filter(variable == 'alpha')

Means <- CommunityWL %>% filter(MeanCompare == 'Mean')
Means %<>% 
    mutate(Name = gsub('Overwinter', '', Name),
        Name = case_when(Name == 'PL' ~ 'Larva/Pupa', .default = Name),
        Name = factor(Name, levels = c('Overall', 'Multivoltine', 'Univoltine', 
            'Generalists', 'Specialists', 'Migratory', 'Residents', 
            'Common', 'Rare', 'Egg', 'Larva', 'Larva/Pupa', 'Pupa', 'Adult')))

PlotObject <- ggplot(Means, #%>% 
    # filter(Comparison %in% c('Overall', 'Prevalence')),
    # filter(Comparison %in% c('Overall', 'Specialty')),
    aes(x = Name, y = median_WatchList, group = Comparison)) +
    geom_pointrange(aes(ymin = q2.5_WatchList, ymax = q97.5_WatchList)) +
    facet_grid(~Comparison, scales = 'free_x', space = 'free') 
yrange <- layer_scales(PlotObject)$y$range$range

OverallWL <- OverallMeans %>% filter(Response == 'WatchList')
OverallWL$Comparison <- NULL
# pdf(file = 'Output/Figures/CompositeAll.pdf', height = 4.7, width = 7.1)
ggplot(Means %>% mutate(Comparison = fct_recode(Comparison, 'Specialization' = 'Specialty')),# %>% 
    # filter(Comparison %in% c('Overall', 'Prevalence')),
    # filter(Comparison %in% c('Overall', 'Specialty')),
    aes(x = Name, y = median_WatchList, group = Comparison)) +
    facet_grid(~Comparison, scales = 'free_x', space = 'free') +
    # Overall mean
    geom_hline(yintercept = OverallWL$median) +
    geom_rect(data = OverallWL,
        aes(xmin = -Inf, xmax = Inf, ymin = q2.5, ymax = q97.5),
        fill = 'grey', alpha = 0.5, 
        inherit.aes = FALSE) +
    geom_point(color = 'black') +
    geom_pointrange(aes(ymin = q2.5_WatchList, ymax = q97.5_WatchList), color = 'black') +
    # Paper
    theme_bw(base_size = 12) +
    # Presentation
    # theme_minimal(base_size = 24) +
    theme(panel.grid = element_blank(),
        axis.text.x = element_text(angle = 90, vjust = 0.25)) +
      labs(y = 'Composite score (95% CI)',
       x = NULL) +
    ylim(yrange[1], yrange[2])
# dev.off()
ggsave(filename = 'Output/Figures/CompositeAll.jpg', 
    height = 120, width = 180, units = 'mm')
ggsave(filename = 'Output/Figures/CompositePrevalence.jpg',
    height = 7.52, width = 6.6, units = 'in')
ggsave(filename = 'Output/Figures/CompositeSpeciality.jpg',
    height = 7.52, width = 6.6, units = 'in')

OverallNoWL <- OverallMeans %>% 
    filter(Response != 'WatchList') %>% 
    rename(Metric = Response) %>% 
    select(-Comparison) %>% 
    mutate(Metric = fct_recode(Metric, 'Abundance' = 'logAbundance'))
MeansMetrics <- Means %>% 
    select(Name, Comparison, starts_with(c('median', 'q')), -ends_with('WatchList')) %>% 
    pivot_longer(-c(Name, Comparison), 
        names_to = c('.value', 'Metric'), names_sep = '_', 
        values_to = 'Value')
ggplot(MeansMetrics %>% 
    mutate(Comparison = 
        fct_recode(Comparison, 'Specialization' = 'Specialty'),
        Metric = fct_recode(Metric, 'Abundance' = 'logAbundance')),# %>% 
    # filter(Comparison %in% c('Overall', 'Prevalence')),
    # filter(Comparison %in% c('Overall', 'Specialty')),
    aes(x = Name, y = median, group = Comparison)) +
    geom_hline(
        data = OverallNoWL,
        aes(yintercept = median),
        inherit.aes = FALSE) +
    geom_rect(data = OverallNoWL,
        aes(xmin = -Inf, xmax = Inf, ymin = q2.5, ymax = q97.5),
        fill = 'grey', alpha = 0.5, 
        inherit.aes = FALSE) +
    geom_point(color = 'black', size = 0.25) +
    geom_pointrange(aes(ymin = q2.5, ymax = q97.5), color = 'black', size = 0.25) +
    facet_grid(Metric~Comparison, scales = 'free', space = 'free_x') +
    # Paper
    theme_bw(base_size = 12) +
    # Presentation
    # theme_minimal(base_size = 24) +
    theme(panel.grid = element_blank(),
        axis.text.x = element_text(angle = 90, vjust = 0.25)) +
      labs(y = 'Value (95% CI)',
       x = NULL) 
ggsave(filename = 'Output/Figures/ComponentsAll.jpg', 
    height = 135, width = 180, units = 'mm')

ContinuousWatchList %>% 
    arrange(Composite) %>% 
    select(Species) %>% dput
ContinuousWatchList$Species %<>% 
    factor(levels = c("COL-SP", "CELLAD", "VANATA", 
"PIERAP", "PYRCOM", "NYMANT", "PHYTHA", "VANCAR", "POLYINT", 
"PAPPOL", "HYLPHY", "JUNCOE", "EPACLA", "EVECOM", "PHOLCAT", 
"ANCNUM", "VANVIR", "PHOESEN", "EUPTCLA", "LIMARC", "PAPGLA", 
"DANPLE", "LIMART", "SPEYCYB", "ATACAM", "CERPEG", "POLIPEC", 
"EUPYVES", "STRMEL", "COETUL", "MEGICYM", "GLALYG", "LIBCAR",
"PAPCRE", "THOPYL", "PONPRO", "POLYCOM", "PAPTRO", "POLITHE",
"ANATLOG", "ASTCEL", "ERYBAP", "CARTPAL", "CALLGRY", "BOLOBEL",
"ERYJUV", "CALLAUG", "ENOANT", "CHLONYC", "POMVER", "SATTIT",
"EURLIS", "NATIOL", "LYCADOR", "BATPHI", "AMBVIA", "NYMMIL",
"ASTCLY", "EURNIC", "PAPCAN", "EURYMAR", "PHYSEL", "SATCA1",
"THYLIN", "POLYPRO", "WALEGE", "SATYAPP", "POAHOB", "POAZAB",
"CALLNIP", "POLYFAU", "SATLIP", "LYCMEL", "LYCAHYL", "PANOCO",
"COLCES", "LYCAPHL", "SPEYATL", "CALLHEN", "LYCIDA", "ERYHOR",
"POLIMYS", "FENTAR", "ANTHMID", "ERYBRI", "COLINT", "HEMISO",
"BOLOSEL", "EUCOLY", "CALYCEC", "PIENAP", "POAVIA", "PHYBAT",
"PARRMAL", "SATYEUR", "SATCA3", "CALLPOL", "LYCADIO", "HERSOS",
"CYLGEM", "EUPYDIO", "PYRCEN", "ACHLYC", "ERYICE", "THOBAT",
"AMBHEG", "SPEYAPH", "LYCAEPI", "POLIORI", "CALLIRU", "ERYPER",
"CHLOGOR", "EROLAE", "HESMET", "EUPHPHA", "PROBYS", "STAPHAY",
"ATRYHIA", "HESLEO", "SATACA", "LYCAHEL", "NASLHE", "SATEDW",
"PIEVIR", "EUPYBIM", "NYMVAU", "SPEYIDA", "EREDI2", "EUPYDUK",
"HESSAS", "CHLOHAR", "EUPYCON", "ERYMAR", "CALBOR", "AMBLIN",
"CALMUT", "HESOTT", "POAMAS", "PAPJOA", "ATRARO", "HESDAC", "NEONMIT",
"OARPOW", "S-LYID", "S-PYCE", "S-LYSA", "S-ATAR"))

# ListedElsewhere <- TRUE
ListedElsewhere <- FALSE
if(ListedElsewhere == FALSE) {
    ContinuousWatchList %<>% 
        mutate(
            Listing = case_when(PotentialRedList == 'Watch list' ~ 'Watchlist',
                PotentialRedList == 'Declining rapidly' ~ 'Declining rapidly',
                PotentialRedList == 'Listed elsewhere' ~ 'Not listed',
                is.na(PotentialRedList) ~ 'Not listed'),
            Listing = Listing %>% factor(levels = c('Watchlist', 'Declining rapidly', 'Not listed')))
    ListingColors <- scale_color_manual(values = met.brewer('Egypt', 4)[c(1,4,2)])
} else {
    ContinuousWatchList %<>% 
        mutate(
            Listing = case_when(PotentialRedList == 'Watch list' ~ 'Watchlist',
                PotentialRedList == 'Declining rapidly' ~ 'Declining rapidly',
                PotentialRedList == 'Listed elsewhere' ~ 'Listed elsewhere',
                is.na(PotentialRedList) ~ 'Not listed'),
            Listing = Listing %>% factor(levels = c('Watchlist', 'Declining rapidly', 'Listed elsewhere', 'Not listed')))
    ListingColors <- scale_color_manual(values = met.brewer('Egypt', 4)[c(1,4,3,2)])

}



spp_pts <- ggplot(ContinuousWatchList %>% 
    filter(!Species %in% c("S-LYID", "S-PYCE", "S-LYSA", "S-ATAR")),
    aes(y = Species, x = Composite, color = Listing)) + 
    geom_point(shape = 15) +
    labs(x = 'Composite score',
        y = 'Species') +
    # ylim(0, 4) +
    # theme_bw(base_size = 24) +
    theme_bw(base_size = 12) +
    theme(
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        panel.grid = element_blank()
    ) +
    ListingColors

waffle_data <- ContinuousWatchList %>% 
    filter(!Species %in% c("S-LYID", "S-PYCE", "S-LYSA", "S-ATAR")) %>% 
    mutate(Listing = fct_rev(Listing)) %>% 
    waffle_iron(aes_d(group = Listing))
waffle_data$label = emoji('butterfly')
waffle_data %<>% rename(Listing = group)

wf <- ggplot(waffle_data,
    aes(y, x, fill = Listing)) +
    geom_waffle() +
    scale_fill_manual(values = met.brewer('Egypt', 4)[c(2,4,1)]) +
    # aes(y, x, color = Listing)) +
    # geom_text(aes(label = label), family = 'OpenMoji', size = 10) +
    # scale_color_manual(values = met.brewer('Egypt', 4)[c(1,2,4)]) +
    coord_equal() +
    theme_waffle() +
    # theme(text = element_text(size = 20)) +
    labs(x = NULL, y = NULL)
wf
# Format legend 
legend <- get_legend(
  spp_pts
)
spp_pts_noLegend <- spp_pts +
    theme(legend.position = 'none')
wf_noLegend <- wf +
    theme(legend.position = 'none')

spp_pts_wLegend <- ggdraw(spp_pts_noLegend) +
    draw_plot(legend,
        x = 0.68,
        y = 0.16, 
        width = 0.18, 
        height = 0.18)

pdf('Output/Figures/PointsWaffleButterfly.pdf', width = 6.3, height = 4.7)
ggarrange(
    # spp_pts_noLegend, wf_noLegend,
    spp_pts_wLegend, wf_noLegend,
    ncol = 2, nrow = 1,
    widths  = c(2,1),
    labels = 'auto')
    # spp_pts, wf, 
    # widths  = c(2,1),
    # common.legend = TRUE)
dev.off()

ggsave('Output/Figures/PointsWaffleButterfly.jpg',
    width = 160, height = 120, units = 'mm')


ggsave('Output/Figures/CompositeSpeciesScorePaper.jpg',
    width = 180, height = 45, units = 'mm')

ggsave('Output/Figures/CompositeSpeciesScore.jpg',
    height = 7.52, width = 13.33, units = 'in')
