# Analyze range contraction data
# And range size, proportion responsibility MW

# Load packages
library(tidyverse)
library(magrittr)
library(rstan)
library(posterior)

# Load data
Trends <- read_csv('Data/Derived/TrendsPlus.csv')
ContinuousWatchList <- read_csv('Output/WatchList/ContinuousWatchList.csv')

lm(RangeChange_MW ~ MigrationVerdict, data = Trends) %>% summary

StanTrends <- Trends %>% 
    filter(!is.na(RangeChange_MW))

Abundances <- StanTrends$AUC_Abundance %>% quantile()

StanTrends %<>% 
    mutate(Migrant = case_when(
        MigrationVerdict %in% c('Migrant', 'Partial migrant') ~ 1, 
        .default = 0),  # Resident 0; Migrant 1
        Voltine = case_when(Voltinism == 'U' ~ 0, 
        .default = 1),  # Univoltine 0; Multivoltine 1
        Specialist = case_when(HostPlant == 1 ~ 0, 
        .default = 1),  # Generalist 1; Specialist 0
        OverwinterE = case_when(Overwinter == 'E' ~ 1, .default = 0),
        OverwinterL = case_when(Overwinter == 'L' ~ 1, .default = 0),
        OverwinterP = case_when(Overwinter == 'P' ~ 1, .default = 0),
        OverwinterPL = case_when(Overwinter == 'PL' ~ 1, .default = 0),
        # Adult 0
        RangeAreakm2 = RangeArea * 1e-6,
        Prevalence = case_when(AUC_Abundance < Abundances[2] ~ 0,  # Rare
                               AUC_Abundance > Abundances[4] ~ 1,  # Common
                               .default = NA)
        )

StanTrends$Prevalence %>% table
# Should be 34 in each

StanTrends %<>% 
    left_join(ContinuousWatchList[,c('Species', 'ScientificName', 'Composite')])

# Range Change
stan_dataRC <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$RangeChange_MW
)
# Range Area
stan_dataRA <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$RangeAreakm2 / 1e6
)
# Range Proportion in the Midwest
# Proportion Midwest Responsibility 
stan_dataRP <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$RangeProp
)
# AUC Abundance - rough metric of abundance from chapter 1
stan_dataAA <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$AUC_Abundance
)
# Composite watchlist score (continous)
stan_dataWL <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$Composite
)

fitRC <- stan(
    file = 'Code/Stan/Mean.stan',  # Stan program
    data = stan_dataRC,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitRA <- stan(
    file = 'Code/Stan/Mean.stan',  # Stan program
    data = stan_dataRA,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitRP <- stan(
    file = 'Code/Stan/Mean.stan',  # Stan program
    data = stan_dataRP,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitAA <- stan(
    file = 'Code/Stan/AUCMean.stan',  # Stan program
    data = stan_dataAA,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitWL <- stan(
    file = 'Code/Stan/Mean.stan',  # Stan program
    data = stan_dataWL,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)

fitRC
# 0.86. 
# Rhats look good
fitRA
# 5.4
# Rhats look good
fitRP
# 0.2; Rhats look good
fitAA
# 1.67; Rhats look good
lm(log(AUC_Abundance) ~ 1, data = StanTrends)
# Pretty close
fitWL
# 1.72; Rhats look good

posteriorRC <- as_draws_df(fitRC)
summary_RC <- posterior::summarize_draws(
    posteriorRC,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
)  %>% 
    filter(variable %in% c('alpha', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'Range Change')
posteriorRA <- as_draws_df(fitRA)
summary_RA <- posterior::summarize_draws(
    posteriorRA,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
)  %>% 
    filter(variable %in% c('alpha', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'Range Area')
posteriorRP <- as_draws_df(fitRP)
summary_RP <- posterior::summarize_draws(
    posteriorRP,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
)  %>% 
    filter(variable %in% c('alpha', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'Range Prop')
posteriorAA <- as_draws_df(fitAA)
summary_AA <- posterior::summarize_draws(
    posteriorAA,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
)  %>% 
    filter(variable %in% c('alpha', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'logAbundance')
posteriorWL <- as_draws_df(fitWL)
summary_WL <- posterior::summarize_draws(
    posteriorWL,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
)  %>% 
    filter(variable %in% c('alpha', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'WatchList')
# Put them all together
summary_M <- summary_RC %>%
    bind_rows(summary_RA, summary_RP,
              summary_AA, summary_WL) %>% 
    mutate(Comparison = 'Mean', 
           Level = case_when(variable == 'alpha' ~ 'Mean', 
                             variable == 'sigma' ~ 'sigma', 
                             variable == 'mu_1' ~ 'Mean'))
# write.csv(
#     summary_M,
#     file = 'Output/Means.csv',
#     row.names = FALSE)



# Range Change
stan_dataMigrantRC <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$RangeChange_MW,
    x = StanTrends$Migrant
)
# Range Area
stan_dataMigrantRA <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$RangeAreakm2 / 1e6,
    x = StanTrends$Migrant
)
# Range Proportion in the Midwest
# Proportion Midwest Responsibility 
stan_dataMigrantRP <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$RangeProp,
    x = StanTrends$Migrant
)
# AUC Abundance - rough metric of abundance from chapter 1
stan_dataMigrantAA <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$AUC_Abundance,
    x = StanTrends$Migrant
)
# Composite watchlist score (continous)
stan_dataMigrantWL <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$Composite,
    x = StanTrends$Migrant
)

stan_model('Code/Stan/RangeChange.stan')

fitMigrantRC <- stan(
    file = 'Code/Stan/RangeChange.stan',  # Stan program
    data = stan_dataMigrantRC,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitMigrantRA <- stan(
    file = 'Code/Stan/RangeChange.stan',  # Stan program
    data = stan_dataMigrantRA,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitMigrantRP <- stan(
    file = 'Code/Stan/RangeChange.stan',  # Stan program
    data = stan_dataMigrantRP,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitMigrantAA <- stan(
    file = 'Code/Stan/AUCAbund.stan',  # Stan program
    data = stan_dataMigrantAA,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitMigrantWL <- stan(
    file = 'Code/Stan/RangeChange.stan',  # Stan program
    data = stan_dataMigrantWL,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitMigrantRC
# 0-Residents showed less range contraction (0.96); still significant
# 1-Migrants showed more range contraction (0.85)
# Levels are different (0.11)
# Rhats look good
fitMigrantRA
# 0-Residents had smaller range (4.91 million km2)
# 1-Migrants had larger range (8.14 million km2)
# Levels are different (3.24 million km2)
# Rhats look good
fitMigrantRP
# 0-Residents had higher MW reponsibility (0.21)
# 1-Migrants had lower MW responsibility (0.12)
# Levels are different (-0.09)
# Rhats look good
fitMigrantAA
# 0-Residents had smaller abundance (1.34 = log(abundance))
# 1-Migrants had higher abundance (3.42 = log(abundance))
# Levels are different (2.07 in log(abundance))
# Rhats look good
lm(log(AUC_Abundance) ~ Migrant, data = StanTrends)
lm(log(AUC_Abundance) ~ Migrant - 1, data = StanTrends)
# Pretty close
fitMigrantWL
# 0-Residents had higher composite score (1.80)
# 1-Migrants had lower composite score (1.29)
# Levels are different (-0.51)
# Rhats look good

posteriorMigrantRC <- as_draws_df(fitMigrantRC)
summary_MigrantRC <- posterior::summarize_draws(
    posteriorMigrantRC,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
)  %>% 
    filter(variable %in% c('alpha', 'beta', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'Range Change')
posteriorMigrantRA <- as_draws_df(fitMigrantRA)
summary_MigrantRA <- posterior::summarize_draws(
    posteriorMigrantRA,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
)  %>% 
    filter(variable %in% c('alpha', 'beta', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'Range Area')
posteriorMigrantRP <- as_draws_df(fitMigrantRP)
summary_MigrantRP <- posterior::summarize_draws(
    posteriorMigrantRP,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
)  %>% 
    filter(variable %in% c('alpha', 'beta', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'Range Prop')
posteriorMigrantAA <- as_draws_df(fitMigrantAA)
summary_MigrantAA <- posterior::summarize_draws(
    posteriorMigrantAA,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
)  %>% 
    filter(variable %in% c('alpha', 'beta', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'logAbundance')
posteriorMigrantWL <- as_draws_df(fitMigrantWL)
summary_MigrantWL <- posterior::summarize_draws(
    posteriorMigrantWL,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
)  %>% 
    filter(variable %in% c('alpha', 'beta', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'WatchList')
# Put them all together
summary_Migrant <- summary_MigrantRC %>%
    bind_rows(summary_MigrantRA, summary_MigrantRP,
              summary_MigrantAA, summary_MigrantWL) %>% 
    mutate(Comparison = 'Residency', 
           Level = case_when(variable == 'alpha' ~ 'Resident', 
                             variable == 'beta' ~ 'Comparison',
                             variable == 'sigma' ~ 'sigma', 
                             variable == 'mu_1' ~ 'Migrant'))

# Posterior predictive check - not particularly helpful with just a categorical values
y_rep_mean <- apply(rstan::extract(fitMigrantRC)$y_rep, 2, mean)
plot(y_rep_mean ~ StanTrends$RangeChange_MW, col = StanTrends$Migrant %>% as.factor)
y_rep_mean <- apply(rstan::extract(fitMigrantRA)$y_rep, 2, mean)
plot(y_rep_mean ~ StanTrends$RangeAreakm2, col = StanTrends$Migrant %>% as.factor)
y_rep_mean <- apply(rstan::extract(fitMigrantRP)$y_rep, 2, mean)
plot(y_rep_mean ~ StanTrends$RangeProp, col = StanTrends$Migrant %>% as.factor)
y_rep_mean <- apply(rstan::extract(fitMigrantAA)$y_rep, 2, mean)
plot(y_rep_mean ~ StanTrends$AUC_Abundance, col = StanTrends$Migrant %>% as.factor)


r2_bayes <- var(y_rep_mean) / (var(y_rep_mean) + mean(apply(y_rep, 2, var)))
r2_bayes  # Not explaining a lot of variance
# Traceplots
traceplot(fitMigrantRC, pars = c('alpha', 'beta', 'sigma'))
traceplot(fitMigrantRA, pars = c('alpha', 'beta', 'sigma'))
traceplot(fitMigrantRP, pars = c('alpha', 'beta', 'sigma'))
traceplot(fitMigrantAA, pars = c('alpha', 'beta', 'sigma'))
traceplot(fitMigrantWL, pars = c('alpha', 'beta', 'sigma'))

# Voltinism
stan_dataVoltineRC <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$RangeChange_MW,
    x = StanTrends$Voltine
)
stan_dataVoltineRA <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$RangeAreakm2 / 1e6,
    x = StanTrends$Voltine
)
stan_dataVoltineRP <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$RangeProp,
    x = StanTrends$Voltine
)
stan_dataVoltineAA <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$AUC_Abundance,
    x = StanTrends$Voltine
)
stan_dataVoltineWL <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$Composite,
    x = StanTrends$Voltine
)

fitVoltineRC <- stan(
    file = 'Code/Stan/RangeChange.stan',  # Stan program
    data = stan_dataVoltineRC,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitVoltineRA <- stan(
    file = 'Code/Stan/RangeChange.stan',  # Stan program
    data = stan_dataVoltineRA,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitVoltineRP <- stan(
    file = 'Code/Stan/RangeChange.stan',  # Stan program
    data = stan_dataVoltineRP,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitVoltineAA <- stan(
    file = 'Code/Stan/AUCAbund.stan',  # Stan program
    data = stan_dataVoltineAA,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitVoltineWL <- stan(
    file = 'Code/Stan/RangeChange.stan',  # Stan program
    data = stan_dataVoltineWL,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)

fitVoltineRC
# 0-Univoltine showed more range contraction; 0.75 (significant)
# 1-Multivoltine showed less range contraction; 0.90 (significant)
# Levels are different (0.16)
fitVoltineRA
# 0-Univoltine showed smaller range; 3.43 million km2 
# 1-Multivoltine showed larger range; 6.06 million km2
# Levels are different (2.63 million km2)
fitVoltineRP
# 0-Univoltine showed more MW Reponsibility; 0.27 (significant)
# 1-Multivoltine showed less MW Responsibility; 0.17 (significant)
# Levels are different (-0.10)
fitVoltineAA
# 0-Univoltine had smaller abundance (-0.11 = log(abundance))
# 1-Multivoltine had higher abundance (2.25 = log(abundance))
# Levels are different (2.37 in log(abundance))
# Rhats look good
fitVoltineWL
# 0-Univoltine showed higher composite score; 2.13 
# 1-Multivoltine showed lower composite score; 1.59
# Levels are different (-0.54)

traceplot(fitVoltineRC, pars = c('alpha', 'beta', 'sigma'))
traceplot(fitVoltineRA, pars = c('alpha', 'beta', 'sigma'))
traceplot(fitVoltineRP, pars = c('alpha', 'beta', 'sigma'))
traceplot(fitVoltineAA, pars = c('alpha', 'beta', 'sigma'))
traceplot(fitVoltineWL, pars = c('alpha', 'beta', 'sigma'))

posteriorVoltineRC <- as_draws_df(fitVoltineRC)
summary_VoltineRC <- posterior::summarize_draws(
    posteriorVoltineRC,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
) %>% 
    filter(variable %in% c('alpha', 'beta', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'Range Change')
posteriorVoltineRA <- as_draws_df(fitVoltineRA)
summary_VoltineRA <- posterior::summarize_draws(
    posteriorVoltineRA,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
) %>% 
    filter(variable %in% c('alpha', 'beta', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'Range Area')
posteriorVoltineRP <- as_draws_df(fitVoltineRP)
summary_VoltineRP <- posterior::summarize_draws(
    posteriorVoltineRP,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
) %>% 
    filter(variable %in% c('alpha', 'beta', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'Range Prop')
posteriorVoltineAA <- as_draws_df(fitVoltineAA)
summary_VoltineAA <- posterior::summarize_draws(
    posteriorVoltineAA,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
) %>% 
    filter(variable %in% c('alpha', 'beta', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'logAbundance')
posteriorVoltineWL <- as_draws_df(fitVoltineWL)
summary_VoltineWL <- posterior::summarize_draws(
    posteriorVoltineWL,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
) %>% 
    filter(variable %in% c('alpha', 'beta', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'WatchList')
summary_Voltine <- summary_VoltineRC %>%
    bind_rows(summary_VoltineRA, summary_VoltineRP, 
              summary_VoltineAA, summary_VoltineWL) %>% 
    mutate(Comparison = 'Voltinism', 
           Level = case_when(variable == 'alpha' ~ 'Univoltine', 
                             variable == 'beta' ~ 'Comparison',
                             variable == 'sigma' ~ 'sigma', 
                             variable == 'mu_1' ~ 'Multivoltine'))


stan_dataSpecialistRC <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$RangeChange_MW,
    x = StanTrends$Specialist
)
stan_dataSpecialistRA <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$RangeAreakm2 / 1e6,
    x = StanTrends$Specialist
)
stan_dataSpecialistRP <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$RangeProp,
    x = StanTrends$Specialist
)
stan_dataSpecialistAA <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$AUC_Abundance,
    x = StanTrends$Specialist
)
stan_dataSpecialistWL <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$Composite,
    x = StanTrends$Specialist
)

fitSpecialistRC <- stan(
    file = 'Code/Stan/RangeChange.stan',  # Stan program
    data = stan_dataSpecialistRC,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitSpecialistRA <- stan(
    file = 'Code/Stan/RangeChange.stan',  # Stan program
    data = stan_dataSpecialistRA,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitSpecialistRP <- stan(
    file = 'Code/Stan/RangeChange.stan',  # Stan program
    data = stan_dataSpecialistRP,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitSpecialistAA <- stan(
    file = 'Code/Stan/AUCAbund.stan',  # Stan program
    data = stan_dataSpecialistAA,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitSpecialistWL <- stan(
    file = 'Code/Stan/RangeChange.stan',  # Stan program
    data = stan_dataSpecialistWL,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)

fitSpecialistRC
# 0-Specialist showed more range contraction (0.83)
# 1-Generalist showed less range contraction (0.91)
# Levels are different (0.08)
lm(RangeChange_MW ~ HostPlant, data = Trends) %>% summary

fitSpecialistRA
# 0-Specialist had smaller range (4.3 million km2)
# 1-Generalist had larger range (6.8 million km2)
# Levels are different (2.5 million km2)
lm((RangeAreakm2 / 1e6) ~ HostPlant, data = StanTrends) %>% summary

fitSpecialistRP
# 0-Specialist showed higher MW responsibility (0.21)
# 1-Generalist showed lower MW responsibility (0.18)
# Levels are not different (0.03)
lm(RangeProp ~ HostPlant, data = Trends) %>% summary

fitSpecialistAA
# 0-Specialist had smaller abundance (0.78 = log(abundance))
# 1-Generalist had higher abundance (2.80 = log(abundance))
# Levels are different (2.02 in log(abundance))
# Rhats look good

fitSpecialistWL
# 0-Specialist showed higher composite score (1.84)
# 1-Generalist showed lower composite score (1.56)
# Levels ARE different (-0.28)

# Rhats look good
# Traceplots look good
traceplot(fitSpecialistRC, pars = c('alpha', 'beta', 'sigma'))
traceplot(fitSpecialistRA, pars = c('alpha', 'beta', 'sigma'))
traceplot(fitSpecialistRP, pars = c('alpha', 'beta', 'sigma'))
traceplot(fitSpecialistAA, pars = c('alpha', 'beta', 'sigma'))
traceplot(fitSpecialistWL, pars = c('alpha', 'beta', 'sigma'))

posteriorSpecialistRC <- as_draws_df(fitSpecialistRC)
summary_SpecialistRC <- posterior::summarize_draws(
    posteriorSpecialistRC,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
) %>% 
    filter(variable %in% c('alpha', 'beta', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'Range Change')
posteriorSpecialistRA <- as_draws_df(fitSpecialistRA)
summary_SpecialistRA <- posterior::summarize_draws(
    posteriorSpecialistRA,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
) %>% 
    filter(variable %in% c('alpha', 'beta', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'Range Area')
posteriorSpecialistRP <- as_draws_df(fitSpecialistRP)
summary_SpecialistRP <- posterior::summarize_draws(
    posteriorSpecialistRP,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
) %>% 
    filter(variable %in% c('alpha', 'beta', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'Range Prop')
posteriorSpecialistAA <- as_draws_df(fitSpecialistAA)
summary_SpecialistAA <- posterior::summarize_draws(
    posteriorSpecialistAA,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
) %>% 
    filter(variable %in% c('alpha', 'beta', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'logAbundance')
posteriorSpecialistWL <- as_draws_df(fitSpecialistWL)
summary_SpecialistWL <- posterior::summarize_draws(
    posteriorSpecialistWL,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
) %>% 
    filter(variable %in% c('alpha', 'beta', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'WatchList')
    
summary_Specialist <- summary_SpecialistRC %>%
    bind_rows(summary_SpecialistRA, summary_SpecialistRP, 
              summary_SpecialistAA, summary_SpecialistWL) %>% 
    mutate(Comparison = 'Specialty', 
           Level = case_when(variable == 'alpha' ~ 'Specialist', 
                             variable == 'beta' ~ 'Comparison',
                             variable == 'sigma' ~ 'sigma', 
                             variable == 'mu_1' ~ 'Generalist'))

PrevTrends <- StanTrends %>% 
    filter(!is.na(Prevalence))
stan_dataPrevalenceRC <- list(
    N_spp = PrevTrends$ScientificName %>% n_distinct,
    y = PrevTrends$RangeChange_MW,
    x = PrevTrends$Prevalence
)
stan_dataPrevalenceRA <- list(
    N_spp = PrevTrends$ScientificName %>% n_distinct,
    y = PrevTrends$RangeAreakm2 / 1e6,
    x = PrevTrends$Prevalence
)
stan_dataPrevalenceRP <- list(
    N_spp = PrevTrends$ScientificName %>% n_distinct,
    y = PrevTrends$RangeProp,
    x = PrevTrends$Prevalence
)
stan_dataPrevalenceAA <- list(
    N_spp = PrevTrends$ScientificName %>% n_distinct,
    y = PrevTrends$AUC_Abundance,
    x = PrevTrends$Prevalence
)
stan_dataPrevalenceWL <- list(
    N_spp = PrevTrends$ScientificName %>% n_distinct,
    y = PrevTrends$Composite,
    x = PrevTrends$Prevalence
)

fitPrevalenceRC <- stan(
    file = 'Code/Stan/RangeChange.stan',  # Stan program
    data = stan_dataPrevalenceRC,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitPrevalenceRA <- stan(
    file = 'Code/Stan/RangeChange.stan',  # Stan program
    data = stan_dataPrevalenceRA,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitPrevalenceRP <- stan(
    file = 'Code/Stan/RangeChange.stan',  # Stan program
    data = stan_dataPrevalenceRP,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitPrevalenceAA <- stan(
    file = 'Code/Stan/AUCAbund.stan',  # Stan program
    data = stan_dataPrevalenceAA,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitPrevalenceWL <- stan(
    file = 'Code/Stan/RangeChange.stan',  # Stan program
    data = stan_dataPrevalenceWL,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)

fitPrevalenceRC
# 0-Rare showed more range contraction (0.74)
# 1-Common showed less range contraction (0.98)
# Levels are different (0.24)
lm(RangeChange_MW ~ Prevalence, data = PrevTrends) %>% summary

fitPrevalenceRA
# 0-Rare had smaller range (3.24 million km2)
# 1-Common had larger range (8.01 million km2)
# Levels are different (4.77 million km2)
lm((RangeAreakm2 / 1e6) ~ Prevalence, data = PrevTrends) %>% summary

fitPrevalenceRP
# 0-Rare showed higher MW responsibility (0.22)
# 1-Common showed lower MW responsibility (0.17)
# Levels are not different (-0.05)
lm(RangeProp ~ Prevalence, data = PrevTrends) %>% summary

fitPrevalenceAA
# 0-Rare had smaller abundance (-3.23 = log(abundance))
# 1-Common had higher abundance (6.51 = log(abundance))
# Levels are different (9.74 in log(abundance))
# Rhats look good
# This one is tautalogical - rare and common are defined by their AUC_Abundance
# Technically quartiles wouldn't have to be different, but would be highly unlikely

fitPrevalenceWL
# 0-Rare showed higher composite score (2.17)
# 1-Common showed lower composite score (1.23)
# Levels are  different (-0.94)

# Rhats look good
# Traceplots look good
traceplot(fitPrevalenceRC, pars = c('alpha', 'beta', 'sigma'))
traceplot(fitPrevalenceRA, pars = c('alpha', 'beta', 'sigma'))
traceplot(fitPrevalenceRP, pars = c('alpha', 'beta', 'sigma'))
traceplot(fitPrevalenceAA, pars = c('alpha', 'beta', 'sigma'))
traceplot(fitPrevalenceWL, pars = c('alpha', 'beta', 'sigma'))

posteriorPrevalenceRC <- as_draws_df(fitPrevalenceRC)
summary_PrevalenceRC <- posterior::summarize_draws(
    posteriorPrevalenceRC,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
) %>% 
    filter(variable %in% c('alpha', 'beta', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'Range Change')
posteriorPrevalenceRA <- as_draws_df(fitPrevalenceRA)
summary_PrevalenceRA <- posterior::summarize_draws(
    posteriorPrevalenceRA,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
) %>% 
    filter(variable %in% c('alpha', 'beta', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'Range Area')
posteriorPrevalenceRP <- as_draws_df(fitPrevalenceRP)
summary_PrevalenceRP <- posterior::summarize_draws(
    posteriorPrevalenceRP,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
) %>% 
    filter(variable %in% c('alpha', 'beta', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'Range Prop')
posteriorPrevalenceAA <- as_draws_df(fitPrevalenceAA)
summary_PrevalenceAA <- posterior::summarize_draws(
    posteriorPrevalenceAA,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
) %>% 
    filter(variable %in% c('alpha', 'beta', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'logAbundance')
posteriorPrevalenceWL <- as_draws_df(fitPrevalenceWL)
summary_PrevalenceWL <- posterior::summarize_draws(
    posteriorPrevalenceWL,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
) %>% 
    filter(variable %in% c('alpha', 'beta', 'sigma', 'mu_1')) %>% 
    mutate(Response = 'WatchList')
    
summary_Prevalence <- summary_PrevalenceRC %>%
    bind_rows(summary_PrevalenceRA, summary_PrevalenceRP, 
              summary_PrevalenceAA, summary_PrevalenceWL) %>% 
    mutate(Comparison = 'Prevalence', 
           Level = case_when(variable == 'alpha' ~ 'Rare', 
                             variable == 'beta' ~ 'Comparison',
                             variable == 'sigma' ~ 'sigma', 
                             variable == 'mu_1' ~ 'Common'))



X_Overwinter <- as.matrix(StanTrends[, c('OverwinterE', 'OverwinterL', 'OverwinterP', 'OverwinterPL')])

stan_dataOverwinterRC <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$RangeChange_MW,
    X_Overwinter = X_Overwinter,
    N_cov = ncol(X_Overwinter)
)
stan_dataOverwinterRA <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$RangeAreakm2 / 1e6,
    X_Overwinter = X_Overwinter,
    N_cov = ncol(X_Overwinter)
)
stan_dataOverwinterRP <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$RangeProp,
    X_Overwinter = X_Overwinter,
    N_cov = ncol(X_Overwinter)
)
stan_dataOverwinterAA <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$AUC_Abundance,
    X_Overwinter = X_Overwinter,
    N_cov = ncol(X_Overwinter)
)
stan_dataOverwinterWL <- list(
    N_spp = StanTrends$ScientificName %>% n_distinct,
    y = StanTrends$Composite,
    X_Overwinter = X_Overwinter,
    N_cov = ncol(X_Overwinter)
)

StanModelOverwinter <- stan_model('Code/Stan/RangeChangeOverwinter.stan')

fitOverwinterRC <- stan(
    file = 'Code/Stan/RangeChangeOverwinter.stan',  # Stan program
    # model_code = StanModelOverwinter,
    data = stan_dataOverwinterRC,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitOverwinterRA <- stan(
    file = 'Code/Stan/RangeChangeOverwinter.stan',  # Stan program
    # model_code = StanModelOverwinter,
    data = stan_dataOverwinterRA,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitOverwinterRP <- stan(
    file = 'Code/Stan/RangeChangeOverwinter.stan',  # Stan program
    # model_code = StanModelOverwinter,
    data = stan_dataOverwinterRP,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitOverwinterAA <- stan(
    file = 'Code/Stan/AUCAbundOverwinter.stan',  # Stan program
    # model_code = StanModelOverwinter,
    data = stan_dataOverwinterAA,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)
fitOverwinterWL <- stan(
    file = 'Code/Stan/RangeChangeOverwinter.stan',  # Stan program
    # model_code = StanModelOverwinter,
    data = stan_dataOverwinterWL,
    chains = 4,
    warmup = 1000,
    iter = 2000,
    cores = 1
)

fitOverwinterRC
# All ranges contracted
# Egg: 0.82
# Adult: 0.91
# Larva: 0.84
# Pupa: 0.91
# Pupa/Larva: 0.89
# Only difference is Larva - Pupa at 95% CI
fitOverwinterRA
# Range area
# Egg: 4.40 million km2
# Adult: 8.02
# Larva: 4.43
# Pupa: 5.53
# Pupa/Larva: 7.53
# Adult larger than all but pupa/larvae
# egg smaller than PL
# Larva smaller than PL
# P same as PL
lm((RangeAreakm2 / 1e6) ~ Overwinter, data = StanTrends)
fitOverwinterRP
# Responsibility MW
# Egg: 0.23
# Adult: 0.11
# Larva: 0.23
# Pupa: 0.16
# Pupa/Larva: 0.19
# Egg more than adult or pupa
# Adult less than larvae
# Larva more than pupa
# P same as PL
# Traceplot and rhats look good
fitOverwinterAA
# log abundance
# Egg: 0.32
# Adult: 2.96
# Larva: 1.25
# Pupa: 1.40
# Pupa/Larva: 4.16
# Adult more than egg, pupa, larva
# Egg less than larvaePL
# Larva less than PL
# P less than PL
lm(log(AUC_Abundance) ~ Overwinter - 1, data = StanTrends)
# 
fitOverwinterWL
# Composite score
# Adult: 1.40
# Egg: 1.90
# Larva: 1.89
# Pupa: 1.57
# Pupa/Larva: 1.41
# Adult less than egg, larva
# Egg higher than pupa, PL
# Larva higher than pupa, PL
# P same as PL

# Traceplot and rhats look good
traceplot(fitOverwinterRC, pars = c('alpha', 'beta_Stage', 'sigma'))
traceplot(fitOverwinterRA, pars = c('alpha', 'beta_Stage', 'sigma'))
traceplot(fitOverwinterRP, pars = c('alpha', 'beta_Stage', 'sigma'))
traceplot(fitOverwinterAA, pars = c('alpha', 'beta_Stage', 'sigma'))
traceplot(fitOverwinterWL, pars = c('alpha', 'beta_Stage', 'sigma'))

# Grab terms
posteriorOverwinterRC <- as_draws_df(fitOverwinterRC)
summary_OverwinterRC <- posterior::summarize_draws(
    posteriorOverwinterRC,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
) %>% 
    filter(variable %in% c("alpha", "beta_Stage[1]", "beta_Stage[2]", "beta_Stage[3]", "beta_Stage[4]", "sigma", "E", "L", "P", "PL",  "L_E", "P_E", "PL_E", "P_L", "PL_L", "P_PL")) %>% 
    mutate(Response = 'Range Change')
posteriorOverwinterRA <- as_draws_df(fitOverwinterRA)
summary_OverwinterRA <- posterior::summarize_draws(
    posteriorOverwinterRA,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
) %>% 
    filter(variable %in% c("alpha", "beta_Stage[1]", "beta_Stage[2]", "beta_Stage[3]", "beta_Stage[4]", "sigma", "E", "L", "P", "PL",  "L_E", "P_E", "PL_E", "P_L", "PL_L", "P_PL")) %>% 
    mutate(Response = 'Range Area')
posteriorOverwinterRP <- as_draws_df(fitOverwinterRP)
summary_OverwinterRP <- posterior::summarize_draws(
    posteriorOverwinterRP,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
) %>% 
    filter(variable %in% c("alpha", "beta_Stage[1]", "beta_Stage[2]", "beta_Stage[3]", "beta_Stage[4]", "sigma", "E", "L", "P", "PL", "L_E", "P_E", "PL_E", "P_L", "PL_L", "P_PL")) %>% 
    mutate(Response = 'Range Prop')
posteriorOverwinterAA <- as_draws_df(fitOverwinterAA)
summary_OverwinterAA <- posterior::summarize_draws(
    posteriorOverwinterAA,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
) %>% 
    filter(variable %in% c("alpha", "beta_Stage[1]", "beta_Stage[2]", "beta_Stage[3]", "beta_Stage[4]", "sigma", "E", "L", "P", "PL", "L_E", "P_E", "PL_E", "P_L", "PL_L", "P_PL")) %>% 
    mutate(Response = 'logAbundance')
posteriorOverwinterWL <- as_draws_df(fitOverwinterWL)
summary_OverwinterWL <- posterior::summarize_draws(
    posteriorOverwinterWL,
    median,
    mean, 
    q.025 = ~quantile2(.x, probs = 0.025),
    q.975 = ~quantile2(.x, probs = 0.975),
    prop_less_0 = ~mean(.x < 0),
    prop_great_0 = ~mean(.x > 0)
) %>% 
    filter(variable %in% c("alpha", "beta_Stage[1]", "beta_Stage[2]", "beta_Stage[3]", "beta_Stage[4]", "sigma", "E", "L", "P", "PL", "L_E", "P_E", "PL_E", "P_L", "PL_L", "P_PL")) %>% 
    mutate(Response = 'WatchList')
summary_Overwinter <- summary_OverwinterRC %>%
    bind_rows(summary_OverwinterRA, summary_OverwinterRP, 
              summary_OverwinterAA, summary_OverwinterWL) %>% 
    mutate(Comparison = 'Overwinter', 
           Level = case_when(variable == 'alpha' ~ 'A', 
                             variable %in% c("beta_Stage[1]", "beta_Stage[2]", "beta_Stage[3]", "beta_Stage[4]", "L_E", "P_E", "PL_E", "P_L", "PL_L", "P_PL") ~ 'Comparison',
                             variable == 'sigma' ~ 'sigma', 
                             variable == 'E' ~ 'E',
                             variable == 'L' ~ 'L',
                             variable == 'P' ~ 'P',
                             variable == 'PL' ~ 'PL',
                             ),
           variable = case_when(variable == 'beta_Stage[1]' ~ 'E_A',
                                variable == 'beta_Stage[2]' ~ 'L_A',
                                variable == 'beta_Stage[3]' ~ 'P_A',
                                variable == 'beta_Stage[4]' ~ 'PL_A',
                                .default = variable))

LMOverwinter <- lm(RangeChange_MW ~ Overwinter - 1, data = StanTrends)
plot(LMOverwinter)
LMOverwinter <- lm(RangeChange_MW ~ Overwinter, data = StanTrends)

# Trying out modeling diagnostics
# Residual prep
posterior <- extract(fitOverwinter)
alpha_hat <- mean(posterior$alpha)
beta_hat <- apply(posterior$beta_Stage, 2, mean)
# Fitted
mu_hat <- as.vector(alpha_hat + X_Overwinter %*% beta_hat)
# Residuals
residuals <- StanTrends$RangeChange_MW - mu_hat
plot(residuals ~ StanTrends$RangeChange_MW, col = StanTrends$Overwinter %>% as.factor)
boxplot(residuals ~ StanTrends$Overwinter)
# Medians are all a little high. Categorical residuals are tricky and not that useful
hist(residuals, breaks = 20)
qqnorm(residuals)
qqline(residuals, col = 'blue')

# Posterior predictive check
y_rep <- rstan::extract(fitOverwinter)$y_rep
y_rep_mean <- apply(y_rep, 2, mean)
plot(y_rep_mean ~ StanTrends$RangeChange_MW, col = StanTrends$Overwinter %>% as.factor)
r2_bayes <- var(y_rep_mean) / (var(y_rep_mean) + mean(apply(y_rep, 2, var)))
r2_bayes  # Not explaining much variation


RangeChangeResults <- summary_Migrant %>% 
    bind_rows(summary_Voltine) %>% 
    bind_rows(summary_Specialist) %>% 
    bind_rows(summary_Overwinter) %>% 
    bind_rows(summary_Prevalence)
RangeChangeResults$Response %>% table
RangeChangeResults$Comparison %>% table

# write.csv(
#     RangeChangeResults,
#     file = 'Output/RangeChangeResults.csv',
#     row.names = FALSE)