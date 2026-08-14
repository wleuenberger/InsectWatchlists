data {
    int<lower=0> N_spp;         // number of species
    vector[N_spp] y;            // Response  
}

transformed data {
   vector[N_spp] log_y;
   for(nn in 1:N_spp) 
        log_y[nn] = log(y[nn]);
}

parameters {
    real alpha;
    real<lower=0> sigma;
}

model {
    log_y ~ normal(alpha, sigma);
    alpha ~ normal(0, 10);
    sigma ~ normal(0, 5);
}

generated quantities {
    real mu_1;
    mu_1 = alpha;

    // Posterior predictive check
    vector[N_spp] y_rep;
    for ( nn in 1:N_spp )
        y_rep[nn] = lognormal_rng(alpha, sigma);
} 
