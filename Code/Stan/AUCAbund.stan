data {
    int<lower=0> N_spp;         // number of species
    vector[N_spp] x;  // RangeChange x variable
    vector[N_spp] y;            // Response  
}

transformed data {
   vector[N_spp] log_y;
   for(nn in 1:N_spp) 
        log_y[nn] = log(y[nn]);
}

parameters {
    real alpha;
    real beta; 
    real<lower=0> sigma;
}

model {
    log_y ~ normal(alpha + beta * x, sigma);
    alpha ~ normal(0, 5);
    beta ~ normal(0, 3); 
    sigma ~ normal(0, 1);
}

generated quantities {
    real mu_1;
    mu_1 = alpha + beta;

    // Posterior predictive check
    vector[N_spp] y_rep;
    for ( nn in 1:N_spp )
        y_rep[nn] = lognormal_rng(alpha + beta * x[nn], sigma);
} 
