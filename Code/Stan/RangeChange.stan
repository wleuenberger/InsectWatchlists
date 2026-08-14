data {
    int<lower=0> N_spp;         // number of species
    vector[N_spp] x;  // RangeChange x variable
    vector[N_spp] y;            // Response  
}

parameters {
    real alpha;
    real beta; 
    real<lower=0> sigma;
}

model {
    y ~ normal(alpha + beta * x, sigma);
    alpha ~ normal(0, 10);
    beta ~ normal(0, 10); 
    sigma ~ normal(0, 5);
}

generated quantities {
    real mu_1;
    mu_1 = alpha + beta;

    // Posterior predictive check
    vector[N_spp] y_rep;
    for ( nn in 1:N_spp )
        y_rep[nn] = normal_rng(alpha + beta * x[nn], sigma);
} 
