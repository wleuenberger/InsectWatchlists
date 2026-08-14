data {
    int<lower=1> N_spp;         // number of species
    int<lower=1> N_cov;             // number of continuous predictors
    matrix[N_spp, N_cov] X_Overwinter;             // numeric predictors
    vector[N_spp] y;            // Response  (Range change)
}

transformed data {
   vector[N_spp] log_y;
   for (nn in 1:N_spp)
        log_y[nn] = log(y[nn]);  // transform inside Stan
}

parameters {
    real alpha;                 // intercept
    vector[N_cov] beta_Stage;   // X coefficients for overwintering stage
    real<lower=0> sigma;        // SD
}

model {
    // Priors
    alpha ~ normal(0, 10);
    beta_Stage ~ normal(0, 10); 
    sigma ~ normal(0, 5);

    vector[N_spp] mu; 

    // Vectorized linear predictor
    mu = alpha + X_Overwinter * beta_Stage;  // multiply elements
    
    // Likelihood
    log_y ~ normal(mu, sigma);
}

generated quantities {
    real E;
    real L;
    real P;
    real PL;
    real L_E;
    real P_E; 
    real PL_E;
    real P_L;
    real PL_L;
    real P_PL;
    E = alpha + beta_Stage[1];
    L = alpha + beta_Stage[2];
    P = alpha + beta_Stage[3];
    PL = alpha + beta_Stage[4];
    L_E = L - E;
    P_E = P - E; 
    PL_E = PL - E;
    P_L = P - L;
    PL_L = PL - L;
    P_PL = P - PL;

    // Posterior predictive check
    vector[N_spp] y_rep;
    for ( nn in 1:N_spp )
        y_rep[nn] = lognormal_rng(alpha + X_Overwinter[nn] * beta_Stage, sigma);
}
