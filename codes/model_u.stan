// Version of the peer effects model with sensitivity assesment
// binary unobserved confounder U of peer leave and focal leave
// marginalized in the likelihood:
// P(leave = 1 | ., U) = inv_logit(eta + gamma_u * U)
// P(U = 1 | peer_leave, peer birth year) = p_u (fixed, computed from data)
// with gamma_u = 0 this reduced to the main model
functions {
  
  // old rstan version does not have built-in zero_sum_vector, use this
  vector zero_sum_constrain(vector y) {
    int N = num_elements(y);
    vector[N + 1] z = rep_vector(0, N + 1);
    real sum_w = 0;
    for (ii in 1:N) {
      int i = N - ii + 1;
      real w = y[i] * inv_sqrt(i * (i + 1));
      sum_w += w;
      z[i] += sum_w;
      z[i + 1] -= w * i;
    }
    return z;
  }
  
  // ILR transformation and symmetric Dirichlet(1) (uniform on a simplex) 
  // log-density using log_x
  // drops constants
  // same with alpha = 1 i.e. uniform on a simplex
  vector dirichlet_ilr_simplex_lp(vector y) {
    int N = rows(y) + 1;
    vector[N] z = zero_sum_constrain(y);
    real r = log_sum_exp(z);
    vector[N] log_x = z - r;
    target += -N * r; // sum(log_x) = - N * r
    return exp(log_x);
  }
}
data {
  int<lower=1> T; // number of time points
  int<lower=1> N; // number of births
  int<lower=1> J; // number of workplaces
  int<lower=1> K; // number of covariates in X
  int<lower=1> M; // number of covariates in Z
  int<lower=1> n_yi; // year-industry interaction
  int<lower=1> n_yr; // year-region
  array[N] int<lower=0,upper=1> leave;
  matrix[N, K] X; // covariates
  matrix[N, M] Z; // covariates related to peer
  array[N] int<lower=1,upper=J> workplace;
  array[N] int<lower=1,upper=T> time_index;
  array[T] int<lower=1,upper=12> month_t;
  array[N] int<lower=1,upper=n_yi> yi;
  array[N] int<lower=1,upper=n_yr> yr;
  int<lower=1> n_e;
  int<lower=3> n_past;
  array[N] int<lower=1,upper=n_e> edu;
  array[N] int<lower=1,upper=n_past> past;
  vector[N] log_emp_c; // centered log number of employees
  int D_mu; // number of spline coefficients
  matrix[T, D_mu] A_mu; // spline basis for the intercept mu
  int<lower=0,upper=D_mu> n_mu_c;
  vector<lower=0,upper=1>[N] peer_leave;
  int<lower=1> L; // max timegap in days
  array[N] int<lower=1,upper=L> timegap;
  int<lower=1> D_gap;
  vector[L] trend_gap;
  matrix[L, D_gap] A_gap;
  int<lower=0,upper=D_gap> n_kappa_c;
  vector[N] time_c;
  
  // Sensitivity
  matrix[N, M] Z1;  // Z with peer_leave = 1 for every birth
  vector<lower=0,upper=1>[N] p_u;
  real gamma_u;      // effect of U on logit(leave)
  int<lower=1> n_year; // focal birth years, for summaries
  array[N] int<lower=1, upper=n_year> year_idx;
}

transformed data {
  // Use QR decomposition for sampling efficiency
  vector[K] X_means;
  matrix[N, K] Qx;
  matrix[K, K] Rx_inv;
  {
    matrix[N, K] X_c;
    for(k in 1:K) {
      X_means[k] = mean(X[, k]);
      X_c[, k] = X[, k] - X_means[k];
    }
    Qx = qr_thin_Q(X_c) * sqrt(N - 1);
    Rx_inv = inverse(qr_thin_R(X_c) / sqrt(N - 1)); 
  }
  vector[M] Z_means;
  matrix[N, M] Qz;
  matrix[M, M] Rz_inv;
  {
    matrix[N, M] Z_c;
    for(k in 1:M) {
      Z_means[k] = mean(Z[, k]);
      Z_c[, k] = Z[, k] - Z_means[k];
    }
    Qz = qr_thin_Q(Z_c) * sqrt(N - 1);
    Rz_inv = inverse(qr_thin_R(Z_c) / sqrt(N - 1)); 
  }
  // Sensitivity: Number of births per year and per year x education
  vector[n_year] n_by_year = rep_vector(0, n_year);
  matrix[n_year, n_e] n_by_year_edu = rep_matrix(0, n_year, n_e);
  for (i in 1:N) {
    n_by_year[year_idx[i]] += 1;
    n_by_year_edu[year_idx[i], edu[i]] += 1;
  }
}
parameters {
   // workplace-specific random intercepts
  vector[J] u_raw;
  real<lower=0> sigma_u;
  real a; // intercept in centered scale
  
  vector[D_mu] omega;
  real<lower=0> sigma_mu;
  
  // monthly effects (sum-to-zero coding)
  vector[11] b_month;
  
  // industry-by-year effects
  vector[n_yi] b_yi;
  // region-by-year effects
  vector[n_yr] b_yr;
  
  // standardised regression coefficients
  vector[M] b_z;
  vector[K] b_x;
  
  // shape of the effect modification of past leave takers
  vector[n_past - 2] zeta_past;
  // scale of the modification can vary by education
  vector[n_e] b_past_edu;
  // and by workplace size
  real b_past_emp;
  // and by time
  real b_past_time;
  
  real<lower=0> sigma_yi;
  real<lower=0> sigma_yr;
  
  // decay of the peer effect by timegap (log scale)
  real<upper=0> b_kappa;
  real<lower=0> sigma_kappa;
  vector[D_gap] omega_kappa;
}
transformed parameters {
  vector[T] mu = A_mu * 
  append_row(omega[1:n_mu_c], sigma_mu * omega[(n_mu_c + 1):D_mu]);
  vector[12] beta_month = zero_sum_constrain(b_month);
  
  // industry-by-year effects
  vector[n_yi] beta_year_industry = sigma_yi * b_yi;
  // region-by-year effects
  vector[n_yr] beta_year_region = sigma_yr * b_yr;
  
  // monotonic effect of past leave takers on the peer effect
  vector[n_past] mo_past = 
  append_row(0, cumulative_sum(dirichlet_ilr_simplex_lp(zeta_past)));
  
  vector[M] beta_peer = Rz_inv * b_z;
  
  vector[L] kappa = exp(b_kappa * trend_gap + A_gap * 
  append_row(
    omega_kappa[1:n_kappa_c], sigma_kappa * omega_kappa[(n_kappa_c + 1):D_gap]
    )
    );
}
model {
  sigma_u ~ std_normal();
  u_raw ~ std_normal();
  a ~ std_normal();
  
  sigma_mu ~ std_normal();
  omega[1:n_mu_c] ~ normal(0, sigma_mu);
  omega[(n_mu_c + 1):D_mu] ~ std_normal();
  
  
  b_kappa ~ normal(0, 2);
  sigma_kappa ~ normal(0, 0.5);
  omega_kappa[1:n_kappa_c] ~ normal(0, sigma_kappa);
  omega_kappa[(n_kappa_c + 1):D_gap] ~ std_normal();
  
  sigma_yi ~ normal(0, 0.5);
  sigma_yr ~ normal(0, 0.5);
  b_yi ~ std_normal();
  b_yr ~ std_normal();
  
  b_month ~ std_normal();
  
  b_x ~ std_normal();
  b_z ~ std_normal();
  b_past_edu ~ std_normal();
  b_past_emp ~ std_normal();
  b_past_time ~ std_normal();
  
  {
    // term \bar Z \beta_peer * (kappa[timegap] - 1) from centering
    real c = dot_product(Z_means, beta_peer);
    vector[N] kappa_i = kappa[timegap];
    vector[N] h = peer_leave .* (b_past_edu[edu] + b_past_emp * log_emp_c + b_past_time * time_c) .* mo_past[past];
    vector[T] mu_m = mu + beta_month[month_t];
    vector[N] eta = 
    a - c + (sigma_u * u_raw)[workplace] + mu_m[time_index] + 
    beta_year_industry[yi] + beta_year_region[yr] +
    (c + Qz * b_z + h) .* kappa_i + Qx * b_x;
    
    // Sensitivity: Two-component mixture over U
    vector[N] p = p_u .* inv_logit(eta + gamma_u) + (1 - p_u) .* inv_logit(eta);
    leave ~ bernoulli(p);
  }
}
generated quantities {

  vector[K] beta = Rx_inv * b_x;
  real alpha = a - dot_product(X_means, beta) - dot_product(Z_means, beta_peer);
  
  // Sensitivity:
  real ace;                // average effect of peer leave
  real delta;              // average effect of U
  vector[n_year] ace_year = rep_vector(0, n_year); // same by birth year
  vector[n_year] delta_year = rep_vector(0, n_year);
  matrix[n_year, n_e] ace_year_edu = rep_matrix(0, n_year, n_e);
  {
    vector[J] u = sigma_u * u_raw; // we don't need to save this
    // linear predictor without the peer part
    vector[T] mu_m = mu + beta_month[month_t];
    vector[N] eta_base = a + u[workplace] + mu_m[time_index] + 
    beta_year_industry[yi] + beta_year_region[yr] + Qx * b_x;
    
    // peer terms under Z0 and Z1
    real c = dot_product(Z_means, beta_peer);
    vector[N] kappa_i = kappa[timegap];
    vector[N] h1 =  (b_past_edu[edu] + b_past_emp * log_emp_c + b_past_time * time_c) .* mo_past[past];
    vector[N] eta0 = eta_base - c; // Z = 0 and h = 0
    vector[N] eta1 = eta_base + (Z1 * beta_peer + h1) .* kappa_i - c;
    
    // P(U = 1 | observed peer_leave, year) same under both interventions
    vector[N] te = 
    p_u .* (inv_logit(eta1 + gamma_u) - inv_logit(eta0 + gamma_u)) +
    (1 - p_u) .* (inv_logit(eta1) - inv_logit(eta0));
    ace = mean(te);
    
    // observed linear predictor with U = 0
    vector[N] eta = eta_base + c * (kappa_i - 1) + 
    (Qz * b_z + peer_leave .* h1) .* kappa_i;
    vector[N] d = inv_logit(eta + gamma_u) - inv_logit(eta);
    delta = mean(d);
    
    for (i in 1:N) {
      ace_year[year_idx[i]] += te[i];
      delta_year[year_idx[i]] += d[i];
      ace_year_edu[year_idx[i], edu[i]] += te[i];
    }
    ace_year = ace_year ./ n_by_year;
    delta_year = delta_year ./ n_by_year;
    ace_year_edu = ace_year_edu ./ n_by_year_edu;
  }
}
