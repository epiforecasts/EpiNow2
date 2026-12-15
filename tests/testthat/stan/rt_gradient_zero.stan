// Test model for the gradient of R_to_r() with respect to a generation time
// PMF whose zero entries are vars, as when uncertain parameters scale a PMF
// padded with zeros.
functions {
#include functions/rt.stan
}

data {
  int G;
  real R;
  vector[G] gt_data;
  real abs_tol;
}

parameters {
  real s;
}

model {
  target += R_to_r(R, gt_data * exp(s), abs_tol);
}
