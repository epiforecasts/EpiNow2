// Random walk components. Each steps at its knots, the time points within its
// free window at which a new step applies, so it takes one more level than it
// has steps.
int<lower = 0> n_rw_components;
array[n_rw_components] int<lower = 1> rw_sd_id; // parameter id of the step sd
int<lower = 0> n_rw_knots;
array[n_rw_components] int<lower = 0> rw_knots_n; // number of knots (steps)
