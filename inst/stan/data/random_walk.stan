// Random walk components. Each steps at its knots, the time points within its
// free window at which a new step applies (stacked across components).
int<lower = 0> n_rw_components;
array[n_rw_components] int<lower = 1> rw_sd_id; // parameter id of the step sd
array[n_rw_components] int<lower = 1> rw_n_free; // free window
int<lower = 0> n_rw_knots;
array[n_rw_components] int<lower = 0> rw_knots_n; // number of knots
array[n_rw_knots] int<lower = 1> rw_knots;
