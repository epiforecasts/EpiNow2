// Random walk components, each with one step per knot
int<lower = 0> n_rw_components;
array[n_rw_components] int<lower = 1> rw_sd_id; // parameter id of the step sd
int<lower = 0> n_rw_knots; // total number of knots
array[n_rw_components] int<lower = 0> rw_knots_n; // number of knots (steps)
