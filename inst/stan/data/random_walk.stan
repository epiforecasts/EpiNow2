// Random walk components. Each steps at its knots, the time points within its
// free window at which a new step applies, so it takes one more level than it
// has steps.
int<lower = 0> n_rw_components;
array[n_rw_components] int<lower = 1> rw_sd_id; // parameter id of the step sd
int<lower = 0> n_rw_knots;
array[n_rw_components] int<lower = 0> rw_knots_n; // number of knots (steps)
// position among the stacked levels of all random walks (see rw_levels() in
// functions/state.stan) of each random walk's level at each run of its state
// (see states.stan) and at each time point of its state's centring window,
// stacked across components
int<lower = 0> n_rw_runs;
array[n_rw_runs] int<lower = 1> rw_run_level;
int<lower = 0> n_rw_centre;
array[n_rw_centre] int<lower = 1> rw_centre_level;
