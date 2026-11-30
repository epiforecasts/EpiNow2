// Time-varying states (see functions/state.stan). A state's level is the
// parameter it is attached to; its hyperparameters (random walk step sd,
// Gaussian process magnitude and lengthscale) are parameters too, referenced
// by id.
int<lower = 0> n_states;
array[n_states] int<lower = 1> state_param_id; // parameter id of each state
array[n_states] int<lower = 0> state_link; // 0 = log
// 1 if the prior of the state's parameter applies to its initial value, 0 if
// it applies to its level
array[n_states] int<lower = 0, upper = 1> state_prior_on;
array[n_states] int<lower = 1> state_total; // trajectory length
// time points over which the state varies; it holds its last value after them
array[n_states] int<lower = 1> state_n_free;
// time points over which components on first differences are centred
array[n_states] int<lower = 1> state_n_centre;
array[n_states] int<lower = 0> state_comp_n; // number of components

// components of all states, in order of their states
int<lower = 0> n_components;
array[n_components] int<lower = 0, upper = 1> comp_type; // 0 = RW, 1 = GP
array[n_components] int<lower = 1> comp_pos; // index among those of its type
// 1 if the component acts on first differences, 0 if on the level
array[n_components] int<lower = 0, upper = 1> comp_diff;
