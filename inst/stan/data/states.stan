// Time-varying states (see functions/state.stan). A state's level is the
// parameter it is attached to; its hyperparameters (random walk step sd,
// Gaussian process magnitude and lengthscale) are parameters too, referenced
// by id.
int<lower = 0> n_states;
array[n_states] int<lower = 1> state_param_id; // parameter id of each state
array[n_states] int<lower = 0, upper = 1> state_link; // 0 = log, 1 = identity
// 1 if the state is its one component's values as they are: a Gaussian
// process on the identity scale around a level fixed at zero, with nothing to
// centre and a run at every time point
array[n_states] int<lower = 0, upper = 1> state_direct;
// 1 if the prior of the state's parameter applies to its initial value, 0 if
// it applies to its level
array[n_states] int<lower = 0, upper = 1> state_prior_on;
array[n_states] int<lower = 1> state_total; // trajectory length
// time points over which components on first differences are centred
array[n_states] int<lower = 1> state_n_centre;
array[n_states] int<lower = 0> state_comp_n; // number of components
// runs of time points over which a state's trajectory is constant: one per
// free time point for a state with a Gaussian process, one per random walk
// level otherwise, with the time points after the free window, where the
// state holds its last value, in the last run; the inverse link is applied
// once per run
array[n_states] int<lower = 1> state_seg_n; // number of runs
array[sum(state_total)] int<lower = 1> state_seg; // run of each time point

// components of all states, in order of their states
int<lower = 0> n_components;
array[n_components] int<lower = 0, upper = 1> comp_type; // 0 = RW, 1 = GP
// 1 if the component acts on first differences, 0 if on the level
array[n_components] int<lower = 0, upper = 1> comp_diff;
// position of each component's value at each run of its state among the
// values of all components: the levels of all random walks followed by the
// deviations of all Gaussian processes (see get_all_states() in
// functions/state.stan)
int<lower = 0> n_comp_runs;
array[n_comp_runs] int<lower = 1> comp_run_value;
