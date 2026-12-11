// Time-varying states (see functions/state.stan); the level of each state is
// the parameter it belongs to
int<lower = 0> n_states;
array[n_states] int<lower = 1> state_param_id; // parameter id of each state
array[n_states] int<lower = 0, upper = 1> state_link; // 0 = log, 1 = identity
// 1 if the state is its one component: a Gaussian process on the level, with
// an identity link and a level fixed at zero, over the whole trajectory
array[n_states] int<lower = 0, upper = 1> state_direct;
// 1 if the prior applies to the initial value, 0 if to the level
array[n_states] int<lower = 0, upper = 1> state_prior_on;
array[n_states] int<lower = 1> state_length; // trajectory length
// time points over which components on first differences are centred
array[n_states] int<lower = 1> state_n_centre;
array[n_states] int<lower = 0> state_comp_n; // number of components
// A segment is a stretch of consecutive time points over which a state is
// constant: one per free time point with a Gaussian process, otherwise one
// per interval between random walk knots. The last one extends to the end.
array[n_states] int<lower = 1> state_seg_n; // number of segments
array[sum(state_length)] int<lower = 1> state_seg; // segment of each time point

// components of all states, ordered by state
int<lower = 0> n_components;
array[n_components] int<lower = 0, upper = 1> comp_type; // 0 = RW, 1 = GP
// 1 if the component acts on first differences, 0 if on the level
array[n_components] int<lower = 0, upper = 1> comp_diff;
// position of the value of each component at each segment of its state in the
// random walk levels followed by the Gaussian process deviations
int<lower = 0> n_comp_segs;
array[n_comp_segs] int<lower = 1> comp_seg_value;
