/**
 * Time-varying states
 *
 * A parameter that varies over time is a *state*. Its trajectory is a level
 * (the parameter's own value) plus the sum of one or more stochastic
 * components, each a random walk or an approximate Gaussian process:
 *
 *   x[i] = inv_link(link(level) - shift + dev_1[i] + dev_2[i] + ...)
 *
 * Components add on the link scale (log for the reproduction number). A
 * component acts either on the level itself (a stationary Gaussian process,
 * which reverts to the level) or on its first differences (a random walk, or
 * a differenced Gaussian process). Components on first differences are
 * centred over the observation window, through the scalar `shift`, so that
 * the level stays identifiable as their mean.
 *
 * A state varies over its free window, the first `n_free` of its `t` time
 * points, and holds its last value over the rest of the forecast horizon.
 * With `future = "project"` the free window is the whole trajectory.
 *
 * A random walk is constant between its knots, so it is kept as its levels
 * (`rw_levels()`) rather than as a deviation at every time point; a Gaussian
 * process is a deviation at every time point (`gp_devs()`). Each state sums
 * its components over runs of time points on which it is constant and applies
 * the inverse link once per run (`get_all_states()`).
 *
 * @ingroup estimates_smoothing
 */

/**
 * Number of time points a Gaussian process is evaluated at
 *
 * A differenced Gaussian process models the increments between successive
 * time points, of which there is one fewer than time points.
 *
 * @param n_free Window over which the Gaussian process varies
 * @param diff 1 if the Gaussian process acts on first differences, 0 if not
 * @return The number of evaluation points
 *
 * @ingroup estimates_smoothing
 */
int gp_noise_points(int n_free, int diff) {
  return diff == 1 ? n_free - 1 : n_free;
}

/**
 * Values of a component at the runs of its state
 *
 * The positions are consecutive for a Gaussian process, and for a random walk
 * whose knots start its state's runs, and are then read as one slice, which
 * is faster than gathering them one by one.
 *
 * @param values Values of all components
 * @param pos Position in `values` of each component's value at each run,
 *   stacked, in increasing order within each component
 * @param start Number of entries of `pos` before this component's
 * @param n Number of runs of the component's state
 * @return The component's value at each run
 *
 * @ingroup estimates_smoothing
 */
vector run_values(vector values, array[] int pos, int start, int n) {
  if (pos[start + n] - pos[start + 1] == n - 1) {
    return segment(values, pos[start + 1], n);
  }
  return values[pos[(start + 1):(start + n)]];
}

/**
 * Values at each time point from values over runs
 *
 * When each of the first runs is a single time point and the last run holds
 * over the rest, as for a state with a Gaussian process, the last value is
 * repeated, which is faster than gathering every time point.
 *
 * @param x Value at each run
 * @param seg Run of each time point, stacked by state, in increasing order
 *   within each state
 * @param start Number of entries of `seg` before this state's
 * @param t Number of time points of the state
 * @return The value at each time point
 *
 * @ingroup estimates_smoothing
 */
vector spread_runs(vector x, array[] int seg, int start, int t) {
  int n = num_elements(x);
  if (seg[start + n] == n) {
    return append_row(x, rep_vector(x[n], t - n));
  }
  return x[seg[(start + 1):(start + t)]];
}

/**
 * Levels of all random walks, stacked
 *
 * A random walk starts at zero and adds one step at each of its knots, so a
 * walk with `n` steps takes `n + 1` levels.
 *
 * @param steps Random walk steps of all components, stacked
 * @param rw_n_steps Number of steps of each random walk
 * @return The levels of each random walk (`rw_n_steps + 1` of them), stacked
 *
 * @ingroup estimates_smoothing
 */
vector rw_levels(vector steps, array[] int rw_n_steps) {
  int n_rw = num_elements(rw_n_steps);
  vector[sum(rw_n_steps) + n_rw] levels;
  int level_pos = 0;
  int step_pos = 0;
  for (p in 1:n_rw) {
    levels[(level_pos + 1):(level_pos + rw_n_steps[p] + 1)] = append_row(
      0, cumulative_sum(steps[(step_pos + 1):(step_pos + rw_n_steps[p])])
    );
    level_pos += rw_n_steps[p] + 1;
    step_pos += rw_n_steps[p];
  }
  return levels;
}

/**
 * Deviations of all Gaussian process components, stacked
 *
 * Each deviation is its basis times the product of the kernel's spectral
 * density and the basis coefficients. With the bases on the diagonal of one
 * matrix (see `build_gp_basis()`), the deviations of all components are a
 * single product.
 *
 * @param eta Basis coefficients of all components, stacked
 * @param alpha Magnitude of each Gaussian process
 * @param rho Lengthscale of each Gaussian process
 * @param basis Basis of all Gaussian processes (see `build_gp_basis()`)
 * @param gp_n_free Free window of each Gaussian process
 * @param gp_diff 1 if a Gaussian process acts on first differences
 * @param gp_n_coef Number of basis coefficients of each Gaussian process
 * @param gp_M Number of basis functions of each Gaussian process
 * @param gp_boundary_scale Boundary scale of each Gaussian process
 * @param gp_kernel Kernel of each Gaussian process (0: SE, 1: periodic, 2:
 *   Matern)
 * @param gp_nu Matern smoothness of each Gaussian process
 * @return The deviation of each Gaussian process over its free window,
 *   stacked
 *
 * @ingroup estimates_smoothing
 */
vector gp_devs(vector eta, vector alpha, vector rho, matrix basis,
               array[] int gp_n_free, array[] int gp_diff,
               array[] int gp_n_coef, array[] int gp_M,
               array[] real gp_boundary_scale, array[] int gp_kernel,
               array[] real gp_nu) {
  // an empty product still allocates and registers its gradient
  if (num_elements(gp_n_coef) == 0) {
    return rep_vector(0, 0);
  }
  vector[sum(gp_n_coef)] spd;
  int pos = 0;
  for (p in 1:num_elements(gp_n_coef)) {
    real ls = rescale_gp_lengthscale(
      rho[p], gp_noise_points(gp_n_free[p], gp_diff[p])
    );
    spd[(pos + 1):(pos + gp_n_coef[p])] = gp_spectral_density(
      gp_M[p], gp_boundary_scale[p], alpha[p], ls, gp_kernel[p], gp_nu[p]
    );
    pos += gp_n_coef[p];
  }
  return basis * (spd .* eta);
}

/**
 * Centring weight of each run of each state
 *
 * A component on first differences is centred by subtracting its mean over
 * the first `n_centre` time points of its state. Its value is constant over
 * each run, so that mean is a weighted sum over runs, each weighted by the
 * share of those time points that falls into it.
 *
 * @param state_total Trajectory length of each state
 * @param state_n_centre Centring window of each state
 * @param state_seg_n Number of runs of each state
 * @param state_seg Run of each time point, stacked by state
 * @return The weight of each run, stacked by state
 *
 * @ingroup estimates_smoothing
 */
vector centring_weights(array[] int state_total, array[] int state_n_centre,
                        array[] int state_seg_n, array[] int state_seg) {
  vector[sum(state_seg_n)] weight = rep_vector(0, sum(state_seg_n));
  int pos = 0;
  int run_pos = 0;
  for (s in 1:num_elements(state_total)) {
    for (i in 1:state_n_centre[s]) {
      weight[run_pos + state_seg[pos + i]] += 1.0 / state_n_centre[s];
    }
    pos += state_total[s];
    run_pos += state_seg_n[s];
  }
  return weight;
}

/**
 * Value of a state at each of its runs
 *
 * Sums the state's components at each run on the link scale, adds
 * `link(level)` less the centring shift of the components that act on first
 * differences, and applies the inverse link.
 *
 * @param level Level of the state on the natural scale
 * @param link Link of the state (0 = log, 1 = identity)
 * @param comp_values Values of all components (see `get_all_states()`)
 * @param comp_run_value Position in `comp_values` of each component's value at
 *   each run of its state, stacked
 * @param start Number of entries of `comp_run_value` before the state's
 * @param diff For each of the state's components, 1 if it acts on first
 *   differences
 * @param weight Centring weight of each of the state's runs
 * @return The value of the state at each run
 *
 * @ingroup estimates_smoothing
 */
vector state_at_runs(real level, int link, vector comp_values,
                     array[] int comp_run_value, int start, array[] int diff,
                     vector weight) {
  int n = num_elements(weight);
  // starting from the first component rather than from zero saves an
  // autodiff variable per run
  vector[n] x = run_values(comp_values, comp_run_value, start, n);
  real shift = 0;
  if (diff[1] == 1) {
    shift = dot_product(x, weight);
  }
  for (k in 2:num_elements(diff)) {
    vector[n] value = run_values(
      comp_values, comp_run_value, start + (k - 1) * n, n
    );
    x += value;
    if (diff[k] == 1) {
      shift += dot_product(value, weight);
    }
  }
  x = ((link == 0 ? log(level) : level) - shift) + x;
  return link == 0 ? exp(x) : x;
}

/**
 * Trajectories of all states, stacked
 *
 * Each state is its value at each of its runs (see `state_at_runs()`), spread
 * over its time points. The value of a random walk at a run is its level
 * there; that of a Gaussian process is its deviation, as a state with one has
 * a run at every time point of its free window. Components are stored in
 * order of their states.
 *
 * A direct state is its one component's values as they are (an identity
 * link, a level fixed at zero, nothing to centre and a run per time point),
 * and is copied from them.
 *
 * @param state_level Level of each state on the natural scale
 * @param comp_values Values of all components: the levels of all random walks
 *   (see `rw_levels()`) followed by the deviations of all Gaussian processes
 *   (see `gp_devs()`)
 * @param comp_run_value Position in `comp_values` of each component's value at
 *   each run of its state, stacked
 * @param comp_diff 1 if a component acts on first differences
 * @param run_weight Centring weight of each run (see `centring_weights()`)
 * @param state_total Trajectory length of each state
 * @param state_comp_n Number of components of each state
 * @param state_seg_n Number of runs of each state
 * @param state_seg Run of each time point, stacked by state
 * @param state_link Link of each state (0 = log, 1 = identity)
 * @param state_direct 1 if a state is direct, 0 if not
 * @return The trajectory of each state, stacked
 *
 * @ingroup estimates_smoothing
 */
vector get_all_states(vector state_level, vector comp_values,
                      array[] int comp_run_value, array[] int comp_diff,
                      vector run_weight, array[] int state_total,
                      array[] int state_comp_n, array[] int state_seg_n,
                      array[] int state_seg, array[] int state_link,
                      array[] int state_direct) {
  vector[sum(state_total)] states;
  // entries of each stacked array that belong to earlier states
  int pos = 0; // of the trajectories and of state_seg
  int run_pos = 0; // of run_weight
  int comp_pos = 0; // of comp_diff
  int value_pos = 0; // of comp_run_value
  for (s in 1:num_elements(state_total)) {
    int t = state_total[s];
    int n_runs = state_seg_n[s];
    int n_comp = state_comp_n[s];
    if (state_direct[s] == 1) {
      states[(pos + 1):(pos + t)] = segment(
        comp_values, comp_run_value[value_pos + 1], t
      );
    } else {
      vector[n_runs] x = state_at_runs(
        state_level[s], state_link[s], comp_values, comp_run_value, value_pos,
        comp_diff[(comp_pos + 1):(comp_pos + n_comp)],
        run_weight[(run_pos + 1):(run_pos + n_runs)]
      );
      states[(pos + 1):(pos + t)] = spread_runs(x, state_seg, pos, t);
    }
    pos += t;
    run_pos += n_runs;
    comp_pos += n_comp;
    value_pos += n_comp * n_runs;
  }
  return states;
}

/**
 * Trajectory of a parameter
 *
 * @param id Parameter id
 * @param len Length of the trajectory
 * @param level Parameter value, returned as a constant trajectory if no state
 *   is attached to the parameter
 * @param states Stacked state trajectories (see `get_all_states()`)
 * @param state_param_id Parameter id of each state
 * @param state_offset Offset of each state in `states`
 * @return A vector of length `len`
 *
 * @ingroup estimates_smoothing
 */
vector state_slice(int id, int len, real level, vector states,
                   array[] int state_param_id, array[] int state_offset) {
  for (s in 1:num_elements(state_param_id)) {
    if (state_param_id[s] == id) {
      return segment(states, state_offset[s] + 1, len);
    }
  }
  return rep_vector(level, len);
}

/**
 * Initial value of each state
 *
 * @param states Stacked state trajectories (see `get_all_states()`)
 * @param state_offset Offset of each state in `states`
 * @return The first value of each state's trajectory
 *
 * @ingroup estimates_smoothing
 */
vector state_initial_values(vector states, array[] int state_offset) {
  int n = num_elements(state_offset);
  vector[n] init;
  for (s in 1:n) {
    init[s] = states[state_offset[s] + 1];
  }
  return init;
}

/**
 * Prior of the random walk steps
 *
 * @param steps Random walk steps of all components, stacked
 * @param rw_sd Step standard deviation of each random walk
 * @param rw_n_steps Number of steps of each random walk
 *
 * @ingroup estimates_smoothing
 */
void rw_steps_lp(vector steps, vector rw_sd, array[] int rw_n_steps) {
  int pos = 0;
  for (p in 1:num_elements(rw_n_steps)) {
    if (rw_n_steps[p] > 0) {
      segment(steps, pos + 1, rw_n_steps[p]) ~ normal(0, rw_sd[p]);
    }
    pos += rw_n_steps[p];
  }
}

/**
 * Number of basis coefficients of each Gaussian process
 *
 * The periodic kernel's basis comes in cosine and sine pairs, so it has twice
 * as many coefficients as basis functions.
 *
 * @param gp_kernel Kernel of each Gaussian process (1 = periodic)
 * @param gp_M Number of basis functions of each Gaussian process
 * @return The number of coefficients of each Gaussian process
 *
 * @ingroup estimates_smoothing
 */
array[] int gp_coefficients(array[] int gp_kernel, array[] int gp_M) {
  int n = num_elements(gp_M);
  array[n] int n_coef;
  for (p in 1:n) {
    n_coef[p] = gp_kernel[p] == 1 ? 2 * gp_M[p] : gp_M[p];
  }
  return n_coef;
}

/**
 * Offsets of consecutive segments of a stacked vector
 *
 * @param sizes Size of each segment
 * @return The number of elements before each segment
 *
 * @ingroup estimates_smoothing
 */
array[] int ragged_offsets(array[] int sizes) {
  int n = num_elements(sizes);
  array[n] int offsets;
  int total = 0;
  for (i in 1:n) {
    offsets[i] = total;
    total += sizes[i];
  }
  return offsets;
}

/**
 * Basis of a Gaussian process's deviation
 *
 * A Gaussian process on the level gives its deviation at each time point of
 * its free window. One on first differences gives the increments between
 * them, and its deviation is their cumulative sum from zero. That sum is
 * linear in the basis coefficients, so it is taken over the rows of the basis
 * here, once, rather than over the deviation at every evaluation.
 *
 * @param n_free Window over which the Gaussian process varies
 * @param diff 1 if the Gaussian process acts on first differences, 0 if not
 * @param M Number of basis functions
 * @param L Boundary scale
 * @param is_periodic 1 for the periodic kernel
 * @param w0 Fundamental frequency of the periodic kernel
 * @return A basis with a row per time point of the free window
 *
 * @ingroup estimates_smoothing
 */
matrix gp_dev_basis(int n_free, int diff, int M, real L, int is_periodic,
                    real w0) {
  int n_points = gp_noise_points(n_free, diff);
  matrix[n_points, is_periodic ? 2 * M : M] phi = setup_gp(
    M, L, n_points, is_periodic, w0
  );
  if (diff == 0) {
    return phi;
  }
  matrix[n_free, cols(phi)] basis = rep_matrix(0, n_free, cols(phi));
  for (i in 2:n_free) {
    basis[i] = basis[i - 1] + phi[i - 1];
  }
  return basis;
}

/**
 * Basis of all Gaussian processes
 *
 * The basis of each Gaussian process's deviation (see `gp_dev_basis()`) is
 * placed on the diagonal of one matrix, so that their deviations are a
 * single product (see `gp_devs()`). The basis depends only on data, so it is
 * built once.
 *
 * @param gp_n_free Free window of each Gaussian process
 * @param gp_diff 1 if a Gaussian process acts on first differences
 * @param gp_n_coef Number of basis coefficients of each Gaussian process
 * @param gp_M Number of basis functions of each Gaussian process
 * @param gp_boundary_scale Boundary scale of each Gaussian process
 * @param gp_kernel Kernel of each Gaussian process (1 = periodic)
 * @param gp_w0 Fundamental frequency of each periodic Gaussian process
 * @return A matrix with a row per free time point and a column per basis
 *   coefficient of each Gaussian process
 *
 * @ingroup estimates_smoothing
 */
matrix build_gp_basis(array[] int gp_n_free, array[] int gp_diff,
                      array[] int gp_n_coef, array[] int gp_M,
                      array[] real gp_boundary_scale, array[] int gp_kernel,
                      array[] real gp_w0) {
  int n_row = sum(gp_n_free);
  int n_col = sum(gp_n_coef);
  matrix[n_row, n_col] basis = rep_matrix(0, n_row, n_col);
  int row = 0;
  int col = 0;
  for (p in 1:num_elements(gp_n_free)) {
    basis[(row + 1):(row + gp_n_free[p]), (col + 1):(col + gp_n_coef[p])] =
      gp_dev_basis(
        gp_n_free[p], gp_diff[p], gp_M[p], gp_boundary_scale[p],
        gp_kernel[p] == 1, gp_w0[p]
      );
    row += gp_n_free[p];
    col += gp_n_coef[p];
  }
  return basis;
}

/**
 * Upper bounds of the estimated parameters, with some state levels unbounded
 *
 * When a state's prior is on its initial value, that prior, including any
 * upper truncation, applies to the initial value rather than to the level,
 * so the level is not bounded above.
 *
 * @param params_upper Upper bound of each estimated parameter
 * @param state_prior_on 1 if a state's prior is on its initial value
 * @param state_param_id Parameter id of each state
 * @param params_variable_lookup Position of each parameter among the
 *   estimated parameters (0 if fixed)
 * @return The upper bound of each estimated parameter
 *
 * @ingroup estimates_smoothing
 */
vector state_level_upper(vector params_upper, array[] int state_prior_on,
                         array[] int state_param_id,
                         array[] int params_variable_lookup) {
  vector[num_elements(params_upper)] bound = params_upper;
  for (s in 1:num_elements(state_prior_on)) {
    int vpos = params_variable_lookup[state_param_id[s]];
    if (state_prior_on[s] == 1 && vpos > 0) {
      bound[vpos] = positive_infinity();
    }
  }
  return bound;
}
