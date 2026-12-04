/**
 * Time-varying states
 *
 * A state is a parameter that varies over time, with trajectory
 *
 *   x[i] = inv_link(link(level) - shift + dev_1[i] + dev_2[i] + ...)
 *
 * Each deviation is a random walk or an approximate Gaussian process, on the
 * level or on its first differences. `shift` centres the components on first
 * differences over the observation window to keep the level identifiable. A
 * state varies over its free window, then holds its last value. It is
 * computed once per segment (see `data/states.stan`).
 *
 * @ingroup estimates_smoothing
 */

/**
 * Number of time points a Gaussian process is evaluated at
 *
 * On first differences it is evaluated at the increments, one fewer than the
 * time points.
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
 * Values of a component at the segments of its state
 *
 * Consecutive positions, as for a Gaussian process, are read as one slice,
 * which is faster than gathering them.
 *
 * @param values Values of all components
 * @param pos Position in `values` of the value of each component at each
 *   segment of its state, stacked, increasing by 0 or 1 within each component
 * @param start Number of entries of `pos` before this component
 * @param n Number of segments of the state of the component
 * @return The value of the component at each segment
 *
 * @ingroup estimates_smoothing
 */
vector seg_values(vector values, array[] int pos, int start, int n) {
  int first = pos[start + 1];
  if (pos[start + n] - first == n - 1) {
    return segment(values, first, n);
  }
  return values[pos[(start + 1):(start + n)]];
}

/**
 * Values at each time point from values at segments
 *
 * When every segment but the last is a single time point, as for a state with
 * a Gaussian process, the result is `x` with its last value repeated.
 *
 * @param x Value at each segment
 * @param seg Segment of each time point, stacked by state, in increasing
 *   order within each state
 * @param start Number of entries of `seg` before this state
 * @param t Number of time points of the state
 * @return The value at each time point
 *
 * @ingroup estimates_smoothing
 */
vector spread_segs(vector x, array[] int seg, int start, int t) {
  int n = num_elements(x);
  if (seg[start + n] == n) {
    return append_row(x, rep_vector(x[n], t - n));
  }
  return x[seg[(start + 1):(start + t)]];
}

/**
 * Levels of all random walks, stacked
 *
 * A random walk starts at zero and adds one step at each knot: `n` steps give
 * `n + 1` levels.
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
    int n = rw_n_steps[p];
    levels[(level_pos + 1):(level_pos + n + 1)] = append_row(
      0, cumulative_sum(steps[(step_pos + 1):(step_pos + n)])
    );
    level_pos += n + 1;
    step_pos += n;
  }
  return levels;
}

/**
 * Deviations of all Gaussian process components, stacked
 *
 * The bases sit on the diagonal of one matrix (see `build_gp_basis()`). All
 * deviations are then one product of that matrix with the spectral densities
 * times the coefficients.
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
  int n_gp = num_elements(gp_n_coef);
  // an empty matrix product still allocates and registers a gradient
  if (n_gp == 0) {
    return rep_vector(0, 0);
  }
  vector[sum(gp_n_coef)] spd;
  int pos = 0;
  for (p in 1:n_gp) {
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
 * Centring weight of each segment of each state
 *
 * The weight is the share of the first `n_centre` time points that falls in
 * the segment, so that the centring mean of a component is a weighted sum of
 * its values at the segments.
 *
 * @param state_total Trajectory length of each state
 * @param state_n_centre Centring window of each state
 * @param state_seg_n Number of segments of each state
 * @param state_seg Segment of each time point, stacked by state
 * @return The weight of each segment, stacked by state
 *
 * @ingroup estimates_smoothing
 */
vector centring_weights(array[] int state_total, array[] int state_n_centre,
                        array[] int state_seg_n, array[] int state_seg) {
  vector[sum(state_seg_n)] weight = rep_vector(0, sum(state_seg_n));
  int time_pos = 0;
  int seg_pos = 0;
  for (s in 1:num_elements(state_total)) {
    for (i in 1:state_n_centre[s]) {
      weight[seg_pos + state_seg[time_pos + i]] += 1.0 / state_n_centre[s];
    }
    time_pos += state_total[s];
    seg_pos += state_seg_n[s];
  }
  return weight;
}

/**
 * Value of a state at each of its segments
 *
 * Sums the components on the link scale, adds `link(level)` less the centring
 * shift, and applies the inverse link.
 *
 * @param level Level of the state on the natural scale
 * @param link Link of the state (0 = log, 1 = identity)
 * @param comp_values Values of all components (see `get_all_states()`)
 * @param comp_seg_value Position in `comp_values` of the value of each
 *   component at each segment of its state, stacked
 * @param start Number of entries of `comp_seg_value` before the state
 * @param diff For each component of the state, 1 if it acts on first
 *   differences
 * @param weight Centring weight of each segment of the state
 * @return The value of the state at each segment
 *
 * @ingroup estimates_smoothing
 */
vector state_at_segs(real level, int link, vector comp_values,
                     array[] int comp_seg_value, int start, array[] int diff,
                     vector weight) {
  int n = num_elements(weight);
  // initialised with the first component to save an autodiff variable per
  // segment
  vector[n] x = seg_values(comp_values, comp_seg_value, start, n);
  real shift = 0;
  if (diff[1] == 1) {
    shift = dot_product(x, weight);
  }
  for (k in 2:num_elements(diff)) {
    vector[n] value = seg_values(
      comp_values, comp_seg_value, start + (k - 1) * n, n
    );
    x += value;
    if (diff[k] == 1) {
      shift += dot_product(value, weight);
    }
  }
  real link_level = link == 0 ? log(level) : level;
  x = (link_level - shift) + x;
  return link == 0 ? exp(x) : x;
}

/**
 * Trajectories of all states, stacked
 *
 * Each state is computed at its segments (see `state_at_segs()`) and spread
 * over its time points. A direct state is copied from its one component.
 *
 * @param state_level Level of each state on the natural scale
 * @param comp_values Values of all components: the levels of all random walks
 *   (see `rw_levels()`) followed by the deviations of all Gaussian processes
 *   (see `gp_devs()`)
 * @param comp_seg_value Position in `comp_values` of the value of each
 *   component at each segment of its state, stacked
 * @param comp_diff 1 if a component acts on first differences
 * @param seg_weight Centring weight of each segment (see
 *   `centring_weights()`)
 * @param state_total Trajectory length of each state
 * @param state_comp_n Number of components of each state
 * @param state_seg_n Number of segments of each state
 * @param state_seg Segment of each time point, stacked by state
 * @param state_link Link of each state (0 = log, 1 = identity)
 * @param state_direct 1 if a state is direct, 0 if not
 * @return The trajectory of each state, stacked
 *
 * @ingroup estimates_smoothing
 */
vector get_all_states(vector state_level, vector comp_values,
                      array[] int comp_seg_value, array[] int comp_diff,
                      vector seg_weight, array[] int state_total,
                      array[] int state_comp_n, array[] int state_seg_n,
                      array[] int state_seg, array[] int state_link,
                      array[] int state_direct) {
  vector[sum(state_total)] states;
  // entries of each stacked array before the current state
  int time_pos = 0; // trajectories and state_seg
  int seg_pos = 0; // seg_weight
  int comp_pos = 0; // comp_diff
  int value_pos = 0; // comp_seg_value
  for (s in 1:num_elements(state_total)) {
    int t = state_total[s];
    int n_seg = state_seg_n[s];
    int n_comp = state_comp_n[s];
    if (state_direct[s] == 1) {
      states[(time_pos + 1):(time_pos + t)] = segment(
        comp_values, comp_seg_value[value_pos + 1], t
      );
    } else {
      vector[n_seg] x = state_at_segs(
        state_level[s], state_link[s], comp_values, comp_seg_value, value_pos,
        comp_diff[(comp_pos + 1):(comp_pos + n_comp)],
        seg_weight[(seg_pos + 1):(seg_pos + n_seg)]
      );
      states[(time_pos + 1):(time_pos + t)] = spread_segs(
        x, state_seg, time_pos, t
      );
    }
    time_pos += t;
    seg_pos += n_seg;
    comp_pos += n_comp;
    value_pos += n_comp * n_seg;
  }
  return states;
}

/**
 * Trajectory of a parameter
 *
 * @param id Parameter id
 * @param len Length of the trajectory
 * @param level Value of every time point if the parameter has no state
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
 * @return The first value of the trajectory of each state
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
 * The periodic basis has a cosine and a sine per basis function.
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
 * Offsets of consecutive blocks of a stacked vector
 *
 * @param sizes Size of each block
 * @return The number of elements before each block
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
 * Basis of the deviation of a Gaussian process
 *
 * On first differences the deviation is the cumulative sum of the increments
 * from zero. Because the sum is linear in the coefficients, it is applied once
 * to the rows of the basis.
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
 * Places the basis of each Gaussian process (see `gp_dev_basis()`) on the
 * diagonal of one matrix, so that `gp_devs()` needs a single product.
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
 * When the prior of a state is on its initial value, its upper bound applies
 * to that value and the level is left unbounded above.
 *
 * @param params_upper Upper bound of each estimated parameter
 * @param state_prior_on 1 if the prior of a state is on its initial value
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
