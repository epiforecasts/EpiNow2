/**
 * Time-varying states
 *
 * A state is a parameter that varies over time, with trajectory
 *
 *   x[i] = inv_link(link(level) - shift + dev_1[i] + dev_2[i] + ...)
 *
 * Each deviation (a component) is a random walk or an approximate Gaussian
 * process, on the level or on its first differences. `shift` centres the
 * components on first differences over the observation window to keep the
 * level identifiable. A state varies over its free window, then holds its
 * last value.
 *
 * Terms used below:
 * - segment: a stretch of consecutive time points over which a state is
 *   constant. A state with a Gaussian process has one segment per free time
 *   point; a state with only random walks has one per interval between knots.
 *   The trajectory is computed once per segment and then spread over time.
 * - knot: a time point at which a random walk takes a step.
 *
 * Functions come in the order the model uses them: setup in transformed data,
 * then assembly of the trajectories, then access to them.
 *
 * @ingroup estimates_smoothing
 */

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
 * Centring weight of each segment of each state
 *
 * The weight is the share of the first `n_centre` time points that falls in
 * the segment, so that the centring mean of a component is a weighted sum of
 * its values at the segments.
 *
 * @param state_length Trajectory length of each state
 * @param state_n_centre Centring window of each state
 * @param state_seg_n Number of segments of each state
 * @param state_seg Segment of each time point, stacked by state
 * @return The weight of each segment, stacked by state
 *
 * @ingroup estimates_smoothing
 */
vector centring_weights(array[] int state_length, array[] int state_n_centre,
                        array[] int state_seg_n, array[] int state_seg) {
  vector[sum(state_seg_n)] weight = rep_vector(0, sum(state_seg_n));
  int time_pos = 0;
  int seg_pos = 0;
  for (s in 1:num_elements(state_length)) {
    for (i in 1:state_n_centre[s]) {
      weight[seg_pos + state_seg[time_pos + i]] += 1.0 / state_n_centre[s];
    }
    time_pos += state_length[s];
    seg_pos += state_seg_n[s];
  }
  return weight;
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
  // the values of component k start (k - 1) * n entries after `start`.
  // x is initialised with the first component to save an autodiff variable
  // per segment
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
  // `shift` is the weighted mean of the first-difference components over the
  // centring window, so they average to zero there and `level` is identified
  real link_level = link == 0 ? log(level) : level;
  x = (link_level - shift) + x;
  return link == 0 ? exp(x) : x;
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
 * Trajectories of all states, stacked
 *
 * Each state is computed at its segments (see `state_at_segs()`) and spread
 * over its time points.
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
 * @param state_length Trajectory length of each state
 * @param state_comp_n Number of components of each state
 * @param state_seg_n Number of segments of each state
 * @param state_seg Segment of each time point, stacked by state
 * @param state_link Link of each state (0 = log, 1 = identity)
 * @return The trajectory of each state, stacked
 *
 * @ingroup estimates_smoothing
 */
vector get_all_states(vector state_level, vector comp_values,
                      array[] int comp_seg_value, array[] int comp_diff,
                      vector seg_weight, array[] int state_length,
                      array[] int state_comp_n, array[] int state_seg_n,
                      array[] int state_seg, array[] int state_link) {
  vector[sum(state_length)] states;
  // entries of each stacked array before the current state
  int time_pos = 0; // trajectories and state_seg
  int seg_pos = 0; // seg_weight
  int comp_pos = 0; // comp_diff
  int value_pos = 0; // comp_seg_value
  for (s in 1:num_elements(state_length)) {
    int t = state_length[s];
    int n_seg = state_seg_n[s];
    int n_comp = state_comp_n[s];
    vector[n_seg] x = state_at_segs(
      state_level[s], state_link[s], comp_values, comp_seg_value, value_pos,
      comp_diff[(comp_pos + 1):(comp_pos + n_comp)],
      seg_weight[(seg_pos + 1):(seg_pos + n_seg)]
    );
    states[(time_pos + 1):(time_pos + t)] = spread_segs(
      x, state_seg, time_pos, t
    );
    time_pos += t;
    seg_pos += n_seg;
    comp_pos += n_comp;
    value_pos += n_comp * n_seg;
  }
  return states;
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
 * Values of a parameter over time
 *
 * A parameter with a time-varying state takes its trajectory; any other
 * takes its single value. Functions that use a parameter accept either
 * length (see `broadcast()`), so a parameter varies over time as soon as it
 * has a state, and a constant one costs no more than a scalar.
 *
 * @param id Parameter id, 0 if the parameter is not used
 * @param values Values of all parameters (see `get_all_params()`)
 * @param states Stacked state trajectories (see `get_all_states()`)
 * @param state_param_id Parameter id of each state
 * @param state_offset Offset of each state in `states`
 * @param state_length Trajectory length of each state
 * @return The trajectory of the parameter, or its value (0 if `id` is 0) as
 *   a vector of length 1
 *
 * @ingroup estimates_smoothing
 */
vector get_param_values(int id, vector values, vector states,
                        array[] int state_param_id, array[] int state_offset,
                        array[] int state_length) {
  for (s in 1:num_elements(state_param_id)) {
    if (state_param_id[s] == id) {
      return segment(states, state_offset[s] + 1, state_length[s]);
    }
  }
  return rep_vector(id == 0 ? 0 : values[id], 1);
}
