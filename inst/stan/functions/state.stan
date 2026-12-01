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
 * Gaussian process deviation from its values
 *
 * @param n_free Window over which the Gaussian process varies
 * @param noise Gaussian process values (see `gp_noise_points()` for their
 *   number)
 * @param diff 1 if the values are the increments, 0 if they are the
 *   deviation itself
 * @return A link-scale deviation of length `n_free`; a differenced one starts
 *   at zero
 *
 * @ingroup estimates_smoothing
 */
vector gp_dev(int n_free, vector noise, int diff) {
  if (diff == 0) {
    return noise;
  }
  return append_row(0, cumulative_sum(noise));
}

/**
 * Centring shift of a deviation
 *
 * `sum() / n` is used rather than `mean()` as `sum()` is a single autodiff
 * node.
 *
 * @param dev Link-scale deviation
 * @param n_centre Leading window to centre over
 * @return The mean of the first `n_centre` elements of `dev`
 *
 * @ingroup estimates_smoothing
 */
real centring_shift(vector dev, int n_centre) {
  return sum(dev[1:n_centre]) / n_centre;
}

/**
 * Trajectory from a level and a summed link-scale deviation
 *
 * The trajectory is constant over runs of time points (the levels of a random
 * walk, and the time points after the free window), so the deviation is given
 * per run, the inverse link is applied once per run, and the result is spread
 * over the time points.
 *
 * @param level Level on the natural scale
 * @param dev Summed link-scale deviation, one value per run
 * @param shift Centring shift, subtracted from the level on the link scale
 * @param link Link function (0 = log)
 * @param seg Run of each time point of the trajectory
 * @return A vector of length `num_elements(seg)` on the natural scale
 *
 * @ingroup estimates_smoothing
 */
vector assemble_state(real level, vector dev, real shift, int link,
                      array[] int seg) {
  real intercept = link == 0 ? log(level) : level;
  vector[num_elements(dev)] x = (intercept - shift) + dev;
  if (link == 0) {
    x = exp(x);
  }
  return x[seg];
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
 * The bases are built once in transformed data (`build_gp_bases()`), padded
 * to the largest component.
 *
 * @param eta Basis coefficients of all components, stacked
 * @param alpha Magnitude of each Gaussian process
 * @param rho Lengthscale of each Gaussian process
 * @param phi Zero-padded basis of each Gaussian process
 * @param gp_n_free Free window of each Gaussian process
 * @param gp_diff 1 if a Gaussian process acts on first differences
 * @param gp_n_coef Number of basis coefficients of each Gaussian process
 * @param gp_M Number of basis functions of each Gaussian process
 * @param gp_boundary_scale Boundary scale of each Gaussian process
 * @param gp_kernel Kernel of each Gaussian process (0: SE, 1: periodic, 2:
 *   Matern)
 * @param gp_nu Matern smoothness of each Gaussian process
 * @return The deviation of each Gaussian process (of length `gp_n_free`),
 *   stacked
 *
 * @ingroup estimates_smoothing
 */
vector gp_devs(vector eta, vector alpha, vector rho, array[] matrix phi,
               array[] int gp_n_free, array[] int gp_diff,
               array[] int gp_n_coef, array[] int gp_M,
               array[] real gp_boundary_scale, array[] int gp_kernel,
               array[] real gp_nu) {
  vector[sum(gp_n_free)] devs = rep_vector(0, sum(gp_n_free));
  int dev_pos = 0;
  int eta_pos = 0;
  for (p in 1:num_elements(gp_n_free)) {
    int nf = gp_n_free[p];
    int ng = gp_noise_points(nf, gp_diff[p]);
    if (ng > 0) {
      vector[ng] noise = update_gp(
        phi[p, 1:ng, 1:gp_n_coef[p]], gp_M[p], gp_boundary_scale[p], alpha[p],
        rescale_gp_lengthscale(rho[p], ng),
        segment(eta, eta_pos + 1, gp_n_coef[p]), gp_kernel[p], gp_nu[p]
      );
      devs[(dev_pos + 1):(dev_pos + nf)] = gp_dev(nf, noise, gp_diff[p]);
    }
    dev_pos += nf;
    eta_pos += gp_n_coef[p];
  }
  return devs;
}

/**
 * Trajectories of all states, stacked
 *
 * Each state sums its components over its runs (see `assemble_state()`) and
 * centres the components that act on first differences over its centring
 * window. A random walk contributes its level at each run and is centred on
 * its levels over the centring window; a Gaussian process contributes its
 * deviation, as a state with one has a run at every free time point.
 * Components are taken in order, so the position of each in the stacked
 * random walk indices and Gaussian process deviations follows from the sizes.
 *
 * @param state_level Level of each state on the natural scale
 * @param rw_levels Levels of all random walks, stacked (see `rw_levels()`)
 * @param gp_devs Deviations of all Gaussian processes, stacked (see
 *   `gp_devs()`)
 * @param comp_type Type of each component (0 = random walk, 1 = Gaussian
 *   process)
 * @param comp_diff 1 if a component acts on first differences
 * @param rw_run_level Position in `rw_levels` of each random walk's level at
 *   each run of its state, stacked
 * @param rw_centre_level Position in `rw_levels` of each random walk's level
 *   at each time point of its state's centring window, stacked
 * @param gp_n_free Free window of each Gaussian process
 * @param state_total Trajectory length of each state
 * @param state_n_centre Centring window of each state
 * @param state_comp_n Number of components of each state
 * @param state_link Link of each state (0 = log)
 * @param state_seg_n Number of runs of each state
 * @param state_seg Run of each time point, stacked by state
 * @return The trajectory of each state (of length `state_total`), stacked
 *
 * @ingroup estimates_smoothing
 */
vector get_all_states(vector state_level, vector rw_levels, vector gp_devs,
                      array[] int comp_type, array[] int comp_diff,
                      array[] int rw_run_level, array[] int rw_centre_level,
                      array[] int gp_n_free, array[] int state_total,
                      array[] int state_n_centre, array[] int state_comp_n,
                      array[] int state_link, array[] int state_seg_n,
                      array[] int state_seg) {
  vector[sum(state_total)] states;
  int pos = 0; // position in the stacked trajectories and runs of time points
  int c = 0; // component
  int run_pos = 0; // position in the stacked random walk indices
  int centre_pos = 0;
  int gp = 0; // Gaussian process
  int gp_pos = 0;
  for (s in 1:num_elements(state_total)) {
    int t = state_total[s];
    int n_runs = state_seg_n[s];
    int n_centre = state_n_centre[s];
    if (state_comp_n[s] == 0) {
      states[(pos + 1):(pos + t)] = rep_vector(state_level[s], t);
    } else {
      vector[n_runs] dev;
      real shift = 0;
      for (k in 1:state_comp_n[s]) {
        c += 1;
        if (comp_type[c] == 0) {
          // integer arrays are sliced by range rather than with segment(),
          // which copies element by element; starting the sum from the first
          // component rather than from zero saves an autodiff variable per run
          if (k == 1) {
            dev = rw_levels[rw_run_level[(run_pos + 1):(run_pos + n_runs)]];
          } else {
            dev += rw_levels[rw_run_level[(run_pos + 1):(run_pos + n_runs)]];
          }
          if (comp_diff[c] == 1) {
            shift += sum(rw_levels[
              rw_centre_level[(centre_pos + 1):(centre_pos + n_centre)]
            ]) / n_centre;
          }
          run_pos += n_runs;
          centre_pos += n_centre;
        } else {
          gp += 1;
          if (k == 1) {
            dev = segment(gp_devs, gp_pos + 1, gp_n_free[gp]);
          } else {
            dev += segment(gp_devs, gp_pos + 1, gp_n_free[gp]);
          }
          if (comp_diff[c] == 1) {
            shift += centring_shift(
              segment(gp_devs, gp_pos + 1, gp_n_free[gp]), n_centre
            );
          }
          gp_pos += gp_n_free[gp];
        }
      }
      states[(pos + 1):(pos + t)] = assemble_state(
        state_level[s], dev, shift, state_link[s],
        state_seg[(pos + 1):(pos + t)]
      );
    }
    pos += t;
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
 * Basis of each Gaussian process, zero-padded to the largest
 *
 * The basis depends only on data, so it is built once.
 *
 * @param max_points Largest number of evaluation points
 * @param max_coef Largest number of basis coefficients
 * @param gp_n_free Free window of each Gaussian process
 * @param gp_diff 1 if a Gaussian process acts on first differences
 * @param gp_n_coef Number of basis coefficients of each Gaussian process
 * @param gp_M Number of basis functions of each Gaussian process
 * @param gp_boundary_scale Boundary scale of each Gaussian process
 * @param gp_kernel Kernel of each Gaussian process (1 = periodic)
 * @param gp_w0 Fundamental frequency of each periodic Gaussian process
 * @return The basis of each Gaussian process
 *
 * @ingroup estimates_smoothing
 */
array[] matrix build_gp_bases(int max_points, int max_coef,
                              array[] int gp_n_free, array[] int gp_diff,
                              array[] int gp_n_coef, array[] int gp_M,
                              array[] real gp_boundary_scale,
                              array[] int gp_kernel, array[] real gp_w0) {
  int n = num_elements(gp_n_free);
  array[n] matrix[max_points, max_coef] phi = rep_array(
    rep_matrix(0, max_points, max_coef), n
  );
  for (p in 1:n) {
    int ng = gp_noise_points(gp_n_free[p], gp_diff[p]);
    if (ng > 0) {
      phi[p, 1:ng, 1:gp_n_coef[p]] = setup_gp(
        gp_M[p], gp_boundary_scale[p], ng, gp_kernel[p] == 1, gp_w0[p]
      );
    }
  }
  return phi;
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
