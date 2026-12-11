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
 * Priors on the initial values of states
 *
 * For each state with its prior on the initial value, applies the prior of the
 * level to the initial value. With a log link the initial value is the level
 * times a factor independent of the level. The log Jacobian of this change of
 * variables is `log(init) - log(level)`.
 *
 * @param state_init Initial value of each state
 * @param state_level Level of each state on the natural scale
 * @param state_prior_on 1 if the prior of a state is on its initial value
 * @param state_param_id Parameter id of each state
 * @param state_link Link of each state (0 = log, 1 = identity)
 * @param params_variable_lookup Position of each parameter among the
 *   estimated parameters
 * @param prior_dist Prior distribution of each estimated parameter
 * @param prior_dist_params Prior parameters, two per estimated parameter
 * @param params_lower Lower bound of each estimated parameter
 * @param params_upper Upper bound of each estimated parameter
 *
 * @ingroup estimates_smoothing
 */
void state_init_priors_lp(vector state_init, vector state_level,
                          array[] int state_prior_on,
                          array[] int state_param_id, array[] int state_link,
                          array[] int params_variable_lookup,
                          array[] int prior_dist, vector prior_dist_params,
                          vector params_lower, vector params_upper) {
  for (s in 1:num_elements(state_prior_on)) {
    if (state_prior_on[s] == 1) {
      int vpos = params_variable_lookup[state_param_id[s]];
      apply_prior_lp(
        state_init[s], prior_dist[vpos],
        prior_dist_params[2 * vpos - 1], prior_dist_params[2 * vpos],
        params_lower[vpos], params_upper[vpos]
      );
      if (state_link[s] == 0) {
        target += log(state_init[s]) - log(state_level[s]);
      }
    }
  }
}
