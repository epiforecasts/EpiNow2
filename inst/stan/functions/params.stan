/**
 * Parameter Handlers
 *
 * This group of functions handles parameter access, retrieval, and prior
 * specification in the model. Parameters can be either fixed (specified in advance)
 * or variable (estimated during inference).
 */

/**
 * Get a parameter value from either fixed or variable parameters
 *
 * This function retrieves a parameter value based on its ID, checking first if it's
 * a fixed parameter and then if it's a variable parameter.
 *
 * @param id Parameter ID
 * @param params_fixed_lookup Array of fixed parameter lookup indices
 * @param params_variable_lookup Array of variable parameter lookup indices
 * @param params_value Vector of fixed parameter values
 * @param params Vector of variable parameter values
 * @return The parameter value (scalar)
 *
 * @ingroup parameter_handlers
 */
real get_param(int id,
               array[] int params_fixed_lookup,
               array[] int params_variable_lookup,
               vector params_value, vector params) {
  if (id == 0) {
    return 0; // parameter not used
  } else if (params_fixed_lookup[id]) {
    return params_value[params_fixed_lookup[id]];
  } else {
    return params[params_variable_lookup[id]];
  }
}

/**
 * Get a parameter value from either fixed or variable parameters (matrix version)
 *
 * This function is an overloaded version of get_param that works with a matrix of
 * parameter values, returning a vector of parameter values for multiple samples.
 *
 * @param id Parameter ID
 * @param params_fixed_lookup Array of fixed parameter lookup indices
 * @param params_variable_lookup Array of variable parameter lookup indices
 * @param params_value Vector of fixed parameter values
 * @param params Matrix of variable parameter values (rows are samples)
 * @return A vector of parameter values across samples
 *
 * @ingroup parameter_handlers
 */
vector get_param(int id,
                 array[] int params_fixed_lookup,
                 array[] int params_variable_lookup,
                 vector params_value, matrix params) {
  int n_samples = rows(params);
  if (id == 0) {
    return rep_vector(0, n_samples) ; // parameter not used
  } else if (params_fixed_lookup[id]) {
    return rep_vector(params_value[params_fixed_lookup[id]], n_samples);
  } else {
    return params[, params_variable_lookup[id]];
  }
}

/**
 * Get the values of all parameters, fixed or estimated
 *
 * @param params_fixed_lookup Array of fixed parameter lookup indices
 * @param params_variable_lookup Array of variable parameter lookup indices
 * @param params_value Vector of fixed parameter values
 * @param params Vector of variable parameter values
 * @return A vector with the value of each parameter, indexed by parameter ID
 *
 * @ingroup parameter_handlers
 */
vector get_all_params(array[] int params_fixed_lookup,
                      array[] int params_variable_lookup,
                      vector params_value, vector params) {
  int n = num_elements(params_fixed_lookup);
  vector[n] values;
  for (id in 1:n) {
    values[id] = get_param(
      id, params_fixed_lookup, params_variable_lookup, params_value, params
    );
  }
  return values;
}

/**
 * Get a parameter value from the values of all parameters
 *
 * @param id Parameter ID, 0 if the parameter is not used
 * @param values Values of all parameters (see `get_all_params()`)
 * @return The parameter value, or 0 if `id` is 0
 *
 * @ingroup parameter_handlers
 */
real get_param(int id, vector values) {
  return id == 0 ? 0 : values[id];
}

/**
 * Apply a truncated prior to a value
 *
 * Adds the log density of the chosen distribution, truncated to `[lb, ub]`,
 * to the target.
 *
 * @param value Value to apply the prior to (sampled parameter or derived
 *   quantity).
 * @param dist Prior distribution type (0: lognormal, 1: gamma, 2: normal).
 * @param p1 First distribution parameter.
 * @param p2 Second distribution parameter.
 * @param lb Lower bound of the parameter's support.
 * @param ub Upper bound of the parameter's support.
 *
 * @ingroup parameter_handlers
 */
void apply_prior_lp(real value, int dist,
                    real p1, real p2,
                    real lb, real ub) {
  if (dist == 0) {
    value ~ lognormal(p1, p2) T[lb, ub];
  } else if (dist == 1) {
    value ~ gamma(p1, p2) T[lb, ub];
  } else if (dist == 2) {
    value ~ normal(p1, p2) T[lb, ub];
  } else {
    reject("dist must be 0, 1 or 2; found dist = ", dist);
  }
}

/**
 * Map unbounded parameters to their bounds
 *
 * The link is the logit for two finite bounds, the log distance from the bound
 * for one, and the identity for none.
 *
 * @param raw Vector of unbounded parameters
 * @param lb Vector of lower bounds
 * @param ub Vector of upper bounds
 * @param loc Vector of prior locations on the link scale
 * @param scale Vector of prior scales on the link scale
 * @return Vector of parameter values within their bounds
 *
 * @ingroup parameter_handlers
 */
vector params_to_bounds(vector raw, vector lb, vector ub, vector loc,
                        vector scale) {
  int n = num_elements(raw);
  vector[n] out;
  for (id in 1:n) {
    real u = loc[id] + scale[id] * raw[id];
    if (!is_inf(lb[id]) && !is_inf(ub[id])) {
      out[id] = lb[id] + (ub[id] - lb[id]) * inv_logit(u);
    } else if (!is_inf(lb[id])) {
      out[id] = lb[id] + exp(u);
    } else if (!is_inf(ub[id])) {
      out[id] = ub[id] - exp(u);
    } else {
      out[id] = u;
    }
  }
  return out;
}

/**
 * Apply a prior to a sampled parameter
 *
 * The prior is not truncated: the parameter is bounded through
 * `params_to_bounds()`, and with fixed prior parameters the truncation term is
 * constant.
 *
 * @param value Sampled parameter value.
 * @param dist Prior distribution type (0: lognormal, 1: gamma, 2: normal).
 * @param p1 First distribution parameter.
 * @param p2 Second distribution parameter.
 *
 * @ingroup parameter_handlers
 */
void prior_lp(real value, int dist, real p1, real p2) {
  if (dist == 0) {
    value ~ lognormal(p1, p2);
  } else if (dist == 1) {
    value ~ gamma(p1, p2);
  } else if (dist == 2) {
    value ~ normal(p1, p2);
  } else {
    reject("dist must be 0, 1 or 2; found dist = ", dist);
  }
}

/**
 * Update log density for parameter priors
 *
 * Adds the log density contributions from parameter priors to the target,
 * along with the log Jacobian of `params_to_bounds()`.
 *
 * @param params Vector of parameter values
 * @param prior_dist Array of prior distribution types (0: lognormal, 1: gamma, 2: normal)
 * @param prior_dist_params Vector of prior distribution parameters
 * @param lb Vector of lower bounds
 * @param ub Vector of upper bounds
 *
 * @ingroup parameter_handlers
 */
void params_lp(vector params, array[] int prior_dist,
               vector prior_dist_params, vector lb, vector ub) {
  params_lp(
    params, prior_dist, prior_dist_params, lb, ub,
    rep_array(0, num_elements(params))
  );
}

/**
 * Update log density for parameter priors, skipping initial-value state levels
 *
 * Skips the priors of the parameters flagged in
 * `params_skip_state_init_prior`, the levels of states with their prior on the
 * initial value. The log Jacobian of `params_to_bounds()` is added for all
 * parameters.
 *
 * @param params Vector of parameter values
 * @param prior_dist Array of prior distribution types
 * @param prior_dist_params Vector of prior distribution parameters
 * @param lb Vector of lower bounds
 * @param ub Vector of upper bounds, as given to `params_to_bounds()`
 * @param params_skip_state_init_prior Array, 1 to skip the prior of a
 *   parameter
 *
 * @ingroup parameter_handlers
 */
void params_lp(vector params, array[] int prior_dist,
               vector prior_dist_params, vector lb, vector ub,
               array[] int params_skip_state_init_prior) {
  for (id in 1:num_elements(params)) {
    if (!params_skip_state_init_prior[id]) {
      prior_lp(
        params[id], prior_dist[id],
        prior_dist_params[2 * id - 1], prior_dist_params[2 * id]
      );
    }
    if (!is_inf(lb[id])) {
      target += log(params[id] - lb[id]);
    }
    if (!is_inf(ub[id])) {
      target += log(ub[id] - params[id]);
    }
  }
}
