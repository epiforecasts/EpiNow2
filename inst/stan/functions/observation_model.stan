/**
 * Values of a parameter at each of `n` time points
 *
 * A trajectory is cut after `n` time points or, if shorter, holds its last
 * value, as a state does after its free window; a single value is repeated.
 *
 * @param x Values of a parameter (see `get_param_values()`)
 * @param n Number of time points
 * @return A vector of length `n`
 *
 * @ingroup observation_model
 */
vector broadcast(vector x, int n) {
  int len = num_elements(x);
  if (len >= n) {
    return head(x, n);
  }
  return append_row(x, rep_vector(x[len], n - len));
}

/**
 * Apply day of the week effect to reports
 *
 * This function applies a day of the week effect to a vector of reports.
 *
 * @param reports Vector of reports to be adjusted.
 * @param day_of_week Array of integers representing the day of the week for
 * each report.
 * @param effect Vector of day of week effects.
 *
 * @return A vector of reports adjusted for day of the week effects.
 *
 * @par Example
 * For `reports = {100, 100}`, `day_of_week = {1, 6}` and
 * `effect = {0.8, 0.9, 1.0, 1.0, 1.0, 1.1, 1.2}` (a week's worth of
 * relative effects, mean 1), scaling by `wl = 7` gives
 * `{100 * 0.8 * 7, 100 * 1.1 * 7} = {560, 770}`.
 *
 * @ingroup observation_model
 */
vector day_of_week_effect(vector reports, array[] int day_of_week,
                          vector effect) {
  int wl = num_elements(effect);
  vector[wl] scaled_effect = wl * effect;
  return reports .* scaled_effect[day_of_week];
}

/**
 * Scale observations by fraction reported
 *
 * This function scales a vector of reports by a fraction observed.
 *
 * @param reports Vector of reports to be scaled.
 * @param fraction_observed Fraction observed at each time point of
 * `reports`, or a single value for all of them (see `get_param_values()`).
 *
 * @return A vector of scaled reports.
 *
 * @par Example
 * `scale_obs({100, 200, 300}, {0.4, 0.4, 0.5})` returns `{40, 80, 150}`.
 *
 * @ingroup observation_model
 */
vector scale_obs(vector reports, vector fraction_observed) {
  return reports .* broadcast(fraction_observed, num_elements(reports));
}

/**
 * Truncate observed data by a truncation distribution
 *
 * This function truncates a vector of reports based on a truncation
 * distribution.
 *
 * @param reports Vector of reports to be truncated.
 * @param trunc_rev_cmf Vector representing the reverse cumulative mass function
 * of the truncation distribution.
 * @param reconstruct Integer flag indicating whether to reconstruct (1) or
 * truncate (0) the data.
 *
 * @return A vector of truncated reports.
 *
 * @par Example
 * `truncate_obs({100, 100, 100, 100}, {1.0, 0.9, 0.7, 0.4}, reconstruct = 0)`
 * multiplies each entry by the matching truncation fraction, returning
 * `{100, 90, 70, 40}`. Calling `truncate_obs()` again on that result with
 * `reconstruct = 1` divides by the same fractions, recovering
 * `{100, 100, 100, 100}`.
 *
 * @ingroup observation_model
 */
vector truncate_obs(vector reports, vector trunc_rev_cmf, int reconstruct) {
  int t = num_elements(reports);
  int trunc_max = num_elements(trunc_rev_cmf);
  vector[t] trunc_reports = reports;
  // Calculate cmf of truncation delay
  int joint_max = min(t, trunc_max);
  int first_t = t - joint_max + 1;
  int first_trunc = trunc_max - joint_max + 1;

  // Apply cdf of truncation delay to truncation max last entries in reports
  if (reconstruct) {
    trunc_reports[first_t:t] ./= trunc_rev_cmf[first_trunc:trunc_max];
  } else {
    trunc_reports[first_t:t] .*= trunc_rev_cmf[first_trunc:trunc_max];
  }
  return(trunc_reports);
}

/**
 * Update log density for truncation distribution priors
 *
 * This function updates the log density for truncation distribution priors.
 *
 * @param truncation_mean Array of real values for truncation mean.
 * @param truncation_sd Array of real values for truncation standard deviation.
 * @param trunc_mean_mean Array of real values for mean of truncation mean
 * prior.
 * @param trunc_mean_sd Array of real values for standard deviation of
 * truncation mean prior.
 * @param trunc_sd_mean Array of real values for mean of truncation standard
 * deviation prior.
 * @param trunc_sd_sd Array of real values for standard deviation of truncation
 * standard deviation prior.
 *
 * @ingroup observation_model
 */
void truncation_lp(array[] real truncation_mean, array[] real truncation_sd,
                   array[] real trunc_mean_mean, array[] real trunc_mean_sd,
                   array[] real trunc_sd_mean, array[] real trunc_sd_sd) {
  int truncation = num_elements(truncation_mean);
  if (truncation) {
    if (trunc_mean_sd[1] > 0) {
      // uncertain mean
      truncation_mean ~ normal(trunc_mean_mean, trunc_mean_sd);
    }
    if (trunc_sd_sd[1] > 0) {
      // uncertain sd
      truncation_sd ~ normal(trunc_sd_mean, trunc_sd_sd);
    }
  }
}

/**
 * Negative binomial overdispersion for the reporting model
 *
 * Converts the reporting overdispersion parameter into the `phi` of the
 * negative binomial. When no overdispersion is modelled a large value is
 * returned so the negative binomial behaves like a Poisson.
 *
 * @param reporting_overdispersion Vector of reporting overdispersion at each
 * time point.
 * @param model_type Integer indicating the model type (0 for Poisson, >0 for
 * Negative Binomial).
 *
 * @return The negative binomial overdispersion `phi` at each time point.
 *
 * @par Example
 * `reporting_phi({0.2, 0.5}, 1)` returns `{1 / 0.2^2, 1 / 0.5^2} = {25, 4}`,
 * while `reporting_phi({0.2, 0.5}, 0)` ignores the overdispersion and returns
 * `{1e5, 1e5}`.
 *
 * @ingroup observation_model
 */
vector reporting_phi(vector reporting_overdispersion, int model_type) {
  return model_type
    ? inv_square(reporting_overdispersion)
    : rep_vector(1e5, num_elements(reporting_overdispersion));
}

/**
 * Update log density for reported cases
 *
 * This function updates the log density for reported cases based on the
 * specified model type.
 *
 * @param cases Array of integer observed cases.
 * @param case_times Array of integer time indices for observed cases.
 * @param reports Vector of expected reports.
 * @param reporting_overdispersion Reporting overdispersion at each time point
 * of `reports`, or a single value for all of them (see `get_param_values()`).
 * @param model_type Integer indicating the model type (0 for Poisson, >0 for
 * Negative Binomial).
 * @param weight Real value for weighting the log density contribution.
 *
 * @ingroup observation_model
 */
void report_lp(array[] int cases, array[] int case_times, vector reports,
               vector reporting_overdispersion, int model_type, real weight) {
  int n = num_elements(case_times); // number of observations
  vector[n] obs_reports = reports[case_times]; // reports at observation time
  if (model_type && num_elements(reporting_overdispersion) == 1) {
    real phi = reporting_phi(reporting_overdispersion, model_type)[1];
    if (weight == 1) {
      cases ~ neg_binomial_2(obs_reports, phi);
    } else {
      target += neg_binomial_2_lpmf(cases | obs_reports, phi) * weight;
    }
  } else if (model_type) {
    vector[n] phi = reporting_phi(
      reporting_overdispersion[case_times], model_type
    );
    if (weight == 1) {
      cases ~ neg_binomial_2(obs_reports, phi);
    } else {
      target += neg_binomial_2_lpmf(
        cases | obs_reports, phi
      ) * weight;
    }
  } else {
    if (weight == 1) {
      cases ~ poisson(obs_reports);
    } else {
      target += poisson_lpmf(cases | obs_reports) * weight;
    }
  }
}

/**
 * Accumulate reports according to a binary flag at each time point
 *
 * This function accumulates reports according to a binary flag at each time
 * point.
 *
 * @param reports Vector of expected reports.
 * @param accumulate Array of integers indicating, for each time point, whether
 * to accumulate or not.
 *
 * @return A vector of accumulated reports.
 *
 * @par Example
 * For `reports = {10, 12, 8, 15, 20}` and `accumulate = {0, 1, 0, 0}`, index 2
 * is not separately observed, so its value is rolled forward into index 3
 * (`8 + 12 = 20`), giving `{10, 12, 20, 15, 20}`. This models, for example, a
 * day whose cases are only reported together with the following day's.
 *
 * @ingroup observation_model
 */
vector accumulate_reports(vector reports, array[] int accumulate) {
  int ot_h = num_elements(reports); // number of reporting time points modelled
  vector[ot_h] accumulated_reports = reports;
  for (i in 1:(ot_h - 1)) {
    if (accumulate[i]) { // first observation gets ignored when accumulating
      accumulated_reports[i + 1] += accumulated_reports[i];
    }
  }
  return accumulated_reports;
}

/**
 * Calculate log likelihood for reported cases
 *
 * This function calculates the log likelihood for reported cases based on the
 * specified model type.
 *
 * @param cases Array of integer observed cases.
 * @param reports Vector of expected reports.
 * @param reporting_overdispersion Reporting overdispersion at each time point
 * of `reports`, or a single value for all of them.
 * @param model_type Integer indicating the model type (0 for Poisson, >0 for
 * Negative Binomial).
 * @param weight Real value for weighting the log likelihood contribution.
 *
 * @return A vector of log likelihoods for each time point.
 *
 * @ingroup observation_model
 */
vector report_log_lik(array[] int cases, vector reports,
                      vector reporting_overdispersion, int model_type,
                      real weight) {
  int t = num_elements(reports);
  vector[t] log_lik;

  // defer to poisson if phi is large, to avoid overflow
  if (model_type == 0) {
    for (i in 1:t) {
      log_lik[i] = poisson_lpmf(cases[i] | reports[i]) * weight;
    }
  } else {
    vector[t] phi = broadcast(
      reporting_phi(reporting_overdispersion, model_type), t
    );
    for (i in 1:t) {
      log_lik[i] = neg_binomial_2_lpmf(
        cases[i] | reports[i], phi[i]
      ) * weight;
    }
  }
  return(log_lik);
}


/**
 * Custom safe version of the negative binomial sampler
 *
 * This function generates random samples of the negative binomial distribution
 * whilst avoiding numerical overflows. In particular:
 * - if the mu parameter is very small it always returns 0
 * - if the phi parameter is large it returns a sample from a Poisosn
 *   distribution
 * - if the gamma rate of the gamma-Poisson mixture used for simulating from the
 *   distribution is very large, it returns 1e8
 * - in all other cases it returns a sample from the negative binomial
 *   distribution
 *
 * @param mu Real value for mean mu.
 * @param phi Real value for phi.
 *
 * @return A random sample
 *
 * @ingroup handlers_and_helpers
 */
int neg_binomial_2_safe_rng(real mu, real phi) {
  if (mu < 1e-8) {
    return(0);
  } else if (phi > 1e4) {
    return(poisson_rng(mu > 1e8 ? 1e8 : mu));
  } else {
    real gamma_rate = gamma_rng(phi, phi / mu);
    return(poisson_rng(gamma_rate > 1e8 ? 1e8 : gamma_rate));
  }
}

/**
 * Generate random samples of reported cases
 *
 * This function generates random samples of reported cases based on the
 * specified model type.
 *
 * @param reports Vector of expected reports.
 * @param reporting_overdispersion Reporting overdispersion at each time point
 * of `reports`, or a single value for all of them.
 * @param model_type Integer indicating the model type (0 for Poisson, >0 for
 * Negative Binomial).
 *
 * @return An array of integer sampled reports.
 *
 * @ingroup observation_model
 */
array[] int report_rng(vector reports, vector reporting_overdispersion,
                       int model_type) {
  int t = num_elements(reports);
  array[t] int sampled_reports;
  vector[t] phi = broadcast(
    reporting_phi(reporting_overdispersion, model_type), t
  );

  for (s in 1:t) {
    sampled_reports[s] = neg_binomial_2_safe_rng(reports[s], phi[s]);
  }
  return(sampled_reports);
}
