functions {
#include functions/primarycensored.stan
#include functions/convolve.stan
#include functions/pmfs.stan
#include functions/observation_model.stan
#include functions/delays.stan
#include functions/params.stan
}

data {
  int t;
  int obs_sets;
  array[t, obs_sets] int obs;
  array[obs_sets] int obs_dist;
  int model_type; // 0 = Poisson, 1 = NegBin
  int likelihood; // 1 = include obs likelihood, 0 = priors only
  int return_likelihood; // 1 = return per-cell log_lik
#include data/delays.stan
#include data/params.stan
  int<lower = 0> param_id_reporting_overdispersion;
  int<lower = 0> param_id_sigma;
}

transformed data{
  int delay_id_truncation = 1;
  array[obs_sets] int<lower = 1> end_t;
  array[obs_sets] int<lower = 1> start_t;

  array[delay_types] int delay_type_max;
  delay_type_max = get_delay_type_max(
    delay_types, delay_types_p, delay_types_id,
    delay_types_groups, delay_max, delay_np_pmf_groups
  );

  for (i in 1:obs_sets) {
    end_t[i] = t - obs_dist[i];
    start_t[i] = max(1, end_t[i] - delay_type_max[delay_id_truncation]);
  }
  // ragged cell boundaries: set i owns obs_group[i]:(obs_group[i + 1] - 1)
  array[obs_sets + 1] int obs_group;
  obs_group[1] = 1;
  for (i in 1:obs_sets) {
    obs_group[i + 1] = obs_group[i] + (end_t[i] - start_t[i] + 1);
  }
  int n_obs_cells = obs_group[obs_sets] - 1;        // sets 1..(obs_sets - 1)
  int n_recon_cells = obs_group[obs_sets + 1] - 1;  // all sets
  array[delay_type_max[delay_id_truncation] + 1] int case_times =
    linspaced_int_array(
      delay_type_max[delay_id_truncation] + 1,
      1, delay_type_max[delay_id_truncation] + 1
    );
}

parameters {
  vector<lower = delay_params_lower>[delay_params_length] delay_params;
  // raw gamma values for estimated nonparametric delay PMFs;
  // normalised within each ragged segment to give a Dirichlet draw
  vector<lower = 0>[delay_np_est_length] delay_np_est_raw;
  vector<lower = params_lower, upper = params_upper>[n_params_variable] params;
}

transformed parameters {
  // combined fixed + estimated nonparametric delay PMF
  vector[delay_np_pmf_length] delay_np_pmf_use = combine_np_pmf(
    delay_np_pmf, delay_n_np_est, delay_np_est_groups,
    delay_np_est_pos, delay_np_est_raw
  );

  vector[n_obs_cells] trunc_obs;  // ragged: sets 1..(obs_sets - 1)
  vector[delay_type_max[delay_id_truncation] + 1] trunc_rev_cmf =
    get_delay_rev_pmf(
      delay_id_truncation, delay_type_max[delay_id_truncation] + 1,
      delay_types_p, delay_types_id, delay_types_groups, delay_max,
      delay_np_pmf_use, delay_np_pmf_groups, delay_params, delay_params_groups,
      delay_dist, 0, 1, 1
    );
  {
    real sigma = get_param(
      param_id_sigma, params_fixed_lookup, params_variable_lookup,
      params_value, params
    );
    vector[t] last_obs;
    // reconstruct latest data without truncation
    last_obs = truncate_obs(to_vector(obs[, obs_sets]), trunc_rev_cmf, 1);
    // apply truncation to latest dataset to map back to previous data sets and
    // add noise term
    for (i in 1:(obs_sets - 1)) {
      trunc_obs[obs_group[i]:(obs_group[i + 1] - 1)] =
        truncate_obs(last_obs[start_t[i]:end_t[i]], trunc_rev_cmf, 0) + sigma;
    }
  }
}

model {
  // priors for the truncation distribution
  delays_lp(
    delay_params, delay_params_mean, delay_params_sd, delay_params_groups,
    delay_dist, delay_weight
  );
  delays_np_lp(delay_np_est_raw, delay_np_est_alpha);

  // priors for params (reporting_overdispersion, sigma)
  params_lp(params, prior_dist, prior_dist_params);

  // log density of truncated latest data vs that observed
  if (likelihood) {
    real reporting_overdispersion = get_param(
      param_id_reporting_overdispersion,
      params_fixed_lookup, params_variable_lookup, params_value, params
    );
    for (i in 1:(obs_sets - 1)) {
      int n_t = end_t[i] - start_t[i] + 1;
      report_lp(
        obs[start_t[i]:(start_t[i] + n_t - 1), i],
        segment(case_times, 1, n_t),
        trunc_obs[obs_group[i]:(obs_group[i + 1] - 1)],
        rep_vector(reporting_overdispersion, obs_group[i + 1] - obs_group[i]),
        model_type, 1
      );
    }
  }
}

generated quantities {
  vector[n_recon_cells] recon_obs;  // ragged: all sets
  vector[n_obs_cells] gen_obs;      // ragged: sets 1..(obs_sets - 1)
  vector[return_likelihood ? n_obs_cells : 0] log_lik;
  // reconstruct all truncated datasets using posterior of truncation dist
  for (i in 1:obs_sets) {
    recon_obs[obs_group[i]:(obs_group[i + 1] - 1)] = truncate_obs(
      to_vector(obs[start_t[i]:end_t[i], i]), trunc_rev_cmf, 1
    );
  }
  // generate observations for comparing and (optionally) per-cell log lik
  {
    real reporting_overdispersion = get_param(
      param_id_reporting_overdispersion,
      params_fixed_lookup, params_variable_lookup, params_value, params
    );
    int log_lik_idx = 0;
    for (i in 1:(obs_sets - 1)) {
      int n_t = end_t[i] - start_t[i] + 1;
      array[n_t] int sampled = report_rng(
        trunc_obs[obs_group[i]:(obs_group[i + 1] - 1)],
        rep_vector(reporting_overdispersion, obs_group[i + 1] - obs_group[i]),
        model_type
      );
      gen_obs[obs_group[i]:(obs_group[i + 1] - 1)] = to_vector(sampled);
      if (return_likelihood) {
        vector[n_t] cell_log_lik = report_log_lik(
          obs[start_t[i]:(start_t[i] + n_t - 1), i],
          trunc_obs[obs_group[i]:(obs_group[i + 1] - 1)],
          rep_vector(
            reporting_overdispersion, obs_group[i + 1] - obs_group[i]
          ),
          model_type, 1
        );
        log_lik[(log_lik_idx + 1):(log_lik_idx + n_t)] = cell_log_lik;
        log_lik_idx += n_t;
      }
    }
  }
}
