// Latent infections follow from Rt through the renewal equation or, in
// back-calculation, from reported cases shifted back in time and scaled by a
// time-varying factor. Expected reports are the infections convolved with the
// reporting delay, adjusted for the day of the week, scaled by the fraction
// observed, truncated near the present and compared with the data in the
// likelihood. Rt or the scaling, and optionally the fraction observed and
// the reporting overdispersion, vary over time as states (see
// functions/state.stan).
functions {
#include functions/primarycensored.stan
#include functions/convolve.stan
#include functions/pmfs.stan
#include functions/delays.stan
#include functions/gaussian_process.stan
#include functions/state.stan
#include functions/rt.stan
#include functions/infections.stan
#include functions/observation_model.stan
#include functions/generated_quantities.stan
#include functions/params.stan
#include functions/state_lp.stan
}

data {
#include data/observations.stan
#include data/delays.stan
#include data/rt.stan
#include data/backcalc.stan
#include data/observation_model.stan
#include data/params.stan
#include data/estimate_infections_params.stan
#include data/states.stan
#include data/random_walk.stan
#include data/gaussian_process.stan
}

transformed data {
  // observations
  int ot = t - seeding_time - horizon;  // observed time
  int ot_h = ot + horizon;  // observed time + forecast horizon

  array[delay_types] int delay_type_max;
  profile("assign max") {
    delay_type_max = get_delay_type_max(
      delay_types, delay_types_p, delay_types_id,
      delay_types_groups, delay_max, delay_np_pmf_groups
    );
  }

  int n_params = n_params_fixed + n_params_variable;

  // initial infections scaling (on the log scale)
  real initial_infections_guess;
  if (num_elements(cases) > 0) {
    initial_infections_guess = fmax(
      0,
      log(mean(head(cases, num_elements(cases) > 7 ? 7 : num_elements(cases))))
    );
  } else {
    initial_infections_guess = 0;
  }

  // time-varying states: offsets, centring weights and Gaussian process bases
  array[n_states] int state_offset = ragged_offsets(state_length);
  vector[sum(state_seg_n)] state_seg_weight = centring_weights(
    state_length, state_n_centre, state_seg_n, state_seg
  );
  array[n_gp_components] int gp_n_coef = gp_coefficients(gp_kernel, gp_M);
  matrix[sum(gp_n_free), sum(gp_n_coef)] gp_basis = build_gp_basis(
    gp_n_free, gp_diff, gp_n_coef, gp_M, gp_boundary_scale, gp_kernel, gp_w0
  );
  vector[n_params_variable] params_declared_upper = state_level_upper(
    params_upper, state_prior_on, state_param_id, params_variable_lookup
  );
  // observation parameters with a state vary over the reporting window
  int fraction_observed_varies = has_state(
    param_id_fraction_observed, state_param_id
  );
  int overdispersion_varies = has_state(
    param_id_reporting_overdispersion, state_param_id
  );
}

parameters {
  vector<lower = params_lower, upper = params_declared_upper>[
    n_params_variable
  ] params;
  array[estimate_r] real initial_infections;    // seed infections
  // delay parameters
  vector<lower = delay_params_lower>[delay_params_length] delay_params;
  // raw gamma values for estimated nonparametric delay PMFs;
  // normalised within each ragged segment to give a Dirichlet draw
  vector<lower = 0>[delay_np_est_length] delay_np_est_raw;
  simplex[week_effect] day_of_week_simplex; // day of week reporting effect
  // state components, stacked; their hyperparameters are in `params`
  vector[n_rw_knots] state_rw_steps; // random walk steps
  vector[sum(gp_n_coef)] state_gp_eta; // GP basis coefficients
}

transformed parameters {
  // combined fixed + estimated nonparametric delay PMF
  vector[delay_np_pmf_length] delay_np_pmf_use = combine_np_pmf(
    delay_np_pmf, delay_n_np_est, delay_np_est_groups,
    delay_np_est_pos, delay_np_est_raw
  );

  vector<lower = 0>[estimate_r > 0 ? ot_h : 0] R; // reproduction number
  vector[t] infections; // latent infections
  vector[ot_h] reports; // estimated reported cases
  vector[ot] obs_reports; // observed estimated reported cases
  vector[estimate_r * (delay_type_max[delay_id_generation_time] + 1)]
    gt_rev_pmf;

  // log scaling of the shifted reported cases in the back-calculation model
  vector[estimate_r ? 0 : t] noise;
  vector[n_states] state_init; // initial value of each state
  // observation parameters over the reporting window, if they vary over time
  vector[fraction_observed_varies ? ot_h : 0] fraction_observed;
  vector[overdispersion_varies ? ot_h : 0] reporting_overdispersion;

  // a local block, so that the values of all parameters are not saved
  {
    vector[n_params] param_values = get_all_params(
      params_fixed_lookup, params_variable_lookup, params_value, params
    );
    // fraction observed at each time point of the reporting window
    vector[ot_h] frac_obs;

    // time-varying states: Rt, or the scaling of the shifted reported cases,
    // and any observation parameters that vary over time
    profile("states") {
      vector[n_states] state_level = param_values[state_param_id];
      vector[n_rw_knots + n_rw_components] rw_values = rw_levels(
        state_rw_steps, rw_knots_n
      );
      vector[sum(gp_n_free)] gp_values = gp_devs(
        state_gp_eta, param_values[gp_alpha_id], param_values[gp_rho_id],
        gp_basis, gp_n_free, gp_diff, gp_n_coef, gp_M, gp_boundary_scale,
        gp_kernel, gp_nu
      );
      // component values are the random walk levels followed by the Gaussian
      // process deviations, indexed through comp_seg_value; the trajectories
      // of all states are stacked into one vector and sliced out below
      vector[sum(state_length)] states = get_all_states(
        state_level, append_row(rw_values, gp_values), comp_seg_value,
        comp_diff, state_seg_weight, state_length, state_comp_n, state_seg_n,
        state_seg, state_link
      );
      state_init = state_initial_values(states, state_offset);
      if (estimate_r) {
        // the prior of R applies to R[1] (see state_init_priors_lp)
        R = state_slice(
          param_id_R, ot_h,
          get_param(param_id_R, param_values),
          states, state_param_id, state_offset
        );
      } else {
        // log scaling of the shifted cases, zero without a state
        noise = state_slice(
          param_id_I, t, 0, states, state_param_id, state_offset
        );
      }
      frac_obs = state_slice(
        param_id_fraction_observed, ot_h,
        get_param(param_id_fraction_observed, param_values),
        states, state_param_id, state_offset
      );
      if (fraction_observed_varies) {
        fraction_observed = frac_obs;
      }
      if (overdispersion_varies) {
        reporting_overdispersion = state_slice(
          param_id_reporting_overdispersion, ot_h, 0, states, state_param_id,
          state_offset
        );
      }
    }

    // Estimate latent infections
    if (estimate_r) {
      profile("gt") {
        gt_rev_pmf = get_delay_rev_pmf(
          delay_id_generation_time,
          delay_type_max[delay_id_generation_time] + 1, delay_types_p,
          delay_types_id, delay_types_groups, delay_max, delay_np_pmf_use,
          delay_np_pmf_groups, delay_params, delay_params_groups, delay_dist,
          1, 1, 0
        );
      }
      profile("infections") {
        real pop = get_param(param_id_pop, param_values);
        infections = generate_infections(
          R, seeding_time, gt_rev_pmf, initial_infections, pop, use_pop,
          pop_floor, future_time, obs_scale, frac_obs[1], 1
        );
      }
    } else {
      // via deconvolution
      profile("infections") {
        infections = deconvolve_infections(
          shifted_cases, noise, param_id_I == 0, backcalc_prior
        );
      }
    }

    // convolve from latent infections to mean of observations
    if (delay_id_reporting) {
      vector[delay_type_max[delay_id_reporting] + 1] reporting_rev_pmf;
      profile("delays") {
        reporting_rev_pmf = get_delay_rev_pmf(
          delay_id_reporting, delay_type_max[delay_id_reporting] + 1,
          delay_types_p, delay_types_id, delay_types_groups, delay_max,
          delay_np_pmf_use, delay_np_pmf_groups, delay_params,
          delay_params_groups, delay_dist, 0, 1, 0
        );
      }
      profile("reports") {
        reports = convolve_to_report(
          infections, reporting_rev_pmf, seeding_time
        );
      }
    } else {
      reports = infections[(seeding_time + 1):t];
    }

    // weekly reporting effect
    if (week_effect > 1) {
      profile("day of the week") {
        reports = day_of_week_effect(reports, day_of_week, day_of_week_simplex);
      }
    }

    // scaling of reported cases by fraction observed
    if (obs_scale) {
      profile("scale") {
        reports = scale_obs(reports, frac_obs);
      }
    }

    // truncate near time cases to observed reports
    if (delay_id_truncation) {
      vector[delay_type_max[delay_id_truncation] + 1] trunc_rev_cmf;
      profile("truncation") {
        trunc_rev_cmf = get_delay_rev_pmf(
          delay_id_truncation, delay_type_max[delay_id_truncation] + 1,
          delay_types_p, delay_types_id, delay_types_groups, delay_max,
          delay_np_pmf_use, delay_np_pmf_groups, delay_params,
          delay_params_groups, delay_dist, 0, 1, 1
        );
      }
      profile("truncate") {
        obs_reports = truncate_obs(reports[1:ot], trunc_rev_cmf, 0);
      }
    } else {
      obs_reports = reports[1:ot];
    }

    // accumulate reports
    if (any_accumulate) {
       profile("accumulate") {
         obs_reports = accumulate_reports(obs_reports, accumulate);
      }
    }
  }
}

model {
  vector[n_params] param_values = get_all_params(
    params_fixed_lookup, params_variable_lookup, params_value, params
  );

  // penalized priors for delay distributions
  profile("delays lp") {
    delays_lp(
      delay_params, delay_params_mean, delay_params_sd, delay_params_groups,
      delay_dist, delay_weight
    );
    delays_np_lp(delay_np_est_raw, delay_np_est_alpha);
  }

  // parameter priors
  profile("param lp") {
    params_lp(
      params, prior_dist, prior_dist_params, params_skip_state_init_prior
    );
  }

  profile("state lp") {
    rw_steps_lp(
      state_rw_steps,
      param_values[rw_sd_id], rw_knots_n
    );
    gaussian_process_lp(state_gp_eta);
    state_init_priors_lp(
      state_init, param_values[state_param_id], state_prior_on, state_param_id, state_link, params_variable_lookup,
      prior_dist, prior_dist_params, params_lower, params_upper
    );
  }

  if (estimate_r) {
    // priors on Rt
    profile("rt lp") {
      rt_lp(initial_infections, cases, initial_infections_guess);
    }
  }

  // observed reports from mean of reports (update likelihood)
  if (likelihood) {
    profile("report lp") {
      vector[overdispersion_varies ? ot : 1] overdispersion =
        overdispersion_varies
        ? reporting_overdispersion[1:ot]
        : rep_vector(
            get_param(param_id_reporting_overdispersion, param_values), 1
          );
      report_lp(
        cases, case_times, obs_reports, overdispersion, model_type, obs_weight
      );
    }
  }
}

generated quantities {
  array[it] int imputed_reports;
  vector[estimate_r > 0 ? 0 : ot_h] gen_R;
  vector[ot_h - 1] r;
  vector[return_likelihood ? ot : 0] log_lik;
  // Adjusted Rt accounting for susceptible depletion (only when use_pop > 0)
  vector[(estimate_r > 0 && use_pop > 0) ? ot_h : 0] R_adj;

  profile("generated quantities") {
    vector[n_params] param_values = get_all_params(
      params_fixed_lookup, params_variable_lookup, params_value, params
    );
    // reporting overdispersion at each time point of the reporting window
    vector[ot_h] overdispersion = overdispersion_varies
      ? reporting_overdispersion
      : rep_vector(
          get_param(param_id_reporting_overdispersion, param_values), ot_h
        );
    {
      vector[delay_type_max[delay_id_generation_time] + 1]
        gt_rev_pmf_for_growth;

      if (estimate_r == 0) {
        // sample generation time
        vector[delay_params_length] delay_params_sample = to_vector(normal_lb_rng(
          delay_params_mean, delay_params_sd, delay_params_lower
        ));
        vector[delay_type_max[delay_id_generation_time] + 1] sampled_gt_rev_pmf =
          get_delay_rev_pmf(
            delay_id_generation_time,
            delay_type_max[delay_id_generation_time] + 1, delay_types_p,
            delay_types_id, delay_types_groups, delay_max, delay_np_pmf_use,
            delay_np_pmf_groups, delay_params_sample, delay_params_groups,
            delay_dist, 1, 1, 0
          );
        gt_rev_pmf_for_growth = sampled_gt_rev_pmf;
        // calculate Rt using infections and generation time
        gen_R = calculate_Rt(
          infections, seeding_time, sampled_gt_rev_pmf, rt_half_window
        );
      } else {
        gt_rev_pmf_for_growth = gt_rev_pmf;
      }
  
      // estimate growth from infections
      r = calculate_growth(
        infections, seeding_time, gt_rev_pmf_for_growth, growth_method
        );

      // Calculate adjusted Rt when population adjustment is enabled
      // R_adj = infections / infectiousness (back-calculated from adjusted infections)
      if (estimate_r > 0 && use_pop > 0) {
        R_adj = calculate_Rt(infections, seeding_time, gt_rev_pmf, 0);
      }
    }

    // simulate reported cases
    if (any_accumulate) {
      vector[ot_h] accumulated_reports =
        accumulate_reports(reports, accumulate);
      imputed_reports = report_rng(
        accumulated_reports[imputed_times], overdispersion[imputed_times],
        model_type
      );
    } else {
      imputed_reports = report_rng(
        reports[imputed_times], overdispersion[imputed_times], model_type
      );
    }

    // log likelihood of model
    if (return_likelihood) {
      log_lik = report_log_lik(
        cases, obs_reports[case_times], overdispersion[case_times], model_type,
        obs_weight
      );
    }
  }
}
