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
}

data {
  // dimensions
  int n; // number of samples
  int t; // unobserved time
  int seeding_time; // time period used for seeding and not observed
  int future_time; // fixed future time
  // Rt
#include data/simulation_rt.stan
  // delay from infection to report
#include data/simulation_delays.stan
  // observation model
#include data/simulation_observation_model.stan
  // parameters
#include data/params.stan
#include data/estimate_infections_params.stan
  matrix[n, n_params_variable] params; // parameters
  // trajectories of the parameters that vary over time, stacked
  int<lower = 0> n_states;
  array[n_states] int<lower = 1> state_param_id;
  array[n_states] int<lower = 1> state_length;
  matrix[n, sum(state_length)] states;
}

transformed data {
  array[delay_types] int delay_type_max = get_delay_type_max(
    delay_types, delay_types_p, delay_types_id,
    delay_types_groups, delay_max, delay_np_pmf_groups
  );
  int n_params = n_params_fixed + n_params_variable;
  array[n_states] int state_offset = ragged_offsets(state_length);
}

generated quantities {
  // generated quantities
  matrix[n, t] infections; //latent infections
  matrix[n, t - seeding_time] reports; // observed cases
  array[n, t - seeding_time] int imputed_reports;
  matrix[n, t - seeding_time - 1] r;
  {
    for (i in 1:n) {
      vector[n_params] param_values = get_all_params(
        params_fixed_lookup, params_variable_lookup, params_value,
        to_vector(params[i])
      );
      vector[sum(state_length)] sample_states = to_vector(states[i]);
      vector[t - seeding_time] fraction_observed = broadcast(get_param_values(
        param_id_fraction_observed, param_values, sample_states,
        state_param_id, state_offset, state_length
      ), t - seeding_time);
      real pop = get_param_values(
        param_id_pop, param_values, sample_states, state_param_id,
        state_offset, state_length
      )[1];

      // generate infections from Rt trace
      vector[delay_type_max[delay_id_generation_time] + 1] gt_rev_pmf;
        gt_rev_pmf = get_delay_rev_pmf(
        delay_id_generation_time, delay_type_max[delay_id_generation_time] + 1,
        delay_types_p, delay_types_id, delay_types_groups, delay_max,
        delay_np_pmf, delay_np_pmf_groups, delay_params[i],
        delay_params_groups, delay_dist, 1, 1, 0
      );

      infections[i] = to_row_vector(generate_infections(
        to_vector(R[i]), seeding_time, gt_rev_pmf, initial_infections[i],
        pop, use_pop, pop_floor, future_time, obs_scale, fraction_observed[1],
        initial_as_scale
      ));

      if (delay_id_reporting) {
        vector[delay_type_max[delay_id_reporting] + 1] reporting_rev_pmf =
          get_delay_rev_pmf(
            delay_id_reporting, delay_type_max[delay_id_reporting] + 1,
            delay_types_p, delay_types_id, delay_types_groups, delay_max,
            delay_np_pmf, delay_np_pmf_groups, delay_params[i],
            delay_params_groups, delay_dist, 0, 1, 0
          );
        // convolve from latent infections to mean of observations
        reports[i] = to_row_vector(
          convolve_to_report(
            to_vector(infections[i]), reporting_rev_pmf, seeding_time
          )
        );
      } else {
        reports[i] = to_row_vector(
          infections[i, (seeding_time + 1):t]
        );
      }

      // weekly reporting effect
      if (week_effect > 1) {
        reports[i] = to_row_vector(
          day_of_week_effect(to_vector(reports[i]), day_of_week,
                            to_vector(day_of_week_simplex[i])));
      }
      // truncate near time cases to observed reports
      if (delay_id_truncation) {
        vector[delay_type_max[delay_id_truncation] + 1] trunc_rev_cmf =
          get_delay_rev_pmf(
            delay_id_truncation, delay_type_max[delay_id_truncation] + 1,
            delay_types_p, delay_types_id, delay_types_groups, delay_max,
            delay_np_pmf, delay_np_pmf_groups, delay_params[i],
            delay_params_groups, delay_dist, 0, 1, 1
          );
        reports[i] = to_row_vector(truncate_obs(
          to_vector(reports[i]), trunc_rev_cmf, 0)
        );
      }
      // scale observations
      if (obs_scale) {
        reports[i] = to_row_vector(
          scale_obs(to_vector(reports[i]), fraction_observed)
        );
      }
      // simulate reported cases
      imputed_reports[i] = report_rng(
        to_vector(reports[i]), broadcast(get_param_values(
          param_id_reporting_overdispersion, param_values, sample_states,
          state_param_id, state_offset, state_length
        ), t - seeding_time), model_type
      );
      r[i] = to_row_vector(calculate_growth(
        to_vector(infections[i]), seeding_time, gt_rev_pmf, growth_method
        ));
    }
  }
}
