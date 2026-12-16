# Package index

## Estimation + Reporting

Functions that facilitate end-to-end analysis including imputing cases
by infection, estimating Rt and reporting results.

- [`as_forecast_sample(`*`<estimate_infections>`*`)`](https://epiforecasts.io/EpiNow2/dev/reference/as_forecast_sample.md)
  [`as_forecast_sample(`*`<epinow>`*`)`](https://epiforecasts.io/EpiNow2/dev/reference/as_forecast_sample.md)
  [`as_forecast_sample(`*`<forecast_secondary>`*`)`](https://epiforecasts.io/EpiNow2/dev/reference/as_forecast_sample.md)
  [`as_forecast_sample(`*`<estimate_truncation>`*`)`](https://epiforecasts.io/EpiNow2/dev/reference/as_forecast_sample.md)
  **\[experimental\]** :

  Convert EpiNow2 model output to a `forecast_sample` object

- [`epinow()`](https://epiforecasts.io/EpiNow2/dev/reference/epinow.md)
  : Real-time Rt Estimation, Forecasting and Reporting

- [`epinow2_cmdstan_model()`](https://epiforecasts.io/EpiNow2/dev/reference/epinow2_cmdstan_model.md)
  : Load and compile an EpiNow2 cmdstanr model

- [`epinow2_stan_header()`](https://epiforecasts.io/EpiNow2/dev/reference/epinow2_stan_header.md)
  : Path to the C++ header used by the EpiNow2 Stan models

- [`get_parameters.epinowfit()`](https://epiforecasts.io/EpiNow2/dev/reference/get_parameters_methods.md)
  [`get_parameters.estimate_dist()`](https://epiforecasts.io/EpiNow2/dev/reference/get_parameters_methods.md)
  : Extract parameters from EpiNow2 model fits

- [`get_samples()`](https://epiforecasts.io/EpiNow2/dev/reference/get_samples.md)
  : Get posterior samples from a fitted model

- [`print(`*`<epinowfit>`*`)`](https://epiforecasts.io/EpiNow2/dev/reference/print.epinowfit.md)
  : Print information about an object that has resulted from a model
  fit.

- [`regional_epinow()`](https://epiforecasts.io/EpiNow2/dev/reference/regional_epinow.md)
  : Real-time Rt Estimation, Forecasting and Reporting by Region

- [`summary(`*`<epinow>`*`)`](https://epiforecasts.io/EpiNow2/dev/reference/summary.epinow.md)
  : Summary output from epinow

## Estimate, Simulate, and Forecast Parameters

Function to estimate, simulate and forecast parameters of interest.

- [`estimate_infections()`](https://epiforecasts.io/EpiNow2/dev/reference/estimate_infections.md)
  : Estimate Infections, the Time-Varying Reproduction Number and the
  Rate of Growth
- [`forecast_infections()`](https://epiforecasts.io/EpiNow2/dev/reference/forecast_infections.md)
  : Forecast infections from a given fit and trajectory of the
  time-varying reproduction number
- [`estimate_secondary()`](https://epiforecasts.io/EpiNow2/dev/reference/estimate_secondary.md)
  : Estimate a Secondary Observation from a Primary Observation
- [`forecast_secondary()`](https://epiforecasts.io/EpiNow2/dev/reference/forecast_secondary.md)
  : Forecast Secondary Observations Given a Fit from estimate_secondary
- [`estimate_delay()`](https://epiforecasts.io/EpiNow2/dev/reference/estimate_delay.md)
  **\[deprecated\]** : Estimate a Delay Distribution
- [`estimate_dist()`](https://epiforecasts.io/EpiNow2/dev/reference/estimate_dist.md)
  **\[experimental\]** : Estimate a delay distribution using
  primarycensored
- [`estimate_truncation()`](https://epiforecasts.io/EpiNow2/dev/reference/estimate_truncation.md)
  : Estimate truncation of observed data

## Specify Arguments

Functions used by estimate_infections

- [`backcalc_opts()`](https://epiforecasts.io/EpiNow2/dev/reference/backcalc_opts.md)
  : Back Calculation Options
- [`delay_opts()`](https://epiforecasts.io/EpiNow2/dev/reference/delay_opts.md)
  : Delay Distribution Options
- [`filter_opts()`](https://epiforecasts.io/EpiNow2/dev/reference/filter_opts.md)
  : Filter Options for a Target Region
- [`forecast_opts()`](https://epiforecasts.io/EpiNow2/dev/reference/forecast_opts.md)
  : Forecast options
- [`gt_opts()`](https://epiforecasts.io/EpiNow2/dev/reference/generation_time_opts.md)
  [`generation_time_opts()`](https://epiforecasts.io/EpiNow2/dev/reference/generation_time_opts.md)
  : Generation Time Distribution Options
- [`gp_opts()`](https://epiforecasts.io/EpiNow2/dev/reference/gp_opts.md)
  : Approximate Gaussian Process Settings
- [`obs_opts()`](https://epiforecasts.io/EpiNow2/dev/reference/obs_opts.md)
  : Observation Model Options
- [`rt_opts()`](https://epiforecasts.io/EpiNow2/dev/reference/rt_opts.md)
  : Time-Varying Reproduction Number Options
- [`secondary_opts()`](https://epiforecasts.io/EpiNow2/dev/reference/secondary_opts.md)
  : Secondary Reports Options
- [`stan_laplace_opts()`](https://epiforecasts.io/EpiNow2/dev/reference/stan_laplace_opts.md)
  **\[experimental\]** : Stan Laplace algorithm Options
- [`stan_opts()`](https://epiforecasts.io/EpiNow2/dev/reference/stan_opts.md)
  : Stan Options
- [`stan_pathfinder_opts()`](https://epiforecasts.io/EpiNow2/dev/reference/stan_pathfinder_opts.md)
  **\[experimental\]** : Stan pathfinder algorithm Options
- [`stan_sampling_opts()`](https://epiforecasts.io/EpiNow2/dev/reference/stan_sampling_opts.md)
  : Stan Sampling Options
- [`stan_vb_opts()`](https://epiforecasts.io/EpiNow2/dev/reference/stan_vb_opts.md)
  : Stan Variational Bayes Options
- [`trunc_opts()`](https://epiforecasts.io/EpiNow2/dev/reference/trunc_opts.md)
  : Truncation Distribution Options
- [`opts_list()`](https://epiforecasts.io/EpiNow2/dev/reference/opts_list.md)
  : Forecast optiong

## Preprocess Data

Functions used for preprocessing data

- [`fill_missing()`](https://epiforecasts.io/EpiNow2/dev/reference/fill_missing.md)
  : Fill missing data in a data set to prepare it for use within the
  package

- [`add_breakpoints()`](https://epiforecasts.io/EpiNow2/dev/reference/add_breakpoints.md)
  : Add breakpoints to certain dates in a data set.

- [`filter_leading_zeros()`](https://epiforecasts.io/EpiNow2/dev/reference/filter_leading_zeros.md)
  : Filter leading zeros from a data set.

- [`apply_zero_threshold()`](https://epiforecasts.io/EpiNow2/dev/reference/apply_zero_threshold.md)
  :

  Convert zero case counts to `NA` (missing) if the 7-day average is
  above a threshold.

## Regional Analysis

Functions used for summarising across regions (designed for use with
regional_epinow)

- [`regional_summary()`](https://epiforecasts.io/EpiNow2/dev/reference/regional_summary.md)
  : Regional Summary Output
- [`regional_runtimes()`](https://epiforecasts.io/EpiNow2/dev/reference/regional_runtimes.md)
  : Summarise Regional Runtimes
- [`get_regional_results()`](https://epiforecasts.io/EpiNow2/dev/reference/get_regional_results.md)
  : Get Combined Regional Results

## Summarise Results

Functions for summarising results

- [`summary(`*`<epinow>`*`)`](https://epiforecasts.io/EpiNow2/dev/reference/summary.epinow.md)
  : Summary output from epinow
- [`summary(`*`<estimate_dist>`*`)`](https://epiforecasts.io/EpiNow2/dev/reference/summary.estimate_dist.md)
  **\[experimental\]** : Summarise results from estimate_dist
- [`summary(`*`<estimate_infections>`*`)`](https://epiforecasts.io/EpiNow2/dev/reference/summary.estimate_infections.md)
  : Summary output from estimate_infections
- [`summary(`*`<estimate_secondary>`*`)`](https://epiforecasts.io/EpiNow2/dev/reference/summary.estimate_secondary.md)
  : Summarise results from estimate_secondary
- [`summary(`*`<estimate_truncation>`*`)`](https://epiforecasts.io/EpiNow2/dev/reference/summary.estimate_truncation.md)
  : Summarise results from estimate_truncation
- [`summary(`*`<forecast_infections>`*`)`](https://epiforecasts.io/EpiNow2/dev/reference/summary.forecast_infections.md)
  : Summary output from forecast_infections
- [`backcalc_opts()`](https://epiforecasts.io/EpiNow2/dev/reference/backcalc_opts.md)
  : Back Calculation Options
- [`calc_CrI()`](https://epiforecasts.io/EpiNow2/dev/reference/calc_CrI.md)
  : Calculate Credible Interval
- [`calc_CrIs()`](https://epiforecasts.io/EpiNow2/dev/reference/calc_CrIs.md)
  : Calculate Credible Intervals
- [`calc_summary_measures()`](https://epiforecasts.io/EpiNow2/dev/reference/calc_summary_measures.md)
  : Calculate All Summary Measures
- [`calc_summary_stats()`](https://epiforecasts.io/EpiNow2/dev/reference/calc_summary_stats.md)
  : Calculate Summary Statistics
- [`make_conf()`](https://epiforecasts.io/EpiNow2/dev/reference/make_conf.md)
  : Format Credible Intervals
- [`map_prob_change()`](https://epiforecasts.io/EpiNow2/dev/reference/map_prob_change.md)
  : Categorise the Probability of Change for Rt

## Plot Results

Plot generated results

- [`plot(`*`<estimate_infections>`*`)`](https://epiforecasts.io/EpiNow2/dev/reference/plot.estimate_infections.md)
  : Plot method for estimate_infections
- [`plot(`*`<estimate_secondary>`*`)`](https://epiforecasts.io/EpiNow2/dev/reference/plot.estimate_secondary.md)
  : Plot method for estimate_secondary
- [`plot(`*`<estimate_truncation>`*`)`](https://epiforecasts.io/EpiNow2/dev/reference/plot.estimate_truncation.md)
  : Plot method for estimate_truncation
- [`plot(`*`<forecast_infections>`*`)`](https://epiforecasts.io/EpiNow2/dev/reference/plot.forecast_infections.md)
  : Plot method for forecast_infections
- [`plot(`*`<forecast_secondary>`*`)`](https://epiforecasts.io/EpiNow2/dev/reference/plot.forecast_secondary.md)
  : Plot method for forecast_secondary objects
- [`plot_CrIs()`](https://epiforecasts.io/EpiNow2/dev/reference/plot_CrIs.md)
  : Plot EpiNow2 Credible Intervals
- [`plot_estimates()`](https://epiforecasts.io/EpiNow2/dev/reference/plot_estimates.md)
  : Plot Estimates
- [`plot_summary()`](https://epiforecasts.io/EpiNow2/dev/reference/plot_summary.md)
  : Plot a Summary of the Latest Results
- [`report_plots()`](https://epiforecasts.io/EpiNow2/dev/reference/report_plots.md)
  **\[superseded\]** : Report plots

## Report Results

Functions to report results

- [`report_plots()`](https://epiforecasts.io/EpiNow2/dev/reference/report_plots.md)
  **\[superseded\]** : Report plots
- [`report_summary()`](https://epiforecasts.io/EpiNow2/dev/reference/report_summary.md)
  **\[superseded\]** : Provide Summary Statistics for Estimated
  Infections and Rt

## Fit Delay Distributions

Functions to fit delay distributions

- [`bootstrapped_dist_fit()`](https://epiforecasts.io/EpiNow2/dev/reference/bootstrapped_dist_fit.md)
  **\[deprecated\]** : Fit a Subsampled Bootstrap to Integer Values and
  Summarise Distribution Parameters
- [`dist_fit()`](https://epiforecasts.io/EpiNow2/dev/reference/dist_fit.md)
  **\[deprecated\]** : Fit an Integer Adjusted Exponential, Gamma or
  Lognormal distributions

## Simulation

Functions to help with simulating data or mapping to reported cases

- [`simulate_infections()`](https://epiforecasts.io/EpiNow2/dev/reference/simulate_infections.md)
  : Simulate infections using the renewal equation
- [`simulate_secondary()`](https://epiforecasts.io/EpiNow2/dev/reference/simulate_secondary.md)
  : Simulate secondary observations from primary observations
- [`convolve_and_scale()`](https://epiforecasts.io/EpiNow2/dev/reference/convolve_and_scale.md)
  : Convolve and scale a time series

## Data

Package datasets that may be used to parameterise other functions or in
examples

- [`example_generation_time`](https://epiforecasts.io/EpiNow2/dev/reference/example_generation_time.md)
  : Example generation time
- [`example_incubation_period`](https://epiforecasts.io/EpiNow2/dev/reference/example_incubation_period.md)
  : Example incubation period
- [`example_reporting_delay`](https://epiforecasts.io/EpiNow2/dev/reference/example_reporting_delay.md)
  : Example reporting delay
- [`example_confirmed`](https://epiforecasts.io/EpiNow2/dev/reference/example_confirmed.md)
  : Example Confirmed Case Data Set
- [`example_truncated`](https://epiforecasts.io/EpiNow2/dev/reference/example_truncated.md)
  : Example Case Data Set with Truncation

## Data Access

Functions for extracting data from objects or getting data from sources

- [`get_parameters.epinowfit()`](https://epiforecasts.io/EpiNow2/dev/reference/get_parameters_methods.md)
  [`get_parameters.estimate_dist()`](https://epiforecasts.io/EpiNow2/dev/reference/get_parameters_methods.md)
  : Extract parameters from EpiNow2 model fits
- [`get_predictions()`](https://epiforecasts.io/EpiNow2/dev/reference/get_predictions.md)
  : Get predictions from a fitted model
- [`get_regional_results()`](https://epiforecasts.io/EpiNow2/dev/reference/get_regional_results.md)
  : Get Combined Regional Results
- [`get_samples()`](https://epiforecasts.io/EpiNow2/dev/reference/get_samples.md)
  : Get posterior samples from a fitted model
- [`extract_CrIs()`](https://epiforecasts.io/EpiNow2/dev/reference/extract_CrIs.md)
  : Extract Credible Intervals Present
- [`extract_inits()`](https://epiforecasts.io/EpiNow2/dev/reference/extract_inits.md)
  **\[experimental\]** : Generate initial conditions from a Stan fit
- [`extract_samples()`](https://epiforecasts.io/EpiNow2/dev/reference/extract_samples.md)
  **\[deprecated\]** : Extract all samples from a stan fit
- [`extract_stan_param()`](https://epiforecasts.io/EpiNow2/dev/reference/extract_stan_param.md)
  : Extract a parameter summary from a Stan object

## Data Cleaning

Functions for cleaning data

- [`clean_nowcasts()`](https://epiforecasts.io/EpiNow2/dev/reference/clean_nowcasts.md)
  : Clean Nowcasts for a Supplied Date
- [`clean_regions()`](https://epiforecasts.io/EpiNow2/dev/reference/clean_regions.md)
  : Clean Regions

## Setup

Functions used for setting up functionality

- [`setup_default_logging()`](https://epiforecasts.io/EpiNow2/dev/reference/setup_default_logging.md)
  : Setup Default Logging
- [`setup_future()`](https://epiforecasts.io/EpiNow2/dev/reference/setup_future.md)
  : Set up Future Backend
- [`setup_logging()`](https://epiforecasts.io/EpiNow2/dev/reference/setup_logging.md)
  : Setup Logging

## Utilities

Utility functions

- [`run_region()`](https://epiforecasts.io/EpiNow2/dev/reference/run_region.md)
  : Run epinow with Regional Processing Code
- [`expose_stan_fns()`](https://epiforecasts.io/EpiNow2/dev/reference/expose_stan_fns.md)
  : Expose internal package stan functions in R
- [`epinow2_stan_header()`](https://epiforecasts.io/EpiNow2/dev/reference/epinow2_stan_header.md)
  : Path to the C++ header used by the EpiNow2 Stan models
- [`growth_to_R()`](https://epiforecasts.io/EpiNow2/dev/reference/growth_to_R.md)
  **\[superseded\]** : Convert Growth Rates to Reproduction numbers.
- [`R_to_growth()`](https://epiforecasts.io/EpiNow2/dev/reference/R_to_growth.md)
  **\[superseded\]** : Convert Reproduction Numbers to Growth Rates
- [`update_secondary_args()`](https://epiforecasts.io/EpiNow2/dev/reference/update_secondary_args.md)
  : Update estimate_secondary default priors

## Internal

- [`EpiNow2`](https://epiforecasts.io/EpiNow2/dev/reference/EpiNow2-package.md)
  [`EpiNow2-package`](https://epiforecasts.io/EpiNow2/dev/reference/EpiNow2-package.md)
  : EpiNow2: Estimate and Forecast Real-Time Infection Dynamics

- [`add_day_of_week()`](https://epiforecasts.io/EpiNow2/dev/reference/add_day_of_week.md)
  : Adds a day of the week vector

- [`add_horizon()`](https://epiforecasts.io/EpiNow2/dev/reference/add_horizon.md)
  : Add missing values for future dates

- [`allocate_delays()`](https://epiforecasts.io/EpiNow2/dev/reference/allocate_delays.md)
  : Allocate Delays into Required Stan Format

- [`allocate_empty()`](https://epiforecasts.io/EpiNow2/dev/reference/allocate_empty.md)
  : Allocate Empty Parameters to a List

- [`apply_default_cdf_max()`](https://epiforecasts.io/EpiNow2/dev/reference/apply_default_cdf_max.md)
  : Apply default CDF level to a \<dist_spec\> if it is unconstrained

- [`backcalc_state_spec()`](https://epiforecasts.io/EpiNow2/dev/reference/backcalc_state_spec.md)
  : Build the time-varying state of latent infections for
  back-calculation

- [`build_np_est_data()`](https://epiforecasts.io/EpiNow2/dev/reference/build_np_est_data.md)
  : Build Stan data for estimated nonparametric delays

- [`check_day_of_week_effect()`](https://epiforecasts.io/EpiNow2/dev/reference/check_day_of_week_effect.md)
  : Validate day of week effect against the observation model week
  length

- [`check_generation_time()`](https://epiforecasts.io/EpiNow2/dev/reference/check_generation_time.md)
  : Validate probability distribution for using as generation time

- [`check_gp_fit()`](https://epiforecasts.io/EpiNow2/dev/reference/check_gp_fit.md)
  : Check the approximate GP of a fitted model

- [`check_gp_lengthscale()`](https://epiforecasts.io/EpiNow2/dev/reference/check_gp_lengthscale.md)
  : Check the posterior lengthscale against the approximate GP settings

- [`check_gp_ls_prior()`](https://epiforecasts.io/EpiNow2/dev/reference/check_gp_ls_prior.md)
  : Check the approximate GP settings can be chosen from a lengthscale
  prior

- [`check_reports_valid()`](https://epiforecasts.io/EpiNow2/dev/reference/check_reports_valid.md)
  : Validate data input

- [`check_simulation_input()`](https://epiforecasts.io/EpiNow2/dev/reference/check_simulation_input.md)
  : Validate simulation input data frame

- [`check_sparse_pmf_tail()`](https://epiforecasts.io/EpiNow2/dev/reference/check_sparse_pmf_tail.md)
  : Check that PMF tail is not sparse

- [`check_stan_delay()`](https://epiforecasts.io/EpiNow2/dev/reference/check_stan_delay.md)
  : Validate probability distribution for passing to stan

- [`check_truncation_length()`](https://epiforecasts.io/EpiNow2/dev/reference/check_truncation_length.md)
  : Check and warn if truncation distribution is longer than observed
  time

- [`check_truncation_obs_opts()`](https://epiforecasts.io/EpiNow2/dev/reference/check_truncation_obs_opts.md)
  : Check that obs_opts settings unused by estimate_truncation are at
  defaults

- [`combine_tv_and_static_params()`](https://epiforecasts.io/EpiNow2/dev/reference/combine_tv_and_static_params.md)
  : Combine time-varying and static parameters

- [`construct_output()`](https://epiforecasts.io/EpiNow2/dev/reference/construct_output.md)
  : Construct Output

- [`copy_results_to_latest()`](https://epiforecasts.io/EpiNow2/dev/reference/copy_results_to_latest.md)
  : Copy Results From Dated Folder to Latest

- [`create_backcalc_data()`](https://epiforecasts.io/EpiNow2/dev/reference/create_backcalc_data.md)
  : Create Back Calculation Data

- [`create_delay_inits()`](https://epiforecasts.io/EpiNow2/dev/reference/create_delay_inits.md)
  : Create initial conditions for delays

- [`create_future_rt()`](https://epiforecasts.io/EpiNow2/dev/reference/create_future_rt.md)
  : Construct the Required Future Rt assumption

- [`create_infection_summary()`](https://epiforecasts.io/EpiNow2/dev/reference/create_infection_summary.md)
  : Create summary output from infection estimation objects

- [`create_initial_conditions()`](https://epiforecasts.io/EpiNow2/dev/reference/create_initial_conditions.md)
  : Create Initial Conditions Generating Function

- [`create_obs_model()`](https://epiforecasts.io/EpiNow2/dev/reference/create_obs_model.md)
  : Create Observation Model Settings

- [`create_rt_data()`](https://epiforecasts.io/EpiNow2/dev/reference/create_rt_data.md)
  : Create Time-varying Reproduction Number Data

- [`create_sampling_log_message()`](https://epiforecasts.io/EpiNow2/dev/reference/create_sampling_log_message.md)
  : Create sampling log message

- [`create_shifted_cases()`](https://epiforecasts.io/EpiNow2/dev/reference/create_shifted_cases.md)
  : Create Delay Shifted Cases

- [`create_stan_args()`](https://epiforecasts.io/EpiNow2/dev/reference/create_stan_args.md)
  : Create a List of Stan Arguments

- [`create_stan_data()`](https://epiforecasts.io/EpiNow2/dev/reference/create_stan_data.md)
  : Create Stan Data Required for estimate_infections

- [`create_stan_delays()`](https://epiforecasts.io/EpiNow2/dev/reference/create_stan_delays.md)
  : Create delay variables for stan

- [`create_stan_params()`](https://epiforecasts.io/EpiNow2/dev/reference/create_stan_params.md)
  : Create parameters for stan

- [`create_state_data()`](https://epiforecasts.io/EpiNow2/dev/reference/create_state_data.md)
  : Create the stan data of the time-varying states

- [`detect_accumulation_frequency()`](https://epiforecasts.io/EpiNow2/dev/reference/detect_accumulation_frequency.md)
  : Detect a fixed gap between dates

- [`Gamma()`](https://epiforecasts.io/EpiNow2/dev/reference/distspec-reexports.md)
  [`LogNormal()`](https://epiforecasts.io/EpiNow2/dev/reference/distspec-reexports.md)
  [`Normal()`](https://epiforecasts.io/EpiNow2/dev/reference/distspec-reexports.md)
  [`Fixed()`](https://epiforecasts.io/EpiNow2/dev/reference/distspec-reexports.md)
  [`Exp()`](https://epiforecasts.io/EpiNow2/dev/reference/distspec-reexports.md)
  [`Weibull()`](https://epiforecasts.io/EpiNow2/dev/reference/distspec-reexports.md)
  [`Dirichlet()`](https://epiforecasts.io/EpiNow2/dev/reference/distspec-reexports.md)
  [`NonParametric()`](https://epiforecasts.io/EpiNow2/dev/reference/distspec-reexports.md)
  [`discretise()`](https://epiforecasts.io/EpiNow2/dev/reference/distspec-reexports.md)
  [`discretize()`](https://epiforecasts.io/EpiNow2/dev/reference/distspec-reexports.md)
  [`get_pmf()`](https://epiforecasts.io/EpiNow2/dev/reference/distspec-reexports.md)
  [`convert_to_logmean()`](https://epiforecasts.io/EpiNow2/dev/reference/distspec-reexports.md)
  [`convert_to_logsd()`](https://epiforecasts.io/EpiNow2/dev/reference/distspec-reexports.md)
  [`fix_parameters()`](https://epiforecasts.io/EpiNow2/dev/reference/distspec-reexports.md)
  [`get_distribution()`](https://epiforecasts.io/EpiNow2/dev/reference/distspec-reexports.md)
  [`get_parameters()`](https://epiforecasts.io/EpiNow2/dev/reference/distspec-reexports.md)
  [`is_constrained()`](https://epiforecasts.io/EpiNow2/dev/reference/distspec-reexports.md)
  [`bound_dist()`](https://epiforecasts.io/EpiNow2/dev/reference/distspec-reexports.md)
  [`collapse()`](https://epiforecasts.io/EpiNow2/dev/reference/distspec-reexports.md)
  [`new_dist_spec()`](https://epiforecasts.io/EpiNow2/dev/reference/distspec-reexports.md)
  **\[deprecated\]** : Distribution functions re-exported from distspec

- [`.extract_to_dist_spec()`](https://epiforecasts.io/EpiNow2/dev/reference/dot-extract_to_dist_spec.md)
  : Extract parameters and convert to dist_spec

- [`.get_dist_id()`](https://epiforecasts.io/EpiNow2/dev/reference/dot-get_dist_id.md)
  : Map distribution name to primarycensored ID

- [`.get_param_names()`](https://epiforecasts.io/EpiNow2/dev/reference/dot-get_param_names.md)
  : Map distribution name to parameter names

- [`.prepare_linelist_data()`](https://epiforecasts.io/EpiNow2/dev/reference/dot-prepare_linelist_data.md)
  : Prepare linelist data for delay estimation

- [`epinow2_rstan_model()`](https://epiforecasts.io/EpiNow2/dev/reference/epinow2_rstan_model.md)
  : Load an EpiNow2 rstan model.

- [`epinow2_stan_model()`](https://epiforecasts.io/EpiNow2/dev/reference/epinow2_stan_model.md)
  : Return a stan model object for the appropriate backend

- [`estimates_by_report_date()`](https://epiforecasts.io/EpiNow2/dev/reference/estimates_by_report_date.md)
  : Estimate Cases by Report Date

- [`extract_breakpoints()`](https://epiforecasts.io/EpiNow2/dev/reference/extract_breakpoints.md)
  : Extract breakpoint effects

- [`extract_delay_params()`](https://epiforecasts.io/EpiNow2/dev/reference/extract_delay_params.md)
  : Extract delay distributions from a fitted model

- [`extract_delays()`](https://epiforecasts.io/EpiNow2/dev/reference/extract_delays.md)
  : Extract samples from all delay parameters

- [`extract_latent_state()`](https://epiforecasts.io/EpiNow2/dev/reference/extract_latent_state.md)
  : Extract samples for a latent state from a Stan model

- [`extract_parameters()`](https://epiforecasts.io/EpiNow2/dev/reference/extract_parameters.md)
  : Extract samples from all parameters

- [`extract_scalar_params()`](https://epiforecasts.io/EpiNow2/dev/reference/extract_scalar_params.md)
  : Extract scalar parameters from a fitted model

- [`extract_stan_samples()`](https://epiforecasts.io/EpiNow2/dev/reference/extract_stan_samples.md)
  : Extract all samples from a stan fit

- [`fit_estimate_model()`](https://epiforecasts.io/EpiNow2/dev/reference/fit_estimate_model.md)
  : Build Stan arguments and fit an estimation model

- [`fit_model()`](https://epiforecasts.io/EpiNow2/dev/reference/fit_model.md)
  : Fit a model using the chosen backend.

- [`fit_model_approximate()`](https://epiforecasts.io/EpiNow2/dev/reference/fit_model_approximate.md)
  : Fit a Stan Model using an approximate method

- [`fit_model_with_nuts()`](https://epiforecasts.io/EpiNow2/dev/reference/fit_model_with_nuts.md)
  : Fit a Stan Model using the NUTs sampler

- [`format_fit()`](https://epiforecasts.io/EpiNow2/dev/reference/format_fit.md)
  : Format Posterior Samples

- [`format_quantile_predictions()`](https://epiforecasts.io/EpiNow2/dev/reference/format_quantile_predictions.md)
  : Format quantile predictions

- [`format_sample_predictions()`](https://epiforecasts.io/EpiNow2/dev/reference/format_sample_predictions.md)
  : Format sample predictions

- [`format_samples_with_dates()`](https://epiforecasts.io/EpiNow2/dev/reference/format_samples_with_dates.md)
  : Format raw Stan samples with dates and metadata

- [`format_simulation_output()`](https://epiforecasts.io/EpiNow2/dev/reference/format_simulation_output.md)
  : Format Simulation Output from Stan

- [`get_accumulate()`](https://epiforecasts.io/EpiNow2/dev/reference/get_accumulate.md)
  : Get accumulation flags from data

- [`get_raw_result()`](https://epiforecasts.io/EpiNow2/dev/reference/get_raw_result.md)
  : Get a Single Raw Result

- [`get_regions()`](https://epiforecasts.io/EpiNow2/dev/reference/get_regions.md)
  : Get Folders with Results

- [`get_regions_with_most_reports()`](https://epiforecasts.io/EpiNow2/dev/reference/get_regions_with_most_reports.md)
  : Get Regions with Most Reported Cases

- [`get_seeding_time()`](https://epiforecasts.io/EpiNow2/dev/reference/get_seeding_time.md)
  : Estimate seeding time from delays and generation time

- [`gp_approx_constants()`](https://epiforecasts.io/EpiNow2/dev/reference/gp_approx_constants.md)
  : Constants linking the lengthscale to the approximate GP settings

- [`gp_basis_settings()`](https://epiforecasts.io/EpiNow2/dev/reference/gp_basis_settings.md)
  : Choose the boundary factor and number of basis functions

- [`gp_boundary_factor()`](https://epiforecasts.io/EpiNow2/dev/reference/gp_boundary_factor.md)
  : Boundary factor used when relating the lengthscale to the basis
  functions

- [`gp_component()`](https://epiforecasts.io/EpiNow2/dev/reference/gp_component.md)
  : Build a Gaussian process component

- [`gp_component_data()`](https://epiforecasts.io/EpiNow2/dev/reference/gp_component_data.md)
  : Stan data of a Gaussian process component

- [`gp_half_range()`](https://epiforecasts.io/EpiNow2/dev/reference/gp_half_range.md)
  : Half-range of the Gaussian process time points

- [`gp_kernel_type()`](https://epiforecasts.io/EpiNow2/dev/reference/gp_kernel_type.md)
  : Kernel type of a Gaussian process as used in the Stan model

- [`gp_ls_quantiles()`](https://epiforecasts.io/EpiNow2/dev/reference/gp_ls_quantiles.md)
  : Quantiles of the lengthscale prior

- [`gp_ls_range()`](https://epiforecasts.io/EpiNow2/dev/reference/gp_ls_range.md)
  : Range of lengthscales the approximate GP represents accurately

- [`gp_noise_terms()`](https://epiforecasts.io/EpiNow2/dev/reference/gp_noise_terms.md)
  : Number of time points modelled by the Gaussian process

- [`initialise_with_pathfinder()`](https://epiforecasts.io/EpiNow2/dev/reference/initialise_with_pathfinder.md)
  : Initialise Sampling Using the Pathfinder Algorithm

- [`is_state_spec()`](https://epiforecasts.io/EpiNow2/dev/reference/is_state_spec.md)
  : Test whether an object is a time-varying state specification

- [`lapply_func()`](https://epiforecasts.io/EpiNow2/dev/reference/lapply_func.md)
  : Choose a parallel or sequential apply function

- [`make_param()`](https://epiforecasts.io/EpiNow2/dev/reference/make_param.md)
  : Internal function to create a parameter list

- [`match_output_arguments()`](https://epiforecasts.io/EpiNow2/dev/reference/match_output_arguments.md)
  : Match User Supplied Arguments with Supported Options

- [`merge_trunc_pred_obs()`](https://epiforecasts.io/EpiNow2/dev/reference/merge_trunc_pred_obs.md)
  : Merge truncation predictions with observations for display

- [`new_epinowfit()`](https://epiforecasts.io/EpiNow2/dev/reference/new_epinowfit.md)
  : Construct a fitted model object

- [`new_state()`](https://epiforecasts.io/EpiNow2/dev/reference/new_state.md)
  : Construct the internal specification of a time-varying state

- [`np_fixed_pmf()`](https://epiforecasts.io/EpiNow2/dev/reference/np_fixed_pmf.md)
  : Fixed PMF placeholder for a nonparametric delay

- [`pad_reported_cases()`](https://epiforecasts.io/EpiNow2/dev/reference/pad_reported_cases.md)
  : Pads reported cases with daily initial zeros

- [`pcd_stan_id_to_distribution()`](https://epiforecasts.io/EpiNow2/dev/reference/pcd_stan_id_to_distribution.md)
  : Map a primarycensored Stan distribution ID to a distspec
  distribution

- [`place_components()`](https://epiforecasts.io/EpiNow2/dev/reference/place_components.md)
  : Place component ids and values among those of all components

- [`posterior_to_normal()`](https://epiforecasts.io/EpiNow2/dev/reference/posterior_to_normal.md)
  : Create a Normal distribution from posterior samples

- [`prepare_truncation_obs()`](https://epiforecasts.io/EpiNow2/dev/reference/prepare_truncation_obs.md)
  : Prepare truncation observations for Stan

- [`process_region()`](https://epiforecasts.io/EpiNow2/dev/reference/process_region.md)
  : Process regional estimate

- [`process_regions()`](https://epiforecasts.io/EpiNow2/dev/reference/process_regions.md)
  : Process all Region Estimates

- [`reconstruct_delay()`](https://epiforecasts.io/EpiNow2/dev/reference/reconstruct_delay.md)
  : Reconstruct a dist_spec from stored stan data and posterior

- [`reconstruct_nonparametric()`](https://epiforecasts.io/EpiNow2/dev/reference/reconstruct_nonparametric.md)
  : Reconstruct a nonparametric delay distribution

- [`reconstruct_parametric()`](https://epiforecasts.io/EpiNow2/dev/reference/reconstruct_parametric.md)
  : Reconstruct a parametric delay distribution

- [`reexport_deprecate()`](https://epiforecasts.io/EpiNow2/dev/reference/reexport_deprecate.md)
  :

  Warn on `EpiNow2::` use of a re-exported distribution function

- [`regional_runtimes()`](https://epiforecasts.io/EpiNow2/dev/reference/regional_runtimes.md)
  : Summarise Regional Runtimes

- [`rt_state_spec()`](https://epiforecasts.io/EpiNow2/dev/reference/rt_state_spec.md)
  : Build the time-varying state of the reproduction number

- [`rw_component()`](https://epiforecasts.io/EpiNow2/dev/reference/rw_component.md)
  : Build a random walk component

- [`rw_component_data()`](https://epiforecasts.io/EpiNow2/dev/reference/rw_component_data.md)
  : Stan data of a random walk component

- [`save_estimate_infections()`](https://epiforecasts.io/EpiNow2/dev/reference/save_estimate_infections.md)
  : Save Estimated Infections

- [`save_input()`](https://epiforecasts.io/EpiNow2/dev/reference/save_input.md)
  : Save Observed Data

- [`select_plots()`](https://epiforecasts.io/EpiNow2/dev/reference/select_plots.md)
  :

  Internal helper function to select plots from those created by
  [`report_plots()`](https://epiforecasts.io/EpiNow2/dev/reference/report_plots.md)

- [`set_dt_single_thread()`](https://epiforecasts.io/EpiNow2/dev/reference/set_dt_single_thread.md)
  : Set to Single Threading

- [`setup_dt()`](https://epiforecasts.io/EpiNow2/dev/reference/setup_dt.md)
  : Convert to Data Table

- [`setup_target_folder()`](https://epiforecasts.io/EpiNow2/dev/reference/setup_target_folder.md)
  : Setup Target Folder for Saving

- [`stable_convolve()`](https://epiforecasts.io/EpiNow2/dev/reference/stable_convolve.md)
  : Numerically stable convolution function for two pmf vectors

- [`state_data()`](https://epiforecasts.io/EpiNow2/dev/reference/state_data.md)
  : Stan data of one time-varying state

- [`state_segments()`](https://epiforecasts.io/EpiNow2/dev/reference/state_segments.md)
  : Segments of time points over which a state is constant

- [`state_window()`](https://epiforecasts.io/EpiNow2/dev/reference/state_window.md)
  : Windows over which a state varies and is centred

- [`summarise_key_measures()`](https://epiforecasts.io/EpiNow2/dev/reference/summarise_key_measures.md)
  : Summarise rt and cases

- [`summarise_results()`](https://epiforecasts.io/EpiNow2/dev/reference/summarise_results.md)
  : Summarise Real-time Results

- [`trajectory_param_names()`](https://epiforecasts.io/EpiNow2/dev/reference/trajectory_param_names.md)
  : Names of parameters reported as trajectories

- [`update_horizon()`](https://epiforecasts.io/EpiNow2/dev/reference/update_horizon.md)
  : Updates Forecast Horizon Based on Input Data and Target
