// id of prevalence duration delay (0 if unset); see obs_opts(duration = )
int<lower = 0> delay_id_duration;
int<lower = 0> param_id_R; // parameter id of R
int<lower = 0> param_id_I; // parameter id of I (latent infections)
int<lower = 0> param_id_fraction_observed; // parameter id of fraction_observed
int<lower = 0> param_id_reporting_overdispersion; // parameter id of reporting_overdispersion
int<lower = 0> param_id_pop; // parameter id of pop
