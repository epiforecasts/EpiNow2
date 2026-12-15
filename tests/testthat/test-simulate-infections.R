skip_on_cran()

R <- data.frame(
  date = seq.Date(as.Date("2023-01-01"), length.out = 14, by = "day"),
  R = c(rep(1.2, 7), rep(0.8, 7))
)
initial_infections <- 100
test_simulate_infections <- function(obs = obs_opts(family = "poisson"), ...) {
  sim <- simulate_infections(
    R = R,
    initial_infections = 100,
    obs = obs,
    ...
  )
  return(sim)
}

test_that("simulate_infections works as expected with standard parameters", {
  set.seed(123)
  sim <- test_simulate_infections(
    generation_time = gt_opts(Fixed(1))
  )
  expect_equal(nrow(sim), 2 * nrow(R))
  # infections are deterministic; snapshot them. reported_cases are random
  # observation draws whose exact values are not reproducible across
  # architectures (the Stan RNG stream differs on x86_64 vs arm64), so only
  # their structure is checked.
  infections <- sim[sim$variable == "infections", ]
  reported <- sim[sim$variable == "reported_cases", ]
  expect_snapshot_output(infections)
  expect_equal(nrow(reported), nrow(infections))
  expect_true(all(reported$value >= 0))
  expect_true(all(reported$value == round(reported$value)))
  set.seed(Sys.time())
})

test_that("simulate_infections works as expected with additional parameters", {
  set.seed(123)
  sim <- test_simulate_infections(
    generation_time = gt_opts(fix_parameters(example_generation_time)),
    delays = delay_opts(fix_parameters(example_reporting_delay)),
    obs = obs_opts(family = "negbin", dispersion = Normal(mean = 0.5, sd = 0)),
    seeding_time = 10
  )
  expect_equal(nrow(sim), 2 * nrow(R))
  # infections are deterministic; snapshot them. reported_cases are random
  # observation draws whose exact values are not reproducible across
  # architectures (the Stan RNG stream differs on x86_64 vs arm64), so only
  # their structure is checked.
  infections <- sim[sim$variable == "infections", ]
  reported <- sim[sim$variable == "reported_cases", ]
  expect_snapshot_output(infections)
  expect_equal(nrow(reported), nrow(infections))
  expect_true(all(reported$value >= 0))
  expect_true(all(reported$value == round(reported$value)))
  set.seed(Sys.time())
})

test_that("simulate_infections uses the prevalence reporting kernel", {
  set.seed(123)
  sim_incidence <- test_simulate_infections(
    generation_time = gt_opts(fix_parameters(example_generation_time)),
    delays = delay_opts(fix_parameters(example_reporting_delay)),
    obs = obs_opts(family = "poisson", type = "incidence"),
    seeding_time = 10
  )
  set.seed(123)
  sim_prevalence <- test_simulate_infections(
    generation_time = gt_opts(fix_parameters(example_generation_time)),
    delays = delay_opts(fix_parameters(example_reporting_delay)),
    obs = obs_opts(family = "poisson", type = "prevalence"),
    seeding_time = 10
  )
  expect_equal(nrow(sim_prevalence), 2 * nrow(R))
  infections <- sim_prevalence[sim_prevalence$variable == "infections", ]
  reported <- sim_prevalence[sim_prevalence$variable == "reported_cases", ]
  expect_equal(nrow(reported), nrow(infections))
  expect_true(all(reported$value >= 0))
  expect_true(all(reported$value == round(reported$value)))
  # same infections and RNG seed, but a different reporting kernel: the
  # two types of observation should not coincide
  expect_false(identical(
    reported$value,
    sim_incidence[sim_incidence$variable == "reported_cases", ]$value
  ))
  set.seed(Sys.time())
})

test_that("simulate_infections seeds long prevalence kernels by default", {
  args <- list(
    generation_time = gt_opts(Fixed(1)),
    delays = delay_opts(Fixed(12)),
    obs = obs_opts(family = "poisson", type = "prevalence")
  )
  sim_default <- do.call(test_simulate_infections, args)
  seeding_time <- get_seeding_time(
    args$delays, args$generation_time, rt_opts(), args$obs
  )
  expect_gt(seeding_time, 1)
  sim_long <- do.call(
    test_simulate_infections, c(args, seeding_time = seeding_time)
  )
  sim_short <- do.call(test_simulate_infections, c(args, seeding_time = 1))
  get_infections <- function(x) x[x$variable == "infections", ]$value
  expect_equal(get_infections(sim_default), get_infections(sim_long))
  expect_false(isTRUE(all.equal(
    get_infections(sim_default), get_infections(sim_short)
  )))
})

test_that("simulate_infections applies duration with immediate entry", {
  withr::local_seed(123)
  obs <- obs_opts(
    family = "poisson", week_effect = FALSE,
    type = "prevalence", duration = Fixed(3)
  )
  zero_delay <- test_simulate_infections(
    generation_time = gt_opts(Fixed(1)),
    delays = delay_opts(Fixed(0)), obs = obs, seeding_time = 5
  )
  create_delays <- create_stan_delays
  local_mocked_bindings(create_stan_delays = function(...) {
    data <- create_delays(...)
    data$delay_id_reporting <- 0L
    data
  })
  set.seed(123)
  immediate <- test_simulate_infections(
    generation_time = gt_opts(Fixed(1)),
    delays = delay_opts(), obs = obs, seeding_time = 5
  )
  expect_equal(immediate, zero_delay)
})

test_that("simulate_infections works with susceptible depletion", {
  set.seed(123)
  sim <- test_simulate_infections(
    generation_time = gt_opts(fix_parameters(example_generation_time)),
    pop = Fixed(20000),
    pop_period = "all"
  )
  infections <- sim[sim$variable == "infections", ]
  expect_snapshot_output(infections)
  set.seed(Sys.time())
})

test_that("simulate_infections fails with uncertain parameters", {
  expect_error(
    test_simulate_infections(
      generation_time = gt_opts(Fixed(1)),
      obs = obs_opts(family = "negbin")
    ),
    "uncertain"
  )
  expect_error(
    test_simulate_infections(
      generation_time = gt_opts(Fixed(1)),
      obs = obs_opts(scale = Normal(mean = 1, sd = 1))
    ),
    "uncertain"
  )
  expect_error(
    test_simulate_infections(
      generation_time = gt_opts(Fixed(1)),
      delays = delay_opts(example_incubation_period)
    ),
    "uncertain"
  )
})

test_that("simulate_infections fails with a mismatched day_of_week_effect", {
  expect_error(
    test_simulate_infections(
      generation_time = gt_opts(Fixed(1)),
      day_of_week_effect = c(2, 1, 1)
    ),
    "length"
  )
})
