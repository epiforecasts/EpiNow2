test_that("create_rt_data returns expected default values", {
  result <- create_rt_data()

  expect_type(result, "list")
  expect_equal(result$estimate_r, 1)
  expect_equal(result$use_pop, 0)
  expect_equal(result$future_time, 0)
})

test_that("create_rt_data handles NULL rt input correctly", {
  result <- create_rt_data(rt = NULL)

  expect_equal(result$estimate_r, 0)
})

test_that("create_rt_data handles custom rt_opts correctly", {
  custom_rt <- rt_opts(
    use_rt = FALSE,
    rw = 0,
    use_breakpoints = FALSE,
    future = "project",
    gp_on = "R0",
    pop = Normal(mean = 1000000, sd = 100)
  )

  result <- create_rt_data(rt = custom_rt, horizon = 7)

  expect_equal(result$estimate_r, 0)
  expect_equal(result$use_pop, 1)
  expect_equal(result$future_time, 7)
})

test_that("create_rt_data handles future projections correctly", {
  result <- create_rt_data(rt_opts(future = "project"), horizon = 7)

  expect_equal(result$future_time, 7)
})

test_that("create_rt_data warns when fixed population is smaller than cumulative cases", {
  data <- data.table::data.table(
    date = seq.Date(as.Date("2020-01-01"), by = "day", length.out = 10),
    confirm = rep(100, 10)
  )

  # Should warn for fixed population smaller than total cases (1000)
  expect_warning(
    create_rt_data(rt_opts(pop = Fixed(500)), data = data),
    "Population.*is smaller than cumulative cases"
  )

  # Should not warn for fixed population larger than total cases
  expect_no_warning(
    create_rt_data(rt_opts(pop = Fixed(2000)), data = data)
  )
})

test_that("create_rt_data uses pop_period correctly", {
  # Test that use_pop is set correctly for different pop_period values
  result_forecast <- create_rt_data(rt_opts(
    pop = Fixed(1000000),
    pop_period = "forecast"
  ))
  expect_equal(result_forecast$use_pop, 1)

  result_all <- create_rt_data(rt_opts(
    pop = Fixed(1000000),
    pop_period = "all"
  ))
  expect_equal(result_all$use_pop, 2)
})

test_that("create_rt_data passes pop_floor correctly", {
  result <- create_rt_data(rt_opts(
    pop = Fixed(1000000),
    pop_floor = 10.0
  ))
  expect_equal(result$pop_floor, 10.0)
})

test_that("rt_state_spec puts the prior on initial Rt, GP on differences", {
  spec <- rt_state_spec(rt_opts(), gp_opts(), rep(0, 10))
  expect_identical(spec$prior_on, "initial")
  expect_identical(spec$prior, rt_opts()$prior)
  expect_length(spec$components, 1)
  expect_identical(spec$components[[1]]$type, "gp")
  expect_identical(spec$components[[1]]$diff, 1L)
  expect_identical(spec$components[[1]]$gp, gp_opts())
})

test_that("rt_state_spec uses a stationary GP for gp_on = 'R0'", {
  spec <- rt_state_spec(rt_opts(gp_on = "R0"), gp_opts(), rep(0, 10))
  expect_identical(spec$prior_on, "initial")
  expect_identical(spec$components[[1]]$diff, 0L)
})

test_that("rt_state_spec adds a random walk at breakpoints", {
  spec <- rt_state_spec(rt_opts(), gp_opts(), c(1, 0, 1, 0, 1))
  expect_identical(
    vapply(spec$components, `[[`, character(1), "type"), c("gp", "rw")
  )
  expect_identical(spec$components[[2]]$knots, c(1L, 3L, 5L))
  no_bp <- rt_state_spec(
    rt_opts(use_breakpoints = FALSE), gp_opts(), c(1, 0, 1, 0, 1)
  )
  expect_length(no_bp$components, 1)
})

test_that("rt_state_spec steps every rw days, ignoring breakpoints", {
  spec <- rt_state_spec(rt_opts(rw = 2), NULL, c(1, rep(0, 9)))
  expect_length(spec$components, 1)
  expect_identical(spec$components[[1]]$type, "rw")
  expect_identical(spec$components[[1]]$knots, c(2L, 4L, 6L, 8L, 10L))
})

test_that("rt_state_spec passes on the future setting", {
  spec <- rt_state_spec(rt_opts(future = "project"), gp_opts(), rep(0, 5))
  expect_identical(spec$future, "project")
})

test_that("rt_state_spec returns the prior when Rt is constant", {
  expect_identical(
    rt_state_spec(rt_opts(), NULL, rep(0, 5)), rt_opts()$prior
  )
})

test_that("backcalc_state_spec is a stationary GP around zero", {
  spec <- backcalc_state_spec(gp_opts())
  expect_identical(spec$prior_on, "mean")
  expect_identical(spec$prior, Fixed(0))
  expect_identical(spec$link, "identity")
  expect_identical(spec$future, "project")
  expect_identical(spec$components[[1]]$diff, 0L)
  expect_null(backcalc_state_spec(NULL))
})
