test_that("create_rt_data returns expected default values", {
  result <- create_rt_data()

  expect_type(result, "list")
  expect_equal(result$estimate_r, 1)
  expect_equal(result$bp_n, 0)
  expect_equal(result$breakpoints, numeric(0))
  expect_equal(result$future_fixed, 1)
  expect_equal(result$fixed_from, 0)
  expect_equal(result$use_pop, 0)
  expect_equal(result$stationary, 0)
  expect_equal(result$future_time, 0)
})

test_that("create_rt_data handles NULL rt input correctly", {
  result <- create_rt_data(rt = NULL)

  expect_equal(result$estimate_r, 0)
  expect_equal(result$future_fixed, 0)
  expect_equal(result$stationary, 1)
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
  expect_equal(result$stationary, 1)
  expect_equal(result$future_time, 7)
})

test_that("create_rt_data handles breakpoints correctly", {
  result <- create_rt_data(rt_opts(use_breakpoints = TRUE),
    breakpoints = c(1, 0, 1, 0, 1)
  )

  expect_equal(result$bp_n, 3)
  expect_equal(result$breakpoints, c(2, 2, 3, 3, 4))
})

test_that("create_rt_data handles random walk correctly", {
  result <- create_rt_data(rt_opts(rw = 2),
    breakpoints = rep(1, 10)
  )

  expect_equal(result$bp_n, 5)
  expect_equal(result$breakpoints, c(1, 2, 2, 3, 3, 4, 4, 5, 5, 6))
})

test_that("create_rt_data throws error for invalid inputs", {
  expect_error(
    create_rt_data(rt_opts(rw = 2)),
    "breakpoints must be supplied when using random walk"
  )
})

test_that("create_rt_data handles future projections correctly", {
  result <- create_rt_data(rt_opts(future = "project"), horizon = 7)

  expect_equal(result$future_fixed, 0)
  expect_equal(result$fixed_from, 0)
  expect_equal(result$future_time, 7)
})

test_that("create_rt_data handles zero sum breakpoints", {
  result <- create_rt_data(rt_opts(use_breakpoints = TRUE),
    breakpoints = rep(0, 5)
  )

  expect_equal(result$bp_n, 0)
})

test_that("create_rt_data adjusts breakpoints for horizon", {
  result <- create_rt_data(rt_opts(rw = 2, future = "latest"),
    breakpoints = rep(1, 10),
    horizon = 3
  )

  expect_equal(result$breakpoints, c(1, 2, 2, 3, 3, 4, 4, 4, 4, 4))
})

test_that("create_rt_data ignores breakpoints after Rt is held", {
  breakpoints <- c(0, 1, 0, 0, 0, 0, 1, 0, 0, 0)
  held <- create_rt_data(rt_opts(future = -4), breakpoints = breakpoints)
  expect_equal(held$bp_n, 1)
  expect_equal(held$breakpoints, c(1, 2, 2, 2, 2, 2, 2, 2, 2, 2))

  forecast <- create_rt_data(
    rt_opts(future = "latest"), breakpoints = breakpoints, horizon = 4
  )
  expect_equal(forecast$breakpoints, held$breakpoints)

  latest <- create_rt_data(
    rt_opts(future = "latest"), breakpoints = breakpoints
  )
  expect_equal(latest$bp_n, 2)

  only_late <- create_rt_data(
    rt_opts(future = -4), breakpoints = c(rep(0, 8), 1, 0)
  )
  expect_equal(only_late$bp_n, 0)
})

test_that("create_rt_data holds Rt from the start when future precedes the data", {
  breakpoints <- c(0, 1, rep(0, 8))
  for (args in list(
    list(rt_opts(future = -10)),
    list(rt_opts(future = -3), horizon = 7),
    list(rt_opts(future = -12, rw = 2))
  )) {
    held <- do.call(create_rt_data, c(args, list(breakpoints = breakpoints)))
    expect_equal(held$breakpoints, rep(1, 10))
    expect_equal(held$bp_n, 0)
  }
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

test_that("create_rt_data sets the infection process", {
  expect_identical(create_rt_data()$infection_process, 0L)
  expect_identical(create_rt_data(rt = NULL)$infection_process, 0L)
  rt <- rt_opts(infection_process = "poisson")
  expect_identical(create_rt_data(rt)$infection_process, 1L)
  rt <- rt_opts(infection_process = "negbin")
  expect_identical(create_rt_data(rt)$infection_process, 2L)
})
