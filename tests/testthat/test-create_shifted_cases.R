horizon <- 7
cases <- add_horizon(example_confirmed[1:30], horizon)
cases <- add_breakpoints(cases)
## add zeroes initially
cases <- data.table::rbindlist(list(
  data.table::data.table(
    date = seq(
      min(cases$date) - 10,
      min(cases$date) - 1,
      by = "days"
    ),
    confirm = 0, breakpoint = 0
  ),
  cases
))

test_that("create_shifted_cases does not create discontinuities with exponential growth", {
  result <- create_shifted_cases(cases, 7, 14, horizon)
  expect_s3_class(result, "data.table")
  expect_true(all(diff(result$confirm) > 0))
})

test_that("create_shifted_cases treats initial missing observations as zero", {
  initial_na <- data.table::data.table(
    date = as.Date("2020-01-01") + 0:29,
    confirm = c(rep(NA_real_, 5), seq_len(25))
  )
  original <- data.table::copy(initial_na)
  zero_filled <- data.table::copy(initial_na)
  zero_filled[1:5, confirm := 0]
  expect_equal(
    create_shifted_cases(initial_na, 0, 3, 0),
    create_shifted_cases(zero_filled, 0, 3, 0)
  )
  expect_equal(initial_na, original)
})
