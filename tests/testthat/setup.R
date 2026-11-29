library("data.table")
library("lifecycle")

if (identical(Sys.getenv("NOT_CRAN"), "true")) {
  files <- c(
    "primarycensored.stan",
    "convolve.stan", "gaussian_process.stan", "pmfs.stan",
    "observation_model.stan", "secondary.stan",
    "rt.stan", "infections.stan", "delays.stan", "generated_quantities.stan"
  )
  if (!(tolower(Sys.info()[["sysname"]]) %in% "windows")) {
    # Also expose the pure Stan reference for the C++ functions, renamed as
    # they share file names with the functions they implement
    references <- c("convolve.stan", "renewal.stan", "rt.stan")
    reference_copies <- sub("\\.stan$", "_reference.stan", references)
    stan_fn_dir <- file.path(tempdir(), "epinow2-stan-functions")
    dir.create(stan_fn_dir, showWarnings = FALSE)
    file.copy(
      c(
        file.path(
          system.file("stan/functions", package = "EpiNow2"), files
        ),
        file.path(
          system.file("stan/reference", package = "EpiNow2"), references
        )
      ),
      file.path(stan_fn_dir, c(files, reference_copies)),
      overwrite = TRUE
    )
    suppressMessages(
      expose_stan_fns(c(files, reference_copies), target_dir = stan_fn_dir)
    )
  }
}

if (requireNamespace("future", quietly = TRUE)) {
  withr::defer(future::plan("sequential"), teardown_env())
}

# Disable progressr output during tests
if (requireNamespace("progressr", quietly = TRUE)) {
  # Use void handler for silent progress (no output at all)
  progressr::handlers("void")
}

# Test categorisation helpers -----------------------------------------------

#' Check if integration tests should be run
#'
#' Integration tests are slow MCMC-based tests. By default, these are skipped
#' to speed up test runs. Set EPINOW2_SKIP_INTEGRATION=false to run them.
#'
#' @return Logical indicating whether to run integration tests
integration_test <- function() {
  skip_integration <- Sys.getenv("EPINOW2_SKIP_INTEGRATION", "true")
  !isTRUE(as.logical(skip_integration))
}

#' Skip test if not running integration tests
#'
#' Helper to skip integration tests with a consistent message.
#' Use at the start of test_that blocks for slow MCMC-based tests.
#'
#' @return Invisibly returns NULL, called for side effect of skipping test
skip_integration <- function() {
  testthat::skip_if_not(integration_test(), "Skipping integration test")
}

#' Check if full test suite should be run
#'
#' Full tests include all integration tests and are typically run on a schedule
#' rather than on every commit. Set EPINOW2_FULL_TESTS=true to run them.
#'
#' @return Logical indicating whether to run full test suite
full_tests <- function() {
  isTRUE(as.logical(Sys.getenv("EPINOW2_FULL_TESTS", "false")))
}

#' Compile a test Stan model with the package C++ header
#'
#' @param file Name of a model in `tests/testthat/stan`.
#' @return An rstan `stanmodel`.
stan_test_model <- function(file) {
  stanc_ret <- rstan::stanc(
    test_path("stan", file),
    allow_undefined = TRUE,
    isystem = c(system.file("stan", package = "EpiNow2"), test_path("stan"))
  )
  code <- strsplit(stanc_ret$cppcode, "\n", fixed = TRUE)[[1]]
  at <- match("#include <stan/model/model_header.hpp>", trimws(code))
  stanc_ret$cppcode <- paste(
    append(code, paste0("#include \"", epinow2_stan_header(), "\""), at),
    collapse = "\n"
  )
  suppressMessages(suppressWarnings(rstan::stan_model(stanc_ret = stanc_ret)))
}
