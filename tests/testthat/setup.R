library("data.table")
library("lifecycle")

# Copies the stanli Stan definitions with a _stan suffix on every function
# they define, so the tests can load them next to the C++ versions.
stan_reference_dir <- local({
  dir <- NULL
  function() {
    if (!is.null(dir)) {
      return(dir)
    }
    out <- file.path(tempdir(), "epinow2-stan-reference")
    dir.create(out, showWarnings = FALSE)
    src <- system.file("stan/stanli/functions/cpp", package = "EpiNow2")
    for (file in list.files(src, pattern = "\\.stan$")) {
      code <- readLines(file.path(src, file))
      defs <- regmatches(
        code, regexpr("^(?![ /*}])[^(]*?\\K\\w+(?=\\()", code, perl = TRUE)
      )
      for (def in defs) {
        code <- gsub(paste0("\\b", def, "\\("), paste0(def, "_stan("), code)
      }
      # Each file is named after its C++ function, which must not be left
      # unrenamed or the tests would compare the C++ function with itself.
      cpp <- sub("\\.stan$", "", file)
      if (any(grepl(paste0("\\b", cpp, "\\("), code)) ||
        !any(grepl(paste0("\\b", cpp, "_stan\\("), code))) {
        stop("Could not rename ", cpp, "() in ", file, call. = FALSE)
      }
      writeLines(code, file.path(out, paste0(cpp, "_stan.stan")))
    }
    dir <<- out
    out
  }
})

if (identical(Sys.getenv("NOT_CRAN"), "true")) {
  files <- c(
    "primarycensored.stan",
    "convolve.stan", "gaussian_process.stan", "pmfs.stan",
    "observation_model.stan", "secondary.stan",
    "state.stan",
    "rt.stan", "infections.stan", "delays.stan", "generated_quantities.stan"
  )
  if (!(tolower(Sys.info()[["sysname"]]) %in% "windows")) {
    references <- list.files(stan_reference_dir(), full.names = TRUE)
    stan_fn_dir <- file.path(tempdir(), "epinow2-stan-functions")
    dir.create(stan_fn_dir, showWarnings = FALSE)
    file.copy(
      c(
        file.path(
          system.file("stan/functions", package = "EpiNow2"), files
        ),
        references
      ),
      stan_fn_dir,
      overwrite = TRUE
    )
    suppressMessages(
      expose_stan_fns(c(files, basename(references)), target_dir = stan_fn_dir)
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
    isystem = c(
      system.file("stan", package = "EpiNow2"), stan_reference_dir(),
      test_path("stan")
    )
  )
  code <- strsplit(stanc_ret$cppcode, "\n", fixed = TRUE)[[1]]
  at <- match("#include <stan/model/model_header.hpp>", trimws(code))
  stanc_ret$cppcode <- paste(
    append(code, paste0("#include \"", epinow2_stan_header(), "\""), at),
    collapse = "\n"
  )
  suppressMessages(suppressWarnings(rstan::stan_model(stanc_ret = stanc_ret)))
}
