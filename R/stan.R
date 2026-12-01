#' Load and compile an EpiNow2 cmdstanr model
#'
#' The function has been adapted from a similar function in the epinowcast
#' package (Copyright holder: epinowcast authors, under MIT License).
#'
#' @param model A character string indicating the model to use. Needs to be
#' present in `dir` (with extension `.stan`). Defaults to "estimate_infections".
#'
#' @param dir A character string specifying the path to any stan
#' files to include in the model. If missing the package default is used.
#'
#' @param verbose Logical, defaults to `TRUE`. Should verbose
#' messages be shown.
#'
#' @param ... Additional arguments passed to [cmdstanr::cmdstan_model()].
#'
#' @details Passes [epinow2_stan_header()] as `user_header` unless one is
#' given in `...`.
#'
#' @importFrom cli cli_inform col_blue
#' @return A `cmdstanr` model.
#' @export
epinow2_cmdstan_model <- function(model = "estimate_infections",
                                  dir = system.file(
                                    "stan",
                                    package = "EpiNow2"
                                  ),
                                  verbose = FALSE,
                                  ...) {
  model_file <- file.path(
    dir, paste0(model, ".stan")
  )
  if (verbose) {
    cli_inform("Using model {col_blue(model)}.")
    cli_inform("{.var dir} is {.file {dir}}.")
  }

  monitor <- suppressMessages
  if (verbose) {
    monitor <- function(x) {
      x
    }
  }
  model_args <- list(model_file, include_paths = dir, dir = tempdir(), ...)
  if (!"user_header" %in% names(model_args)) {
    model_args$user_header <- epinow2_stan_header()
  }
  model <- monitor(do.call(cmdstanr::cmdstan_model, model_args))
  model
}

#' Path to the C++ header used by the EpiNow2 Stan models
#'
#' @description
#' Models that include `inst/stan/functions` need this header, which
#' implements Stan functions declared there without a body.
#'
#' @return A character string with the path to the header.
#' @export
#' @examples
#' epinow2_stan_header()
epinow2_stan_header <- function() {
  system.file("include", "epinow2.hpp", package = "EpiNow2", mustWork = TRUE)
}

#' Load an EpiNow2 model with the stanli backend
#'
#' @description `r lifecycle::badge("experimental")`
#' Prepares a model for [stanli](https://github.com/seantalts/stanli), which
#' compiles Stan programs without a C++ toolchain. stanli builds a model
#' together with its data, so the model is built when it is fitted, and
#' this returns its code.
#'
#' stanli cannot use the package's C++ header ([epinow2_stan_header()]), so
#' the functions it implements are given pure Stan definitions from
#' `inst/stan/stanli` instead. These compute the same values and gradients,
#' more slowly.
#'
#' @inheritParams epinow2_cmdstan_model
#' @return An object of class `epinow2_stanli_model`, a list with the model
#' name, its code and the directory its `#include` statements are resolved
#' from.
#' @export
epinow2_stanli_model <- function(model = "estimate_infections",
                                 dir = system.file(
                                   "stan",
                                   package = "EpiNow2"
                                 ),
                                 verbose = FALSE) {
  check_stanli_installed()
  if (verbose) {
    cli_inform("Using model {col_blue(model)}.")
    cli_inform("{.var dir} is {.file {dir}}.")
  }
  structure(
    list(
      model = model,
      code = stanli_model_code(model, dir),
      include_paths = dir
    ),
    class = "epinow2_stanli_model"
  )
}

#' Stan code of a model with definitions for the C++ functions
#'
#' @description
#' Adds an `#include` of `stanli/<file>` at the end of the functions block for
#' each `functions/<file>` the model includes and that has a counterpart in
#' `stanli`. Those files define, in pure Stan, the functions that
#' `functions/<file>` only declares.
#'
#' @inheritParams epinow2_stanli_model
#' @return A character string with the model code.
#' @keywords internal
stanli_model_code <- function(model, dir) {
  code <- readLines(file.path(dir, paste0(model, ".stan")), warn = FALSE)
  block_start <- grep("^\\s*functions\\s*\\{", code)[1]
  if (!is.na(block_start)) {
    block_end <- block_start + grep("^\\}", code[-seq_len(block_start)])[1]
    block <- code[block_start:block_end]
    included <- sub(
      "^\\s*#include\\s+functions/(.+)\\s*$", "\\1",
      grep("^\\s*#include\\s+functions/", block, value = TRUE)
    )
    definitions <- file.path("stanli", included)
    definitions <- definitions[file.exists(file.path(dir, definitions))]
    if (length(definitions) > 0) {
      code <- append(
        code, paste("#include", definitions), after = block_end - 1
      )
    }
  }
  paste(code, collapse = "\n")
}

#' Check that stanli and its runtime are installed
#'
#' @importFrom cli cli_abort
#' @return Invisibly `TRUE`; errors if stanli or its runtime is not
#' installed.
#' @keywords internal
check_stanli_installed <- function() {
  # nolint next: missing_package_linter.
  if (!requireNamespace("stanli", quietly = TRUE)) {
    cli_abort(
      c(
        "x" = "The {col_blue('stanli')} R package is not installed.",
        "i" = "Install it from {.url https://seantalts.r-universe.dev}."
      )
    )
  }
  if (!stanli::stanli_available()) { # nolint: namespace_linter.
    cli_abort(
      c(
        "x" = "The {col_blue('stanli')} runtime is not installed.",
        "i" = "Install it with {.code stanli::stanli_install()}."
      )
    )
  }
  invisible(TRUE)
}

#' Load an EpiNow2 rstan model.
#'
#' The models are pre-compiled upon package install and is returned here.
#'
#' @param model A character string indicating the model to use. Needs to be
#' amongst the compiled models shipped with "EpiNow2" (see the `stan` directory
#' for a list). Defaults to "estimate_infections".
#'
#' @return An `rstan` model.
#' @keywords internal
epinow2_rstan_model <- function(model = "estimate_infections") {
  stanmodels[[model]]
}

##' Return a stan model object for the appropriate backend
##'
##' @param model A character string indicating the model to use. One of
##' "estimate_infections" (default), "simulate_infections",
##' "estimate_secondary", "simulate_secondary", "estimate_truncation",
##' "estimate_dist", or "dist_fit".
##' @inheritParams stan_opts
##' @return A stan model object (\code{rstan::stanmodel},
##'   \code{cmdstanr::CmdStanModel} or \code{epinow2_stanli_model}, depending on
##'   the backend)
##' @importFrom rlang arg_match
##' @keywords internal
epinow2_stan_model <- function(backend = c("rstan", "cmdstanr", "stanli"),
                               model = c(
                                 "estimate_infections",
                                 "simulate_infections",
                                 "estimate_secondary",
                                 "simulate_secondary",
                                 "estimate_truncation",
                                 "estimate_dist",
                                 "dist_fit"
                               )) {
  backend <- arg_match(backend)
  model <- arg_match(model)
  if (backend == "cmdstanr") {
    object <- epinow2_cmdstan_model(model = model)
  } else if (backend == "stanli") {
    object <- epinow2_stanli_model(model = model)
  } else {
    object <- epinow2_rstan_model(model = model)
  }
  object
}

#' Fit a model using the chosen backend.
#'
#' Internal function for dispatch to fitting with NUTS or VB.
#' @inheritParams fit_model_with_nuts
#' @importFrom cli cli_abort
#' @keywords internal
fit_model <- function(args, id = "stan") {
  if (args$method == "sampling") {
    fit <- fit_model_with_nuts(
      args,
      future = args$future,
      max_execution_time = args$max_execution_time, id = id
    )
  } else if (args$method %in% c("vb", "laplace", "pathfinder")) {
    fit <- fit_model_approximate(args, id = id)
  } else {
    cli_abort(
      c(
        "!" = "You supplied method {args$method}, which is unknown.",
        "i" = "Use one of {col_blue(\"sampling\")}, {col_blue(\"vb\")},
      {col_blue(\"laplace\")}, or {col_blue(\"pathfinder\")}."
      )
    )
  }
  fit
}

#' Build Stan arguments and fit an estimation model
#'
#' @description
#' Shared fitting step for the `estimate_*()` functions. Builds the Stan
#' arguments with [create_stan_args()], warns if the truncation distribution
#' is longer than the observed time period, and fits the model with
#' [fit_model()].
#'
#' @param stan A list of stan options as generated by [stan_opts()].
#' @param data A list of stan data as created by [create_stan_data()].
#' @param init Initial conditions passed to the Stan backend, either a
#'   function or a list.
#' @param model Character, name of the model to fit, e.g.
#'   "estimate_infections".
#' @param id Character, identifier used in logging. Defaults to `model`.
#' @param verbose Logical. Should verbose progress messages be shown.
#'   Defaults to `FALSE`.
#' @param time_points Integer length of the observed time period passed to
#'   [check_truncation_length()]. If `NULL` (the default) the check is
#'   skipped.
#' @return A fitted model object as returned by [fit_model()].
#' @keywords internal
fit_estimate_model <- function(stan, data, init, model, id = model,
                               verbose = FALSE, time_points = NULL) {
  stan_args <- create_stan_args(
    stan = stan, data = data, init = init, model = model, verbose = verbose
  )
  if (!is.null(time_points)) {
    check_truncation_length(stan_args, time_points = time_points)
  }
  fit_model(stan_args, id = id)
}

#' Construct a fitted model object
#'
#' @description
#' Combines the components of a fitted model into a list with class
#' `c(class, "epinowfit", "list")`.
#'
#' @param ... Named components of the object, in the order they should
#'   appear.
#' @param class Character, the model-specific class.
#' @return A list of class `c(class, "epinowfit", "list")`.
#' @keywords internal
new_epinowfit <- function(..., class) {
  out <- list(...)
  class(out) <- c(class, "epinowfit", class(out))
  out
}
