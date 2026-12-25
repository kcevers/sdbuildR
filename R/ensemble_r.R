# Summary statistics that ensemble() can compute, in the order of their columns.
# The choices for `central` and `spread` become some of these (see
# resolve_ensemble_stats()). The Julia backend has the same ones (see
# `STATISTICS` in src/run.jl of SystemDynamicsBuildR.jl).
.ensemble_stats <- c("mean", "median", "sd", "min", "max", "missing_count")


#' Summarize a long data frame by groups
#'
#' Sorts the values of each group once. The median, range and quantiles are then
#' the values at known positions, which is much faster than computing them for
#' one group at a time.
#'
#' @param df Data frame (or data.table) with a `value` column and the grouping columns.
#' @param by Character vector of grouping column names.
#' @param stats Character vector of summary statistics (see `.ensemble_stats`).
#' @param quantiles Numeric vector of quantile probabilities.
#' @param q_names Character vector of quantile column names.
#' @returns Data frame with the columns `c(by, stats, q_names)`, sorted by `by`.
#' @importFrom data.table .N
#' @importFrom stats sd
#' @noRd
summarise_by <- function(df, by, stats, quantiles, q_names) {
  value <- is_missing <- NULL # columns of `dt`
  dt <- data.table::as.data.table(df)[, c(by, "value"), with = FALSE]
  data.table::set(dt, j = "is_missing", value = is.na(dt[["value"]]))
  data.table::setorderv(dt, c(by, "value"), na.last = TRUE)

  # data.table has fast versions of these functions, but only for `sd()` without
  # `stats::`
  out <- as.data.frame(dt[, list(
    n = .N, missing_count = sum(is_missing),
    mean = mean(value, na.rm = TRUE), sd = sd(value, na.rm = TRUE)
  ), by = by])

  # The row of the first value of each group, and how many rows further the last
  # value is. In a group with only missing values, both are the first.
  first <- cumsum(out[["n"]]) - out[["n"]] + 1
  last <- pmax(out[["n"]] - out[["missing_count"]] - 1, 0)
  sorted <- dt[["value"]]
  quantile_at <- function(p) {
    # Between two values, interpolate as stats::quantile() does
    low <- sorted[first + floor(last * p)]
    high <- sorted[first + ceiling(last * p)]
    weight <- last * p - floor(last * p)
    ifelse(weight == 0 | low == high, low, (1 - weight) * low + weight * high)
  }
  out[c("min", "median", "max", q_names)] <- lapply(c(0, 0.5, 1, quantiles), quantile_at)
  out[c(by, stats, q_names)]
}


#' Run code with a progress bar
#'
#' @param steps Number of steps.
#' @param run Function to run. Its argument is the function to call after each
#'   step.
#' @param quiet Logical; if TRUE, show no progress bar.
#' @param handler A progressr progression handler.
#' @returns What `run` returns.
#' @noRd
with_progress_bar <- function(steps, run, quiet, handler = progressr::handler_cli()) {
  run_with_progress <- function() {
    progress <- progressr::progressor(
      steps = steps,
      label = "Simulations",
      enable = !quiet
    )
    run(progress)
  }

  if (quiet) {
    progressr::without_progress(run_with_progress())
  } else {
    progressr::with_progress(
      run_with_progress(),
      handlers = handler,
      enable = TRUE
    )
  }
}


#' Apply with progressr progress reporting
#'
#' @param X List to iterate over.
#' @param FUN Function to apply to each element of `X`.
#' @param apply_fun Apply function, e.g. [lapply()] or
#'   [future.apply::future_lapply()].
#' @param ... Additional arguments passed to `apply_fun`.
#' @inheritParams with_progress_bar
#' @returns A list, as in [lapply()].
#' @noRd
progressr_lapply <- function(X, FUN, quiet, apply_fun = lapply,
                             handler = progressr::handler_cli(), ...) {
  if (length(X) == 0L) {
    return(apply_fun(X, FUN, ...))
  }

  with_progress_bar(length(X), quiet = quiet, handler = handler, run = function(progress) {
    apply_fun(X, function(x) {
      out <- FUN(x)
      progress()
      out
    }, ...)
  })
}


#' Run ensemble simulation in R
#'
#' Called by [ensemble()] when language is R. With a method that takes fixed
#' steps, runs all simulations at once (see ensemble_vectorized.R), and otherwise
#' separately.
#'
#' @inheritParams ensemble
#' @param n_conditions Integer; number of conditions.
#' @param total_sims Integer; total simulations across all conditions.
#'
#' @returns Object of class [`ensemble_stockflow`][ensemble()]
#' @noRd
ensemble_r <- function(object, n, save_sims, conditions, cross,
                       quantiles, summary_stats, only_stocks, vars = NULL,
                       quiet, n_conditions, total_sims) {
  start_t <- Sys.time()

  # The conditions, and the simulations to run
  grid <- ensemble_grid(conditions, cross)
  tasks <- data.frame(
    condition = rep(seq_len(n_conditions), each = n),
    sim = rep(seq_len(n), times = n_conditions)
  )

  results <- NULL
  if (object[["sim_settings"]][["method"]] %in% .fixed_step_methods) {
    results <- tryCatch(
      run_vectorized(object, tasks, grid, only_stocks, vars, quiet),
      # Running them separately gives the results of the simulations that work,
      # and the error of those that do not
      error = function(e) NULL
    )
  }
  if (is.null(results)) {
    results <- run_separately(object, tasks, grid, only_stocks, vars, quiet)
  }
  end_t <- Sys.time()

  if (results[["n_failed"]] == total_sims) {
    # ensemble() turns this into an error with the message below
    return(new_ensemble_stockflow(
      success = FALSE,
      error_message = results[["error_message"]],
      script = results[["script"]],
      object = object
    ))
  }
  if (results[["n_failed"]] > 0) {
    cli::cli_warn(c(
      "!" = "{results[['n_failed']]}/{total_sims} simulations failed.",
      "i" = "First error: {results[['error_message']]}"
    ))
  }

  if (!quiet) {
    elapsed <- round(as.numeric(end_t) - as.numeric(start_t), 4)
    cli::cli_inform(c(
      "v" = "Ensemble simulation completed in {.val {elapsed}} seconds."
    ))
  }

  assemble_ensemble_results_r(
    results,
    n = n, n_conditions = n_conditions, total_sims = total_sims,
    save_sims = save_sims, vars = vars,
    summary_stats = summary_stats, quantiles = quantiles, cross = cross,
    conditions = if (!is.null(grid)) cbind(condition = seq_len(nrow(grid)), grid),
    object = object, duration = end_t - start_t
  )
}


#' Run each simulation of an ensemble separately
#'
#' Runs the script of [simulate()] for each simulation, in parallel via
#' `future.apply::future_lapply()` if the user set a `future::plan()` with
#' multiple workers.
#'
#' @inheritParams run_vectorized
#'
#' @returns As run_vectorized(), with a `script` per condition. If all
#'   simulations failed, only `n_failed`, `error_message`, and the `script` of the
#'   condition that failed first.
#' @noRd
run_separately <- function(object, tasks, grid, only_stocks, vars, quiet) {
  # Compile once per condition, not per simulation. The base model comes first:
  # the conditions reuse what it has in common with them.
  compiled <- compile(object, only_stocks = only_stocks, vars = vars)
  object <- compiled[["object"]]
  if (is.null(grid)) {
    scripts <- compiled[["script"]]
  } else {
    scripts <- vapply(seq_len(nrow(grid)), function(i) {
      for (name in names(grid)) {
        value <- grid[i, name]
        object <- update(object, !!name, eqn = !!value)
      }
      compile(object, only_stocks = only_stocks, vars = vars)[["script"]]
    }, character(1))
  }
  parsed_scripts <- lapply(scripts, function(script) parse(text = script))

  run <- function(condition) {
    # A worker has to use the function of its own copy of sdbuildR
    eval_sim_script_r <- utils::getFromNamespace("eval_sim_script_r", "sdbuildR")
    eval_sim_script_r(parsed_scripts[[condition]])
  }
  seed <- object[["sim_settings"]][["seed"]]
  run_all <- function() {
    if (future::nbrOfWorkers() > 1L) {
      progressr_lapply(tasks[["condition"]], run,
        quiet = quiet, apply_fun = future.apply::future_lapply,
        future.seed = if (is.null(seed)) TRUE else as.numeric(seed),
        future.packages = c("sdbuildR", "progressr")
      )
    } else {
      progressr_lapply(tasks[["condition"]], run, quiet = quiet)
    }
  }
  failure <- function(error_message, script) {
    list(n_failed = nrow(tasks), error_message = error_message, script = script)
  }
  results <- tryCatch(
    if (is.null(seed)) run_all() else withr::with_seed(as.numeric(seed), run_all()),
    error = function(e) conditionMessage(e)
  )
  if (is.character(results)) {
    return(failure(results, scripts[[1L]]))
  }

  failed <- !vapply(results, `[[`, logical(1), "success")
  if (all(failed)) {
    first <- results[[1L]]
    return(failure(
      describe_simulation_error(first[["error"]], object),
      scripts[[tasks[["condition"]][[1L]]]]
    ))
  }

  error_message <- if (any(failed)) conditionMessage(results[failed][[1L]][["error"]])
  results <- results[!failed]
  tasks <- tasks[!failed, ]
  df <- Map(function(result, condition, sim) {
    result[["df"]][["sim"]] <- sim
    result[["df"]][["condition"]] <- condition
    result[["df"]]
  }, results, tasks[["condition"]], tasks[["sim"]])
  list(
    df = data.table::rbindlist(df, use.names = TRUE),
    init = values_per_run(lapply(results, `[[`, "init"), tasks),
    constants = values_per_run(lapply(results, `[[`, "constants"), tasks),
    n_failed = sum(failed),
    error_message = error_message,
    script = scripts
  )
}


#' Assemble R ensemble results into ensemble_stockflow object
#'
#' @param results Results of the simulations, from run_vectorized() or
#'   run_separately().
#' @param conditions Data frame of conditions or NULL
#' @param duration Time elapsed
#' @inheritParams ensemble_r
#'
#' @returns Object of class [`ensemble_stockflow`][ensemble()]
#' @noRd
assemble_ensemble_results_r <- function(results, n, n_conditions, total_sims,
                                        save_sims, vars, summary_stats,
                                        quantiles, cross, conditions, object,
                                        duration) {
  df <- filter_sim_df_vars(results[["df"]], vars)

  summarise <- function(df, by) {
    summarise_by(df, by,
      stats = summary_stats, quantiles = quantiles, q_names = quantile_names(quantiles)
    )
  }
  # The values of the constants and initial values, and their summary
  values <- function(df) {
    out <- list(summary = summarise(df, c("condition", "variable")))
    if (save_sims) out[["df"]] <- as.data.frame(df)
    out
  }

  new_ensemble_stockflow(
    success = TRUE,
    df = if (save_sims) as.data.frame(df),
    summary = summarise(df, c("condition", "variable", "time")),
    n = n,
    n_total = total_sims,
    n_conditions = n_conditions,
    conditions = conditions,
    init = values(results[["init"]]),
    constants = values(results[["constants"]]),
    script = results[["script"]],
    duration = duration,
    cross = cross,
    quantiles = quantiles,
    object = object
  )
}
