# ==============================================================================
# Julia: running a model
# ==============================================================================
# simulate() and ensemble() send the code of a model (see compile_julia.R) and the
# run settings to SystemDynamicsBuildR.jl, which runs the model and writes the
# results to a binary file: blocks of numbers, each the number of values and then
# the values, all doubles (see write_block() in src/run.jl). Julia returns its
# warnings, e.g. when the solver stopped early.


#' Simulate stock-and-flow model in Julia
#'
#' @inheritParams simulate.stockflow
#' @param only_stocks If `TRUE`, save only the stocks.
#' @param vars Names of the variables to save, or `NULL` for all.
#'
#' @returns Object of class [`simulate_stockflow`][simulate.stockflow()]
#' @noRd
simulate_julia <- function(object, only_stocks, vars = NULL, quiet = FALSE) {
  code <- julia_script(object)
  object <- code[["object"]]
  script <- paste0(code[["model"]], "\n", code[["setup"]])
  stocks <- get_variables_by_type(object, "stock")[["name"]]
  constants <- get_variables_by_type(object, "constant")[["name"]]
  recorded <- object[["assemble"]][["intermediaries"]][["names"]]
  keep <- julia_keep(recorded, only_stocks, vars)
  run <- julia_run_settings(object)

  start_julia(quiet = quiet)
  path <- tempfile(fileext = ".bin")
  on.exit(remove_files(path), add = TRUE)

  tryCatch(
    {
      start_t <- Sys.time()
      warnings <- julia_call(
        "SystemDynamicsBuildR.run_simulation", path, code[["model"]], code[["setup"]],
        julia_arg(as.vector(code[["values"]][["values"]])), length(stocks), julia_arg(keep),
        julia_arg(constants), run[["method"]], run[["start"]], run[["stop"]],
        run[["dt"]], run[["save_kind"]], julia_arg(run[["save_value"]]),
        julia_arg(run[["seed"]])
      )
      blocks <- read_julia_blocks(path)
      end_t <- Sys.time()

      save_t <- blocks[[1]]
      columns <- c(stocks, recorded[keep])
      out <- matrix(blocks[[6]], nrow = length(save_t))
      shown <- c(rep(TRUE, length(stocks)), blocks[[5]] == 1)
      df <- data.frame(
        time = rep(save_t, sum(shown)),
        variable = rep(columns[shown], each = length(save_t)),
        value = as.vector(out[, shown]),
        stringsAsFactors = FALSE
      )
      df <- filter_sim_df_vars(df, vars)
      rownames(df) <- NULL

      init <- stats::setNames(blocks[[4]], stocks)
      constants <- stats::setNames(blocks[[3]], julia_value_names(constants, blocks[[2]]))

      julia_warn(warnings)
      new_simulate_stockflow(
        success = TRUE,
        object = object,
        df = df,
        init = init,
        constants = constants,
        script = script,
        duration = end_t - start_t
      )
    },
    error = function(e) {
      # simulate() turns this into an error with the message below
      new_simulate_stockflow(
        success = FALSE,
        error_message = conditionMessage(e),
        script = script,
        object = object
      )
    }
  )
}


#' Run ensemble simulation via Julia
#'
#' Called by [ensemble()] when language is Julia. Julia runs the simulations, on
#' as many threads as it was started with (see [use_julia()]), and computes the
#' statistics.
#'
#' @inheritParams ensemble
#' @param n_conditions Integer; number of conditions.
#' @param total_sims Integer; total simulations across all conditions.
#'
#' @returns Object of class [`ensemble_stockflow`][ensemble()]
#' @noRd
ensemble_julia <- function(object, n, save_sims, conditions, cross,
                           quantiles, summary_stats, only_stocks, vars = NULL,
                           quiet, n_conditions, total_sims) {
  grid <- ensemble_grid(conditions, cross)
  code <- julia_script(object, grid)
  object <- code[["object"]]
  script <- paste0(code[["model"]], "\n", code[["setup"]])
  stocks <- get_variables_by_type(object, "stock")[["name"]]
  constants <- get_variables_by_type(object, "constant")[["name"]]
  recorded <- object[["assemble"]][["intermediaries"]][["names"]]
  keep <- julia_keep(recorded, only_stocks, vars)
  run <- julia_run_settings(object)
  # In catalog order, as the R backend
  summary_stats <- intersect(names(ensemble_stat_funs()), summary_stats)

  start_julia(quiet = quiet)
  path <- tempfile(fileext = ".bin")
  on.exit(remove_files(path), add = TRUE)

  tryCatch(
    {
      start_t <- Sys.time()
      warnings <- julia_call(
        "SystemDynamicsBuildR.run_ensemble", path, code[["model"]], code[["setup"]],
        # The values per condition, one condition after the other
        julia_arg(as.vector(code[["values"]][["values"]])), n_conditions, n, length(stocks),
        julia_arg(keep), julia_arg(constants), run[["method"]], run[["start"]],
        run[["stop"]], run[["dt"]], run[["save_kind"]], julia_arg(run[["save_value"]]),
        julia_arg(run[["seed"]]), save_sims, summary_stats, julia_arg(quantiles)
      )
      blocks <- read_julia_blocks(path)
      end_t <- Sys.time()

      out <- julia_ensemble_results(
        blocks,
        n = n, n_conditions = n_conditions, save_sims = save_sims,
        columns = c(stocks, recorded[keep]), n_stocks = length(stocks),
        constants = constants, vars = vars,
        stat_names = c(summary_stats, quantile_names(quantiles))
      )

      julia_warn(warnings)
      if (!quiet) {
        elapsed <- round(as.numeric(end_t) - as.numeric(start_t), 4)
        cli::cli_inform(c(
          "v" = "Ensemble simulation completed in {.val {elapsed}} seconds."
        ))
      }

      new_ensemble_stockflow(
        success = TRUE,
        df = out[["df"]],
        summary = out[["summary"]],
        n = n,
        n_total = total_sims,
        n_conditions = n_conditions,
        conditions = if (!is.null(grid)) cbind(condition = seq_len(nrow(grid)), grid),
        init = out[["init"]],
        constants = out[["constants"]],
        script = script,
        duration = end_t - start_t,
        cross = cross,
        quantiles = quantiles,
        object = object
      )
    },
    error = function(e) {
      # ensemble() turns this into an error with the message below
      new_ensemble_stockflow(
        success = FALSE,
        error_message = conditionMessage(e),
        script = script,
        object = object
      )
    }
  )
}


#' The data frames of an ensemble, from the blocks Julia wrote
#'
#' The blocks are: the save times, the number of values of each constant, whether
#' each kept auxiliary and flow is a number; per condition the statistics of the
#' results and, with `save_sims`, the results of its runs; the constants and the
#' initial values per run; per condition their statistics; the runs that failed.
#'
#' @param blocks List of numeric vectors, from read_julia_blocks().
#' @param columns Names of the columns of the results: the stocks, then the kept
#'   auxiliaries and flows.
#' @param n_stocks Number of stocks.
#' @param constants Names of the constants.
#' @param stat_names Names of the statistics, then of the quantiles.
#' @inheritParams ensemble_julia
#'
#' @returns List with `df`, `summary`, `init` and `constants`, as
#'   assemble_ensemble_results_r() makes them.
#' @noRd
julia_ensemble_results <- function(blocks, n, n_conditions, save_sims, columns,
                                   n_stocks, constants, vars, stat_names) {
  i <- 0L
  take <- function() {
    i <<- i + 1L
    blocks[[i]]
  }
  # One block after the other: each take() in a statement of its own, as an
  # argument would not be evaluated if the function did not use it
  save_t <- take()
  const_lens <- take()
  numeric <- take()
  stats <- runs <- vector("list", n_conditions)
  for (cond in seq_len(n_conditions)) {
    stats[[cond]] <- take()
    if (save_sims) runs[[cond]] <- take()
  }
  consts <- take()
  inits <- take()
  const_stats <- init_stats <- vector("list", n_conditions)
  for (cond in seq_len(n_conditions)) {
    const_stats[[cond]] <- take()
    init_stats[[cond]] <- take()
  }
  failed <- take()
  const_names <- julia_value_names(constants, const_lens)

  nt <- length(save_t)
  ncol <- length(columns)
  stock_names <- columns[seq_len(n_stocks)]
  # Columns that are numbers, and requested
  shown <- c(rep(TRUE, n_stocks), numeric == 1)
  if (!is.null(vars)) shown <- shown & columns %in% vars
  # Runs per condition, and whether they failed
  run_ok <- !seq_len(n * n_conditions) %in% failed
  cond_ok <- vapply(seq_len(n_conditions), function(cond) {
    any(run_ok[(cond - 1) * n + seq_len(n)])
  }, logical(1))

  stats_df <- function(values, cond, variables, times = NULL) {
    m <- matrix(values, ncol = length(stat_names), dimnames = list(NULL, stat_names))
    df <- data.frame(
      condition = rep(cond, length(variables)), variable = variables,
      stringsAsFactors = FALSE
    )
    if (!is.null(times)) df[["time"]] <- times
    df <- cbind(df, as.data.frame(m))
    if ("missing_count" %in% stat_names) df[["missing_count"]] <- as.integer(df[["missing_count"]])
    df
  }
  sorted <- function(df, by) {
    if (nrow(df) == 0) {
      return(summarise_by(df, by, character(0), numeric(0), stat_names))
    }
    df <- df[do.call(order, c(unname(as.list(df[by])), method = "radix")), , drop = FALSE]
    rownames(df) <- NULL
    df
  }

  # Statistics of the results
  rows <- rep(shown, each = nt)
  summary <- do.call(rbind, lapply(which(cond_ok), function(cond) {
    df <- stats_df(stats[[cond]], cond, rep(columns, each = nt), rep(save_t, ncol))
    df[rows, , drop = FALSE]
  }))
  summary <- sorted(summary %||% stats_df(numeric(0), integer(0), character(0), numeric(0)),
    c("condition", "variable", "time")
  )

  # Statistics of the constants and initial values
  value_stats <- function(values, names) {
    df <- do.call(rbind, lapply(which(cond_ok), function(cond) {
      stats_df(values[[cond]], cond, names)
    }))
    sorted(df %||% stats_df(numeric(0), integer(0), character(0)), c("condition", "variable"))
  }
  out <- list(
    summary = summary,
    init = list(summary = value_stats(init_stats, stock_names)),
    constants = list(summary = value_stats(const_stats, const_names)),
    df = NULL
  )

  if (save_sims) {
    sims <- rep(seq_len(n), n_conditions)
    conds <- rep(seq_len(n_conditions), each = n)
    # The results of the runs, as the R backend orders them: by condition, run,
    # variable and time
    out[["df"]] <- do.call(rbind, lapply(seq_len(n_conditions), function(cond) {
      ok <- run_ok[(cond - 1) * n + seq_len(n)]
      rows <- rep(rep(shown, each = nt), n) & rep(ok, each = nt * ncol)
      df <- data.frame(
        time = rep(save_t, ncol * n)[rows],
        variable = rep(rep(columns, each = nt), n)[rows],
        value = runs[[cond]][rows],
        sim = rep(seq_len(n), each = nt * ncol)[rows],
        condition = rep(cond, sum(rows)),
        stringsAsFactors = FALSE
      )
      df
    }))
    rownames(out[["df"]]) <- NULL

    values_df <- function(values, names) {
      rows <- rep(run_ok, each = length(names))
      data.frame(
        sim = rep(sims, each = length(names))[rows],
        condition = rep(conds, each = length(names))[rows],
        variable = rep(names, n * n_conditions)[rows],
        value = values[rows],
        stringsAsFactors = FALSE
      )
    }
    out[["init"]][["df"]] <- values_df(inits, stock_names)
    out[["constants"]][["df"]] <- values_df(consts, const_names)
  }

  out
}


#' Which auxiliaries and flows to save
#'
#' @param recorded Names of the auxiliaries and flows the model function records.
#' @inheritParams simulate_julia
#' @returns Their indices, or `NULL` for none.
#' @noRd
julia_keep <- function(recorded, only_stocks, vars) {
  if (isTRUE(only_stocks) || length(recorded) == 0) {
    return(NULL)
  }
  keep <- if (is.null(vars)) seq_along(recorded) else which(recorded %in% vars)
  if (length(keep) == 0) NULL else keep
}


#' The settings of a run, as Julia takes them
#' @noRd
julia_run_settings <- function(object) {
  ss <- object[["sim_settings"]]
  schedule <- save_schedule(ss)
  list(
    method = ss[["method"]],
    start = as.numeric(ss[["start"]]),
    stop = as.numeric(ss[["stop"]]),
    dt = as.numeric(ss[["dt"]]),
    save_kind = schedule[["type"]],
    save_value = if (!is.null(schedule[["value"]])) as.numeric(schedule[["value"]]),
    seed = if (!is.null(ss[["seed"]])) as.numeric(ss[["seed"]])
  )
}


#' Names of the values of the constants, as `unlist()` names them in R
#'
#' @param names Names of the constants.
#' @param lens Number of values of each (0 for one that is not a number).
#' @returns Character vector: the name of a constant with one value, the name with
#'   1, 2, ... appended for one with more.
#' @noRd
julia_value_names <- function(names, lens) {
  unlist(lapply(seq_along(names), function(i) {
    if (lens[i] == 0) {
      character(0)
    } else if (lens[i] == 1) {
      names[i]
    } else {
      paste0(names[i], seq_len(lens[i]))
    }
  }), use.names = FALSE) %||% character(0)
}


#' Column names of the quantiles in an ensemble summary
#' @noRd
quantile_names <- function(quantiles) {
  if (length(quantiles) > 0) paste0("quant", seq_along(quantiles)) else character(0)
}


#' An argument for Julia: `NULL` for an empty vector
#'
#' JuliaConnectoR passes `NULL` as `nothing`, which SystemDynamicsBuildR.jl reads
#' as no values, whatever their type.
#' @noRd
julia_arg <- function(x) {
  if (length(x) == 0) NULL else x
}


#' Start Julia for a run, unless it is running
#'
#' use_julia() says when Julia is already running, which a user who calls it may
#' want to know, but not on every run.
#'
#' @inheritParams use_julia
#' @noRd
start_julia <- function(quiet = FALSE) {
  # Checks the flag first: is_julia_init() would start a bare Julia session
  if (isTRUE(.sdbuildR_env[["jl"]][["initialized"]])) {
    # Should Julia have stopped (e.g. JuliaConnectoR::stopJulia()), the check
    # starts it again with these options. They are kept, as working them out
    # takes longer than the check itself.
    opts <- .sdbuildR_env[["jl"]][["opts"]] %||% jl_startup_opts()
    if (is_julia_init(opts)) {
      .sdbuildR_env[["jl"]][["opts"]] <- opts
      return(invisible())
    }
  }
  use_julia(quiet = quiet)
}


#' Call a Julia function
#'
#' @param name Name of the function, with its module.
#' @param ... Arguments.
#' @noRd
julia_call <- function(name, ...) {
  JuliaConnectoR::juliaCall(name, ...)
}


#' Read the binary file of results Julia wrote
#'
#' @param path Path to the file.
#' @returns List of numeric vectors, one per block.
#' @noRd
read_julia_blocks <- function(path) {
  x <- readBin(path, what = "double", n = file.size(path) / 8)
  blocks <- list()
  i <- 1
  while (i <= length(x)) {
    n <- x[[i]]
    blocks[[length(blocks) + 1L]] <- x[i + seq_len(n)]
    i <- i + n + 1
  }
  blocks
}


#' Show the warnings of a Julia run
#'
#' The first line of a warning is its message, the other lines details.
#' @noRd
julia_warn <- function(warnings) {
  # Not cli markup (e.g. Julia's `Vector{Float64}`)
  escape <- function(x) gsub("}", "}}", gsub("{", "{{", x, fixed = TRUE), fixed = TRUE)
  for (w in warnings) {
    lines <- escape(strsplit(w, "\n", fixed = TRUE)[[1]])
    cli::cli_warn(c("!" = lines[1], stats::setNames(lines[-1], rep("i", length(lines) - 1))))
  }
  invisible()
}
