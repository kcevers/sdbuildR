#' Simulate stock-and-flow model in R
#'
#' @inheritParams simulate.stockflow
#'
#' @returns List with variables created in the simulation script
#' @noRd
#'
simulate_r <- function(object,
                       only_stocks,
                       vars = NULL) {
  # Compile script without plot - returns list with script and modified object
  result <- compile(object,
    only_stocks = only_stocks,
    vars = vars
  )
  script <- result$script
  object <- result$object # Get updated object with cache populated
  seed_nr <- object[["sim_settings"]][["seed"]]


  # Evaluate script
  sim <- tryCatch(
    {
      start_t <- Sys.time()

      # Create a new environment to collect variables
      envir <- new.env()

      # Evaluate script
      do_run <- function() {
        eval(parse(text = script), envir = envir)
      }

      if (is.null(seed_nr)) do_run() else withr::with_seed(as.numeric(seed_nr), do_run())

      end_t <- Sys.time()

      # if (verbose) {
      #   elapsed <- round(as.numeric(end_t) - as.numeric(start_t), 4)
      #   cli::cli_inform(c(
      #     "v" = "Simulation completed in {.val {elapsed}} seconds."
      #   ))
      # }

      df <- envir[[P[["sim_df_name"]]]]
      df <- filter_sim_df_vars(df, vars)
      init <- unlist(envir[[P[["initial_value_name"]]]])
      constants <- unlist(Filter(Negate(is.function), envir[[P[["parameter_name"]]]]))

      new_simulate_stockflow(
        success = TRUE,
        object = object, # Return object with cache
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
        error_message = describe_simulation_error(e, object),
        script = script,
        object = object
      )
    }
  )

  sim
}


#' Solve a model with a fixed-step method, saving the outputs of the steps taken
#'
#' Generated R code calls this instead of `deSolve::ode()` when the model saves
#' auxiliaries and flows and the method takes fixed steps (euler, rk2, rk4).
#' deSolve computes such outputs by calling the model function again at every
#' saved time after the run. With random numbers in the model, those are new
#' draws, not the values that moved the stocks. Here deSolve only gets the
#' derivatives, and each saved time keeps the state and outputs of the last call
#' at that time: for these methods, the first stage of the step from that time,
#' at the saved state. A time without such a call, such as the final time, gets
#' one more call, as deSolve would make. So does a time whose kept call was at
#' another state, which makes any change in how deSolve calls the model fall
#' back to deSolve's own behaviour.
#'
#' Keeps one call per saved time, so it needs about as much memory as the
#' output itself. Uses only base R and deSolve, as export_model() copies it into
#' standalone scripts.
#'
#' @param func,y,times,parms,method As in deSolve::ode().
#' @returns Matrix with the columns deSolve::ode() returns: time, states and
#'   outputs.
#' @noRd
ode_fixed_step <- function(func, y, times, parms, method) {
  n_times <- length(times)
  kept_y <- vector("list", n_times)
  kept_out <- vector("list", n_times)
  # The saved time the calls have reached. Calls only move forward in time, so
  # a call can only be at this saved time or between it and the next.
  k <- 1L
  record <- function(t, y, parms) {
    res <- func(t, y, parms)
    while (k < n_times && times[[k]] < t) k <<- k + 1L
    if (t == times[[k]]) {
      kept_y[[k]] <<- y
      # `[<-` with list() keeps a NULL (nothing to save) in place; `[[<-` would
      # remove the element, which takes time for each step
      kept_out[k] <<- list(unlist(res[-1L]))
    }
    res[1L]
  }
  out <- deSolve::ode(y = y, times = times, func = record, parms = parms, method = method)

  # Use the kept outputs where the kept call was at the saved state
  idx <- match(out[, 1L], times)
  states <- unname(out[, -1L, drop = FALSE])
  found <- !is.na(idx)
  found[found] <- !vapply(kept_y[idx[found]], is.null, logical(1))
  if (any(found)) {
    call_states <- matrix(unlist(kept_y[idx[found]], use.names = FALSE),
      ncol = ncol(states), byrow = TRUE
    )
    same <- rowSums(call_states != states[found, , drop = FALSE]) == 0
    found[found] <- !is.na(same) & same
  }
  outputs <- vector("list", nrow(out))
  outputs[found] <- kept_out[idx[found]]
  for (i in which(!found)) {
    y_i <- states[i, ]
    names(y_i) <- names(y)
    outputs[[i]] <- unlist(func(out[i, 1L], y_i, parms)[-1L])
  }
  cbind(out, do.call(rbind, outputs))
}
