# Correctness fixes found while revising the manuscript

nonneg_model <- function(language = "R") {
  stockflow() |>
    sim_settings(
      stop = 5, dt = 0.1, keep_nonnegative_stock = TRUE, save_by = 1,
      language = language
    ) |>
    stock(X, eqn = 1, non_negative = TRUE) |>
    flow(drain, eqn = 3, from = X)
}

test_that("non-negative stocks are clamped at zero in R", {
  # Used to fail with "object 'init' not found"
  sim <- simulate(nonneg_model("R"), quiet = TRUE)
  x <- as.data.frame(sim, direction = "wide")[["X"]]
  expect_true(all(x >= 0))
  expect_equal(x, c(1, 0, 0, 0, 0, 0), tolerance = 1e-10)

  # Equations see the stock as >= 0, so sqrt() of it never gives NaN
  sfm <- nonneg_model("R") |> flow(f2, eqn = sqrt(X), from = X)
  x <- as.data.frame(simulate(sfm, quiet = TRUE), direction = "wide")[["X"]]
  expect_false(anyNA(x))
  expect_true(all(x >= 0))

  # keep_nonnegative_stock = FALSE ignores the property
  sim <- simulate(sim_settings(nonneg_model("R"), keep_nonnegative_stock = FALSE), quiet = TRUE)
  expect_lt(min(as.data.frame(sim, direction = "wide")[["X"]]), 0)
})

test_that("non-negative stocks are clamped at zero in Julia, as in R", {
  skip_if_julia_not_ready()
  # Used to oscillate: 1, 0.2, 0.4, 0.1, 0.2, 0.4
  sim <- simulate(nonneg_model("Julia"), quiet = TRUE)
  x <- as.data.frame(sim, direction = "wide")[["X"]]
  expect_true(all(x >= 0))
  expect_equal(x, c(1, 0, 0, 0, 0, 0), tolerance = 1e-10)

  # sqrt() of a stock at zero used to be a DomainError risk
  sfm <- nonneg_model("Julia") |> flow(f2, eqn = sqrt(X), from = X)
  x <- as.data.frame(simulate(sfm, quiet = TRUE), direction = "wide")[["X"]]
  expect_true(all(x >= 0))
})

test_that("sqrt() of a negative stock is NaN in R and in Julia", {
  skip_if_julia_not_ready()
  # Julia's sqrt() throws an error instead
  sfm <- stockflow() |>
    sim_settings(stop = 1, dt = 0.1, only_stocks = FALSE) |>
    stock(X, eqn = -1) |>
    aux(root, eqn = sqrt(X)) |>
    flow(inflow, eqn = 0, to = X)
  r <- suppressWarnings(simulate(sfm, quiet = TRUE))
  j <- simulate(sim_settings(sfm, language = "Julia"), quiet = TRUE)
  expect_true(all(is.nan(as.data.frame(r, direction = "wide")[["root"]])))
  expect_true(all(is.nan(as.data.frame(j, direction = "wide")[["root"]])))
})

lookup_model <- function(interpolation, extrapolation) {
  # X runs from 0 to 6, beyond the lookup's points on both sides. The points lie
  # between the steps of X, where rounding cannot decide which side X is on.
  stockflow() |>
    sim_settings(start = 0, stop = 6, dt = 0.1, only_stocks = FALSE) |>
    stock(X, eqn = 0) |>
    flow(inflow, eqn = 1, to = X) |>
    lookup(gf,
      xpts = c(1.05, 3.05, 5.05), ypts = c(10, 30, 20),
      interpolation = interpolation, extrapolation = extrapolation
    ) |>
    aux(y, eqn = gf(X))
}

test_that("lookups with extrapolation = 'NA' give NA outside their points", {
  sfm <- lookup_model("linear", "NA")
  expect_equal(sfm$variables$extrapolation[sfm$variables$name == "gf"], "NA")
  d <- as.data.frame(simulate(sfm, quiet = TRUE), direction = "wide")
  y <- d$y[match(c(0.5, 2, 5.5), round(d$time, 10))]
  expect_equal(y, c(NA, 19.5, NA))
})

test_that("a lookup with a source is saved under its own name", {
  sfm <- stockflow() |>
    stock(S, eqn = 1) |>
    lookup(effect, xpts = c(0, 10), ypts = c(0, 20), source = S) |>
    flow(growth, eqn = "effect", to = S) |>
    sim_settings(stop = 1, dt = 0.1, only_stocks = FALSE)
  expect_effect <- function(sfm) {
    df <- as.data.frame(simulate(sfm, quiet = TRUE), direction = "wide")
    expect_setequal(names(df), c("time", "S", "effect", "growth"))
    expect_equal(df$effect, 2 * df$S)
    only_effect <- as.data.frame(simulate(sfm, vars = "effect", quiet = TRUE))
    expect_equal(only_effect$value, df$effect)
  }
  expect_effect(sfm)
  skip_if_julia_not_ready()
  expect_effect(sim_settings(sfm, language = "Julia"))
})

test_that("text in a model does not turn its numbers into text", {
  sfm <- stockflow() |>
    stock(S, eqn = 1) |>
    constant(mode, eqn = "'fast'") |>
    constant(k, eqn = 0.5) |>
    aux(size, eqn = "ifelse(S > 1.2, 'large', 'small')") |>
    aux(is_large, eqn = "size == 'large'") |>
    flow(growth, eqn = "if (mode == 'fast') k * S else 0", to = S) |>
    sim_settings(stop = 1, dt = 0.1, only_stocks = FALSE)
  for (method in c("euler", "lsoda")) {
    sim <- simulate(sim_settings(sfm, method = method), quiet = TRUE)
    expect_equal(sim$constants, c(k = 0.5))
    df <- as.data.frame(sim, direction = "wide")
    expect_equal(df$growth, 0.5 * df$S)
    expect_equal(df$is_large, as.numeric(df$S > 1.2))
    expect_true(all(is.na(df$size)))
  }
})

test_that("lookups give the same values in R and in Julia", {
  skip_if_julia_not_ready()
  for (interpolation in c("linear", "constant")) {
    for (extrapolation in c("nearest", "NA")) {
      sfm <- lookup_model(interpolation, extrapolation)
      r <- as.data.frame(simulate(sfm, quiet = TRUE), direction = "wide")
      j <- as.data.frame(
        simulate(sim_settings(sfm, language = "Julia"), quiet = TRUE),
        direction = "wide"
      )
      expect_equal(j$y, r$y, info = paste(interpolation, extrapolation))
    }
  }
})

test_that("a failed simulation is an error carrying the original message", {
  bad <- stockflow() |>
    stock(X, eqn = 1) |>
    flow(out, eqn = "sqrt('a')", from = X)
  err <- expect_error(simulate(bad, quiet = TRUE), class = "sdbuildR_simulation_error")
  expect_match(conditionMessage(err), "non-numeric argument")
  expect_false(err$sim$success)
  expect_true(nzchar(err$sim$script))
  # The message names the equation that failed
  expect_match(conditionMessage(err), "In the equation of flow `out`, `sqrt(\"a\")` failed", fixed = TRUE)
})

test_that("a failed R ensemble names the equation and carries the script", {
  bad <- stockflow() |>
    stock(X, eqn = 1) |>
    flow(out, eqn = "sqrt('a')", from = X)
  err <- expect_error(ensemble(bad, n = 2, quiet = TRUE), class = "sdbuildR_simulation_error")
  expect_match(conditionMessage(err), "In the equation of flow `out`, `sqrt(\"a\")` failed", fixed = TRUE)
  # The hint to see the script only appears when there is a script
  expect_true(nzchar(err$sim$script))
  expect_match(conditionMessage(err), "rlang::last_error()$sim$script", fixed = TRUE)
})

test_that("a successful R ensemble keeps its script", {
  model <- stockflow() |>
    stock(X, eqn = 1) |>
    constant(k, eqn = 0.1) |>
    flow(out, eqn = "k * X", from = X) |>
    sim_settings(stop = 1, dt = 0.1)

  ens <- ensemble(model, n = 2, quiet = TRUE)
  expect_type(ens$script, "character")
  expect_length(ens$script, 1)
  expect_true(nzchar(ens$script))

  # One script for all conditions, as all simulations run at once
  ens2 <- ensemble(model, n = 2, conditions = list(k = c(0.1, 0.2)), quiet = TRUE)
  expect_length(ens2$script, 1)

  # One script per condition, with a method that adapts its steps
  ens3 <- ensemble(model, n = 2, conditions = list(k = c(0.1, 0.2)), quiet = TRUE, method = "lsoda")
  expect_length(ens3$script, 2)
  expect_false(identical(ens3$script[1], ens3$script[2]))
})

test_that("a failing call is traced to the equations that contain it", {
  model <- stockflow() |>
    stock(X, eqn = 1) |>
    aux(a, eqn = "2 * sqrt('a') + m[, 1]") |>
    flow(out, eqn = "X", from = X)
  e <- simpleError("boom", call = quote(sqrt("a")))
  expect_equal(
    describe_simulation_error(e, model),
    "In the equation of auxiliary `a`, `sqrt(\"a\")` failed:\nboom"
  )
  # Errors outside the equations keep their message
  expect_equal(describe_simulation_error(simpleError("boom"), model), "boom")
  e2 <- simpleError("boom", call = quote(log("b")))
  expect_equal(describe_simulation_error(e2, model), "boom")
})

test_that("model problems are reported as errors of the function the user called", {
  bad <- stockflow() |>
    stock(X, eqn = 1) |>
    flow(out, eqn = X * undefined_thing, from = X)
  err <- expect_error(simulate(bad, quiet = TRUE), "Model has 1 problem")
  expect_equal(rlang::call_name(err$call), "simulate")
})

test_that("verify() reports a failed simulation as a failed test", {
  bad <- stockflow() |>
    stock(X, eqn = 1) |>
    flow(out, eqn = "sqrt('a')", from = X) |>
    unit_test(expr = all(X >= 0))
  res <- verify(bad)
  expect_equal(res$results[[1]]$status, "error")
  expect_match(res$results[[1]]$message, "Simulation failed")
})

test_that("adaptive Julia solvers adapt their step size", {
  skip_if_julia_not_ready()
  # dX/dt = -50 X with dt = 0.1: a fixed-step Tsit5 blows up (it used to give
  # X(2) ~ 1e20), an adaptive one does not.
  stiff <- stockflow() |>
    sim_settings(stop = 2, dt = 0.1, method = "rk45dp7", save_by = 1) |>
    stock(X, eqn = 1) |>
    flow(out, eqn = 50 * X, from = X)
  x_r <- as.data.frame(simulate(stiff, quiet = TRUE), direction = "wide")[["X"]]
  stiff_j <- suppressWarnings(sim_settings(stiff, language = "Julia")) # no exact rk45dp7
  x_j <- as.data.frame(simulate(stiff_j, quiet = TRUE), direction = "wide")[["X"]]
  expect_lt(max(abs(x_r)[-1]), 1e-3)
  expect_lt(max(abs(x_j)[-1]), 1e-3)
})

test_that("Julia's fixed-step methods step dt, as deSolve's", {
  skip_if_julia_not_ready()
  # SystemDynamicsBuildR.jl tests the step settings of each method
  sfm <- stockflow() |>
    sim_settings(stop = 2, dt = 0.1, method = "euler") |>
    stock(X, eqn = 1) |>
    flow(out, eqn = X, from = X)
  x_r <- as.data.frame(simulate(sfm, quiet = TRUE), direction = "wide")[["X"]]
  sfm_j <- sim_settings(sfm, language = "Julia")
  expect_equal(sfm_j$sim_settings$method, "Euler()")
  x_j <- as.data.frame(simulate(sfm_j, quiet = TRUE), direction = "wide")[["X"]]
  expect_equal(x_r, 0.9^(0:20))
  expect_equal(x_j, x_r)
})

test_that("flow noise written as sigma * rnorm(1) / sqrt(dt) does not depend on dt", {
  noise_var <- function(dt) {
    sfm <- stockflow() |>
      sim_settings(stop = 400, dt = dt, save_by = 1, seed = 1) |>
      stock(A, eqn = 0) |>
      flow(fA, eqn = rnorm(1) / sqrt(dt), to = A)
    stats::var(diff(as.data.frame(simulate(sfm, quiet = TRUE), direction = "wide")[["A"]]))
  }
  expect_equal(noise_var(0.1), 1, tolerance = 0.2)
  expect_equal(noise_var(0.02), 1, tolerance = 0.2)

  # The cusp template uses this form (it used to use rnorm(1, dt))
  eqn <- with(stockflow("cusp")$variables, eqn[name == "dxdt"])
  expect_match(eqn, "rnorm(1) / sqrt(dt)", fixed = TRUE)
})

test_that("step() does not mask stats::step() but works in equations", {
  expect_false("step" %in% getNamespaceExports("sdbuildR"))
  sfm <- stockflow() |>
    sim_settings(stop = 10, dt = 1) |>
    stock(a) |>
    constant(input, eqn = step(times, 5, 2)) |>
    flow(inflow, eqn = input(t), to = a)
  a <- as.data.frame(simulate(sfm, quiet = TRUE), direction = "wide")[["a"]]
  expect_equal(a[1:5], rep(0, 5))
  expect_gt(tail(a, 1), 0)
})

test_that("the deSolve export runs without sdbuildR, including helper functions", {
  sfm <- stockflow() |>
    sim_settings(stop = 10, dt = 1) |>
    stock(a) |>
    constant(input, eqn = step(times, 5, 2)) |>
    flow(inflow, eqn = input(t), to = a)
  code <- export_model(sfm, format = "deSolve")
  expect_match(code, "`step` <- function", fixed = TRUE)

  env <- new.env(parent = globalenv())
  eval(parse(text = code), envir = env)
  expect_true(is.data.frame(env$df))
})

# The constant and the start of B use an auxiliary, which uses a stock
initial_model <- function(language = "R") {
  stockflow() |>
    sim_settings(stop = 1, dt = 0.1, method = "euler", language = language, only_stocks = FALSE) |>
    constant(limit, eqn = 2 * total) |>
    stock(B, eqn = growth + total) |>
    stock(A, eqn = 3) |>
    aux(total, eqn = 2 * A) |>
    flow(gain, eqn = 1, to = A) |>
    flow(growth, eqn = total / limit, to = B)
}

test_that("constants and initial values can use auxiliaries and flows", {
  # `limit` keeps its first value, while `total` increases
  expected <- function(start = 3) {
    A <- start + 0:10 / 10
    growth <- A / (2 * start)
    list(A = A, total = 2 * A, growth = growth, B = 0.5 + 2 * start + c(0, cumsum(growth[1:10] * 0.1)))
  }
  values <- function(df) unclass(split(df$value, df$variable))[names(expected())]
  in_ensemble <- function(object) {
    conditions <- list(A = c(3, 5))
    df <- ensemble(object, n = 1, conditions = conditions, save_sims = TRUE, quiet = TRUE)$df
    lapply(split(df, df$condition), values)
  }
  expect_equal(values(simulate(initial_model(), quiet = TRUE)$df), expected())
  expect_equal(in_ensemble(initial_model()), list("1" = expected(3), "2" = expected(5)))

  env <- new.env(parent = globalenv())
  eval(parse(text = export_model(initial_model(), format = "deSolve")), envir = env)
  expect_equal(as.data.frame(env$df)[["B"]], expected()$B)

  skip_if_julia_not_ready()
  expect_equal(values(simulate(initial_model("Julia"), quiet = TRUE)$df), expected())
  expect_equal(in_ensemble(initial_model("Julia")), list("1" = expected(3), "2" = expected(5)))
})

noise_model <- function() {
  stockflow() |>
    sim_settings(stop = 1, dt = 0.1, only_stocks = FALSE, seed = 1) |>
    stock(X, eqn = 0) |>
    aux(shock, eqn = rnorm(1)) |>
    flow(noise, eqn = shock, to = X)
}

test_that("saved random flows are the ones that moved the stocks (R, Euler)", {
  # deSolve evaluates the model again after the run to get the auxiliaries and
  # flows, which drew new random numbers: the saved flows did not add up to
  # the stock.
  w <- as.data.frame(simulate(noise_model(), quiet = TRUE), direction = "wide")
  expect_equal(w$X, c(0, cumsum(utils::head(w$noise, -1) * 0.1)), tolerance = 1e-12)
  expect_equal(w$shock, w$noise)
})

test_that("saved random flows are the ones that moved the stocks (Julia)", {
  skip_if_julia_not_ready()
  # The saving callback computed the flows again, drawing new random numbers
  sfm <- sim_settings(noise_model(), language = "Julia")
  w <- as.data.frame(simulate(sfm, quiet = TRUE), direction = "wide")
  expect_equal(w$X, c(0, cumsum(utils::head(w$noise, -1) * 0.1)), tolerance = 1e-12)
  expect_equal(w$shock, w$noise)

  # Those draws also changed the stocks, so with a seed the stocks depended on
  # whether flows were saved
  w_stocks <- as.data.frame(
    simulate(sim_settings(sfm, only_stocks = TRUE), quiet = TRUE),
    direction = "wide"
  )
  expect_identical(w_stocks$X, w$X)

  # Each ensemble run keeps its own values
  ens <- ensemble(sfm, n = 3, save_sims = TRUE, quiet = TRUE)
  for (i in 1:3) {
    w_i <- as.data.frame(ens, which = "sims", sim = i, direction = "wide")
    expect_equal(w_i$X, c(0, cumsum(utils::head(w_i$noise, -1) * 0.1)), tolerance = 1e-12)
  }

  # Deterministic flows are the model's values at the saved state, also with
  # several calls per step
  det <- stockflow() |>
    sim_settings(stop = 3, dt = 0.1, only_stocks = FALSE, method = "RK4()", language = "Julia") |>
    stock(X, eqn = 1) |>
    flow(inflow, eqn = sin(t) + 0.2, to = X) |>
    flow(outflow, eqn = 0.5 * X, from = X)
  w_det <- as.data.frame(simulate(det, quiet = TRUE), direction = "wide")
  expect_equal(w_det$outflow, 0.5 * w_det$X, tolerance = 1e-12)
  expect_equal(w_det$inflow, sin(w_det$time) + 0.2, tolerance = 1e-12)
})

test_that("ode_fixed_step() gives deSolve's results for deterministic models", {
  f <- function(t, y, p) {
    with(as.list(c(y, p)), {
      inflow <- r * X * (1 - X / K) + sin(t)
      out <- 0.1 * Y
      list(c(inflow - out, out), c(inflow = inflow, out = out))
    })
  }
  y <- c(X = 1, Y = 0.5)
  p <- c(r = 0.8, K = 10)
  times <- seq(0, 5, by = 0.1)
  values <- function(m) matrix(as.vector(m), nrow = nrow(m))
  # rk45dp7 steps past the saved times, so every row gets a fresh call there
  methods <- list("euler", deSolve::rkMethod("rk2"), "rk4", deSolve::rkMethod("rk45dp7"))
  for (method in methods) {
    expected <- deSolve::ode(y, times, f, p, method = method)
    out <- ode_fixed_step(f, y, times, p, method = method)
    expect_identical(colnames(out), colnames(expected))
    expect_identical(values(out), values(expected))
  }
})

test_that("the deSolve export saves the flows of the steps taken, without sdbuildR", {
  skip_on_cran()
  skip_if_not_installed("callr")
  sfm <- noise_model()
  code <- export_model(sfm, format = "deSolve")
  expect_match(code, "`ode_fixed_step` <- function", fixed = TRUE)
  df <- callr::r(function(code) {
    env <- new.env()
    eval(parse(text = code), envir = env)
    env[["df"]]
  }, args = list(code = code), user_profile = FALSE)
  expect_equal(df$X, c(0, cumsum(utils::head(df$noise, -1) * 0.1)), tolerance = 1e-12)
  # The same values as simulate()
  sim <- as.data.frame(simulate(sfm, quiet = TRUE), direction = "wide")
  expect_equal(df$X, sim$X)
  expect_equal(df$noise, sim$noise)
})
