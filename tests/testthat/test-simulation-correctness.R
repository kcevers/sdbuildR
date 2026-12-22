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

test_that("a failed simulation is an error carrying the original message", {
  bad <- stockflow() |>
    stock(X, eqn = 1) |>
    flow(out, eqn = "sqrt('a')", from = X)
  err <- expect_error(simulate(bad, quiet = TRUE), class = "sdbuildR_simulation_error")
  expect_match(conditionMessage(err), "non-numeric argument")
  expect_false(err$sim$success)
  expect_true(nzchar(err$sim$script))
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

test_that("Julia step arguments mirror deSolve", {
  # Fixed-step methods step exactly dt.
  expect_match(julia_step_args("Euler()"), "adaptive = false", fixed = TRUE)
  expect_match(julia_step_args("RK4()"), "adaptive = false", fixed = TRUE)
  # Adaptive methods adapt, capped at dt with deSolve's tolerances.
  for (method in c("Tsit5()", "Rosenbrock23()")) {
    args <- julia_step_args(method)
    expect_false(grepl("adaptive", args, fixed = TRUE))
    expect_match(args, "dtmax = ", fixed = TRUE)
    expect_match(args, "reltol = 1e-6, abstol = 1e-6", fixed = TRUE)
  }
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
