# Tests for import_desolve()


# ---- input validation ----

test_that("import_desolve() errors on non-function model", {
  expect_error(
    import_desolve("not_a_function", c(r = 0.5), c(X = 1), seq(0, 10)),
    class = "rlang_error"
  )
})


test_that("import_desolve() errors on wrong function arguments", {
  bad_model <- function(states, pars) {
    with(as.list(c(states, pars)), {
      dX <- r * X
      list(c(dX))
    })
  }
  expect_error(
    import_desolve(bad_model, c(r = 0.5), c(X = 1), seq(0, 10)),
    class = "rlang_error"
  )
})


test_that("import_desolve() errors on unnamed params", {
  expect_error(
    import_desolve(logistic_model_deSolve, c(0.5, 100), c(N = 10), seq(0, 10)),
    class = "rlang_error"
  )
})


test_that("import_desolve() errors on unnamed init", {
  expect_error(
    import_desolve(logistic_model_deSolve, c(r = 0.5, K = 100), c(10), seq(0, 10)),
    class = "rlang_error"
  )
})


test_that("import_desolve() errors on non-numeric times", {
  expect_error(
    import_desolve(
      logistic_model_deSolve, c(r = 0.5, K = 100), c(N = 10),
      c("0", "1", "2")
    ),
    class = "rlang_error"
  )
})


test_that("import_desolve() errors on unevenly spaced times", {
  expect_error(
    import_desolve(
      logistic_model_deSolve, c(r = 0.5, K = 100), c(N = 10),
      c(0, 1, 3, 6)
    ), # uneven gaps
    class = "rlang_error"
  )
})


# ---- non-canonical body ----

test_that("import_desolve() errors on models that it cannot read", {
  import <- function(model) import_desolve(model, c(r = 0.5), c(X = 1, Y = 2), seq(0, 10))
  expect_error(import(function(t, y, p) list(-p * y)), "1 rate of change, for the 2 states")
  expect_error(import(function(t, y, p) list(c(-p * y, 0))), "as a whole")
  expect_error(import(function(t, y, p) c(y$X, y$Y)), "must end with a list")

  # A variable with more than one value, or one that depends on the time it is read
  expect_error(import(function(t, y, p) {
    if (y$X > 1) a <- 1 else a <- 2
    list(c(a, 0))
  }), "Cannot import this part.*if \\(X > 1\\)")
  expect_error(import(function(t, y, p) {
    X <- max(y$X, 0)
    list(c(X, 0))
  }), "Cannot import this part.*max\\(X, 0\\)")
  expect_error(import(function(t, y, p) {
    if (t > 5) return(list(c(0, 0)))
    list(c(1, 1))
  }), "Cannot import this part")
  # But not if the rates of change do not use it
  expect_no_error(import(function(t, y, p) {
    a <- 1
    if (y$X > 1) a <- 2
    list(c(y$Y, 0), a)
  }))
})


test_that("import_desolve() errors on missing derivative for a state variable", {
  incomplete_model <- function(t, state, parameters) {
    with(as.list(c(state, parameters)), {
      dX <- r * X
      list(c(dX)) # Y has no dY
    })
  }
  expect_error(
    import_desolve(incomplete_model, c(r = 0.5), c(X = 1, Y = 2), seq(0, 10)),
    class = "rlang_error"
  )
})


# ---- correct imports ----

test_that("import_desolve() logistic growth: returns stockflow object", {
  sfm <- import_desolve(
    model  = logistic_model_deSolve,
    params = c(r = 0.3, K = 100),
    init   = c(N = 10),
    times  = seq(0, 50, by = 0.1),
    name   = "Logistic growth"
  )
  expect_s3_class(sfm, "stockflow")
})


test_that("import_desolve() logistic growth: meta name is set", {
  sfm <- import_desolve(
    model  = logistic_model_deSolve,
    params = c(r = 0.3, K = 100),
    init   = c(N = 10),
    times  = seq(0, 50, by = 0.1),
    name   = "Logistic growth"
  )
  expect_equal(sfm[["meta"]][["name"]], "Logistic growth")
})


test_that("import_desolve() logistic growth: sim_settings are correct", {
  sfm <- import_desolve(
    model  = logistic_model_deSolve,
    params = c(r = 0.3, K = 100),
    init   = c(N = 10),
    times  = seq(0, 50, by = 0.1)
  )
  expect_equal(as.numeric(sfm[["sim_settings"]][["start"]]), 0)
  expect_equal(as.numeric(sfm[["sim_settings"]][["stop"]]), 50)
  expect_equal(as.numeric(sfm[["sim_settings"]][["dt"]]), 0.1)
})


test_that("import_desolve() logistic growth: method is stored", {
  sfm <- import_desolve(
    model  = logistic_model_deSolve,
    params = c(r = 0.3, K = 100),
    init   = c(N = 10),
    times  = seq(0, 50, by = 0.1),
    method = "rk4"
  )
  expect_equal(sfm[["sim_settings"]][["method"]], "rk4")
})


test_that("import_desolve() logistic growth: variables have correct types", {
  sfm <- import_desolve(
    model  = logistic_model_deSolve,
    params = c(r = 0.3, K = 100),
    init   = c(N = 10),
    times  = seq(0, 50, by = 0.1)
  )
  vars <- sfm[["variables"]]
  expect_true("N" %in% vars$name[vars$type == "stock"])
  expect_true("r" %in% vars$name[vars$type == "constant"])
  expect_true("K" %in% vars$name[vars$type == "constant"])
  net_N <- vars[vars$name == "net_N", ]
  expect_equal(nrow(net_N), 1L)
  expect_equal(net_N$to, "N")
})


test_that("import_desolve() SIR: variables between stocks become flows", {
  sfm <- import_desolve(
    model  = sir_model_deSolve,
    params = c(beta = 0.3, gamma = 0.1, N = 1000),
    init   = c(S = 990, I = 10, R = 0),
    times  = seq(0, 100, by = 0.1)
  )
  vars <- sfm[["variables"]]
  expect_setequal(vars$name[vars$type == "stock"], c("S", "I", "R"))
  expect_setequal(vars$name[vars$type == "constant"], c("beta", "gamma", "N"))
  expect_setequal(vars$name[vars$type == "flow"], c("SI", "IR"))
  SI <- vars[vars$name == "SI", ]
  expect_equal(c(SI$from, SI$to), c("S", "I"))
  expect_equal(nrow(vars), 8L)
})


# ---- other ways to write a model, compared with deSolve ----

expect_same_as_desolve <- function(model, params, init) {
  times <- seq(0, 10, by = 0.1)
  sfm <- import_desolve(model, params, init, times, method = "rk4")
  expected <- as.data.frame(deSolve::ode(init, times, model, params, method = "rk4"))
  sim <- as.data.frame(simulate(sfm), direction = "wide")
  expect_equal(unname(as.list(sim[clean_name(names(init))])), unname(as.list(expected[names(init)])))
  invisible(sfm)
}

test_that("import_desolve() reads states and parameters by name or position", {
  sfm <- expect_same_as_desolve(
    function(time, y, parms) {
      N <- y["N"]
      P <- unname(y[[2]])
      eaten <- parms[["a"]] * N * P
      dN <- parms$b * N - eaten
      dP <- eaten * 0.5 - y[2] * parms$d + 0.1 * sin(time)
      list(c(dN, dP), eaten = eaten)
    },
    list(a = 0.1, b = 0.5, d = 0.3), c(N = 5, P = 2)
  )
  expect_equal(sfm[["variables"]][["eqn"]][sfm[["variables"]][["name"]] == "eaten"], "a * N * P")
})

test_that("import_desolve() takes the rates of change in the order they are returned", {
  sfm <- expect_same_as_desolve(
    function(t, state, parameters) {
      with(as.list(c(state, parameters)), {
        dB <- k * A
        lost <- -dB
        return(list(c(lost, dB)))
      })
    },
    c(k = 0.2), c(A = 5, B = 0)
  )
  expect_equal(nrow(sfm[["variables"]]), 5L)
})

test_that("import_desolve() names one flow for a rate of change it cannot split", {
  sfm <- expect_same_as_desolve(
    function(t, y, p) {
      f <- p[["r"]] * y[["A"]]
      list(c(-f, f, f, 0))
    },
    c(r = 0.1), c(A = 1, B = 0, C = 0, D = 3)
  )
  vars <- sfm[["variables"]]
  expect_setequal(vars$name[vars$type == "flow"], c("f", "net_B", "net_C"))
})

test_that("import_desolve() imports the functions and lookups of the user", {
  half <- function(x) x / 2
  square <- function(x) half(x)^2
  input <- stats::approxfun(c(0, 5, 10), c(0, 1, 0), rule = 2)
  steps <- stats::approxfun(c(0, 5), c(1, 3), method = "constant", rule = 2)
  model <- function(t, state, parameters) {
    with(as.list(c(state, parameters)), {
      dX <- square(X) * input(t) * steps(t) * 0.01 - k.x * X
      list(dX)
    })
  }
  sfm <- suppressWarnings(expect_same_as_desolve(model, c(k.x = 0.2), c(X = 5)))
  vars <- sfm[["variables"]]
  expect_setequal(vars$name[vars$type == "func"], c("half", "square"))
  expect_equal(vars$interpolation[match(c("input", "steps"), vars$name)], c("linear", "constant"))
  # The name k.x does not work in Julia
  expect_true("k_x" %in% vars$name)

  hill <- function(x) x
  expect_error(
    import_desolve(function(t, y, p) list(hill(y$X)), NULL, c(X = 1), 0:5),
    "name of a function in R or sdbuildR"
  )
})

test_that("import_desolve() keeps all digits, and the timestep", {
  sfm <- import_desolve(logistic_model_deSolve, c(r = 1 / 3, K = 100), c(N = 0.1 + 0.2), seq(1900, 2100, by = 0.1))
  value <- function(name) as.numeric(sfm[["variables"]][["eqn"]][sfm[["variables"]][["name"]] == name])
  expect_identical(value("r"), 1 / 3)
  expect_identical(value("N"), 0.1 + 0.2)
  expect_equal(sfm[["variables"]][["eqn"]][sfm[["variables"]][["name"]] == "K"], "100")
  expect_equal(sfm[["sim_settings"]][["dt"]], "0.1")
})


# ---- scripts from export_model() ----

import_exported <- function(sfm) {
  script <- export_model(sfm, format = "deSolve")
  env <- new.env(parent = globalenv())
  eval(parse(text = script), env)
  import_desolve(env$ode_func, env$constants, env$init, env$times, method = sfm$sim_settings$method)
}

test_that("import_desolve() gives back a model that was exported to deSolve", {
  # With lookups, custom functions, an input signal and output besides the stocks
  sfm <- stockflow() |>
    stock(A, eqn = 5) |>
    stock(B, eqn = k * 3) |>
    constant(k, eqn = 2) |>
    constant(input, eqn = pulse(times, 2, 1, 3)) |>
    lookup(effect, xpts = c(0, 5, 10), ypts = c(0, 1, 4), source = A) |>
    custom_func(f, eqn = function(x) x^2) |>
    aux(total, eqn = A + B) |>
    flow(move, eqn = 0.01 * f(k) * effect + input(t), from = A, to = B) |>
    sim_settings(stop = 10, dt = 0.1)

  models <- list(sfm, sim_settings(sfm, only_stocks = FALSE), stockflow("sir"), stockflow("predator_prey"))
  for (model in models) {
    again <- import_exported(model)
    columns <- c("name", "type", "from", "to")
    is_core <- function(x) x[["variables"]][x[["variables"]][["type"]] %in% c("stock", "flow", "aux", "func"), columns]
    expect_equal(is_core(again), is_core(model), ignore_attr = TRUE)
    simulated <- function(x) as.data.frame(simulate(sim_settings(x, only_stocks = TRUE)))
    expect_equal(simulated(again), simulated(model))
  }
})


test_that("import_desolve() model using = assignment parses correctly", {
  eq_model <- function(t, state, parameters) {
    with(as.list(c(state, parameters)), {
      dX <- r * X
      list(c(dX))
    })
  }
  sfm <- expect_no_error(
    import_desolve(eq_model, c(r = 0.2), c(X = 1), seq(0, 10))
  )
  vars <- sfm[["variables"]]
  expect_true("X" %in% vars$name[vars$type == "stock"])
})


test_that("import_desolve() produces a simulatable model (logistic)", {
  sfm <- import_desolve(
    model  = logistic_model_deSolve,
    params = c(r = 0.3, K = 100),
    init   = c(N = 10),
    times  = seq(0, 10, by = 0.1)
  )
  sfm <- sim_settings(sfm, save_by = 1)
  sim <- expect_no_error(simulate(sfm))
  expect_s3_class(sim, "simulate_stockflow")
})


test_that("import_desolve() produces a simulatable model (SIR)", {
  sfm <- import_desolve(
    model  = sir_model_deSolve,
    params = c(beta = 0.3, gamma = 0.1, N = 1000),
    init   = c(S = 990, I = 10, R = 0),
    times  = seq(0, 50, by = 0.1)
  )
  sfm <- sim_settings(sfm, save_by = 5)
  sim <- expect_no_error(simulate(sfm))
  expect_s3_class(sim, "simulate_stockflow")
})
