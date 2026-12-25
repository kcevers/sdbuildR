# Tests for ensemble_vectorized.R: all simulations of an ensemble in R at once

# Helpers -----------------------------------------------------------------

run_at_once <- function(object, n = 3, ...) {
  sims <- silence(ensemble(object, n = n, save_sims = TRUE, quiet = TRUE, ...))
  expect_match(sims$script, "runs all simulations of the ensemble at once")
  sims
}

run_one_at_a_time <- function(object, n = 3, ...) {
  local_mocked_bindings(run_vectorized = function(...) stop("not at once"))
  silence(ensemble(object, n = n, save_sims = TRUE, quiet = TRUE, ...))
}

# Expect the same results of all simulations at once, and of one at a time
expect_same_at_once <- function(object, ...) {
  object <- pre_assemble_components(object) # once, for both
  at_once <- run_at_once(object, ...)
  separately <- run_one_at_a_time(object, ...)

  parts <- c("summary", "init", "constants", "conditions", "n", "n_total")
  expect_equal(at_once[parts], separately[parts])
  rows <- c("condition", "sim", "variable", "time")
  expect_equal(at_once$df[rows], separately$df[rows])
  # Per variable, to see in which one a difference is
  values <- function(sims) split(sims$df$value, sims$df$variable)
  expect_equal(values(at_once), values(separately))
  invisible(at_once)
}

# The equations in a script that are computed for each simulation in turn
one_by_one_in <- function(sims) {
  found <- regmatches(sims$script, gregexpr("\\w+(?= <- \\.one_by_one)", sims$script, perl = TRUE))
  found[[1]]
}

# Two stocks and a constant that differ between simulations
random_model <- function(...) {
  stockflow() |>
    stock(S, eqn = "runif(1, 1, 10)") |>
    stock(P, eqn = "runif(1, 0, 2)") |>
    constant(a, eqn = "runif(1, 0.5, 1.5)") |>
    constant(k, eqn = 2) |>
    flow(growth, eqn = "0.1 * S - 0.05 * P", to = S) |>
    flow(wave, eqn = "sin(t) * a", to = P) |>
    sim_settings(stop = 5, dt = 0.1, seed = 7, only_stocks = FALSE, ...)
}

# Add an auxiliary for each equation
add_equations <- function(object, eqns) {
  for (name in names(eqns)) {
    object <- update(object, !!name, type = "aux", eqn = !!eqns[[name]])
  }
  object
}


# Rewriting equations -----------------------------------------------------

test_that("equations are rewritten to work on vectors", {
  rewrite <- function(eqn) {
    functions <- c(works = TRUE, loops = FALSE)
    out <- vectorize(str2lang(eqn), values = c("a", "b", "t"), functions = functions)
    gsub("\\s+", " ", paste(deparse(out), collapse = " "))
  }

  expect_equal(rewrite("a * exp(-b) + t"), "a * exp(-b) + t")
  expect_equal(rewrite("max(a, c(b, 1), 2)"), "pmax(a, b, 1, 2)")
  expect_equal(rewrite("base::min(a, b)"), "pmin(a, b)")
  expect_equal(rewrite("a > 1 && b < 2 || t > 3"), "a > 1 & b < 2 | t > 3")
  expect_equal(rewrite("ifelse(a > 1, b, 0)"), ".if_each(a > 1, b, 0)")
  expect_equal(rewrite("if (a > 1) b else 0"), ".if_each(.no_missing(a > 1), b, 0)")
  expect_equal(
    rewrite("{ x <- a; if (x > b) x <- b; x }"),
    "{ x <- a x <- .if_each(.no_missing(x > b), b, x) x }"
  )
  expect_equal(rewrite("rnorm(1, sd = a)"), "rnorm(n = .n, sd = a)")
  expect_equal(rewrite("stats::runif(n = 1, 0, b)"), "stats::runif(n = .n, min = 0, max = b)")
  expect_equal(rewrite("rbool(a)"), "stats::runif(.n) < a")
  expect_equal(rewrite("works(max(a, b))"), "works(pmax(a, b))")

  # Everything else is computed for each simulation in turn
  for (eqn in c(
    "sum(a, b)", "loops(a)", "unknown(a)", "a + unknown", "rnorm(5)", "sample(1:3, 1)",
    "max(a, b, na.rm = TRUE)", "tools::toTitleCase(a)", "if (a > 1) b", "a[1]",
    "{ x[1] <- a; x }", "function(x) x"
  )) {
    expect_error(rewrite(eqn), class = "not_vectorized", info = eqn)
  }
})

test_that("functions that are used on vectors work element by element", {
  # Three simulations, with their own value of each argument
  values <- list(c(0.2, 0.7, 2), c(1.5, 0.4, 3), c(1, 2, 0.5), c(3, 1, 2))
  for (name in .elementwise) {
    f <- get(name, asNamespace("sdbuildR"))
    n_args <- if (is.primitive(f)) 1:2 else seq_along(formals(f))
    n_worked <- 0
    for (n in intersect(n_args, 1:4)) {
      args <- values[seq_len(n)]
      separately <- try(suppressWarnings(unlist(.mapply(f, args, NULL))), silent = TRUE)
      if (inherits(separately, "try-error")) next # not with this number of arguments
      expect_equal(suppressWarnings(do.call(f, args)), separately, info = paste(name, n))
      n_worked <- n_worked + 1
    }
    expect_gt(n_worked, 0, label = name)
  }
})

test_that("all kinds of equations give the same results as separate simulations", {
  rewritten <- c(
    as_is = "a * exp(-S / k) + round(P, 1) + S %% 2 + S %/% 2 + pi",
    same_in_all = "t * 2",
    max = "max(S, c(P, 3), a)",
    min_of_one = "min(S)",
    if_else = "if (S > 5) S else if (P > 1) P else a",
    if_time = "if (t > 2.5) 1 else 0",
    and_or = "if (S > 5 && P > 1 || t > 2) 1 else 0",
    ifelse = "ifelse(S > 5, log(S - 5), 0)",
    ifelse_time = "ifelse(t > 2.5, S, P)",
    not_a_number = "log(S - 5)",
    of_sdbuildR = "nonnegative(S - 5) + rem(S, 3) + logistic(P) + hill(S, a, k) + ricker(S, 2)"
  )
  in_turn <- c(
    sum = "sum(c(S, P, a))",
    vector = "sum(w * c(S, P)) + w[2]",
    na_rm = "max(S, NA, na.rm = TRUE)",
    uses_others = "mean(c(max, sum, t))"
  )
  sims <- random_model() |>
    constant(w, eqn = "c(0.2, 0.8)") |>
    add_equations(c(rewritten, in_turn)) |>
    expect_same_at_once()
  expect_setequal(one_by_one_in(sims), names(in_turn))
})

test_that("text gives the same results as in separate simulations", {
  sims <- random_model() |>
    constant(mode, eqn = "'fast'") |>
    add_equations(c(
      size = "ifelse(S > 5, 'large', 'small')",
      is_large = "if (size == 'large' && mode == 'fast') 1 else 0"
    )) |>
    expect_same_at_once()
  expect_length(one_by_one_in(sims), 0)

  # Only numbers are saved
  values <- split(sims$df$value, sims$df$variable)
  expect_true(all(is.na(values$size)))
  expect_equal(values$is_large, as.numeric(values$S > 5))
  expect_setequal(sims$constants$summary$variable, c("a", "k"))
})

test_that("custom functions give the same results as separate simulations", {
  model <- random_model() |>
    custom_func(f_if, eqn = "function(x) if (x > 5) x else 5") |>
    custom_func(f_steps, eqn = "function(x, top = max(a, 4)) {
      y <- x * k
      if (y > top) y <- top else y <- y / 2
      return(y)
    }") |>
    custom_func(f_calls, eqn = "function(x) f_if(x) + 1") |>
    custom_func(f_loop, eqn = "function(x) { for (i in 1:3) x <- x + i; x }") |>
    custom_func(f_calls_loop, eqn = "function(x) f_loop(x) * a") |>
    custom_func(f_return, eqn = "function(x) { if (x < 5) return(a); x }") |>
    custom_func(f_recursive, eqn = "function(x) if (x < 1) x else f_recursive(x / 2)") |>
    custom_func(f_made, eqn = "ecdf(c(1, 2, 3))")

  sims <- model |>
    add_equations(c(
      x1 = "f_if(S)", x2 = "f_steps(S) + f_steps(P, 3)", x3 = "f_calls(S)",
      x4 = "f_recursive(S)", x5 = "f_made(P)",
      y1 = "f_loop(S)", y2 = "f_calls_loop(S)", y3 = "f_return(S)"
    )) |>
    expect_same_at_once()
  expect_setequal(one_by_one_in(sims), c("y1", "y2", "y3"))

  # Its own version of a function that the code for all simulations uses
  model <- random_model() |>
    custom_func(pmax, eqn = "function(x, y) x + y") |>
    aux(z, eqn = "max(S, 5) + pmax(S, 1)")
  sims <- silence(ensemble(model, n = 2, quiet = TRUE, save_sims = TRUE))
  expect_equal(sims$df, run_one_at_a_time(model, n = 2)$df)
})

test_that("inputs and lookups give the same results as separate simulations", {
  model <- random_model() |>
    constant(height, eqn = 1) |>
    constant(shock, eqn = "pulse(times, 2, height, 1)") |>
    constant(own_shock, eqn = "pulse(times, 2, a, 1)") |>
    constant(season, eqn = "seasonal(times, 4)") |>
    lookup(curve, xpts = c(0, 5, 10), ypts = c(0, 1, 0), source = S) |>
    aux(x, eqn = "shock(t) * S + own_shock(t) + season(P) + curve(P)")
  sims <- expect_same_at_once(model)
  expect_length(one_by_one_in(sims), 0)
  expect_same_at_once(model, conditions = list(height = c(0, 1, 5)))
})

test_that("conditions give the same results as separate simulations", {
  model <- random_model() |> constant(d, eqn = "k * a")
  # A constant that others use, one computed from others, and an initial value
  expect_same_at_once(model, conditions = list(k = c(1, 3), P = c(0, 5)))
  expect_same_at_once(model, conditions = list(d = c(1, 2), k = c(1, 3)), cross = FALSE)
})

test_that("the settings for saving are the same as for separate simulations", {
  expect_same_at_once(random_model(save_by = 0.25))
  expect_same_at_once(random_model(save_times = c(0, 0.33, 4.99, 5), method = "rk4"))
  expect_same_at_once(random_model(save_length = 4), only_stocks = TRUE)
  expect_same_at_once(random_model(), vars = c("wave", "S"))

  only_a_stock <- stockflow() |>
    stock(S, eqn = "runif(1)") |>
    sim_settings(stop = 1, dt = 0.1, seed = 1, only_stocks = FALSE)
  expect_same_at_once(only_a_stock)
})

test_that("non-negative stocks and flows are the same as in separate simulations", {
  model <- random_model(keep_nonnegative_stock = TRUE, keep_nonnegative_flow = TRUE) |>
    update(S, non_negative = TRUE) |>
    update(growth, non_negative = TRUE) |>
    flow(out, eqn = 3, from = S)
  sims <- expect_same_at_once(model)
  expect_equal(min(sims$df$value[sims$df$variable == "S"]), 0)
  expect_same_at_once(sim_settings(model, method = "rk4"))
})

test_that("the library models give the same results as separate simulations", {
  skip_on_cran()

  # cusp draws random numbers in a flow, which are other numbers in both
  models <- Filter(function(model) model$name != "cusp", template_registry())
  methods <- rep_len(.fixed_step_methods, length(models))
  for (i in seq_along(models)) {
    object <- stockflow(models[[i]]$name, version = models[[i]]$version)
    settings <- object$sim_settings
    object |>
      sim_settings(
        stop = as.numeric(settings$start) + 20 * as.numeric(settings$dt),
        method = methods[[i]], seed = 1, only_stocks = FALSE
      ) |>
      silence() |>
      expect_same_at_once(n = 2)
  }
})


# Random numbers during a simulation --------------------------------------

test_that("each simulation draws its own random numbers at each step", {
  model <- stockflow() |>
    stock(S, eqn = 0) |>
    stock(count, eqn = 0) |>
    constant(sd, eqn = 2) |>
    flow(noise, eqn = "rnorm(1, mean = 1, sd = sd)", to = S) |>
    flow(event, eqn = "ifelse(rbool(0.3), 1, 0)", to = count) |>
    sim_settings(stop = 20, dt = 1, seed = 5)
  sims <- run_at_once(model, n = 400)

  # After 20 steps, the stocks are the sum of 20 draws
  last <- sims$df[sims$df$time == 20, ]
  S <- last$value[last$variable == "S"]
  expect_length(unique(S), 400)
  expect_equal(mean(S), 20, tolerance = 0.05)
  expect_equal(sd(S), 2 * sqrt(20), tolerance = 0.1)
  count <- last$value[last$variable == "count"]
  expect_equal(mean(count), 20 * 0.3, tolerance = 0.05)
  expect_equal(sd(count), sqrt(20 * 0.3 * 0.7), tolerance = 0.1)

  # A seed gives the same results, whatever the state of R's own generator
  set.seed(2)
  expect_equal(run_at_once(model, n = 400)$df, sims$df)

  # Without a seed, set.seed() does
  model <- sim_settings(model, seed = NULL)
  set.seed(3)
  first <- run_at_once(model)$df
  expect_false(identical(run_at_once(model)$df, first))
  set.seed(3)
  expect_equal(run_at_once(model)$df, first)
})


# Failing simulations -----------------------------------------------------

test_that("simulations that fail are left out", {
  run <- function(object, ...) {
    suppressWarnings(
      ensemble(object, save_sims = TRUE, quiet = TRUE, ...),
      # The logarithm of a negative number
      classes = "simpleWarning"
    )
  }
  expect_left_out <- function(object, failed, message, ...) {
    expect_warning(sims <- run(object, ...), sprintf("%d/6 simulations failed.*%s", failed, message))
    separately <- run_one_at_a_time(object, ...)
    expect_equal(sims$df, separately$df)
    expect_equal(sims$init, separately$init)
    expect_equal(sims$constants, separately$constants)
    invisible(sims)
  }

  # In its constants
  sims <- random_model() |>
    constant(checked, eqn = "if (a > 1) stop('too large') else a") |>
    expect_left_out(2, "too large", n = 6)
  expect_match(sims$script, "at once")

  # At a missing value in if ()
  missing_value <- random_model() |>
    constant(b, eqn = 1) |>
    aux(x, eqn = "if (log(b) > 0) 1 else 2")
  sims <- expect_left_out(missing_value, 2, "missing value", n = 2, conditions = list(b = c(1, -1, 3)))
  expect_match(sims$script, "at once")

  # At an error in an equation, all simulations run separately
  sims <- random_model() |>
    aux(x, eqn = "if (S > 12) stop('too large') else S") |>
    expect_left_out(1, "too large", n = 6)
  expect_no_match(sims$script, "at once")

  # If all fail, the error names the equation
  expect_error(
    run(missing_value, n = 2, conditions = list(b = c(-1, -2))),
    "In the equation of auxiliary `x`.*missing value"
  )
})


# Batches -----------------------------------------------------------------

test_that("the results do not depend on the size of the batches", {
  # Without random numbers, as each batch has its own
  model <- random_model() |>
    update(c(S, P, a), eqn = 1) |>
    aux(x, eqn = "if (log(k) > 0) S else 2") |>
    aux(y, eqn = "sum(c(S, k))") |>
    pre_assemble_components()
  run <- function(batch_size) {
    grid <- data.frame(k = c(1, -1, 2, 3))
    tasks <- data.frame(condition = rep(1:4, each = 2), sim = rep(1:2, 4))
    silence(run_vectorized(model, tasks, grid,
      only_stocks = FALSE, vars = NULL, quiet = TRUE, batch_size = batch_size
    ))
  }

  all_at_once <- run(8L)
  expect_equal(all_at_once$n_failed, 2)
  expect_equal(run(3L), all_at_once)
  # All simulations of the second batch fail
  expect_equal(run(2L), all_at_once)
})
