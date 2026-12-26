# R -> Julia mapping of the custom convenience functions.
#
# test-sdbuildR_custom_func.R checks the R implementations, and test-conv_julia.R
# checks the *string* rewrite (e.g. logistic(x, slope = 2) -> logistic.(x, 2.0, ...)).
# Neither checks that the rewritten Julia code, run in the user's Julia package
# (SystemDynamicsBuildR), actually evaluates to the same number as R. That is what
# these tests do: they convert exactly as simulate() would and execute the result
# in the live Julia session, then compare against R.

# Scalar functions ----

test_that("logistic / sigmoid map to the same values in Julia", {
  ready_julia()
  expect_r_julia_equal("logistic(0.5)")
  expect_r_julia_equal("logistic(0.5, slope = 2)")
  expect_r_julia_equal("logistic(1.3, slope = 2, midpoint = 0.5, upper = 10)")
  expect_r_julia_equal("sigmoid(1.3)")
  expect_r_julia_equal("sigmoid(1, slope = 2, midpoint = 1, upper = 5)")
  # Broadcast mapping (logistic. over a vector)
  expect_r_julia_equal("logistic(c(-2, 0, 2), slope = 1.5)")
})

test_that("hill maps to the same values in Julia", {
  ready_julia()
  expect_r_julia_equal("hill(0.5)")
  expect_r_julia_equal("hill(0.7, slope = 3, midpoint = 0.4, upper = 2)")
  expect_r_julia_equal("hill(c(0.1, 1, 5), slope = 2, midpoint = 1)")
})

test_that("logit / expit map to the same values in Julia", {
  ready_julia()
  expect_r_julia_equal("logit(0.3)")
  expect_r_julia_equal("expit(1.7)")
  # Round trip
  expect_r_julia_equal("expit(logit(0.42))")
})

test_that("nonnegative maps to the same values in Julia", {
  ready_julia()
  expect_r_julia_equal("nonnegative(-4.2)")
  expect_r_julia_equal("nonnegative(3.1)")
  expect_r_julia_equal("nonnegative(0)")
})

test_that("comparisons, vectors and matched arguments give the same values in Julia", {
  ready_julia()
  expect_r_julia_equal("ifelse(c(1, 2, 3) >= 2, 4, 5)")
  expect_r_julia_equal("ifelse('a=b' == 'a=b', 4, 5)")
  expect_r_julia_equal("round(digits = 1, x = 2.345)")
  expect_r_julia_equal("log(base = 2, x = 8)")
  expect_r_julia_equal("sum(c(c(1, 2), 3))")
  expect_r_julia_equal("c(c(1, 2), c(3, 4), 5)")
  expect_r_julia_equal("sum(seq(1, 9, length.out = 5))")
  expect_r_julia_equal("sum(seq(1, 9, length.out = 4.2))")
  expect_r_julia_equal("paste0('a', 'b', collapse = '-')")
  expect_r_julia_equal("paste0(c('a', 'b'), collapse = '-')")
})

test_that("rem / mod / %/% map to the same values in Julia", {
  ready_julia()
  # Sign handling differs between rem (follows dividend) and mod (follows divisor),
  # so cover all four sign combinations.
  for (a in c(7, -7)) {
    for (b in c(3, -3)) {
      expect_r_julia_equal(sprintf("rem(%d, %d)", a, b))
      expect_r_julia_equal(sprintf("mod(%d, %d)", a, b))
      expect_r_julia_equal(sprintf("%d %%/%% %d", a, b)) # floor division -> Julia ⊘
    }
  }
})


# Time-input functions ----

test_that("ramp maps to the same trajectory in Julia", {
  ready_julia()
  expect_input_sim_equal("ramp(times, 5, 15, 3)")
  expect_input_sim_equal("ramp(times, 5, 15, -3)") # decreasing
})

test_that("step maps to the same trajectory in Julia", {
  ready_julia()
  expect_input_sim_equal("step(times, 8, 2)")
  expect_input_sim_equal("step(times, 8, -3)")
})

test_that("pulse maps to the same trajectory in Julia", {
  ready_julia()
  expect_input_sim_equal("pulse(times, 5, 2, 2)")
  expect_input_sim_equal("pulse(times, 2, 1, 1, 5)") # repeating
})

test_that("signals outside of the simulated time are the same in Julia", {
  ready_julia()
  expect_input_sim_equal("ramp(times, 25, 30, 3)")
  expect_input_sim_equal("ramp(times, -5, -1, 3)")
  expect_input_sim_equal("step(times, 25, 2)")
  expect_input_sim_equal("step(times, -5, 2)")
  expect_input_sim_equal("pulse(times, 25, 2, 2)")
  expect_input_sim_equal("pulse(times, 25, 2, 1, 5)")
  expect_input_sim_equal("pulse(times, -5, 2, 2)")
})

test_that("seasonal maps to the same trajectory in Julia", {
  ready_julia()
  expect_input_sim_equal("seasonal(times, 10, 0)")
  expect_input_sim_equal("seasonal(times, 7, 2)") # shifted peak
})


test_that("ricker maps to the same values in Julia", {
  skip_if_julia_not_ready()
  expect_r_julia_equal("ricker(1)")
  expect_r_julia_equal("ricker(2, location = 2, upper = 10, shape = 1)")
  expect_r_julia_equal("ricker(3, location = 3, upper = 10, shape = 2)")
  expect_r_julia_equal("ricker(c(0.5, 1, 3, 5), location = 2)") # broadcast
  expect_r_julia_equal("ricker(3, a = 2.5, b = 0.4)") # expanded form
  expect_r_julia_equal("ricker(3, a = 1.8, b = 0.6, shape = 2.5)")
})


# Base functions that Julia defines differently ----

test_that("math functions give R's values in Julia, NaN included", {
  skip_if_julia_not_ready()
  # R gives NaN where Julia's own functions throw an error
  for (expr in c(
    "sqrt(-4)", "sqrt(c(-4, 4))", "log(-1)", "log(0)", "log2(-1)", "log10(-1)",
    "log1p(-2)", "log1p(-1)", "asin(2)", "acos(-2)", "acosh(0.5)", "atanh(2)",
    "atanh(1)", "(-8)^(1/3)", "(-Inf)^0.5", "(-0.5)^Inf", "1^NaN"
  )) {
    suppressWarnings(expect_r_julia_equal(expr))
  }
  # R's log() takes the base second, Julia's first
  expect_r_julia_equal("log(8, 2)")
  expect_r_julia_equal("log(100, base = 10)")
  expect_r_julia_equal("log(c(8, 16), 2)")
  # Julia's own functions only take integers
  expect_r_julia_equal("choose(5, 2)")
  expect_r_julia_equal("choose(5.5, 2)")
  expect_r_julia_equal("choose(-2, 3)")
  expect_r_julia_equal("choose(50, 25)")
  expect_r_julia_equal("choose(4, 7)")
  expect_r_julia_equal("factorial(5)")
  expect_r_julia_equal("factorial(170)")
  suppressWarnings(expect_r_julia_equal("factorial(-1)"))
  # Not in Julia under these names, or not broadcast
  expect_r_julia_equal("atan2(1, -1)")
  expect_r_julia_equal("sinh(c(-2, 4))")
  expect_r_julia_equal("c(-7, 7) %% 3")
  expect_r_julia_equal("c(-7, 7) %/% 3")
})

test_that("operators give R's values in Julia, in R's order of operations", {
  skip_if_julia_not_ready()
  # R's %op% operators bind tighter than * and +, and ! applies to the whole
  # comparison
  expect_r_julia_equal("2 + 7 %% 3")
  expect_r_julia_equal("7 %% 3 * 2")
  expect_r_julia_equal("3 * 5 %/% 2")
  expect_r_julia_equal("!1 == 2")
  expect_r_julia_equal("!2 %in% c(1, 3)")
  # %in% checks each element
  expect_r_julia_equal("c(1, 5) %in% c(5, 6)")
  expect_r_julia_equal("5 %in% c(5, 6)")
  # &, | and ! work element by element
  expect_r_julia_equal("c(TRUE, FALSE) & c(TRUE, TRUE)")
  expect_r_julia_equal("c(TRUE, FALSE) | c(FALSE, FALSE)")
  expect_r_julia_equal("!c(TRUE, FALSE)")
  expect_r_julia_equal("1 > 0 & 2 > 3")
  expect_r_julia_equal("1 > 0 | 2 > 3")
  expect_r_julia_equal("1 > 0 && 2 > 3")
})

test_that("distributions give R's values in Julia", {
  skip_if_julia_not_ready()
  # The value was cut off to a whole number: pnorm(0.5) was pnorm(0)
  for (eqn in c(
    "pnorm(0.5)", "dnorm(0.5, 1, 2)", "qnorm(0.25, sd = 2)", "plnorm(0.5)", "dunif(0.5, 0, 2)",
    "pbinom(3, 10, 0.4)", "dpois(3, 2.5)", "pgeom(2, 0.3)", "pweibull(0.5, 2, 1)", "qcauchy(0.3)",
    # A rate in R is a scale in Julia
    "pexp(0.5, 2)", "qexp(0.5, 2)", "pgamma(0.5, 2, 3)", "dgamma(1.5, 2, rate = 0.5)", "pgamma(0.5, 2, scale = 3)",
    # Optional arguments without a default in R
    "pt(0.5, 5)", "qt(0.25, 5)", "pf(1.5, 2, 5)", "dchisq(0.5, 3)", "pbeta(0.5, 2, 3)", "dnbinom(2, 3, 0.5)", "pnbinom(2, 3, mu = 2)",
    "pnorm(0.5, lower.tail = FALSE)", "dnorm(0.5, log = TRUE)", "pnorm(0.5, log.p = TRUE)",
    "qnorm(0.2, lower.tail = FALSE)", "qnorm(-1, log.p = TRUE)",
    "dnorm(c(0.5, 1.5))"
  )) {
    expect_r_julia_equal(eqn)
  }
})

test_that("positions and loops work in Julia", {
  skip_if_julia_not_ready()
  # Numbers are floats in Julia, which are not positions
  expect_r_julia_equal("(function(v, i) v[[i]])(c(5, 6, 7), 2)")
  expect_r_julia_equal("(function(v, i) sum(v[1:i]))(c(5, 6, 7), 2)")
  expect_r_julia_equal("(function(v, n) v[c(1, n)])(c(5, 6, 7), 3)")
  expect_r_julia_equal("(function(v) { s <- 0; for (i in seq_along(v)) s <- s + i * v[[i]]; s })(c(5, 6, 7))")
  expect_r_julia_equal("(function(n) { s <- 0; for (i in 1:n) s <- s + i; s })(3)")
  expect_r_julia_equal("sum(1:3 * 2)")
  expect_r_julia_equal("sum(seq(5, 1))")
})

test_that("functions over the values of a vector work in Julia", {
  skip_if_julia_not_ready()
  expect_r_julia_equal("sapply(c(1, 2, 3), function(x) x^2)")
  expect_r_julia_equal("Filter(function(x) x > 1, c(1, 2, 3))")
  expect_r_julia_equal("Filter(is.finite, c(1, 2, Inf))")
  expect_r_julia_equal("sapply(c(1.2, 2.5), ceiling)")
  expect_r_julia_equal("sapply(c(1, 2, 3), max, 2)")
  expect_r_julia_equal("sapply(c(1, 2, 3), function(x, a, b) a * x^b, b = 2, a = 3)")
  expect_r_julia_equal("vapply(c(1, 2, 3), function(x) x^2, numeric(1))")
  expect_r_julia_equal("rem(c(-7, 7), 3)")
  expect_r_julia_equal("mod(c(-7, 7), 3)")
})

test_that("random numbers and samples can be drawn in Julia", {
  skip_if_julia_not_ready()
  jl <- function(eqn) julia_eval(convert_equations_julia("aux", "z", eqn, character(0)))
  # Of distributions of which the translation failed
  for (eqn in c(
    "rt(3, 5)", "rf(3, 2, 5)", "rnbinom(3, 2, 0.5)", "rnbinom(3, 2, mu = 3)", "rgamma(3, 2, 4)", "rmultinom(1, 5, c(0.2, 0.3, 0.5))"
  )) {
    expect_length(jl(eqn), 3)
  }
  expect_setequal(jl("sample(c(4, 5, 6))"), c(4, 5, 6))
  expect_setequal(jl("sample(3)"), 1:3)
  expect_true(all(jl("sample(c(4, 5, 6), 10, replace = TRUE)") %in% 4:6))
  expect_equal(jl("sample(c(4, 5, 6), 1, prob = c(0, 1, 0))"), 5)
})

test_that("stop() stops the simulation in Julia", {
  skip_if_julia_not_ready()
  sfm <- stockflow() |>
    sim_settings(start = 0, stop = 2, dt = 0.1, language = "Julia") |>
    stock(s, eqn = 1) |>
    flow(f, eqn = "if (s > 1.5) stop(\"s is too large\") else 1", to = s)
  expect_error(silence(simulate(sfm)), "s is too large")
})
