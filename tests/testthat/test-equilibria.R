range_burnout <- list(energy = c(0, 1), demands = c(0, 4))

test_that("equilibria() finds the equilibria that follow by hand, and their stability", {
  eq <- equilibria(burnout_model(), range_burnout)
  # energy = 0: demands = 0.035 / 0.02. Otherwise 0.1 e^2 - 0.09 e + 0.015 = 0
  e <- (0.09 + c(-1, 1) * sqrt(0.09^2 - 4 * 0.1 * 0.015)) / 0.2
  expect_s3_class(eq, c("equilibria_stockflow", "data.frame"), exact = TRUE)
  expect_named(eq, c("energy", "demands", "stability", "type", "eigenvalues"))
  expect_equal(eq$energy, c(0, e), tolerance = 1e-8)
  expect_equal(eq$demands, c(1.75, 1 - e), tolerance = 1e-8)
  expect_identical(eq$stability, c("stable", "unstable", "stable"))
  expect_identical(eq$type[[2]], "saddle")
})

test_that("the eigenvalues are those of the slopes, also for models that circle around", {
  # In this model, stocks go around forever: eigenvalues of -+ i sqrt(alpha * gamma)
  sfm <- stockflow("predator_prey")
  eq <- equilibria(sfm, list(prey = c(0, 100), predator = c(0, 100)))
  value <- function(name) as.numeric(sfm$variables$eqn[sfm$variables$name == name])
  expect_equal(eq$prey, c(0, value("gamma") / value("delta")))
  expect_equal(eq$predator, c(0, value("alpha") / value("beta")))
  expect_identical(eq$stability, c("unstable", "undecided"))
  expect_identical(eq$type, c("saddle", "spiral"))
  expect_equal(sort(Im(eq$eigenvalues[[2]])), c(-1, 1) * sqrt(value("alpha") * value("gamma")), tolerance = 1e-6)
})

test_that("only equilibria inside the range are found, however far apart", {
  sfm <- stockflow() |>
    stock(x, eqn = 0.5) |>
    flow(change, eqn = (1 - x) * (1 - x / 33) * (1 - x / 100), to = x)
  expect_equal(equilibria(sfm, list(x = c(0, 200)))$x, c(1, 33, 100), tolerance = 1e-8)
  expect_equal(equilibria(sfm, list(x = c(20, 50)))$x, 33, tolerance = 1e-8)
  none <- equilibria(sfm, list(x = c(2, 20)))
  expect_identical(nrow(none), 0L)
  expect_named(none, c("x", "stability", "type", "eigenvalues"))
  expect_message(print(none), "No equilibria found")
})

test_that("a constant called r, n or t0 is not taken for an argument", {
  sfm <- stockflow() |>
    stock(n, eqn = 1) |>
    flow(growth, eqn = r * n * (1 - n / K), to = n) |>
    constant(r, eqn = 1) |>
    constant(K, eqn = 10)
  expect_equal(equilibria(sfm, list(n = c(0, 50)), list(r = -1, K = 20))$n, c(0, 20))
  expect_identical(equilibria(sfm, list(n = c(0, 50)), list(r = -1))$stability, c("stable", "unstable"))
})

test_that("`conditions` with several values gives the equilibria for each combination", {
  eq <- equilibria(stockflow("cusp"), list(x = c(-3, 3)), list(sigma = 0, a = c(0, 3), b = c(-1, 1)))
  expect_named(eq, c("sigma", "a", "b", "x", "stability", "type", "eigenvalues"))
  # x^3 = a + b x
  expect_equal(eq$x^3, eq$a + eq$b * eq$x, tolerance = 1e-7)
  expect_identical(as.vector(table(eq$a, eq$b)), c(1L, 1L, 3L, 1L))
  expect_message(print(eq), "With sigma = 0")
})

test_that("a stock can be held at one value", {
  held <- equilibria(burnout_model(), list(energy = c(0.1, 1), demands = 0.4))
  expect_equal(held$energy, 0.6, tolerance = 1e-8)
  expect_identical(held$demands, 0.4)
  # The third stock of this model changes slowly
  eq <- equilibria(panic_model(), list(A = c(-1, 1), PT = c(0, 1), H = 0))
  expect_equal(eq$A[[2]], 0.5, tolerance = 1e-8)
})

test_that("a stock follows from the others if their total never changes", {
  eq <- equilibria(drinking_model(), list(problem = c(0, 1000), former = c(0, 1000)))
  expect_equal(eq$moderate + eq$problem + eq$former, rep(1000, 3))
  expect_identical(eq$stability, c("stable", "unstable", "stable"))
  expect_equal(eq$problem[[1]], 0)

  # The total is that of the initial values, which `conditions` can change
  more <- equilibria(drinking_model(), list(problem = c(0, 1000), former = c(0, 1000)), list(moderate = c(490, 990)))
  expect_identical(names(more)[1:4], c("initial_moderate", "problem", "former", "moderate"))
  expect_equal(more$moderate + more$problem + more$former, more$initial_moderate + 10)

  # A range for the stock that follows is used too
  all <- list(problem = c(0, 1000), former = c(0, 1000), moderate = c(999, 1000))
  expect_equal(equilibria(drinking_model(), all)$moderate, 1000)
})

test_that("models with infinitely many equilibria say so", {
  sir <- equilibria(stockflow("sir"), list(infected = c(0, 1e5), susceptible = c(0, 1e5)))
  expect_true(all(sir$infected == 0))
  expect_message(capture.output(print(sir)), "infinitely many")
})

test_that("a model with noise is refused, unless its noise is zero", {
  expect_error(equilibria(stockflow("cusp"), list(x = c(-3, 3))), "depends on chance")
  # Noise that is zero in the middle of the range
  noisy <- stockflow() |>
    stock(x, eqn = 1) |>
    flow(change, eqn = x * rnorm(1), to = x)
  expect_error(equilibria(noisy, list(x = c(-1, 1))), "depends on chance")
  # A random constant
  random <- stockflow() |>
    stock(x, eqn = 1) |>
    constant(k, eqn = runif(1)) |>
    flow(change, eqn = k - x, to = x)
  expect_error(equilibria(random, list(x = c(0, 3))), "depends on chance")
  expect_equal(equilibria(random, list(x = c(0, 3)), list(k = 2))$x, 2)
  # Random initial values make no difference
  start <- stockflow() |>
    stock(x, eqn = runif(1)) |>
    flow(change, eqn = 1 - x, to = x)
  expect_equal(equilibria(start, list(x = c(0, 3)))$x, 1)
})

test_that("a model that changes with time is used as it is at the start", {
  sfm <- stockflow() |>
    sim_settings(start = 0, stop = 10, dt = 0.1) |>
    stock(x, eqn = 1) |>
    constant(input, eqn = "step(times, 5, 2)") |>
    flow(change, eqn = 1 + input(t) - x, to = x)
  expect_message(eq <- equilibria(sfm, list(x = c(0, 5))), "change with time")
  expect_equal(eq$x, 1)
})

test_that("equations that only exist in part of the range are no problem", {
  sfm <- stockflow() |>
    stock(x, eqn = 1) |>
    flow(change, eqn = 2 - sqrt(x), to = x)
  expect_no_warning(eq <- equilibria(sfm, list(x = c(-10, 10))))
  expect_equal(eq$x, 4, tolerance = 1e-8)

  stops <- stockflow() |>
    stock(x, eqn = 1) |>
    flow(change, eqn = 2 - stop("no such state"), to = x)
  expect_error(equilibria(stops, list(x = c(0, 1))), "no such state")
})

test_that("the language, method and seed of the model make no difference", {
  sfm <- burnout_model()
  expected <- equilibria(sfm, range_burnout)$energy
  expect_identical(equilibria(sim_settings(sfm, language = "Julia"), range_burnout)$energy, expected)
  set.seed(1)
  before <- .Random.seed
  equilibria(sim_settings(sfm, seed = 5), range_burnout)
  expect_identical(.Random.seed, before)
})

test_that("mistakes in the arguments give a helpful error", {
  sfm <- burnout_model()
  expect_error(equilibria(sfm), "energy = c\\(lowest, highest\\)")
  expect_error(equilibria(sfm, list(energy = c(0, 1))), "Give the range of each stock")
  expect_error(equilibria(sfm, list(energy = c(1, 0), demands = c(0, 4))), "lowest and highest")
  expect_error(equilibria(sfm, list(energy = c(0, Inf), demands = c(0, 4))), "lowest and highest")
  expect_error(equilibria(sfm, list(energy = "a", demands = c(0, 4))), "lowest and highest")
  expect_error(equilibria(sfm, list(energy = 1, demands = 1)), "all are held")
  expect_error(equilibria(sfm, c(energy = 1)), "must be a list")
  expect_error(equilibria(sfm, list(c(0, 1), c(0, 4))), "its own name")
  expect_error(equilibria(sfm, list(energy = c(0, 1), energy = c(0, 1))), "its own name")
  expect_error(equilibria(sfm, c(range_burnout, wolf = 1)), "wolf")
  expect_error(equilibria(sfm, c(range_burnout, list(task_rate = c(0, 1)))), "Use `conditions`")
  expect_error(equilibria(sfm, range_burnout, list(wolf = 1)), "wolf")
  expect_error(equilibria(sfm, range_burnout, list(task_rate = "a")), "numbers")
  expect_error(equilibria(sfm, range_burnout, list(task_rate = NA_real_)), "numbers")
  expect_error(equilibria(sfm, range_burnout, n_starts = 0), "n_starts")
  expect_error(equilibria("sir", range_burnout), "stockflow")
  taken <- stockflow() |>
    stock(type, eqn = 1) |>
    flow(change, eqn = 1 - type, to = type)
  expect_error(equilibria(taken, list(type = c(0, 2))), "Rename")
})

test_that("random models: all equilibria are found, with their stability", {
  skip_on_cran()
  for (seed in 1:24) {
    set.seed(seed)
    if (seed %% 4 == 0) {
      # No equilibria
      g <- "0.5 + z1^2"
      known <- matrix(0, 0, 1)
      stable <- logical()
    } else if (seed %% 4 == 1) {
      # A spiral
      a <- runif(1, -1, 1)
      g <- c(paste(number(a), "* z1 - 2 * z2 - z1 * (z1^2 + z2^2)"), paste("2 * z1 +", number(a), "* z2 - z2 * (z1^2 + z2^2)"))
      known <- matrix(0, 1, 2)
      stable <- a < 0
    } else {
      # One to three roots for each stock
      roots <- lapply(sample(1:3, sample(1:3, 1), replace = TRUE), function(n) seq(-2, 2, length.out = n + 2)[seq_len(n) + 1] + runif(n, -0.4, 0.4))
      speed <- runif(length(roots), 0.3, 3)
      g <- vapply(seq_along(roots), function(k) {
        paste0("-", number(speed[[k]]), " * ", paste0("(z", k, " - ", number(roots[[k]]), ")", collapse = " * "))
      }, "")
      known <- unname(as.matrix(expand.grid(roots)))
      # Stable at the first and last of an odd number of roots
      stable <- unlist(lapply(seq_len(nrow(known)), function(i) {
        all(vapply(seq_along(roots), function(k) prod(known[i, k] - setdiff(roots[[k]], known[i, k])) > 0, NA))
      }))
    }
    hidden <- hide(g, total = seed %% 3 == 0)
    eq <- equilibria(hidden$model, hidden$range)
    expect_identical(nrow(eq), nrow(known), info = paste("seed", seed))
    if (nrow(known) == 0L || nrow(eq) != nrow(known)) next
    found <- as.matrix(as.data.frame(unclass(eq)[names(hidden$range)]))
    for (i in seq_len(nrow(known))) {
      apart <- apply(abs(t(found) - hidden$states(known)[i, ]), 2, max)
      expect_lt(min(apart), 1e-6)
      expect_identical(eq$stability[[which.min(apart)]] == "stable", stable[[i]], info = paste("seed", seed))
    }
  }
})

test_that("plot() shows the equilibria for each value of a constant", {
  eq <- equilibria(stockflow("cusp"), list(x = c(-3, 3)), list(sigma = 0, a = c(-1, 0, 2)))
  pl <- plot(eq, main = "Title", xlim = c(-2, 2))
  expect_plotly(pl)
  built <- plotly::plotly_build(pl)$x
  names <- vapply(built$data, function(trace) trace$name, "")
  expect_identical(names, c("Stable equilibrium", "Equilibrium, not stable"))
  expect_length(built$data[[1]]$x, sum(eq$stability == "stable"))
  expect_equal(built$layout$xaxis$range, c(-2, 2))
  expect_identical(built$layout$xaxis$title, "Normal variable")
  expect_match(built$layout$title, "Title")

  expect_error(plot(equilibria(stockflow("cusp"), list(x = c(-3, 3)), list(sigma = 0))), "several values of one constant")
  expect_error(plot(eq, stock = "y"), "must be one of")
  expect_error(plot(eq, colour = "red"), "colour")
})

test_that("a selection of an equilibria data frame prints as a data frame", {
  eq <- equilibria(burnout_model(), range_burnout)
  expect_output(print(eq[1, c("energy", "stability")]), "stability")
  expect_message(capture.output(print(eq, n = 1)), "and 2 more")
})
