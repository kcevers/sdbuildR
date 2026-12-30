# Needs install_julia_env(extras = "bifurcations")
skip_without_bifurcations <- function() {
  skip_if_julia_not_ready()
  skip_if_not(julia_extra_installed("bifurcations"), "the extra \"bifurcations\" is not installed")
}

# Are these the types and places of the bifurcations?
expect_bifurcations <- function(b, expected, tolerance = 1e-5) {
  first <- names(b$varied)[[1]]
  points <- b$points[order(b$points$type, b$points[[first]]), ]
  if (length(expected) > 0L) expected <- expected[order(names(expected), expected)]
  expect_identical(points$type, as.character(names(expected)))
  if (length(expected) > 0L && nrow(points) == length(expected)) {
    expect_lt(max(abs(points[[first]] - expected)), tolerance)
  }
}

range_burnout <- list(energy = c(0, 1), demands = c(0, 4))

test_that("mistakes in the arguments give a helpful error, without starting Julia", {
  sfm <- burnout_model()
  expect_error(bifurcations(sfm), "one or two constants")
  expect_error(bifurcations(sfm, range_burnout), "one or two constants")
  expect_error(bifurcations(sfm, c(range_burnout, task_rate = 1)), "one or two constants")
  expect_error(bifurcations(sfm, list(task_rate = c(0, 1))), "Give the range of each stock")
  expect_error(bifurcations(sfm, c(range_burnout, list(wolf = c(0, 1)))), "wolf")
  range <- c(range_burnout, list(task_rate = c(0, 0.06)))
  expect_error(bifurcations(sfm, range, list(task_rate = 1)), "both")
  expect_error(bifurcations(sfm, range, list(undermining_rate = 1:2)), "one value")
  expect_error(bifurcations(sfm, range, cycles = "yes"), "cycles")
  expect_error(bifurcations(sfm, range, n_values = 0), "n_values")
  expect_error(bifurcations(sfm, c(range, list(undermining_rate = c(0.5, 1)))), "must contain its value")
  expect_error(bifurcations(stockflow("cusp"), list(x = c(-3, 3), a = c(-1, 1))), "depends on chance")
  sir <- list(susceptible = c(0, 1e5), infected = c(0, 1e5), recovery_rate = c(0.1, 1))
  sir <- sir[names(sir) %in% stockflow("sir")$variables$name]
  if (length(sir) == 3L) expect_error(bifurcations(stockflow("sir"), sir), "infinitely many")
  # Nothing to follow
  grows <- stockflow() |>
    stock(x, eqn = 1) |>
    constant(k, eqn = 1) |>
    flow(change, eqn = 1 + k^2, to = x)
  expect_error(bifurcations(grows, list(x = c(0, 1), k = c(0, 1))), "nothing to follow")
})

test_that("curves are cut at the edges of the range", {
  curve <- function(p, u, number = 1) data.frame(curve = number, p = p, stable = TRUE, u1 = u)
  # Inside everywhere
  x <- rbind(curve(c(0.2, 0.5), c(0.1, 0.4)), curve(c(0.1, 0.3), c(0.6, 0.7), 2))
  expect_identical(cut_at_edges(x, c("p", "u1"))$piece, c(1L, 1L, 2L, 2L))
  # Out at the top and back in: two pieces that end at the edge
  out <- cut_at_edges(curve(c(0, 0.2, 0.4, 0.6), c(0.8, 1.2, 1.2, 0.8)), c("p", "u1"))
  expect_equal(out$p, c(0, 0.1, 0.5, 0.6))
  expect_equal(out$u1, c(0.8, 1, 1, 0.8))
  expect_identical(length(unique(out$piece)), 2L)
  # Through a corner, one point, and nothing at all
  expect_equal(cut_at_edges(curve(c(0.9, 1.1), c(0.8, 1.2)), c("p", "u1"))$u1, c(0.8, 1))
  expect_identical(nrow(cut_at_edges(curve(0.5, 0.5), c("p", "u1"))), 1L)
  expect_identical(nrow(cut_at_edges(curve(2, 0.5), c("p", "u1"))), 0L)
  expect_identical(nrow(cut_at_edges(curve(1, 1)[0L, ], c("p", "u1"))), 0L)
})

test_that("bifurcations() finds the bifurcations that follow by hand", {
  skip_without_bifurcations()
  b <- bifurcations(burnout_model(), c(range_burnout, list(task_rate = c(0, 0.06))))
  expect_s3_class(b, "bifurcations_stockflow")
  expect_bifurcations(b, c(transcritical = 0.01, "saddle-node" = 0.03025), 1e-7)
  expect_null(b$curves)
  expect_length(b$not_followed, 0)

  # Stable up to the saddle-node, and energy = 0 is stable from the transcritical on
  healthy <- b$equilibria[b$equilibria$energy > 0.55 + 1e-3, ]
  expect_true(all(healthy$stable))
  collapsed <- b$equilibria[abs(b$equilibria$energy) < 1e-9 & abs(b$equilibria$task_rate - 0.01) > 1e-4, ]
  expect_identical(collapsed$stable, collapsed$task_rate > 0.01)

  hopf <- 10 * (10 + 8 / 3 + 3) / (10 - 8 / 3 - 1)
  b <- bifurcations(stockflow("lorenz"), list(x = c(-20, 20), y = c(-20, 20), z = c(0, 50), rho = c(0, 30)))
  expect_bifurcations(b, c(pitchfork = 1, Hopf = hopf, Hopf = hopf))
  expect_identical(b$points$kind, c("", "subcritical", "subcritical"))

  # With a fixed total: r^2 - 0.4666667 r + 0.0484 = 0
  b <- bifurcations(drinking_model(), list(problem = c(0, 1000), former = c(0, 1000), relapse_rate = c(0, 1.5)))
  expect_bifurcations(b, c("saddle-node" = 0.7 / 3 + sqrt((0.7 / 3)^2 - 0.0484)), 1e-6)
})

test_that("two constants give the curve that follows by hand", {
  skip_without_bifurcations()
  b <- bifurcations(burnout_model(), c(range_burnout, list(task_rate = c(0, 0.06), undermining_rate = c(0, 0.05))))
  u <- b$curves$undermining_rate
  e <- (0.08 + u) / 0.2
  # Between the edges, where a curve is cut on a straight line
  inner <- u > 0 & u < 0.05
  expect_lt(max(abs(b$curves$task_rate - (1 - e) * (0.1 * e + 0.02 - u))[inner]), 1e-8)
  expect_equal(range(u), c(0, 0.05))
  expect_equal(b$now, c(task_rate = 0.025, undermining_rate = 0.01))
  expect_message(capture.output(print(b)), "only saddle-node and Hopf")

  names <- vapply(plotly::plotly_build(plot(b))$x$data, function(trace) trace$name, "")
  expect_identical(names, c("Saddle-node bifurcation", "Your model now (task_rate = 0.025, undermining_rate = 0.01)"))

  # A curve needs a bifurcation to start from: this one is at a = b - 6
  sfm <- stockflow() |>
    stock(x, eqn = 1) |>
    flow(change, eqn = a - b + 6 - x^2, to = x) |>
    constant(a, eqn = 0) |>
    constant(b, eqn = 3)
  b <- bifurcations(sfm, list(x = c(-4, 4), a = c(-1, 1), b = c(2, 8)))
  expect_identical(nrow(b$curves), 0L)
  expect_message(print(b), "other order")
  b <- bifurcations(sfm, list(x = c(-4, 4), b = c(2, 8), a = c(-1, 1)))
  expect_lt(max(abs(b$curves$b - b$curves$a - 6)), 1e-8)
})

test_that("cycles are those of a simulation", {
  skip_without_bifurcations()
  sfm <- predation_model()
  range <- list(prey = c(0, 5), predator = c(0, 3), K = c(0.2, 4))
  b <- bifurcations(sfm, range, cycles = TRUE)
  expect_bifurcations(b, c(transcritical = 0.5, Hopf = 2))
  expect_identical(b$points$kind, c("", "supercritical"))
  expect_true(all(b$cycles$stable))
  cycle <- b$cycles[round(0.6 * nrow(b$cycles)), ]
  change <- function(t, x, p) {
    list(c(x[1] * (1 - x[1] / cycle$K) - x[1] * x[2] / (1 + x[1]), x[2] * (0.5 * x[1] / (1 + x[1]) - 1 / 6)))
  }
  settled <- deSolve::ode(c(0.6, 1), seq(0, 4000, 10), change, NULL, rtol = 1e-9, atol = 1e-11)[401, 2:3]
  run <- deSolve::ode(settled, seq(0, 200, 0.01), change, NULL, rtol = 1e-9, atol = 1e-11)
  expect_equal(c(min(run[, 2]), max(run[, 2])), c(cycle$lowest_prey, cycle$highest_prey), tolerance = 0.01)
  up <- which(diff(sign(run[, 2] - 0.5)) > 0)
  expect_equal(mean(diff(run[up, 1])), cycle$period, tolerance = 1e-3)

  names <- vapply(plotly::plotly_build(plot(b, stock = "predator"))$x$data, function(trace) trace$name, "")
  expect_setequal(names, c(
    "Stable equilibrium", "Equilibrium, not stable", "Stable cycle (lowest and highest)",
    "Transcritical bifurcation", "Hopf bifurcation"
  ))
})

test_that("`conditions` and held stocks are used", {
  skip_without_bifurcations()
  b <- bifurcations(stockflow("cusp"), list(x = c(-3, 3), a = c(-3, 3)), list(sigma = 0, b = 1))
  expect_bifurcations(b, c("saddle-node" = -2 / sqrt(27), "saddle-node" = 2 / sqrt(27)))
  none <- bifurcations(stockflow("cusp"), list(x = c(-3, 3), a = c(-1, 1)), list(sigma = 0, b = -1))
  expect_identical(nrow(none$points), 0L)
  expect_message(print(none), "No bifurcations found")
  expect_plotly(plot(none))

  held <- bifurcations(panic_model(), list(A = c(-0.5, 1.5), PT = c(-0.1, 1.1), H = 0, s_PT_A = c(0, 2)))
  expect_true(all(held$points$type == "saddle-node"))
})

test_that("print() tells which equilibria could not be followed", {
  skip_without_bifurcations()
  b <- bifurcations(stockflow("cusp"), list(x = c(-3, 3), a = c(-3, 3)), list(sigma = 0))
  expect_no_message(capture.output(print(b)), message = "could be followed")
  b$not_followed <- c(0.5, 1)
  expect_message(capture.output(print(b)), "Not all equilibria at a = 0.5 and 1 could be followed")
  b$not_located <- 0.2
  expect_message(capture.output(print(b)), "Near a = 0.2")
})

test_that("simulations in Julia give the same result after bifurcations()", {
  skip_without_bifurcations()
  sfm <- sim_settings(burnout_model(), language = "Julia")
  before <- as.data.frame(simulate(sfm))
  bifurcations(sfm, c(range_burnout, list(task_rate = c(0, 0.06))))
  expect_equal(as.data.frame(simulate(sfm)), before)
})

test_that("random models: the type and place of each bifurcation", {
  skip_without_bifurcations()
  for (seed in 1:16) {
    set.seed(seed)
    m0 <- round(runif(1, -2, 2), 3)
    a <- runif(1, 0.5, 1.5)
    mu <- paste0("(mu - ", number(m0), ")")
    kind <- c("saddle_node", "transcritical", "pitchfork", "hopf", "none", "neutral_saddle", "two", "s_shape")[[seed %% 8 + 1]]
    g <- switch(kind,
      saddle_node = paste0(mu, " - z1^2"),
      transcritical = paste0(mu, " * z1 - z1^2"),
      pitchfork = paste0(mu, " * z1 - z1^3"),
      hopf = c(paste0(mu, " * z1 - 2 * z2 - z1 * (z1^2 + z2^2)"), paste0("2 * z1 + ", mu, " * z2 - z2 * (z1^2 + z2^2)")),
      none = paste0(mu, " - z1"),
      neutral_saddle = c("z1 - z1^3", paste0("-(1 + 0.5 * ", mu, ") * z2")),
      two = paste0("z1 * (", mu, " + ", number(a), " * z1 - z1^2)"),
      s_shape = paste0(mu, " + ", number(a), " * z1 - z1^3")
    )
    expected <- switch(kind,
      saddle_node = c("saddle-node" = m0),
      transcritical = c(transcritical = m0),
      pitchfork = c(pitchfork = m0),
      hopf = c(Hopf = m0),
      two = c(transcritical = m0, "saddle-node" = m0 - a^2 / 4),
      s_shape = c("saddle-node" = m0 - 2 * (a / 3)^1.5, "saddle-node" = m0 + 2 * (a / 3)^1.5),
      numeric(0)
    )
    hidden <- hide(c(g, "0.5 * z1^2 - z3"[length(g) == 2L], "0.5 * z1^2 - z2"[length(g) == 1L]), list(mu = m0 + 0.2), total = seed > 8)
    b <- quiet(bifurcations(hidden$model, c(hidden$range, list(mu = m0 + c(-1.13, 0.97)))))
    expect_bifurcations(b, expected)
  }
})
