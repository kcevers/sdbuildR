range_burnout <- list(energy = c(0, 1), demands = c(0, 4))

test_that("on a nullcline, its stock does not change", {
  pp <- phase_plane(burnout_model(), range_burnout, paths = 1)
  on_energy <- pp$nullclines[pp$nullclines$stock == "energy", ]
  # By hand: energy = 0, or demands = 1 - energy
  expect_lt(max(pmin(abs(on_energy$energy), abs(on_energy$demands - (1 - on_energy$energy)))), 0.01)
  on_demands <- pp$nullclines[pp$nullclines$stock == "demands", ]
  expected <- (0.025 + 0.01 * (1 - on_demands$energy)) / (0.1 * on_demands$energy + 0.02)
  expect_lt(max(abs(on_demands$demands - expected)), 0.01)
})

test_that("the axes are in the order of `range`, and the equilibria those of equilibria()", {
  sfm <- burnout_model()
  pp <- phase_plane(sfm, range_burnout[2:1], paths = 0)
  expect_identical(pp$stocks, c("demands", "energy"))
  expect_equal(pp$equilibria$energy, equilibria(sfm, range_burnout[2:1])$energy)
  # Only the path of the model itself
  expect_true(all(pp$paths$own))
})

test_that("the path of the model is its simulation", {
  sfm <- burnout_model()
  own <- subset(phase_plane(sfm, range_burnout, paths = 0)$paths, own)
  sim <- as.data.frame(simulate(sfm), direction = "wide")
  expect_equal(own$energy[[1]], 0.9)
  expect_lt(max(abs(stats::approx(own$time, own$energy, sim$time)$y - sim$energy)), 2e-3)
  expect_lt(max(abs(stats::approx(own$time, own$demands, sim$time)$y - sim$demands)), 1e-2)
})

test_that("arrows point along the change in the stocks", {
  arrows <- phase_plane(burnout_model(), range_burnout, paths = 0)$arrows
  expect_identical(nrow(arrows), 256L)
  expect_equal(arrows$change_1, arrows$energy * (1 - arrows$energy) - arrows$energy * arrows$demands)
})

test_that("starting points can be given, and paths stop when they leave the plane", {
  starts <- data.frame(demands = c(0.5, 3), energy = c(0.5, 0.2))
  pp <- phase_plane(burnout_model(), range_burnout, paths = starts)
  first <- pp$paths[!duplicated(pp$paths$path), ]
  expect_equal(first$energy, c(0.5, 0.2, 0.9))
  expect_equal(first$demands, c(0.5, 3, 0.1))

  grows <- stockflow() |>
    sim_settings(stop = 100, dt = 0.1) |>
    stock(x, eqn = -5) |>
    stock(y, eqn = 0.5) |>
    flow(change, eqn = 1, to = x)
  pp <- phase_plane(grows, list(x = c(0, 10), y = c(0, 1)), paths = 1)
  # Also a path that starts outside the plane is followed until it leaves on the other side
  expect_equal(max(pp$paths$x), 11, tolerance = 0.01)
  expect_equal(min(pp$paths$x), -5)

  expect_error(phase_plane(burnout_model(), range_burnout, paths = data.frame(energy = 1)), "columns")
  expect_error(phase_plane(burnout_model(), range_burnout, paths = "a"), "whole number")
  expect_error(phase_plane(burnout_model(), range_burnout, paths = -1), "whole number")
})

test_that("a phase plane needs two stocks that can move", {
  range <- list(A = c(-0.5, 1.5), PT = c(-0.1, 1.1), H = c(0, 2))
  expect_error(phase_plane(panic_model(), range), "Hold the others")
  expect_error(phase_plane(stockflow("cusp"), list(x = c(-3, 3)), list(sigma = 0)), "needs two stocks")
  range$H <- 0
  pp <- phase_plane(panic_model(), range, paths = 1)
  expect_identical(nrow(pp$equilibria), 3L)
  expect_message(capture.output(print(pp)), "Held at one value: H = 0")
  names <- vapply(plotly::plotly_build(plot(pp))$x$data, function(trace) trace$name, "")
  expect_true("Your model, with Homeostatic Feedback = 0" %in% names)

  # Three stocks with a fixed total have a phase plane too
  sir <- phase_plane(stockflow("sir"), list(susceptible = c(0, 1e5), infected = c(0, 1e5)), paths = 2)
  expect_plotly(plot(sir))
})

test_that("conditions change the model, and need one value each", {
  sfm <- burnout_model()
  expect_error(phase_plane(sfm, range_burnout, list(task_rate = c(0, 1))), "one value")
  pp <- phase_plane(sfm, range_burnout, list(task_rate = 0.06, energy = 0.5), paths = 0)
  expect_identical(nrow(pp$equilibria), 1L)
  expect_equal(pp$paths$energy[[1]], 0.5)
})

test_that("plot() shows the nullclines, paths and equilibria", {
  pp <- phase_plane(burnout_model(), range_burnout, paths = 2)
  pl <- plot(pp, colors = c(demands = "darkgreen"), main = "Title", ylab = "Tasks")
  expect_plotly(pl)
  built <- plotly::plotly_build(pl)$x
  names <- vapply(built$data, function(trace) trace$name, "")
  expect_setequal(names, c(
    "Direction", "Other starting points", "Your model", "Start of your model",
    "Energy does not change", "Job Demands does not change", "Stable equilibrium", "Equilibrium, not stable"
  ))
  color <- function(name) built$data[[match(name, names)]]$line$color
  expect_identical(color("Energy does not change"), .analysis_colors[[1]])
  expect_identical(color("Job Demands does not change"), "#006400")
  expect_identical(built$layout$yaxis$title, "Tasks")
  expect_equal(built$layout$yaxis$range, c(0, 4))
  expect_error(plot(pp, colour = "red"), "colour")
})

test_that("a model that never moves can be plotted", {
  still <- stockflow() |>
    sim_settings(stop = 10, dt = 0.1) |>
    stock(x, eqn = 1) |>
    stock(y, eqn = 1)
  pp <- phase_plane(still, list(x = c(0, 2), y = c(0, 2)), paths = 1)
  expect_identical(nrow(pp$nullclines), 0L)
  expect_true(attr(pp$equilibria, "infinite"))
  expect_plotly(plot(pp))
})
