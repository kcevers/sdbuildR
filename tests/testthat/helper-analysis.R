# Models of which the equilibria and bifurcations are known, for test-equilibria.R,
# test-phase_plane.R and test-bifurcations.R

quiet <- function(x) suppressMessages(suppressWarnings(x))

# energy: E (1 - E) - E D; demands: q + u (1 - E) - w E D - d D
burnout_model <- function() {
  stockflow() |>
    sim_settings(stop = 182, dt = 0.05, method = "rk4", save_by = 1) |>
    stock(energy, eqn = 0.9, label = "Energy") |>
    stock(demands, eqn = 0.1, label = "Job Demands") |>
    flow(recovery, eqn = energy * (1 - energy), to = energy) |>
    flow(effort, eqn = energy * demands, from = energy) |>
    flow(new_tasks, eqn = task_rate, to = demands) |>
    flow(undermining, eqn = undermining_rate * (1 - energy), to = demands) |>
    flow(work, eqn = 0.1 * effort, from = demands) |>
    flow(dropped, eqn = 0.02 * demands, from = demands) |>
    constant(task_rate, eqn = 0.025, label = "Task Rate") |>
    constant(undermining_rate, eqn = 0.01, label = "Undermining Rate")
}

drinking_model <- function() {
  stockflow() |>
    sim_settings(stop = 100, dt = 0.1) |>
    stock(moderate, eqn = 990) |>
    stock(problem, eqn = 10) |>
    stock(former, eqn = 0) |>
    flow(start, eqn = influence * moderate * problem / 1000, from = moderate, to = problem) |>
    flow(quit, eqn = quit_rate * problem, from = problem, to = former) |>
    flow(relapse, eqn = relapse_rate * former * problem / 1000, from = former, to = problem) |>
    flow(forget, eqn = forget_rate * former, from = former, to = moderate) |>
    constant(influence, eqn = 0.15) |>
    constant(quit_rate, eqn = 0.2) |>
    constant(relapse_rate, eqn = 1) |>
    constant(forget_rate, eqn = 0.02)
}
predation_model <- function() {
  stockflow() |>
    sim_settings(stop = 200, dt = 0.05) |>
    stock(prey, eqn = 0.4) |>
    stock(predator, eqn = 0.5) |>
    flow(growth, eqn = prey * (1 - prey / K), to = prey) |>
    flow(eaten, eqn = prey * predator / (1 + prey), from = prey) |>
    flow(births, eqn = e * eaten, to = predator) |>
    flow(deaths, eqn = predator / 6, from = predator) |>
    constant(K, eqn = 3) |>
    constant(e, eqn = 0.5)
}
switch_model <- function() {
  stockflow() |>
    sim_settings(stop = 50, dt = 0.05) |>
    stock(u, eqn = 1) |>
    stock(v, eqn = 0.5) |>
    flow(make_u, eqn = a / (1 + v^2), to = u) |>
    flow(lose_u, eqn = u, from = u) |>
    flow(make_v, eqn = b / (1 + u^2), to = v) |>
    flow(lose_v, eqn = v, from = v) |>
    constant(a, eqn = 4) |>
    constant(b, eqn = 3)
}
panic_model <- function() {
  stockflow() |>
    sim_settings(stop = 100, dt = 0.01, method = "rk4", save_by = 0.1, time_units = "minutes", only_stocks = FALSE) |>
    stock(A, eqn = 0.5, label = "Arousal") |>
    stock(PT, eqn = 0.1, label = "Perceived Threat") |>
    stock(H, eqn = 0, label = "Homeostatic Feedback") |>
    flow(change_A, eqn = r_A * (s_PT_A * PT - A - H), to = A, label = "Change in Arousal") |>
    flow(change_PT, eqn = r_PT * (1 / (1 + exp(-k * (A - h))) - PT), to = PT, label = "Change in Perceived Threat") |>
    flow(change_H, eqn = r_H * (1 / (1 + exp(-20 * (A - 0.4))) - 0.5 * H), to = H, label = "Change in Feedback") |>
    aux(k, eqn = 20 - 10 * 0.1^S, label = "Steepness") |>
    aux(h, eqn = 0.25^S, label = "Threshold") |>
    constant(S, eqn = 0.5, label = "Arousal Schema") |>
    constant(r_A, eqn = 0.5) |>
    constant(s_PT_A, eqn = 1) |>
    constant(r_PT, eqn = 1) |>
    constant(r_H, eqn = 0.05)
}

number <- function(x) sprintf("(%.15g)", x)

# A model with known equilibria: z' = g(z), hidden by mixing the stocks z at random and
# shifting them. With `total`, all flows come from an extra stock, so that the total never
# changes. The changes `g` are written with z1, z2, ...
hide <- function(g, constants = list(), total = FALSE) {
  d <- length(g)
  repeat {
    M <- matrix(stats::rnorm(d^2), d)
    if (kappa(M, exact = TRUE) < 12) break
  }
  inverse <- solve(M)
  shift <- stats::runif(d, -3, 3)
  x <- paste0("x", seq_len(d))
  start <- shift + M %*% stats::rnorm(d, 0, 0.3)
  # rnorm() and the like are not in the equations, so nothing else is random
  model <- quiet({
    model <- sim_settings(stockflow(), stop = 50, dt = 0.01)
    if (total) model <- stock(model, rest, eqn = 20)
    for (i in seq_len(d)) model <- stock(model, !!x[[i]], eqn = !!number(start[[i]]))
    for (i in seq_len(d)) {
      z <- paste(number(inverse[i, ]), "* (", x, "-", number(shift), ")", collapse = " + ")
      model <- auxiliary(model, !!paste0("z", i), eqn = !!z)
      model <- auxiliary(model, !!paste0("g", i), eqn = !!g[[i]])
    }
    for (i in seq_len(d)) {
      change <- paste(number(M[i, ]), "*", paste0("g", seq_len(d)), collapse = " + ")
      model <- if (total) {
        flow(model, !!paste0("change", i), eqn = !!change, from = rest, to = !!x[[i]])
      } else {
        flow(model, !!paste0("change", i), eqn = !!change, to = !!x[[i]])
      }
    }
    for (name in names(constants)) model <- constant(model, !!name, eqn = !!constants[[name]])
    model
  })
  # The range of the stocks that contains all states with z between -3 and 3
  range <- Map(c, shift - 3 * rowSums(abs(M)), shift + 3 * rowSums(abs(M)))
  list(
    model = model, range = stats::setNames(range, x),
    # From the rows of a matrix with z to those with x
    states = function(z) t(shift + M %*% t(z))
  )
}
