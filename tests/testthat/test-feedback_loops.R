test_that("feedback_loops() lists the loops from short to long, starting at a stock", {
  expect_equal(feedback_loops(stockflow("sir"))$loop, c(
    "infected -> new_infections -> infected",
    "infected -> new_recoveries -> infected",
    "susceptible -> new_infections -> susceptible"
  ))

  out <- feedback_loops(stockflow("predator_prey"))
  expect_equal(out$loop, c(
    "predator -> predator_births -> predator",
    "predator -> predator_deaths -> predator",
    "prey -> prey_births -> prey",
    "prey -> prey_deaths -> prey",
    "predator -> prey_deaths -> prey -> predator_births -> predator"
  ))
  expect_equal(out$variables, c(2, 2, 2, 2, 4))
})

test_that("loops go through auxiliaries, but not through initial values", {
  sfm <- stockflow() |>
    stock(S, eqn = a) |>
    auxiliary(a, eqn = S * k) |>
    constant(k, eqn = 2)
  # S has no flow: a only gives its initial value
  expect_equal(nrow(feedback_loops(sfm)), 0)

  sfm <- flow(sfm, inflow, eqn = a, to = S)
  expect_equal(feedback_loops(sfm)$loop, "S -> a -> inflow -> S")
})

test_that("a flow between two stocks links to both", {
  sfm <- stockflow() |>
    stock(A, eqn = 1) |>
    stock(B, eqn = 0) |>
    flow(move, eqn = A - B, from = A, to = B)
  expect_equal(feedback_loops(sfm)$loop, c("A -> move -> A", "B -> move -> B"))
})

test_that("lookups are in a loop only when they stand for their value", {
  sfm <- stockflow() |>
    stock(S, eqn = 1) |>
    stock(other, eqn = 1) |>
    lookup(effect, xpts = c(0, 1), ypts = c(0, 1), source = other)
  expect_equal(
    feedback_loops(flow(sfm, inflow, eqn = "effect(S)", to = S))$loop, "S -> inflow -> S"
  )
  # The value of `effect` depends on `other`, but effect(S) doesn't
  expect_equal(nrow(feedback_loops(flow(sfm, inflow, eqn = "effect(S)", to = other))), 0)
  expect_equal(
    feedback_loops(flow(sfm, inflow, eqn = "effect", to = other))$loop,
    "other -> effect -> inflow -> other"
  )
})

test_that("custom functions pass on the influence of their arguments", {
  sfm <- stockflow() |>
    custom_func(f, eqn = "function(x) { y <- x; y }") |>
    stock(S, eqn = 1) |>
    flow(inflow, eqn = f(S), to = S)
  expect_equal(feedback_loops(sfm)$loop, "S -> inflow -> S")
})

test_that("`name` keeps the loops through all these variables", {
  sfm <- stockflow("predator_prey")
  expect_equal(nrow(feedback_loops(sfm, name = predator)), 3)
  expect_equal(feedback_loops(sfm, name = c("prey", "predator"))$variables, 4)
  # Constants don't change, so they are not in a loop
  expect_equal(nrow(feedback_loops(stockflow("sir"), name = contact_rate)), 0)
  expect_error(feedback_loops(sfm, name = wolf), "`wolf` does not exist")
})

test_that("`max_length` limits the length of the loops", {
  sfm <- stockflow("jdr")
  all <- feedback_loops(sfm)
  expect_equal(nrow(all), 19)
  expect_equal(feedback_loops(sfm, max_length = Inf), all)
  expect_equal(feedback_loops(sfm, max_length = 4)$loop, all$loop[all$variables <= 4])
  for (wrong in list(0, "a", NA, c(1, 2))) {
    expect_error(feedback_loops(sfm, max_length = wrong), "max_length")
  }
})

test_that("models with very many loops give the shortest ones, with a message", {
  # Seven stocks that all influence each other
  stocks <- paste0("s", 1:7)
  sfm <- stockflow() |> stock(!!stocks, eqn = 1)
  for (s in stocks) {
    sfm <- flow(sfm, paste0("f_", s), eqn = !!paste(stocks, collapse = " + "), to = !!s)
  }
  expect_message(out <- feedback_loops(sfm), "at most 10 variables")
  # The number of loops through k of 7 stocks is choose(7, k) * factorial(k - 1)
  n_loops <- choose(7, 1:7) * factorial(0:6)
  expect_equal(as.vector(table(out$variables)), n_loops[1:5])
  expect_no_message(all <- feedback_loops(sfm, max_length = Inf))
  expect_equal(as.vector(table(all$variables)), n_loops)
})

test_that("models without loops give an empty data frame", {
  expect_equal(nrow(feedback_loops(stockflow())), 0)
  expect_equal(names(feedback_loops(stockflow())), c("loop", "variables"))
  expect_equal(nrow(feedback_loops(stockflow() |> stock(S, eqn = 1))), 0)
  expect_message(print(feedback_loops(stockflow())), "No feedback loops")
})

test_that("feedback loops are printed one per line", {
  loops <- feedback_loops(stockflow("jdr"))
  expect_message(print(loops), "Feedback Loops (19)", fixed = TRUE)
  expect_message(print(loops), "energy -> effort -> energy", fixed = TRUE)
  expect_message(print(loops, n = 3), "and 16 more")
  expect_output(print(loops["variables"]), "variables")
})
