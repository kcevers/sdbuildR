# ==============================================================================
# test-explain_unit_test.R: the message of a failed unit test
# ==============================================================================

# At times 0, 0.5, ..., 5, `up` is 0, 1, ..., 10 and `down` is 5, 4, ..., -5
times <- seq(0, 5, by = 0.5)
explain <- function(expr, ...) {
  env <- list2env(list(
    up = 0:10 + 0, down = 5 - 0:10, half = rep(0.5, 11), broken = c(0, 1, NaN, rep(Inf, 8)),
    time = times, K = 4, ...
  ))
  expr <- substitute(expr)
  expect_false(eval(expr, env))
  .explain_failure(expr, env, times)
}

test_that("a failed all() gives the variable, the first time and the worst value", {
  expect_equal(explain(all(up < 4)), "up first reaches 4 at time 2 (4). Highest: 10 at time 5.")
  expect_equal(explain(all(up <= 4)), "up first exceeds 4 at time 2.5 (5). Highest: 10 at time 5.")
  expect_equal(explain(all(down > 0)), "down first drops to 0 at time 2.5 (0). Lowest: -5 at time 5.")
  expect_equal(explain(all(down >= 0)), "down first falls below 0 at time 3 (-1). Lowest: -5 at time 5.")
  expect_equal(explain(all(up == 0)), "up first differs from 0 at time 0.5 (by 1). Largest difference: 10 at time 5.")
  expect_equal(explain(all(up != 3)), "up first equals 3 at time 1.5 (3).")
  # The first value is also the worst
  expect_equal(explain(all(up > 0)), "up first drops to 0 at time 0 (0).")
})

test_that("a failed any() gives the closest value", {
  expect_equal(explain(any(up > 20)), "up never exceeds 20. Highest: 10 at time 5.")
  expect_equal(explain(any(down < -7)), "down never falls below -7. Lowest: -5 at time 5.")
  expect_equal(explain(any(up == 3.2)), "up never equals 3.2. Closest: 3 at time 1.5.")
  expect_equal(explain(any(half != 0.5)), "half never differs from 0.5.")
})

test_that("the side that varies comes first", {
  expect_equal(explain(all(0 <= down)), explain(all(down >= 0)))
  expect_equal(explain(all(K > up)), "up first reaches K at time 2 (4 versus 4). Highest: 10 versus 4 at time 5.")
})

test_that("a limit that is a variable is shown with its value", {
  expect_equal(explain(all(up <= K)), "up first exceeds K at time 2.5 (5 versus 4). Highest: 10 versus 4 at time 5.")
  expect_equal(
    explain(all(up < down)),
    "up first reaches down at time 1.5 (3 versus 2). Largest difference: 10 versus -5 at time 5."
  )
  expect_equal(explain(any(up > down + 20)), "up never exceeds down + 20. Closest: 10 versus 15 at time 5.")
})

test_that("every variable that fails is explained, and only those", {
  expect_equal(explain(all(c(up, down, half) >= 0)), explain(all(down >= 0)))
  both <- c(explain(all(up < 4)), explain(all(down < 4)))
  expect_length(both, 2)
  expect_equal(explain(all(c(up, down) < 4)), both)
  expect_equal(explain(all(up < 4 & down < 4)), both)
  expect_equal(explain(all(up < 4) & all(down < 4)), both)
  expect_equal(explain(all(up < 4) && all(half == 0.5)), both[[1]])
  expect_equal(explain(all(up < 4, down < 4, na.rm = TRUE)), both)
  expect_equal(explain(any(up > 20) || any(down < -7)), c(explain(any(up > 20)), explain(any(down < -7))))
})

test_that("single values are compared", {
  expect_equal(explain(tail(up, 1) < 0.1), "tail(up, 1) is 10, not less than 0.1.")
  expect_equal(explain(cor(up, down) > 0.2), "cor(up, down) is -1, not greater than 0.2.")
  expect_equal(explain(up[1] == K), "up[1] is 0, not equal to K (4).")
  expect_equal(explain(sum(down < 0) == 0), "sum(down < 0) is 5, not equal to 0.")
  # As many digits as needed to see the difference
  expect_equal(explain(half[1] + 1e-9 == 0.5), "half[1] + 1e-09 is 0.500000001, not equal to 0.5.")
})

test_that("max() and min() give the time", {
  expect_equal(explain(max(up) < 4), explain(all(up < 4)))
  expect_equal(explain(min(down) >= 0), explain(all(down >= 0)))
  expect_equal(explain(max(up) > 20), explain(any(up > 20)))
  expect_equal(explain(min(c(up, half)) < 0), c(explain(any(up < 0)), explain(any(half < 0))))
  expect_equal(explain(max(up, na.rm = TRUE) < 4), explain(all(up < 4)))
})

test_that("negations and isTRUE() are seen through", {
  expect_equal(explain(!any(down < 0)), explain(all(down >= 0)))
  expect_equal(explain(!all(up <= 10)), explain(any(up > 10)))
  expect_equal(explain(all(!(up > 4))), explain(all(up <= 4)))
  expect_equal(explain(isTRUE(all(up < 4))), explain(all(up < 4)))
  expect_equal(explain((all((up) < 4))), "(up) first reaches 4 at time 2 (4). Highest: 10 at time 5.")
})

test_that("times are right for part of a series", {
  expect_equal(explain(all(up[time > 3] < 9)), "up[time > 3] first reaches 9 at time 4.5 (9). Highest: 10 at time 5.")
  expect_equal(explain(all(tail(down, 3) == -5)), "tail(down, 3) first differs from -5 at time 4 (by 2).")
  expect_equal(explain(all(diff(down) >= 0)), "diff(down) first falls below 0 at time 0.5 (-1).")
  expect_equal(explain(all(abs(up - 2) < 3)), "abs(up - 2) first reaches 3 at time 2.5 (3). Highest: 8 at time 5.")
  # Sorted values have no time
  expect_equal(explain(all(sort(down) >= 0)), "sort(down) first falls below 0 (-5).")
})

test_that("other conditions show the values where they first fail", {
  expect_equal(explain(all(is.finite(broken))), "is.finite(broken) first fails at time 1, where broken is NaN.")
  expect_equal(explain(all(is.finite(c(up, broken)))), explain(all(is.finite(broken))))
  expect_equal(explain(all(broken < 5, na.rm = TRUE)), "broken first reaches 5 at time 1.5 (Inf).")
  expect_equal(
    explain(all(up < 4 | down > 4)),
    "up < 4 | down > 4 first fails at time 2, where up is 4 and down is 1."
  )
})

test_that("expressions that cannot be explained give NULL", {
  expect_null(explain(FALSE))
  expect_null(explain(identical(up, down)))
  expect_null(explain(is.character(up)))
  expect_null(explain(!is.numeric(up)))
  expect_equal(explain(identical(up, down) && TRUE), "identical(up, down) is FALSE.")
})

test_that("explaining an expression has no effect on its result", {
  # The second half of && would give an error on its own
  expect_equal(
    explain(length(up) > 20 && up[[20]] > 0),
    "length(up) is 11, not greater than 20."
  )
})
