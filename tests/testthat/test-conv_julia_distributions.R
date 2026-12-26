# Tests for conv_julia_distributions.R: distributions, seq() and sample()
# test-custom_func-julia.R compares their values in Julia with R's

conv <- function(eqn) convert_eqn_ast_julia(eqn, c("x", "n", "p"))


test_that("random numbers are drawn from Julia's distributions", {
  # One number is a number, several are a vector
  expect_equal(conv("rnorm(1)"), "rand(Distributions.Normal(0.0, 1.0))")
  expect_equal(conv("rnorm(10)"), "rand(Distributions.Normal(0.0, 1.0), 10)")
  expect_equal(conv("runif(n, 2, x)"), "rand(Distributions.Uniform(2.0, x), trunc(Int, n))")
  expect_equal(conv("rmultinom(1, 5, p)"), "rand(Distributions.Multinomial(5, p))")
})

test_that("a distribution is evaluated at the value in the equation", {
  # pnorm(0.5) was computed at 0
  expect_equal(conv("pnorm(0.5)"), "Distributions.cdf.(Distributions.Normal(0.0, 1.0), 0.5)")
  expect_equal(conv("dnorm(x, 1, 2)"), "Distributions.pdf.(Distributions.Normal(1.0, 2.0), x)")
  expect_equal(conv("qnorm(x, sd = 2)"), "Distributions.quantile.(Distributions.Normal(0.0, 2.0), x)")
})

test_that("logarithms and the upper tail have their own functions in Julia", {
  expect_match(conv("dnorm(x, log = TRUE)"), "^Distributions.logpdf.\\(")
  expect_match(conv("pnorm(x, log.p = TRUE)"), "^Distributions.logcdf.\\(")
  expect_match(conv("pnorm(x, lower.tail = FALSE)"), "^Distributions.ccdf.\\(")
  expect_match(conv("pnorm(x, lower.tail = FALSE, log.p = TRUE)"), "^Distributions.logccdf.\\(")
  expect_match(conv("qnorm(x, lower.tail = FALSE)"), "^Distributions.cquantile.\\(")
  expect_match(conv("qnorm(x, log.p = TRUE)"), "^Distributions.invlogcdf.\\(")
  expect_match(conv("qnorm(x, lower.tail = FALSE, log.p = TRUE)"), "^Distributions.invlogccdf.\\(")
  expect_error(conv("pnorm(x, lower.tail = n)"), "`lower.tail` of `pnorm\\(\\)` must be TRUE or FALSE")
})

test_that("parameters are those of Julia's distributions", {
  # The scale instead of the rate
  expect_equal(conv("rexp(1, 4)"), "rand(Distributions.Exponential(1 / (4.0)))")
  expect_equal(conv("rgamma(1, 2, 4)"), "rand(Distributions.Gamma(2.0, 1 / (4.0)))")
  expect_equal(conv("rgamma(1, 2, rate = x)"), "rand(Distributions.Gamma(2.0, 1 / (x)))")
  expect_equal(conv("rgamma(1, 2, scale = x)"), "rand(Distributions.Gamma(2.0, x))")

  # The mean instead of the probability
  expect_equal(conv("rnbinom(1, 3, 0.5)"), "rand(Distributions.NegativeBinomial(3.0, 0.5))")
  expect_equal(conv("rnbinom(1, 3, mu = x)"), "rand(Distributions.NegativeBinomial(3.0, (3.0) ./ ((3.0) .+ (x))))")
  expect_error(conv("rnbinom(1, 3)"), "either the argument `prob` or `mu`")

  # Optional in R
  expect_equal(conv("pt(x, 5)"), "Distributions.cdf.(Distributions.TDist(5.0), x)")
  expect_equal(conv("dchisq(x, 3, ncp = 0)"), "Distributions.pdf.(Distributions.Chisq(3.0), x)")
  expect_error(conv("pt(x, 5, ncp = 1)"), "`ncp` of `pt\\(\\)` is not supported")
})

test_that("seq() becomes a range", {
  expect_equal(conv("seq(0, 10, by = 2)"), "range(0.0, 10.0, step=2.0)")
  expect_equal(conv("seq(0, 1, length.out = 5)"), "range(0.0, 1.0, ceil(Int, 5.0))")
  expect_equal(conv("seq(0, 1, along.with = x)"), "range(0.0, 1.0, length(x))")
  expect_equal(conv("seq(by = 2, length.out = 3)"), "range(; start=1.0, step=2.0, length=ceil(Int, 3.0))")
  expect_equal(conv("seq(to = 9, length.out = 3)"), "range(; stop=9.0, step=1.0, length=ceil(Int, 3.0))")

  # A single number is the end, and R counts down if needed
  expect_equal(conv("seq(5)"), "range(1.0, 5.0, step=1.0)")
  expect_equal(conv("seq(5, 1)"), "range(5.0, 1.0, step=-1.0)")
  expect_equal(conv("seq(1, n)"), "range(1.0, n, step=(1.0 <= n ? 1.0 : -1.0))")

  # Julia does not take a length of 1 for two different values
  expect_equal(conv("seq(3, 7, length.out = 1)"), "3.0")
})

test_that("seq_along() and seq_len() give whole numbers, which can be positions", {
  expect_equal(conv("seq_along(x)"), "range(1, length(x))")
  expect_equal(conv("seq_len(5)"), "range(1, 5)")
  expect_equal(conv("seq_len(n)"), "range(1, trunc(Int, n))")
})

test_that("sample() draws one value, or a vector of several", {
  expect_equal(conv("sample(x, 1)"), "StatsBase.sample(x)")
  expect_equal(conv("sample(x, 3)"), "StatsBase.sample(x, 3, replace=false)")
  expect_equal(conv("sample(x, n, TRUE)"), "StatsBase.sample(x, trunc(Int, n), replace=true)")
  expect_equal(conv("sample(x, 2, prob = p)"), "StatsBase.sample(x, StatsBase.pweights(p), 2, replace=false)")

  # Without a size, all values in another order
  expect_equal(conv("sample(x)"), "StatsBase.sample(x, length(x), replace=false)")

  # A number stands for the numbers up to it
  expect_equal(conv("sample(5)"), "StatsBase.sample(range(1, 5), 5, replace=false)")
  expect_equal(conv("sample.int(n, 2)"), "StatsBase.sample(range(1, trunc(Int, n)), 2, replace=false)")
})
