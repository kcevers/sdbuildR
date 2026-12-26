# ==============================================================================
# Insight Maker importer: the functions of Insight Maker and their R versions
# ==============================================================================
# To support another function, add a line to .im_rules. The parts of a rule in
# braces, such as `{lookup}`, are functions in .im_handlers (insightmaker_translate.R),
# for what cannot be written as R code.


# One rule per function: how it is called in Insight Maker ~ the R code it becomes.
# Insight Maker ignores case, so the names are in lower case. An argument is
#
#   size          required
#   size =        optional, and left out of the R code if it is not given
#   size = 1      1 if it is not given
#   ...           any number of arguments
#   each          a function, or an expression with `x`
#
# x.Sort() is the same as Sort(x). A rule that starts with a period only applies to
# the first form, and a rule that ends in _text only if the first argument is text.
# Functions in the R code that neither R nor sdbuildR has are in .im_own_functions.
.im_rules <- list(
  ifthenelse(test, yes, no) ~ `{ifelse}`(test, yes, no),
  lookup(value, x, y) ~ `{lookup}`(value, x, y),

  # Numbers
  round(x, units = ) ~ floor(x + 0.5),
  ceiling(x, units = ) ~ ceiling(x),
  floor(x, units = ) ~ floor(x),
  abs(x) ~ abs(x),
  sign(x) ~ sign(x),
  sqrt(x) ~ sqrt(x),
  exp(x) ~ exp(x),
  ln(x) ~ log(x),
  log(x) ~ log10(x),
  logit(x) ~ logit(x),
  expit(x) ~ expit(x),
  factorial(x) ~ factorial(x),
  sin(x) ~ sin(x),
  cos(x) ~ cos(x),
  tan(x) ~ tan(x),
  asin(x) ~ asin(x),
  acos(x) ~ acos(x),
  atan(x) ~ atan(x),
  arcsin(x) ~ asin(x),
  arccos(x) ~ acos(x),
  arctan(x) ~ atan(x),
  unitless(x) ~ x,

  # Several numbers
  max(...) ~ max(...),
  min(...) ~ min(...),
  sum(...) ~ sum(c(...)),
  product(...) ~ prod(c(...)),
  mean(...) ~ mean(c(...)),
  median(...) ~ median(c(...)),
  stddev(...) ~ sd(c(...)),
  correlation(x, y) ~ cor(x, y),
  magnitude(x) ~ sqrt(sum(x^2)),

  # Time
  time() ~ t,
  timestep() ~ dt,
  timestart() ~ times[1],
  timeend() ~ times[length(times)],
  timelength() ~ times[length(times)] - times[1],
  seconds(x = t) ~ `{in}`(x, "second"),
  minutes(x = t) ~ `{in}`(x, "minute"),
  hours(x = t) ~ `{in}`(x, "hour"),
  days(x = t) ~ `{in}`(x, "day"),
  weeks(x = t) ~ `{in}`(x, "week"),
  months(x = t) ~ `{in}`(x, "month"),
  quarters(x = t) ~ `{in}`(x, "quarter"),
  years(x = t) ~ `{in}`(x, "year"),
  removeunits(x, units) ~ `{in}`(x, units),
  seasonal(peak = 0) ~ cos(2 * pi * `{in}`(t - peak, "year")),
  step(start, height = 1) ~ `{over time}`(step(times, start = start, height = height)),
  staircase(start, height = 1) ~ `{over time}`(step(times, start = start, height = height)),
  pulse(start, height = 1, width = 0, every = 0) ~ `{over time}`(pulse(times, start = start, height = height, width = width, repeat_interval = every)),
  ramp(start, finish, height = 1) ~ `{over time}`(ramp(times, start = start, finish = finish, height = height)),

  # Delays
  smooth(x, period, initial = ) ~ `{smooth}`(x, period, 1, initial),
  smoothn(x, period, order, initial = ) ~ `{smooth}`(x, period, order, initial),
  delay1(x, period, initial = ) ~ `{delay}`(x, period, 1, initial),
  delay3(x, period, initial = ) ~ `{delay}`(x, period, 3, initial),
  delayn(x, period, order, initial = ) ~ `{delay}`(x, period, order, initial),

  # Random numbers
  rand(min = , max = ) ~ runif(1, min, max),
  randnormal(mean = , sd = ) ~ rnorm(1, mean, sd),
  randlognormal(mean, sd) ~ rand_lognormal(mean, sd),
  randboolean(p = 0.5) ~ rbool(p),
  randbinomial(count, p) ~ rbinom(1, count, p),
  randnegativebinomial(successes, p) ~ successes + rnbinom(1, successes, p),
  randpoisson(rate) ~ rpois(1, rate),
  randtriangular(low, high, peak) ~ rand_triangular(low, high, peak),
  randexp(rate = ) ~ rexp(1, rate),
  randgamma(alpha, beta) ~ rgamma(1, alpha, scale = beta),
  randbeta(alpha, beta) ~ rbeta(1, alpha, beta),
  randdist(x, y) ~ rand_dist(x, y),
  setrandseed(seed) ~ set.seed(seed),

  # Distributions
  cdfnormal(x, mean = , sd = ) ~ pnorm(x, mean, sd),
  pdfnormal(x, mean = , sd = ) ~ dnorm(x, mean, sd),
  invnormal(p, mean = , sd = ) ~ qnorm(p, mean, sd),
  cdflognormal(x, mean = , sd = ) ~ plnorm(x, mean, sd),
  pdflognormal(x, mean = , sd = ) ~ dlnorm(x, mean, sd),
  invlognormal(p, mean = , sd = ) ~ qlnorm(p, mean, sd),
  cdft(x, df) ~ pt(x, df),
  pdft(x, df) ~ dt(x, df),
  invt(p, df) ~ qt(p, df),
  cdff(x, df1, df2) ~ pf(x, df1, df2),
  pdff(x, df1, df2) ~ df(x, df1, df2),
  invf(p, df1, df2) ~ qf(p, df1, df2),
  cdfchisquared(x, df) ~ pchisq(x, df),
  pdfchisquared(x, df) ~ dchisq(x, df),
  invchisquared(p, df) ~ qchisq(p, df),
  cdfexponential(x, rate) ~ pexp(x, rate),
  pdfexponential(x, rate) ~ dexp(x, rate),
  invexponential(p, rate) ~ qexp(p, rate),
  cdfpoisson(x, lambda) ~ ppois(x, lambda),
  pmfpoisson(x, lambda) ~ dpois(x, lambda),

  # Vectors
  length(x) ~ length(x),
  count(...) ~ length(c(...)),
  join(...) ~ c(...),
  unique(...) ~ unique(c(...)),
  sort(...) ~ sort(c(...)),
  reverse(...) ~ rev(c(...)),
  flatten(...) ~ unlist(c(...)),
  keys(x) ~ names(x),
  values(x) ~ unname(x),
  union(x, y) ~ union(x, y),
  intersection(x, y) ~ intersect(x, y),
  difference(x, y) ~ union(setdiff(x, y), setdiff(y, x)),
  contains(x, value) ~ value %in% x,
  indexof(x, value) ~ index_of(x, value),
  select(x, indexes) ~ x[indexes],
  fill(x, value) ~ rep(value, length(x)),
  sample(x, size, again = ) ~ sample(x, size, again),
  map(x, each) ~ sapply(x, each),
  filter(x, each) ~ Filter(each, x),
  `repeat`(each, times) ~ sapply(seq_len(times), each),

  # Text
  uppercase(x) ~ toupper(x),
  lowercase(x) ~ tolower(x),
  trim(x) ~ trimws(x),
  parse(x) ~ as.numeric(x),
  split(x, by) ~ strsplit(x, by, fixed = TRUE)[[1]],
  range(x, indexes) ~ paste0(strsplit(x, "")[[1]][indexes], collapse = ""),
  .join(x, by) ~ paste0(x, collapse = by),
  length_text(x) ~ nchar(x),
  contains_text(x, value) ~ grepl(value, x, fixed = TRUE),
  indexof_text(x, value) ~ max(0, regexpr(value, x, fixed = TRUE)),
  alert(x) ~ print(x),
  console(x) ~ print(x)
)
names(.im_rules) <- vapply(.im_rules, function(rule) as.character(rule[[2L]][[1L]]), "")


# Functions of Insight Maker that take more than a line of R code. A model that uses
# one gets it as a custom function. Only use what sdbuildR can translate to Julia.
.im_own_functions <- list(
  # `mean` and `sd` are of the numbers themselves, not of their logarithm
  rand_lognormal = function(mean, sd) {
    variance <- log1p((sd / mean)^2)
    rlnorm(1, log(mean) - variance / 2, sqrt(variance))
  },
  rand_triangular = function(low, high, peak) {
    u <- runif(1)
    if (u < (peak - low) / (high - low)) {
      low + sqrt(u * (high - low) * (peak - low))
    } else {
      high - sqrt((1 - u) * (high - low) * (high - peak))
    }
  },
  # `y` is the density at each `x`, with straight lines in between
  rand_dist = function(x, y) {
    n <- length(x)
    areas <- (x[2:n] - x[1:(n - 1)]) * (y[2:n] + y[1:(n - 1)]) / 2
    area <- runif(1) * sum(areas)
    for (i in seq_along(areas)) {
      if (area <= areas[[i]]) {
        slope <- (y[[i + 1]] - y[[i]]) / (x[[i + 1]] - x[[i]])
        if (slope == 0) {
          return(x[[i]] + area / y[[i]])
        }
        return(x[[i]] + (sqrt(y[[i]]^2 + 2 * slope * area) - y[[i]]) / slope)
      }
      area <- area - areas[[i]]
    }
    x[[n]]
  },
  index_of = function(x, value) {
    for (i in seq_along(x)) {
      if (x[[i]] == value) {
        return(i)
      }
    }
    0
  },
  interpolate = function(value, x, y) {
    if (value <= x[[1]]) {
      return(y[[1]])
    }
    for (i in seq_along(x)) {
      if (value <= x[[i]]) {
        return(y[[i - 1]] + (y[[i]] - y[[i - 1]]) * (value - x[[i - 1]]) / (x[[i]] - x[[i - 1]]))
      }
    }
    y[[length(y)]]
  }
)


# Units with a meaning: the length of the time units in seconds, and angles in
# radians
.im_time_units <- c(
  second = 1, minute = 60, hour = 3600, day = 86400, week = 604800,
  month = 2628000, quarter = 7884000, year = 31536000
)
.im_angles <- c(radian = 1, degree = pi / 180)

# R functions that give another value each time
.im_random <- c(
  "runif", "rnorm", "rbool", "rbinom", "rnbinom", "rpois", "rexp", "rgamma", "rbeta",
  "rlnorm", "sample"
)

# The R functions in the rules. A variable of the model does not get the same name, as
# Julia could then not find the function. `c` becomes `[ ]` in Julia, so it is safe.
.im_r_functions <- unique(unlist(lapply(.im_rules, function(rule) {
  setdiff(all.names(rule[[3L]]), all.vars(rule[[3L]]))
})))
.im_r_functions <- setdiff(
  grep("^[[:alpha:]]", c(.im_r_functions, "ifelse", "seq", "stop"), value = TRUE),
  c("c", names(.im_own_functions))
)
