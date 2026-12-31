# AST-based R -> Julia translator (convert_eqn_ast_julia), the only
# translation the Julia backend uses


test_that("arithmetic operators are broadcast and numbers become floats", {
  vnames <- julia_ast_vnames()

  expect_equal(convert_eqn_ast_julia("r * X", vnames), "r .* X")
  expect_equal(convert_eqn_ast_julia("r * X^2 / K", vnames), "r .* X .^ 2.0 ./ K")
  expect_equal(convert_eqn_ast_julia("a + b - c", vnames), "a .+ b .- c")
  expect_equal(convert_eqn_ast_julia("1", vnames), "1.0")
  expect_equal(convert_eqn_ast_julia(".01", vnames), "0.01")
  expect_equal(convert_eqn_ast_julia("(a + b) * c", vnames), "(a .+ b) .* c")
})

test_that("unary minus and comparisons translate", {
  vnames <- julia_ast_vnames()

  expect_equal(convert_eqn_ast_julia("-x", vnames), "-x")
  expect_equal(convert_eqn_ast_julia("a > b", vnames), "a .> b")
  expect_equal(convert_eqn_ast_julia("a == b", vnames), "a .== b")
})

test_that("known functions map and broadcast as in syntax_julia", {
  vnames <- julia_ast_vnames()

  expect_equal(convert_eqn_ast_julia("exp(-x)", vnames), "exp.(-x)")
  expect_match(convert_eqn_ast_julia("min(a, b)", vnames), "^r_min\\(a, b\\)$")
  expect_match(
    convert_eqn_ast_julia("ifelse(x > 0, a, b)", vnames),
    "ifelse\\.\\(x \\.> 0\\.0, a, b\\)"
  )
})

test_that("namespaced calls drop the namespace (valid Julia)", {
  vnames <- julia_ast_vnames()

  out <- convert_eqn_ast_julia("base::sum(x)", vnames)
  expect_false(is.null(out))
  expect_false(grepl("base::", out))
  expect_match(out, "sum")
})

test_that("unknown functions (custom/gf) are emitted verbatim for later substitution", {
  vnames <- julia_ast_vnames()

  expect_equal(convert_eqn_ast_julia("gf1(Stock1)", vnames), "gf1(Stock1)")
})

test_that("distributions reuse the existing reparameterisation", {
  vnames <- julia_ast_vnames()

  expect_equal(
    convert_eqn_ast_julia("rnorm(1, dt)", vnames),
    "rand(Distributions.Normal(dt, 1.0))"
  )
})

test_that("ranges, indexing and special operators translate", {
  vnames <- julia_ast_vnames()

  expect_equal(convert_eqn_ast_julia("a:b", vnames), "a:b")
  expect_equal(convert_eqn_ast_julia("2:10", vnames), "2:10") # whole numbers
  expect_equal(convert_eqn_ast_julia("1:n", vnames), "1:trunc(Int, n)")
  # R does the range first: (1:3) * 2
  expect_equal(convert_eqn_ast_julia("1:3 * 2", vnames), "(1:3) .* 2.0")
  expect_equal(convert_eqn_ast_julia("v[1]", vnames), "v[1]") # integer index (not v[1.0])
  expect_equal(convert_eqn_ast_julia("v[i]", vnames), "v[i]")
  expect_equal(convert_eqn_ast_julia("a %/% b", vnames), "(a .\\u2298 b)")
  expect_equal(convert_eqn_ast_julia("a %% b", vnames), "(a .\\u2295 b)")
  expect_equal(convert_eqn_ast_julia("a %in% b", vnames), "in(b).(a)")
  expect_equal(convert_eqn_ast_julia("a %*% b", vnames), "(a * b)")
})

test_that("positions are whole numbers, which Julia needs", {
  conv <- function(eqn) convert_eqn_ast_julia(eqn, julia_ast_vnames())
  expect_equal(conv("v[[2]]"), "v[2]")
  expect_equal(conv("v[[n]]"), "v[trunc(Int, n)]")
  expect_equal(conv("v[[i + 1]]"), "v[trunc(Int, i .+ 1.0)]")
  expect_equal(conv("v[[length(v)]]"), "v[length(v)]")
  expect_equal(conv("v[n - 1]"), "v[trunc.(Int, n .- 1.0)]")
  expect_equal(conv("v[2:n]"), "v[2:trunc(Int, n)]")
  expect_equal(conv("v[c(1, n)]"), "v[[1, trunc(Int, n)]]")
  # A condition is not a position
  expect_equal(conv("v[v > 2]"), "v[v .> 2.0]")
})

test_that("functions written in place, sapply() and lists translate", {
  conv <- function(eqn) convert_eqn_ast_julia(eqn, julia_ast_vnames())
  expect_equal(conv("(function(x) x + 1)(2)"), "((x) -> begin\n    x .+ 1.0\nend)(2.0)")
  expect_equal(conv("sapply(v, function(x) x + 1)"), "map((x) -> begin\n    x .+ 1.0\nend, v)")
  expect_equal(conv("Filter(function(x) x > 1, v)"), "filter((x) -> begin\n    x .> 1.0\nend, v)")
  expect_equal(conv("sapply(v, ceiling)"), "map((sdbuildR_i) -> begin\n    ceil.(sdbuildR_i)\nend, v)")
  expect_equal(conv("vapply(v, function(x) x, numeric(1))"), conv("sapply(v, function(x) x)"))
  # Extra arguments, in the order of the function
  expect_equal(conv("sapply(v, function(x, a, b) a, b = 1, a = 2)"), conv("sapply(v, function(x, a, b) a, 2, 1)"))
  expect_error(conv("sapply(v, function(x, a = 1, b = 2) b, b = 3)"), "first arguments")
  expect_error(conv("sapply(v, sqrt, simplify = FALSE)"), "simplify")
  expect_error(conv("sapply(v)"), "needs a vector and a function")
  expect_equal(conv("list(1, c(2, 3))"), "[1.0, [2.0, 3.0]]")
  expect_equal(conv("stop(\"no\")"), "error(\"no\")")
  expect_equal(conv("rem(a, b) + mod(a, b)"), "rem.(a, b) .+ mod.(a, b)")
})

test_that("operators keep R's grouping where Julia's order of operations differs", {
  vnames <- julia_ast_vnames()

  # R's %op% operators bind tighter than * and +
  expect_equal(convert_eqn_ast_julia("a + b %% c", vnames), "a .+ (b .\\u2295 c)")
  expect_equal(convert_eqn_ast_julia("a %% b * c", vnames), "(a .\\u2295 b) .* c")
  expect_equal(convert_eqn_ast_julia("a * b %/% c", vnames), "a .* (b .\\u2298 c)")
  expect_equal(convert_eqn_ast_julia("-7 %% 3", vnames), "((-7.0) .\\u2295 3.0)")
  # R's ! applies to the whole comparison
  expect_equal(convert_eqn_ast_julia("!a == b", vnames), ".!(a .== b)")
  expect_equal(convert_eqn_ast_julia("!a %in% b", vnames), ".!(in(b).(a))")
  expect_equal(convert_eqn_ast_julia("!a", vnames), ".!a")
  # & and | come after comparisons in R, as && and || do in both
  expect_equal(convert_eqn_ast_julia("a > b & c < x", vnames), "((a .> b) .& (c .< x))")
  expect_equal(convert_eqn_ast_julia("a | b", vnames), "(a .| b)")
  expect_equal(convert_eqn_ast_julia("a > b && c < x", vnames), "a .> b && c .< x")
  # Arithmetic is ordered the same way, so it gets no extra parentheses
  expect_equal(convert_eqn_ast_julia("-x^2", vnames), "-x .^ 2.0")
  expect_equal(convert_eqn_ast_julia("a + b * c", vnames), "a .+ b .* c")
})

test_that("functions that Julia defines differently use R's version", {
  vnames <- julia_ast_vnames()

  # NaN outside the domain, as in R (see src/r_functions.jl in SystemDynamicsBuildR.jl)
  expect_equal(convert_eqn_ast_julia("sqrt(a)", vnames), "r_sqrt.(a)")
  expect_equal(convert_eqn_ast_julia("asin(a)", vnames), "r_asin.(a)")
  # R's log() takes the base second, Julia's first
  expect_equal(convert_eqn_ast_julia("log(a)", vnames), "r_log.(a)")
  expect_equal(convert_eqn_ast_julia("log(a, 2)", vnames), "r_log.(a, 2.0)")
  expect_equal(convert_eqn_ast_julia("log(a, base = b)", vnames), "r_log.(a, b)")
  expect_equal(convert_eqn_ast_julia("atan2(a, b)", vnames), "atan.(a, b)")
  # Powers that are whole numbers written out agree; other powers can be NaN
  expect_equal(convert_eqn_ast_julia("a^2", vnames), "a .^ 2.0")
  expect_equal(convert_eqn_ast_julia("a^0.5", vnames), "r_pow.(a, 0.5)")
  expect_equal(convert_eqn_ast_julia("a^b", vnames), "r_pow.(a, b)")
  # A second argument goes after the first
  expect_equal(convert_eqn_ast_julia("nrow(a)", vnames), "size(a, 1)")
  expect_equal(convert_eqn_ast_julia("ncol(a)", vnames), "size(a, 2)")
  # R's gamma functions, which are NaN or Inf at the poles
  expect_equal(convert_eqn_ast_julia("gamma(a)", vnames), "r_gamma.(a)")
  expect_equal(convert_eqn_ast_julia("lgamma(a)", vnames), "r_lgamma.(a)")
  expect_equal(convert_eqn_ast_julia("beta(a, b)", vnames), "r_beta.(a, b)")
  expect_equal(convert_eqn_ast_julia("lbeta(a, b)", vnames), "r_lbeta.(a, b)")
  expect_equal(convert_eqn_ast_julia("lfactorial(a)", vnames), "r_lfactorial.(a)")
})

test_that("the model's own functions take precedence over R's", {
  vnames <- structure(c("a", "b", "beta"), functions = "beta")
  expect_equal(convert_eqn_ast_julia("beta(a, b)", vnames), "beta(a, b)")
  expect_equal(convert_eqn_ast_julia("base::beta(a, b)", vnames), "r_beta.(a, b)")
  # A constant with the name of a function does not hide the function, as in R
  vnames <- c("a", "b", "beta")
  expect_equal(convert_eqn_ast_julia("beta(a, b)", vnames), "r_beta.(a, b)")
})

test_that("the R functions of SystemDynamicsBuildR.jl are protected names", {
  # The translated equations call them, so a model variable cannot shadow them
  expect_true(all(c(
    "r_sqrt", "r_log", "r_pow", "r_gamma", "r_lgamma", "r_beta", "r_lbeta",
    "r_factorial", "r_lfactorial", "r_choose", "r_na_lookup"
  ) %in% protected_names))
  # As are the names of the model and setup functions' arguments
  expect_true(all(c("sdbuildR_values", "sdbuildR_recorder") %in% protected_names))
})

test_that("control flow and function definitions translate", {
  vnames <- julia_ast_vnames()

  expect_equal(
    convert_eqn_ast_julia("if (a) b else c", vnames),
    "if a\n    b\nelse\n    c\nend"
  )
  expect_equal(
    convert_eqn_ast_julia("for (i in 1:n) { s <- s + i }", c(vnames, "s")),
    "for i in 1:trunc(Int, n)\n    s = s .+ i\nend"
  )
  expect_equal(
    convert_eqn_ast_julia("while (x > 1) { x <- x / 2 }", vnames),
    "while x .> 1.0\n    x = x ./ 2.0\nend"
  )
  # name = function(...) {...} becomes a named Julia function definition
  out <- convert_eqn_ast_julia("f = function(x, p = 2) { return(x^p) }", vnames)
  expect_match(out, "^function f\\(x, p = 2\\.0\\)")
  expect_match(out, "end$")
})

test_that("unsupported constructs give an error that names them", {
  vnames <- julia_ast_vnames()
  unsupported <- function(eqn, msg) {
    expect_error(convert_eqn_ast_julia(eqn, vnames), msg,
      class = "stockflow_julia_conversion_error"
    )
  }

  unsupported("a$b", "`\\$` is not supported")
  unsupported("a@b", "`@` is not supported")
  unsupported("a %o% b", "`%o%` is not supported")
  unsupported("a ~ b", "`~` is not supported")
  unsupported("(f)(x)", "`\\(f\\)` is not supported")
  unsupported("f <- function(...) 1", "`...` argument")
  unsupported("f <- function(a = 1, x) x", "default value must come after")
  unsupported("x[TRUE]", "Logical indices")
  unsupported("v[1.5]", "not whole numbers")
  unsupported("v[[\"a\"]]", "Names as indices")
  unsupported("sum(x, na.rm = TRUE)", "na.rm")

  # Through the model's translation, the error names the variable
  expect_error(
    convert_equations_julia("aux", "z", "a %o% b", vnames),
    "the equation of `z`.*`%o%` is not supported",
    class = "stockflow_julia_conversion_error"
  )
})

test_that("non-finite and missing literals translate", {
  vnames <- julia_ast_vnames()

  expect_equal(convert_eqn_ast_julia("Inf", vnames), "Inf")
  expect_equal(convert_eqn_ast_julia("-Inf", vnames), "-Inf")
  expect_equal(convert_eqn_ast_julia("NaN", vnames), "NaN")
  expect_equal(convert_eqn_ast_julia("1e10", vnames), "10000000000.0")
  expect_equal(convert_eqn_ast_julia("2.5e-3", vnames), "0.0025")
  expect_equal(convert_eqn_ast_julia("NA", vnames), "missing")
  expect_equal(convert_eqn_ast_julia("NULL", vnames), "nothing")
  expect_equal(convert_eqn_ast_julia("c(NULL, NA)", vnames), "[nothing, missing]")
  expect_equal(convert_eqn_ast_julia("c(T, F, TRUE, FALSE)", vnames), "[true; false; true; false]")
})

test_that("every equation of every template translates to Julia", {
  skip_on_cran()

  eqns <- c()
  for (tp in templates()) {
    sfm <- tryCatch(stockflow(tp), error = function(e) NULL)
    if (is.null(sfm)) next
    v <- sfm[["variables"]]
    eqns <- c(eqns, v[v[["type"]] %in% c("stock", "flow", "constant", "aux"), "eqn"])
  }
  eqns <- unique(eqns[nzchar(eqns)])
  vnames <- c(julia_ast_vnames(), unlist(lapply(templates(), function(tp) {
    s <- tryCatch(stockflow(tp), error = function(e) NULL)
    if (is.null(s)) character(0) else get_model_var(s)
  })))

  for (e in eqns) {
    expect_no_error(convert_eqn_ast_julia(e, vnames))
  }
})
