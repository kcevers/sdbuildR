# The Insight Maker importer is separate from the rest of sdbuildR, so that it can be
# changed, or moved to a package of its own, without touching the core. See insightmaker.R

namespace <- asNamespace("sdbuildR")
everything <- ls(namespace, all.names = TRUE)
importer <- c(
  grep("^\\.?im_", everything, value = TRUE),
  "import_insightmaker", "url_to_insightmaker", "insightmaker_to_json"
)
core <- setdiff(everything, importer)

# What others can use. step() is not exported, as it would mask stats::step(), but it
# can be used in equations
exported <- c(getNamespaceExports(namespace), "step")

# The names in the code of a function, or of the functions and rules in a table
names_in <- function(x) {
  if (inherits(x, "formula")) x <- x[[3L]] # only the R version in a rule
  if (is.function(x)) x <- as.call(c(quote(`{`), formals(x), body(x)))
  if (is.list(x)) unlist(lapply(x, names_in)) else if (is.language(x)) all.names(x)
}
used_by <- function(names) unique(unlist(lapply(names, function(name) names_in(get(name, namespace)))))

test_that("the importer only uses exported functions of the rest of the package", {
  used <- intersect(used_by(importer), core)
  expect_true(all(c("stockflow", "meta", "sim_settings", "clean_name") %in% used))
  expect_equal(setdiff(used, exported), character(0))
})

test_that("the rest of the package does not use the importer", {
  used <- used_by(core)
  expect_true("igraph" %in% used)
  expect_equal(intersect(used, c(importer, "xml2")), character(0))
})

test_that("translated equations only use functions of R and exported functions of sdbuildR", {
  exists_in_r <- vapply(.im_r_functions, exists, NA, envir = globalenv(), mode = "function")
  expect_equal(setdiff(.im_r_functions[!exists_in_r], exported), character(0))
})
