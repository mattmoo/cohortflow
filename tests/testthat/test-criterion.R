test_that("cf_criterion() accepts a formula", {
  crit <- cf_criterion(~ age >= 18, label = "Adults only", type = "include")
  expect_s3_class(crit, "cf_criterion")
  expect_equal(crit$label, "Adults only")
  expect_equal(crit$type,  "include")
  expect_true(inherits(crit$predicate, "formula"))
})

test_that("cf_criterion() accepts a function", {
  fn   <- function(d) !is.na(d$consent_date)
  crit <- cf_criterion(fn, label = "Consent recorded", type = "include")
  expect_s3_class(crit, "cf_criterion")
  expect_true(is.function(crit$predicate))
})

test_that("cf_criterion() rejects non-formula/function predicates", {
  expect_error(cf_criterion("age >= 18", label = "x"), class = "rlang_error")
  expect_error(cf_criterion(TRUE,        label = "x"), class = "rlang_error")
})

test_that("cf_criterion() rejects two-sided formulas", {
  expect_error(cf_criterion(y ~ x, label = "bad"), class = "rlang_error")
})

test_that("cf_criterion() requires a non-empty label", {
  expect_error(cf_criterion(~ age >= 18, label = ""),  class = "rlang_error")
  expect_error(cf_criterion(~ age >= 18, label = NA_character_), class = "rlang_error")
})

test_that("cf_criterion() rejects `by` for row-wise types", {
  expect_error(
    cf_criterion(~ x > 0, label = "pos", type = "include", by = "grp"),
    class = "rlang_error"
  )
  expect_error(
    cf_criterion(~ x > 0, label = "pos", type = "exclude", by = "grp"),
    class = "rlang_error"
  )
})

test_that("cf_criterion() defaults type to 'include'", {
  crit <- cf_criterion(~ age >= 18, label = "Adults")
  expect_equal(crit$type, "include")
})

test_that("print.cf_criterion() runs without error", {
  crit <- cf_criterion(~ age >= 18, label = "Adults", type = "include")
  expect_output(print(crit))
})

# ---------------------------------------------------------------------------
# randomise step type

test_that("cf_criterion() accepts type = 'randomise' with NULL predicate", {
  crit <- cf_criterion(predicate = NULL, label = "Randomised", type = "randomise",
                       by = "cluster_id", arms = "arm")
  expect_s3_class(crit, "cf_criterion")
  expect_null(crit$predicate)
  expect_equal(crit$type, "randomise")
  expect_equal(crit$by,   "cluster_id")
  expect_equal(crit$arms, "arm")
})

test_that("cf_criterion() requires `by` for type = 'randomise'", {
  expect_error(
    cf_criterion(predicate = NULL, label = "Randomised", type = "randomise", arms = "arm"),
    class = "rlang_error"
  )
})

test_that("cf_criterion() requires `arms` for type = 'randomise'", {
  expect_error(
    cf_criterion(predicate = NULL, label = "Randomised", type = "randomise", by = "cluster_id"),
    class = "rlang_error"
  )
})

test_that("cf_criterion() requires a NULL predicate for type = 'randomise'", {
  expect_error(
    cf_criterion(~ TRUE, label = "Randomised", type = "randomise",
                 by = "cluster_id", arms = "arm"),
    class = "rlang_error"
  )
})

test_that("cf_criterion() requires a non-NULL predicate for other types", {
  expect_error(
    cf_criterion(predicate = NULL, label = "x", type = "include"),
    class = "rlang_error"
  )
})

test_that("cf_criterion() rejects `arms` for non-randomise types", {
  expect_error(
    cf_criterion(~ age >= 18, label = "Adults", type = "include", arms = "arm"),
    class = "rlang_error"
  )
})

test_that("print.cf_criterion() displays randomise steps without error", {
  crit <- cf_criterion(predicate = NULL, label = "Randomised", type = "randomise",
                       by = "cluster_id", arms = "arm")
  expect_output(print(crit), "Randomised")
  expect_output(print(crit), "\\[by: cluster_id\\]")
  expect_output(print(crit), "\\[arms: arm\\]")
})

# ---------------------------------------------------------------------------
# eval_criterion

test_that("eval_criterion() works with a formula predicate", {
  crit <- cf_criterion(~ age >= 18, label = "Adults", type = "include")
  d    <- data.frame(age = c(10, 20, 30, NA))
  res  <- cohortflow:::eval_criterion(crit, d)
  expect_equal(res, c(FALSE, TRUE, TRUE, NA))
})

test_that("eval_criterion() works with a function predicate", {
  fn   <- function(d) !is.na(d$consent_date)
  crit <- cf_criterion(fn, label = "Consent", type = "include")
  d    <- data.frame(consent_date = as.Date(c("2023-01-01", NA, "2023-06-01")))
  res  <- cohortflow:::eval_criterion(crit, d)
  expect_equal(res, c(TRUE, FALSE, TRUE))
})

test_that("eval_criterion() errors if predicate returns wrong length", {
  fn   <- function(d) TRUE   # scalar, not length-n
  crit <- cf_criterion(fn, label = "Bad fn", type = "include")
  d    <- data.frame(x = 1:5)
  expect_error(cohortflow:::eval_criterion(crit, d), class = "rlang_error")
})

test_that("eval_criterion() errors if predicate returns non-logical", {
  fn   <- function(d) as.integer(d$x > 0)
  crit <- cf_criterion(fn, label = "Int fn", type = "include")
  d    <- data.frame(x = 1:3)
  expect_error(cohortflow:::eval_criterion(crit, d), class = "rlang_error")
})

# ---------------------------------------------------------------------------
# cf_criterion category parameter

test_that("cf_criterion() accepts a category", {
  crit <- cf_criterion(~ age >= 18, label = "Adults", category = "Age")
  expect_equal(crit$category, "Age")
})

test_that("cf_criterion() rejects empty category string", {
  expect_error(
    cf_criterion(~ age >= 18, label = "Adults", category = ""),
    class = "rlang_error"
  )
})

test_that("cf_criterion() rejects NA category", {
  expect_error(
    cf_criterion(~ age >= 18, label = "Adults", category = NA_character_),
    class = "rlang_error"
  )
})

# ---------------------------------------------------------------------------
# format methods

test_that("format.cf_criterion() returns a string", {
  crit <- cf_criterion(~ age >= 18, label = "Adults", type = "include")
  s    <- format(crit)
  expect_type(s, "character")
  expect_true(nzchar(s))
  expect_true(grepl("Adults", s))
})

test_that("format.cf_criterion() works for function predicate", {
  fn   <- function(d) !is.na(d$age)
  crit <- cf_criterion(fn, label = "Age present", type = "exclude")
  s    <- format(crit)
  expect_type(s, "character")
  expect_true(grepl("Age present", s))
  expect_true(grepl("is.na", s, fixed = TRUE))
  expect_false(grepl("$predicate", s, fixed = TRUE))
  expect_output(print(crit), "is.na", fixed = TRUE)
})

test_that("format.cf_criterion() truncates long function bodies", {
  fn   <- function(d) {
    !is.na(d$a_really_long_column_name) & !is.na(d$another_really_long_column_name)
  }
  crit <- cf_criterion(fn, label = "Long", type = "include")
  pred <- cohortflow:::predicate_label(crit$predicate)
  expect_lte(nchar(pred), 60L)
  expect_true(endsWith(pred, "..."))
})

test_that("format.cf_criterion() works for select_within", {
  crit <- cf_criterion(
    ~ consent_date == min(consent_date, na.rm = TRUE),
    label = "First consent",
    type  = "select_within",
    by    = "participant_id"
  )
  s <- format(crit)
  # ">" is the type symbol format() uses for select_within steps.
  expect_true(grepl(">", s))
})

# ---------------------------------------------------------------------------
# eval_group_criterion

test_that("eval_group_criterion() works with formula predicate", {
  crit <- cf_criterion(
    ~ n() >= 2,
    label = "Min group size",
    type  = "group_include",
    by    = "grp"
  )
  d <- data.frame(
    grp = c("a", "a", "b"),
    x   = 1:3
  )
  res <- cohortflow:::eval_group_criterion(crit, d)
  expect_equal(unname(res), c(TRUE, TRUE, FALSE))
})

test_that("eval_group_criterion() works with function predicate", {
  # Function must return a data frame with the by column and .pass
  fn <- function(g) {
    dplyr::summarise(g, .pass = dplyr::n() >= 2, .groups = "drop")
  }
  crit <- cf_criterion(
    fn,
    label = "Min group size (fn)",
    type  = "group_include",
    by    = "grp"
  )
  d <- data.frame(grp = c("a", "a", "b"), x = 1:3)
  res <- cohortflow:::eval_group_criterion(crit, d)
  expect_equal(unname(res), c(TRUE, TRUE, FALSE))
})

test_that("eval_group_criterion() errors when by_col missing from data", {
  crit <- cf_criterion(~ n() >= 2, label = "Size", type = "group_include", by = "grp")
  d    <- data.frame(x = 1:3)
  expect_error(cohortflow:::eval_group_criterion(crit, d), class = "rlang_error")
})

test_that("eval_group_criterion() errors when fn does not return .pass column", {
  fn <- function(g) dplyr::summarise(g, result = dplyr::n() >= 2, .groups = "drop")
  crit <- cf_criterion(fn, label = "Bad fn", type = "group_include", by = "grp")
  d    <- data.frame(grp = c("a", "a"), x = 1:2)
  expect_error(cohortflow:::eval_group_criterion(crit, d), class = "rlang_error")
})

test_that("eval_group_criterion() errors when .pass is not logical", {
  d <- data.frame(grp = c("a", "a", "b"), x = 1:3)
  crit <- cf_criterion(~ n(), label = "Numeric pass", type = "group_include", by = "grp")
  expect_error(cohortflow:::eval_group_criterion(crit, d), "logical", class = "rlang_error")

  fn <- function(g) dplyr::summarise(g, .pass = dplyr::n(), .groups = "drop")
  crit_fn <- cf_criterion(fn, label = "Numeric pass fn", type = "group_include", by = "grp")
  expect_error(cohortflow:::eval_group_criterion(crit_fn, d), "logical", class = "rlang_error")
})

test_that("eval_group_criterion() errors when summary lacks the by column", {
  fn <- function(g) data.frame(.pass = c(TRUE, FALSE))
  crit <- cf_criterion(fn, label = "No by col", type = "group_include", by = "grp")
  d <- data.frame(grp = c("a", "a", "b"), x = 1:3)
  expect_error(cohortflow:::eval_group_criterion(crit, d), "grouping column", class = "rlang_error")
})

test_that("eval_group_criterion() errors when summary has duplicate group rows", {
  fn <- function(g) data.frame(grp = c("a", "a", "b"), .pass = c(TRUE, FALSE, TRUE))
  crit <- cf_criterion(fn, label = "Dup groups", type = "group_include", by = "grp")
  d <- data.frame(grp = c("a", "a", "b"), x = 1:3)
  expect_error(cohortflow:::eval_group_criterion(crit, d), "one row per group", class = "rlang_error")
})

# ---------------------------------------------------------------------------
# eval_select_criterion

test_that("eval_select_criterion() works with formula predicate", {
  crit <- cf_criterion(
    ~ x == min(x),
    label = "Min per group",
    type  = "select_within",
    by    = "grp"
  )
  d   <- data.frame(grp = c("a", "a", "b", "b"), x = c(3, 1, 4, 2))
  res <- cohortflow:::eval_select_criterion(crit, d)
  expect_equal(res, c(FALSE, TRUE, FALSE, TRUE))
})

test_that("eval_select_criterion() works with function predicate", {
  fn <- function(g) g$x == min(g$x)
  crit <- cf_criterion(fn, label = "Min fn", type = "select_within", by = "grp")
  d    <- data.frame(grp = c("a", "a", "b", "b"), x = c(3, 1, 4, 2))
  res  <- cohortflow:::eval_select_criterion(crit, d)
  expect_equal(res, c(FALSE, TRUE, FALSE, TRUE))
})

test_that("eval_select_criterion() errors when by_col missing from data", {
  crit <- cf_criterion(~ x == min(x), label = "Min", type = "select_within", by = "grp")
  d    <- data.frame(x = 1:3)
  expect_error(cohortflow:::eval_select_criterion(crit, d), class = "rlang_error")
})

test_that("eval_select_criterion() errors when predicate returns wrong type", {
  fn <- function(g) as.integer(g$x == min(g$x))  # integer, not logical
  crit <- cf_criterion(fn, label = "Bad", type = "select_within", by = "grp")
  d    <- data.frame(grp = c("a", "a"), x = 1:2)
  expect_error(cohortflow:::eval_select_criterion(crit, d), class = "rlang_error")
})

# ---------------------------------------------------------------------------
# Rendered error messages (no raw cli markup)

test_that("cf_criterion() validation errors render plain text", {
  expect_error(cf_criterion(~ x > 0, label = ""), "`label` must be a single non-empty string", fixed = TRUE)
  expect_error(cf_criterion("x", label = "a"), "`predicate` must be a formula or a function", fixed = TRUE)
  expect_error(cf_criterion("x", label = "a"), "Supplied: <character>", fixed = TRUE)
  expect_error(cf_criterion(NULL, label = "a"), "`predicate` must be a formula or a function", fixed = TRUE)
  expect_error(
    cf_criterion(~ TRUE, label = "R", type = "randomise", by = "c", arms = "arm"),
    "`predicate` must be `NULL` for type \"randomise\"", fixed = TRUE
  )
  expect_error(cf_criterion(y ~ x, label = "a"), "Formulas must be one-sided (e.g. `~ age >= 18`)", fixed = TRUE)
  expect_error(
    cf_criterion(~ n() > 1, label = "a", type = "group_include"),
    "`by` must be one or more non-empty strings for type \"group_include\"", fixed = TRUE
  )
  expect_error(
    cf_criterion(NULL, label = "R", type = "randomise", by = "c"),
    "`arms` must be a single non-empty string for type \"randomise\"", fixed = TRUE
  )
  expect_error(cf_criterion(~ x > 0, label = "a", arms = "arm"), "`arms` is only used for type \"randomise\"",
               fixed = TRUE)
  expect_error(cf_criterion(~ x > 0, label = "a", category = ""),
               "`category` must be a single non-empty string or NULL", fixed = TRUE)
})

test_that("evaluation errors interpolate the real values", {
  d <- data.frame(grp = c("a", "a", "b"), x = 1:3)
  expect_snapshot(error = TRUE, {
    cohortflow:::eval_criterion(cf_criterion(function(d) d$x * 2, label = "Doubled x"), d)
  })
  expect_snapshot(error = TRUE, {
    cohortflow:::eval_criterion(cf_criterion(function(d) TRUE, label = "Scalar"), d)
  })
  expect_snapshot(error = TRUE, {
    cohortflow:::eval_group_criterion(
      cf_criterion(~ n() >= 2, label = "Big site", type = "group_include", by = "site"), d
    )
  })
  expect_snapshot(error = TRUE, {
    cohortflow:::eval_select_criterion(
      cf_criterion(~ x == min(x), label = "Lowest", type = "select_within", by = c("grp", "site")), d
    )
  })
})

test_that("no error message carries unrendered cli markup", {
  # Each call below must error. Its message must not contain cli markup that
  # was left uninterpolated, such as "{.arg x}" or "{nrow(data)}". That
  # happens when a cli-style template reaches rlang::abort() unformatted.
  d <- data.frame(grp = c("a", "a", "b"), x = 1:3)
  calls <- list(
    quote(cf_criterion("x", label = "a")),
    quote(cf_criterion(NULL, label = "a")),
    quote(cf_criterion(~ TRUE, label = "R", type = "randomise", by = "c", arms = "arm")),
    quote(cf_criterion(~ x > 0, label = "")),
    quote(cf_criterion(y ~ x, label = "a")),
    quote(cf_criterion(~ n() > 1, label = "a", type = "group_include")),
    quote(cf_criterion(~ x > 0, label = "a", by = "grp")),
    quote(cf_criterion(NULL, label = "R", type = "randomise", by = "c")),
    quote(cf_criterion(~ x > 0, label = "a", arms = "arm")),
    quote(cf_criterion(~ x > 0, label = "a", category = "")),
    quote(cohortflow:::eval_criterion(cf_criterion(function(d) d$x * 2, label = "n"), d)),
    quote(cohortflow:::eval_criterion(cf_criterion(function(d) TRUE, label = "n"), d)),
    quote(cohortflow:::eval_group_criterion(
      cf_criterion(~ n() >= 2, label = "g", type = "group_include", by = "site"), d
    )),
    quote(cohortflow:::eval_group_criterion(
      cf_criterion(function(g) dplyr::summarise(g, k = 1), label = "g", type = "group_include", by = "grp"), d
    )),
    quote(cohortflow:::eval_select_criterion(
      cf_criterion(~ x == min(x), label = "s", type = "select_within", by = "site"), d
    )),
    quote(cohortflow:::eval_select_criterion(
      cf_criterion(function(g) 1L, label = "s", type = "select_within", by = "grp"), d
    ))
  )
  for (cl in calls) {
    msg <- tryCatch({
      eval(cl)
      NA_character_
    }, error = function(e) conditionMessage(e))
    expect_false(is.na(msg), info = deparse(cl))
    expect_false(grepl("{.", msg, fixed = TRUE), info = msg)
    expect_false(grepl("{nrow", msg, fixed = TRUE), info = msg)
    expect_false(grepl("{length", msg, fixed = TRUE), info = msg)
  }
})

test_that("format() and print() show a primitive predicate, not NULL", {
  crit <- cf_criterion(is.na, label = "Missing", type = "exclude")
  expect_false(grepl("NULL", format(crit), fixed = TRUE))
  expect_match(format(crit), ".Primitive(\"is.na\")", fixed = TRUE)
  out <- capture.output(print(crit))
  expect_false(any(grepl("NULL", out, fixed = TRUE)))
})

# ---------------------------------------------------------------------------
# Vector-valued group predicates (smoke-test 5g)

test_that("a row-wise predicate in a group step gets a package-level message", {
  d <- data.frame(grp = c("a", "a", "b"), age = c(10, 20, 30))
  inc <- cf_criterion(~ age > 18, label = "Adults", type = "group_include", by = "grp")
  exc <- cf_criterion(~ age > 18, label = "Adults out", type = "group_exclude", by = "grp")
  expect_error(cohortflow:::eval_group_criterion(inc, d),
               "Group criterion \"Adults\" must return one value per group", fixed = TRUE)
  expect_error(cohortflow:::eval_group_criterion(exc, d),
               "Group criterion \"Adults out\" must return one value per group", fixed = TRUE)
  err <- tryCatch(cohortflow:::eval_group_criterion(inc, d), error = identity)
  expect_match(conditionMessage(err), "n(), mean(), any(), all()", fixed = TRUE)
  # The original dplyr error is kept as the parent, not discarded.
  expect_false(is.null(err$parent))
})

test_that("other errors in a group predicate still surface in the chain", {
  d <- data.frame(grp = c("a", "a", "b"), age = c(10, 20, 30))
  crit <- cf_criterion(~ stop("boom"), label = "Boom", type = "group_include", by = "grp")
  err <- tryCatch(cohortflow:::eval_group_criterion(crit, d), error = identity)
  expect_match(conditionMessage(err), "Group criterion \"Boom\"", fixed = TRUE)
  expect_no_match(conditionMessage(err), "one value per group", fixed = TRUE)
  chain <- paste(format(err), collapse = "\n")
  expect_match(chain, "boom", fixed = TRUE)
})
