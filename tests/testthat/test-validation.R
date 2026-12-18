# All input-validation tests. Snapshot setup/argument flows live in test-snapshot-dir.R.
# Tests mock .interactive to bypass the session guard; validation fires before any Shiny call.

# ============================================================================ #
# Common: .check_common_params                                                 #
# ---------------------------------------------------------------------------- #
# Validates start, randomize, context, pre, and post parameters.               #
# ============================================================================ #

test_that(".check_common_params rejects start vector longer than 1", {
  df <- data.frame(texts = "a", stringsAsFactors = FALSE)
  expect_error(
    handcodeR:::.check_common_params(df, start = c(1, 2), randomize = FALSE, context = FALSE, pre = NULL, post = NULL),
    "start must be a single value"
  )
})

test_that(".check_common_params rejects invalid start string", {
  df <- data.frame(texts = "a", stringsAsFactors = FALSE)
  expect_error(
    handcodeR:::.check_common_params(df, start = "banana", randomize = FALSE, context = FALSE, pre = NULL, post = NULL),
    "start must be numeric, first_empty, or all_empty"
  )
})

test_that(".check_common_params accepts first_empty and all_empty", {
  df <- data.frame(texts = "a", stringsAsFactors = FALSE)
  expect_no_error(handcodeR:::.check_common_params(df, "first_empty", FALSE, FALSE, NULL, NULL))
  expect_no_error(handcodeR:::.check_common_params(df, "all_empty", FALSE, FALSE, NULL, NULL))
})

test_that(".check_common_params rejects non-logical randomize", {
  df <- data.frame(texts = "a", stringsAsFactors = FALSE)
  expect_error(
    handcodeR:::.check_common_params(df, 1, "yes", FALSE, NULL, NULL),
    "randomize must be a single logical value"
  )
})

test_that(".check_common_params rejects invalid context value", {
  df <- data.frame(texts = "a", stringsAsFactors = FALSE)
  expect_error(
    handcodeR:::.check_common_params(df, 1, FALSE, "maybe", NULL, NULL),
    "context must be TRUE, FALSE"
  )
})

test_that(".check_common_params accepts context FLEX", {
  df <- data.frame(texts = "a", stringsAsFactors = FALSE)
  expect_no_error(handcodeR:::.check_common_params(df, 1, FALSE, "FLEX", NULL, NULL))
})

test_that(".check_common_params rejects pre with wrong length", {
  df <- data.frame(texts = c("a", "b", "c"), stringsAsFactors = FALSE)
  expect_error(
    handcodeR:::.check_common_params(df, 1, FALSE, TRUE, pre = c("x", "y"), post = NULL),
    "pre must have the same length as data"
  )
})

test_that(".check_common_params rejects post with wrong length", {
  df <- data.frame(texts = c("a", "b", "c"), stringsAsFactors = FALSE)
  expect_error(
    handcodeR:::.check_common_params(df, 1, FALSE, TRUE, pre = NULL, post = c("x", "y")),
    "post must have the same length as data"
  )
})

# ============================================================================ #
# Common: .check_data_first_col                                                #
# ---------------------------------------------------------------------------- #
# Enforces the texts-column contract shared by all entry points.               #
# ============================================================================ #

test_that(".check_data_first_col accepts valid texts column", {
  df <- data.frame(texts = c("a", "b"), stringsAsFactors = FALSE)
  expect_no_error(handcodeR:::.check_data_first_col(df))
})

test_that(".check_data_first_col rejects wrong column name", {
  df <- data.frame(content = "a", stringsAsFactors = FALSE)
  expect_error(
    handcodeR:::.check_data_first_col(df),
    "first column must be texts"
  )
})

test_that(".check_data_first_col rejects non-character texts column", {
  df <- data.frame(texts = 1:3)
  expect_error(
    handcodeR:::.check_data_first_col(df),
    "first column must be texts"
  )
})

# ============================================================================ #
# Categorial: handcode() Validation                                            #
# ---------------------------------------------------------------------------- #
# All input guards for the categorial annotation entry point.                  #
# ============================================================================ #

test_that("non-interactive session throws error", {
  local_mocked_bindings(.interactive = function() FALSE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode(c("text"), cat = c("A", "B")),
    "can only be used in an interactive R session"
  )
})

test_that("non-character/non-dataframe data throws error", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode(data = 123, cat = c("A", "B")),
    "data must be a character vector or data frame"
  )
})

test_that("no classification variables throws error", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode(data = c("text1")),
    "at least one classification variable must be provided"
  )
})

test_that("unnamed classification variable throws error", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode(data = c("text1"), c("A", "B")),
    "all classification variables must be named"
  )
})

test_that("non-character classification variable throws error", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode(data = c("text1"), cat = 1:3),
    "all classification arguments must be character vectors"
  )
})

test_that("empty string in category values throws error", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode(data = c("text1"), cat = c("A", "")),
    "empty strings are not allowed as category values"
  )
})

test_that("duplicate category values throws error", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode(data = c("text1"), cat = c("A", "A")),
    "duplicate categories are not allowed"
  )
})

test_that("missing value overlapping category throws error", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode(data = c("text1"), cat = c("foo", "bar"), missing = c("foo")),
    "missing values cannot overlap with category values"
  )
})

test_that("missing overlapping across multiple category vectors throws error", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode(
      data = c("text1"), cat1 = c("A", "B"), cat2 = c("C", "D"), missing = c("C")
    ),
    "missing values cannot overlap with category values"
  )
})

test_that("handcode() runs the shared .check_common_params guard", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode(data = c("text1"), cat = c("A", "B"), start = c(1, 2)),
    "start must be a single value"
  )
})

test_that("non-logical keyboard_shortcuts throws error", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode(data = c("text1"), cat = c("A", "B"), keyboard_shortcuts = 1),
    "keyboard_shortcuts must be a single logical value"
  )
})

test_that("keyboard_shortcuts with more than 9 variables throws error", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  vars <- setNames(rep(list(c("a", "b")), 10), paste0("v", 1:10))
  expect_error(
    do.call(handcodeR:::handcode, c(list(data = "text1", keyboard_shortcuts = TRUE), vars)),
    "keyboard_shortcuts = TRUE supports at most 9 classification variables"
  )
})

test_that("context FLEX is accepted without error", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  local_mocked_bindings(runApp = function(...) invisible(NULL), .package = "shiny")
  expect_no_error(suppressMessages(
    handcodeR:::handcode(data = c("text1"), cat = c("A", "B"), context = "FLEX")
  ))
})

test_that("pre supplied with context FALSE switches context on", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  captured <- NULL
  local_mocked_bindings(
    .run_categorial_app = function(app_data) captured <<- app_data,
    .package = "handcodeR"
  )
  suppressMessages(handcodeR:::handcode(
    data = c("t1", "t2"), cat = c("A", "B"),
    context = FALSE, pre = c("x", "y")
  ))
  expect_true(isTRUE(captured$context))
  expect_equal(captured$data$before, c("x", "y"))
  expect_false("after" %in% names(captured$data))
})

# ============================================================================ #
# Quickcode: quickcode() Validation                                            #
# ---------------------------------------------------------------------------- #
# All input guards for the single-variable quickcode entry point.              #
# ============================================================================ #

test_that("non-interactive session throws error (quickcode)", {
  local_mocked_bindings(.interactive = function() FALSE, .package = "handcodeR")
  expect_error(
    handcodeR:::quickcode(c("text"), yn = c("Yes", "No")),
    "can only be used in an interactive R session"
  )
})

test_that("non-character/non-dataframe data throws error (quickcode)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::quickcode(data = 123, yn = c("Yes", "No")),
    "data must be a character vector or data frame"
  )
})

test_that("no classification variable throws error (quickcode)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::quickcode(data = c("text1")),
    "exactly one classification variable must be provided"
  )
})

test_that("more than one classification variable throws error (quickcode)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::quickcode(data = c("text1"), a = c("Yes", "No"), b = c("X", "Y")),
    "exactly one classification variable must be provided"
  )
})

test_that("only 1 level throws error (quickcode)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::quickcode(data = c("text1"), yn = c("Yes")),
    "2 to 9 values"
  )
})

test_that("more than 9 levels throws error (quickcode)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::quickcode(data = c("text1"), v = letters[1:10]),
    "2 to 9 values"
  )
})

test_that("9 levels are accepted (quickcode)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  local_mocked_bindings(runApp = function(...) invisible(NULL), .package = "shiny")
  expect_no_error(suppressMessages(
    handcodeR:::quickcode(data = c("text1"), v = letters[1:9])
  ))
})

test_that("unnamed classification variable throws error (quickcode)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::quickcode(data = c("text1"), c("Yes", "No")),
    "all classification variables must be named"
  )
})

test_that("empty string in levels throws error (quickcode)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::quickcode(data = c("text1"), yn = c("Yes", "")),
    "empty strings are not allowed as category values"
  )
})

test_that("duplicate levels throw error (quickcode)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::quickcode(data = c("text1"), yn = c("Yes", "Yes")),
    "duplicate categories are not allowed"
  )
})

test_that("missing overlapping a level throws error (quickcode)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::quickcode(data = c("text1"), yn = c("Yes", "No"), missing = "No"),
    "missing values cannot overlap with category values"
  )
})

test_that("missing with length > 1 throws error (quickcode)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::quickcode(data = c("text1"), yn = c("Yes", "No"), missing = c("NA", "Other")),
    "missing argument must be a single value"
  )
})

test_that("invalid advance_delay throws error (quickcode)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  for (bad in list(-1, "fast", c(1, 2), NA_real_)) {
    expect_error(
      handcodeR:::quickcode(data = c("text1"), yn = c("Yes", "No"), advance_delay = bad),
      "advance_delay must be a single non-negative number"
    )
  }
})

test_that("quickcode() runs the shared .check_common_params guard", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::quickcode(data = c("text1"), yn = c("Yes", "No"), start = c(1, 2)),
    "start must be a single value"
  )
})

test_that("resumed data frame with two variables throws error (quickcode)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  df <- data.frame(texts = c("t1", "t2"), stringsAsFactors = FALSE)
  df$a <- factor("", levels = c("", "_Not applicable_", "Yes", "No"))
  df$b <- factor("", levels = c("", "_Not applicable_", "X", "Y"))
  expect_error(
    handcodeR:::quickcode(data = df),
    "exactly one classification variable must be provided"
  )
})

test_that("context FLEX is accepted without error (quickcode)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  local_mocked_bindings(runApp = function(...) invisible(NULL), .package = "shiny")
  expect_no_error(suppressMessages(
    handcodeR:::quickcode(data = c("text1"), yn = c("Yes", "No"), context = "FLEX")
  ))
})

# ============================================================================ #
# Comparison: .check_comparison_*                                              #
# ---------------------------------------------------------------------------- #
# Validates comparison vector, column presence, and context lengths.           #
# ============================================================================ #

test_that(".check_comparison_args errors when comparison is NULL", {
  expect_error(
    handcodeR:::.check_comparison_args(NULL, c("t1", "t2")),
    "comparison must be provided"
  )
})

test_that(".check_comparison_args errors when comparison is not character", {
  expect_error(
    handcodeR:::.check_comparison_args(1:2, c("t1", "t2")),
    "comparison must be a character vector"
  )
})

test_that(".check_comparison_args errors when comparison length mismatches data", {
  expect_error(
    handcodeR:::.check_comparison_args(c("c1"), c("t1", "t2")),
    "comparison must have the same length as data"
  )
})

test_that(".check_comparison_args accepts valid comparison vector", {
  expect_no_error(
    handcodeR:::.check_comparison_args(c("c1", "c2"), c("t1", "t2"))
  )
})

test_that(".check_comparison_col errors when comparison column absent", {
  df <- data.frame(texts = c("a", "b"), cat1 = c("", ""), stringsAsFactors = FALSE)
  expect_error(
    handcodeR:::.check_comparison_col(df),
    "comparison column"
  )
})

test_that(".check_comparison_col accepts df with comparison column", {
  df <- data.frame(texts = "a", comparison = "c", stringsAsFactors = FALSE)
  expect_no_error(handcodeR:::.check_comparison_col(df))
})

test_that(".check_comparison_context errors when pre_comparison wrong length", {
  expect_error(
    handcodeR:::.check_comparison_context(pre_comparison = c("a"), post_comparison = NULL, n_rows = 3),
    "pre_comparison must have the same length as data"
  )
})

test_that(".check_comparison_context errors when post_comparison wrong length", {
  expect_error(
    handcodeR:::.check_comparison_context(pre_comparison = NULL, post_comparison = c("a"), n_rows = 3),
    "post_comparison must have the same length as data"
  )
})

test_that(".check_comparison_context accepts NULL pre/post (no context columns)", {
  expect_no_error(
    handcodeR:::.check_comparison_context(NULL, NULL, 3)
  )
})

test_that(".check_comparison_context accepts correctly sized pre/post", {
  expect_no_error(
    handcodeR:::.check_comparison_context(c("a", "b", "c"), c("x", "y", "z"), 3)
  )
})

# ============================================================================ #
# Resume: .relevel_data_factors                                                #
# ---------------------------------------------------------------------------- #
# Warns when an existing factor column lacks the new missing sentinel so that  #
# previously coded missing values silently keeping their old label is visible. #
# ============================================================================ #

test_that(".relevel_data_factors warns when new missing sentinel absent from existing levels", {
  df <- data.frame(
    texts = "a",
    cat1 = factor("", levels = c("", "_Not applicable_", "X")),
    stringsAsFactors = FALSE
  )
  expect_warning(
    handcodeR:::.relevel_data_factors(df, list(cat1 = c("X", "Y")), missing = "Other"),
    "do not contain new missing sentinel"
  )
})

test_that(".relevel_data_factors stays silent when new missing sentinel already present", {
  df <- data.frame(
    texts = "a",
    cat1 = factor("", levels = c("", "_Not applicable_", "X")),
    stringsAsFactors = FALSE
  )
  expect_no_warning(
    handcodeR:::.relevel_data_factors(df, list(cat1 = c("X", "Y")), missing = "Not applicable")
  )
})

test_that(".relevel_data_factors stays silent for new variable not yet in data", {
  df <- data.frame(texts = "a", stringsAsFactors = FALSE)
  expect_no_warning(
    handcodeR:::.relevel_data_factors(df, list(cat1 = c("X", "Y")), missing = "Other")
  )
})
