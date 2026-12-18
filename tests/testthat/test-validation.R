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

test_that(".check_common_params measures a character vector by its length", {
  # Covers the non-data-frame branch of the n_rows computation.
  expect_error(
    handcodeR:::.check_common_params(c("a", "b", "c"), 1, FALSE, TRUE, pre = c("x", "y"), post = NULL),
    "pre must have the same length as data"
  )
  expect_no_error(
    handcodeR:::.check_common_params(c("a", "b"), 1, FALSE, TRUE, pre = c("x", "y"), post = NULL)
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

test_that(".check_quickcode_levels rejects fewer than 2 or more than 9 levels", {
  expect_error(handcodeR:::.check_quickcode_levels(list(v = "a")), "2 to 9 values")
  expect_error(handcodeR:::.check_quickcode_levels(list(v = letters[1:10])), "2 to 9 values")
  expect_no_error(handcodeR:::.check_quickcode_levels(list(v = c("a", "b"))))
  expect_no_error(handcodeR:::.check_quickcode_levels(list(v = letters[1:9])))
})

test_that("resumed data frame with a single level throws error (quickcode)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  df <- data.frame(texts = c("t1", "t2"), stringsAsFactors = FALSE)
  df$v <- factor("", levels = c("", "_Not applicable_", "Only"))
  expect_error(
    handcodeR:::quickcode(data = df),
    "2 to 9 values"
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
# Compare: .check_compare_session, .check_compare_context_args,               #
#          .check_compare_reserved_names                                       #
# ---------------------------------------------------------------------------- #
# Shared input guards for handcode_compare() and quickcode_compare().          #
# ============================================================================ #

test_that(".check_compare_session errors in a non-interactive session and names the function", {
  expect_error(
    handcodeR:::.check_compare_session(FALSE, NULL, "a", "b"),
    "handcode_compare() can only be used", fixed = TRUE
  )
  expect_error(
    handcodeR:::.check_compare_session(FALSE, NULL, "a", "b", fn = "quickcode_compare"),
    "quickcode_compare() can only be used", fixed = TRUE
  )
})

test_that(".check_compare_session errors when data and text1/text2 are both given", {
  expect_error(
    handcodeR:::.check_compare_session(TRUE, make_compare_df(), "a", NULL),
    "not both"
  )
  expect_error(
    handcodeR:::.check_compare_session(TRUE, make_compare_df(), NULL, "b"),
    "not both"
  )
})

test_that(".check_compare_session errors when only one of text1/text2 is given", {
  expect_error(handcodeR:::.check_compare_session(TRUE, NULL, "a", NULL), "must both be provided")
  expect_error(handcodeR:::.check_compare_session(TRUE, NULL, NULL, "b"), "must both be provided")
  expect_error(handcodeR:::.check_compare_session(TRUE, NULL, NULL, NULL), "must both be provided")
})

test_that(".check_compare_session errors when text1/text2 are not character", {
  expect_error(handcodeR:::.check_compare_session(TRUE, NULL, 1:2, c("a", "b")), "must be character vectors")
  expect_error(handcodeR:::.check_compare_session(TRUE, NULL, c("a", "b"), 1:2), "must be character vectors")
})

test_that(".check_compare_session errors when text1/text2 differ in length", {
  expect_error(
    handcodeR:::.check_compare_session(TRUE, NULL, c("a", "b"), "x"),
    "must have the same length"
  )
})

test_that(".check_compare_session errors when data is not a data frame and names the function", {
  expect_error(
    handcodeR:::.check_compare_session(TRUE, c("a", "b"), NULL, NULL),
    "previous handcode_compare() session", fixed = TRUE
  )
  expect_error(
    handcodeR:::.check_compare_session(TRUE, c("a", "b"), NULL, NULL, fn = "quickcode_compare"),
    "previous quickcode_compare() session", fixed = TRUE
  )
})

test_that(".check_compare_session errors when data lacks text1/text2 columns", {
  df <- make_text_df(2, with_comparison = TRUE)  # old-style texts/comparison names
  expect_error(
    handcodeR:::.check_compare_session(TRUE, df, NULL, NULL),
    "must contain text1 and text2 columns"
  )
})

test_that(".check_compare_session errors when text1/text2 columns are not character", {
  df <- data.frame(text1 = 1:2, text2 = c("x", "y"), stringsAsFactors = FALSE)
  expect_error(
    handcodeR:::.check_compare_session(TRUE, df, NULL, NULL),
    "must contain character data"
  )
})

test_that(".check_compare_session accepts valid start and resume inputs", {
  expect_no_error(handcodeR:::.check_compare_session(TRUE, NULL, c("a", "b"), c("x", "y")))
  expect_no_error(handcodeR:::.check_compare_session(TRUE, make_compare_df(), NULL, NULL))
})

test_that(".check_compare_context_args names the offending argument", {
  for (nm in c("pre1", "post1", "pre2", "post2")) {
    args <- list(pre1 = NULL, post1 = NULL, pre2 = NULL, post2 = NULL, n_rows = 3)
    args[nm] <- list(c("a", "b"))
    expect_error(
      do.call(handcodeR:::.check_compare_context_args, args),
      paste0(nm, " must have the same length as text1")
    )
  }
})

test_that(".check_compare_context_args accepts NULL and correctly sized vectors", {
  expect_no_error(handcodeR:::.check_compare_context_args(NULL, NULL, NULL, NULL, 3))
  v <- c("a", "b", "c")
  expect_no_error(handcodeR:::.check_compare_context_args(v, v, v, v, 3))
})

test_that(".check_compare_reserved_names rejects user-facing and internal column names", {
  for (nm in c("text1", "text2", "pre1", "post2", "texts", "comparison", "pre", "notes", "id")) {
    arg_list <- setNames(list(c("A", "B")), nm)
    expect_error(
      handcodeR:::.check_compare_reserved_names(arg_list),
      "reserved names cannot be used"
    )
  }
})

test_that(".check_compare_reserved_names accepts ordinary variable names", {
  expect_no_error(handcodeR:::.check_compare_reserved_names(list(cat1 = c("A", "B"))))
  expect_no_error(handcodeR:::.check_compare_reserved_names(list()))
})

# ============================================================================ #
# Guards: handcode() / quickcode() reject compare sessions                     #
# ---------------------------------------------------------------------------- #
# A compare data frame must be resumed with the matching *_compare() function. #
# ============================================================================ #

test_that("handcode() rejects a handcode_compare() data frame", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode(data = make_compare_df()),
    "looks like a handcode_compare() session", fixed = TRUE
  )
})

test_that("handcode() rejects an old-style data frame with a comparison column", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode(data = make_text_df(2, with_comparison = TRUE)),
    "looks like a handcode_compare() session", fixed = TRUE
  )
})

test_that("quickcode() rejects a quickcode_compare() data frame", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::quickcode(data = make_compare_df(vars = list(lr = c("L", "R")))),
    "looks like a quickcode_compare() session", fixed = TRUE
  )
})

test_that("handcode() no longer has comparison arguments", {
  expect_false(any(c("comparison", "pre_comparison", "post_comparison") %in%
                     names(formals(handcodeR::handcode))))
})

test_that("quickcode() no longer has comparison arguments", {
  expect_false(any(c("comparison", "pre_comparison", "post_comparison") %in%
                     names(formals(handcodeR::quickcode))))
})

# ============================================================================ #
# Compare: handcode_compare() Validation                                       #
# ---------------------------------------------------------------------------- #
# Entry-point guards, delegation to shared checks, and argument wiring.        #
# ============================================================================ #

test_that("non-interactive session throws error (handcode_compare)", {
  local_mocked_bindings(.interactive = function() FALSE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode_compare(text1 = "a", text2 = "b", cat = c("A", "B")),
    "handcode_compare() can only be used", fixed = TRUE
  )
})

test_that("data together with text1 throws error (handcode_compare)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode_compare(data = make_compare_df(), text1 = c("a", "b", "c")),
    "not both"
  )
})

test_that("only text1 throws error (handcode_compare)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode_compare(text1 = c("a", "b"), cat = c("A", "B")),
    "must both be provided"
  )
})

test_that("text1/text2 of different length throws error (handcode_compare)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode_compare(text1 = c("a", "b"), text2 = "x", cat = c("A", "B")),
    "must have the same length"
  )
})

test_that("character vector as data throws error (handcode_compare)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode_compare(data = c("a", "b"), cat = c("A", "B")),
    "data must be a data frame"
  )
})

test_that("reserved classification name throws error (handcode_compare)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode_compare(text1 = c("a", "b"), text2 = c("x", "y"), pre = c("A", "B")),
    "reserved names cannot be used"
  )
})

test_that("pre1 of wrong length throws error naming pre1 (handcode_compare)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode_compare(text1 = c("a", "b"), text2 = c("x", "y"),
                                 cat = c("A", "B"), pre1 = "p"),
    "pre1 must have the same length as text1"
  )
})

test_that("post2 of wrong length throws error naming post2 (handcode_compare)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode_compare(text1 = c("a", "b"), text2 = c("x", "y"),
                                 cat = c("A", "B"), post2 = "q"),
    "post2 must have the same length as text1"
  )
})

test_that("handcode_compare() runs the categorial argument checks", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode_compare(text1 = "a", text2 = "b"),
    "at least one classification variable must be provided"
  )
  expect_error(
    handcodeR:::handcode_compare(text1 = "a", text2 = "b", cat = c("A", "A")),
    "duplicate categories are not allowed"
  )
})

test_that("handcode_compare() runs the shared .check_common_params guard", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::handcode_compare(text1 = "a", text2 = "b", cat = c("A", "B"), start = c(1, 2)),
    "start must be a single value"
  )
})

test_that("keyboard_shortcuts with more than 9 variables throws error (handcode_compare)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  vars <- setNames(rep(list(c("a", "b")), 10), paste0("v", 1:10))
  expect_error(
    do.call(handcodeR:::handcode_compare,
            c(list(text1 = "a", text2 = "b", keyboard_shortcuts = TRUE), vars)),
    "keyboard_shortcuts = TRUE supports at most 9 classification variables"
  )
})

test_that("handcode_compare maps new names to internal app_data when starting", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  captured <- NULL
  local_mocked_bindings(.run_comparison_app = function(app_data) captured <<- app_data,
                        .package = "handcodeR")
  suppressMessages(handcodeR:::handcode_compare(
    text1 = c("a", "b"), text2 = c("x", "y"), cat = c("A", "B"), pre2 = c("p", "q")
  ))
  expect_equal(captured$data$texts, c("a", "b"))
  expect_equal(captured$data$comparison, c("x", "y"))
  expect_equal(captured$data$before_comparison, c("p", "q"))
  expect_false("after_comparison" %in% names(captured$data))
  expect_true(isTRUE(captured$context))   # pre2 switched context on
  expect_equal(names(captured$classifications), "cat")
})

test_that("handcode_compare restores context columns when resuming", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  captured <- NULL
  local_mocked_bindings(.run_comparison_app = function(app_data) captured <<- app_data,
                        .package = "handcodeR")
  df <- make_compare_df(context = TRUE)
  suppressMessages(handcodeR:::handcode_compare(data = df, context = TRUE))
  expect_equal(captured$data$texts, df$text1)
  expect_equal(captured$data$comparison, df$text2)
  expect_equal(captured$data$before, df$pre1)
  expect_equal(captured$data$after, df$post1)
  expect_equal(captured$data$before_comparison, df$pre2)
  expect_equal(captured$data$after_comparison, df$post2)
  expect_equal(names(captured$classifications), "cat1")
})

test_that("handcode_compare resume with context = FALSE ignores context columns for first_empty", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  captured <- NULL
  local_mocked_bindings(.run_comparison_app = function(app_data) captured <<- app_data,
                        .package = "handcodeR")
  df <- make_compare_df(context = TRUE)
  df$cat1[1] <- "A"
  suppressMessages(handcodeR:::handcode_compare(data = df))
  # pre1/post1/pre2/post2 must not count as classification columns
  expect_equal(captured$start_val, 2L)
  expect_equal(names(captured$classifications), "cat1")
})

test_that("handcode_compare re-activates notes from a resumed notes column", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  captured <- NULL
  local_mocked_bindings(.run_comparison_app = function(app_data) captured <<- app_data,
                        .package = "handcodeR")
  df <- make_compare_df()
  df$notes <- c("n1", "", "")
  suppressMessages(handcodeR:::handcode_compare(data = df))
  expect_true(captured$notes)
})

# ============================================================================ #
# Compare: quickcode_compare() Validation                                      #
# ---------------------------------------------------------------------------- #
# Entry-point guards plus the quickcode-specific variable/level rules.         #
# ============================================================================ #

test_that("non-interactive session throws error (quickcode_compare)", {
  local_mocked_bindings(.interactive = function() FALSE, .package = "handcodeR")
  expect_error(
    handcodeR:::quickcode_compare(text1 = "a", text2 = "b", lr = c("L", "R")),
    "quickcode_compare() can only be used", fixed = TRUE
  )
})

test_that("character vector as data throws error naming quickcode_compare", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::quickcode_compare(data = c("a", "b"), lr = c("L", "R")),
    "previous quickcode_compare() session", fixed = TRUE
  )
})

test_that("zero or two variables throw error (quickcode_compare)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::quickcode_compare(text1 = "a", text2 = "b"),
    "exactly one classification variable must be provided"
  )
  expect_error(
    handcodeR:::quickcode_compare(text1 = "a", text2 = "b", a = c("Y", "N"), b = c("X", "Z")),
    "exactly one classification variable must be provided"
  )
})

test_that("1 or 10 levels throw error (quickcode_compare)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::quickcode_compare(text1 = "a", text2 = "b", v = "only"),
    "2 to 9 values"
  )
  expect_error(
    handcodeR:::quickcode_compare(text1 = "a", text2 = "b", v = letters[1:10]),
    "2 to 9 values"
  )
})

test_that("missing with length > 1 throws error (quickcode_compare)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::quickcode_compare(text1 = "a", text2 = "b", lr = c("L", "R"),
                                  missing = c("NA", "Other")),
    "missing argument must be a single value"
  )
})

test_that("invalid advance_delay throws error (quickcode_compare)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  for (bad in list(-1, "fast", c(1, 2), NA_real_)) {
    expect_error(
      handcodeR:::quickcode_compare(text1 = "a", text2 = "b", lr = c("L", "R"),
                                    advance_delay = bad),
      "advance_delay must be a single non-negative number"
    )
  }
})

test_that("pre1 of wrong length throws error naming pre1 (quickcode_compare)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR:::quickcode_compare(text1 = c("a", "b"), text2 = c("x", "y"),
                                  lr = c("L", "R"), pre1 = "p"),
    "pre1 must have the same length as text1"
  )
})

test_that("resumed data frame with two variables throws error (quickcode_compare)", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  df <- make_compare_df(vars = list(a = c("Yes", "No"), b = c("X", "Y")))
  expect_error(
    handcodeR:::quickcode_compare(data = df),
    "exactly one classification variable must be provided"
  )
})

test_that("quickcode_compare maps new names to internal app_data", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  captured <- NULL
  local_mocked_bindings(.run_quickcode_comparison_app = function(app_data) captured <<- app_data,
                        .package = "handcodeR")
  suppressMessages(handcodeR:::quickcode_compare(
    text1 = c("a", "b"), text2 = c("x", "y"), lr = c("L", "R"), advance_delay = 0
  ))
  expect_equal(captured$data$texts, c("a", "b"))
  expect_equal(captured$data$comparison, c("x", "y"))
  expect_equal(captured$advance_delay, 0)
  expect_equal(names(captured$classifications), "lr")
})

test_that("quickcode_compare resumes from a compare data frame", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  captured <- NULL
  local_mocked_bindings(.run_quickcode_comparison_app = function(app_data) captured <<- app_data,
                        .package = "handcodeR")
  df <- make_compare_df(vars = list(lr = c("L", "R")), context = TRUE)
  suppressMessages(handcodeR:::quickcode_compare(data = df, context = TRUE))
  expect_equal(captured$data$texts, df$text1)
  expect_equal(captured$data$before_comparison, df$pre2)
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
