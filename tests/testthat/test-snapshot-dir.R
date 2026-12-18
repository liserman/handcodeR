# Snapshot setup + argument-handling tests. Snapshot file-writing is covered in test-server.R.

# ============================================================================ #
# Setup: .snapshot_dir_setup                                                   #
# ---------------------------------------------------------------------------- #
# Resolves snapshot_dir: NULL/FALSE disables, a path enables + locates.        #
# ============================================================================ #

test_that(".snapshot_dir_setup returns NULL when snapshot_dir is NULL", {
  expect_null(handcodeR:::.snapshot_dir_setup(NULL, "mydata"))
})

test_that(".snapshot_dir_setup returns NULL when snapshot_dir is FALSE", {
  expect_null(handcodeR:::.snapshot_dir_setup(FALSE, "mydata"))
})

test_that(".snapshot_dir_setup errors when snapshot_dir is a bare TRUE", {
  expect_error(handcodeR:::.snapshot_dir_setup(TRUE, "mydata"), "NULL or a path")
})

test_that(".snapshot_dir_setup errors when snapshot_dir is an empty/blank string", {
  expect_error(handcodeR:::.snapshot_dir_setup("   ", "mydata"), "NULL or a path")
})

test_that(".snapshot_dir_setup errors when directory does not exist", {
  missing_dir <- file.path(tempfile(), "nope")
  expect_error(handcodeR:::.snapshot_dir_setup(missing_dir, "mydata"), "does not exist")
})

test_that(".snapshot_dir_setup does not create a missing directory", {
  missing_dir <- file.path(tempfile(), "nope")
  try(handcodeR:::.snapshot_dir_setup(missing_dir, "mydata"), silent = TRUE)
  expect_false(dir.exists(missing_dir))
})

test_that(".snapshot_dir_setup returns dir and sanitized prefix for an existing directory", {
  tmp_dir <- tempfile(); dir.create(tmp_dir); on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  result  <- handcodeR:::.snapshot_dir_setup(tmp_dir, "my data$1")
  expect_equal(result$dir, normalizePath(tmp_dir))
  expect_equal(result$prefix, "my_data_1")
})

# ============================================================================ #
# Integration: snapshot_dir argument on the entry points                       #
# ---------------------------------------------------------------------------- #
# Default and invalid-path handling across all four entry points.              #
# ============================================================================ #

test_that("handcode snapshot_dir default is NULL", {
  expect_null(formals(handcodeR::handcode)[["snapshot_dir"]])
})

test_that("quickcode snapshot_dir default is NULL", {
  expect_null(formals(handcodeR::quickcode)[["snapshot_dir"]])
})

test_that("handcode errors when snapshot_dir = TRUE carries no path", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR::handcode(c("text1", "text2"), cat = c("A", "B"), snapshot_dir = TRUE),
    "NULL or a path"
  )
})

test_that("handcode errors when snapshot_dir points to a non-existent directory", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR::handcode(c("text1", "text2"), cat = c("A", "B"),
                        snapshot_dir = file.path(tempfile(), "nope")),
    "does not exist"
  )
})

test_that("quickcode errors when snapshot_dir = TRUE carries no path", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR::quickcode(c("t1", "t2"), lr = c("L", "R"), snapshot_dir = TRUE),
    "NULL or a path"
  )
})

test_that("quickcode errors when snapshot_dir points to a non-existent directory", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR::quickcode(c("t1", "t2"), lr = c("L", "R"),
                         snapshot_dir = file.path(tempfile(), "nope")),
    "does not exist"
  )
})

test_that("handcode_compare snapshot_dir default is NULL", {
  expect_null(formals(handcodeR::handcode_compare)[["snapshot_dir"]])
})

test_that("quickcode_compare snapshot_dir default is NULL", {
  expect_null(formals(handcodeR::quickcode_compare)[["snapshot_dir"]])
})

test_that("handcode_compare errors when snapshot_dir = TRUE carries no path", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR::handcode_compare(text1 = c("a", "b"), text2 = c("x", "y"),
                                cat = c("A", "B"), snapshot_dir = TRUE),
    "NULL or a path"
  )
})

test_that("handcode_compare errors when snapshot_dir points to a non-existent directory", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR::handcode_compare(text1 = c("a", "b"), text2 = c("x", "y"),
                                cat = c("A", "B"), snapshot_dir = file.path(tempfile(), "nope")),
    "does not exist"
  )
})

test_that("quickcode_compare errors when snapshot_dir = TRUE carries no path", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR::quickcode_compare(text1 = c("a", "b"), text2 = c("x", "y"),
                                 lr = c("L", "R"), snapshot_dir = TRUE),
    "NULL or a path"
  )
})

test_that("quickcode_compare errors when snapshot_dir points to a non-existent directory", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  expect_error(
    handcodeR::quickcode_compare(text1 = c("a", "b"), text2 = c("x", "y"),
                                 lr = c("L", "R"), snapshot_dir = file.path(tempfile(), "nope")),
    "does not exist"
  )
})

# ============================================================================ #
# Integration: snapshot filename prefix on the compare entry points            #
# ---------------------------------------------------------------------------- #
# The prefix comes from the data object on resume and from text1 when starting #
# ============================================================================ #

test_that("handcode_compare takes the snapshot prefix from text1 when starting", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  captured <- NULL
  local_mocked_bindings(.run_comparison_app = function(app_data) captured <<- app_data,
                        .package = "handcodeR")
  tmp_dir <- tempfile(); dir.create(tmp_dir); on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  my_texts <- c("a", "b")
  suppressMessages(handcodeR::handcode_compare(
    text1 = my_texts, text2 = c("x", "y"), cat = c("A", "B"), snapshot_dir = tmp_dir
  ))
  expect_equal(captured$save_loc$prefix, "my_texts")
})

test_that("handcode_compare takes the snapshot prefix from data when resuming", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  captured <- NULL
  local_mocked_bindings(.run_comparison_app = function(app_data) captured <<- app_data,
                        .package = "handcodeR")
  tmp_dir <- tempfile(); dir.create(tmp_dir); on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  my_session <- make_compare_df()
  suppressMessages(handcodeR::handcode_compare(data = my_session, snapshot_dir = tmp_dir))
  expect_equal(captured$save_loc$prefix, "my_session")
})

test_that("quickcode_compare takes the snapshot prefix from text1 when starting", {
  local_mocked_bindings(.interactive = function() TRUE, .package = "handcodeR")
  captured <- NULL
  local_mocked_bindings(.run_quickcode_comparison_app = function(app_data) captured <<- app_data,
                        .package = "handcodeR")
  tmp_dir <- tempfile(); dir.create(tmp_dir); on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  my_texts <- c("a", "b")
  suppressMessages(handcodeR::quickcode_compare(
    text1 = my_texts, text2 = c("x", "y"), lr = c("L", "R"), snapshot_dir = tmp_dir
  ))
  expect_equal(captured$save_loc$prefix, "my_texts")
})
