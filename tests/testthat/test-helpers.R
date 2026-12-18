# Pure-logic helpers: misc, styles, data prep, quickcode layout, output. No Shiny dependency.

# ============================================================================ #
# Misc: .format_NA                                                             #
# ---------------------------------------------------------------------------- #
# Wraps missing-value labels in underscore sentinels.                          #
# ============================================================================ #

test_that(".format_NA wraps single value in underscores", {
  expect_equal(handcodeR:::.format_NA("NA"), "_NA_")
})

test_that(".format_NA works with custom missing label", {
  expect_equal(handcodeR:::.format_NA("missing"), "_missing_")
})

# ============================================================================ #
# Misc: .sanitize_id                                                           #
# ---------------------------------------------------------------------------- #
# Replaces non-alphanumeric characters in Shiny input IDs.                     #
# ============================================================================ #

test_that(".sanitize_id replaces spaces with underscores", {
  expect_equal(handcodeR:::.sanitize_id("my var"), "my_var")
})

test_that(".sanitize_id replaces special characters", {
  expect_equal(handcodeR:::.sanitize_id("var.name-1"), "var_name_1")
})

test_that(".sanitize_id leaves valid identifiers unchanged", {
  expect_equal(handcodeR:::.sanitize_id("valid_ID123"), "valid_ID123")
})

# ============================================================================ #
# Misc: .get_current_value                                                     #
# ---------------------------------------------------------------------------- #
# Returns annotation value for the current row, or empty string.               #
# ============================================================================ #

test_that(".get_current_value returns value when set", {
  values <- list(annotations = list(cat1 = c("A", "B", "")))
  expect_equal(handcodeR:::.get_current_value(values, "cat1", 1), "A")
})

test_that(".get_current_value returns empty string for unset row", {
  values <- list(annotations = list(cat1 = c("A", "", "")))
  expect_equal(handcodeR:::.get_current_value(values, "cat1", 2), "")
})

test_that(".get_current_value returns empty string for NA", {
  values <- list(annotations = list(cat1 = c(NA_character_, "B")))
  expect_equal(handcodeR:::.get_current_value(values, "cat1", 1), "")
})

# ============================================================================ #
# Misc: .interactive                                                           #
# ---------------------------------------------------------------------------- #
# Verifies that .interactive() returns a logical scalar.                       #
# ============================================================================ #

test_that(".interactive returns a logical scalar", {
  result <- handcodeR:::.interactive()
  expect_true(is.logical(result) && length(result) == 1L)
})

# ============================================================================ #
# Styles: .common_styles, .quickcode_styles, .comparison_styles                #
# ---------------------------------------------------------------------------- #
# CSS tag builders used by all three app modes.                                #
# ============================================================================ #

test_that(".common_styles returns a shiny tag", {
  result <- handcodeR:::.common_styles()
  expect_s3_class(result, "shiny.tag")
})

test_that(".common_styles output contains app-container CSS class", {
  result <- as.character(handcodeR:::.common_styles())
  expect_true(grepl("app-container", result, fixed = TRUE))
})

test_that(".quickcode_styles returns a shiny tag", {
  result <- handcodeR:::.quickcode_styles()
  expect_s3_class(result, "shiny.tag")
})

test_that(".quickcode_styles styles level, key, and missing buttons", {
  result <- as.character(handcodeR:::.quickcode_styles())
  expect_true(grepl(".qc-button", result, fixed = TRUE))
  expect_true(grepl(".qc-key", result, fixed = TRUE))
  expect_true(grepl(".missing-button", result, fixed = TRUE))
})

test_that(".comparison_styles returns a shiny tag", {
  result <- handcodeR:::.comparison_styles()
  expect_s3_class(result, "shiny.tag")
})

test_that(".comparison_styles output contains comparison-col CSS class", {
  result <- as.character(handcodeR:::.comparison_styles())
  expect_true(grepl("comparison-col", result, fixed = TRUE))
})

# ============================================================================ #
# Data Prep: .character_to_data                                                #
# ---------------------------------------------------------------------------- #
# Promotes a raw character vector to the annotation data-frame schema.         #
# ============================================================================ #

test_that(".character_to_data creates texts column", {
  df <- handcodeR:::.character_to_data(
    c("hello", "world"),
    list(sentiment = c("pos", "neg")),
    missing = "NA"
  )
  expect_equal(df$texts, c("hello", "world"))
})

test_that(".character_to_data creates factor column with correct levels", {
  df <- handcodeR:::.character_to_data(
    c("t1"),
    list(cat1 = c("A", "B")),
    missing = "NA"
  )
  expect_true(is.factor(df$cat1))
  expect_equal(levels(df$cat1), c("", "_NA_", "A", "B"))
})

test_that(".character_to_data initialises all rows to empty string", {
  df <- handcodeR:::.character_to_data(
    c("t1", "t2"),
    list(cat1 = c("A", "B")),
    missing = "NA"
  )
  expect_true(all(as.character(df$cat1) == ""))
})

test_that(".character_to_data adds comparison column when provided", {
  df <- handcodeR:::.character_to_data(
    c("t1", "t2"),
    list(cat1 = c("A", "B")),
    missing = "NA",
    comparison = c("c1", "c2")
  )
  expect_equal(df$comparison, c("c1", "c2"))
})

test_that(".character_to_data handles comparison and multi-variable list together", {
  df <- handcodeR:::.character_to_data(
    c("t1", "t2"),
    list(cat1 = c("A", "B"), cat2 = c("X", "Y")),
    missing = "NA",
    comparison = c("c1", "c2")
  )
  expect_true("comparison" %in% names(df))
  expect_true("cat2" %in% names(df))
})

# ============================================================================ #
# Data Prep: .prepare_data                                                     #
# ---------------------------------------------------------------------------- #
# Normalizes input data, applies start and randomize rules.                    #
# ============================================================================ #

test_that(".prepare_data assigns sequential IDs", {
  df <- data.frame(texts = c("a", "b", "c"), stringsAsFactors = FALSE)
  result <- handcodeR:::.prepare_data(df, start = 1, randomize = FALSE, context = FALSE, pre = NULL, post = NULL)
  expect_equal(result$data$id, 1:3)
})

test_that(".prepare_data generates before/after context from neighbours", {
  df <- data.frame(texts = c("a", "b", "c"), stringsAsFactors = FALSE)
  result <- handcodeR:::.prepare_data(df, start = 1, randomize = FALSE, context = TRUE, pre = NULL, post = NULL)
  expect_equal(result$data$before, c("", "a", "b"))
  expect_equal(result$data$after, c("b", "c", ""))
})

test_that(".prepare_data uses caller-supplied pre/post over neighbour generation", {
  df <- data.frame(texts = c("a", "b"), stringsAsFactors = FALSE)
  result <- handcodeR:::.prepare_data(df,
                                      start = 1, randomize = FALSE, context = TRUE,
                                      pre = c("X", "Y"), post = c("P", "Q")
  )
  expect_equal(result$data$before, c("X", "Y"))
  expect_equal(result$data$after, c("P", "Q"))
})

test_that(".prepare_data skips context generation if columns already exist", {
  df <- data.frame(
    texts = c("a", "b"), before = c("old_b", "old_b2"),
    after = c("old_a", "old_a2"), stringsAsFactors = FALSE
  )
  result <- handcodeR:::.prepare_data(df, start = 1, randomize = FALSE, context = TRUE, pre = NULL, post = NULL)
  expect_equal(result$data$before, c("old_b", "old_b2"))
})

test_that(".prepare_data restores pre/post from a resumed session to before/after without duplicating", {
  df <- data.frame(
    texts = c("a", "b"), pre = c("old_p1", "old_p2"),
    post = c("old_q1", "old_q2"), stringsAsFactors = FALSE
  )
  result <- handcodeR:::.prepare_data(df, start = 1, randomize = FALSE, context = TRUE, pre = NULL, post = NULL)
  expect_equal(result$data$before, c("old_p1", "old_p2"))
  expect_equal(result$data$after, c("old_q1", "old_q2"))
  expect_false("pre" %in% names(result$data))
  expect_false("post" %in% names(result$data))
})

test_that(".prepare_data context=FALSE adds no before/after columns", {
  df <- data.frame(texts = c("a", "b"), stringsAsFactors = FALSE)
  result <- handcodeR:::.prepare_data(df, start = 1, randomize = FALSE, context = FALSE, pre = NULL, post = NULL)
  expect_false("before" %in% names(result$data))
  expect_false("after" %in% names(result$data))
})

test_that(".prepare_data numeric start sets start_val", {
  df <- data.frame(texts = c("a", "b", "c"), stringsAsFactors = FALSE)
  result <- handcodeR:::.prepare_data(df, start = 3, randomize = FALSE, context = FALSE, pre = NULL, post = NULL)
  expect_equal(result$start_val, 3L)
})

test_that(".prepare_data first_empty finds first uncoded row", {
  df <- data.frame(texts = c("a", "b", "c"), cat1 = c("X", "", ""), stringsAsFactors = FALSE)
  result <- handcodeR:::.prepare_data(df,
                                      start = "first_empty", randomize = FALSE,
                                      context = FALSE, pre = NULL, post = NULL
  )
  expect_equal(result$start_val, 2L)
})

test_that(".prepare_data all_empty filters to uncoded rows only", {
  df <- data.frame(texts = c("a", "b", "c"), cat1 = c("X", "", ""), stringsAsFactors = FALSE)
  result <- handcodeR:::.prepare_data(df,
                                      start = "all_empty", randomize = FALSE,
                                      context = FALSE, pre = NULL, post = NULL
  )
  expect_equal(nrow(result$data), 2L)
})

test_that(".prepare_data original_data preserves all rows after all_empty filter", {
  df <- data.frame(texts = c("a", "b", "c"), cat1 = c("X", "", ""), stringsAsFactors = FALSE)
  result <- handcodeR:::.prepare_data(df,
                                      start = "all_empty", randomize = FALSE,
                                      context = FALSE, pre = NULL, post = NULL
  )
  expect_equal(nrow(result$original_data), 3L)
})

test_that(".prepare_data detects class_cols correctly", {
  df <- data.frame(
    texts = "a", before = "x", after = "y", notes = "n",
    cat1 = "A", stringsAsFactors = FALSE
  )
  result <- handcodeR:::.prepare_data(df, start = 1, randomize = FALSE, context = FALSE, pre = NULL, post = NULL)
  expect_equal(result$class_cols, "cat1")
})

test_that(".prepare_data extra_exclude removes columns from class_cols", {
  df <- data.frame(texts = "a", cat1 = "A", comparison = "c", stringsAsFactors = FALSE)
  result <- handcodeR:::.prepare_data(df,
                                      start = 1, randomize = FALSE, context = FALSE,
                                      pre = NULL, post = NULL, extra_exclude = "comparison"
  )
  expect_false("comparison" %in% result$class_cols)
})

test_that(".prepare_data randomize=TRUE shuffles uncoded rows", {
  set.seed(42)
  df <- data.frame(texts = paste0("t", 1:10), cat1 = rep("", 10), stringsAsFactors = FALSE)
  result <- handcodeR:::.prepare_data(df, start = 1, randomize = TRUE, context = FALSE, pre = NULL, post = NULL)
  expect_equal(nrow(result$data), 10L)
  expect_false(identical(result$data$texts, df$texts))
})

test_that(".prepare_data randomize keeps coded rows in front and starts at first uncoded row", {
  set.seed(1)
  df <- data.frame(texts = c("a", "b", "c"), cat1 = c("X", "", ""), stringsAsFactors = FALSE)
  result <- handcodeR:::.prepare_data(df, start = 1, randomize = TRUE, context = FALSE, pre = NULL, post = NULL)
  expect_equal(result$data$texts[1], "a")
  expect_equal(result$start_val, 2L)
})

test_that(".prepare_data excludes leftover pre/post columns from class_cols when context = FALSE", {
  df <- data.frame(
    texts = c("a", "b", "c"), pre = c("", "a", "b"), post = c("b", "c", ""),
    cat1 = c("X", "", ""), stringsAsFactors = FALSE
  )
  result <- handcodeR:::.prepare_data(df,
                                      start = "first_empty", randomize = FALSE,
                                      context = FALSE, pre = NULL, post = NULL
  )
  expect_equal(result$class_cols, "cat1")
  expect_equal(result$start_val, 2L)
})

test_that(".prepare_app_data excludes leftover pre_comparison/post_comparison from class_cols", {
  df <- data.frame(
    texts = c("a", "b", "c"), comparison = c("x", "y", "z"),
    pre_comparison = c("", "x", "y"), post_comparison = c("y", "z", ""),
    stringsAsFactors = FALSE
  )
  df$cat1 <- factor(c("A", "", ""), levels = c("", "_Not applicable_", "A", "B"))
  result <- handcodeR:::.prepare_app_data(
    df, arg_list = list(), missing = "Not applicable",
    has_comparison = TRUE, comparison = NULL,
    start = "first_empty", randomize = FALSE, context = FALSE,
    pre = NULL, post = NULL, pre_comparison = NULL, post_comparison = NULL
  )
  expect_equal(result$prepared_data$class_cols, "cat1")
  expect_equal(result$prepared_data$start_val, 2L)
})

test_that(".prepare_data extra_exclude with non-existent column is a no-op", {
  df <- data.frame(texts = "a", cat1 = "A", stringsAsFactors = FALSE)
  result <- handcodeR:::.prepare_data(df,
                                      start = 1, randomize = FALSE, context = FALSE,
                                      pre = NULL, post = NULL, extra_exclude = "nonexistent"
  )
  expect_true("cat1" %in% result$class_cols)
})

# ============================================================================ #
# Output: .init_annotations                                                    #
# ---------------------------------------------------------------------------- #
# Prefills annotation buffers to guarantee stable indexing.                    #
# ============================================================================ #

test_that(".init_annotations initialises empty strings for uncoded data", {
  app_data <- make_app_data(n = 3, vars = list(cat1 = c("A", "B")))
  result <- handcodeR:::.init_annotations(app_data)
  expect_equal(result$cat1, c("", "", ""))
})

test_that(".init_annotations preserves pre-existing annotations in data", {
  app_data <- make_app_data(n = 3, vars = list(cat1 = c("A", "B")))
  app_data$data$cat1[2] <- "A"
  result <- handcodeR:::.init_annotations(app_data)
  expect_equal(result$cat1[2], "A")
})

test_that(".init_annotations handles multiple variables", {
  app_data <- make_app_data(n = 2, vars = list(cat1 = c("A", "B"), cat2 = c("X", "Y")))
  result <- handcodeR:::.init_annotations(app_data)
  expect_true(all(c("cat1", "cat2") %in% names(result)))
})

test_that(".init_annotations returns empty vector for variable not in data", {
  app_data <- make_app_data(n = 2, vars = list(cat1 = c("A", "B")))
  app_data$classifications[["extra_var"]] <- c("P", "Q")
  result <- handcodeR:::.init_annotations(app_data)
  expect_equal(result$extra_var, c("", ""))
})

# ============================================================================ #
# Output: .gen_output                                                          #
# ---------------------------------------------------------------------------- #
# Merges annotation buffers back into the original data frame by id.           #
# ============================================================================ #

test_that(".gen_output merges annotations back by id", {
  original <- data.frame(
    texts = c("a", "b", "c"), cat1 = c("", "", ""), id = 1:3,
    stringsAsFactors = FALSE
  )
  result <- handcodeR:::.gen_output(
    original_data  = original,
    current_ids    = c(1L, 2L, 3L),
    annotations    = list(cat1 = c("X", "Y", "Z"))
  )
  expect_equal(result$cat1, c("X", "Y", "Z"))
})

test_that(".gen_output removes id column from output", {
  original <- data.frame(texts = "a", cat1 = "", id = 1L, stringsAsFactors = FALSE)
  result <- handcodeR:::.gen_output(original, 1L, list(cat1 = "X"))
  expect_false("id" %in% names(result))
})

test_that(".gen_output renames before/after columns to pre/post in output", {
  original <- data.frame(
    texts = "a", cat1 = "", id = 1L, before = "x", after = "y",
    stringsAsFactors = FALSE
  )
  result <- handcodeR:::.gen_output(original, 1L, list(cat1 = "X"))
  expect_false("before" %in% names(result))
  expect_false("after" %in% names(result))
  expect_equal(result$pre, "x")
  expect_equal(result$post, "y")
})

test_that(".gen_output preserves rows not in current_ids", {
  original <- data.frame(
    texts = c("a", "b"), cat1 = c("seen", ""), id = 1:2,
    stringsAsFactors = FALSE
  )
  result <- handcodeR:::.gen_output(original, current_ids = 2L, annotations = list(cat1 = "X"))
  expect_equal(result$cat1[1], "seen")
  expect_equal(result$cat1[2], "X")
})

test_that(".gen_output warns on unmatched row IDs", {
  original <- data.frame(texts = "a", cat1 = "", id = 1L, stringsAsFactors = FALSE)
  expect_warning(
    handcodeR:::.gen_output(original, current_ids = 99L, annotations = list(cat1 = "X")),
    "row ID"
  )
})

test_that(".gen_output writes notes when notes are supplied", {
  original <- data.frame(
    texts = c("a", "b"), cat1 = c("", ""), id = 1:2,
    stringsAsFactors = FALSE
  )
  result <- handcodeR:::.gen_output(
    original,
    current_ids = 1:2,
    annotations = list(cat1 = c("X", "Y")),
    notes = c("note1", "note2")
  )
  expect_equal(result$notes, c("note1", "note2"))
})

test_that(".gen_output with empty notes creates the notes column", {
  original <- data.frame(
    texts = c("a", "b"), cat1 = c("", ""), id = 1:2,
    stringsAsFactors = FALSE
  )
  result <- handcodeR:::.gen_output(
    original,
    current_ids = 1:2,
    annotations = list(cat1 = c("X", "Y")),
    notes = c("", "")
  )
  expect_true("notes" %in% names(result))
})

test_that(".gen_output keeps existing notes for rows outside current_ids", {
  # Resumed session with a notes column; only row 2 was in this session (e.g. all_empty).
  original <- data.frame(
    texts = c("a", "b"), cat1 = c("X", ""), notes = c("old note", ""), id = 1:2,
    stringsAsFactors = FALSE
  )
  result <- handcodeR:::.gen_output(
    original,
    current_ids = 2L,
    annotations = list(cat1 = "Y"),
    notes = "new note"
  )
  expect_equal(result$notes, c("old note", "new note"))
})

test_that(".gen_output without notes adds no notes column", {
  original <- data.frame(texts = "a", cat1 = "", id = 1L, stringsAsFactors = FALSE)
  result <- handcodeR:::.gen_output(original, 1L, list(cat1 = "X"))
  expect_false("notes" %in% names(result))
})

test_that(".gen_output applies extra_cleanup_function", {
  original <- data.frame(
    texts = "a", cat1 = "", extra_col = "drop", id = 1L,
    stringsAsFactors = FALSE
  )
  result <- handcodeR:::.gen_output(
    original, 1L, list(cat1 = "X"),
    extra_cleanup_function = function(df) {
      df$extra_col <- NULL
      df
    }
  )
  expect_false("extra_col" %in% names(result))
})

# ============================================================================ #
# Quickcode: .quickcode_key, .quickcode_button_ids                             #
# ---------------------------------------------------------------------------- #
# Numpad key layout and button id list for the quickcode grid.                 #
# ============================================================================ #

test_that(".quickcode_key numbers up to five levels left to right", {
  keys <- vapply(0:4, handcodeR:::.quickcode_key, integer(1), n = 5)
  expect_equal(keys, 1:5)
})

test_that(".quickcode_key lays out nine levels like a numpad", {
  keys <- vapply(0:8, handcodeR:::.quickcode_key, integer(1), n = 9)
  expect_equal(keys, c(7:9, 4:6, 1:3))
})

test_that(".quickcode_key puts the bottom row on 1-2-3 for a short last row", {
  # 7 levels: rows 7-8-9 / 4-5-6 / 1 -> bottom row starts at key 1
  keys <- vapply(0:6, handcodeR:::.quickcode_key, integer(1), n = 7)
  expect_equal(keys, c(7:9, 4:6, 1L))
})

test_that(".quickcode_button_ids lists one id per level plus missing, sanitized", {
  app_data <- make_app_data(mode = "quickcode", vars = list(`my var` = c("A", "B", "C")))
  expect_equal(
    handcodeR:::.quickcode_button_ids(app_data),
    c("btn_my_var_1", "btn_my_var_2", "btn_my_var_3", "btn_my_var_missing")
  )
})

# ============================================================================ #
# Data Prep: .init_comparison_context                                          #
# ---------------------------------------------------------------------------- #
# Adds before_comparison/after_comparison columns for paired-text display.     #
# ============================================================================ #

test_that(".init_comparison_context context=FALSE adds no comparison context columns", {
  df <- make_text_df(3, with_comparison = TRUE)
  result <- handcodeR:::.init_comparison_context(df,
                                                 context = FALSE,
                                                 pre_comparison = NULL, post_comparison = NULL
  )
  expect_false("before_comparison" %in% names(result))
  expect_false("after_comparison" %in% names(result))
})

test_that(".init_comparison_context context=TRUE auto-fills before/after from neighbours", {
  df <- make_text_df(3, with_comparison = TRUE)
  result <- handcodeR:::.init_comparison_context(df,
                                                 context = TRUE,
                                                 pre_comparison = NULL, post_comparison = NULL
  )
  expect_equal(result$before_comparison, c("", df$comparison[1:2]))
  expect_equal(result$after_comparison, c(df$comparison[2:3], ""))
})

test_that(".init_comparison_context restores pre_comparison/post_comparison from a resumed session without duplicating", {
  df <- make_text_df(3, with_comparison = TRUE)
  df$pre_comparison <- c("old_p1", "old_p2", "old_p3")
  df$post_comparison <- c("old_q1", "old_q2", "old_q3")
  result <- handcodeR:::.init_comparison_context(df,
                                                 context = TRUE,
                                                 pre_comparison = NULL, post_comparison = NULL
  )
  expect_equal(result$before_comparison, c("old_p1", "old_p2", "old_p3"))
  expect_equal(result$after_comparison, c("old_q1", "old_q2", "old_q3"))
  expect_false("pre_comparison" %in% names(result))
  expect_false("post_comparison" %in% names(result))
})

test_that(".init_comparison_context caller-supplied pre/post take precedence", {
  df <- make_text_df(3, with_comparison = TRUE)
  pre <- c("P1", "P2", "P3")
  pst <- c("Q1", "Q2", "Q3")
  result <- handcodeR:::.init_comparison_context(df,
                                                 context = TRUE,
                                                 pre_comparison = pre, post_comparison = pst
  )
  expect_equal(result$before_comparison, pre)
  expect_equal(result$after_comparison, pst)
})

test_that(".init_comparison_context single-row: boundary columns are empty strings", {
  df <- make_text_df(1, with_comparison = TRUE)
  result <- handcodeR:::.init_comparison_context(df,
                                                 context = TRUE,
                                                 pre_comparison = NULL, post_comparison = NULL
  )
  expect_equal(result$before_comparison, "")
  expect_equal(result$after_comparison, "")
})

test_that(".init_comparison_context context=FLEX triggers auto-fill", {
  df <- make_text_df(3, with_comparison = TRUE)
  result <- handcodeR:::.init_comparison_context(df,
                                                 context = "FLEX",
                                                 pre_comparison = NULL, post_comparison = NULL
  )
  expect_true("before_comparison" %in% names(result))
})

test_that(".init_comparison_context errors when pre_comparison has wrong length", {
  df <- make_text_df(3, with_comparison = TRUE)
  expect_error(
    handcodeR:::.init_comparison_context(df,
                                         context = TRUE,
                                         pre_comparison = c("a"), post_comparison = NULL
    ),
    "pre_comparison must have the same length as data"
  )
})

# ============================================================================ #
# Compare: .compare_input_to_internal                                          #
# ---------------------------------------------------------------------------- #
# Maps user-facing text1/text2/pre1/post1/pre2/post2 to internal names.        #
# ============================================================================ #

test_that(".compare_input_to_internal renames all six user-facing columns", {
  df <- make_compare_df(context = TRUE)
  result <- handcodeR:::.compare_input_to_internal(df)
  expect_true(all(c("texts", "comparison", "pre", "post", "pre_comparison", "post_comparison")
                  %in% names(result)))
  expect_false(any(c("text1", "text2", "pre1", "post1", "pre2", "post2") %in% names(result)))
  expect_equal(result$texts, df$text1)
  expect_equal(result$comparison, df$text2)
  expect_equal(result$pre_comparison, df$pre2)
})

test_that(".compare_input_to_internal puts texts first even if text1 was not first", {
  df <- make_compare_df()
  df <- df[c("cat1", setdiff(names(df), "cat1"))]
  result <- handcodeR:::.compare_input_to_internal(df)
  expect_equal(names(result)[1], "texts")
  expect_no_error(handcodeR:::.check_data_first_col(result))
})

test_that(".compare_input_to_internal leaves classification and notes columns untouched", {
  df <- make_compare_df()
  df$notes <- c("n1", "", "")
  result <- handcodeR:::.compare_input_to_internal(df)
  expect_identical(result$cat1, df$cat1)
  expect_identical(result$notes, df$notes)
})

# ============================================================================ #
# Compare: .rename_compare_output_columns                                      #
# ---------------------------------------------------------------------------- #
# Maps internal names back to text1/text2/pre1/post1/pre2/post2 on output.     #
# ============================================================================ #

test_that(".rename_compare_output_columns renames texts, comparison and all context columns", {
  df <- data.frame(
    texts = "a", comparison = "x", cat1 = "A", pre = "p", post = "q",
    before_comparison = "bp", after_comparison = "bq", stringsAsFactors = FALSE
  )
  result <- handcodeR:::.rename_compare_output_columns(df)
  expect_equal(result$text1, "a")
  expect_equal(result$text2, "x")
  expect_equal(result$pre1, "p")
  expect_equal(result$post1, "q")
  expect_equal(result$pre2, "bp")
  expect_equal(result$post2, "bq")
  expect_false(any(c("texts", "comparison", "pre", "post",
                     "before_comparison", "after_comparison") %in% names(result)))
})

test_that(".rename_compare_output_columns renames leftover pre_comparison/post_comparison", {
  # Resume with context = FALSE: the columns are never converted to before_/after_comparison.
  df <- data.frame(
    texts = "a", comparison = "x", pre_comparison = "p", post_comparison = "q",
    stringsAsFactors = FALSE
  )
  result <- handcodeR:::.rename_compare_output_columns(df)
  expect_equal(result$pre2, "p")
  expect_equal(result$post2, "q")
  expect_false(any(c("pre_comparison", "post_comparison") %in% names(result)))
})

test_that(".rename_compare_output_columns puts text1 and text2 first", {
  df <- data.frame(cat1 = "A", texts = "a", notes = "n", comparison = "x", stringsAsFactors = FALSE)
  result <- handcodeR:::.rename_compare_output_columns(df)
  expect_equal(names(result)[1:2], c("text1", "text2"))
})

test_that(".rename_compare_output_columns leaves classification and notes columns untouched", {
  df <- data.frame(texts = "a", comparison = "x", cat1 = "A", notes = "n", stringsAsFactors = FALSE)
  result <- handcodeR:::.rename_compare_output_columns(df)
  expect_equal(result$cat1, "A")
  expect_equal(result$notes, "n")
})

test_that("compare input/output mapping round-trips column names", {
  df <- make_compare_df(context = TRUE)
  df$notes <- ""
  back <- handcodeR:::.rename_compare_output_columns(handcodeR:::.compare_input_to_internal(df))
  expect_setequal(names(back), names(df))
  expect_equal(names(back)[1:2], c("text1", "text2"))
})

test_that(".gen_output with .rename_compare_output_columns yields pre1/post1/pre2/post2", {
  original <- data.frame(
    texts = "a", comparison = "x", cat1 = "", id = 1L,
    before = "p", after = "q", before_comparison = "bp", after_comparison = "bq",
    stringsAsFactors = FALSE
  )
  result <- handcodeR:::.gen_output(
    original, 1L, list(cat1 = "A"),
    extra_cleanup_function = handcodeR:::.rename_compare_output_columns
  )
  expect_equal(names(result)[1:2], c("text1", "text2"))
  expect_equal(result$cat1, "A")
  expect_equal(result$pre1, "p")
  expect_equal(result$post1, "q")
  expect_equal(result$pre2, "bp")
  expect_equal(result$post2, "bq")
  expect_false("id" %in% names(result))
})
