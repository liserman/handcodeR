# ============================================================================ #
# Text and annotation data builders                                            #
# ---------------------------------------------------------------------------- #
# Pure data builders — no I/O, no Shiny. Loaded automatically by testthat      #
# before any test file.                                                        #
# ============================================================================ #

make_text_vec <- function(n = 5) paste0("text", seq_len(n))

make_text_df <- function(n = 5, with_comparison = FALSE) {
  df <- data.frame(texts = make_text_vec(n), stringsAsFactors = FALSE)
  if (with_comparison) df$comparison <- paste0("comp", seq_len(n))
  df
}

# User-facing compare format as returned by handcode_compare()/quickcode_compare():
# text1/text2, one factor column per variable, optional pre1/post1/pre2/post2.
make_compare_df <- function(n = 3, vars = list(cat1 = c("A", "B")), context = FALSE) {
  df <- data.frame(text1 = make_text_vec(n), text2 = paste0("comp", seq_len(n)),
                   stringsAsFactors = FALSE)
  for (v in names(vars)) df[[v]] <- factor("", levels = c("", "_Not applicable_", vars[[v]]))
  if (context) {
    df$pre1 <- c("", df$text1[-n]); df$post1 <- c(df$text1[-1], "")
    df$pre2 <- c("", df$text2[-n]); df$post2 <- c(df$text2[-1], "")
  }
  df
}

# ============================================================================ #
# App_data builder                                                             #
# ---------------------------------------------------------------------------- #
# Builds a minimal valid app_data list as produced by the entry points.        #
# Accepts mode = "categorial", "quickcode", "comparison", "quickcode_comparison". #
# ============================================================================ #

make_app_data <- function(
    mode           = "categorial",
    n              = 3,
    vars           = list(cat1 = c("A", "B")),
    context        = FALSE,
    missing        = "Not applicable",
    notes          = FALSE,
    save_loc       = NULL,
    start_val      = 1L
) {
  texts <- make_text_vec(n)
  df <- data.frame(texts = texts, stringsAsFactors = FALSE)
  missing_sentinel <- paste0("_", missing, "_")
  for (v in names(vars)) {
    df[[v]] <- factor("", levels = c("", missing_sentinel, vars[[v]]))
  }
  if (mode %in% c("comparison", "quickcode_comparison")) df$comparison <- paste0("comp", seq_len(n))
  if (!isFALSE(context)) {
    df$before <- c("", texts[-n])
    df$after  <- c(texts[-1], "")
    if (mode %in% c("comparison", "quickcode_comparison")) {
      df$before_comparison <- c("", df$comparison[-n])
      df$after_comparison  <- c(df$comparison[-1], "")
    }
  }
  df$id <- seq_len(n)

  app_data <- list(
    data            = df,
    original_data   = df,
    start_val       = start_val,
    context         = context,
    classifications = vars,
    missing         = missing,
    original_name   = "test_data",
    notes           = notes,
    save_loc        = save_loc
  )
  if (mode %in% c("quickcode", "quickcode_comparison")) {
    app_data$advance_delay <- 0.7
  } else {
    app_data$keyboard_shortcuts <- FALSE
  }
  app_data
}
