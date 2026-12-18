# ============================================================================ #
# Comparison Mode                                                              #
# ---------------------------------------------------------------------------- #
# Entry point, UI, server, and runner for side-by-side annotation of two texts #
# ============================================================================ #

#' Comparison Text Annotation
#'
#' Launch a Shiny app for hand-coding pairs of texts shown side by side,
#' e.g. two versions of the same paragraph, into one or more categorial
#' classification variables. Each variable is defined by name and its set
#' of allowed categories passed via \code{...}. The app returns a data
#' frame of both texts with their annotations.
#'
#' @details
#' The workflow follows a simple rule:
#' \enumerate{
#'   \item To start coding, provide two character vectors of equal length
#'     as \code{text1} and \code{text2} and one or more named character
#'     vectors of categories. Row \emph{i} of \code{text1} is shown next to
#'     row \emph{i} of \code{text2}. Code as much as you like and return
#'     the result via \code{Save and Exit}.
#'   \item To resume coding, provide the data frame returned by your last
#'     call as \code{data}, and leave \code{text1} and \code{text2} empty.
#'     Categories and options such as \code{notes} are taken from that data
#'     frame.
#' }
#'
#' \code{Space} goes to the previous and \code{Enter} to the next pair.
#' Already coded rows show their previous coding, new rows default to
#' \code{""}. On the last row, \code{Enter} keeps you there. Selections are
#' saved continuously.
#'
#' Missing categories are shown in gray and returned with a leading and
#' trailing underscore, e.g. \code{"_Not applicable_"}.
#'
#' However the app is closed (\code{Save and Exit}, closing the browser tab
#' or losing the connection to R), the annotated data is returned to the R
#' session, so always assign the call to an object.
#'
#' To code single texts, use \code{\link{handcode}} instead.
#'
#' @param data A data frame returned by a previous \code{handcode_compare()}
#'   call, with \code{text1} and \code{text2} columns, to resume coding.
#'   Leave \code{NULL} when starting a new coding with \code{text1} and
#'   \code{text2}.
#' @param ... Named character vectors defining classification variables.
#'   Each name becomes a variable, each vector its category levels. The
#'   names \code{text1}, \code{text2}, \code{pre1}, \code{post1},
#'   \code{pre2}, \code{post2} and \code{notes} are reserved.
#' @param text1 Character vector of the first texts, shown on the left.
#'   Only used when starting; must be given together with \code{text2}.
#' @param text2 Character vector of the second texts, shown on the right.
#'   Must have the same length as \code{text1}.
#' @param start Row to start coding at. \code{"first_empty"} (default)
#'   begins at the first row with no completed classifications across all
#'   variables; \code{"all_empty"} filters the workload to uncoded rows
#'   only and restarts at row 1; a numeric value is an explicit row index.
#' @param randomize Logical. If \code{TRUE}, shuffle the display order of
#'   uncoded rows only; the returned data frame keeps the original row
#'   order. Default \code{FALSE}.
#' @param context Context display mode. \code{TRUE} always shows the
#'   preceding/following texts for both columns, \code{FALSE} (default)
#'   never shows them, and \code{"FLEX"} adds a runtime checkbox to toggle
#'   context while coding. Supplying any of \code{pre1}, \code{post1},
#'   \code{pre2} or \code{post2} upgrades \code{FALSE} to \code{TRUE};
#'   without them, context is taken from the neighbouring rows of
#'   \code{text1} and \code{text2}.
#' @param missing Character vector of one or more labels for
#'   missing/not-applicable values, shown in gray and returned as
#'   \code{_label_}. Default \code{c("Not applicable")}.
#' @param pre1 Optional character vector of texts to show before
#'   \code{text1} as context (one per row). Turns context on automatically
#'   when \code{context = FALSE}. Supplied without \code{post1}, only the
#'   preceding context is shown.
#' @param post1 Optional character vector of texts to show after
#'   \code{text1} as context (one per row). Turns context on automatically
#'   when \code{context = FALSE}. Supplied without \code{pre1}, only the
#'   following context is shown.
#' @param pre2 Optional character vector of texts to show before
#'   \code{text2} as context. Same rules as \code{pre1}.
#' @param post2 Optional character vector of texts to show after
#'   \code{text2} as context. Same rules as \code{post1}.
#' @param snapshot_dir Either \code{NULL} (default; no Save Snapshot button is
#'   shown) or a character path to an existing directory. When a directory
#'   is given, a Save Snapshot button is shown that writes timestamped
#'   \code{<name>_snapshot_<timestamp>.RData} snapshots there, where
#'   \code{<name>} is the name of the object passed as \code{data}, or as
#'   \code{text1} when starting. The directory must already exist.
#'   \code{FALSE} is accepted as a synonym for \code{NULL}.
#' @param notes Logical. If \code{TRUE}, show a free-text notes input
#'   in the UI and add a \code{notes} column to the output. Only needed
#'   when starting; on resume it is taken from \code{data}. Default
#'   \code{FALSE}.
#' @param keyboard_shortcuts Logical. If \code{TRUE}, keys \code{1}-\code{9}
#'   cycle through the radio choices of the variable at that position
#'   (at most 9 classification variables), \code{Space} goes to the
#'   previous and \code{Enter} to the next pair. Default \code{FALSE}.
#'
#' @return A data frame with the columns \code{text1} and \code{text2},
#'   one factor column per classification variable, and, where used, the
#'   \code{notes} and \code{pre1}/\code{post1}/\code{pre2}/\code{post2}
#'   context columns, so it can be passed back as \code{data} to resume
#'   coding. Closing the app (Save & Exit or otherwise) returns the
#'   annotated data to the calling R session.
#'
#' @examples
#' # Two versions of the same paragraphs. The README downloads the full
#' # Wikipedia article on wombats via archiveRetriever.
#' paragraphs <- c(
#'   "Wombats are short-legged, muscular quadrupedal marsupials.",
#'   "They are about 1 m in length with small, stubby tails.",
#'   "Wombats dig extensive burrow systems with their rodent-like teeth.",
#'   "The northern hairy-nosed wombat is critically endangered."
#' )
#' paragraphs_new <- c(
#'   "Wombats are short-legged, muscular quadrupedal marsupials native to Australia.",
#'   "They are about 1 m in length with small, stubby tails.",
#'   "Wombats dig burrows.",
#'   "The northern hairy-nosed wombat is critically endangered."
#' )
#'
#' # Start coding how each paragraph changed
#' if (interactive()) {
#'   compared <- handcode_compare(
#'     text1 = paragraphs,
#'     text2 = paragraphs_new,
#'     content_changed = c("Unchanged", "Minor changes", "Shortened", "Lengthened")
#'   )
#' }
#'
#' \dontrun{
#' # Resume coding
#' compared <- handcode_compare(data = compared)
#'
#' # Show previous and next paragraph of both versions as context
#' compared <- handcode_compare(
#'   text1 = paragraphs,
#'   text2 = paragraphs_new,
#'   content_changed = c("Unchanged", "Minor changes", "Shortened", "Lengthened"),
#'   context = TRUE
#' )
#'
#' # Custom context for the first version only
#' previous <- c("", paragraphs[-length(paragraphs)])
#' subsequent <- c(paragraphs[-1], "")
#' compared <- handcode_compare(
#'   text1 = paragraphs,
#'   text2 = paragraphs_new,
#'   content_changed = c("Unchanged", "Minor changes", "Shortened", "Lengthened"),
#'   pre1 = previous,
#'   post1 = subsequent
#' )
#'
#' # Several variables and missing categories, with notes
#' compared <- handcode_compare(
#'   text1 = paragraphs,
#'   text2 = paragraphs_new,
#'   content_changed = c("Unchanged", "Minor changes", "Shortened", "Lengthened"),
#'   meaning_changed = c("Yes", "No"),
#'   missing = c("Not applicable", "Undecided"),
#'   notes = TRUE
#' )
#'
#' # Save snapshots to an existing folder and resume from one
#' compared <- handcode_compare(
#'   text1 = paragraphs,
#'   text2 = paragraphs_new,
#'   content_changed = c("Unchanged", "Minor changes", "Shortened", "Lengthened"),
#'   snapshot_dir = "my_saves"
#' )
#' load("my_saves/paragraphs_snapshot_1714387234.RData")
#' compared <- handcode_compare(data = paragraphs)
#' }
#'
#' @seealso \code{\link{handcode}} for coding single texts,
#'   \code{\link{quickcode}} for single-variable quickcoding.
#' @export
handcode_compare <- function(data = NULL, ..., text1 = NULL, text2 = NULL,
                             start = "first_empty", randomize = FALSE,
                             context = FALSE, missing = c("Not applicable"),
                             pre1 = NULL, post1 = NULL, pre2 = NULL, post2 = NULL,
                             snapshot_dir = NULL, notes = FALSE,
                             keyboard_shortcuts = FALSE) {
  arg_list <- list(...)
  original_name <- if (!is.null(data)) deparse(substitute(data)) else deparse(substitute(text1))
  .check_compare_session(.interactive(), data, text1, text2)
  .check_compare_reserved_names(arg_list)

  save_loc <- .snapshot_dir_setup(snapshot_dir, original_name)
  n_rows <- if (is.null(data)) length(text1) else nrow(data)
  # Validate with the new names here, so the shared checks' "pre"/"pre_comparison" messages never fire.
  .check_compare_context_args(pre1, post1, pre2, post2, n_rows)

  if (is.null(data)) {
    .check_cat_args(arg_list, missing)
    data <- text1
    comparison <- text2
  } else {
    data <- .compare_input_to_internal(data)
    comparison <- NULL
  }
  has_notes <- notes || (is.data.frame(data) && "notes" %in% names(data))

  prep <- .prepare_app_data(
    data, arg_list, missing, has_comparison = TRUE, comparison,
    start, randomize, context, pre1, post1, pre2, post2
  )
  prepared_data <- prep$prepared_data
  factor_levels <- prep$factor_levels
  .check_cat_keyboard_param(keyboard_shortcuts, factor_levels)

  app_data <- list(
    data = prepared_data$data, original_data = prepared_data$original_data,
    start_val = prepared_data$start_val, context = prep$context,
    classifications = factor_levels, missing = missing,
    original_name = original_name, notes = has_notes,
    save_loc = save_loc, keyboard_shortcuts = keyboard_shortcuts
  )
  result <- .run_comparison_app(app_data)
  message("\nYour data was returned to the R workspace.\n\n", .citation())
  result
}
