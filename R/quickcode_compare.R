#' Single-Variable Quickcoding of Text Pairs
#'
#' Launch a Shiny app for fast hand-coding of pairs of texts shown side by
#' side, e.g. two versions of the same paragraph, into exactly one
#' classification variable. Every level of that variable is rendered as its
#' own button with a number key printed underneath; pressing the key or
#' clicking the button records the level and advances to the next pair
#' after \code{advance_delay} seconds. Keys follow the physical numpad
#' layout, so the bottom button row is always \code{1}-\code{2}-\code{3}.
#'
#' @details
#' The workflow follows a simple rule:
#' \enumerate{
#'   \item To start coding, provide two character vectors of equal length
#'     as \code{text1} and \code{text2} and exactly one named character
#'     vector of categories. Row \emph{i} of \code{text1} is shown next to
#'     row \emph{i} of \code{text2}. Code as much as you like and return
#'     the result via \code{Save and Exit}.
#'   \item To resume coding, provide the data frame returned by your last
#'     call as \code{data}, and leave \code{text1} and \code{text2} empty.
#'     The variable and options such as \code{notes} are taken from that
#'     data frame.
#' }
#'
#' Up to five levels are shown in one row, numbered \code{1}-\code{5} from
#' left to right. From six levels onwards the buttons are arranged like a
#' numpad:
#' \preformatted{
#'     --- Text 1 ---  |  --- Text 2 ---
#' [Option 1]  [Option 2]  [Option 3]
#'     [7]         [8]         [9]
#' [Option 4]  [Option 5]  [Option 6]
#'     [4]         [5]         [6]
#' [Option 7]  [Option 8]  [Option 9]
#'     [1]         [2]         [3]
#'             [NA Value]
#'                 [0]
#' }
#' The missing button sits below the grid and is always coded with key
#' \code{0}. Missing values are returned with a leading and trailing
#' underscore, e.g. \code{"_Not applicable_"}.
#'
#' However the app is closed (\code{Save and Exit}, closing the browser tab
#' or losing the connection to R), the annotated data is returned to the R
#' session, so always assign the call to an object.
#'
#' To quickcode single texts, use \code{\link{quickcode}} instead.
#'
#' @param data A data frame returned by a previous
#'   \code{quickcode_compare()} call, with \code{text1} and \code{text2}
#'   columns, to resume coding. Leave \code{NULL} when starting a new
#'   coding with \code{text1} and \code{text2}.
#' @param ... Exactly one named character vector defining the
#'   classification variable. Its name becomes the output column, its
#'   entries the levels. Between 2 and 9 levels are allowed, because keys
#'   \code{1}-\code{9} address the levels by position. The names
#'   \code{text1}, \code{text2}, \code{pre1}, \code{post1}, \code{pre2},
#'   \code{post2} and \code{notes}, as well as internal names such as
#'   \code{texts}, \code{comparison}, \code{pre} and \code{post}, are
#'   reserved.
#' @param text1 Character vector of the first texts, shown on the left.
#'   Only used when starting; must be given together with \code{text2}.
#' @param text2 Character vector of the second texts, shown on the right.
#'   Must have the same length as \code{text1}.
#' @param start Row to start coding at. \code{"first_empty"} (default)
#'   begins at the first row with no completed classification;
#'   \code{"all_empty"} filters the workload to uncoded rows only and
#'   restarts at row 1; a numeric value is an explicit row index.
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
#' @param missing Single label for missing/not-applicable values.
#'   Quickcode mode uses one shared missing button bound to key \code{0},
#'   so exactly one label is allowed. Default \code{"Not applicable"}.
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
#' @param advance_delay Seconds to wait after a selection before the app
#'   advances to the next pair. A single non-negative number; \code{0}
#'   advances immediately. Default \code{0.7}. Independently of the
#'   number keys, \code{Space} goes to the previous and \code{Enter} to
#'   the next pair.
#'
#' @return A data frame with the columns \code{text1} and \code{text2},
#'   one factor column holding the selected level per row, and, where
#'   used, the \code{notes} and \code{pre1}/\code{post1}/\code{pre2}/
#'   \code{post2} context columns, so it can be passed back as \code{data}
#'   to resume coding. Closing the app (Save & Exit or otherwise) returns
#'   the annotated data to the calling R session.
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
#'   quick_compared <- quickcode_compare(
#'     text1 = paragraphs,
#'     text2 = paragraphs_new,
#'     content_changed = c("Unchanged", "Minor changes", "Shortened", "Lengthened")
#'   )
#' }
#'
#' \dontrun{
#' # Resume coding
#' quick_compared <- quickcode_compare(data = quick_compared)
#'
#' # With context from neighbouring paragraphs, notes and no delay
#' quick_compared <- quickcode_compare(
#'   text1 = paragraphs,
#'   text2 = paragraphs_new,
#'   content_changed = c("Unchanged", "Minor changes", "Shortened", "Lengthened"),
#'   context = TRUE,
#'   notes = TRUE,
#'   advance_delay = 0
#' )
#'
#' # Save snapshots to an existing folder and resume from one
#' quick_compared <- quickcode_compare(
#'   text1 = paragraphs,
#'   text2 = paragraphs_new,
#'   content_changed = c("Unchanged", "Minor changes", "Shortened", "Lengthened"),
#'   snapshot_dir = "my_saves"
#' )
#' load("my_saves/paragraphs_snapshot_1714387234.RData")
#' quick_compared <- quickcode_compare(data = paragraphs)
#' }
#'
#' @seealso \code{\link{quickcode}} for quickcoding single texts,
#'   \code{\link{handcode_compare}} for multi-variable annotation of text
#'   pairs.
#' @export
quickcode_compare <- function(data = NULL, ..., text1 = NULL, text2 = NULL,
                              start = "first_empty", randomize = FALSE,
                              context = FALSE, missing = c("Not applicable"),
                              pre1 = NULL, post1 = NULL, pre2 = NULL, post2 = NULL,
                              snapshot_dir = NULL, notes = FALSE,
                              advance_delay = 0.7) {
  arg_list <- list(...)
  original_name <- if (!is.null(data)) deparse(substitute(data)) else deparse(substitute(text1))
  .check_compare_session(.interactive(), data, text1, text2, fn = "quickcode_compare")
  .check_compare_reserved_names(arg_list)

  save_loc <- .snapshot_dir_setup(snapshot_dir, original_name)
  n_rows <- if (is.null(data)) length(text1) else nrow(data)
  .check_compare_context_args(pre1, post1, pre2, post2, n_rows)

  if (is.null(data)) {
    .check_quickcode_args(arg_list, missing)
    data <- text1
    comparison <- text2
  } else {
    data <- .compare_input_to_internal(data)
    comparison <- NULL
  }
  .check_quickcode_params(missing, advance_delay)
  has_notes <- notes || (is.data.frame(data) && "notes" %in% names(data))

  prep <- .prepare_app_data(
    data, arg_list, missing, has_comparison = TRUE, comparison,
    start, randomize, context, pre1, post1, pre2, post2
  )
  prepared_data <- prep$prepared_data
  factor_levels <- prep$factor_levels
  # Resumed data frames carry their variable in the columns, not in ..., so re-check here.
  .check_quickcode_levels(factor_levels)

  app_data <- list(
    data = prepared_data$data, original_data = prepared_data$original_data,
    start_val = prepared_data$start_val, context = prep$context,
    classifications = factor_levels, missing = missing,
    original_name = original_name, notes = has_notes,
    save_loc = save_loc, advance_delay = advance_delay
  )
  result <- .run_quickcode_comparison_app(app_data)
  message("\nYour data was returned to the R workspace.\n\n", .citation())
  result
}
