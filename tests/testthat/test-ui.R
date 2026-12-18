# UI builder smoke tests and app launcher dispatch via mocked shiny::runApp().
# Launcher tests skip_on_cran() because they drive shiny::shinyApp().

# ============================================================================ #
# .build_app_shell                                                             #
# ---------------------------------------------------------------------------- #
# Structural tests for the shared fluidPage wrapper.                           #
# ============================================================================ #

test_that(".build_app_shell returns a shiny tag or tag list", {
  app_data <- make_app_data(mode = "categorial", n = 2, vars = list(cat1 = c("A", "B")))
  body <- shiny::div("body content")
  panels <- shiny::div("panels content")
  result <- handcodeR:::.build_app_shell(app_data, "Test Title", body, panels)
  expect_true(inherits(result, "shiny.tag") || inherits(result, "shiny.tag.list"))
})

test_that(".build_app_shell HTML contains prev and next buttons", {
  app_data <- make_app_data(mode = "categorial", n = 2, vars = list(cat1 = c("A", "B")))
  html <- paste(as.character(handcodeR:::.build_app_shell(app_data, "T", shiny::div(), shiny::div())), collapse = "")
  expect_true(grepl("id=\"prev\"", html, fixed = TRUE))
  expect_true(grepl("id=\"next\"", html, fixed = TRUE))
})

test_that(".build_app_shell HTML contains save_exit button", {
  app_data <- make_app_data(mode = "categorial", n = 2, vars = list(cat1 = c("A", "B")))
  html <- paste(as.character(handcodeR:::.build_app_shell(app_data, "T", shiny::div(), shiny::div())), collapse = "")
  expect_true(grepl("id=\"save_exit\"", html, fixed = TRUE))
})

test_that(".build_app_shell HTML contains save_snapshot button when save_loc is set", {
  save_loc <- list(dir = tempdir(), prefix = "p")
  app_data <- make_app_data(
    mode = "categorial", n = 2, vars = list(cat1 = c("A", "B")),
    save_loc = save_loc
  )
  html <- paste(as.character(handcodeR:::.build_app_shell(app_data, "T", shiny::div(), shiny::div())), collapse = "")
  expect_true(grepl("id=\"save_snapshot\"", html, fixed = TRUE))
})

test_that(".build_app_shell HTML omits save_snapshot button when save_loc is NULL", {
  app_data <- make_app_data(
    mode = "categorial", n = 2, vars = list(cat1 = c("A", "B")),
    save_loc = NULL
  )
  html <- paste(as.character(handcodeR:::.build_app_shell(app_data, "T", shiny::div(), shiny::div())), collapse = "")
  expect_false(grepl("id=\"save_snapshot\"", html, fixed = TRUE))
})

test_that(".build_app_shell HTML contains the notes textarea when notes = TRUE", {
  app_data <- make_app_data(mode = "categorial", n = 2, vars = list(cat1 = c("A", "B")), notes = TRUE)
  html <- paste(as.character(handcodeR:::.build_app_shell(app_data, "T", shiny::div(), shiny::div())), collapse = "")
  expect_true(grepl("id=\"note_text\"", html, fixed = TRUE))
  expect_true(grepl("Add a note for this entry...", html, fixed = TRUE))
})

test_that(".build_app_shell HTML omits the notes textarea when notes = FALSE", {
  app_data <- make_app_data(mode = "categorial", n = 2, vars = list(cat1 = c("A", "B")), notes = FALSE)
  html <- paste(as.character(handcodeR:::.build_app_shell(app_data, "T", shiny::div(), shiny::div())), collapse = "")
  expect_false(grepl("id=\"note_text\"", html, fixed = TRUE))
})

test_that(".build_app_shell embeds the supplied title", {
  app_data <- make_app_data(mode = "categorial", n = 2, vars = list(cat1 = c("A", "B")))
  html <- as.character(handcodeR:::.build_app_shell(app_data, "My Custom Title", shiny::div(), shiny::div()))
  expect_true(grepl("My Custom Title", html, fixed = TRUE))
})

# ============================================================================ #
# .build_categorial_ui                                                         #
# ---------------------------------------------------------------------------- #
# Smoke tests for categorial annotation UI output.                             #
# ============================================================================ #

test_that(".build_categorial_ui returns a shiny tag or tag list", {
  app_data <- make_app_data(mode = "categorial", n = 2, vars = list(cat1 = c("A", "B")))
  result <- handcodeR:::.build_categorial_ui(app_data)
  expect_true(inherits(result, "shiny.tag") || inherits(result, "shiny.tag.list"))
})

test_that(".build_categorial_ui HTML contains handcodeR title", {
  app_data <- make_app_data(mode = "categorial", n = 2, vars = list(cat1 = c("A", "B")))
  html <- paste(as.character(handcodeR:::.build_categorial_ui(app_data)), collapse = "")
  expect_true(grepl("<h2>handcodeR</h2>", html, fixed = TRUE))
})

test_that(".build_categorial_ui embeds the numeric key script when keyboard_shortcuts = TRUE", {
  app_data <- make_app_data(mode = "categorial", n = 2, vars = list(cat1 = c("A", "B")))
  app_data$keyboard_shortcuts <- TRUE
  html <- paste(as.character(handcodeR:::.build_categorial_ui(app_data)), collapse = "")
  expect_true(grepl("numericVars", html, fixed = TRUE))
})

test_that(".build_categorial_ui omits the numeric key script when keyboard_shortcuts = FALSE", {
  app_data <- make_app_data(mode = "categorial", n = 2, vars = list(cat1 = c("A", "B")))
  html <- paste(as.character(handcodeR:::.build_categorial_ui(app_data)), collapse = "")
  expect_false(grepl("numericVars", html, fixed = TRUE))
})

# ============================================================================ #
# .build_quickcode_ui                                                          #
# ---------------------------------------------------------------------------- #
# Smoke tests for quickcode annotation UI output.                              #
# ============================================================================ #

test_that(".build_quickcode_ui returns a shiny tag or tag list", {
  app_data <- make_app_data(mode = "quickcode", n = 2, vars = list(lr = c("L", "R")))
  result <- handcodeR:::.build_quickcode_ui(app_data)
  expect_true(inherits(result, "shiny.tag") || inherits(result, "shiny.tag.list"))
})

test_that(".build_quickcode_ui HTML contains quickcodeR title and quickcode panel", {
  app_data <- make_app_data(mode = "quickcode", n = 2, vars = list(lr = c("L", "R")))
  html <- paste(as.character(handcodeR:::.build_quickcode_ui(app_data)), collapse = "")
  expect_true(grepl("<h2>quickcodeR</h2>", html, fixed = TRUE))
  expect_true(grepl("id=\"quickcode_panel\"", html, fixed = TRUE))
})

test_that(".build_quickcode_grid renders one button per level with numpad keys", {
  app_data <- make_app_data(mode = "quickcode", n = 2, vars = list(v = letters[1:6]))
  html <- as.character(handcodeR:::.build_quickcode_grid(app_data, "v", "c"))
  for (i in 1:6) expect_true(grepl(sprintf("id=\"btn_v_%d\"", i), html, fixed = TRUE))
  # current value is marked selected
  expect_true(grepl("qc-button selected", html, fixed = TRUE))
  # 6 levels -> two rows of three, top row keys 4-5-6
  expect_equal(lengths(regmatches(html, gregexpr("quickcode-row", html))), 2L)
})

# ============================================================================ #
# .build_comparison_ui                                                         #
# ---------------------------------------------------------------------------- #
# Smoke tests for comparison annotation UI output.                             #
# ============================================================================ #

test_that(".build_comparison_ui returns a shiny tag or tag list", {
  app_data <- make_app_data(mode = "comparison", n = 2, vars = list(cat1 = c("A", "B")))
  result <- handcodeR:::.build_comparison_ui(app_data)
  expect_true(inherits(result, "shiny.tag") || inherits(result, "shiny.tag.list"))
})

test_that(".build_comparison_ui HTML contains Text 1 and Text 2 labels", {
  app_data <- make_app_data(mode = "comparison", n = 2, vars = list(cat1 = c("A", "B")))
  html <- paste(as.character(handcodeR:::.build_comparison_ui(app_data)), collapse = "")
  expect_true(grepl("Text 1", html, fixed = TRUE))
  expect_true(grepl("Text 2", html, fixed = TRUE))
})

test_that(".build_comparison_ui HTML contains comparison-col CSS class", {
  app_data <- make_app_data(mode = "comparison", n = 2, vars = list(cat1 = c("A", "B")))
  html <- paste(as.character(handcodeR:::.build_comparison_ui(app_data)), collapse = "")
  expect_true(grepl("comparison-col", html, fixed = TRUE))
})

test_that(".build_comparison_ui embeds the numeric key script when keyboard_shortcuts = TRUE", {
  app_data <- make_app_data(mode = "comparison", n = 2, vars = list(cat1 = c("A", "B")))
  app_data$keyboard_shortcuts <- TRUE
  html <- paste(as.character(handcodeR:::.build_comparison_ui(app_data)), collapse = "")
  expect_true(grepl("numericVars", html, fixed = TRUE))
})

test_that(".build_comparison_ui omits the numeric key script when keyboard_shortcuts = FALSE", {
  app_data <- make_app_data(mode = "comparison", n = 2, vars = list(cat1 = c("A", "B")))
  html <- paste(as.character(handcodeR:::.build_comparison_ui(app_data)), collapse = "")
  expect_false(grepl("numericVars", html, fixed = TRUE))
})

# ============================================================================ #
# App Launcher Dispatch                                                        #
# ---------------------------------------------------------------------------- #
# Verifies each .run_*_app() calls shiny::runApp() exactly once.               #
# ============================================================================ #

test_that(".run_categorial_app calls shiny::runApp once", {
  skip_on_cran()
  app_data <- make_app_data(mode = "categorial", n = 2, vars = list(cat1 = c("A", "B")))
  called <- 0L
  local_mocked_bindings(runApp = function(...) {
    called <<- called + 1L
    invisible(NULL)
  }, .package = "shiny")
  handcodeR:::.run_categorial_app(app_data)
  expect_equal(called, 1L)
})

test_that(".run_quickcode_app calls shiny::runApp once", {
  skip_on_cran()
  app_data <- make_app_data(mode = "quickcode", n = 2, vars = list(lr = c("L", "R")))
  called <- 0L
  local_mocked_bindings(runApp = function(...) {
    called <<- called + 1L
    invisible(NULL)
  }, .package = "shiny")
  handcodeR:::.run_quickcode_app(app_data)
  expect_equal(called, 1L)
})

test_that(".run_comparison_app calls shiny::runApp once", {
  skip_on_cran()
  app_data <- make_app_data(mode = "comparison", n = 2, vars = list(cat1 = c("A", "B")))
  called <- 0L
  local_mocked_bindings(runApp = function(...) {
    called <<- called + 1L
    invisible(NULL)
  }, .package = "shiny")
  handcodeR:::.run_comparison_app(app_data)
  expect_equal(called, 1L)
})

# ============================================================================ #
# .build_cat_keyboard_script                                                   #
# ---------------------------------------------------------------------------- #
# Generates JavaScript for numeric keyboard shortcuts in categorial mode.      #
# ============================================================================ #

test_that(".build_cat_keyboard_script returns a character string", {
  app_data <- make_app_data(mode = "categorial", n = 2, vars = list(cat1 = c("A", "B")))
  result <- handcodeR:::.build_cat_keyboard_script(app_data)
  expect_true(is.character(result) && length(result) == 1L)
})

test_that(".build_cat_keyboard_script always includes Space/Enter handlers", {
  app_data <- make_app_data(mode = "categorial", n = 2, vars = list(cat1 = c("A", "B")))
  result <- handcodeR:::.build_cat_keyboard_script(app_data)
  expect_true(grepl("prev", result, fixed = TRUE))
  expect_true(grepl("next", result, fixed = TRUE))
})

test_that(".build_cat_keyboard_script includes keydown numeric handler", {
  app_data <- make_app_data(mode = "categorial", n = 2, vars = list(cat1 = c("A", "B")))
  result <- handcodeR:::.build_cat_keyboard_script(app_data)
  expect_true(grepl("keydown", result, fixed = TRUE))
  expect_true(grepl("numericVars", result, fixed = TRUE))
})

test_that(".build_cat_keyboard_script embeds variable names in JS array", {
  app_data <- make_app_data(
    mode = "categorial", n = 2,
    vars = list(cat1 = c("A", "B"), cat2 = c("X", "Y"))
  )
  result <- handcodeR:::.build_cat_keyboard_script(app_data)
  expect_true(grepl("cat1", result, fixed = TRUE))
  expect_true(grepl("cat2", result, fixed = TRUE))
})

test_that(".build_cat_keyboard_script embeds raw variable name in CSS selector string", {
  app_data <- make_app_data(
    mode = "categorial", n = 2,
    vars = list(`var name` = c("A", "B"))
  )
  result <- handcodeR:::.build_cat_keyboard_script(app_data)
  expect_true(grepl("var name", result, fixed = TRUE))
})

# ============================================================================ #
# .build_quickcode_keyboard_script                                             #
# ---------------------------------------------------------------------------- #
# Maps numpad keys to button ids and schedules auto-advance.                   #
# ============================================================================ #

test_that(".build_quickcode_keyboard_script returns a character string", {
  app_data <- make_app_data(mode = "quickcode", n = 2, vars = list(lr = c("L", "R")))
  result <- handcodeR:::.build_quickcode_keyboard_script(app_data)
  expect_true(is.character(result) && length(result) == 1L)
})

test_that(".build_quickcode_keyboard_script maps keys to level and missing buttons", {
  app_data <- make_app_data(mode = "quickcode", n = 2, vars = list(lr = c("L", "R")))
  result <- handcodeR:::.build_quickcode_keyboard_script(app_data)
  expect_true(grepl("'1': 'btn_lr_1'", result, fixed = TRUE))
  expect_true(grepl("'2': 'btn_lr_2'", result, fixed = TRUE))
  expect_true(grepl("'0': 'btn_lr_missing'", result, fixed = TRUE))
})

test_that(".build_quickcode_keyboard_script embeds advance_delay in milliseconds", {
  app_data <- make_app_data(mode = "quickcode", n = 2, vars = list(lr = c("L", "R")))
  app_data$advance_delay <- 0.7
  expect_true(grepl("qcDelay = 700;", handcodeR:::.build_quickcode_keyboard_script(app_data), fixed = TRUE))
  app_data$advance_delay <- 0
  expect_true(grepl("qcDelay = 0;", handcodeR:::.build_quickcode_keyboard_script(app_data), fixed = TRUE))
})

test_that(".build_quickcode_keyboard_script keeps Space/Enter navigation", {
  app_data <- make_app_data(mode = "quickcode", n = 2, vars = list(lr = c("L", "R")))
  result <- handcodeR:::.build_quickcode_keyboard_script(app_data)
  expect_true(grepl("#prev", result, fixed = TRUE))
  expect_true(grepl("#next", result, fixed = TRUE))
})

test_that(".build_quickcode_keyboard_script sanitizes special chars in button IDs", {
  app_data <- make_app_data(mode = "quickcode", n = 2, vars = list(`var name` = c("L", "R")))
  result <- handcodeR:::.build_quickcode_keyboard_script(app_data)
  expect_true(grepl("btn_var_name_1", result, fixed = TRUE))
})

# ============================================================================ #
# .build_quickcode_comparison_ui                                               #
# ---------------------------------------------------------------------------- #
# Smoke tests for quickcode-comparison annotation UI output.                   #
# ============================================================================ #

test_that(".build_quickcode_comparison_ui returns a shiny tag or tag list", {
  app_data <- make_app_data(mode = "quickcode_comparison", n = 2, vars = list(lr = c("L", "R")))
  result <- handcodeR:::.build_quickcode_comparison_ui(app_data)
  expect_true(inherits(result, "shiny.tag") || inherits(result, "shiny.tag.list"))
})

test_that(".build_quickcode_comparison_ui HTML contains quickcodeR title and comparison column", {
  app_data <- make_app_data(mode = "quickcode_comparison", n = 2, vars = list(lr = c("L", "R")))
  html <- paste(as.character(handcodeR:::.build_quickcode_comparison_ui(app_data)), collapse = "")
  expect_true(grepl("<h2>quickcodeR</h2>", html, fixed = TRUE))
  expect_true(grepl("comparison-col", html, fixed = TRUE))
})

test_that(".build_quickcode_comparison_ui HTML contains Text 1 and Text 2 labels", {
  app_data <- make_app_data(mode = "quickcode_comparison", n = 2, vars = list(lr = c("L", "R")))
  html <- paste(as.character(handcodeR:::.build_quickcode_comparison_ui(app_data)), collapse = "")
  expect_true(grepl("Text 1", html, fixed = TRUE))
  expect_true(grepl("Text 2", html, fixed = TRUE))
})

test_that(".run_quickcode_comparison_app calls shiny::runApp once", {
  skip_on_cran()
  app_data <- make_app_data(mode = "quickcode_comparison", n = 2, vars = list(lr = c("L", "R")))
  called <- 0L
  local_mocked_bindings(
    runApp = function(...) {
      called <<- called + 1L
      invisible(NULL)
    },
    .package = "shiny"
  )
  handcodeR:::.run_quickcode_comparison_app(app_data)
  expect_equal(called, 1L)
})
