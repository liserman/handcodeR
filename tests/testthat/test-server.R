# Shiny server reactive tests via shiny::testServer(). All blocks skip_on_cran()
# because reactive timing can be flaky on minimal CRAN check environments.

# ============================================================================ #
# Categorial Server                                                            #
# ---------------------------------------------------------------------------- #
# Reactive tests for .categorial_server via shiny::testServer().               #
# ============================================================================ #

test_that("categorial server: initial counter equals start_val", {
  skip_on_cran()
  app_data <- make_app_data(mode = "categorial", n = 3, vars = list(cat1 = c("A", "B")))
  server_fn <- handcodeR:::.categorial_server(app_data)
  shiny::testServer(server_fn, {
    expect_equal(values$counter, 1L)
  })
})

test_that("categorial server: annotations initialised to empty strings", {
  skip_on_cran()
  app_data <- make_app_data(mode = "categorial", n = 3, vars = list(cat1 = c("A", "B")))
  server_fn <- handcodeR:::.categorial_server(app_data)
  shiny::testServer(server_fn, {
    expect_true(all(values$annotations$cat1 == ""))
  })
})

test_that("categorial server: next advances counter", {
  skip_on_cran()
  app_data <- make_app_data(mode = "categorial", n = 3, vars = list(cat1 = c("A", "B")))
  server_fn <- handcodeR:::.categorial_server(app_data)
  shiny::testServer(server_fn, {
    session$setInputs(`next` = 1)
    expect_equal(values$counter, 2L)
  })
})

test_that("categorial server: prev at row 1 stays at 1", {
  skip_on_cran()
  app_data <- make_app_data(mode = "categorial", n = 3, vars = list(cat1 = c("A", "B")))
  server_fn <- handcodeR:::.categorial_server(app_data)
  shiny::testServer(server_fn, {
    session$setInputs(prev = 1)
    expect_equal(values$counter, 1L)
  })
})

test_that("categorial server: next at last row stays at N", {
  skip_on_cran()
  app_data <- make_app_data(
    mode = "categorial", n = 3, vars = list(cat1 = c("A", "B")),
    start_val = 3L
  )
  server_fn <- handcodeR:::.categorial_server(app_data)
  shiny::testServer(server_fn, {
    session$setInputs(`next` = 1)
    expect_equal(values$counter, 3L)
  })
})

test_that("categorial server: prev after next returns to row 1", {
  skip_on_cran()
  app_data <- make_app_data(mode = "categorial", n = 3, vars = list(cat1 = c("A", "B")))
  server_fn <- handcodeR:::.categorial_server(app_data)
  shiny::testServer(server_fn, {
    session$setInputs(`next` = 1)
    session$setInputs(prev = 1)
    expect_equal(values$counter, 1L)
  })
})

test_that("categorial server: radio input writes to annotations", {
  skip_on_cran()
  app_data <- make_app_data(mode = "categorial", n = 3, vars = list(cat1 = c("A", "B")))
  server_fn <- handcodeR:::.categorial_server(app_data)
  shiny::testServer(server_fn, {
    # Simulate user clicking "A" for cat1 on row 1
    session$setInputs(class_cat1 = "A")
    # Navigate to flush the save_current handler
    session$setInputs(`next` = 1)
    expect_equal(values$annotations$cat1[1], "A")
  })
})

test_that("categorial server: classification panels render nothing without variables", {
  skip_on_cran()
  app_data <- make_app_data(mode = "categorial", n = 3, vars = list(cat1 = c("A", "B")))
  app_data$classifications <- list()
  server_fn <- handcodeR:::.categorial_server(app_data)
  shiny::testServer(server_fn, {
    html <- paste(unlist(output$classification_panels), collapse = "")
    expect_false(grepl("classification-card", html, fixed = TRUE))
  })
})

test_that("categorial server: panel headings are numbered when keyboard_shortcuts = TRUE", {
  skip_on_cran()
  app_data <- make_app_data(
    mode = "categorial", n = 3,
    vars = list(cat1 = c("A", "B"), cat2 = c("X", "Y"))
  )
  app_data$keyboard_shortcuts <- TRUE
  server_fn <- handcodeR:::.categorial_server(app_data)
  shiny::testServer(server_fn, {
    html <- output$classification_panels$html
    expect_true(grepl("1. cat1", html, fixed = TRUE))
    expect_true(grepl("2. cat2", html, fixed = TRUE))
  })
})

test_that("categorial server: panel headings are plain when keyboard_shortcuts = FALSE", {
  skip_on_cran()
  app_data <- make_app_data(mode = "categorial", n = 3, vars = list(cat1 = c("A", "B")))
  server_fn <- handcodeR:::.categorial_server(app_data)
  shiny::testServer(server_fn, {
    html <- output$classification_panels$html
    expect_true(grepl("<h5>cat1</h5>", html, fixed = TRUE))
    expect_false(grepl("1. cat1", html, fixed = TRUE))
  })
})

test_that("categorial server: progress_text renders row info", {
  skip_on_cran()
  app_data <- make_app_data(mode = "categorial", n = 3, vars = list(cat1 = c("A", "B")))
  server_fn <- handcodeR:::.categorial_server(app_data)
  shiny::testServer(server_fn, {
    expect_true(grepl("Row 1 of 3", output$progress_text))
  })
})

# ============================================================================ #
# Quickcode Server                                                             #
# ---------------------------------------------------------------------------- #
# Reactive tests for .quickcode_server via shiny::testServer().                #
# ============================================================================ #

test_that("quickcode server: initial counter equals start_val", {
  skip_on_cran()
  app_data <- make_app_data(mode = "quickcode", n = 3, vars = list(lr = c("L", "R")))
  server_fn <- handcodeR:::.quickcode_server(app_data)
  shiny::testServer(server_fn, {
    expect_equal(values$counter, 1L)
  })
})

test_that("quickcode server: first level button writes first level to annotations", {
  skip_on_cran()
  app_data <- make_app_data(mode = "quickcode", n = 3, vars = list(lr = c("L", "R")))
  server_fn <- handcodeR:::.quickcode_server(app_data)
  shiny::testServer(server_fn, {
    session$setInputs(btn_lr_1 = 1)
    expect_equal(values$annotations$lr[1], "L")
  })
})

test_that("quickcode server: second level button writes second level to annotations", {
  skip_on_cran()
  app_data <- make_app_data(mode = "quickcode", n = 3, vars = list(lr = c("L", "R")))
  server_fn <- handcodeR:::.quickcode_server(app_data)
  shiny::testServer(server_fn, {
    session$setInputs(btn_lr_2 = 1)
    expect_equal(values$annotations$lr[1], "R")
  })
})

test_that("quickcode server: missing button click writes missing sentinel to annotations", {
  skip_on_cran()
  app_data <- make_app_data(mode = "quickcode", n = 3, vars = list(lr = c("L", "R")))
  server_fn <- handcodeR:::.quickcode_server(app_data)
  shiny::testServer(server_fn, {
    session$setInputs(btn_lr_missing = 1)
    expect_equal(values$annotations$lr[1], "_Not applicable_")
  })
})

test_that("quickcode server: next advances counter", {
  skip_on_cran()
  app_data <- make_app_data(mode = "quickcode", n = 3, vars = list(lr = c("L", "R")))
  server_fn <- handcodeR:::.quickcode_server(app_data)
  shiny::testServer(server_fn, {
    session$setInputs(`next` = 1)
    expect_equal(values$counter, 2L)
  })
})

test_that("quickcode server: level choice is kept per row across navigation", {
  skip_on_cran()
  app_data <- make_app_data(mode = "quickcode", n = 3, vars = list(lr = c("L", "R")))
  server_fn <- handcodeR:::.quickcode_server(app_data)
  shiny::testServer(server_fn, {
    session$setInputs(btn_lr_2 = 1)
    session$setInputs(`next` = 1)
    session$setInputs(btn_lr_1 = 1)
    expect_equal(values$annotations$lr, c("R", "L", ""))
  })
})

test_that("quickcode server: panel marks the missing button selected for a missing-coded row", {
  skip_on_cran()
  app_data <- make_app_data(mode = "quickcode", n = 3, vars = list(lr = c("L", "R")))
  app_data$data$lr[1] <- "_Not applicable_"
  server_fn <- handcodeR:::.quickcode_server(app_data)
  shiny::testServer(server_fn, {
    html <- output$quickcode_panel$html
    expect_true(grepl("id=\"btn_lr_missing\"", html, fixed = TRUE))
    expect_true(grepl("missing-button selected", html, fixed = TRUE))
  })
})

test_that("quickcode server: panel leaves the missing button unselected for an uncoded row", {
  skip_on_cran()
  app_data <- make_app_data(mode = "quickcode", n = 3, vars = list(lr = c("L", "R")))
  server_fn <- handcodeR:::.quickcode_server(app_data)
  shiny::testServer(server_fn, {
    html <- output$quickcode_panel$html
    expect_false(grepl("missing-button selected", html, fixed = TRUE))
  })
})

test_that("quickcode server: notes are stored per row and follow navigation when notes = TRUE", {
  skip_on_cran()
  app_data <- make_app_data(mode = "quickcode", n = 3, vars = list(lr = c("L", "R")), notes = TRUE)
  server_fn <- handcodeR:::.quickcode_server(app_data)
  shiny::testServer(server_fn, {
    session$setInputs(note_text = "first")
    session$setInputs(`next` = 1)        # save_current stores the note, refresh_ui updates the box
    expect_equal(values$notes[1], "first")
    expect_equal(values$counter, 2L)
  })
})

test_that("server values: notes are initialised from a resumed notes column", {
  skip_on_cran()
  app_data <- make_app_data(mode = "categorial", n = 3, vars = list(cat1 = c("A", "B")), notes = TRUE)
  app_data$data$notes <- c("n1", "", "n3")
  app_data$original_data$notes <- app_data$data$notes
  server_fn <- handcodeR:::.categorial_server(app_data)
  shiny::testServer(server_fn, {
    expect_equal(values$notes, c("n1", "", "n3"))
  })
})

test_that("common outputs: context_before renders the preceding text when context is on", {
  skip_on_cran()
  app_data <- make_app_data(
    mode = "categorial", n = 3, vars = list(cat1 = c("A", "B")),
    context = TRUE, start_val = 2L
  )
  server_fn <- handcodeR:::.categorial_server(app_data)
  shiny::testServer(server_fn, {
    html <- output$context_before$html
    expect_true(grepl("context-text", html, fixed = TRUE))
    expect_true(grepl("text1", html, fixed = TRUE))
  })
})

test_that("categorial server: notes are stored per row when notes = TRUE", {
  skip_on_cran()
  app_data <- make_app_data(mode = "categorial", n = 3, vars = list(cat1 = c("A", "B")), notes = TRUE)
  server_fn <- handcodeR:::.categorial_server(app_data)
  shiny::testServer(server_fn, {
    session$setInputs(note_text = "first")
    session$setInputs(`next` = 1)
    expect_equal(values$notes[1], "first")
  })
})

# ============================================================================ #
# Comparison Server                                                            #
# ---------------------------------------------------------------------------- #
# Reactive tests for .comparison_server via shiny::testServer().               #
# ============================================================================ #

test_that("comparison server: initial counter equals start_val", {
  skip_on_cran()
  app_data <- make_app_data(mode = "comparison", n = 3, vars = list(cat1 = c("A", "B")))
  server_fn <- handcodeR:::.comparison_server(app_data)
  shiny::testServer(server_fn, {
    expect_equal(values$counter, 1L)
  })
})

test_that("comparison server: comparison_text output renders the comparison column", {
  skip_on_cran()
  app_data <- make_app_data(mode = "comparison", n = 3, vars = list(cat1 = c("A", "B")))
  server_fn <- handcodeR:::.comparison_server(app_data)
  shiny::testServer(server_fn, {
    rendered <- output$comparison_text
    expect_true(any(grepl("comp1", as.character(rendered))))
  })
})

test_that("comparison server: FLEX context toggle updates show_context", {
  skip_on_cran()
  app_data <- make_app_data(
    mode = "comparison", n = 3, vars = list(cat1 = c("A", "B")),
    context = "FLEX"
  )
  server_fn <- handcodeR:::.comparison_server(app_data)
  shiny::testServer(server_fn, {
    session$setInputs(show_context_check = TRUE)
    expect_true(values$show_context)
    session$setInputs(show_context_check = FALSE)
    expect_false(values$show_context)
  })
})

test_that("comparison server: context_before_comparison renders the preceding comparison text", {
  skip_on_cran()
  app_data <- make_app_data(
    mode = "comparison", n = 3, vars = list(cat1 = c("A", "B")),
    context = TRUE, start_val = 2L
  )
  server_fn <- handcodeR:::.comparison_server(app_data)
  shiny::testServer(server_fn, {
    html <- output$context_before_comparison$html
    expect_true(grepl("context-text", html, fixed = TRUE))
    expect_true(grepl("comp1", html, fixed = TRUE))
  })
})

test_that("comparison server: snapshot uses text1/text2/pre1/post1/pre2/post2", {
  skip_on_cran()
  tmp_dir <- tempfile(); dir.create(tmp_dir); on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  app_data <- make_app_data(mode = "comparison", n = 3, vars = list(cat1 = c("A", "B")),
                            context = TRUE, save_loc = list(dir = tmp_dir, prefix = "cmp"))
  shiny::testServer(handcodeR:::.comparison_server(app_data), {
    session$setInputs(save_snapshot = 1)
  })
  env <- new.env()
  load(list.files(tmp_dir, full.names = TRUE), envir = env)
  df <- env[["cmp"]]
  expect_equal(names(df)[1:2], c("text1", "text2"))
  expect_true(all(c("pre1", "post1", "pre2", "post2") %in% names(df)))
  expect_false(any(c("texts", "comparison", "pre", "post", "pre_comparison",
                     "before_comparison") %in% names(df)))
})

# ============================================================================ #
# Shared Save Handlers                                                         #
# ---------------------------------------------------------------------------- #
# Snapshot, save-and-exit, and unexpected-close flows via testServer().        #
# ============================================================================ #

test_that("save handler: unexpected close returns annotated data to the R session", {
  skip_on_cran()
  # No snapshot dir: nothing is written to disk, but the work must still come back to the R session.
  captured <- list()
  local_mocked_bindings(
    stopApp = function(returnValue = invisible()) {
      captured[[length(captured) + 1L]] <<- returnValue
      invisible()
    },
    .package = "shiny"
  )
  app_data <- make_app_data(mode = "categorial", n = 2, vars = list(cat1 = c("A", "B")))
  server_fn <- handcodeR:::.categorial_server(app_data)
  shiny::testServer(server_fn, {
    session$close()
  })
  returned_dfs <- Filter(function(v) is.data.frame(v) && "cat1" %in% names(v), captured)
  expect_true(length(returned_dfs) >= 1L)
  expect_true("texts" %in% names(returned_dfs[[1]]))
})

test_that("save handler: Save and Exit returns annotated data exactly once", {
  skip_on_cran()
  captured <- list()
  local_mocked_bindings(
    stopApp = function(returnValue = invisible()) {
      captured[[length(captured) + 1L]] <<- returnValue
      invisible()
    },
    .package = "shiny"
  )
  # shinyjs::delay() waits for a browser round-trip that never comes in testServer();
  # run the delayed expression immediately instead.
  local_mocked_bindings(delay = function(ms, expr) expr, .package = "shinyjs")
  app_data <- make_app_data(mode = "categorial", n = 2, vars = list(cat1 = c("A", "B")))
  server_fn <- handcodeR:::.categorial_server(app_data)
  shiny::testServer(server_fn, {
    session$setInputs(class_cat1 = "A")
    session$setInputs(save_exit = 1)
    # intentional_close is now TRUE, so ending the session must not return the data a second time.
    session$close()
  })
  returned_dfs <- Filter(is.data.frame, captured)
  expect_equal(length(returned_dfs), 1L)
  expect_equal(as.character(returned_dfs[[1]]$cat1[1]), "A")
  expect_equal(names(returned_dfs[[1]])[1], "texts")
})

test_that("save handler: snapshot writes timestamped file when save_loc is set", {
  skip_on_cran()
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  save_loc <- list(dir = tmp_dir, prefix = "qs_test")
  app_data <- make_app_data(
    mode = "categorial", n = 2, vars = list(cat1 = c("A", "B")),
    save_loc = save_loc
  )
  server_fn <- handcodeR:::.categorial_server(app_data)
  shiny::testServer(server_fn, {
    session$setInputs(save_snapshot = 1)
  })
  qs_files <- list.files(tmp_dir, pattern = "_snapshot_[0-9]+\\.RData$")
  expect_equal(length(qs_files), 1L)
})

test_that("categorial server: snapshot keeps texts/pre/post (no compare renaming)", {
  skip_on_cran()
  tmp_dir <- tempfile(); dir.create(tmp_dir); on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  app_data <- make_app_data(mode = "categorial", n = 3, vars = list(cat1 = c("A", "B")),
                            context = TRUE, save_loc = list(dir = tmp_dir, prefix = "cat"))
  shiny::testServer(handcodeR:::.categorial_server(app_data), {
    session$setInputs(save_snapshot = 1)
  })
  env <- new.env()
  load(list.files(tmp_dir, full.names = TRUE), envir = env)
  df <- env[["cat"]]
  expect_equal(names(df)[1], "texts")
  expect_true(all(c("pre", "post") %in% names(df)))
  expect_false(any(c("text1", "pre1", "post1") %in% names(df)))
})

test_that("quickcode server: snapshot keeps texts/pre/post (no compare renaming)", {
  skip_on_cran()
  tmp_dir <- tempfile(); dir.create(tmp_dir); on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  app_data <- make_app_data(mode = "quickcode", n = 3, vars = list(lr = c("L", "R")),
                            context = TRUE, save_loc = list(dir = tmp_dir, prefix = "qc"))
  shiny::testServer(handcodeR:::.quickcode_server(app_data), {
    session$setInputs(save_snapshot = 1)
  })
  env <- new.env()
  load(list.files(tmp_dir, full.names = TRUE), envir = env)
  df <- env[["qc"]]
  expect_equal(names(df)[1], "texts")
  expect_true(all(c("pre", "post") %in% names(df)))
  expect_false(any(c("text1", "pre1", "post1") %in% names(df)))
})

test_that("comparison server: unexpected close returns data with new column names", {
  skip_on_cran()
  captured <- list()
  local_mocked_bindings(
    stopApp = function(returnValue = invisible()) {
      captured[[length(captured) + 1L]] <<- returnValue
      invisible()
    },
    .package = "shiny"
  )
  app_data <- make_app_data(mode = "comparison", n = 2, vars = list(cat1 = c("A", "B")))
  shiny::testServer(handcodeR:::.comparison_server(app_data), {
    session$setInputs(class_cat1 = "B")
    session$close()
  })
  returned_dfs <- Filter(function(v) is.data.frame(v) && "cat1" %in% names(v), captured)
  expect_true(length(returned_dfs) >= 1L)
  df <- returned_dfs[[1]]
  expect_equal(names(df)[1:2], c("text1", "text2"))
  expect_equal(as.character(df$cat1[1]), "B")
})

# ============================================================================ #
# Quickcode Comparison Server                                                  #
# ---------------------------------------------------------------------------- #
# Reactive tests for .quickcode_comparison_server via shiny::testServer().     #
# ============================================================================ #

test_that("quickcode_comparison server: initial counter equals start_val", {
  skip_on_cran()
  app_data <- make_app_data(mode = "quickcode_comparison", n = 3, vars = list(lr = c("L", "R")))
  server_fn <- handcodeR:::.quickcode_comparison_server(app_data)
  shiny::testServer(server_fn, {
    expect_equal(values$counter, 1L)
  })
})

test_that("quickcode_comparison server: first level button writes first level", {
  skip_on_cran()
  app_data <- make_app_data(mode = "quickcode_comparison", n = 3, vars = list(lr = c("L", "R")))
  server_fn <- handcodeR:::.quickcode_comparison_server(app_data)
  shiny::testServer(server_fn, {
    session$setInputs(btn_lr_1 = 1)
    expect_equal(values$annotations$lr[1], "L")
  })
})

test_that("quickcode_comparison server: comparison_text renders comparison column", {
  skip_on_cran()
  app_data <- make_app_data(mode = "quickcode_comparison", n = 3, vars = list(lr = c("L", "R")))
  server_fn <- handcodeR:::.quickcode_comparison_server(app_data)
  shiny::testServer(server_fn, {
    rendered <- output$comparison_text
    expect_true(any(grepl("comp1", as.character(rendered))))
  })
})

test_that("quickcode_comparison server: next advances counter", {
  skip_on_cran()
  app_data <- make_app_data(mode = "quickcode_comparison", n = 3, vars = list(lr = c("L", "R")))
  server_fn <- handcodeR:::.quickcode_comparison_server(app_data)
  shiny::testServer(server_fn, {
    session$setInputs(`next` = 1)
    expect_equal(values$counter, 2L)
  })
})

test_that("quickcode_comparison server: snapshot uses text1/text2/pre1/post1/pre2/post2", {
  skip_on_cran()
  tmp_dir <- tempfile(); dir.create(tmp_dir); on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  app_data <- make_app_data(mode = "quickcode_comparison", n = 3, vars = list(lr = c("L", "R")),
                            context = TRUE, save_loc = list(dir = tmp_dir, prefix = "cmp"))
  shiny::testServer(handcodeR:::.quickcode_comparison_server(app_data), {
    session$setInputs(save_snapshot = 1)
  })
  env <- new.env()
  load(list.files(tmp_dir, full.names = TRUE), envir = env)
  df <- env[["cmp"]]
  expect_equal(names(df)[1:2], c("text1", "text2"))
  expect_true(all(c("pre1", "post1", "pre2", "post2") %in% names(df)))
  expect_false(any(c("texts", "comparison", "pre", "post", "pre_comparison",
                     "before_comparison") %in% names(df)))
})
