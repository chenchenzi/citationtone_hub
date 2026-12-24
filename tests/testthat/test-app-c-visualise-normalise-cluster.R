# Part C in the Visualise, Normalise and Cluster tabs: the token and f0 menus
# default to the Start page's columns (D8), a pick of the user's own is kept,
# a note shows when the chosen f0 is not the screened column, data_version
# clears the tab's results, and Visualise's R code repeats the Start steps.

# global.R's definitions and the three modules, with shiny's and ggplot2's
# exports in reach, as in the running app.
cvnc_env <- function() {
  app <- system.file("app", package = "shinytone")
  skip_if(!nzchar(app), "app not found")
  pkgs <- new.env(parent = globalenv())
  for (p in c("shiny", "ggplot2"))
    for (nm in getNamespaceExports(p)) assign(nm, getExportedValue(p, nm), envir = pkgs)
  env <- new.env(parent = pkgs)
  defs <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("<-")),
                 as.list(parse(file.path(app, "global.R"), keep.source = FALSE, encoding = "UTF-8")))
  for (e in defs) eval(e, env)
  for (f in c("visualise_ui.R", "normalise_ui.R", "cluster_ui.R"))
    sys.source(file.path(app, "ui", f), env, keep.source = FALSE)
  env
}

# A module's body bound to its extra arguments, for shiny::testServer().
cvnc_bind <- function(env, name, ...) {
  bound <- function(input, output, session) NULL
  body(bound) <- body(env[[name]])
  environment(bound) <- list2env(list(...), parent = env)
  bound
}

# The value a rendered selectInput selects.
cvnc_selected <- function(ui, id) {
  html <- paste(as.character(ui$html), collapse = " ")
  sel <- regmatches(html, regexpr(sprintf('(?s)<select id="%s"[^>]*>.*?</select>', id), html, perl = TRUE))
  if (!length(sel)) return(NA_character_)
  opt <- regmatches(sel, regexpr('<option value="[^"]*" selected>', sel))
  if (!length(opt)) return(NA_character_)
  sub('<option value="([^"]*)" selected>', "\\1", opt)
}
cvnc_text <- function(ui) paste(as.character(ui$html), collapse = " ")
# The R code a "Show R code" panel shows, as lines.
cvnc_code <- function(ui) {
  html <- paste(as.character(ui$html), collapse = "")
  code <- regmatches(html, regexpr("(?s)<code>.*</code>", html, perl = TRUE))
  code <- sub("^<code>", "", sub("</code>$", "", code))
  for (p in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&#39;", "'"),
                 c("&amp;", "&"))) code <- gsub(p[1], p[2], code, fixed = TRUE)
  strsplit(code, "\n", fixed = TRUE)[[1]]
}

# Long-format f0 with three Hz columns: f0 (3 rows without f0), f0_corrected
# and f0_alt (every row has f0). Two tones, a level and a rising one.
cvnc_data <- function(n_tok = 12) {
  set.seed(1)
  d <- do.call(rbind, lapply(seq_len(n_tok), function(i) {
    t    <- seq(0, 0.09, by = 0.01)
    tone <- c("T1", "T2")[(i %% 2) + 1]
    f0   <- (if (tone == "T1") 200 + 0 * t else 170 + 500 * t) + stats::rnorm(10, sd = 1)
    data.frame(token = sprintf("tok%02d", i), item = sprintf("w%02d", i), time = t,
               f0 = f0, f0_corrected = f0 + 1, f0_alt = f0 + 2,
               speaker = if (i <= n_tok / 2) "S1" else "S2", tone = tone,
               stringsAsFactors = FALSE)
  }))
  d$f0[c(1, 11, 25)] <- NA
  d
}

rv <- function(x = NULL) shiny::reactiveVal(x)

test_that("the token and f0 menus default to the Start page's columns", {
  env <- cvnc_env()
  d   <- cvnc_data()
  sc  <- rv(NULL)                                   # before the Start columns are known
  norm <- cvnc_bind(env, "normalised_ui", dataset = rv(d), normalised_data = rv(),
                    curated_data = NULL, curated_norm_data = NULL, start_cols = sc)
  shiny::testServer(norm, {
    expect_identical(cvnc_selected(output$ui_normalise, "norm_f0_var"), "f0")
    sc(list(token = "item", time = "time", f0 = "f0_corrected"))
    session$flushReact()
    expect_identical(cvnc_selected(output$ui_normalise, "norm_f0_var"), "f0_corrected")
    expect_identical(cvnc_selected(output$norm_time_landmark_ui, "norm_time_token_var"), "item")
    # A Start column the data does not have: the usual guess
    sc(list(token = "speaker_id", time = "time", f0 = "pitch"))
    session$flushReact()
    expect_identical(cvnc_selected(output$ui_normalise, "norm_f0_var"), "f0")
    expect_identical(cvnc_selected(output$norm_time_landmark_ui, "norm_time_token_var"), "token")
  })

  sc <- rv(list(token = "item", time = "time", f0 = "f0_corrected"))
  vis <- cvnc_bind(env, "visualise_ui", dataset = rv(d), normalised_data = rv(),
                   curated_norm_data = NULL, start_cols = sc)
  shiny::testServer(vis, {
    ui <- output$ui_visualise
    expect_identical(cvnc_selected(ui, "y_var"), "f0_corrected")
    expect_identical(cvnc_selected(ui, "x_var"), "time")           # time: as before
    # The Start page now screens f0_alt: the untouched menu follows
    sc(list(token = "item", time = "time", f0 = "f0_alt"))
    session$flushReact()
    expect_identical(cvnc_selected(output$ui_visualise, "y_var"), "f0_alt")
  })

  cl <- cvnc_bind(env, "cluster_ui", dataset = rv(d), normalised_data = rv(),
                  curated_data = NULL, cluster_data = rv(), start_cols = sc)
  shiny::testServer(cl, {
    ui <- output$ui_cluster
    expect_identical(cvnc_selected(ui, "cluster_token_var"), "item")
    expect_identical(cvnc_selected(ui, "cluster_f0_var"), "f0_alt")
    expect_identical(cvnc_selected(ui, "cluster_time_var"), "time")
  })

  # Normalised columns keep their priority over the screened column, except
  # in Normalise, which takes Hz.
  dn <- d
  dn$f0_st <- 12 * log2(dn$f0_corrected / 190)
  sc <- rv(list(token = "token", time = "time", f0 = "f0_corrected"))
  vis <- cvnc_bind(env, "visualise_ui", dataset = rv(dn), normalised_data = rv(),
                   curated_norm_data = NULL, start_cols = sc)
  shiny::testServer(vis, expect_identical(cvnc_selected(output$ui_visualise, "y_var"), "f0_st"))
  cl <- cvnc_bind(env, "cluster_ui", dataset = rv(dn), normalised_data = rv(),
                  curated_data = NULL, cluster_data = rv(), start_cols = sc)
  shiny::testServer(cl, expect_identical(cvnc_selected(output$ui_cluster, "cluster_f0_var"), "f0_st"))
  norm <- cvnc_bind(env, "normalised_ui", dataset = rv(dn), normalised_data = rv(),
                    curated_data = NULL, curated_norm_data = NULL, start_cols = sc)
  shiny::testServer(norm,
    expect_identical(cvnc_selected(output$ui_normalise, "norm_f0_var"), "f0_corrected"))
})

test_that("the modules still run when the Start-page arguments are left out", {
  env <- cvnc_env()
  d   <- cvnc_data()
  vis <- cvnc_bind(env, "visualise_ui", dataset = rv(d), normalised_data = rv(),
                   curated_norm_data = NULL)
  shiny::testServer(vis, {
    expect_identical(cvnc_selected(output$ui_visualise, "y_var"), "f0")
    session$setInputs(y_var = "f0")
    expect_null(output$vis_f0_note)
  })
  cl <- cvnc_bind(env, "cluster_ui", dataset = rv(d), normalised_data = rv(),
                  curated_data = NULL, cluster_data = rv())
  shiny::testServer(cl, {
    expect_identical(cvnc_selected(output$ui_cluster, "cluster_token_var"), "token")
    expect_identical(cvnc_selected(output$ui_cluster, "cluster_f0_var"), "f0")
  })
  norm <- cvnc_bind(env, "normalised_ui", dataset = rv(d), normalised_data = rv(),
                    curated_data = NULL, curated_norm_data = NULL)
  shiny::testServer(norm, expect_identical(cvnc_selected(output$ui_normalise, "norm_f0_var"), "f0"))
})

test_that("a pick of the user's own is kept when the Start columns change", {
  env <- cvnc_env()
  d   <- cvnc_data()
  sc  <- rv(list(token = "token", time = "time", f0 = "f0_corrected"))

  norm <- cvnc_bind(env, "normalised_ui", dataset = rv(d), normalised_data = rv(),
                    curated_data = NULL, curated_norm_data = NULL, start_cols = sc)
  shiny::testServer(norm, {
    expect_identical(cvnc_selected(output$ui_normalise, "norm_f0_var"), "f0_corrected")
    session$setInputs(norm_f0_var = "f0")             # the user's own pick
    expect_match(cvnc_text(output$norm_f0_note),
                 "f0 has 3 rows without f0. The Start page screens f0_corrected.", fixed = TRUE)
    sc(list(token = "token", time = "time", f0 = "f0_alt"))
    session$flushReact()
    expect_identical(cvnc_selected(output$ui_normalise, "norm_f0_var"), "f0")
    # Back on the default: the menu follows the Start page again
    session$setInputs(norm_f0_var = "f0_alt")
    expect_null(output$norm_f0_note)                   # the screened column
    sc(list(token = "token", time = "time", f0 = "f0_corrected"))
    session$flushReact()
    expect_identical(cvnc_selected(output$ui_normalise, "norm_f0_var"), "f0_corrected")
  })

  nd <- rv(NULL)
  vis <- cvnc_bind(env, "visualise_ui", dataset = rv(d), normalised_data = nd,
                   curated_norm_data = NULL, start_cols = sc)
  shiny::testServer(vis, {
    expect_identical(cvnc_selected(output$ui_visualise, "y_var"), "f0_corrected")
    session$setInputs(y_var = "f0")
    expect_match(cvnc_text(output$vis_f0_note), "f0 has 3 rows without f0.", fixed = TRUE)
    sc(list(token = "token", time = "time", f0 = "f0_alt"))
    session$flushReact()
    expect_identical(cvnc_selected(output$ui_visualise, "y_var"), "f0")
    # Another data source starts the menus on their defaults again
    dn <- d
    dn$f0_st <- 12 * log2(dn$f0_corrected / 190)
    nd(dn)
    session$setInputs(vis_data_source = "normalised")
    expect_identical(cvnc_selected(output$ui_visualise, "y_var"), "f0_st")
  })

  cl <- cvnc_bind(env, "cluster_ui", dataset = rv(d), normalised_data = rv(),
                  curated_data = NULL, cluster_data = rv(), start_cols = sc)
  shiny::testServer(cl, {
    ui <- output$ui_cluster
    expect_identical(cvnc_selected(ui, "cluster_f0_var"), "f0_alt")
    session$setInputs(cluster_f0_var = "f0")
    expect_match(cvnc_text(output$cluster_f0_note),
                 "f0 has 3 rows without f0. The Start page screens f0_alt.", fixed = TRUE)
    sc(list(token = "item", time = "time", f0 = "f0_corrected"))
    session$flushReact()
    ui <- output$ui_cluster
    expect_identical(cvnc_selected(ui, "cluster_f0_var"), "f0")         # kept
    expect_identical(cvnc_selected(ui, "cluster_token_var"), "item")     # untouched: follows
  })
})

test_that("a data_version bump clears Normalise's table and Cluster's results", {
  env <- cvnc_env()
  d   <- cvnc_data(n_tok = 16)
  sc  <- rv(list(token = "token", time = "time", f0 = "f0_corrected"))
  dv  <- rv(0L)

  norm <- cvnc_bind(env, "normalised_ui", dataset = rv(d), normalised_data = rv(),
                    curated_data = NULL, curated_norm_data = NULL,
                    start_cols = sc, data_version = dv)
  shiny::testServer(norm, {
    session$setInputs(norm_f0_var = "f0_corrected", norm_speaker_var = "speaker",
                      norm_tone_var = "tone", mean_calc_method = "simple",
                      normalisation_method = "semitone", sd_correction = TRUE,
                      norm_time_set = "__none__")
    session$setInputs(normalise_button = 1)
    expect_true("f0_st" %in% names(norm_display()))
    dv(1L)
    session$flushReact()
    expect_null(norm_display())
    # A new upload still clears it
    session$setInputs(normalise_button = 2)
    expect_false(is.null(norm_display()))
    session$setInputs(uploadfile = list(name = "new.csv", datapath = "new.csv"))
    expect_null(norm_display())
  })
  # Without data_version, an upload clears it as before
  norm <- cvnc_bind(env, "normalised_ui", dataset = rv(d), normalised_data = rv(),
                    curated_data = NULL, curated_norm_data = NULL)
  shiny::testServer(norm, {
    session$setInputs(norm_f0_var = "f0_corrected", norm_speaker_var = "speaker",
                      norm_tone_var = "tone", mean_calc_method = "simple",
                      normalisation_method = "semitone", norm_time_set = "__none__")
    session$setInputs(normalise_button = 1)
    expect_false(is.null(norm_display()))
    session$setInputs(uploadfile = list(name = "new.csv", datapath = "new.csv"))
    expect_null(norm_display())
  })

  dv <- rv(0L)
  cl <- cvnc_bind(env, "cluster_ui", dataset = rv(d), normalised_data = rv(),
                  curated_data = NULL, cluster_data = rv(),
                  start_cols = sc, data_version = dv)
  shiny::testServer(cl, {
    session$setInputs(cluster_dataset = "uploaded", cluster_token_var = "token",
                      cluster_f0_var = "f0_corrected", cluster_time_var = "time",
                      cluster_speaker_var = "speaker", cluster_tone_var = "__none__",
                      cluster_features = "points", cluster_degree = 4, cluster_npoints = 10,
                      cluster_register = "level", cluster_method = "kmeans",
                      cluster_linkage = "ward.D2", cluster_kmode = "manual", cluster_k = 2,
                      cluster_kmax = 4)
    session$setInputs(cluster_run = 1)
    expect_identical(cl_trigger(), 1)
    expect_identical(cl_run()$k, 2L)
    dv(1L)
    session$flushReact()
    expect_null(cl_trigger())
    expect_error(cl_run(), class = "shiny.silent.error")
    # Run again: the results come back
    session$setInputs(cluster_run = 2)
    expect_identical(cl_run()$k, 2L)
  })
})

test_that("Visualise's R code starts with the Start page's steps", {
  env <- cvnc_env()
  raw <- cvnc_data()
  f   <- tempfile(fileext = ".csv")
  utils::write.csv(raw, f, row.names = FALSE, na = "")
  on.exit(unlink(f))
  # What the Start page would do with removal ticked on f0
  rd  <- zero_hz_to_na(read_csv_utf8(f, stringsAsFactors = FALSE,
                                     na.strings = c("NA", "--undefined--")))
  s   <- attr(screen_f0_rows(rd, token = "token", time = "time", f0 = "f0"), "summary")
  ds  <- suppressMessages(drop_rows_without_f0(rd, token = "token", time = "time", f0 = "f0"))
  settings <- list(version = "0.0.1", zero_hz = attr(rd, "zero_hz"), dropped = NULL,
                   metadata = NULL, durations = list(),
                   screen = list(token = "token", time = "time", f0 = "f0", unvoiced = NULL,
                                 action = "remove", min_run = 1, rows = nrow(rd),
                                 without = s[["rows_without_f0"]], summary = s,
                                 rows_after = nrow(ds),
                                 gaps_marked = s[["gaps_time_only"]] + s[["gaps_run"]],
                                 short_rows = s[["short_rows"]]))
  code_of <- function(srv) {
    got <- new.env()
    shiny::testServer(srv, {
      session$setInputs(dataset_name = sub("\\.csv$", "", f), x_var = "time", y_var = "f0",
                        tone_var = "tone", speaker_var = "speaker", plot_facet = "none",
                        plot_button = 1, show_code_button = 1)
      got$code <- cvnc_code(output$r_code_output)
    })
    got$code
  }

  # Without start_settings: the read and zero_hz_to_na() only, as before
  plain <- code_of(cvnc_bind(env, "visualise_ui", dataset = rv(ds), normalised_data = rv(),
                             curated_norm_data = NULL))
  expect_identical(plain[1:3], c("library(tidyverse)", "",
                                 "# Read your data as the app does (adjust the path to where the file is):"))
  expect_false(any(grepl("drop_rows_without_f0|stopifnot", plain)))

  code <- code_of(cvnc_bind(env, "visualise_ui", dataset = rv(ds), normalised_data = rv(),
                            curated_norm_data = NULL, start_settings = shiny::reactive(settings)))
  expect_identical(code[1:2], c("library(tidyverse)", ""))
  expect_match(code[4], 'stopifnot(utils::packageVersion("shinytone") >= "0.0.1")', fixed = TRUE)
  at_read <- grep("read_csv_utf8", code, fixed = TRUE)
  at_drop <- grep('dat <- shinytone::drop_rows_without_f0(dat, token = "token", time = "time", f0 = "f0")',
                  code, fixed = TRUE)
  at_conv <- grep("# Convert tone category to factor", code, fixed = TRUE)
  at_plot <- grep("# Create the plot", code, fixed = TRUE)
  expect_length(at_drop, 1)
  expect_length(at_conv, 1)
  expect_true(at_read < at_drop && at_drop < at_conv && at_conv < at_plot)
  expect_true(any(grepl("# shinytone::screen_f0_rows(dat", code, fixed = TRUE)))

  # The read part of the code gives the rows the tabs read, and with tone
  # made a factor, the rows the plot was drawn from
  run <- new.env()
  eval(parse(text = code[3:(at_conv - 1)]), run)
  strip <- function(x) {
    x <- as.data.frame(x)
    attributes(x)[setdiff(names(attributes(x)), c("names", "row.names", "class"))] <- NULL
    rownames(x) <- NULL
    x
  }
  expect_identical(nrow(run$dat), nrow(ds))
  expect_equal(strip(run$dat), strip(ds))
  eval(parse(text = code[at_conv:(at_plot - 1)]), run)
  ds$tone <- factor(ds$tone)
  expect_equal(strip(run$dat), strip(ds))
})

test_that("in the app's server the three tabs follow the Start page and clear on its changes", {
  skip_if_not_installed("DT")
  s <- start_server()
  # The real modules in place of the stubs
  app <- system.file("app", package = "shinytone")
  for (f in c("visualise_ui.R", "normalise_ui.R", "cluster_ui.R"))
    sys.source(file.path(app, "ui", f), s$env, keep.source = FALSE)
  for (nm in getNamespaceExports("ggplot2"))
    if (!exists(nm, envir = s$env, inherits = FALSE))
      assign(nm, getExportedValue("ggplot2", nm), envir = s$env)
  # F0 Correction's columns: the Start page screens f0_corrected. The user
  # filled S1_a's gap (its 6th row) and deleted a frame near its end.
  pf <- start_padded_fixture()
  pf$f0_corrected <- pf$f0
  pf$f0_corrected[which(pf$token == "S1_a")[6]] <- 205
  pf$f0_corrected[pf$token == "S1_a" & pf$time > 0.075] <- NA
  pf$edited <- FALSE
  f <- start_write_csv(pf)
  shiny::testServer(s$server, {
    session$setInputs(uploadfile = start_upload(f, "corrected.csv"))
    expect_identical(start_cols()$f0, "f0_corrected")
    expect_identical(cvnc_selected(output$ui_normalise, "norm_f0_var"), "f0_corrected")
    expect_identical(cvnc_selected(output$ui_visualise, "y_var"), "f0_corrected")
    expect_identical(cvnc_selected(output$ui_cluster, "cluster_f0_var"), "f0_corrected")
    expect_identical(cvnc_selected(output$ui_cluster, "cluster_token_var"), "token")
    # f0 still has a row without f0 after the screen of f0_corrected (the
    # filled gap)
    session$setInputs(y_var = "f0")
    expect_match(cvnc_text(output$vis_f0_note),
                 "f0 has 1 row without f0. The Start page screens f0_corrected.", fixed = TRUE)

    session$setInputs(norm_f0_var = "f0_corrected", norm_speaker_var = "speaker",
                      norm_tone_var = "tone", mean_calc_method = "simple",
                      normalisation_method = "semitone", norm_time_set = "__none__")
    session$setInputs(normalise_button = 1)
    expect_false(is.null(normalised_data()))
    expect_no_error(output$normalised_data)
    session$setInputs(screen_remove = FALSE)                # a Start-page change
    expect_identical(data_version(), 1L)
    expect_null(normalised_data())
    expect_error(output$normalised_data)                     # the tab's table is cleared too

    # Visualise's R code repeats the Start page's steps
    session$setInputs(screen_remove = TRUE)
    expect_identical(data_version(), 2L)
    session$setInputs(dataset_name = sub("\\.csv$", "", f), x_var = "time", y_var = "f0_corrected",
                      tone_var = "tone", speaker_var = "speaker", plot_facet = "none",
                      plot_button = 1, show_code_button = 1)
    code <- cvnc_code(output$r_code_output)
    expect_match(code[4], "stopifnot(utils::packageVersion(", fixed = TRUE)
    expect_true(any(code == paste0('dat <- shinytone::drop_rows_without_f0(dat, token = "token", ',
                                   'time = "time", f0 = "f0_corrected")')))
    # Run up to the tone factor, it gives the rows the tabs read
    run <- new.env()
    eval(parse(text = code[3:(grep("# Convert tone category to factor", code, fixed = TRUE) - 1)]),
         run)
    strip <- function(x) {
      x <- as.data.frame(x)
      attributes(x)[setdiff(names(attributes(x)), c("names", "row.names", "class"))] <- NULL
      rownames(x) <- NULL
      x
    }
    expect_equal(strip(run$dat), strip(dataset()))
  })
})

test_that("Cluster shows the averaged-ties message as a warning toast", {
  env <- cvnc_env()
  rec <- new.env()
  rec$toasts <- list()
  env$showNotification <- function(ui, ..., id = NULL, type = "default", duration = 5) {
    rec$toasts[[length(rec$toasts) + 1L]] <- list(text = paste(as.character(ui), collapse = " "),
                                                  type = type)
    invisible(id)
  }
  # 12 words of two syllables; syllable_t01 runs 0 to 1 in each, so with
  # token = word two rows share each time
  set.seed(2)
  d <- do.call(rbind, lapply(1:12, function(i) {
    t01  <- seq(0, 1, length.out = 10)
    tone <- c("T1", "T2")[(i %% 2) + 1]
    f0   <- (if (tone == "T1") rep(200, 20) else c(170 + 50 * t01, 220 - 50 * t01)) +
            stats::rnorm(20, sd = 1)
    data.frame(word = sprintf("w%02d", i), time = seq(0, 0.38, by = 0.02),
               syllable_t01 = rep(t01, 2), f0 = f0,
               speaker = if (i <= 6) "S1" else "S2", tone = tone, stringsAsFactors = FALSE)
  }))
  cl <- cvnc_bind(env, "cluster_ui", dataset = rv(d), normalised_data = rv(),
                  curated_data = NULL, cluster_data = rv())
  shiny::testServer(cl, {
    session$setInputs(cluster_dataset = "uploaded", cluster_token_var = "word",
                      cluster_f0_var = "f0", cluster_time_var = "syllable_t01",
                      cluster_speaker_var = "speaker", cluster_tone_var = "__none__",
                      cluster_features = "points", cluster_degree = 4, cluster_npoints = 10,
                      cluster_register = "level", cluster_method = "kmeans",
                      cluster_linkage = "ward.D2", cluster_kmode = "manual", cluster_k = 2,
                      cluster_kmax = 4)
    # The message leaves the R console for a warning toast
    expect_no_message(session$setInputs(cluster_run = 1), message = "are averaged")
    expect_no_message(cl_run(), message = "are averaged")
    expect_identical(cl_run()$k, 2L)
    tie <- Filter(function(t) grepl("are averaged", t$text, fixed = TRUE), rec$toasts)
    expect_length(tie, 1)
    expect_identical(tie[[1]]$type, "warning")
    expect_match(tie[[1]]$text, "In 12 token(s) (w01, w02, w03, w04, w05, ...), two or more rows",
                 fixed = TRUE)
    # On the real time column no rows share a time: no toast
    rec$toasts <- list()
    session$setInputs(cluster_time_var = "time", cluster_run = 2)
    expect_identical(cl_run()$k, 2L)
    expect_length(rec$toasts, 0)
  })
})

test_that("the Cluster guide puts the syllables in sequence, not stacked", {
  env <- cvnc_env()
  cl <- cvnc_bind(env, "cluster_ui", dataset = rv(cvnc_data()), normalised_data = rv(),
                  curated_data = NULL, cluster_data = rv())
  shiny::testServer(cl, {
    guide <- cvnc_text(output$cluster_guide)
    # The figure's description, its _tseq panel, and the Normalise and Cluster steps
    expect_match(guide, "_tseq puts each part&#8217;s f0 in sequence, end to end, so the boundaries line up",
                 fixed = TRUE)
    expect_match(guide, ">parts in sequence</text>", fixed = TRUE)
    expect_match(guide, "<code>&lt;tier&gt;_tseq</code> (the parts in sequence: 0&ndash;1, 1&ndash;2, ...)",
                 fixed = TRUE)
    expect_match(guide, "<code>&lt;tier&gt;_tbound</code> (the same, with the gap kept at each TextGrid boundary)",
                 fixed = TRUE)
    expect_match(guide, paste("Set the <strong>Time variable</strong> to <code>&lt;tier&gt;_tseq</code>",
                              "or <code>&lt;tier&gt;_tbound</code> to put the syllables in sequence"),
                 fixed = TRUE)
    expect_no_match(guide, "stacked", ignore.case = TRUE)
  })
})

# --- Tone menus and Cluster's candidate contours (tiles and plotly) --------

test_that("Normalise's Tone can be (none): the simple mean is then the default, and equal weighting stops", {
  env <- cvnc_env()
  d   <- cvnc_data()
  radios <- function(html)
    sub('name="mean_calc_method" ', "", regmatches(html, gregexpr(
      'name="mean_calc_method" value="[a-z]+"( checked="checked")?', html))[[1]], fixed = TRUE)
  # The radio's changes in place, recorded
  upd <- new.env(); upd$calls <- list()
  rec_update <- function(session, inputId, label = NULL, choices = NULL, selected = NULL, ...)
    upd$calls[[length(upd$calls) + 1L]] <- list(id = inputId, choices = choices, selected = selected)
  # No column named like a tone: the Tone is (none), not an arbitrary column.
  # Both choices show, with the simple average selected and a note.
  dn  <- d; names(dn)[names(dn) == "tone"] <- "tn"
  norm <- cvnc_bind(env, "normalised_ui", dataset = rv(dn), normalised_data = rv(),
                    curated_data = NULL, curated_norm_data = NULL,
                    updateRadioButtons = rec_update)
  shiny::testServer(norm, {
    html <- cvnc_text(output$ui_normalise)
    expect_identical(cvnc_selected(output$ui_normalise, "norm_tone_var"), "__none__")
    expect_identical(radios(html), c('value="simple" checked="checked"', 'value="weighted"'))
    expect_match(gsub("\\s+", " ", html),
                 paste("No Tone category, so the default is the simple average, which counts every",
                       "data point alike. Equal weighting by tone needs tone labels."), fixed = TRUE)
    expect_match(html, "data-display-if=\"input.norm_tone_var == &#39;__none__&#39;\"", fixed = TRUE)
    # The client sends the Tone the panel drew: nothing to move
    session$setInputs(norm_tone_var = "__none__", mean_calc_method = "simple")
    expect_length(upd$calls, 0)
    # A Tone moves the choice to equal weighting, the default with a Tone;
    # the choices stay as they are
    session$setInputs(norm_tone_var = "tn")
    expect_length(upd$calls, 1)
    expect_null(upd$calls[[1]]$choices)
    expect_identical(upd$calls[[1]]$selected, "weighted")
    # Another Tone column: nothing to move
    session$setInputs(mean_calc_method = "weighted", norm_tone_var = "item")
    expect_length(upd$calls, 1)
    # The user's choice with a Tone survives a spell of (none)
    session$setInputs(mean_calc_method = "simple")
    session$setInputs(norm_tone_var = "__none__")
    expect_identical(upd$calls[[2]]$selected, "simple")
    session$setInputs(mean_calc_method = "simple", norm_tone_var = "tn")
    expect_identical(upd$calls[[3]]$selected, "simple")
  })
  # With a tone column: the user's pick of (none), and their mean choice made
  # with a Tone, are both kept when the panel is drawn again
  ds <- rv(d)
  norm <- cvnc_bind(env, "normalised_ui", dataset = ds, normalised_data = rv(),
                    curated_data = NULL, curated_norm_data = NULL,
                    updateRadioButtons = rec_update)
  shiny::testServer(norm, {
    html <- cvnc_text(output$ui_normalise)
    expect_identical(cvnc_selected(output$ui_normalise, "norm_tone_var"), "tone")
    expect_identical(radios(html), c('value="simple"', 'value="weighted" checked="checked"'))
    session$setInputs(norm_tone_var = "tone", mean_calc_method = "simple")
    ds(transform(d, extra = 1))
    session$flushReact()
    expect_identical(radios(cvnc_text(output$ui_normalise)),
                     c('value="simple" checked="checked"', 'value="weighted"'))
    session$setInputs(norm_tone_var = "__none__")
    ds(transform(d, extra = 2))
    session$flushReact()
    expect_identical(cvnc_selected(output$ui_normalise, "norm_tone_var"), "__none__")
    expect_identical(radios(cvnc_text(output$ui_normalise)),
                     c('value="simple" checked="checked"', 'value="weighted"'))
  })
  # The run. Without tok01, S1 has fewer T2 rows than T1 rows, so the two
  # means differ.
  du <- d[d$token != "tok01", ]
  nd <- rv()
  toasts <- new.env(); toasts$all <- list()
  norm <- cvnc_bind(env, "normalised_ui", dataset = rv(du), normalised_data = nd,
                    curated_data = NULL, curated_norm_data = NULL,
                    showNotification = function(ui, ..., type = "default")
                      toasts$all[[length(toasts$all) + 1L]] <- list(text = paste(ui, collapse = " "),
                                                                    type = type))
  shiny::testServer(norm, {
    # (none) with the simple mean
    session$setInputs(norm_f0_var = "f0_corrected", norm_speaker_var = "speaker",
                      norm_tone_var = "__none__", mean_calc_method = "simple",
                      normalisation_method = "zscore", sd_correction = TRUE,
                      norm_time_set = "__none__", normalise_button = 1)
    want <- normalise_f0(du, "f0_corrected", "speaker", tone = NULL, method = "zscore",
                         mean_method = "simple")
    expect_equal(nd()$speaker_mean, want$speaker_mean)
    expect_equal(nd()$f0_zscore, want$f0_zscore)
    # (none) with equal weighting: f0 is not normalised, and a toast says why
    toasts$all <- list()
    session$setInputs(mean_calc_method = "weighted", normalise_button = 2)
    expect_true(any(vapply(toasts$all, function(t) identical(t$type, "warning") && grepl(
      paste("f0 normalisation skipped: Equally weighted by each tone needs a Tone category.",
            "Pick one, or choose Simple average."), t$text, fixed = TRUE), logical(1))))
    # With the tone, equal weighting works, and differs on these data
    session$setInputs(norm_tone_var = "tone", normalise_button = 3)
    weighted <- normalise_f0(du, "f0_corrected", "speaker", tone = "tone", method = "zscore",
                             mean_method = "weighted")
    expect_equal(nd()$speaker_mean, weighted$speaker_mean)
    expect_false(isTRUE(all.equal(weighted$speaker_mean, want$speaker_mean)))
  })
})

test_that("the Tone menus of Visualise, Normalise and Cluster say the column is used as a factor", {
  env <- cvnc_env()
  d   <- cvnc_data()
  # Visualise: tones as integers
  di <- transform(d, tone = as.integer(factor(tone)))
  vis <- cvnc_bind(env, "visualise_ui", dataset = rv(di), normalised_data = rv(),
                   curated_norm_data = NULL)
  shiny::testServer(vis, {
    ui <- output$ui_visualise
    opts <- expect_tone_menu(ui, "tone_var", di, plain_id = "speaker_var")
    expect_identical(names(opts)[opts == "tone"], "tone {integer \u2192 factor}")
    expect_identical(cvnc_selected(ui, "tone_var"), "tone")     # the default is as before
  })
  # Normalise: tones as text
  norm <- cvnc_bind(env, "normalised_ui", dataset = rv(d), normalised_data = rv(),
                    curated_data = NULL, curated_norm_data = NULL)
  shiny::testServer(norm, {
    ui <- output$ui_normalise
    opts <- expect_tone_menu(ui, "norm_tone_var", d, lead = c("(none)" = "__none__"),
                             plain_id = "norm_speaker_var")
    expect_identical(names(opts)[opts == "tone"], "tone {character \u2192 factor}")
    expect_identical(cvnc_selected(ui, "norm_tone_var"), "tone")
  })
  # Cluster: the reference tone labels, after "(none)"; a factor reads {factor}
  df <- transform(d, tone = factor(tone))
  cl <- cvnc_bind(env, "cluster_ui", dataset = rv(df), normalised_data = rv(),
                  curated_data = NULL, cluster_data = rv())
  shiny::testServer(cl, {
    ui <- output$ui_cluster
    opts <- expect_tone_menu(ui, "cluster_tone_var", df, lead = c("(none)" = "__none__"),
                             plain_id = "cluster_speaker_var")
    expect_identical(names(opts)[opts == "tone"], "tone {factor}")
    expect_identical(names(opts)[opts == "speaker"], "speaker {character \u2192 factor}")
    expect_identical(cvnc_selected(ui, "cluster_tone_var"), "__none__")
  })
  # Before any data: "{NA}", with no arrow
  vis <- cvnc_bind(env, "visualise_ui", dataset = rv(NULL), normalised_data = rv(),
                   curated_norm_data = NULL)
  shiny::testServer(vis, {
    expect_identical(menu_options(output$ui_visualise, "tone_var"),
                     c("No dataset available {NA}" = "No dataset available"))
  })
  cl <- cvnc_bind(env, "cluster_ui", dataset = rv(NULL), normalised_data = rv(),
                  curated_data = NULL, cluster_data = rv())
  shiny::testServer(cl, {
    expect_identical(menu_options(output$ui_cluster, "cluster_tone_var"),
                     c("(none)" = "__none__", "No dataset available {NA}" = "No dataset available"))
  })
})

# A Cluster run on cvnc_data(): k-means with k clusters on 10 points of
# f0_corrected.
cvnc_cluster_run <- function(session, k = 3, ...) {
  session$setInputs(cluster_dataset = "uploaded", cluster_token_var = "token",
                    cluster_f0_var = "f0_corrected", cluster_time_var = "time",
                    cluster_speaker_var = "speaker", cluster_tone_var = "__none__",
                    cluster_features = "points", cluster_degree = 4, cluster_npoints = 10,
                    cluster_register = "level", cluster_method = "kmeans",
                    cluster_linkage = "ward.D2", cluster_kmode = "manual", cluster_k = k,
                    cluster_kmax = 5, ...)
  session$setInputs(cluster_run = 1)
}

# The tiles under Cluster's contour plot (output$cluster_audio), in order:
# each tile's class, data-g, data-pts, size label, the points, colour and
# box of its small contour, its <audio> tag and its HTML.
cvnc_tiles <- function(ui) {
  html <- cvnc_text(ui)
  btn <- regmatches(html, gregexpr('(?s)<button type="button" class="cl-tile[ "].*?</button>',
                                   html, perl = TRUE))[[1]]
  get <- function(b, re) {
    m <- regmatches(b, regexec(re, b))[[1]]
    if (length(m) == 2) m[2] else NA_character_
  }
  lapply(btn, function(b) list(
    class  = get(b, '^<button type="button" class="([^"]*)"'),
    g      = get(b, ' data-g="([^"]*)"'),
    pts    = get(b, ' data-pts="([^"]*)"'),
    n      = get(b, '<span class="cl-n">([^<]*)</span>'),
    poly   = get(b, '<polyline points="([^"]*)"'),
    stroke = get(b, '<polyline [^>]* stroke="([^"]*)"'),
    width  = as.numeric(get(b, '<svg class="cl-spark" width="([0-9.]+)"')),
    height = as.numeric(get(b, '<svg class="cl-spark" width="[0-9.]+" height="([0-9.]+)"')),
    audio  = get(b, '(<audio[^>]*>)'),
    html   = b))
}
# "x,y x,y ..." as a 2-column matrix.
cvnc_pts <- function(s) {
  p <- strsplit(strsplit(s, " ", fixed = TRUE)[[1]], ",", fixed = TRUE)
  m <- do.call(rbind, lapply(p, as.numeric))
  colnames(m) <- c("x", "y")
  m
}
# The WAV in a data URI: its RIFF and WAVE tags and its length in seconds,
# from the 44-byte header that tuneR::writeWave(extensible = FALSE) writes.
cvnc_wav <- function(uri) {
  bin <- base64enc::base64decode(sub("^data:audio/wav;base64,", "", uri))
  int <- function(at, n) readBin(bin[at:(at + n - 1)], "integer", size = n, endian = "little")
  list(tags = c(rawToChar(bin[1:4]), rawToChar(bin[9:12]), rawToChar(bin[37:40])),
       secs = int(41, 4) / (int(25, 4) * int(33, 2)))
}

test_that("Cluster draws one tile per cluster: its contour, name, size and clip", {
  for (p in c("plotly", "base64enc", "tuneR")) skip_if_not_installed(p)
  env <- cvnc_env()
  d   <- cvnc_data(n_tok = 16)
  cl  <- cvnc_bind(env, "cluster_ui", dataset = rv(d), normalised_data = rv(),
                   curated_data = NULL, cluster_data = rv())
  shiny::testServer(cl, {
    cvnc_cluster_run(session, k = 3)
    res <- final_res()
    cm  <- res$cluster_means
    expect_identical(final_k(), 3L)
    tiles <- cvnc_tiles(output$cluster_audio)
    expect_length(tiles, 3)
    # One pitch scale for all tiles: lo at the bottom (y = H - 5), hi at the top (y = 5)
    lo <- min(cm[is.finite(cm)])
    hi <- max(cm[is.finite(cm)])
    all_y <- numeric(0)
    for (g in 1:3) {
      t <- tiles[[g]]
      expect_identical(t$g, as.character(g))
      expect_identical(trimws(t$class), "cl-tile")
      expect_match(t$html, sprintf("<b>Cluster %d</b>", g), fixed = TRUE)
      expect_identical(t$n, sprintf("n=%d", res$sizes[g]))
      expect_match(t$html, sprintf('title="Play cluster %d"', g), fixed = TRUE)
      expect_match(t$html, "fa-play", fixed = TRUE)
      # The clip, in a hidden <audio> (no controls) that window.clPlay finds by id
      expect_match(t$audio, sprintf('^<audio id="cl_audio_%d" src="data:audio/wav;base64,[A-Za-z0-9+/]+=*"', g))
      expect_no_match(t$audio, "controls", fixed = TRUE)
      wav <- cvnc_wav(sub('^.* src="([^"]*)".*$', "\\1", t$audio))
      expect_identical(wav$tags, c("RIFF", "WAVE", "data"))
      expect_equal(wav$secs, 0.7, tolerance = 0.01)                 # the default duration
      # The small contour: its points are data-pts, in the cluster's colour,
      # finite and inside the SVG's padded box, x from 5 to W - 5 as the
      # moving dot assumes
      expect_identical(t$pts, t$poly)
      expect_identical(t$stroke, .cluster_pal[g])
      expect_identical(c(t$width, t$height), c(132, 46))
      xy <- cvnc_pts(t$pts)
      expect_true(all(is.finite(xy)))
      expect_identical(nrow(xy), sum(is.finite(cm[g, ])))
      expect_true(all(xy[, "x"] >= 5 & xy[, "x"] <= t$width - 5))
      expect_true(all(xy[, "y"] >= 5 & xy[, "y"] <= t$height - 5))
      expect_equal(range(xy[, "x"]), c(5, t$width - 5))
      want_y <- t$height - 5 - (cm[g, ] - lo) / (hi - lo) * (t$height - 10)
      expect_true(all(abs(xy[, "y"] - want_y) <= 0.051))
      all_y <- c(all_y, xy[, "y"])
    }
    expect_equal(range(all_y), c(5, 41))
    expect_match(cvnc_text(output$cluster_audio), '^<div class="cl-tiles">')

    # The duration option reaches the clips
    session$setInputs(cluster_sonify_dur = 0.4)
    t1 <- cvnc_tiles(output$cluster_audio)[[1]]
    expect_equal(cvnc_wav(sub('^.* src="([^"]*)".*$', "\\1", t1$audio))$secs, 0.4, tolerance = 0.01)

    # Another number of groups: one tile per group, in order, sizes as re-cut
    for (k in c(4L, 2L)) {
      session$setInputs(cluster_ngroups = k)
      expect_identical(final_k(), k)
      tiles <- cvnc_tiles(output$cluster_audio)
      expect_length(tiles, k)
      expect_identical(vapply(tiles, `[[`, "", "g"), as.character(seq_len(k)))
      expect_identical(vapply(tiles, `[[`, "", "n"), sprintf("n=%d", final_res()$sizes))
      expect_identical(vapply(tiles, `[[`, "", "stroke"), .cluster_pal[seq_len(k)])
      expect_identical(lengths(regmatches(cvnc_text(output$cluster_audio),
                                          gregexpr('<audio id="cl_audio_', cvnc_text(output$cluster_audio),
                                                   fixed = TRUE))), k)
    }
  })
})

test_that("Cluster draws a tile with no play icon or clip when a contour cannot be sonified", {
  for (p in c("plotly", "base64enc", "tuneR")) skip_if_not_installed(p)
  env  <- cvnc_env()
  d    <- cvnc_data(n_tok = 16)
  real <- get("sonify_f0", envir = env, mode = "function")
  bad  <- new.env()
  bad$f0  <- NULL          # the contour that fails
  bad$all <- FALSE         # or every one
  stub <- function(f0, ...) {
    if (bad$all || (!is.null(bad$f0) && isTRUE(all.equal(unname(f0), unname(bad$f0)))))
      stop("no sound for this contour")
    real(f0, ...)
  }
  cl <- cvnc_bind(env, "cluster_ui", dataset = rv(d), normalised_data = rv(),
                  curated_data = NULL, cluster_data = rv(), sonify_f0 = stub)
  shiny::testServer(cl, {
    cvnc_cluster_run(session, k = 3)
    expect_length(cvnc_tiles(output$cluster_audio), 3)
    bad$f0 <- playback_hz()[2, ]
    session$setInputs(cluster_sonify_dur = 0.5)           # draws the tiles again
    tiles <- cvnc_tiles(output$cluster_audio)
    expect_length(tiles, 3)
    # Tile 2 is still drawn, as the legend of its curve, but muted
    t2 <- tiles[[2]]
    expect_identical(t2$class, "cl-tile cl-mute")
    expect_match(t2$html, 'aria-disabled="true"', fixed = TRUE)   # a click does nothing
    expect_identical(t2$g, "2")
    expect_true(is.na(t2$audio))
    expect_no_match(t2$html, "cl_audio_2", fixed = TRUE)
    expect_no_match(t2$html, "fa-play", fixed = TRUE)
    expect_no_match(t2$html, 'class="cl-ic"', fixed = TRUE)
    expect_match(t2$html, 'title="Cluster 2: no sound could be made for this contour"', fixed = TRUE)
    expect_match(t2$html, "<b>Cluster 2</b>", fixed = TRUE)
    expect_identical(t2$n, sprintf("n=%d", final_res()$sizes[2]))
    expect_identical(nrow(cvnc_pts(t2$pts)), ncol(final_res()$cluster_means))
    # The others keep their clips
    for (g in c(1, 3)) {
      expect_identical(trimws(tiles[[g]]$class), "cl-tile")
      expect_no_match(tiles[[g]]$html, "aria-disabled", fixed = TRUE)
      expect_match(tiles[[g]]$audio, sprintf('<audio id="cl_audio_%d" src="data:audio/wav;base64,', g),
                   fixed = TRUE)
    }
    # No contour can be sonified: every tile is drawn, muted
    bad$all <- TRUE
    session$setInputs(cluster_sonify_dur = 0.6)
    tiles <- cvnc_tiles(output$cluster_audio)
    expect_length(tiles, 3)
    expect_identical(vapply(tiles, `[[`, "", "class"), rep("cl-tile cl-mute", 3))
    expect_no_match(cvnc_text(output$cluster_audio), "<audio", fixed = TRUE)
    expect_identical(vapply(tiles, `[[`, "", "n"), sprintf("n=%d", final_res()$sizes))
  })
})

test_that("Cluster's contour plot is plotly: one curve per cluster in its colour", {
  for (p in c("plotly", "jsonlite")) skip_if_not_installed(p)
  env <- cvnc_env()
  d   <- cvnc_data(n_tok = 16)
  cl  <- cvnc_bind(env, "cluster_ui", dataset = rv(d), normalised_data = rv(),
                   curated_data = NULL, cluster_data = rv())
  shiny::testServer(cl, {
    cvnc_cluster_run(session, k = 3)
    for (k in c(3L, 4L)) {
      if (k == 4L) session$setInputs(cluster_ngroups = 4)
      res <- final_res()
      cm  <- res$cluster_means
      w   <- jsonlite::fromJSON(output$cluster_mean_plotly, simplifyVector = FALSE)
      tr  <- w$x$data
      expect_length(tr, k)          # the moving dot is not a trace
      for (g in seq_len(k)) {
        expect_identical(c(tr[[g]]$type, tr[[g]]$mode), c("scatter", "lines"))
        expect_identical(tr[[g]]$line$color, .cluster_pal[g])
        expect_identical(tr[[g]]$name, sprintf("Cluster %d (n=%d)", g, res$sizes[g]))
        expect_equal(as.numeric(unlist(tr[[g]]$x)), seq(0, 1, length.out = ncol(cm)))
        expect_equal(as.numeric(unlist(tr[[g]]$y)), unname(cm[g, ]))
        expect_match(unlist(tr[[g]]$hovertemplate)[1], "Click to play", fixed = TRUE)
      }
      # No legend (the tiles are the legend), no dragging, no mode bar
      expect_false(w$x$layout$showlegend)
      expect_false(w$x$layout$dragmode)
      expect_false(w$x$config$displayModeBar)
      # A short title (the card's heading names the plot), so it fits on a phone
      expect_identical(w$x$layout$title$text, sprintf("<b>%d contours (k-means)</b>", k))
      expect_identical(w$x$layout$yaxis$title$text, "mean f<sub>0</sub>")
      # The render hook binds window.clPlay to the plot with the number of curves
      hook <- w$jsHooks$render
      expect_length(hook, 1)
      expect_match(hook[[1]]$code, "if (window.clPlay) window.clPlay.bind(el, data.k);", fixed = TRUE)
      expect_identical(hook[[1]]$data$k, k)
    }
  })
})

test_that("the moving dot on Cluster's contour plot cannot be hovered or clicked", {
  for (p in c("plotly", "jsonlite")) skip_if_not_installed(p)
  env <- cvnc_env()
  cl  <- cvnc_bind(env, "cluster_ui", dataset = rv(cvnc_data(n_tok = 16)), normalised_data = rv(),
                   curated_data = NULL, cluster_data = rv())
  shiny::testServer(cl, {
    cvnc_cluster_run(session, k = 3)
    w <- jsonlite::fromJSON(output$cluster_mean_plotly, simplifyVector = FALSE)
    # Every trace is a curve that plays its clip: the dot has no trace that
    # could show a hover label or take a click meant for a curve
    expect_length(w$x$data, 3)
    expect_identical(vapply(w$x$data, function(t) t$mode, ""), rep("lines", 3))
    # The dot is a <div> that window.clPlay lays over the plot; it takes no
    # pointer events
    html <- cvnc_text(output$cluster_result_block)
    expect_match(html, "d.className = 'cl-plot-dot'", fixed = TRUE)
    css <- regmatches(html, regexpr("\\.cl-plot-dot \\{[^}]*\\}", html))
    expect_length(css, 1)
    expect_match(css, "pointer-events:none", fixed = TRUE)
    expect_match(css, "position:absolute", fixed = TRUE)
    # Centred on the curve's point by a transform: plotly's own CSS sets
    # margin:0 on every div inside a plot, so a margin would be lost
    expect_match(css, "transform:translate(-50%, -50%)", fixed = TRUE)
    expect_no_match(css, "margin", fixed = TRUE)
  })
})

test_that("Cluster's contour plot sends no plotly events to the server", {
  for (p in c("plotly", "jsonlite")) skip_if_not_installed(p)
  env <- cvnc_env()
  cl  <- cvnc_bind(env, "cluster_ui", dataset = rv(cvnc_data(n_tok = 16)), normalised_data = rv(),
                   curated_data = NULL, cluster_data = rv())
  shiny::testServer(cl, {
    cvnc_cluster_run(session, k = 3)
    w  <- jsonlite::fromJSON(output$cluster_mean_plotly, simplifyVector = FALSE)
    ev <- unlist(w$x$shinyEvents)
    # Clicks and hovers are handled in the browser, and each restyle of the
    # curves (hover, play, stop) would otherwise send a plotly_afterplot
    for (e in c("plotly_hover", "plotly_click", "plotly_relayout", "plotly_doubleclick",
                "plotly_afterplot"))
      expect_false(e %in% ev, info = e)
  })
})

test_that("Cluster's contour plot renders without a warning", {
  skip_if_not_installed("plotly")
  env <- cvnc_env()
  cl  <- cvnc_bind(env, "cluster_ui", dataset = rv(cvnc_data(n_tok = 16)), normalised_data = rv(),
                   curated_data = NULL, cluster_data = rv())
  shiny::testServer(cl, {
    expect_no_warning(cvnc_cluster_run(session, k = 3))
    expect_no_warning(output$cluster_mean_plotly)
  })
})

test_that("Cluster's contour card: the plot, the tiles, the sound options, then the PNG download", {
  skip_if_not_installed("plotly")
  env <- cvnc_env()
  d   <- cvnc_data(n_tok = 16)
  cl  <- cvnc_bind(env, "cluster_ui", dataset = rv(d), normalised_data = rv(),
                   curated_data = NULL, cluster_data = rv())
  shiny::testServer(cl, {
    cvnc_cluster_run(session, k = 3)
    html <- cvnc_text(output$cluster_result_block)
    at <- function(s) regexpr(s, html, fixed = TRUE)[[1]]
    parts <- c('id="cluster_mean_plotly"',
               "Click a curve or a tile to hear it as a pitch glide. Click again to stop.",
               'id="cluster_audio"', 'id="cluster_sonify_source"', 'id="cluster_sonify_dur"',
               'id="cluster_mean_dl"', 'id="cluster_confidence"')
    pos <- vapply(parts, at, numeric(1))
    expect_true(all(pos > 0), info = paste(parts[pos < 0], collapse = ", "))
    expect_false(is.unsorted(pos))
    expect_match(html, '<div class="plotly html-widget [^"]*" id="cluster_mean_plotly"')
    # window.clPlay is defined once per page, and its styles come with it
    expect_identical(lengths(regmatches(html, gregexpr("window.clPlay = window.clPlay || (function()",
                                                       html, fixed = TRUE))), 1L)
    expect_match(html, ".cl-tile.cl-mute { cursor:default; }", fixed = TRUE)
    # The old static plot and the separate listening card are gone
    expect_no_match(html, 'id="cluster_mean_plot"', fixed = TRUE)
    expect_no_match(html, "Listen to the contours", fixed = TRUE)
    # The download still gives the ggplot as a PNG
    png <- output$cluster_mean_dl
    expect_true(file.exists(png))
    expect_identical(readBin(png, "raw", 8), as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a)))
    expect_s3_class(mean_plot_obj(), "ggplot")
  })
})
