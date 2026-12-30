# The Summarise tab (inst/app/ui/summarise_ui.R) and the Start page: its
# column defaults follow the Start-page columns (start_cols), the user's own
# picks stay, a data_version bump clears the conversion, and "Show R code"
# starts with the Start-page steps (read_data_code() with start_settings).

# global.R's definitions and the Summarise module, with shiny's exports in
# reach, as in the running app. showNotification() records its messages.
sum_app_env <- function() {
  app <- system.file("app", package = "shinytone")
  skip_if(!nzchar(app), "app not found")
  pkgs <- new.env(parent = globalenv())
  for (nm in getNamespaceExports("shiny")) assign(nm, getExportedValue("shiny", nm), envir = pkgs)
  env <- new.env(parent = pkgs)
  defs <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("<-")),
                 as.list(parse(file.path(app, "global.R"), keep.source = FALSE, encoding = "UTF-8")))
  for (e in defs) eval(e, env)
  for (f in c("summarise_ui.R", "summarise_plot.R"))
    sys.source(file.path(app, "ui", f), env, keep.source = FALSE)
  env$toasts <- list()
  env$showNotification <- function(ui, ..., id = NULL, type = "default", duration = 5) {
    env$toasts[[length(env$toasts) + 1L]] <- paste(as.character(ui), collapse = " ")
    invisible(id)
  }
  env
}

# summarise_ui bound to its reactives for shiny::testServer(). Arguments left
# out get the module's defaults (no Start columns, data_version or settings).
sum_bind <- function(env, ...) {
  rv <- function(x = NULL) shiny::reactiveVal(x)
  args <- utils::modifyList(
    list(dataset = rv(), normalised_data = rv(), gca_pred_data = rv(), gamm_pred_data = rv(),
         curated_data = NULL, curated_norm_data = NULL,
         start_cols = NULL, data_version = NULL, start_settings = NULL),
    list(...))
  bound <- function(input, output, session) NULL
  body(bound) <- body(env$summarise_ui)
  environment(bound) <- list2env(args, parent = env)
  bound
}

# Long-format f0: 2 speakers x 3 tones x 2 items x 2 repetitions, 11 frames.
# `rec` is the token ID (a name no guess picks; the guess would be `item`).
# f0 is the tracker's, with no f0 at both edges of every token; f0_corrected
# has f0 on every row.
sum_fixture <- function() {
  set.seed(3)
  g <- expand.grid(speaker = c("S1", "S2"), tone = c("T1", "T2", "T3"), item = c("w1", "w2"),
                   rep = 1:2, stringsAsFactors = FALSE)
  do.call(rbind, lapply(seq_len(nrow(g)), function(i) {
    t  <- seq(0, 0.2, length.out = 11)
    hz <- switch(g$tone[i], T1 = 220 + 0 * t, T2 = 170 + 400 * t, T3 = 260 - 400 * t) +
          40 * (g$speaker[i] == "S2") + stats::rnorm(11, sd = 1)
    raw <- hz
    raw[c(1, 11)] <- NA
    data.frame(speaker = g$speaker[i], tone = g$tone[i], item = g$item[i],
               rec = paste(g$speaker[i], g$tone[i], g$item[i], g$rep[i], sep = "_"),
               time = t, f0 = raw, f0_corrected = hz, f0_praat = hz * 1.01,
               stringsAsFactors = FALSE)
  }))
}

sum_html <- function(x) paste(as.character(x$html), collapse = " ")
# The value a rendered selectInput selects.
sum_selected <- function(html, id) {
  sel <- regmatches(html, regexpr(sprintf('(?s)<select id="%s".*?</select>', id), html, perl = TRUE))
  if (!length(sel)) return(NULL)
  opt <- regmatches(sel, regexpr('<option value="[^"]*" selected>', sel))
  if (!length(opt)) return(NULL)
  sub('<option value="([^"]*)" selected>', "\\1", opt)
}
# The R code as text: what the <code> block holds, unescaped.
sum_code <- function(x) {
  txt <- sum_html(x)
  txt <- sub("(?s)^.*?<code>(.*)</code>.*$", "\\1", txt, perl = TRUE)
  txt <- gsub("&lt;", "<", gsub("&gt;", ">", txt, fixed = TRUE), fixed = TRUE)
  gsub("&amp;", "&", txt, fixed = TRUE)
}
sum_raw_inputs <- function(session, f0 = "f0_corrected", token = "rec") {
  session$setInputs(sum_source = "raw_hz", sum_raw_token_var = token, sum_raw_f0_var = f0,
                    sum_raw_time_var = "time", sum_raw_tone_var = "tone",
                    sum_raw_speaker_var = "speaker", sum_boundary_tol = 0.1,
                    sum_turn_threshold = 0.5)
}

test_that("Summarise's token and f0 defaults follow the Start-page columns", {
  env <- sum_app_env()
  d  <- sum_fixture()
  sc <- shiny::reactiveVal(list(token = "rec", time = "time", f0 = "f0_corrected"))
  nd <- d
  nd$f0_lz <- as.numeric(scale(log(nd$f0_corrected)))
  norm <- shiny::reactiveVal(nd)
  srv <- sum_bind(env, dataset = shiny::reactiveVal(d), normalised_data = norm, start_cols = sc)
  shiny::testServer(srv, {
    html <- sum_html(output$ui_summarise)
    expect_identical(sum_selected(html, "sum_raw_token_var"), "rec")
    expect_identical(sum_selected(html, "sum_raw_f0_var"), "f0_corrected")
    expect_identical(sum_selected(html, "sum_raw_time_var"), "time")      # unchanged
    expect_identical(sum_selected(html, "sum_raw_tone_var"), "tone")
    # Normalised data: the normalised column keeps its priority
    expect_identical(sum_selected(html, "sum_norm_token_var"), "rec")
    expect_identical(sum_selected(html, "sum_norm_f0_var"), "f0_lz")
    # ... and without one, the screened column rather than the raw f0
    norm(d)
    session$flushReact()
    html <- sum_html(output$ui_summarise)
    expect_identical(sum_selected(html, "sum_norm_f0_var"), "f0_corrected")
    # The f0 the Start page screens gets no note
    session$setInputs(sum_raw_f0_var = "f0_corrected")
    expect_null(output$sum_raw_f0_note)
  })

  # Without the Start columns (an older call), the guesses as before
  srv0 <- sum_bind(env, dataset = shiny::reactiveVal(d))
  shiny::testServer(srv0, {
    html <- sum_html(output$ui_summarise)
    expect_identical(sum_selected(html, "sum_raw_token_var"), "item")
    expect_identical(sum_selected(html, "sum_raw_f0_var"), "f0")
  })
})

test_that("Summarise keeps the user's own pick when the Start columns change", {
  env <- sum_app_env()
  d  <- sum_fixture()
  sc <- shiny::reactiveVal(list(token = "rec", time = "time", f0 = "f0_corrected"))
  ds <- shiny::reactiveVal(d)
  srv <- sum_bind(env, dataset = ds, start_cols = sc)
  shiny::testServer(srv, {
    html <- sum_html(output$ui_summarise)
    expect_identical(sum_selected(html, "sum_raw_f0_var"), "f0_corrected")
    # The browser sends the token default back; f0 is the user's own pick
    session$setInputs(sum_source = "raw_hz", sum_raw_token_var = "rec", sum_raw_f0_var = "f0",
                      sum_raw_tone_var = "speaker")
    # The pick is not the screened column and has rows without f0: a note
    note <- sum_html(output$sum_raw_f0_note)
    expect_match(note, "f0 has 48 rows without f0. The Start page screens f0_corrected.", fixed = TRUE)

    sc(list(token = "item", time = "time", f0 = "f0_praat"))
    session$flushReact()
    html <- sum_html(output$ui_summarise)
    expect_identical(sum_selected(html, "sum_raw_f0_var"), "f0")          # the user's pick stays
    expect_identical(sum_selected(html, "sum_raw_tone_var"), "speaker")   # so does this one
    expect_identical(sum_selected(html, "sum_raw_token_var"), "item")     # the default follows
    expect_identical(sum_selected(html, "sum_source"), "raw_hz")
    expect_match(sum_html(output$sum_raw_f0_note), "The Start page screens f0_praat.", fixed = TRUE)

    # A pick the data no longer has falls back to the default
    ds(d[, setdiff(names(d), "f0")])
    session$flushReact()
    expect_identical(sum_selected(sum_html(output$ui_summarise), "sum_raw_f0_var"), "f0_praat")
  })
})

test_that("Summarise keeps the user's pick when the Start default changes and changes back", {
  env <- sum_app_env()
  d  <- sum_fixture()
  sc <- shiny::reactiveVal(list(token = "rec", time = "time", f0 = "f0_corrected"))
  srv <- sum_bind(env, dataset = shiny::reactiveVal(d), start_cols = sc)
  shiny::testServer(srv, {
    output$ui_summarise
    sum_raw_inputs(session, f0 = "f0_praat")   # the user's own pick
    sc(list(token = "rec", time = "time", f0 = "f0_praat"))
    session$flushReact()
    expect_identical(sum_selected(sum_html(output$ui_summarise), "sum_raw_f0_var"), "f0_praat")
    sc(list(token = "rec", time = "time", f0 = "f0_corrected"))
    session$flushReact()
    expect_identical(sum_selected(sum_html(output$ui_summarise), "sum_raw_f0_var"), "f0_praat")
    # Picking the default again follows the Start page
    session$setInputs(sum_raw_f0_var = "f0_corrected")
    sc(list(token = "rec", time = "time", f0 = "f0"))
    session$flushReact()
    expect_identical(sum_selected(sum_html(output$ui_summarise), "sum_raw_f0_var"), "f0")
  })
})

test_that("Summarise's curated route, which has no pickers, uses the Start columns", {
  env <- sum_app_env()
  d  <- sum_fixture()
  cd <- d
  attr(cd, "curate_vars") <- list(token = "rec", tone = "tone", speaker = "speaker")
  sc <- shiny::reactiveVal(list(token = "rec", time = "time", f0 = "f0_corrected"))
  srv <- sum_bind(env, dataset = shiny::reactiveVal(d), curated_data = shiny::reactiveVal(cd),
                  start_cols = sc)
  shiny::testServer(srv, {
    session$setInputs(sum_source = "curated", sum_boundary_tol = 0.1, sum_turn_threshold = 0.5)
    # f0_corrected has f0 at every token's edges (the guess, f0, has not)
    expect_null(output$sum_track_edges)
    expect_null(output$sum_cur_f0_note)
    session$setInputs(sum_button = 1)
    lz <- sum_params()$lz
    expect_identical(lz[c("token", "f0", "time", "tone", "speaker")],
                     list(token = "rec", f0 = "f0_corrected", time = "time", tone = "tone",
                          speaker = "speaker"))
    expect_identical(sum_result()$tone, c("T1", "T2", "T3"))
    expect_identical(sum_result()$refline, c("33", "15", "51"))
  })
})

test_that("a data_version bump or a new upload clears the Summarise conversion", {
  env <- sum_app_env()
  d  <- sum_fixture()
  dv <- shiny::reactiveVal(0L)
  srv <- sum_bind(env, dataset = shiny::reactiveVal(d), data_version = dv,
                  start_cols = shiny::reactive(list(token = "rec", time = "time", f0 = "f0_corrected")))
  shiny::testServer(srv, {
    sum_raw_inputs(session)
    session$setInputs(sum_button = 1)
    expect_false(is.null(sum_result()))
    expect_false(is.null(sum_norm_contours()))
    expect_false(is.null(sum_params()))
    dv(1L)
    session$flushReact()
    expect_null(sum_result())
    expect_null(sum_norm_contours())
    expect_null(sum_params())
    session$setInputs(sum_button = 2)
    expect_false(is.null(sum_result()))
    session$setInputs(uploadfile = list(name = "next.csv", datapath = "next.csv"))
    expect_null(sum_result())
  })

  # Without data_version (an older call), a new upload still clears it
  srv0 <- sum_bind(env, dataset = shiny::reactiveVal(d))
  shiny::testServer(srv0, {
    sum_raw_inputs(session)
    session$setInputs(sum_button = 1)
    expect_false(is.null(sum_result()))
    session$setInputs(uploadfile = list(name = "next.csv", datapath = "next.csv"))
    expect_null(sum_result())
  })
})

test_that("Summarise's R code starts with the Start-page steps", {
  env <- sum_app_env()
  d  <- sum_fixture()
  settings <- list(
    version = "0.9.1", zero_hz = c(f0 = 3L), dropped = NULL, metadata = NULL, durations = list(),
    screen = list(token = "rec", time = "time", f0 = "f0", unvoiced = NULL, action = "remove",
                  min_run = 1, rows = 264L, without = 48L,
                  summary = c(rows_without_f0 = 48L, start = 24L, end = 24L, inside = 0L, gaps = 0L),
                  rows_after = 216L, gaps_marked = 0, short_rows = 0))
  gca <- shiny::reactiveVal(NULL)
  srv <- sum_bind(env, dataset = shiny::reactiveVal(d), start_settings = shiny::reactive(settings),
                  gca_pred_data = gca)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = "tones")
    sum_raw_inputs(session)
    session$setInputs(sum_button = 1, sum_show_code = 1)
    code <- sum_code(output$summarise_r_code)
    at <- function(x) regexpr(x, code, fixed = TRUE)[[1]]
    expect_gt(at('stopifnot(utils::packageVersion("shinytone") >= "0.9.1")'), 0)
    expect_gt(at('dat <- shinytone::read_csv_utf8("tones.csv"'), at("stopifnot("))
    expect_gt(at('dat <- shinytone::drop_rows_without_f0(dat, token = "rec", time = "time", f0 = "f0")'),
              at("dat <- shinytone::zero_hz_to_na(dat)"))
    expect_gt(at("# Step 0: Convert each speaker"), at("drop_rows_without_f0(dat"))
    expect_gt(at('pred <- compute_mean_contour(dat, token = "rec", f0 = "f0_lz"'), at("normalise_f0(dat"))
    expect_identical(at("# dat: your f0 data"), -1L)

    # Model predictions: the same start, then a pointer to the model's fit
    gca(data.frame(time = rep(c(0, 0.5, 1), 2), f0_predicted = c(1, 2, 3, 3, 2, 1),
                             tone = rep(c("T2", "T4"), each = 3)))
    session$setInputs(sum_source = "gca", sum_button = 2)
    code <- sum_code(output$summarise_r_code)
    expect_gt(at("drop_rows_without_f0(dat"), at("stopifnot("))
    expect_gt(at("# pred <- shinytone::predict_gca(fit, n = 100)"), at("drop_rows_without_f0(dat"))
  })

  # Without start_settings, the read lines alone, as before
  srv0 <- sum_bind(env, dataset = shiny::reactiveVal(d))
  shiny::testServer(srv0, {
    session$setInputs(dataset_name = "tones")
    sum_raw_inputs(session)
    session$setInputs(sum_button = 1, sum_show_code = 1)
    code <- sum_code(output$summarise_r_code)
    expect_match(code, paste(env$read_data_code("tones.csv"), collapse = "\n"), fixed = TRUE)
    expect_false(grepl("stopifnot(", code, fixed = TRUE))
  })
})

# The app's server with the real Summarise tab (start_server(), in
# helper-app-start.R, stubs the analysis tabs).
sum_start_server <- function(.local = parent.frame()) {
  s <- start_server(.local)
  app <- system.file("app", package = "shinytone")
  for (f in c("summarise_ui.R", "summarise_plot.R"))
    sys.source(file.path(app, "ui", f), s$env, keep.source = FALSE)
  s
}

test_that("in the app, Summarise gets the Start columns and its R code reproduces its numerals", {
  s <- sum_start_server()
  d <- sum_fixture()
  # Only the second repetitions miss their first and last points, so the
  # drop leaves every speaker, tone and item
  r1 <- grepl("_1$", d$rec)
  d$f0[r1] <- d$f0_corrected[r1]
  d$f0_corrected <- d$f0_praat <- NULL
  f <- start_write_csv(d)
  shiny::testServer(s$server, {
    session$setInputs(uploadfile = start_upload(f, "tones.csv"),
                      dataset_name = sub("\\.csv$", "", f))
    # The Start page guesses item; the user picks rec
    expect_identical(start_cols()$token, "item")
    session$setInputs(screen_token = "rec")
    expect_identical(start_cols(), list(token = "rec", time = "time", f0 = "f0"))
    # Every token has 11 rows: removal is ticked, as for frames, and the
    # rows without f0 flag their tokens; the user drops those tokens, so
    # nothing is left to remove
    expect_true(output$screen_show_remove)
    expect_true(screen_plan()$remove)
    expect_false(anyNA(dataset()$f0))
    expect_true(screen_plan()$flag)
    session$setInputs(screen_drop_flagged = TRUE)
    expect_false(screen_plan()$remove)
    expect_false(anyNA(dataset()$f0))
    expect_identical(length(unique(dataset()$rec)), 12L)
    html <- sum_html(output$ui_summarise)
    expect_identical(sum_selected(html, "sum_raw_token_var"), "rec")
    sum_raw_inputs(session, f0 = "f0")
    session$setInputs(sum_button = 1, sum_show_code = 1)
    tab <- utils::read.csv(output$sum_download_csv, check.names = FALSE, stringsAsFactors = FALSE)
    expect_identical(tab$Tone, c("T1", "T2", "T3"))
    code <- sum_code(output$summarise_r_code)
    expect_match(code, 'dat <- shinytone::flag_f0_tokens(dat, token = "rec", time = "time", f0 = "f0")',
                 fixed = TRUE)
    expect_match(code, 'dat <- dat[dat[["screen_flag"]] == "", , drop = FALSE]', fixed = TRUE)
    expect_no_match(code, "drop_rows_without_f0(", fixed = TRUE)

    # Run the code (without the library lines and the version check, as the
    # package here is the source tree): the same numerals as the app's
    lines <- strsplit(code, "\n", fixed = TRUE)[[1]]
    lines <- lines[!grepl("^(library\\(|stopifnot\\()", lines)]
    run <- new.env(parent = globalenv())
    utils::capture.output(eval(parse(text = lines), envir = run))
    expect_identical(nrow(run$dat), nrow(dataset()))
    expect_identical(run$chao_summary$refline, as.character(tab$`Ref Numeral`))
    expect_identical(run$chao_summary$interval, as.character(tab$`Int Numeral`))

    # Unticking the drop changes the rows: the conversion is cleared
    expect_false(is.null(output$summarise_summary))
    dv <- data_version()
    session$setInputs(screen_drop_flagged = FALSE)
    expect_identical(data_version(), dv + 1L)
    expect_error(output$summarise_summary)
  })
})

# 3 tones x 3 tokens at 21 equidistant points, with time_prop (0 to 1 over
# the extracted region) and the real time. The first point of every token has
# no f0, so on time_prop the contours start at 0.05.
sum_tp_fixture <- function() {
  set.seed(5)
  g <- expand.grid(tone = c("T1", "T2", "T3"), rep = 1:3, stringsAsFactors = FALSE)
  do.call(rbind, lapply(seq_len(nrow(g)), function(i) {
    tp <- seq(0, 1, length.out = 21)
    hz <- switch(g$tone[i], T1 = 220 + 0 * tp, T2 = 170 + 80 * tp, T3 = 260 - 80 * tp) +
          stats::rnorm(21, sd = 0.5)
    hz[1] <- NA
    data.frame(token = paste(g$tone[i], g$rep[i], sep = "_"), speaker = "S1", tone = g$tone[i],
               point = 1:21, time_prop = tp, time = 0.1 + 0.2 * tp, f0 = hz,
               stringsAsFactors = FALSE)
  }))
}

test_that("Summarise marks a tone whose contour does not reach 0 or 1 (F5)", {
  env <- sum_app_env()
  d <- sum_tp_fixture()
  srv <- sum_bind(env, dataset = shiny::reactiveVal(d),
                  start_cols = shiny::reactive(list(token = "token", time = "time", f0 = "f0")))
  shiny::testServer(srv, {
    guide <- sum_html(output$summarise_guide)
    expect_match(guide, "done at the middle of the part read, halfway between <em>Start at</em> and <em>End at</em>", fixed = TRUE)
    expect_match(guide, "<em>late 0.11</em> means that only 11% of the rise or fall is done by the middle", fixed = TRUE)
    expect_match(guide, "A dash means that the tone has a turning point or moves by less than 0.5 Chao units.", fixed = TRUE)
    # One syllable per token: the guide points to the box of steps, which
    # names the columns Normalise makes, and no longer lists the whole-word axes
    txt <- gsub("\\s+", " ", gsub("<[^>]*>", "", guide))
    expect_match(txt, paste("One syllable per token. Each numeral describes one syllable's tone, as in",
                            "citation tones. For words of two or more syllables, each syllable needs a",
                            "contour of its own. See Working with multisyllabic words? below."), fixed = TRUE)
    expect_match(txt, paste("A Chao numeral, such as 55 or 214, describes the tone of one syllable."),
                 fixed = TRUE)
    expect_match(txt, "Pick the tier in Normalise time by. It adds syllable_t01 and the two columns above.",
                 fixed = TRUE)
    # The example table: per menu, the user's own column for the whole word,
    # and the one Normalise adds, with one value per syllable
    cells <- gsub("\\s+", " ", gsub("<[^>]*>", "|", sub(".*<table class=\"msg-eg\">(.*?)</table>.*", "\\1",
                                                     guide)))
    cells <- trimws(strsplit(cells, "\\|")[[1]]); cells <- cells[nzchar(cells)]
    expect_identical(cells, c("Sidebar menu", "Each value gets", "Your column (whole word)",
                              "Added in Normalise (per syllable)",
                              "Token ID variable", "one contour", "token", "w01",
                              "&#10132;", "syllable_position", "w01_1, w01_2",
                              "Tone variable", "one numeral, from the mean of its contours", "tone",
                              "T1T4", "&#10132;", "syllable_tone", "T1T4_1, T1T4_2"))
    expect_match(txt, paste("Your token and tone columns name the whole word, and they stay as they are.",
                            "When you normalise time by the syllable tier in the Normalise tab, two more",
                            "columns are added that split them by syllable. For one word, w01, of tone",
                            "T1T4:"), fixed = TRUE)
    # The tab's name is a chip, as in the steps
    expect_match(guide, 'in the\\s+<span class="msg-tab">Normalise</span>\\s+tab, two more columns')
    expect_match(txt, paste("For one numeral per syllable, pick the added columns in these two menus, in",
                            "place of your own. With w01 as the Token ID, both syllables would form one",
                            "contour. With T1T4 as the Tone, the first and second syllables of every T1T4",
                            "word would be averaged together into one numeral. With syllable_tone, T1T4_1",
                            "(every first syllable) and T1T4_2 (every second syllable) each get a numeral",
                            "of their own, such as 55 and 51. Summarise then joins them, so the table gives",
                            "T1T4 as 55-51 and the plot shows its syllables in sequence. The number after",
                            "the tone is the syllable's place in the word, not its tone."),
                 fixed = TRUE)
    expect_match(txt, paste("If your file already gives each syllable its own tone (T1, then T4), you can",
                            "pick that column as the Tone variable instead."), fixed = TRUE)
    expect_match(txt, paste("Each syllable gets its own Chao numeral, such as 55 for T1T4_1 and 51 for",
                            "T1T4_2, and the word tone reads 55-51."), fixed = TRUE)
    expect_match(txt, paste("fit one GAMM on syllable_t01, with syllable_position as the Token ID variable",
                            "and syllable_tone as the Tone category variable."), fixed = TRUE)
    expect_match(txt, paste("A Chao numeral describes one syllable, so Summarise reads such a fit with",
                            "Reading set to Whole contour, as levels across each word."), fixed = TRUE)
    expect_match(guide, '<details class="msg-route">', fixed = TRUE)
    expect_no_match(txt, "is read as one contour", fixed = TRUE)
    expect_no_match(txt, "&lt;tier&gt;", fixed = TRUE)
    # time_prop is used as it is: the contours start at its second point
    session$setInputs(sum_source = "raw_hz", sum_raw_token_var = "token", sum_raw_f0_var = "f0",
                      sum_raw_time_var = "time_prop", sum_raw_tone_var = "tone",
                      sum_raw_speaker_var = "speaker", sum_boundary_tol = 0.1,
                      sum_turn_threshold = 0.5, sum_button = 1)
    expect_equal(sum_result()$t_first, rep(0.05, 3))
    expect_equal(sum_result()$t_last, rep(1, 3))
    tab <- sum_html(output$summarise_summary)
    expect_identical(lengths(regmatches(tab, gregexpr("\u2020</span>", tab, fixed = TRUE))), 3L)
    expect_match(tab, "Contours that do not reach 0 or 1 (\u2020):", fixed = TRUE)
    expect_match(tab, "Tone T2 runs from 0.05 to 1.00.", fixed = TRUE)
    expect_match(tab, "read at the nearest measured point", fixed = TRUE)
    # The amber notice above says the same for the tokens
    expect_match(sum_html(output$sum_track_edges), "in all 9 tokens the f0 does not", fixed = TRUE)
    # On the real time column each token runs from its first f0 to its last
    session$setInputs(sum_raw_time_var = "time", sum_button = 2)
    expect_equal(sum_result()$t_first, rep(0, 3))
    expect_equal(sum_result()$t_last, rep(1, 3))
    tab <- sum_html(output$summarise_summary)
    expect_false(grepl("\u2020", tab, fixed = TRUE))
    expect_false(grepl("Contours that do not reach", tab, fixed = TRUE))
    expect_null(output$sum_track_edges)
  })
})

test_that("Summarise marks a model's tone whose fitted rows miss 0 or 1", {
  env <- sum_app_env()
  tt <- seq(0, 1, length.out = 101)
  pred <- data.frame(time = rep(tt, 3),
                     f0_predicted = c(0 * tt + 1, -1 + 2 * tt, 1 - 2 * tt),
                     tone = rep(c("T1", "T2", "T3"), each = 101))
  attr(pred, "time_coverage") <- data.frame(tone = c("T1", "T2", "T3"), t_first = c(0, 0.05, 0),
                                            t_last = c(1, 1, 0.9), stringsAsFactors = FALSE)
  gca <- shiny::reactiveVal(pred)
  srv <- sum_bind(env, dataset = shiny::reactiveVal(sum_fixture()), gca_pred_data = gca)
  shiny::testServer(srv, {
    session$setInputs(sum_source = "gca", sum_boundary_tol = 0.1, sum_turn_threshold = 0.5,
                      sum_button = 1)
    tab <- sum_html(output$summarise_summary)
    # The predicted curves reach 0 and 1; the fitted rows of T2 and T3 do not
    expect_equal(sum_result()$t_first, rep(0, 3))
    expect_identical(lengths(regmatches(tab, gregexpr("\u2020</span>", tab, fixed = TRUE))), 2L)
    expect_match(tab, "Tone T2: the rows the model fits run from 0.05 to 1.00 on the time axis.", fixed = TRUE)
    expect_match(tab, "Tone T3: the rows the model fits run from 0.00 to 0.90 on the time axis.", fixed = TRUE)
    expect_match(tab, "curve beyond them is extrapolated", fixed = TRUE)
    # A fit that reaches 0 and 1, or one made by an earlier version: no mark
    attr(pred, "time_coverage")$t_first <- 0
    attr(pred, "time_coverage")$t_last <- 1
    gca(pred)
    session$setInputs(sum_button = 2)
    expect_false(grepl("\u2020", sum_html(output$summarise_summary), fixed = TRUE))
    attr(pred, "time_coverage") <- NULL
    gca(pred)
    session$setInputs(sum_button = 3)
    expect_false(grepl("\u2020", sum_html(output$summarise_summary), fixed = TRUE))
  })
})

# Words of two syllables: syllable_t01 runs 0 to 1 in each syllable, so with
# token = word two rows share each time. Tone T1 is level, T2 falls in the
# first syllable and rises in the second.
sum_tie_fixture <- function() {
  g <- expand.grid(tone = c("T1", "T2"), rep = 1:3, stringsAsFactors = FALSE)
  do.call(rbind, lapply(seq_len(nrow(g)), function(i) {
    t01 <- seq(0, 1, length.out = 11)
    hz <- if (g$tone[i] == "T1") rep(220, 22) else c(260 - 80 * t01, 180 + 80 * t01)
    data.frame(word = paste(g$tone[i], g$rep[i], sep = "_"), speaker = "S1", tone = g$tone[i],
               syllable = rep(1:2, each = 11), time = seq(0, 0.42, by = 0.02),
               syllable_t01 = rep(t01, 2), f0 = hz, stringsAsFactors = FALSE)
  }))
}

test_that("Summarise shows the averaged-ties message as a warning, and no other message", {
  env <- sum_app_env()
  rec <- new.env()
  rec$toasts <- list()
  env$showNotification <- function(ui, ..., id = NULL, type = "default", duration = 5) {
    rec$toasts[[length(rec$toasts) + 1L]] <- list(text = paste(as.character(ui), collapse = " "),
                                                  type = type)
    invisible(id)
  }
  # The messages that still reach the R console
  console <- function(expr) {
    rec$msgs <- character(0)
    withCallingHandlers(expr, message = function(m) {
      rec$msgs <- c(rec$msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    })
    rec$msgs
  }
  srv <- sum_bind(env, dataset = shiny::reactiveVal(sum_tie_fixture()))
  shiny::testServer(srv, {
    session$setInputs(sum_source = "raw_hz", sum_raw_token_var = "word", sum_raw_f0_var = "f0",
                      sum_raw_time_var = "syllable_t01", sum_raw_tone_var = "tone",
                      sum_raw_speaker_var = "speaker", sum_boundary_tol = 0.1,
                      sum_turn_threshold = 0.5)
    # The averaged-ties message leaves the R console for a warning toast; the
    # "already normalised" message stays in the console
    msgs <- console(session$setInputs(sum_button = 1))
    expect_false(is.null(sum_result()))
    expect_false(any(grepl("are averaged", msgs, fixed = TRUE)))
    expect_true(any(grepl("already normalised; using it as-is", msgs, fixed = TRUE)))
    tie <- Filter(function(t) grepl("are averaged", t$text, fixed = TRUE), rec$toasts)
    expect_length(tie, 1)
    expect_identical(tie[[1]]$type, "warning")
    expect_match(tie[[1]]$text, paste("In 6 token(s) (T1_1, T2_1, T1_2, T2_2, T1_3, ...), two or",
                                      "more rows have the same time, so their f0 values there are",
                                      "averaged."), fixed = TRUE)
    texts <- vapply(rec$toasts, function(t) t$text, "")
    expect_false(any(grepl("already normalised", texts, fixed = TRUE)))
    # On the real time column no rows share a time: no toast
    rec$toasts <- list()
    session$setInputs(sum_raw_time_var = "time")
    msgs <- console(session$setInputs(sum_button = 2))
    expect_false(is.null(sum_result()))
    expect_length(rec$toasts, 0)
  })
})

test_that("the averaged-ties toast writes a large count of tokens with a separator", {
  env <- sum_app_env()
  # 1,200 words whose two rows share a time: the package message counts them
  # as "In 1200 token(s)"; the toast says "In 1,200 token(s)"
  key <- rep(sprintf("w%04d", 1:1200), each = 2)
  withCallingHandlers(note_averaged_ties(key, t = rep(0, 2400), y = rep(200, 2400)),
                      message = env$averaged_ties_toast)
  expect_length(env$toasts, 1)
  expect_match(env$toasts[[1]], paste("In 1,200 token(s) (w0001, w0002, w0003, w0004, w0005,",
                                      "...), two or more rows have the same time"), fixed = TRUE)
  expect_match(env$toasts[[1]], "as <tier>_t01 does at each syllable of a word.", fixed = TRUE)
})

test_that("Summarise refuses a GAMM fit across syllables in sequence, with a box", {
  env <- sum_app_env()
  rec <- new.env()
  rec$toasts <- list()
  env$showNotification <- function(ui, ..., id = NULL, type = "default", duration = 5) {
    rec$toasts[[length(rec$toasts) + 1L]] <- list(text = paste(as.character(ui), collapse = " "),
                                                  type = type)
    invisible(id)
  }
  # A GAMM on <tier>_tseq: two syllables in sequence, so time runs 0 to 2
  tt <- seq(0, 2, length.out = 101)
  pred <- data.frame(time = rep(tt, 2), f0_predicted = c(0 * tt + 1, 1 - tt),
                     tone = rep(c("T1", "T2"), each = 101))
  attr(pred, "time_axis") <- "sequential"
  attr(pred, "n_segments") <- 2L
  gamm <- shiny::reactiveVal(pred)
  srv <- sum_bind(env, dataset = shiny::reactiveVal(sum_fixture()), gamm_pred_data = gamm)
  shiny::testServer(srv, {
    session$setInputs(sum_source = "gamm", sum_boundary_tol = 0.1, sum_turn_threshold = 0.5,
                      sum_button = 1)
    expect_null(sum_result())
    # No toast: a box under the Data source menu says why, and a line by
    # the button points to it
    expect_length(rec$toasts, 0)
    note <- sum_html(output$sum_fit_note)
    expect_match(note, paste("Chao numerals describe one syllable's contour, and this",
                             "GAMM was fit across 2 segments in sequence.",
                             "For one numeral per syllable, model each syllable on",
                             "&lt;syllable_tier&gt;_t01, with &lt;syllable_tier&gt;_position as the",
                             "Token ID and &lt;syllable_tier&gt;_tone as the Tone category (see the",
                             "guide)."), fixed = TRUE)
    expect_no_match(note, "stacked", fixed = TRUE)
    expect_match(sum_html(output$sum_run_note), "Convert gives no numerals while the warning above shows.", fixed = TRUE)
    # One segment (a GAMM on <tier>_t01 or token_t01): numerals, no box
    pred$time <- pred$time / 2
    attr(pred, "time_axis") <- "sequential"
    attr(pred, "n_segments") <- 1L
    gamm(pred)
    session$flushReact()
    expect_null(output$sum_fit_note)
    expect_null(output$sum_run_note)
    session$setInputs(sum_button = 2)
    expect_false(is.null(sum_result()))
    expect_identical(sum_result()$tone, c("T1", "T2"))
    expect_length(rec$toasts, 0)
  })
})

# sum_fixture() with jumps in the first and last f0 of the falling tone.
sum_ends_fixture <- function() {
  d <- sum_fixture()
  d$f0 <- d$f0_corrected
  t3 <- d$tone == "T3"
  d$f0[t3 & d$time < 0.001] <- d$f0[t3 & d$time < 0.001] + 60
  d$f0[t3 & d$time > 0.199] <- d$f0[t3 & d$time > 0.199] - 60
  d$f0_corrected <- d$f0_praat <- NULL
  d
}

test_that("Summarise reads the part of the contours from Start at to End at", {
  env <- sum_app_env()
  d <- sum_ends_fixture()
  lz <- normalise_f0(d, f0 = "f0", speaker = "speaker", tone = "tone", method = "lz")
  mc <- compute_mean_contour(lz, token = "rec", f0 = "f0_lz", time = "time", tone = "tone")
  f <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(d, f, row.names = FALSE)
  shiny::testServer(sum_bind(env, dataset = shiny::reactiveVal(d)), {
    # Before a conversion, no plot and so no plot download
    expect_error(output$sum_plot_download, class = "shiny.silent.error")
    session$setInputs(sum_source = "raw_hz", dataset_name = sub("\\.csv$", "", f), sum_filename = "x",
                      sum_raw_token_var = "rec", sum_raw_f0_var = "f0", sum_raw_time_var = "time",
                      sum_raw_tone_var = "tone", sum_raw_speaker_var = "speaker",
                      sum_start_at = 0, sum_end_at = 100, sum_button = 1, sum_show_code = 1)
    tab <- function() utils::read.csv(output$sum_download_csv, check.names = FALSE,
                                      colClasses = "character")
    # The table's download is under the table, the plot's under the plot; the
    # sidebar names them
    expect_match(sum_html(output$summarise_summary), 'id="sum_download_csv"', fixed = TRUE)
    expect_match(sum_html(output$summarise_summary), "Download table (CSV)", fixed = TRUE)
    expect_match(sum_html(output$sum_plot_download), 'id="sum_download_plot"', fixed = TRUE)
    expect_match(sum_html(output$sum_plot_download), "Download plot", fixed = TRUE)
    side <- sum_html(output$ui_summarise)
    expect_match(side, "Filename for this page's downloads (without extension):", fixed = TRUE)
    expect_no_match(side, "sum_download_", fixed = TRUE)
    # The whole contour: as contour_to_chao() by default, and no cut in the code
    whole <- contour_to_chao(mc)
    expect_identical(tab()$`Ref Numeral`, whole$refline)
    expect_identical(unique(tab()$`Read from (%)`), "0")
    expect_match(sum_html(output$summarise_summary), "0% to 100% (all of it)", fixed = TRUE)
    expect_no_match(sum_code(output$summarise_r_code), "start_at", fixed = TRUE)

    # From 10% to 95%: as contour_to_chao() with the same two values
    session$setInputs(sum_start_at = 10, sum_end_at = 95, sum_button = 2)
    part <- contour_to_chao(mc, start_at = 0.1, end_at = 0.95)
    expect_false(identical(part$interval, whole$interval))
    expect_identical(tab()$`Ref Numeral`, part$refline)
    expect_identical(tab()$`Int Numeral`, part$interval)
    expect_identical(unique(tab()$`Read from (%)`), "10")
    expect_identical(unique(tab()$`Read to (%)`), "95")
    expect_equal(sum_params()$f0_max, attr(part, "f0_max"))
    html <- sum_html(output$summarise_summary)
    expect_match(html, "Part of each contour read: 10% to 95%", fixed = TRUE)
    # The tones whose numerals the choice changes, and only those
    cmp <- gsub("<[^>]+>", "|", sub(".*Compared with the whole contour", "", html))
    cmp <- gsub("[[:space:]]*[|][|[:space:]]*", "|", cmp)
    chg <- part$refline != whole$refline | part$interval != whole$interval
    expect_match(cmp, if (all(chg)) "numerals of all 3 tones." else sprintf("numerals of %d of the 3 tones.", sum(chg)),
                 fixed = TRUE)
    one <- function(was, now) if (was == now) paste0(now, "|(same)") else paste(was, "\u2192", now)
    for (i in seq_along(chg)) {
      line <- paste0("|", part$tone[i], "|", one(whole$refline[i], part$refline[i]), "|",
                     one(whole$interval[i], part$interval[i]), "|")
      expect_identical(grepl(line, cmp, fixed = TRUE), chg[i])
    }
    # The code cuts the contours in the same way
    lines <- strsplit(sum_code(output$summarise_r_code), "\n", fixed = TRUE)[[1]]
    lines <- lines[!grepl("^(library\\(|stopifnot\\()", lines)]
    run <- new.env(parent = globalenv())
    utils::capture.output(eval(parse(text = lines), envir = run))
    expect_identical(run$chao_summary$refline, part$refline)
    expect_identical(run$chao_summary$interval, part$interval)
    expect_equal(run$chao_summary$progress, round(part$progress, 2))
    # The figure has the points where they were read
    pd <- sum_plot_data()
    expect_equal(pd$read, c(0.1, 0.95))
    expect_equal(range(pd$ref_point_df$time), c(0.1, 0.95))
    grDevices::pdf(NULL); on.exit(grDevices::dev.off())
    expect_no_error(draw_sum_plot())
  })
})

test_that("Summarise caps Start at and End at, and warns above 10%", {
  env <- sum_app_env()
  shiny::testServer(sum_bind(env, dataset = shiny::reactiveVal(sum_ends_fixture())), {
    sum_raw_inputs(session, f0 = "f0")
    note <- function(s, e) {
      session$setInputs(sum_start_at = s, sum_end_at = e)
      x <- output$sum_read_note
      if (is.null(x)) "" else sum_html(x)
    }
    # The boxes stop at the caps
    ui <- sum_html(output$ui_summarise)
    expect_match(ui, 'id="sum_start_at"[^>]*value="0"[^>]*min="0" max="25"')
    expect_match(ui, 'id="sum_end_at"[^>]*value="100"[^>]*min="75" max="100"')
    # Up to 10% at each end: no warning
    expect_identical(note(0, 100), "")
    expect_identical(note(5, 95), "")
    expect_identical(note(10, 90), "")
    expect_match(note(11, 90), "more than 10% at the start", fixed = TRUE)
    expect_match(note(10, 85), "more than 10% at the end", fixed = TRUE)
    expect_match(note(25, 75), "more than 10% at both ends", fixed = TRUE)
    expect_match(note(25, 75), "Compared with the whole contour", fixed = TRUE)
    session$setInputs(sum_button = 1)
    expect_false(is.null(sum_result()))
    # Past the caps, or an empty box: a message, and no numerals
    for (bad in list(c(40, 95), c(5, 60), c(-5, 100), c(5, 105), c(NA, 95), c(5, NA))) {
      session$setInputs(sum_start_at = 0, sum_end_at = 100, sum_button = input$sum_button + 1)
      expect_false(is.null(sum_result()))
      expect_match(note(bad[1], bad[2]), "from 0 to 25, and End at a number from 75 to 100", fixed = TRUE)
      env$toasts <- list()
      session$setInputs(sum_button = input$sum_button + 1)
      expect_match(paste(unlist(env$toasts), collapse = " "), "Nothing was converted", fixed = TRUE)
      expect_null(sum_result())
    }
  })
})

test_that("a contour that covers the part read has no dagger, though it misses 0", {
  env <- sum_app_env()
  shiny::testServer(sum_bind(env, dataset = shiny::reactiveVal(sum_tp_fixture())), {
    session$setInputs(sum_source = "raw_hz", sum_raw_token_var = "token", sum_raw_f0_var = "f0",
                      sum_raw_time_var = "time_prop", sum_raw_tone_var = "tone",
                      sum_raw_speaker_var = "speaker", sum_start_at = 0, sum_end_at = 100, sum_button = 1)
    expect_match(sum_html(output$summarise_summary), "\u2020", fixed = TRUE)
    session$setInputs(sum_start_at = 5, sum_button = 2)
    html <- sum_html(output$summarise_summary)
    expect_no_match(html, "\u2020", fixed = TRUE)
    # Its first f0 is at 5%, so nothing was left out: the table says so
    expect_match(html, "Less than you chose was left out", fixed = TRUE)
    expect_match(html, "Tone T1 (5% to 100%), Tone T2 (5% to 100%), Tone T3 (5% to 100%). This", fixed = TRUE)
    # A dagger again past what a contour covers, with the values as typed
    session$setInputs(sum_start_at = 2.5, sum_button = 3)
    html <- sum_html(output$summarise_summary)
    expect_match(html, "do not cover the part read, 2.5% to 100% (\u2020)", fixed = TRUE)
    expect_match(html, "Tone T1 runs from 5% to 100%.", fixed = TRUE)
    # On the real time, 0 is the first f0, and the share left out is the one chosen
    session$setInputs(sum_raw_time_var = "time", sum_start_at = 5, sum_button = 4)
    expect_no_match(sum_html(output$summarise_summary), "Less than you chose", fixed = TRUE)
  })
})

test_that("Summarise says when a tone has no numeral in the part read", {
  env <- sum_app_env()
  t <- seq(0, 1, length.out = 11)
  d <- data.frame(tone = rep(c("T1", "T2", "T3"), each = 11), time = rep(t, 3),
                  f0_predicted = rep(c(5, 1, 3), each = 11))
  d <- d[!(d$tone == "T3" & d$time > 0.11), ]
  shiny::testServer(sum_bind(env, gca_pred_data = shiny::reactiveVal(d)), {
    session$setInputs(sum_source = "gca", sum_start_at = 10, sum_end_at = 100, sum_button = 1)
    expect_identical(sum_result()$tone, c("T1", "T2"))
    html <- gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", sum_html(output$summarise_summary)))
    expect_match(html, "changes the numerals of 1 of the 3 tones.", fixed = TRUE)
    expect_match(html, "T3 33 \u2192 none 33 \u2192 none (too little f0 in this part)", fixed = TRUE)
  })
})

test_that("Summarise sets the turning-point search margin, with its limits", {
  env <- sum_app_env()
  t <- seq(0, 1, length.out = 201)
  near <- data.frame(tone = rep(c("dip", "hi", "lo"), each = 201), time = rep(t, 3),
                     f0_predicted = c(4 - pmax(0, 2 - 2 * abs(t - 0.06) / 0.04), rep(5, 201), rep(1, 201)))
  shiny::testServer(sum_bind(env, gca_pred_data = shiny::reactiveVal(near)), {
    session$setInputs(sum_source = "gca", sum_filename = "x", sum_button = 1, sum_show_code = 1)
    ui <- sum_html(output$ui_summarise)
    expect_match(ui, 'id="sum_turn_margin"[^>]*value="10"[^>]*min="0" max="20"')
    expect_match(sum_html(output$sum_margin_note), "searched from 10% to 90% of the part read", fixed = TRUE)
    tab <- function() utils::read.csv(output$sum_download_csv, check.names = FALSE, colClasses = "character")
    expect_identical(tab()$`Ref Numeral`[1], "44")
    expect_identical(unique(tab()$`Turning-point search margin (%)`), "10")
    expect_match(sum_html(output$summarise_summary), "Turning points searched from 10% to 90% of the part read", fixed = TRUE)
    # No margin: the dip at 6% is sampled, as in contour_to_chao()
    session$setInputs(sum_turn_margin = 0, sum_button = 2)
    expect_identical(tab()$`Ref Numeral`, contour_to_chao(near, turn_margin = 0)$refline)
    expect_identical(tab()$`Ref Numeral`[1], "424")
    expect_match(sum_html(output$sum_margin_note), "from 0% to 100%", fixed = TRUE)
    # The R code reads the same window
    code <- sum_code(output$summarise_r_code)
    expect_match(code, "margin <- 0\n", fixed = TRUE)
    lines <- strsplit(code, "\n", fixed = TRUE)[[1]]
    lines <- lines[-seq_len(grep("^# Step 0", lines)[1] - 1)]   # from Step 0: no file to read
    lines <- sub("^# pred <- shinytone::predict_gca.*$", "pred <- near", lines)
    run <- new.env(parent = environment())
    run$near <- near
    utils::capture.output(eval(parse(text = lines), envir = run))
    expect_identical(run$chao_summary$refline, tab()$`Ref Numeral`)
    # Past the limits, or empty: a message, and no numerals
    for (bad in list(25, -5, NA)) {
      session$setInputs(sum_turn_margin = 5, sum_button = input$sum_button + 1)
      expect_false(is.null(sum_result()))
      session$setInputs(sum_turn_margin = bad)
      expect_match(sum_html(output$sum_margin_note), "takes a number from 0 to 20", fixed = TRUE)
      env$toasts <- list()
      session$setInputs(sum_button = input$sum_button + 1)
      expect_match(paste(unlist(env$toasts), collapse = " "), "Nothing was converted", fixed = TRUE)
      expect_null(sum_result())
    }
  })
})

test_that("Summarise outlines a numeral that two tones share by the same method", {
  env <- sum_app_env()
  t <- seq(0, 1, length.out = 11)
  # T1 and T2 are both 55 by either method; T3 and T4 differ from every tone
  pred <- function(f0) data.frame(tone = rep(names(f0), each = 11), time = rep(t, length(f0)),
                                  f0_predicted = unlist(f0, use.names = FALSE))
  level <- function(x) rep(x, 11)
  both <- pred(list(T1 = level(5), T2 = level(4.95), T3 = 1 + 2 * t, T4 = 5 - 4 * t))
  none <- pred(list(T1 = level(5), T3 = 1 + 2 * t, T4 = 5 - 4 * t))
  src <- shiny::reactiveVal(both)
  shiny::testServer(sum_bind(env, gca_pred_data = src), {
    session$setInputs(sum_source = "gca", sum_button = 1)
    ch <- contour_to_chao(both)
    expect_identical(ch$refline[1:2], c("55", "55"))
    expect_identical(anyDuplicated(ch$interval[2:4]), 0L)
    html <- sum_html(output$summarise_summary)
    boxes <- regmatches(html, gregexpr('<span class="chao-shared"[^>]*>[^<]*</span>', html))[[1]]
    expect_length(boxes, 4)                                   # T1 and T2, by both methods
    expect_true(all(grepl(">55</span>", boxes, fixed = TRUE)))
    expect_match(boxes[1], "Tone T2 has the same numeral", fixed = TRUE)
    expect_match(html, "two or more tones have the same numeral by this method", fixed = TRUE)
    # No shared numeral: no outline and no key for it
    src(none)
    session$setInputs(sum_button = 2)
    html <- sum_html(output$summarise_summary)
    expect_no_match(html, "chao-shared", fixed = TRUE)
    expect_no_match(html, "two or more tones have the same numeral", fixed = TRUE)
  })
})

test_that("an f0 far outside the range that was read does not stretch the figure", {
  env <- sum_app_env()
  t <- seq(0, 1, length.out = 21)
  d <- data.frame(tone = "T4", piece = 1, time = c(0.9, 0.95, 1), chao_ref = c(1.3, -4, -5))
  cut <- env$.chao_stop(d, "chao_ref", 0.6, 5.4)
  expect_true(all(cut$chao_ref >= 0.6, na.rm = TRUE))
  expect_equal(cut$chao_ref[1], 1.3)
  expect_lt(min(cut$chao_ref, na.rm = TRUE), 0.75)            # drawn up to the stop
  # The pieces meet at the cuts, and nothing is left out at 0 or 1
  p <- data.frame(tone = "T1", time = t, chao_ref = 5 * t, chao_int = 4 * t)
  k <- env$.chao_cut(p, c(0.12, 1), c("chao_ref", "chao_int"))
  expect_setequal(k$piece, c(-1, 0))
  expect_equal(max(k$time[k$piece == -1]), 0.12)
  expect_equal(min(k$time[k$piece == 0]), 0.12)
  expect_equal(k$chao_ref[k$piece == 0][1], 0.6)
})

test_that("Summarise names the shape from the numeral the user chooses", {
  # One speaker, three tokens a tone; T2 dips to just under an interval
  # boundary, so it is 22 on the reference lines and 212 on the intervals
  tt <- seq(0, 1, length.out = 21)
  v <- list(T1 = rep(1, 21), T2 = stats::approx(c(0, 0.5, 1), c(2.45, 1.75, 2.45), xout = tt)$y,
            T3 = rep(5, 21))
  g <- expand.grid(tone = names(v), rep = 1:3, stringsAsFactors = FALSE)
  d <- do.call(rbind, lapply(seq_len(nrow(g)), function(i)
    data.frame(rec = paste(g$tone[i], g$rep[i], sep = "_"), speaker = "S1", tone = g$tone[i],
               time = 0.1 + 0.2 * tt, f0 = 100 * exp(0.1 * v[[g$tone[i]]]),
               stringsAsFactors = FALSE)))
  env <- sum_app_env()
  srv <- sum_bind(env, dataset = shiny::reactiveVal(d),
                  start_cols = shiny::reactive(list(token = "rec", time = "time", f0 = "f0")))
  shiny::testServer(srv, {
    read <- function() utils::read.csv(output$sum_download_csv, check.names = FALSE,
                                       stringsAsFactors = FALSE)
    run_shape <- function() {
      code <- sum_code(output$summarise_r_code)
      lines <- strsplit(code, "\n", fixed = TRUE)[[1]]
      tail(lines[nzchar(lines)], 4)
    }
    expect_identical(sum_selected(sum_html(output$ui_summarise), "sum_shape_from"), "interval")
    sum_raw_inputs(session, f0 = "f0")
    session$setInputs(sum_shape_from = "refline", sum_filename = "chao", sum_button = 1,
                      sum_show_code = 1)
    ref <- read()
    expect_identical(as.character(ref$`Ref Numeral`[2]), "22")
    expect_identical(as.character(ref$`Int Numeral`[2]), "212")
    expect_identical(ref$Shape[2], "mid-low level")
    expect_identical(unique(ref$`Shape based on`), "Ref Numeral")
    expect_match(sum_html(output$summarise_summary), "from reference-line", fixed = TRUE)
    expect_match(run_shape()[2], "chao_summary$refline", fixed = TRUE)

    session$setInputs(sum_shape_from = "interval", sum_button = 2)
    int <- read()
    expect_identical(int$Shape[2], "dipping")
    expect_identical(unique(int$`Shape based on`), "Int Numeral")
    expect_identical(int$`Ref Numeral`, ref$`Ref Numeral`)
    expect_identical(int$`Int Numeral`, ref$`Int Numeral`)
    expect_match(sum_html(output$summarise_summary), "from interval", fixed = TRUE)
    expect_match(run_shape()[2], "chao_summary$interval", fixed = TRUE)
  })
})

# Two-syllable words, one speaker: T1T4 is high level then falling, T2T1
# rising then high level. Each syllable has 11 frames; the boundary has none.
# Four words of each pattern: by default T1T4 and T2T1, whose syllables share
# no numeral
sum_disyl_fixture <- function(pats = c("T1T4", "T2T1")) {
  set.seed(5)
  shp <- list(T1 = function(t) 250 + 0 * t, T4 = function(t) 250 - 130 * t,
              T2 = function(t) 160 + 90 * t^2)
  d <- do.call(rbind, lapply(seq_len(4 * length(pats)), function(w) {
    pat <- pats[(w - 1) %/% 4 + 1]
    do.call(rbind, lapply(1:2, function(i) {
      u <- seq(0, 1, length.out = 11)
      data.frame(token = sprintf("w%02d", w), tone = pat, speaker = "S1",
                 time = 0.25 * (i - 1) + 0.2 * u,
                 f0 = shp[[substr(pat, 2 * i - 1, 2 * i)]](u) + stats::rnorm(11, sd = 1),
                 syllable = c("ma", "ba")[i], syllable_start = c(0, 0.22)[i],
                 syllable_end = c(0.22, 0.47)[i], syllable_i = i, stringsAsFactors = FALSE)
    }))
  }))
  normalise_time_landmarks(d, "time", "syllable", f0 = "f0", token = "token", tone = "tone")
}

test_that("Summarise reads one numeral per syllable, and stops on whole words on syllable_t01", {
  env <- sum_app_env()
  d <- sum_disyl_fixture()
  norm <- shiny::reactiveVal(d)
  srv <- sum_bind(env, dataset = shiny::reactiveVal(d), normalised_data = norm)
  shiny::testServer(srv, {
    # Whole words on syllable_t01: the note under the Time menu, and Run stops
    session$setInputs(sum_source = "raw_hz", sum_raw_token_var = "token", sum_raw_f0_var = "f0",
                      sum_raw_time_var = "syllable_t01", sum_raw_tone_var = "tone",
                      sum_raw_speaker_var = ".none", sum_boundary_tol = 0.1,
                      sum_turn_threshold = 0.5)
    note <- sum_html(output$sum_raw_t01_note)
    expect_match(note, paste("<code>syllable_t01</code> starts again at 0 in each syllable, but some",
                             "tokens hold several syllables, so their contours would be mixed into",
                             "one. Pick <code>syllable_position</code> as the Token ID and",
                             "<code>syllable_tone</code> as the Tone."), fixed = TRUE)
    expect_no_match(note, "<code>token</code>", fixed = TRUE)
    expect_no_match(note, "Normalise adds", fixed = TRUE)
    expect_match(sum_html(output$sum_run_note), "Convert gives no numerals while the warning above shows.", fixed = TRUE)
    env$toasts <- list()
    session$setInputs(sum_button = 1)
    expect_null(sum_result())
    expect_length(env$toasts, 0)
    # One token per syllable, but the word's own tone: each tone would pool
    # the word's syllables, so a note of its own, and Run stops
    session$setInputs(sum_raw_token_var = "syllable_position")
    note <- sum_html(output$sum_raw_t01_note)
    expect_match(note, paste("The Tone variable is the same on every syllable of each word, so",
                             "each tone&rsquo;s contour would pool the syllables of its words. For one",
                             "numeral per syllable, pick <code>syllable_tone</code>, the word&rsquo;s",
                             "tone with the syllable&rsquo;s place, as the Tone."), fixed = TRUE)
    expect_no_match(note, "T1T4", fixed = TRUE)
    expect_match(sum_html(output$sum_run_note), "Convert gives no numerals while the warning above shows.", fixed = TRUE)
    env$toasts <- list()
    session$setInputs(sum_button = 2)
    expect_null(sum_result())
    expect_length(env$toasts, 0)
    # A tone per syllable (T1, then T4) is not the word's label: no note
    d1 <- d; d1$tone_syl <- ifelse(is.na(d1$syllable_i), NA,
                                   substr(d1$tone, 2 * d1$syllable_i - 1, 2 * d1$syllable_i))
    expect_null(sum_t01_mixed(d1, "syllable_t01", "syllable_position", "tone_syl"))
    expect_identical(as.vector(sum_t01_mixed(d1, "syllable_t01", "syllable_position", "tone")), "tone")
    # One token per syllable and its tone with its place: no note, one numeral per syllable
    session$setInputs(sum_raw_tone_var = "syllable_tone")
    expect_null(output$sum_raw_t01_note)
    session$setInputs(sum_button = 3)
    expect_identical(sum_result()$tone, c("T1T4_1", "T1T4_2", "T2T1_1", "T2T1_2"))
    # T1 high level, T4 falling, T2 rising, T1 high level, on one range
    expect_identical(sum_result()$refline, c("55", "51", "35", "55"))
    # The whole word on syllable_tseq is not a 0-1 axis of one syllable,
    # but it is not this note's case either
    session$setInputs(sum_raw_token_var = "token", sum_raw_time_var = "syllable_tseq")
    expect_null(output$sum_raw_t01_note)
    # The Normalised f0 source: the same note; without the columns, where to get them
    nd <- d[setdiff(names(d), c("syllable_position", "syllable_tone"))]
    norm(nd)
    session$setInputs(sum_source = "normalised", sum_norm_token_var = "token",
                      sum_norm_f0_var = "f0", sum_norm_time_var = "syllable_t01",
                      sum_norm_tone_var = "tone")
    note <- sum_html(output$sum_norm_t01_note)
    expect_match(note, "hold several syllables, so their contours would be mixed into one.",
                 fixed = TRUE)
    expect_match(note, paste("Normalise adds <code>syllable_position</code> and",
                             "<code>syllable_tone</code> when it normalises time by the syllable tier,",
                             "with <code>tone</code> as its Tone category."),
                 fixed = TRUE)
    session$setInputs(sum_button = 4)
    expect_null(sum_result())
    # Without syllable_i, Normalise cannot add them: the note says what they need
    ni <- nd[setdiff(names(nd), "syllable_i")]
    norm(ni)
    session$flushReact()
    note <- sum_html(output$sum_norm_t01_note)
    expect_match(note, paste("<code>syllable_position</code> and <code>syllable_tone</code> need each",
                             "syllable&rsquo;s number in the word, <code>syllable_i</code>, which F0",
                             "Extraction adds with the tier."), fixed = TRUE)
    expect_no_match(note, "Normalise adds", fixed = TRUE)
  })
})

test_that("Summarise refuses a GCA or GAMM fit whose tones pool the syllables of a word", {
  env <- sum_app_env()
  d <- sum_disyl_fixture()
  gamm_pred <- shiny::reactiveVal(NULL); gca_pred <- shiny::reactiveVal(NULL)
  norm <- shiny::reactiveVal(d)
  srv <- sum_bind(env, dataset = shiny::reactiveVal(d), normalised_data = norm,
                  gamm_pred_data = gamm_pred, gca_pred_data = gca_pred)
  shiny::testServer(srv, {
    # Summarise's own means (sum_t01_mixed(), as t01_pooled(), global.R):
    # whole words as tokens mix, whatever the tone, since a token has one
    # tone; one token per syllable mixes with the word's tone
    expect_identical(as.vector(sum_t01_mixed(d, "syllable_t01", "token", "tone")), "token")
    expect_identical(as.vector(sum_t01_mixed(d, "syllable_t01", "token", "syllable_tone")), "token")
    expect_identical(as.vector(sum_t01_mixed(d, "syllable_t01", "syllable_position", "tone")), "tone")
    expect_null(sum_t01_mixed(d, "syllable_t01", "syllable_position", "syllable_tone"))
    expect_null(sum_t01_mixed(d, "syllable_tseq", "token", "tone"))
    # compute_mean_contour() rescales each token as GCA does, so one token
    # per syllable with the word's tone pools on raw time and on a
    # <set>_tseq too, named by the set's <set>_t01; whole words do not
    for (tv in c("time", "syllable_tseq")) {
      why <- sum_t01_mixed(d, tv, "syllable_position", "tone")
      expect_identical(as.vector(why), "tone")
      expect_identical(attr(why, "col"), "syllable_t01")
    }
    expect_null(sum_t01_mixed(d, "time", "token", "tone"))
    expect_null(sum_t01_mixed(d, "time", "syllable_position", "syllable_tone"))
    env$toasts <- list()
    session$setInputs(sum_source = "normalised", sum_norm_token_var = "syllable_position",
                      sum_norm_f0_var = "f0", sum_norm_time_var = "time",
                      sum_norm_tone_var = "tone", sum_boundary_tol = 0.1,
                      sum_turn_threshold = 0.5, sum_button = 1)
    expect_null(sum_result())
    expect_length(env$toasts, 0)
    expect_match(sum_html(output$sum_norm_t01_note), "is the same on every syllable of each word",
                 fixed = TRUE)
    expect_match(sum_html(output$sum_norm_t01_note), "<code>syllable_tone</code>", fixed = TRUE)
    expect_match(sum_html(output$sum_run_note), "Convert gives no numerals while the warning above shows.", fixed = TRUE)
    # The marks of a fit (t01_fit_pooled()): one curve per tone, so only the
    # tone counts, with whole words as tokens too
    expect_identical(env$t01_fit_pooled(d, "syllable_t01", "token", "tone"), "tone")
    expect_null(env$t01_fit_pooled(d, "syllable_t01", "token", "syllable_tone"))
    expect_identical(env$t01_fit_pooled(d, "syllable_t01", "syllable_position", "tone"), "tone")
    expect_null(env$t01_fit_pooled(d, "syllable_t01", "syllable_position", "syllable_tone"))
    # A good result first, which a refusal must clear
    session$setInputs(sum_source = "normalised", sum_norm_token_var = "syllable_position",
                      sum_norm_f0_var = "f0", sum_norm_time_var = "syllable_t01",
                      sum_norm_tone_var = "syllable_tone", sum_boundary_tol = 0.1,
                      sum_turn_threshold = 0.5, sum_button = 2)
    expect_false(is.null(sum_result()))
    # A stand-in for the predictions: a level and a rising tone on 0-1,
    # marked as the tabs mark them
    tt <- seq(0, 1, length.out = 21)
    p <- data.frame(time = c(tt, tt), tone = rep(c("T1T4", "T2T1"), each = 21),
                    f0_predicted = c(rep(200, 21), 150 + 50 * tt))
    attr(p, "pooled") <- "tone"
    gamm_pred(p); gca_pred(p)
    n <- 2
    for (src in c("gamm", "gca")) {
      env$toasts <- list()
      n <- n + 1
      session$setInputs(sum_source = src, sum_button = n)
      expect_null(sum_result())
      expect_length(env$toasts, 0)
      expect_match(sum_html(output$sum_fit_note),
                   sprintf(paste("and each tone in this %s pools the syllables of its words.",
                                 "For one numeral per syllable, fit it again on",
                                 "&lt;syllable_tier&gt;_t01 with a Tone category that labels each",
                                 "syllable on its own"), toupper(src)), fixed = TRUE)
      expect_match(sum_html(output$sum_run_note), "Convert gives no numerals while the warning above shows.", fixed = TRUE)
      # Back to a good result before the next refusal
      session$setInputs(sum_source = "normalised", sum_button = n + 10)
      expect_false(is.null(sum_result()))
    }
    # An unmarked fit converts
    attr(p, "pooled") <- NULL
    gamm_pred(p)
    session$setInputs(sum_source = "gamm", sum_button = 30)
    expect_identical(sum_result()$tone, c("T1T4", "T2T1"))
    # A GAMM on a sequential axis is refused, and clears the last result too
    attr(p, "time_axis") <- "sequential"; attr(p, "n_segments") <- 2L
    gamm_pred(p)
    session$setInputs(sum_button = 31)
    expect_null(sum_result())
  })
})

test_that("t01_word_tone() tells a word's label from a syllable's, and reads each syllable's majority tone", {
  env <- sum_app_env()
  mk <- function(words) do.call(rbind, lapply(seq_along(words), function(w) {
    tn <- words[[w]]
    do.call(rbind, lapply(seq_along(tn), function(i)
      data.frame(token = sprintf("w%02d_%d", w, i), syllable_i = i, tone = tn[i],
                 syllable_t01 = seq(0, 1, 0.25))))
  }))
  wt <- function(d, token = "token") env$t01_word_tone(d, "syllable_t01", token, "tone")
  # Word labels on disyllables: TRUE
  w <- mk(list(c("T1T4", "T1T4"), c("T2T3", "T2T3"), "T1", "T2"))
  expect_true(wt(w))
  # One word tone pattern only: TRUE as well
  expect_true(wt(mk(list(c("T1T4", "T1T4"), c("T1T4", "T1T4")))))
  # One stray row in a syllable does not change its tone
  w2 <- w; w2$tone[w2$token == "w02_1"][1] <- "T1T4"
  expect_true(wt(w2))
  # Per-syllable labels: a word whose syllables differ, so FALSE
  expect_false(wt(mk(list(c("T1", "T4"), c("T2", "T2"), "T3"))))
  # A reduplicated word whose label monosyllables also carry: a syllable's tone
  expect_false(wt(mk(list("T1", "T2", "T3", "T4", c("T1", "T1")))))
  # Only monosyllables: FALSE
  expect_false(wt(mk(list("T1", "T2"))))
  # Whole words as tokens (no _<i> ending): the word is the token
  w3 <- w; w3$token <- sub("_[0-9]+$", "", w3$token)
  expect_true(wt(w3))
  w4 <- w3; w4$tone <- ifelse(w4$tone == "T1T4", ifelse(w4$syllable_i == 1, "T1", "T4"), w4$tone)
  w4$tone[w4$tone == "T2T3"] <- ifelse(w4$syllable_i[w4$tone == "T2T3"] == 1, "T2", "T3")
  expect_false(wt(w4))
  # A syllable with no f0 (no time) or no tone still counts as a part, so a
  # word with one such syllable is no monosyllable
  wv <- w; wv$syllable_t01[wv$token %in% c("w01_2", "w02_2")] <- NA
  expect_true(wt(wv))
  wv <- w; wv$tone[wv$token %in% c("w01_2", "w02_2")] <- ""
  expect_true(wt(wv))
  # A word whose only syllable is the second has two
  ws <- w[w$token != "w01_1" & w$token != "w02_1", ]
  expect_true(wt(ws))
  # A blank token is left out, without an error
  wb <- w; wb$token[wb$token == "w01_1"] <- ""
  expect_true(wt(wb))
  w3b <- w; w3b$token <- sub("_[0-9]+$", "", w3b$token); w3b$token[w3b$token == "w01"] <- ""
  expect_true(wt(w3b))
  # Per-syllable tokens named in another way (syl001, w01-1) do not say their
  # word, so there is no verdict, even with a tone found only on second
  # syllables (a neutral tone) or labels with the place (T1T4-1)
  wn <- mk(list(c("T1", "T0"), c("T4", "T0"), "T2", "T3"))
  wn$token <- sprintf("syl%03d", match(wn$token, unique(wn$token)))
  expect_false(wt(wn))
  expect_null(env$t01_pooled(wn, "syllable_t01", "token", "tone"))
  expect_null(env$t01_fit_pooled(wn, "syllable_t01", "token", "tone"))
  wd <- mk(list(c("T1T4-1", "T1T4-2"), c("T2T3-1", "T2T3-2"), "T1-1"))
  wd$token <- sub("_", "-", wd$token)
  expect_false(wt(wd))
  # Part numbers as text with a leading zero, as a script may leave them:
  # w01_1 still ends in its part number
  wz <- w; wz$syllable_i <- sprintf("%02d", wz$syllable_i)
  expect_true(wt(wz))
  wz2 <- wz; wz2$tone <- paste0(wz2$tone, "_", as.integer(wz2$syllable_i))
  expect_false(wt(wz2))
  # The note names no example label (labels vary from file to file) and no
  # column in its first sentence
  m <- mk(list("T1", c("T1", "T1"), c("T1T4", "T1T4"), c("T2T3", "T2T3")))
  expect_true(wt(m))
  txt <- env$t01_tone_text(m, "syllable_t01", "token", "tone", html = FALSE)
  expect_match(txt, "The Tone variable is the same on every syllable of each word, so", fixed = TRUE)
  expect_no_match(txt, "(as ", fixed = TRUE)
  # Column and tier names from the data are escaped in the HTML: the tone
  # column, and the tier's name in its unit word
  mh <- m; names(mh)[names(mh) == "tone"] <- "t<b>"
  html <- env$t01_tone_text(mh, "syllable_t01", "token", "t<b>")
  expect_match(html, "<code>t&lt;b&gt;</code>", fixed = TRUE)
  expect_no_match(html, "<b>", fixed = TRUE)
  html <- env$t01_tone_text(m, "s<b>_t01", "token", "tone")
  expect_match(html, "every s&lt;b&gt; part of each word", fixed = TRUE)
  expect_no_match(html, "<b>", fixed = TRUE)
  # When the parts are words, they make up an utterance
  expect_match(env$t01_tone_text(m, "word_t01", "token", "tone", html = FALSE),
               "is the same on every word of each utterance, so each tone's contour would pool the",
               fixed = TRUE)
  # Plurals: nuclei and feet
  expect_identical(env$set_unit_plural("nucleus"), "nuclei")
  expect_identical(env$set_unit_plural("foot"), "feet")
  expect_identical(env$set_unit_plural("syllable"), "syllables")
  expect_identical(env$set_unit_plural("phone part"), "phone parts")
  expect_match(txt, paste("pick syllable_tone, the word's tone with the syllable's place, as the Tone.",
                          "Normalise adds it when it normalises time by the syllable tier, with tone",
                          "as its Tone category."), fixed = TRUE)
})

test_that("word tones: labels that give each syllable's place, split and joined", {
  env <- sum_app_env()
  d <- sum_disyl_fixture()
  # Normalise's <tier>_tone follows <tier>_i: word tones. The word's own tone does not.
  expect_true(env$word_tone_labels(d, "syllable_tone"))
  expect_false(env$word_tone_labels(d, "tone"))
  expect_false(env$word_tone_labels(d, "no_such_column"))
  expect_false(env$word_tone_labels(NULL, "syllable_tone"))
  # One-syllable words only: no word has two places
  expect_false(env$word_tone_labels(data.frame(tone = c("T1_1", "T2_1"), syllable_i = 1), "tone"))
  # Labels that only look alike (tone_1 to tone_4) do not follow a <set>_i
  expect_false(env$word_tone_labels(data.frame(tone = c("tone_1", "tone_4", "tone_2"), syllable_i = 1),
                                    "tone"))
  # Zero-padded places count as numbers
  expect_true(env$word_tone_labels(data.frame(tone = c("T1T4_01", "T1T4_02"), syllable_i = 1:2), "tone"))

  parts <- env$split_word_tones(c("T1T4_2", "T1T4_1", "T3", NA, ""))
  expect_identical(parts$tone, c("T1T4_2", "T1T4_1", "T3"))
  expect_identical(parts$word, c("T1T4", "T1T4", "T3"))
  expect_identical(parts$part, c(2L, 1L, 1L))

  # A syllable with no numeral is "?", and its place is listed
  w <- env$join_word_numerals(env$split_word_tones(c("T2T1_1", "T2T1_2", "T1T4_1", "T1T4_2")),
                              tone = c("T1T4_1", "T1T4_2", "T2T1_1"),
                              refline = c("55", "51", "25"), interval = c("55", "51", "35"))
  expect_identical(w$word, c("T1T4", "T2T1"))
  expect_identical(w$refline, c("55-51", "25-?"))
  expect_identical(w$interval, c("55-51", "35-?"))
  expect_identical(w$missing, c("", "2"))
  expect_identical(w$n, c(2L, 2L))
  expect_match(w$ref_letters[2], " ?", fixed = TRUE)
})

test_that("Summarise joins each word tone's numerals and lists its syllables under it", {
  env <- sum_app_env()
  d <- sum_disyl_fixture()
  srv <- sum_bind(env, dataset = shiny::reactiveVal(d), normalised_data = shiny::reactiveVal(d))
  shiny::testServer(srv, {
    session$setInputs(sum_source = "normalised", sum_norm_token_var = "syllable_position",
                      sum_norm_f0_var = "f0", sum_norm_time_var = "syllable_t01",
                      sum_norm_tone_var = "syllable_tone", sum_boundary_tol = 0.1,
                      sum_turn_threshold = 0.5, sum_button = 1)
    res <- sum_result()
    expect_identical(res$word_tone, c("T1T4", "T1T4", "T2T1", "T2T1"))
    expect_identical(res$syllable, c(1L, 2L, 1L, 2L))
    w <- sum_params()$words
    expect_identical(w$word, c("T1T4", "T2T1"))
    expect_identical(w$refline, c("55-51", "25-55"))
    expect_identical(w$interval, c("55-51", "25-55"))
    html <- sum_html(output$summarise_summary)
    expect_match(html, "Word tones:", fixed = TRUE)
    expect_match(html, "Each syllable:", fixed = TRUE)
    expect_match(html, "55-51", fixed = TRUE)
    expect_match(html, 'rowspan="2"', fixed = TRUE)
    expect_match(html, "give each syllable's place in its word, such as T1T4_1", fixed = TRUE)
    # No syllable shares a numeral here: no table of shares, no outline
    expect_no_match(html, "Shared at each syllable", fixed = TRUE)
    expect_no_match(html, "chao-shared", fixed = TRUE)

    # The menu over the plot: both word tones, no note for so few
    pick <- sum_html(output$sum_word_pick)
    expect_match(pick, "Word tones in the plot", fixed = TRUE)
    expect_match(pick, '"maxItems":10', fixed = TRUE)
    expect_error(output$sum_word_pick_note)
    expect_identical(sum_word_show(), c("T1T4", "T2T1"))
    session$setInputs(sum_plot_words = "T2T1")
    expect_identical(sum_word_show(), "T2T1")
    expect_identical(sum_plot_data()$words$show, "T2T1")
    # The plot draws, syllables in sequence, at the height for word tones
    png <- tempfile(fileext = ".png")
    grDevices::png(png, width = 980, height = 800)
    expect_no_error(draw_sum_plot())
    grDevices::dev.off()
    session$setInputs(sum_plot_words = character(0))
    expect_identical(sum_word_show(), c("T1T4", "T2T1"))

    # The CSV: each word tone's joined numerals on its syllables' rows
    tab <- utils::read.csv(output$sum_download_csv, check.names = FALSE, stringsAsFactors = FALSE)
    expect_true(all(c("Word tone", "Syllable", "Word Ref Numeral", "Word Int Numeral") %in% names(tab)))
    expect_identical(tab[["Word Ref Numeral"]], c("55-51", "55-51", "25-55", "25-55"))

    # The R code joins them too, and lists the shared numerals
    session$setInputs(sum_show_code = 1)
    code <- sum_html(output$summarise_r_code)
    expect_match(code, "Step 6: Word tones", fixed = TRUE)
    expect_match(code, "Shared at each syllable", fixed = TRUE)
  })
})

test_that("Summarise lists and outlines the numerals word tones share at a syllable", {
  env <- sum_app_env()
  # T1T1 shares its first syllable with T1T4 (55) and its second with T2T1 (55)
  d <- sum_disyl_fixture(c("T1T4", "T2T1", "T1T1"))
  srv <- sum_bind(env, dataset = shiny::reactiveVal(d), normalised_data = shiny::reactiveVal(d))
  shiny::testServer(srv, {
    session$setInputs(sum_source = "normalised", sum_norm_token_var = "syllable_position",
                      sum_norm_f0_var = "f0", sum_norm_time_var = "syllable_t01",
                      sum_norm_tone_var = "syllable_tone", sum_boundary_tol = 0.1,
                      sum_turn_threshold = 0.5, sum_button = 1)
    expect_identical(sum_params()$words$refline, c("55-55", "55-51", "25-55"))
    html <- sum_html(output$summarise_summary)
    expect_match(html, "Shared at each syllable:", fixed = TRUE)
    expect_match(html, "Where the tones differ, they may merge at that syllable, as in tone sandhi.",
                 fixed = TRUE)
    txt <- gsub("\\s+", " ", gsub("<[^>]+>", " ", html))
    expect_match(txt, "1 55 T1T1, T1T4 T1T1, T1T4", fixed = TRUE)
    expect_match(txt, "2 55 T1T1, T2T1 T1T1, T2T1", fixed = TRUE)
    # The syllable table outlines them, with the word tones in the title
    expect_match(html, "Word tone T1T4 has the same numeral at syllable 1 by this method.", fixed = TRUE)
    expect_match(html, "Word tone T1T1 has the same numeral at syllable 2 by this method.", fixed = TRUE)
    # The outline key covers both tables
    expect_match(html, "or in the syllable table, the same numeral at that syllable", fixed = TRUE)
    # No two whole word tones are the same, so the word-tone table has no outline
    word_part <- sub("Shared at each syllable.*$", "", html)
    expect_no_match(word_part, "chao-shared", fixed = TRUE)
  })
})

test_that("Summarise shows at most as many word tones as the plot has colours", {
  env <- sum_app_env()
  cap <- length(env$.chao_style$tones)
  expect_identical(cap, 10L)
  # Twelve made-up word tones of two syllables, one token each
  wt <- sprintf("W%02d", 1:12)
  tt <- seq(0, 1, length.out = 11)
  d <- do.call(rbind, lapply(seq_along(wt), function(w) do.call(rbind, lapply(1:2, function(i)
    data.frame(token = sprintf("%s_%d", wt[w], i), tone = sprintf("%s_%d", wt[w], i),
               syllable_i = i, time = tt, f0 = 150 + 5 * w + 20 * i * tt)))))
  srv <- sum_bind(env, dataset = shiny::reactiveVal(d), normalised_data = shiny::reactiveVal(d))
  shiny::testServer(srv, {
    session$setInputs(sum_source = "raw_hz", sum_raw_token_var = "token", sum_raw_f0_var = "f0",
                      sum_raw_time_var = "time", sum_raw_tone_var = "tone",
                      sum_raw_speaker_var = ".none", sum_boundary_tol = 0.1,
                      sum_turn_threshold = 0.5, sum_button = 1)
    expect_identical(sum_params()$words$word, wt)
    pick <- sum_html(output$sum_word_pick)
    expect_match(pick, '"maxItems":10', fixed = TRUE)
    expect_match(sum_html(output$sum_word_pick_note),
                 paste("The plot shows the first 8 of the 12 word tones. Pick up to 10 to compare",
                       "here, so that each has a colour of its own. The tables list them all."),
                 fixed = TRUE)
    expect_identical(sum_word_show(), wt[1:8])
    # Past the cap, the first ten picks
    session$setInputs(sum_plot_words = rev(wt))
    expect_identical(sum_word_show(), rev(wt)[1:10])
  })
})

test_that("word tones need one syllable per token", {
  env <- sum_app_env()
  d <- sum_disyl_fixture()
  expect_true(env$tokens_one_place(d, "syllable_position", "syllable_tone"))
  expect_false(env$tokens_one_place(d, "token", "syllable_tone"))
  expect_false(env$tokens_one_place(d, "no_such_column", "syllable_tone"))
  expect_true(env$word_tone_labels(d, "syllable_tone", "syllable_position"))
  expect_false(env$word_tone_labels(d, "syllable_tone", "token"))
  expect_identical(env$word_tone_set(d, "syllable_tone"), "syllable")
  # One stray row with another word tone's label at the same place: still
  # one syllable per token
  ds <- d
  ds$syllable_tone[which(ds$syllable_position == ds$syllable_position[1])[1]] <- "T2T1_1"
  expect_true(env$word_tone_labels(ds, "syllable_tone", "syllable_position"))
  # Whole words as tokens: a token's contour takes one label, so the
  # numerals would describe whole words under one syllable's label. Refused,
  # with what to pick instead
  srv <- sum_bind(env, dataset = shiny::reactiveVal(d), normalised_data = shiny::reactiveVal(d))
  shiny::testServer(srv, {
    env$toasts <- list()
    session$setInputs(sum_source = "normalised", sum_norm_token_var = "token",
                      sum_norm_f0_var = "f0", sum_norm_time_var = "time",
                      sum_norm_tone_var = "syllable_tone", sum_boundary_tol = 0.1,
                      sum_turn_threshold = 0.5, sum_button = 1)
    expect_null(sum_params())
    expect_null(sum_result())
    expect_length(env$toasts, 0)
    expect_match(sum_html(output$sum_norm_word_note),
                 paste("The Tone labels each syllable, but some tokens hold several syllables.",
                       "Pick <code>syllable_position</code> as the Token ID and",
                       "<code>syllable_t01</code> as the time."), fixed = TRUE)
    expect_match(sum_html(output$sum_run_note), "Convert gives no numerals while the warning above shows.", fixed = TRUE)
    # Each token one syllable: no box, and numerals
    session$setInputs(sum_norm_token_var = "syllable_position", sum_norm_time_var = "syllable_t01",
                      sum_button = 2)
    expect_null(output$sum_norm_word_note)
    expect_null(output$sum_run_note)
    expect_false(is.null(sum_result()))
  })
  # Curated data has the Start page's token, so the advice names it
  cd <- d
  attr(cd, "curate_vars") <- list(token = "token", tone = "syllable_tone")
  env2 <- sum_app_env()
  srv2 <- sum_bind(env2, dataset = shiny::reactiveVal(d), curated_data = shiny::reactiveVal(cd),
                   start_cols = shiny::reactiveVal(list(token = "token", time = "time", f0 = "f0")))
  shiny::testServer(srv2, {
    env2$toasts <- list()
    session$setInputs(sum_source = "curated", sum_boundary_tol = 0.1,
                      sum_turn_threshold = 0.5, sum_button = 1)
    expect_null(sum_result())
    expect_length(env2$toasts, 0)
    expect_match(sum_html(output$sum_cur_stop_note),
                 paste("The Tone labels each syllable, but some tokens hold several syllables.",
                       "Set <code>syllable_position</code> as the token on the Start page, or use",
                       "Curated + normalised f0 with <code>syllable_position</code> as the Token ID",
                       "and <code>syllable_t01</code> as the time."), fixed = TRUE)
    expect_match(sum_html(output$sum_run_note), "Convert gives no numerals while the warning above shows.", fixed = TRUE)
  })
  # One syllable per token with the word's own tone pools them on raw time:
  # the stop says where Curated data's columns are set
  cd3 <- d
  attr(cd3, "curate_vars") <- list(token = "syllable_position", tone = "tone")
  env3 <- sum_app_env()
  srv3 <- sum_bind(env3, dataset = shiny::reactiveVal(d), curated_data = shiny::reactiveVal(cd3),
                   start_cols = shiny::reactiveVal(list(token = "syllable_position", time = "time",
                                                        f0 = "f0")))
  shiny::testServer(srv3, {
    env3$toasts <- list()
    session$setInputs(sum_source = "curated", sum_boundary_tol = 0.1,
                      sum_turn_threshold = 0.5, sum_button = 1)
    expect_null(sum_result())
    expect_length(env3$toasts, 0)
    expect_match(sum_html(output$sum_cur_stop_note),
                 paste("pick <code>syllable_tone</code>, the word&rsquo;s tone with the",
                       "syllable&rsquo;s place, as the Tone. Curated data takes its token from the",
                       "Start page and its Tone from Curate, so set them there, or use the Curated +",
                       "normalised f0 source."), fixed = TRUE)
    expect_match(sum_html(output$sum_run_note), "Convert gives no numerals while the warning above shows.", fixed = TRUE)
  })
})

test_that("word tones: the R code, spaced and blank labels, and a word tone with no contour", {
  env <- sum_app_env()
  d <- sum_disyl_fixture(c("T1T4", "T2T1", "T4T1"))
  # No contour for T1T4's second syllable, nor for any syllable of T4T1
  d$f0[d$syllable_tone %in% c("T1T4_2", "T4T1_1", "T4T1_2")] <- NA
  # Spaces around the labels of one syllable token, and one word with no label
  d$syllable_tone[d$syllable_position == "w06_1"] <- "T2T1_1 "
  blank <- d[d$token == "w07", ]
  blank$token <- "w99"; blank$syllable_position <- paste0("w99_", blank$syllable_i)
  blank$syllable_tone <- ""
  d <- rbind(d, blank)
  f <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(d, f, row.names = FALSE)
  srv <- sum_bind(env, dataset = shiny::reactiveVal(d), normalised_data = shiny::reactiveVal(d))
  shiny::testServer(srv, {
    suppressMessages(session$setInputs(sum_source = "normalised", dataset_name = sub("\\.csv$", "", f),
                      sum_norm_token_var = "syllable_position",
                      sum_norm_f0_var = "f0", sum_norm_time_var = "syllable_t01",
                      sum_norm_tone_var = "syllable_tone", sum_boundary_tol = 0.1,
                      sum_turn_threshold = 0.5, sum_button = 1))
    w <- sum_params()$words
    expect_setequal(w$word, c("T1T4", "T2T1", "T4T1"))
    ref <- stats::setNames(w$refline, w$word)
    expect_match(ref[["T1T4"]], "^[1-5]+-[?]$")
    expect_identical(ref[["T4T1"]], "?-?")
    # The spaced labels are the same syllable, and the blank word is left out
    expect_true(all(c("T2T1_1", "T2T1_2") %in% sum_result()$tone))
    expect_false(any(c("", "T2T1_1 ") %in% sum_result()$tone))
    expect_no_error(sum_html(output$summarise_summary))
    # The R code gives the same word tones, "?" included
    session$setInputs(sum_show_code = 1)
    lines <- strsplit(sum_code(output$summarise_r_code), "\n", fixed = TRUE)[[1]]
    lines <- lines[!grepl("^(library\\(|stopifnot\\()", lines)]
    run <- new.env(parent = globalenv())
    suppressMessages(utils::capture.output(eval(parse(text = lines), envir = run)))
    got <- stats::setNames(run$word_summary$refline, run$word_summary$word_tone)
    expect_identical(got[names(ref)], ref)
    # Read from 10% to 90%, with only the word tone that has no contour: its
    # two empty panels draw
    suppressMessages(session$setInputs(sum_start_at = 10, sum_end_at = 90, sum_button = 2))
    session$setInputs(sum_plot_words = "T4T1")
    grDevices::pdf(NULL); on.exit(grDevices::dev.off())
    expect_no_error(draw_sum_plot())
  })
})

test_that("fits mark word tones, and pooled syllables on every axis that rescales them", {
  env <- sum_app_env()
  d <- sum_disyl_fixture()
  p <- data.frame(time = 0, tone = "x", f0_predicted = 1)
  mark <- function(...) env$fit_word_marks(p, d, ...)
  # The word's own tone (T1T4) with one syllable per token: each syllable is
  # put on 0-1, so the curves pool them, whatever the time column
  expect_identical(attr(mark("syllable_t01", "syllable_position", "tone"), "pooled"), "tone")
  expect_identical(attr(mark("time", "syllable_position", "tone"), "pooled"), "tone")
  expect_identical(attr(mark("syllable_tseq", "syllable_position", "tone"), "pooled"), "tone")
  # GAMM keeps a sequential axis in sequence, and whole words as tokens are
  # whole-word curves
  expect_null(attr(mark("syllable_tseq", "syllable_position", "tone", sequential = TRUE), "pooled"))
  expect_null(attr(mark("time", "token", "tone"), "pooled"))
  # The tabs say so
  note <- function(...) paste(as.character(env$t01_word_tone_note(d, ...)), collapse = "")
  expect_match(note("time", "syllable_position", "tone", "curve"), "syllable_tone", fixed = TRUE)
  expect_identical(note("syllable_tseq", "syllable_position", "tone", "smooth", sequential = TRUE), "")
  # Word tones: one syllable per token, or whole words on a <set>_t01, where
  # each label's curve runs from 0 to 1 all the same
  m <- mark("syllable_t01", "token", "syllable_tone")
  expect_true(attr(m, "word_tones"))
  expect_identical(attr(m, "word_col"), "syllable_tone")
  expect_setequal(attr(m, "word_labels"), unique(d$syllable_tone))
  expect_false(attr(mark("time", "token", "syllable_tone"), "word_tones"))
  expect_true(attr(mark("time", "syllable_position", "syllable_tone"), "word_tones"))
  # A 0-1 column the fit uses as it is: syllable tokens keep their place in
  # the word on time_prop, so nothing pools, and a syllable's curve is only
  # part of the axis, so no word tones either
  wd <- d
  wd$time_prop <- stats::ave(wd$time, wd$token, FUN = function(x) (x - min(x)) / (max(x) - min(x)))
  m <- env$fit_word_marks(p, wd, "time_prop", "syllable_position", "tone")
  expect_null(attr(m, "pooled"))
  expect_false(attr(env$fit_word_marks(p, wd, "time_prop", "syllable_position", "syllable_tone"),
                    "word_tones"))
  # A token_t01 made with one token per syllable: each syllable on 0-1, so
  # the word's own tone pools them
  wd$token_t01 <- stats::ave(wd$time, wd$syllable_position,
                             FUN = function(x) (x - min(x)) / (max(x) - min(x)))
  expect_identical(attr(env$fit_word_marks(p, wd, "token_t01", "syllable_position", "tone"), "pooled"),
                   "tone")
  # Another tier's <tier>_t01 (the whole word here) with the syllables'
  # labels: each label's curve is only part of it, so no word tones
  wd$word_t01 <- wd$time_prop; wd$word_i <- 1L
  expect_false(attr(env$fit_word_marks(p, wd, "word_t01", "token", "syllable_tone"), "word_tones"))
  # A hand-made per-syllable 0-1 column named like a landmark axis, with no
  # set behind it, is judged as any other column the fit uses as it is
  wd$my_t01 <- wd$token_t01
  expect_identical(attr(env$fit_word_marks(p, wd, "my_t01", "syllable_position", "tone"), "pooled"),
                   "tone")
  # Another tier's sequence with syllable tokens: GCA rescales each syllable,
  # so the word's own tone pools them; the set comes from the token
  wd$word_tseq <- wd$time_prop
  expect_identical(env$fit_t01_col(wd, "word_tseq", "syllable_position"), "syllable_t01")
  expect_identical(attr(env$fit_word_marks(p, wd, "word_tseq", "syllable_position", "tone"), "pooled"),
                   "tone")
  # A tier aligned with the syllable tier (the same interval numbers, and its
  # column first): the labels' own set still counts, on syllable_t01
  wa <- cbind(lexton_i = wd$syllable_i, wd)
  expect_setequal(env$word_tone_sets(wa, "syllable_tone"), c("lexton", "syllable"))
  expect_identical(env$word_tone_set(wa, "syllable_tone"), "syllable")
  expect_true(attr(env$fit_word_marks(p, wa, "syllable_t01", "syllable_position", "syllable_tone"),
                   "word_tones"))
  # Mostly monosyllables on a 0-1 column used as it is: the syllables of the
  # longer words still cover only their part, so no token is put on 0-1 of
  # its own as a whole
  mono <- do.call(rbind, lapply(1:12, function(k)
    data.frame(tok = sprintf("m%02d_1", k), time_prop = seq(0, 1, length.out = 11))))
  di <- do.call(rbind, lapply(1:4, function(k) rbind(
    data.frame(tok = sprintf("d%02d_1", k), time_prop = seq(0, 0.44, length.out = 11)),
    data.frame(tok = sprintf("d%02d_2", k), time_prop = seq(0.56, 1, length.out = 11)))))
  expect_false(env$fit_unit_per_token(rbind(mono, di), "time_prop", "tok"))
  expect_true(env$fit_unit_per_token(mono, "time_prop", "tok"))
  # Few disyllables among many monosyllables, on a token_t01 made per word:
  # the second syllables decide, and they cover only their part of it
  mkw <- function(w, n, tn) do.call(rbind, lapply(seq_len(n), function(i) {
    tt <- seq(0, 1, length.out = 11)
    data.frame(token = w, syllable_i = i, syllable_position = sprintf("%s_%d", w, i),
               tone = tn, syllable_tone = sprintf("%s_%d", tn, i), syllable_t01 = tt,
               time = (i - 1) * 0.2 + tt * 0.18, f0 = 200)
  }))
  dd <- rbind(do.call(rbind, lapply(1:72, function(k) mkw(sprintf("m%02d", k), 1, c("T1", "T4")[k %% 2 + 1]))),
              do.call(rbind, lapply(1:4, function(k) mkw(sprintf("d%02d", k), 2, "T1T4"))))
  dd$token_t01 <- stats::ave(dd$time, dd$token, FUN = function(x) (x - min(x)) / (max(x) - min(x)))
  expect_null(attr(env$fit_word_marks(p, dd, "token_t01", "syllable_position", "tone"), "pooled"))
  expect_false(attr(env$fit_word_marks(p, dd, "token_t01", "syllable_position", "syllable_tone"),
                    "word_tones"))
  expect_true(env$fit_unit_per_token(dd, "token_t01", "syllable_position"))
  expect_false(env$fit_unit_per_token(dd, "token_t01", "syllable_position",
                                      later = dd$syllable_i >= 2))
  # On raw time the fit rescales each syllable: pooled, and word tones
  expect_identical(attr(env$fit_word_marks(p, dd, "time", "syllable_position", "tone"), "pooled"), "tone")
  expect_true(attr(env$fit_word_marks(p, dd, "time", "syllable_position", "syllable_tone"), "word_tones"))
  # A set with only <set>_start and <set>_end (a vowel tier normalised on
  # its own) is judged as any 0-1 column, through the syllables
  dv <- dd; dv$vowel_t01 <- dv$syllable_t01; dv$vowel_start <- 0; dv$vowel_end <- 1
  expect_false(env$landmark_t01(dv, "vowel_t01"))
  expect_true(env$landmark_t01(dv, "syllable_t01"))
  expect_identical(attr(env$fit_word_marks(p, dv, "vowel_t01", "syllable_position", "tone"), "pooled"),
                   "tone")
  expect_true(attr(env$fit_word_marks(p, dv, "vowel_t01", "syllable_position", "syllable_tone"),
                   "word_tones"))
  # With vowel_i from F0 Extraction too (none on onset rows): each vowel is
  # still on 0-1, so the word view stays, and the word's tone still pools
  dv$vowel_i <- ifelse(dv$syllable_t01 < 0.2, NA, dv$syllable_i)
  expect_true(env$landmark_t01(dv, "vowel_t01"))
  expect_true(attr(env$fit_word_marks(p, dv, "vowel_t01", "syllable_position", "syllable_tone"),
                   "word_tones"))
  expect_identical(attr(env$fit_word_marks(p, dv, "vowel_t01", "syllable_position", "tone"), "pooled"),
                   "tone")
  # A phone tier with two phones in some syllables: each phone starts again
  # at 0, so a syllable's curve lays them over each other, and no word view
  dp <- dd
  dp$phone_i <- ifelse(grepl("^d", dp$token) & dp$syllable_t01 >= 0.3, 2L, 1L)
  dp$phone_t01 <- stats::ave(dp$syllable_t01, dp$syllable_position, dp$phone_i,
                             FUN = function(x) (x - min(x)) / (max(x) - min(x)))
  expect_identical(env$t01_parts(dp, "phone_t01", "syllable_position"), 2L)
  expect_false(attr(env$fit_word_marks(p, dp, "phone_t01", "syllable_position", "syllable_tone"),
                    "word_tones"))
  # Whole words on syllable_t01 with the word's own tone: GCA's note warns,
  # as Summarise refuses the fit
  expect_match(note("syllable_t01", "token", "tone", "curve"), "would pool the syllables", fixed = TRUE)
  # CJK characters are counted by code point, the extensions too
  expect_identical(env$cjk_count(c("T1", "\u4e00\u4e8c", NA, intToUtf8(0x28862))), c(0L, 2L, 0L, 1L))
})

test_that("a word tone's syllable with no contour is ?, its last one too", {
  env <- sum_app_env()
  d <- sum_disyl_fixture()
  # No f0 on any second syllable of T2T1: no contour for T2T1_2
  d$f0[d$syllable_tone %in% "T2T1_2"] <- NA
  srv <- sum_bind(env, dataset = shiny::reactiveVal(d), normalised_data = shiny::reactiveVal(d))
  shiny::testServer(srv, {
    suppressMessages(session$setInputs(sum_source = "normalised", sum_norm_token_var = "syllable_position",
                      sum_norm_f0_var = "f0", sum_norm_time_var = "syllable_t01",
                      sum_norm_tone_var = "syllable_tone", sum_boundary_tol = 0.1,
                      sum_turn_threshold = 0.5, sum_button = 1))
    w <- sum_params()$words
    expect_identical(w$refline, c("55-51", "25-?"))
    expect_identical(w$missing, c("", "2"))
    expect_identical(w$n, c(2L, 2L))
    expect_match(sum_html(output$summarise_summary), "A ? marks a syllable with too little f0", fixed = TRUE)
    # Shown alone, T2T1 still has a panel for each syllable
    session$setInputs(sum_plot_words = "T2T1")
    pd <- sum_plot_data()
    expect_true("T2T1_2" %in% pd$words$parts$tone)
    png <- tempfile(fileext = ".png")
    grDevices::png(png, width = 980, height = 800)
    g <- env$plot_chao_panels(pd$pdat, pd$ref_point_df, pd$int_point_df, pd$tol,
                              read = pd$read, words = pd$words)
    grDevices::dev.off()
    labels <- function(x) {
      if (inherits(x, "text")) return(as.character(x$label))
      kids <- c(if (!is.null(x$grobs)) x$grobs, if (!is.null(x$children)) as.list(x$children))
      unlist(lapply(kids, labels))
    }
    labs <- labels(g)
    expect_true("Syllable 2" %in% labs)
    expect_true("25-?" %in% labs)
  })
  # A fit marks its word tones and gives the data's labels, so a syllable
  # with no curve is "?" there too
  gamm_pred <- shiny::reactiveVal(NULL)
  srv <- sum_bind(env, dataset = shiny::reactiveVal(d), gamm_pred_data = gamm_pred)
  shiny::testServer(srv, {
    tt <- seq(0, 1, length.out = 21)
    p <- data.frame(time = rep(tt, 3), tone = rep(c("T1T4_1", "T1T4_2", "T2T1_1"), each = 21),
                    f0_predicted = c(rep(250, 21), 250 - 130 * tt, 160 + 90 * tt^2))
    attr(p, "word_tones") <- TRUE
    attr(p, "word_labels") <- c("T1T4_1", "T1T4_2", "T2T1_1", "T2T1_2")
    gamm_pred(p)
    session$setInputs(sum_source = "gamm", sum_boundary_tol = 0.1, sum_turn_threshold = 0.5,
                      sum_button = 1)
    expect_identical(sum_params()$words$refline, c("55-51", "25-?"))
    # The R code names the labels of the data the fit used, so it gives "?"
    # too, whatever data it reads
    session$setInputs(sum_show_code = 1)
    code <- sum_code(output$summarise_r_code)
    expect_match(code, 'labels <- unique(c(pred_tones,\n  c("T1T4_1", "T1T4_2", "T2T1_1", "T2T1_2")))',
                 fixed = TRUE)
    expect_match(code, 'pred <- pred[grepl("_[0-9]+$", trimws(as.character(pred$tone))), ]', fixed = TRUE)
    # A blank-label curve high above the others: left out, so the numerals stay
    p2 <- rbind(p, data.frame(time = tt, tone = "", f0_predicted = 400))
    attributes(p2)[c("word_tones", "word_labels")] <- list(TRUE, c(attr(p, "word_labels"), ""))
    gamm_pred(p2)
    session$setInputs(sum_button = 2)
    expect_identical(sum_params()$words$refline, c("55-51", "25-?"))
    expect_false("" %in% sum_result()$tone)
    # Two curves for one syllable, from labels that differ only in spaces:
    # refused, with the labels named
    p3 <- rbind(p, data.frame(time = tt, tone = "T1T4_1 ", f0_predicted = 240))
    attributes(p3)[c("word_tones", "word_labels")] <- list(TRUE, c(attr(p, "word_labels"), "T1T4_1 "))
    env$toasts <- list()
    gamm_pred(p3)
    session$flushReact()
    expect_match(sum_html(output$sum_fit_note),
                 paste('The GAMM fit has a curve of its own for each of "T1T4_1", "T1T4_1 ", labels',
                       "that differ only in spaces. Remove the spaces around the labels in the data,",
                       "then fit again."), fixed = TRUE)
    expect_match(sum_html(output$sum_run_note), "Convert gives no numerals while the warning above shows.", fixed = TRUE)
    session$setInputs(sum_button = 3)
    expect_null(sum_result())
    expect_length(env$toasts, 0)
  })
})

test_that("the whole-word stop says where the columns come from when the data has none", {
  env <- sum_app_env()
  d <- sum_disyl_fixture()
  d$lab <- d$syllable_tone
  d$syllable_position <- d$syllable_t01 <- d$syllable_tone <- NULL
  ds <- shiny::reactiveVal(d)
  srv <- sum_bind(env, dataset = ds)
  shiny::testServer(srv, {
    env$toasts <- list()
    session$setInputs(sum_source = "raw_hz", sum_raw_token_var = "token", sum_raw_f0_var = "f0",
                      sum_raw_time_var = "time", sum_raw_tone_var = "lab",
                      sum_raw_speaker_var = ".none", sum_boundary_tol = 0.1,
                      sum_turn_threshold = 0.5, sum_button = 1)
    expect_null(sum_result())
    expect_length(env$toasts, 0)
    expect_match(sum_html(output$sum_raw_word_note),
                 paste("The Tone labels each syllable, but some tokens hold several syllables.",
                       "Normalise time by the syllable tier in Normalise, then pick",
                       "<code>syllable_position</code> as the Token ID and <code>syllable_t01</code>",
                       "as the time on the Normalised f0 source."), fixed = TRUE)
    expect_match(sum_html(output$sum_run_note), "Convert gives no numerals while the warning above shows.", fixed = TRUE)
    # The Time menu's box comes first: with whole words on a <set>_t01 the
    # Tone menu shows none
    ds(sum_disyl_fixture())
    session$setInputs(sum_raw_time_var = "syllable_t01", sum_raw_tone_var = "syllable_tone")
    expect_match(sum_html(output$sum_raw_t01_note), "starts again at 0 in each syllable", fixed = TRUE)
    expect_null(output$sum_raw_word_note)
    expect_match(sum_html(output$sum_run_note), "Convert gives no numerals while the warning above shows.", fixed = TRUE)
  })
})

test_that("a new Run keeps the user's word-tone picks, and makes the app's own pick again", {
  env <- sum_app_env()
  mk <- function(ids) {
    tt <- seq(0, 1, length.out = 11)
    do.call(rbind, lapply(ids, function(w) do.call(rbind, lapply(1:2, function(i)
      data.frame(token = sprintf("W%02d_%d", w, i), tone = sprintf("W%02d_%d", w, i),
                 syllable_i = i, time = tt, f0 = 150 + 5 * w + 20 * i * tt)))))
  }
  data <- shiny::reactiveVal(mk(c(2, 4, 6, 9, 11)))
  srv <- sum_bind(env, dataset = data)
  shiny::testServer(srv, {
    run <- function(n) session$setInputs(sum_source = "raw_hz", sum_raw_token_var = "token",
                                         sum_raw_f0_var = "f0", sum_raw_time_var = "time",
                                         sum_raw_tone_var = "tone", sum_raw_speaker_var = ".none",
                                         sum_boundary_tol = 0.1, sum_turn_threshold = 0.5,
                                         sum_button = n)
    run(1)
    five <- sprintf("W%02d", c(2, 4, 6, 9, 11))
    expect_identical(sum_word_show(), five)
    # The browser sends back the menu's first value
    session$setInputs(sum_plot_words = five)
    # More word tones: the app's own pick is made again, the first 8
    data(mk(1:12))
    run(2)
    expect_identical(sum_word_show(), sprintf("W%02d", 1:8))
    expect_match(sum_html(output$sum_word_pick_note), "The plot shows the first 8 of the 12 word tones.",
                 fixed = TRUE)
    # The user's picks stay over a new Run, here with one more word tone
    session$setInputs(sum_plot_words = c("W12", "W03"))
    expect_identical(sum_word_show(), c("W12", "W03"))
    data(mk(1:13))
    run(3)
    expect_identical(sum_word_show(), c("W12", "W03"))
    pick <- sum_html(output$sum_word_pick)
    expect_match(sum_html(output$sum_word_pick_note),
                 "The plot shows the word tones picked here, of 13 in all.", fixed = TRUE)
    expect_match(pick, '<option value="W12" selected>', fixed = TRUE)
    expect_no_match(pick, '<option value="W01" selected>', fixed = TRUE)
    # Cleared: the first ones again, and the note says so
    session$setInputs(sum_plot_words = character(0))
    expect_identical(sum_word_show(), sprintf("W%02d", 1:8))
    expect_match(sum_html(output$sum_word_pick_note), "The plot shows the first 8 of the 13 word tones.",
                 fixed = TRUE)
    # A Run with one word tone draws no menu, so the menu's last value stays
    # in the browser. The next Run goes by the picks the app holds, not by it.
    session$setInputs(sum_plot_words = "W04")
    data(mk(2)); run(4)
    expect_identical(sum_word_show(), "W02")
    data(mk(c(2, 4, 6, 9, 11))); run(5)
    expect_identical(sum_word_show(), five)
  })
})

# ---- The whole contour: levels at the onset, the turns and the offset --------

test_that("Summarise's whole contour of single syllables on syllable_tseq places each as one", {
  # Each token one syllable (syllable_position), the second ones from 1 to 2
  # on the axis: each tone is one syllable, with no note about them
  env <- sum_app_env()
  d <- sum_disyl_fixture()
  f <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(d, f, row.names = FALSE)
  srv <- sum_bind(env, dataset = shiny::reactiveVal(d), normalised_data = shiny::reactiveVal(d))
  shiny::testServer(srv, {
    session$setInputs(sum_source = "normalised", dataset_name = sub("\\.csv$", "", f),
                      sum_norm_token_var = "syllable_position", sum_norm_f0_var = "f0",
                      sum_norm_time_var = "syllable_tseq", sum_norm_tone_var = "syllable_tone",
                      sum_boundary_tol = 0.1, sum_turn_threshold = 0.5, sum_reading = "whole",
                      sum_max_points = 6)
    suppressMessages(session$setInputs(sum_button = 1))
    lv <- sum_result()
    expect_true(length(lv$tone) >= 4)
    sb <- attr(lv, "segment_bounds")
    expect_setequal(names(sb), lv$tone)
    expect_true(all(lengths(sb) == 0))
    expect_no_match(sum_html(output$summarise_summary), "are not placed", fixed = TRUE)
  })
})

test_that("the Whole contour plot marks where the syllables meet, and numbers them when it can", {
  env <- sum_app_env()
  t <- seq(0, 1, length.out = 41)
  mc <- data.frame(tone = rep(c("A", "B"), each = 41), time = rep(t, 2),
                   f0_predicted = c(150 + 40 * sin(3 * pi * t), 150 + 40 * cos(2 * pi * t)))
  attr(mc, "segment_bounds") <- list(A = c(1, 2) / 3, B = numeric(0))
  lv <- contour_to_levels(mc)
  pd <- mc; pd$chao_ref <- (pd$f0_predicted - attr(lv, "f0_min")) /
    (attr(lv, "f0_max") - attr(lv, "f0_min")) * 4 + 1
  pd$tone <- factor(pd$tone, levels = lv$tone)
  grDevices::pdf(NULL); on.exit(grDevices::dev.off())
  vlines <- function(p) Filter(function(l) inherits(l$geom, "GeomVline"), p$layers)
  # Known for both: A's three syllables and B's one, each panel numbered
  p <- env$plot_whole_levels(pd, lv, unit = "word")
  expect_identical(p$scales$get_scales("x")$name, "Word (the times are shares of the whole contour)")
  expect_match(p$labels$subtitle, "Vertical dashed lines: word boundaries.", fixed = TRUE)
  b <- ggplot2::ggplot_build(p)
  pp <- b$layout$panel_params
  expect_identical(pp[[1]]$x$get_labels(), c("1", "2", "3"))
  expect_identical(pp[[2]]$x$get_labels(), "1")
  expect_equal(vlines(p)[[1]]$data$x, c(1, 2))
  # The rings, the chips and their times are on the same axis as the
  # contour: A's run from 0 to 3, at three times their share of the word
  layer_x <- function(cls) {
    i <- which(vapply(p$layers, function(l) inherits(l$geom, cls), NA))
    do.call(rbind, lapply(i, function(k) b$data[[k]][, c("PANEL", "x")]))
  }
  rings <- layer_x("GeomPoint"); chips <- layer_x("GeomLabel")
  expect_equal(range(rings$x[rings$PANEL == 1]), c(0, 3))
  expect_equal(sort(rings$x[rings$PANEL == 1]), sort(3 * lv$point_times[[1]]))
  expect_equal(sort(chips$x[chips$PANEL == 1]),
               sort(3 * (unlist(lv$t_start[1]) + unlist(lv$t_end[1])) / 2))
  expect_lte(max(rings$x[rings$PANEL == 2]), 1)
  expect_no_error(print(p))
  # Syllables of unequal length (as on syllable_tbound, with f0 late in the
  # first): each takes one unit, so the boundary is on 1 and the number 1
  # sits inside the first syllable
  uneven <- lv; attr(uneven, "segment_bounds") <- list(A = c(0.2, 0.6), B = numeric(0))
  pu <- env$plot_whole_levels(pd, uneven)
  expect_equal(vlines(pu)[[1]]$data$x, c(1, 2))
  bu <- ggplot2::ggplot_build(pu)
  expect_equal(bu$layout$panel_params[[1]]$x$breaks, c(0.5, 1.5, 2.5))
  ring_u <- bu$data[[which(vapply(pu$layers, function(l) inherits(l$geom, "GeomPoint"), NA))]]
  # (a time of 0.2 is at 1, 0.4 at 1.5 and 0.8 at 2.5)
  warp <- function(t) ifelse(t <= 0.2, t / 0.2, ifelse(t <= 0.6, 1 + (t - 0.2) / 0.4, 2 + (t - 0.6) / 0.4))
  expect_equal(sort(ring_u$x[ring_u$PANEL == 1]), sort(warp(lv$point_times[[1]])))
  # The contour itself runs over the same axis
  line_u <- bu$data[[which(vapply(pu$layers, function(l) inherits(l$geom, "GeomLine"), NA))[1]]]
  expect_equal(range(line_u$x[line_u$PANEL == 1]), c(0, 3))
  # Levels held over 0% to 20%, 40% to 60% and 80% to 100% of a word of
  # three syllables: their grey bars run over the same stretches of the
  # syllable axis (40% to 60% is 1.2 to 1.8, within the second syllable)
  th <- seq(0, 1, length.out = 101)
  hd <- data.frame(tone = "H", time = th,
                   f0_predicted = 150 + 60 * pmin(1, pmax(0, (th - 0.2) / 0.2), pmax(0, (0.8 - th) / 0.2)))
  attr(hd, "segment_bounds") <- list(H = c(1, 2) / 3)
  lvh <- contour_to_levels(hd)
  expect_identical(lvh$times, "0\u201320, 40\u201360, 80\u2013100")
  pdh <- hd; pdh$chao_ref <- (hd$f0_predicted - 150) / 60 * 4 + 1; pdh$tone <- factor("H")
  ph <- env$plot_whole_levels(pdh, lvh)
  bh <- ggplot2::ggplot_build(ph)
  bar <- bh$data[[which(vapply(ph$layers, function(l) inherits(l$geom, "GeomSegment"), NA))]]
  expect_equal(bar$x, c(0, 1.2, 2.4))
  expect_equal(bar$xend, c(0.6, 1.8, 3))
  # A blank tone ("") is found by position: its panel runs over its syllables
  blank <- mc; blank$tone[blank$tone == "B"] <- ""
  attr(blank, "segment_bounds") <- list(A = c(1, 2) / 3, c(1, 2) / 3)
  names(attr(blank, "segment_bounds"))[2] <- ""
  lvb <- contour_to_levels(blank)
  pdb <- pd; pdb$tone <- factor(ifelse(as.character(pd$tone) == "B", "", as.character(pd$tone)),
                                levels = lvb$tone)
  pb <- env$plot_whole_levels(pdb, lvb)
  ppb <- ggplot2::ggplot_build(pb)$layout$panel_params
  expect_identical(ppb[[2]]$x$get_labels(), c("1", "2", "3"))
  expect_no_error(print(pb))
  sq <- data.frame(tone = blank$tone, time = blank$time * 2, f0_predicted = blank$f0_predicted)
  attr(sq, "time_axis") <- "sequential"
  lvq <- contour_to_levels(sq)
  pdq <- pdb; pdq$tone <- factor(as.character(pdq$tone), levels = lvq$tone)
  expect_no_error(print(env$plot_whole_levels(pdq, lvq)))
  # One tone's syllables unknown: the shares of the contour, with A's lines
  sb <- attr(lv, "segment_bounds"); sb$B <- NULL; attr(lv, "segment_bounds") <- sb
  p2 <- env$plot_whole_levels(pd, lv)
  expect_identical(p2$scales$get_scales("x")$name, "Time, as a share of each contour")
  expect_equal(vlines(p2)[[1]]$data$x, c(1, 2) / 3)
  expect_no_error(print(p2))
  # None known: no lines, and the subtitle says nothing of them
  attr(lv, "segment_bounds") <- NULL
  p3 <- env$plot_whole_levels(pd, lv)
  expect_length(vlines(p3), 0)
  expect_no_match(p3$labels$subtitle, "Dashed", fixed = TRUE)
  # The parts' name, from the time column
  expect_identical(env$seg_unit_word("syllable_tseq"), "syllable")
  expect_identical(env$seg_unit_word("word_tbound"), "word")
  expect_identical(env$seg_unit_word("ipa_tseq"), "ipa part")
  expect_identical(env$seg_unit_word("time"), "segment")
  expect_identical(env$seg_unit_word(NULL), "segment")
})

# The R code's lines as they run here: the file read from `f`, the library
# lines left out, and for a fit `pred` given first
sum_run_code <- function(output, pred = NULL) {
  lines <- strsplit(sum_code(output$summarise_r_code), "\n", fixed = TRUE)[[1]]
  lines <- lines[!grepl("^(library\\(|stopifnot\\()", lines)]
  run <- new.env(parent = globalenv())
  if (!is.null(pred)) run$pred <- pred
  suppressWarnings(suppressMessages(utils::capture.output(eval(parse(text = lines), envir = run))))
  run
}

test_that("Summarise reads whole words as whole contours, and points Chao numerals away from them", {
  env <- sum_app_env()
  d <- sum_disyl_fixture()
  f <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(d, f, row.names = FALSE)
  srv <- sum_bind(env, dataset = shiny::reactiveVal(d), normalised_data = shiny::reactiveVal(d))
  shiny::testServer(srv, {
    session$setInputs(sum_source = "normalised", dataset_name = sub("\\.csv$", "", f),
                      sum_norm_token_var = "token", sum_norm_f0_var = "f0",
                      sum_norm_time_var = "syllable_tseq", sum_norm_tone_var = "tone",
                      sum_boundary_tol = 0.1, sum_turn_threshold = 0.5, sum_reading = "chao")
    # Chao numerals of whole words on syllable_tseq: a box, and no numerals
    note <- sum_html(output$sum_norm_t01_note)
    expect_match(note, paste("Some tokens hold a whole word of up to 2 syllables on",
                             "<code>syllable_tseq</code>, but a Chao numeral describes one",
                             "syllable's contour."), fixed = TRUE)
    expect_match(note, "For the shape across the word, set Reading to Whole contour.", fixed = TRUE)
    expect_match(sum_html(output$sum_run_note), "Convert gives no numerals", fixed = TRUE)
    suppressMessages(session$setInputs(sum_button = 1))
    expect_null(sum_result())

    # The whole contour: no box, and one row per word tone
    session$setInputs(sum_reading = "whole", sum_max_points = 6)
    expect_null(output$sum_norm_t01_note$html)
    expect_null(output$sum_run_note$html)
    suppressMessages(session$setInputs(sum_button = 2))
    lv <- sum_result()
    expect_identical(sum_params()$reading, "whole")
    expect_identical(lv$tone, c("T1T4", "T2T1"))
    # T1T4 holds high, then falls; T2T1 rises from 2 (160 Hz, as T4 falls to
    # 120), then holds high
    expect_identical(lv$refline, c("5 1", "2 5"))
    expect_match(lv$times[1], "^0\u2013[0-9]+, 100$")
    expect_match(lv$times[2], "^0, [0-9]+\u2013100$")
    html <- sum_html(output$summarise_summary)
    expect_match(html, "Reading: whole contour", fixed = TRUE)
    expect_match(sum_html(output$summarise_guide), paste("read each word or phrase as one contour, with the",
                                                        "level at the onset, at each turn and at the offset,"),
                 fixed = TRUE)
    expect_match(html, "Most points per contour: 6", fixed = TRUE)
    expect_no_match(html, "Shape", fixed = TRUE)
    # The R code gives the same levels and times
    session$setInputs(sum_show_code = 1)
    code <- sum_code(output$summarise_r_code)
    expect_match(code, "levels <- contour_to_levels(pred, threshold = 0.5, max_points = 6,", fixed = TRUE)
    run <- sum_run_code(output)
    expect_identical(run$levels$refline, lv$refline)
    expect_identical(run$levels$times, lv$times)
    # Where the syllables meet: from the mean contours, here and in the R code
    expect_equal(attr(lv, "segment_bounds"), list(T1T4 = 0.5, T2T1 = 0.5))
    expect_equal(attr(run$levels, "segment_bounds"), attr(lv, "segment_bounds"))
    expect_identical(sum_params()$unit, "syllable")
    expect_identical(sum_params()$seq_time, "syllable_tseq")
    expect_match(sum_html(output$sum_margin_note),
                 "On syllable_tseq, the margin at each end is 10% of the syllable there, at most 10% of the part read.",
                 fixed = TRUE)
    expect_no_match(sum_html(output$sum_margin_note), "Turns are searched", fixed = TRUE)
    # The summary gives the same rule
    expect_match(sum_html(output$summarise_summary),
                 "Turn margin at each end: 10% of the syllable there, at most 10% of the part read",
                 fixed = TRUE)
    expect_match(sum_html(output$summarise_guide),
                 paste("For mean contours or a GAMM fit on a time in sequence, the plot numbers the",
                       "syllables and marks where they meet."), fixed = TRUE)
    # Every tone's syllables are placed: no note about them
    expect_no_match(sum_html(output$summarise_summary), "are not placed", fixed = TRUE)
    # The CSV: a row per level
    csv <- utils::read.csv(output$sum_download_csv, check.names = FALSE)
    expect_identical(nrow(csv), sum(lv$n_levels))
    expect_identical(csv$`Ref Level`, c(5L, 1L, 2L, 5L))
    expect_true(all(csv$`Most points per contour` == 6))
    # Where the syllables meet, and so what the margin is a share of
    expect_identical(as.character(csv$`Syllable boundaries (%)`), rep("50", 4))
    expect_true(all(csv$`Turn margin of the syllable at each end`))
    # The R code prints them too
    expect_match(code, 'str(attr(levels, "segment_bounds"))', fixed = TRUE)
    # The plot draws, a row of panels for two tones
    grDevices::pdf(NULL); on.exit(grDevices::dev.off())
    expect_no_error(draw_sum_plot())
    expect_identical(sum_whole_rows(), 1)
    # Each panel runs over its syllables, numbered, with a dashed line where they meet
    pd <- sum_plot_data()
    p <- env$plot_whole_levels(pd$pdat, pd$lv, read = pd$read, unit = pd$unit)
    expect_identical(p$scales$get_scales("x")$name,
                     "Syllable (the times are shares of the whole contour)")
    expect_match(p$labels$subtitle, "Vertical dashed lines: syllable boundaries.", fixed = TRUE)
    expect_true(any(vapply(p$layers, function(l) inherits(l$geom, "GeomVline"), NA)))
    pp <- ggplot2::ggplot_build(p)$layout$panel_params
    expect_equal(pp[[1]]$x$breaks, c(0.5, 1.5))
    expect_identical(pp[[1]]$x$get_labels(), c("1", "2"))
    # Not in the margin note for Chao numerals
    session$setInputs(sum_reading = "chao")
    expect_no_match(sum_html(output$sum_margin_note), "first syllable", fixed = TRUE)
    session$setInputs(sum_reading = "whole")
    # Read from 15%: the note under Start at names no numerals
    session$setInputs(sum_start_at = 15)
    note <- sum_html(output$sum_read_note)
    expect_match(note, "The plot shows the part left out in a lighter line.", fixed = TRUE)
    expect_no_match(note, "Compared with the whole contour", fixed = TRUE)
    session$setInputs(sum_reading = "chao")
    expect_match(sum_html(output$sum_read_note), "Compared with the whole contour", fixed = TRUE)
    session$setInputs(sum_reading = "whole", sum_start_at = 0)
    # Points left out: the advice follows the menu's limit of 8
    capped <- function(mp) {
      lv2 <- lv; lv2$capped <- TRUE
      p2 <- sum_params(); p2$max_points <- mp
      paste(as.character(sum_whole_summary(lv2, p2, "x", NULL, "")), collapse = " ")
    }
    expect_match(capped(6), paste("Tones T1T4, T2T1 have more points than the 6 allowed, so some were",
                                  "left out. A higher number under Most points per contour reads them."),
                 fixed = TRUE)
    expect_match(capped(8), "Most points per contour goes up to 8 here, and contour_to_levels() in R up to 20.",
                 fixed = TRUE)
    # A tone whose syllables were not placed, as when its tokens tie on
    # their number: a note says so
    lv3 <- lv; attr(lv3, "segment_bounds") <- attr(lv, "segment_bounds")["T1T4"]
    un <- paste(as.character(sum_whole_summary(lv3, sum_params(), "x", NULL, "")), collapse = " ")
    expect_match(un, paste("The syllables of tone T2T1 are not placed. Either the tokens' f0 spans",
                           "different numbers of syllables, equally often, or no token has f0 in its",
                           "first syllable. The plot then numbers no panel's syllables, and its turn",
                           "margin is 10% of the part read."), fixed = TRUE)
    # Not on a time on 0 to 1, where no syllables are placed for any tone,
    # and the margin is the part read's
    p3 <- sum_params(); p3$seq_time <- NULL
    lv0 <- lv; attr(lv0, "segment_bounds") <- NULL
    s0 <- paste(as.character(sum_whole_summary(lv0, p3, "x", NULL, "")), collapse = " ")
    expect_no_match(s0, "are not placed", fixed = TRUE)
    expect_match(s0, "Turns searched from 10% to 90% of the part read", fixed = TRUE)
    # The margin note names the syllables only on a time in sequence
    session$setInputs(sum_norm_time_var = "token_t01")
    expect_no_match(sum_html(output$sum_margin_note), "syllable", fixed = TRUE)
    session$setInputs(sum_norm_time_var = "syllable_tseq")
    expect_match(sum_html(output$sum_margin_note), "On syllable_tseq", fixed = TRUE)
    # A number of points outside 3 to 8 reads nothing
    toasts_before <- length(env$toasts)
    suppressMessages(session$setInputs(sum_max_points = 9, sum_button = 4))
    expect_null(sum_result())
    expect_match(env$toasts[[length(env$toasts)]], "takes a whole number from 3 to 8", fixed = TRUE)
  })
})

test_that("Summarise's whole contour names a time over the whole word, and a Tone of one label per word", {
  env <- sum_app_env()
  d <- sum_disyl_fixture()
  srv <- sum_bind(env, dataset = shiny::reactiveVal(d), normalised_data = shiny::reactiveVal(d))
  shiny::testServer(srv, {
    # Whole words on syllable_t01: each syllable starts again at 0
    session$setInputs(sum_source = "normalised", sum_reading = "whole",
                      sum_norm_token_var = "token", sum_norm_f0_var = "f0",
                      sum_norm_time_var = "syllable_t01", sum_norm_tone_var = "tone",
                      sum_boundary_tol = 0.1, sum_turn_threshold = 0.5)
    note <- sum_html(output$sum_norm_t01_note)
    expect_match(note, paste("For the whole contour, pick <code>syllable_tseq</code>, which runs over",
                             "the whole word, as the time, with a Token ID for each word."), fixed = TRUE)
    expect_match(sum_html(output$sum_run_note), "Read gives no levels", fixed = TRUE)
    # A label per syllable with whole words as tokens
    session$setInputs(sum_norm_time_var = "syllable_tseq", sum_norm_tone_var = "syllable_tone")
    note <- sum_html(output$sum_norm_word_note)
    expect_match(note, "For the whole contour, pick a Tone with one label per word.", fixed = TRUE)
    suppressMessages(session$setInputs(sum_button = 1))
    expect_null(sum_result())
    # Syllables as tokens on syllable_tseq, with the word's own tone: the box
    # asks for a Token ID per word, since the time already runs over it
    session$setInputs(sum_norm_token_var = "syllable_position", sum_norm_tone_var = "tone")
    note <- sum_html(output$sum_norm_t01_note)
    expect_match(note, "For the whole contour, pick a Token ID for each word, so that its syllables form one contour.",
                 fixed = TRUE)
    expect_no_match(note, "as the time", fixed = TRUE)
    # Syllables as tokens with their own labels: each read on its own
    session$setInputs(sum_norm_tone_var = "syllable_tone", sum_norm_time_var = "syllable_t01")
    expect_null(output$sum_norm_word_note$html)
    suppressMessages(session$setInputs(sum_button = 2))
    expect_setequal(sum_result()$tone, c("T1T4_1", "T1T4_2", "T2T1_1", "T2T1_2"))
  })
})

test_that("Summarise reads a fit of whole words with a label per syllable: numerals per syllable, or whole words", {
  env <- sum_app_env()
  # Predicted curves on 0 to 2: each label fitted on its own syllable, and
  # extrapolated over the other
  labs <- paste0(rep(c("T1T4", "T2T1"), each = 2), "_", 1:2)
  tt <- seq(0, 2, length.out = 41)
  shape <- list(T1T4_1 = 250 + 0 * tt, T1T4_2 = 250 - 130 * (tt - 1),
                T2T1_1 = 150 + 100 * tt, T2T1_2 = 250 + 0 * tt)
  pred <- do.call(rbind, lapply(labs, function(l)
    data.frame(time = tt, f0_predicted = shape[[l]], se = 1, tone = l, stringsAsFactors = FALSE)))
  attr(pred, "word_spans") <- TRUE
  attr(pred, "word_tones") <- FALSE
  attr(pred, "time_axis") <- "sequential"
  attr(pred, "n_segments") <- 2L
  one <- grepl("_1$", labs)
  attr(pred, "time_coverage") <- data.frame(tone = labs, t_first = ifelse(one, 0, 1),
                                            t_last = ifelse(one, 1, 2), stringsAsFactors = FALSE)
  f <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(data.frame(x = 1), f, row.names = FALSE)
  srv <- sum_bind(env, gamm_pred_data = shiny::reactiveVal(pred))
  shiny::testServer(srv, {
    session$setInputs(sum_source = "gamm", dataset_name = sub("\\.csv$", "", f),
                      sum_boundary_tol = 0.1, sum_turn_threshold = 0.5, sum_reading = "chao")
    # No box: each label is read on its own syllable, not over the axis in sequence
    expect_null(output$sum_fit_note$html)
    suppressMessages(session$setInputs(sum_button = 1))
    w <- sum_params()$words
    # (T2T1 rises from 150 Hz, as T4 falls to 120: from 2)
    expect_identical(stats::setNames(w$refline, w$word), c(T1T4 = "55-51", T2T1 = "25-55"))
    expect_true(sum_params()$spans)
    # With no part of a curve past its rows, no contour is marked short
    expect_no_match(sum_html(output$summarise_summary), "\u2020", fixed = TRUE)
    session$setInputs(sum_show_code = 1)
    run <- sum_run_code(output, pred)
    expect_identical(stats::setNames(run$word_summary$refline, run$word_summary$word_tone),
                     stats::setNames(w$refline, w$word))

    # The whole contour: each word tone's two syllables joined, on 0 to 1
    suppressMessages(session$setInputs(sum_reading = "whole", sum_max_points = 6, sum_button = 2))
    lv <- sum_result()
    expect_identical(lv$tone, c("T1T4", "T2T1"))
    expect_identical(lv$refline, c("5 1", "2 5"))
    expect_identical(lv$times, c("0\u201350, 100", "0, 50\u2013100"))
    expect_match(sum_html(output$summarise_summary), "joined in order", fixed = TRUE)
    run <- sum_run_code(output, pred)
    expect_identical(run$levels$refline, lv$refline)
    expect_identical(run$levels$times, lv$times)
    grDevices::pdf(NULL); on.exit(grDevices::dev.off())
    expect_no_error(draw_sum_plot())
  })

  # No curve for T2T1's second syllable, a label of the data: "?" in its
  # numerals, and left out of the whole contour, which would read its first
  # syllable as the whole word
  gap <- pred[pred$tone != "T2T1_2", ]
  for (a in setdiff(names(attributes(pred)), c("names", "row.names", "class"))) attr(gap, a) <- attr(pred, a)
  cov <- attr(pred, "time_coverage")
  attr(gap, "time_coverage") <- cov[cov$tone != "T2T1_2", ]
  attr(gap, "word_labels") <- labs
  attr(gap, "word_col") <- "syllable_tone"
  srv <- sum_bind(env, gamm_pred_data = shiny::reactiveVal(gap))
  shiny::testServer(srv, {
    session$setInputs(sum_source = "gamm", dataset_name = sub("\\.csv$", "", f),
                      sum_boundary_tol = 0.1, sum_turn_threshold = 0.5, sum_reading = "chao")
    suppressMessages(session$setInputs(sum_button = 1))
    w <- sum_params()$words
    expect_identical(stats::setNames(w$refline, w$word), c(T1T4 = "55-51", T2T1 = "25-?"))
    session$setInputs(sum_show_code = 1)
    run <- sum_run_code(output, gap)
    expect_identical(stats::setNames(run$word_summary$refline, run$word_summary$word_tone),
                     stats::setNames(w$refline, w$word))
    suppressMessages(session$setInputs(sum_reading = "whole", sum_max_points = 6, sum_button = 2))
    expect_identical(sum_result()$tone, "T1T4")
    expect_identical(sum_params()$left_out, list(T2T1 = 2L))
    html <- sum_html(output$summarise_summary)
    expect_match(html, "Word tones left out:", fixed = TRUE)
    expect_match(html, "T2T1, with no curve for syllable 2", fixed = TRUE)
    code <- sum_code(output$summarise_r_code)
    expect_match(code, 'pred <- pred[!pred$tone %in% "T2T1", ]', fixed = TRUE)
    run <- sum_run_code(output, gap)
    expect_identical(run$levels$tone, "T1T4")
    expect_identical(run$levels$refline, sum_result()$refline)
  })
  # With no word tone whole, nothing is read
  none <- gap[gap$tone == "T1T4_1", ]
  for (a in setdiff(names(attributes(gap)), c("names", "row.names", "class"))) attr(none, a) <- attr(gap, a)
  attr(none, "time_coverage") <- cov[1, ]
  srv <- sum_bind(env, gamm_pred_data = shiny::reactiveVal(none))
  shiny::testServer(srv, {
    session$setInputs(sum_source = "gamm", sum_boundary_tol = 0.1, sum_turn_threshold = 0.5,
                      sum_reading = "whole", sum_max_points = 6)
    suppressMessages(session$setInputs(sum_button = 1))
    expect_null(sum_result())
    expect_match(env$toasts[[length(env$toasts)]], "No word tone has a curve for each of its syllables",
                 fixed = TRUE)
  })
})

# A fit of whole words with a label per syllable: curves `f` (named by
# label) on the times `tt`, each label's rows from t_first to t_last
sum_span_fit <- function(f, tt, t_first, t_last, axis = "sequential") {
  pred <- do.call(rbind, lapply(seq_along(f), function(i)
    data.frame(time = tt, f0_predicted = f[[i]](tt), se = 1, tone = names(f)[i],
               stringsAsFactors = FALSE)))
  attr(pred, "word_spans") <- TRUE
  attr(pred, "word_tones") <- FALSE
  attr(pred, "time_axis") <- axis
  attr(pred, "n_segments") <- if (axis == "sequential") 2L else 1L
  attr(pred, "time_coverage") <- data.frame(tone = names(f), t_first = t_first, t_last = t_last,
                                            stringsAsFactors = FALSE)
  pred
}
sum_whole_fit <- function(env, pred, src = "gamm") {
  out <- NULL
  f <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(data.frame(x = 1), f, row.names = FALSE)
  srv <- if (src == "gca") sum_bind(env, gca_pred_data = shiny::reactiveVal(pred))
         else sum_bind(env, gamm_pred_data = shiny::reactiveVal(pred))
  shiny::testServer(srv, {
    session$setInputs(sum_source = src, dataset_name = sub("\\.csv$", "", f),
                      sum_boundary_tol = 0.1, sum_turn_threshold = 0.5,
                      sum_reading = "whole", sum_max_points = 6)
    note <- output$sum_fit_note$html
    suppressMessages(session$setInputs(sum_button = 1))
    out <<- list(lv = sum_result(), params = sum_params(), note = note,
                 margin = sum_html(output$sum_margin_note),
                 html = if (!is.null(sum_result())) sum_html(output$summarise_summary))
    if (!is.null(sum_result())) {
      session$setInputs(sum_show_code = 1)
      out$run <<- sum_run_code(output, pred)
      # The unit the app's plot is drawn with
      real <- env$plot_whole_levels; got <- NULL
      env$plot_whole_levels <- function(...) { got <<- list(...)$unit; real(...) }
      grDevices::pdf(NULL); try(draw_sum_plot(), silent = TRUE); grDevices::dev.off()
      env$plot_whole_levels <- real
      out$plot_unit <<- got
    }
  })
  out
}

test_that("Summarise's whole contour joins a word's syllables where their rows overlap, and checks its labels", {
  env <- sum_app_env()
  # On 0 to 1, syllable 1's rows end by 0.65 and syllable 2's start at 0.35:
  # each is cut at 0.5. Past its rows, each curve is extrapolated.
  f <- list(T1T4_1 = function(t) 250 + 0 * t, T1T4_2 = function(t) 250 - 260 * (t - 0.5),
            T2T1_1 = function(t) 150 + 200 * t, T2T1_2 = function(t) 250 + 0 * t)
  pred <- sum_span_fit(f, seq(0, 1, length.out = 41), c(0, 0.35, 0, 0.35), c(0.65, 1, 0.65, 1),
                       axis = "unit")
  attr(pred, "time_col") <- "token_t01"
  r <- sum_whole_fit(env, pred)
  expect_identical(r$lv$refline, c("5 1", "2 5"))
  # On a 0-1 axis no syllables are known: none promised in the notes
  expect_null(r$params$seq_time)
  expect_match(r$margin, "Turns are searched from 10% to 90% of the part read.", fixed = TRUE)
  expect_no_match(r$html, "are not placed", fixed = TRUE)
  expect_null(attr(r$lv, "segment_bounds"))
  expect_identical(r$lv$times, c("0\u201350, 100", "0, 50\u2013100"))
  expect_match(r$html, "each is cut at the middle of the overlap", fixed = TRUE)
  expect_identical(r$run$levels$refline, r$lv$refline)
  expect_identical(r$run$levels$times, r$lv$times)

  # A blank label's curve is left out, on a time in sequence too
  g <- list(T1T4_1 = function(t) 250 + 0 * t, T2T1_1 = function(t) 150 + 100 * t,
            T1T4_2 = function(t) 250 - 130 * (t - 1), T2T1_2 = function(t) 250 + 0 * t,
            function(t) 400 + 0 * t)
  names(g)[5] <- ""
  pred <- sum_span_fit(g, seq(0, 2, length.out = 41), c(0, 0, 1, 1, 0), c(1, 1, 2, 2, 2))
  r <- sum_whole_fit(env, pred)
  expect_identical(r$lv$tone, c("T1T4", "T2T1"))
  expect_identical(r$lv$refline[1], "5 1")
  expect_identical(r$run$levels$refline, r$lv$refline)
  # The syllables meet at 1 on the axis, half way, here and in the R code.
  # With no time column known, the plot calls them segments; the fit's own
  # (fit_word_marks()) names them.
  expect_equal(attr(r$lv, "segment_bounds"), list(T1T4 = 0.5, T2T1 = 0.5))
  expect_equal(attr(r$run$levels, "segment_bounds"), attr(r$lv, "segment_bounds"))
  expect_identical(r$params$unit, "segment")
  expect_no_match(r$margin, "syllable", fixed = TRUE)
  expect_match(r$margin, "On the GAMM's time, the margin at each end is 10% of the segment there,",
               fixed = TRUE)
  attr(pred, "time_col") <- "syllable_tseq"
  r2 <- sum_whole_fit(env, pred)
  expect_identical(r2$params$unit, "syllable")
  expect_identical(r2$params$seq_time, "syllable_tseq")
  expect_match(r2$margin, "On syllable_tseq, the margin at each end is 10% of the syllable there,",
               fixed = TRUE)
  # The plot is drawn with the parts' name, from the fit's time column
  expect_identical(r2$plot_unit, "syllable")
  attr(pred, "time_col") <- "word_tseq"
  r3 <- sum_whole_fit(env, pred)
  expect_identical(r3$params$unit, "word")
  expect_identical(r3$plot_unit, "word")
  expect_match(r3$margin, "10% of the word there", fixed = TRUE)
  # GCA puts each token on 0 to 1, so its syllables are not known: no note
  # about them, and no syllables in the reading
  gp <- pred; gp$time <- gp$time / 2
  for (a in c("time_axis", "n_segments")) attr(gp, a) <- NULL
  attr(gp, "time_coverage")$t_first <- attr(gp, "time_coverage")$t_first / 2
  attr(gp, "time_coverage")$t_last <- attr(gp, "time_coverage")$t_last / 2
  rg <- sum_whole_fit(env, gp, src = "gca")
  expect_identical(rg$lv$tone, c("T1T4", "T2T1"))
  expect_null(rg$params$seq_time)
  expect_no_match(rg$margin, "syllable", fixed = TRUE)
  expect_null(attr(rg$lv, "segment_bounds"))
  marked <- env$fit_word_marks(data.frame(tone = "a", time = 0, f0_predicted = 1),
                               data.frame(token = "x", tone = "a", syllable_tseq = 0),
                               "syllable_tseq", "token", "tone", sequential = TRUE)
  expect_identical(attr(marked, "time_col"), "syllable_tseq")

  # Places written with a leading zero (T1T4_01) are the same syllables
  z <- g[1:4]; names(z) <- c("T1T4_01", "T2T1_01", "T1T4_02", "T2T1_02")
  pred <- sum_span_fit(z, seq(0, 2, length.out = 41), c(0, 0, 1, 1), c(1, 1, 2, 2))
  r <- sum_whole_fit(env, pred)
  expect_identical(r$lv$tone, c("T1T4", "T2T1"))
  expect_null(r$params$left_out)
  expect_identical(r$run$levels$refline, r$lv$refline)

  # Two blank labels ("" and " ") are no twins: both curves are left out
  bl <- c(g[1:4], list(function(t) 400 + 0 * t, function(t) 90 + 0 * t)); names(bl)[5:6] <- c("", " ")
  pred <- sum_span_fit(bl, seq(0, 2, length.out = 41), c(0, 0, 1, 1, 0, 0), c(1, 1, 2, 2, 2, 2))
  r <- sum_whole_fit(env, pred)
  expect_null(r$note)
  expect_identical(r$lv$tone, c("T1T4", "T2T1"))
  # Labels that differ only in spaces: the box, and nothing read
  tw <- c(g[1:4], list(function(t) 160 + 0 * t)); names(tw)[5] <- "T1T4_1 "
  pred <- sum_span_fit(tw, seq(0, 2, length.out = 41), c(0, 0, 1, 1, 0), c(1, 1, 2, 2, 1))
  r <- sum_whole_fit(env, pred)
  expect_match(paste(r$note, collapse = " "), "labels that differ only in spaces", fixed = TRUE)
  expect_null(r$lv)
})
