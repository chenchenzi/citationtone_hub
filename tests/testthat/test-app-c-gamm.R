# GAMM tab (inst/app/ui/gamm_ui.R) and the Start page (Part C): the token
# and f0 menus default to the Start columns and keep the user's own pick,
# a data_version bump clears the fit, the f0 menu notes a column that still
# has rows without f0, and the R code starts with the Start-page steps.

# The module, bound to the reactives the server passes it, with global.R's
# helpers and shiny's exports in reach (and ggplot2's, with `plots`, to draw
# the plots). updateSelectInput() and showNotification() record what they
# are given.
gamm_c_server <- function(data, start_cols = NULL, data_version = NULL, start_settings = NULL,
                          normalised = NULL, plots = FALSE) {
  app <- system.file("app", package = "shinytone")
  skip_if(!nzchar(app), "app not found")
  sh <- new.env(parent = globalenv())
  for (p in c(if (plots) "ggplot2", "shiny"))
    for (nm in getNamespaceExports(p)) assign(nm, getExportedValue(p, nm), envir = sh)
  helpers <- new.env(parent = sh)
  defs <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("<-")),
                 as.list(parse(file.path(app, "global.R"), keep.source = FALSE, encoding = "UTF-8")))
  for (e in defs) eval(e, helpers)
  sys.source(file.path(app, "ui", "gamm_ui.R"), helpers, keep.source = FALSE)
  rec <- new.env()
  rec$updates <- list()
  rec$toasts  <- list()
  data_rv <- shiny::reactiveVal(data)
  norm_rv <- shiny::reactiveVal(normalised)
  pred_rv <- shiny::reactiveVal(NULL)
  args <- list2env(list(
    dataset = data_rv, normalised_data = norm_rv, gamm_pred_data = pred_rv,
    curated_data = NULL, cluster_data = NULL, curated_norm_data = NULL,
    start_cols = start_cols, data_version = data_version, start_settings = start_settings,
    updateSelectInput = function(session, inputId, label = NULL, choices = NULL,
                                 selected = NULL, ...) {
      rec$updates[[length(rec$updates) + 1L]] <- list(id = inputId, selected = selected)
      invisible(NULL)
    },
    showNotification = function(ui, ..., id = NULL, type = "default", duration = 5) {
      rec$toasts[[length(rec$toasts) + 1L]] <- list(text = paste(as.character(ui), collapse = " "),
                                                    id = id, type = type)
      invisible(id)
    },
    removeNotification = function(id, ...) invisible(id)), parent = helpers)
  bound <- function(input, output, session) NULL
  body(bound) <- body(helpers$gamm_ui)
  environment(bound) <- args
  list(server = bound, rec = rec, data = data_rv, normalised = norm_rv, pred = pred_rv,
       helpers = helpers)
}

# 24 tokens of 11 frames (10 ms): the tracker's f0 has no f0 at both edges,
# f0_corrected and f0_smooth have f0 on every row. utt is another token id.
gamm_c_data <- function() {
  set.seed(7)
  g <- expand.grid(speaker = c("S1", "S2", "S3"), tone = c("T1", "T2"), item = c("w1", "w2"),
                   rep = 1:2, stringsAsFactors = FALSE)
  g$token <- paste(g$speaker, g$tone, g$item, g$rep, sep = "_")
  do.call(rbind, lapply(seq_len(nrow(g)), function(i) {
    t   <- round(0.005 + 0.01 * (0:10), 3)
    f0c <- (if (g$tone[i] == "T1") 220 else 160) +
      25 * sin(pi * seq(0, 1, length.out = 11)) + stats::rnorm(11, sd = 3)
    raw <- f0c
    raw[c(1, 11)] <- NA
    data.frame(token = g$token[i], utt = paste0("u", i), speaker = g$speaker[i],
               tone = g$tone[i], item = g$item[i], time = t, f0 = raw,
               f0_corrected = f0c, f0_smooth = f0c, stringsAsFactors = FALSE)
  }))
}

gamm_c_html <- function(x) paste(as.character(x$html), collapse = " ")
# The option a <select> shows as selected, from rendered HTML.
gamm_c_selected <- function(html, id) {
  sel <- regmatches(html, regexpr(sprintf('(?s)<select id="%s"[^>]*>.*?</select>', id), html, perl = TRUE))
  if (!length(sel)) return(NA_character_)
  m <- regmatches(sel, regexec('<option value="([^"]*)" selected>', sel))[[1]]
  if (length(m) == 2) m[2] else NA_character_
}
# The text of the "Show R code" block.
gamm_c_code <- function(x) {
  h <- gamm_c_html(x)
  h <- sub("(?s).*<code>", "", h, perl = TRUE)
  h <- sub("(?s)</code>.*", "", h, perl = TRUE)
  for (p in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&#39;", "'"), c("&amp;", "&")))
    h <- gsub(p[1], p[2], h, fixed = TRUE)
  h
}

gamm_c_fit_inputs <- list(
  gamm_dataset = "uploaded", gamm_token_var = "token", gamm_f0_var = "f0_corrected",
  gamm_time_var = "time", gamm_speaker_var = "speaker", gamm_tone_var = "tone",
  gamm_item_var = "item", gamm_dur_var = "none", gamm_k = 5, gamm_bs = "tp",
  gamm_smooth_type = "separate", gamm_ri_speaker = TRUE, gamm_ri_item = TRUE,
  gamm_rs_type = "none", gamm_ar1 = FALSE)

test_that("GAMM: the token and f0 menus default to the Start columns; normalised f0 keeps priority", {
  d  <- gamm_c_data()
  sc <- shiny::reactiveVal(list(token = "utt", time = "time", f0 = "f0_corrected"))
  srv <- gamm_c_server(d, start_cols = shiny::reactive(sc()))
  shiny::testServer(srv$server, {
    html <- gamm_c_html(output$ui_gamm)
    expect_identical(gamm_c_selected(html, "gamm_token_var"), "utt")
    expect_identical(gamm_c_selected(html, "gamm_f0_var"), "f0_corrected")
    # Time keeps its own default
    expect_identical(gamm_c_selected(html, "gamm_time_var"), "time")
    expect_match(html, 'id="gamm_f0_note"', fixed = TRUE)
    # The sidebar names the page's downloads and saves the model; each plot's
    # download is under the plot
    expect_match(html, "Filename for this page's downloads (without extension):", fixed = TRUE)
    expect_match(html, 'id="gamm_download_model"', fixed = TRUE)
    expect_no_match(html, 'id="gamm_download"', fixed = TRUE)

    # Normalised data: its f0_st comes first, as before
    nd <- d
    nd$f0_st <- 12 * log2(nd$f0_corrected / 200)
    srv$normalised(nd)
    session$setInputs(gamm_dataset = "normalised")
    html <- gamm_c_html(output$ui_gamm)
    expect_identical(gamm_c_selected(html, "gamm_f0_var"), "f0_st")
    expect_identical(gamm_c_selected(html, "gamm_token_var"), "utt")

    # A Start token column the data does not have falls back to the guess
    sc(list(token = "segment_id", time = "time", f0 = "f0_corrected"))
    session$setInputs(gamm_dataset = "uploaded")
    html <- gamm_c_html(output$ui_gamm)
    expect_identical(gamm_c_selected(html, "gamm_token_var"), "token")
    expect_identical(gamm_c_selected(html, "gamm_f0_var"), "f0_corrected")
  })

  # Without start_cols (calls that leave it out) the menus guess as before
  srv0 <- gamm_c_server(d)
  shiny::testServer(srv0$server, {
    html <- gamm_c_html(output$ui_gamm)
    expect_identical(gamm_c_selected(html, "gamm_token_var"), "token")
    expect_identical(gamm_c_selected(html, "gamm_f0_var"), "f0")
    session$setInputs(gamm_f0_var = "f0")
    expect_null(output$gamm_f0_note)
  })
})

test_that("GAMM: the f0 menu notes another column that still has rows without f0", {
  d  <- gamm_c_data()
  sc <- shiny::reactiveVal(list(token = "token", time = "time", f0 = "f0_corrected"))
  srv <- gamm_c_server(d, start_cols = shiny::reactive(sc()))
  shiny::testServer(srv$server, {
    session$setInputs(gamm_dataset = "uploaded", gamm_f0_var = "f0_corrected")
    expect_null(output$gamm_f0_note)
    session$setInputs(gamm_f0_var = "f0")
    note <- gamm_c_html(output$gamm_f0_note)
    expect_match(note, "f0 has 48 rows without f0. The Start page screens f0_corrected.", fixed = TRUE)
    # Another column with f0 on every row needs no note
    session$setInputs(gamm_f0_var = "f0_smooth")
    expect_null(output$gamm_f0_note)
  })
})

test_that("GAMM: the user's own pick stays when the Start columns change; untouched menus follow", {
  d  <- gamm_c_data()
  sc <- shiny::reactiveVal(list(token = "token", time = "time", f0 = "f0_corrected"))
  srv <- gamm_c_server(d, start_cols = shiny::reactive(sc()))
  rec <- srv$rec
  shiny::testServer(srv$server, {
    html <- gamm_c_html(output$ui_gamm)
    # The menus send the values they were drawn with: not the user's picks
    session$setInputs(gamm_dataset = "uploaded", gamm_token_var = "token",
                      gamm_f0_var = "f0_corrected")
    expect_null(gamm_user_pick$token)
    expect_null(gamm_user_pick$f0)
    # The user picks the raw f0
    session$setInputs(gamm_f0_var = "f0")
    expect_identical(gamm_user_pick$f0, "f0")

    # The Start page now screens f0_smooth and groups by utt: only the
    # untouched token menu is updated
    rec$updates <- list()
    sc(list(token = "utt", time = "time", f0 = "f0_smooth"))
    session$flushReact()
    expect_identical(rec$updates, list(list(id = "gamm_token_var", selected = "utt")))
    session$setInputs(gamm_token_var = "utt")   # the menu sends its new value
    expect_null(gamm_user_pick$token)

    # Drawn again for new rows: the pick and the new token default
    srv$data(d[-1, ])
    session$flushReact()
    html <- gamm_c_html(output$ui_gamm)
    expect_identical(gamm_c_selected(html, "gamm_f0_var"), "f0")
    expect_identical(gamm_c_selected(html, "gamm_token_var"), "utt")
    # ... and on another dataset that still has the column
    nd <- d
    nd$f0_st <- 12 * log2(nd$f0_corrected / 200)
    srv$normalised(nd)
    session$setInputs(gamm_dataset = "normalised")
    expect_identical(gamm_c_selected(gamm_c_html(output$ui_gamm), "gamm_f0_var"), "f0")
    session$setInputs(gamm_dataset = "uploaded")

    # A pick the data no longer has gives way to the default
    srv$data(d[, setdiff(names(d), "f0")])
    session$flushReact()
    html <- gamm_c_html(output$ui_gamm)
    expect_identical(gamm_c_selected(html, "gamm_f0_var"), "f0_smooth")

    # Picking the default again: the menu follows the Start page once more
    session$setInputs(gamm_f0_var = "f0_smooth")
    expect_null(gamm_user_pick$f0)
    rec$updates <- list()
    sc(list(token = "utt", time = "time", f0 = "f0_corrected"))
    session$flushReact()
    expect_identical(rec$updates, list(list(id = "gamm_f0_var", selected = "f0_corrected")))
  })
})

test_that("GAMM: a data_version bump or a new upload clears the fit", {
  skip_if_not_installed("mgcv")
  d  <- gamm_c_data()
  dv <- shiny::reactiveVal(0L)
  srv <- gamm_c_server(d, data_version = dv)
  shiny::testServer(srv$server, {
    fit_state <- list(gamm_model, gamm_fit_obj, gamm_summary_data, gamm_formula_str,
                      gamm_plot_data)
    do.call(session$setInputs, gamm_c_fit_inputs)
    suppressWarnings(session$setInputs(gamm_button = 1))
    for (rv in fit_state) expect_false(is.null(rv()))
    expect_false(is.null(srv$pred()))
    gamm_diag_data(list(x = 1))
    gamm_rho_val(0.5)
    gamm_convergence_warning("w")

    dv(1L)
    session$flushReact()
    for (rv in c(fit_state, gamm_diag_data, gamm_rho_val, gamm_convergence_warning))
      expect_null(rv())
    expect_error(output$gamm_summary)

    # Fitted again, then a new upload
    suppressWarnings(session$setInputs(gamm_button = 2))
    expect_false(is.null(gamm_model()))
    session$setInputs(uploadfile = list(datapath = "new.csv", name = "new.csv"))
    expect_null(gamm_model())
  })

  # Without data_version (calls that leave it out) an upload still clears it
  srv0 <- gamm_c_server(d)
  shiny::testServer(srv0$server, {
    session$flushReact()   # the app's first flush, before any upload
    gamm_model("fit")
    session$setInputs(uploadfile = list(datapath = "new.csv", name = "new.csv"))
    expect_null(gamm_model())
  })
})

test_that("GAMM: the summary tables name dotted columns once", {
  # lexical.tone holds .tone and word.item holds .item. Renamed one name at a
  # time, .tone_ord became lexical.tone.ord and then lexicallexical.tone.ord.
  skip_if_not_installed("mgcv")
  d <- gamm_c_data()
  names(d)[match(c("tone", "speaker", "item"), names(d))] <- c("lexical.tone", "spk.speaker", "word.item")
  srv <- gamm_c_server(d)
  shiny::testServer(srv$server, {
    inp <- utils::modifyList(gamm_c_fit_inputs, list(
      gamm_tone_var = "lexical.tone", gamm_speaker_var = "spk.speaker", gamm_item_var = "word.item",
      gamm_smooth_type = "difference", gamm_rs_type = "speaker_tone"))
    do.call(session$setInputs, inp)
    suppressWarnings(session$setInputs(gamm_button = 1))
    tabs <- gamm_summary_data()
    expect_identical(tabs$p_table$Term, c("(Intercept)", "lexical.tone.ordT2"))
    expect_identical(tabs$s_table$Smooth,
                     c("s(time)", "s(time):lexical.tone.ordT2", "s(time,spk.speaker.lexical.tone)",
                       "s(word.item)"))
  })
})

test_that("GAMM: the R code starts with the Start-page steps when start_settings is given", {
  d   <- gamm_c_data()
  scr <- screen_f0_rows(d, token = "token", time = "time", f0 = "f0")
  s   <- attr(scr, "summary")
  st  <- list(version = "0.9.0", zero_hz = c(f0 = 3L), dropped = list(rows = 11, tokens = 1),
              metadata = NULL, durations = list(),
              screen = list(token = "token", time = "time", f0 = "f0", unvoiced = NULL,
                            action = "remove", min_run = 1, rows = nrow(d),
                            without = s[["rows_without_f0"]], summary = s,
                            rows_after = s[["rows_after"]], gaps_marked = 0,
                            short_rows = s[["short_rows"]]))
  srv <- gamm_c_server(d, start_settings = shiny::reactive(st))
  shiny::testServer(srv$server, {
    do.call(session$setInputs, gamm_c_fit_inputs)
    session$setInputs(dataset_name = "f0_tracks", gamm_show_code = 1)
    code  <- gamm_c_code(output$gamm_r_code)
    start <- paste(srv$helpers$read_data_code("f0_tracks.csv", start = st), collapse = "\n")
    # The library lines, then the Start-page steps, then the tab's own steps
    expect_true(startsWith(code, paste0("library(dplyr)\nlibrary(mgcv)\nlibrary(ggplot2)\n\n",
                                        start, "\n\n")))
    expect_match(code, 'stopifnot(utils::packageVersion("shinytone") >= "0.9.0")', fixed = TRUE)
    expect_match(code, "dat <- dat[!(as.logical(dat$token_dropped) %in% TRUE), ]", fixed = TRUE)
    expect_match(code, 'dat <- shinytone::drop_rows_without_f0(dat, token = "token", time = "time", f0 = "f0")',
                 fixed = TRUE)
    expect_lt(regexpr("drop_rows_without_f0(", code, fixed = TRUE)[1],
              regexpr("time_norm", code, fixed = TRUE)[1])
  })

  # Without start_settings the code reads the file as before
  srv0 <- gamm_c_server(d)
  shiny::testServer(srv0$server, {
    do.call(session$setInputs, gamm_c_fit_inputs)
    session$setInputs(dataset_name = "f0_tracks", gamm_show_code = 1)
    code <- gamm_c_code(output$gamm_r_code)
    expect_true(startsWith(code, paste0("library(dplyr)\nlibrary(mgcv)\nlibrary(ggplot2)\n\n",
                                        paste(srv0$helpers$read_data_code("f0_tracks.csv"),
                                              collapse = "\n"),
                                        "\n\n")))
    expect_false(grepl("drop_rows_without_f0", code, fixed = TRUE))
    expect_false(grepl("stopifnot", code, fixed = TRUE))
  })
})

test_that("GAMM in the app's server: Start columns, data_version and the R code reach the tab", {
  s   <- start_server()
  app <- system.file("app", package = "shinytone")
  sys.source(file.path(app, "ui", "gamm_ui.R"), s$env, keep.source = FALSE)
  # The real module, which leaves its environment in cap$env for the test
  cap  <- new.env()
  real <- s$env$gamm_ui
  body(real) <- as.call(c(as.list(body(real)), quote(cap$env <- environment())))
  environment(real) <- list2env(list(cap = cap), parent = s$env)
  s$env$gamm_ui <- real
  f <- start_write_csv(start_padded_fixture())
  shiny::testServer(s$server, {
    session$setInputs(uploadfile = start_upload(f, "padded.csv"), dataset_name = "padded")
    g <- cap$env
    expect_true(is.environment(g))
    html <- gamm_c_html(output$ui_gamm)
    expect_identical(gamm_c_selected(html, "gamm_token_var"), "token")
    expect_identical(gamm_c_selected(html, "gamm_f0_var"), "f0")

    session$setInputs(gamm_dataset = "uploaded", gamm_token_var = "token", gamm_f0_var = "f0",
                      gamm_time_var = "time", gamm_speaker_var = "speaker",
                      gamm_tone_var = "tone", gamm_item_var = "token", gamm_dur_var = "none",
                      gamm_k = 5, gamm_bs = "tp", gamm_smooth_type = "separate",
                      gamm_ri_speaker = FALSE, gamm_ri_item = TRUE, gamm_rs_type = "none",
                      gamm_ar1 = FALSE, gamm_show_code = 1)
    code <- gamm_c_code(output$gamm_r_code)
    expect_match(code, 'dat <- shinytone::drop_rows_without_f0(dat, token = "token", time = "time", f0 = "f0")',
                 fixed = TRUE)
    expect_match(code, "# shinytone::screen_f0_rows(", fixed = TRUE)
    expect_lt(regexpr("stopifnot(", code, fixed = TRUE)[1],
              regexpr("read_csv_utf8(", code, fixed = TRUE)[1])

    # Unticking removal changes the rows: data_version goes up and the fit
    # goes, and the code keeps the rows
    g$gamm_model("fit")
    g$gamm_summary_data(list(p_table = NULL))
    session$setInputs(screen_remove = FALSE)
    expect_identical(data_version(), 1L)
    expect_null(g$gamm_model())
    expect_null(g$gamm_summary_data())
    code <- gamm_c_code(output$gamm_r_code)
    expect_false(grepl("drop_rows_without_f0(", code, fixed = TRUE))
    expect_match(code, "stay (removal unticked)", fixed = TRUE)

    # Another Start f0 column: the untouched f0 menu follows it, and the note
    # says that f0 still has rows without f0
    session$setInputs(screen_f0 = "intensity")
    expect_identical(start_cols()$f0, "intensity")
    expect_identical(g$gamm_col_selected("f0", names(dataset())), "intensity")
    expect_match(gamm_c_html(output$gamm_f0_note), "The Start page screens intensity.", fixed = TRUE)
  })
})

# Disyllabic tokens, 10 ms frames, with a syllable tier (two parts per
# token) and a word tier (one part per token). Rows without f0 at both
# edges and at the syllable boundary. The 0-1 axes come from the package's
# builders, from the first f0 to the last.
gamm_c_disyllabic <- function() {
  set.seed(5)
  g <- expand.grid(speaker = c("S1", "S2"), tone = c("T1", "T2"), item = c("w1", "w2"),
                   rep = 1:2, stringsAsFactors = FALSE)
  d <- do.call(rbind, lapply(seq_len(nrow(g)), function(i) {
    t  <- round(0.005 + 0.01 * (0:19), 3)
    s1 <- t < 0.1
    f0 <- ifelse(s1, 200 - 300 * t, 230 + 50 * (t - 0.1)) + 20 * (g$tone[i] == "T2") +
      stats::rnorm(20, sd = 1)
    f0[c(1, 2, 10, 11, 20)] <- NA
    data.frame(token = paste(g$speaker[i], g$tone[i], g$item[i], g$rep[i], sep = "_"),
               time = t, f0 = f0, speaker = g$speaker[i], tone = g$tone[i], item = g$item[i],
               syllable = ifelse(s1, "a", "b"), syllable_start = ifelse(s1, 0, 0.1),
               syllable_end = ifelse(s1, 0.1, 0.2), syllable_i = ifelse(s1, 1L, 2L),
               word = "ab", word_start = 0, word_end = 0.2, word_i = 1L,
               stringsAsFactors = FALSE)
  }))
  d <- normalise_time_landmarks(d, "time", "syllable", f0 = "f0", token = "token")
  d <- normalise_time_landmarks(d, "time", "word", f0 = "f0", token = "token")
  normalise_time_token(d, "time", "token", f0 = "f0")
}

test_that("GAMM: the red warning and the in-sequence note count the parts of the tier", {
  d <- gamm_c_disyllabic()
  srv <- gamm_c_server(d)
  shiny::testServer(srv$server, {
    do.call(session$setInputs, modifyList(gamm_c_fit_inputs, list(gamm_f0_var = "f0")))
    # Two parts per token: syllable_tbound is the default Time (gap kept)
    expect_identical(gamm_c_selected(gamm_c_html(output$ui_gamm), "gamm_time_var"), "syllable_tbound")

    # syllable_t01 restarts in each syllable: the red warning, no blue note
    session$setInputs(gamm_time_var = "syllable_t01")
    warn <- gamm_c_html(output$gamm_multisyl_note)
    expect_match(warn, "runs from 0 to 1 <em>within</em> each syllable, from its first f0 to its last",
                 fixed = TRUE)
    expect_match(warn, "not a valid time axis for a whole-word model", fixed = TRUE)
    expect_match(warn, "<code>token_t01</code> (whole word, syllable ratio kept)", fixed = TRUE)
    # Each syllable is on 0-1 here, so the word's own tone pools them: the
    # other warning too, as Summarise refuses such a fit
    expect_match(warn, "so each tone&rsquo;s smooth would pool the syllables of its words", fixed = TRUE)
    expect_null(output$gamm_timenorm_note)

    # word_t01 has one part per token: a whole-token axis, so the blue note
    session$setInputs(gamm_time_var = "word_t01")
    expect_null(output$gamm_multisyl_note)
    note <- gamm_c_html(output$gamm_timenorm_note)
    expect_match(note, "<code>word_t01</code> is already on 0&ndash;1", fixed = TRUE)
    expect_match(note, "its name marks a 0&ndash;1 axis", fixed = TRUE)
    expect_match(note, "each word&rsquo;s first and last f0", fixed = TRUE)
    expect_match(note, "fit_gamm(..., time_normalised = \"no\")", fixed = TRUE)
    expect_null(output$gamm_track_edges)

    # The syllables in sequence: their own note, with the limit at the boundary
    session$setInputs(gamm_time_var = "syllable_tseq")
    expect_null(output$gamm_multisyl_note)
    expect_null(output$gamm_track_edges)
    note <- gamm_c_html(output$gamm_timenorm_note)
    expect_match(note, "<code>syllable_tseq</code> puts the syllables in sequence", fixed = TRUE)
    expect_match(note, "one smooth cannot follow an f0 jump there", fixed = TRUE)
    expect_match(note, "on <code>syllable_t01</code>", fixed = TRUE)
    expect_match(note, paste("To model the whole word, use <code>syllable_tbound</code> (in sequence, gap kept)",
                             "or <code>token_t01</code>"), fixed = TRUE)

    # The syllables at the TextGrid boundaries: also kept on its own scale,
    # and the gap is kept, so the f0-jump limit does not apply
    session$setInputs(gamm_time_var = "syllable_tbound")
    expect_null(output$gamm_multisyl_note)
    expect_null(output$gamm_track_edges)
    note <- gamm_c_html(output$gamm_timenorm_note)
    expect_match(note, paste("<code>syllable_tbound</code> puts the syllables in sequence, gap kept:",
                             "0 is the word&rsquo;s first f0, the TextGrid boundaries sit at 1, 2"),
                 fixed = TRUE)
    expect_match(note, "The fit keeps this scale rather than rescaling each token to 0&ndash;1",
                 fixed = TRUE)
    expect_match(note, "so one smooth can follow an f0 jump across it.", fixed = TRUE)
    expect_no_match(note, "cannot follow", fixed = TRUE)
    # word_tbound has one part per token: the 0-1 note, as for word_tseq
    session$setInputs(gamm_time_var = "word_tbound")
    expect_null(output$gamm_multisyl_note)
    note <- gamm_c_html(output$gamm_timenorm_note)
    expect_no_match(note, "puts the syllables in sequence", fixed = TRUE)
    expect_match(note, "<code>word_tbound</code> looks already on 0&ndash;1", fixed = TRUE)

    # word_tseq has one part per token: nothing to put in sequence, so not
    # that note but the 0-1 note, by its values
    session$setInputs(gamm_time_var = "word_tseq")
    expect_null(output$gamm_multisyl_note)
    note <- gamm_c_html(output$gamm_timenorm_note)
    expect_no_match(note, "puts the syllables in sequence", fixed = TRUE)
    expect_match(note, "<code>word_tseq</code> looks already on 0&ndash;1", fixed = TRUE)

    # The guide: the limit at the boundary in the "Raise k" tip, and the
    # whole word as the other route
    guide <- gamm_c_html(output$gamm_guide)
    expect_match(guide, "no <em>k</em> lets one smooth follow an f0 jump there", fixed = TRUE)
    expect_match(guide, paste("For such words, model the whole word on <code>&lt;tier&gt;_tbound</code>,",
                              "which keeps the gap and still lines the boundaries up, or on",
                              "<code>token_t01</code>"), fixed = TRUE)
    # The Time item: both in-sequence axes keep their scale; the tie is on _tseq
    txt <- gsub("\\s+", " ", gsub("<[^>]*>", "", guide))
    expect_match(txt, paste("A &lt;tier&gt;_tseq or &lt;tier&gt;_tbound column is kept on its own",
                            "0-to-n scale. On a &lt;tier&gt;_tseq column, one syllable's last f0"),
                 fixed = TRUE)
    expect_match(guide, "(<code>&lt;tier&gt;_tbound</code>) or on the whole word", fixed = TRUE)
    expect_match(guide, "Or model each syllable as its own token on <code>&lt;syllable_tier&gt;_t01</code>",
                 fixed = TRUE)
    # One tip holds both routes; no second bullet repeats token_t01
    expect_no_match(guide, "For the whole word with its syllable ratio kept", fixed = TRUE)
    # The red warning names the in-sequence columns, not a placeholder
    session$setInputs(gamm_time_var = "syllable_t01")
    warn <- gamm_c_html(output$gamm_multisyl_note)
    expect_match(warn, paste("use <code>syllable_tseq</code> (syllables in sequence),",
                             "<code>syllable_tbound</code> (in sequence, gap kept) or <code>token_t01</code>"),
                 fixed = TRUE)
    expect_no_match(warn, "&hellip;", fixed = TRUE)
    expect_match(guide, "so keep each token", fixed = TRUE)
    expect_no_match(guide, "fit one smooth across the whole word", fixed = TRUE)
    # ... and the columns for one syllable at a time, in the warning, the
    # guide and the in-sequence note
    expect_match(warn, paste("with <code>syllable_position</code> as the Token ID and",
                             "<code>syllable_tone</code> as the Tone category (Normalise adds both",
                             "when it normalises time by the tier, with the tone column as its Tone",
                             "category)"),
                 fixed = TRUE)
    expect_match(guide, paste("<code>&lt;syllable_tier&gt;_t01</code>, with",
                              "<code>&lt;syllable_tier&gt;_position</code> as the Token ID and",
                              "<code>&lt;syllable_tier&gt;_tone</code> as the Tone category."), fixed = TRUE)
    session$setInputs(gamm_time_var = "syllable_tseq")
    expect_match(gamm_c_html(output$gamm_timenorm_note),
                 paste("on <code>syllable_t01</code>, with <code>syllable_position</code> as the Token ID",
                       "and <code>syllable_tone</code> as the Tone category."),
                 fixed = TRUE)
    # One token per syllable, but the word's own tone: each tone's smooth
    # would pool the word's syllables, so the other warning, and where to
    # get the per-syllable tone (this data has none)
    session$setInputs(gamm_time_var = "syllable_t01", gamm_token_var = "syllable_position")
    warn <- gamm_c_html(output$gamm_multisyl_note)
    expect_match(warn, paste("The Tone category variable is the same on every syllable of each",
                             "word, so each tone&rsquo;s smooth would pool the syllables of its words. For one smooth per tone and syllable, pick",
                             "<code>syllable_tone</code>, the word&rsquo;s tone with the syllable&rsquo;s",
                             "place, as the Tone category. Normalise adds it when it normalises time by",
                             "the syllable tier, with <code>tone</code> as its Tone category."),
                 fixed = TRUE)
    expect_no_match(warn, "not a valid time axis", fixed = TRUE)
  })
  # With the tone per syllable as the Tone, syllable_t01 is a whole-token axis: no warning
  d2 <- normalise_time_landmarks(d, "time", "syllable", f0 = "f0", token = "token", tone = "tone")
  shiny::testServer(gamm_c_server(d2)$server, {
    do.call(session$setInputs, modifyList(gamm_c_fit_inputs, list(
      gamm_f0_var = "f0", gamm_time_var = "syllable_t01", gamm_token_var = "syllable_position")))
    # The word's tone still warns, now without where to get syllable_tone
    warn <- gamm_c_html(output$gamm_multisyl_note)
    expect_match(warn, "is the same on every syllable of each word", fixed = TRUE)
    expect_no_match(warn, "Normalise adds", fixed = TRUE)
    session$setInputs(gamm_tone_var = "syllable_tone")
    expect_null(output$gamm_multisyl_note)
  })
  # The predictions carry the mark that Summarise refuses: the word's tone
  # pools the syllables whatever the token, a tone per syllable does not
  srv2 <- gamm_c_server(d2)
  shiny::testServer(srv2$server, {
    do.call(session$setInputs, modifyList(gamm_c_fit_inputs, list(
      gamm_f0_var = "f0", gamm_time_var = "syllable_t01", gamm_token_var = "syllable_position",
      gamm_ri_item = FALSE)))
    suppressWarnings(session$setInputs(gamm_button = 1))
    expect_false(is.null(srv2$pred()))
    expect_identical(attr(srv2$pred(), "pooled"), "tone")
    session$setInputs(gamm_tone_var = "syllable_tone")
    suppressWarnings(session$setInputs(gamm_button = 2))
    expect_true(all(grepl("_[12]$", srv2$pred()$tone)))
    expect_null(attr(srv2$pred(), "pooled"))
    session$setInputs(gamm_token_var = "token")
    suppressWarnings(session$setInputs(gamm_button = 3))
    expect_null(attr(srv2$pred(), "pooled"))
  })

  # Only the word tier: the Time menu picks word_t01, not word_tseq
  w <- d[, setdiff(names(d), c(grep("^syl", names(d), value = TRUE), "token_t01"))]
  shiny::testServer(gamm_c_server(w)$server, {
    expect_identical(gamm_c_selected(gamm_c_html(output$ui_gamm), "gamm_time_var"), "word_t01")
  })
})

test_that("GAMM: a word_t01 whose f0 misses 0 or 1 gets the notice, judged per word", {
  d <- gamm_c_disyllabic()
  # word_t01 as shinytone 1.0.0 built it: from the interval's start boundary
  # to its end boundary
  d$word_t01 <- (d$time - d$word_start) / (d$word_end - d$word_start)
  shiny::testServer(gamm_c_server(d)$server, {
    do.call(session$setInputs, modifyList(gamm_c_fit_inputs,
                                          list(gamm_f0_var = "f0", gamm_time_var = "word_t01")))
    edge <- gamm_c_html(output$gamm_track_edges)
    expect_match(edge, "in all 16 <code>word</code> parts the f0 does not", fixed = TRUE)
    expect_match(edge, "Make <code>word_t01</code> again in <strong>Normalise</strong>", fixed = TRUE)
    expect_match(gamm_c_html(output$gamm_timenorm_note), "(see the notice above)", fixed = TRUE)
  })
})

test_that("GAMM: the Tone menu says the column is used as a factor", {
  # Tones as an ordered factor: two classes, so sapply(d, class) is a list
  d <- gamm_c_data()
  d$tone <- factor(d$tone, ordered = TRUE)
  expect_true(is.list(sapply(d, class)))
  srv <- gamm_c_server(d)
  shiny::testServer(srv$server, {
    ui <- output$ui_gamm
    opts <- expect_tone_menu(ui, "gamm_tone_var", d, plain_id = "gamm_speaker_var")
    expect_identical(names(opts)[opts == "tone"], "tone {factor}")
    expect_identical(names(opts)[opts == "item"], "item {character \u2192 factor}")
    expect_identical(names(opts)[opts == "time"], "time {numeric \u2192 factor}")
    expect_identical(gamm_c_selected(gamm_c_html(ui), "gamm_tone_var"), "tone")
  })
})

test_that("GAMM: a column named char is the item; ti() terms read time first", {
  d <- gamm_c_data()
  names(d)[names(d) == "item"] <- "char"
  srv <- gamm_c_server(d)
  shiny::testServer(srv$server, {
    expect_identical(gamm_c_selected(gamm_c_html(output$ui_gamm), "gamm_item_var"), "char")
    # bam(discrete = TRUE) can put the duration margin first in a ti() label
    cn <- list(time = "time", tone = "tone", duration = "dur")
    expect_identical(
      gamm_user_names(c("ti(.duration,.time_norm)", "ti(.duration,.time_norm):.tone_ordT2",
                        "ti(.time_norm,.duration):.toneT1"), cn),
      c("ti(time,dur)", "ti(time,dur):tone.ordT2", "ti(time,dur):toneT1"))
  })
})

# gamm_c_data() with one duration per token, `dur`, in seconds
gamm_c_dur_data <- function() {
  d <- gamm_c_data()
  set.seed(21)
  toks <- unique(d$token)
  dur  <- stats::setNames(round(stats::runif(length(toks), 0.08, 0.2), 4), toks)
  d$dur <- unname(dur[d$token])
  d
}

# Run the "Show R code" text on its own, as a fresh script would, without
# its diagnostics block (plots, itsadug), and return its environment.
gamm_c_run <- function(code) {
  code <- sub("(?s)# --- Model diagnostics ---.*?(# Predict population-level)", "\\1", code,
              perl = TRUE)
  env <- new.env(parent = globalenv())
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  utils::capture.output(invisible(
    suppressWarnings(suppressMessages(eval(parse(text = code, encoding = "UTF-8"), env)))))
  env
}

test_that("GAMM: the Duration x tone box shows only with a duration column", {
  srv <- gamm_c_server(gamm_c_dur_data())
  shiny::testServer(srv$server, {
    html <- gamm_c_html(output$ui_gamm)
    expect_match(html, 'data-display-if="input.gamm_dur_var != &#39;none&#39;"', fixed = TRUE)
    expect_match(html, 'id="gamm_dur_by_tone"', fixed = TRUE)
    # A short label, with what the box does in the grey text under it
    expect_match(html, "<span>Duration \u00d7 tone</span>", fixed = TRUE)
    expect_match(gsub("[[:space:]]+", " ", html),
                 paste("Duration can change each tone's contour.",
                       "Adds s(duration, by = tone) and ti(time, duration, by = tone).",
                       "Each tone's curve is drawn at its own median duration."),
                 fixed = TRUE)
    # The box comes right after the Duration menu, and is not ticked
    expect_lt(regexpr('id="gamm_dur_var"', html, fixed = TRUE)[1],
              regexpr('id="gamm_dur_by_tone"', html, fixed = TRUE)[1])
    expect_lt(regexpr('id="gamm_dur_by_tone"', html, fixed = TRUE)[1],
              regexpr('id="gamm_smooth_type"', html, fixed = TRUE)[1])
    expect_no_match(html, 'id="gamm_dur_by_tone" checked', fixed = TRUE)
  })
})

test_that("GAMM: Duration x tone reaches the fit, the tables, the caption and the R code", {
  skip_if_not_installed("mgcv")
  d   <- gamm_c_dur_data()
  csv <- tempfile("gamm_dur_", fileext = ".csv")
  utils::write.csv(d, csv, row.names = FALSE)
  on.exit(unlink(csv), add = TRUE)
  tok <- d[!duplicated(d$token), ]
  med <- vapply(split(tok$dur, tok$tone), stats::median, numeric(1))

  for (st in c("difference", "separate")) {
    srv <- gamm_c_server(d, plots = TRUE)
    shiny::testServer(srv$server, {
      inp <- utils::modifyList(gamm_c_fit_inputs, list(
        gamm_dur_var = "dur", gamm_dur_by_tone = TRUE, gamm_smooth_type = st,
        gamm_ar1 = TRUE))
      do.call(session$setInputs, inp)
      suppressWarnings(session$setInputs(gamm_button = 1))
      fit <- gamm_fit_obj()
      expect_true(fit$duration_by_tone, info = st)
      expect_equal(fit$duration_median, med, info = st)
      by <- if (st == "difference") "tone.ord" else "tone"
      ti_by <- sprintf('ti(time, dur, by = %s, k = c(5, 5), bs = c("tp", "cr"))', by)
      expect_match(gamm_formula_str(), ti_by, fixed = TRUE, info = st)
      # The summary shows the formula; the smooth table names the terms
      sm <- gamm_summary_data()$s_table$Smooth
      expect_true(all(paste0(c("s(dur):", "ti(time,dur):"), by, "T2") %in% sm), info = st)
      expect_false(any(grepl(".duration", sm, fixed = TRUE)), info = st)
      expect_match(gamm_c_html(output$gamm_summary), ti_by, fixed = TRUE, info = st)

      # The curves: each tone at its own median duration, in brackets in
      # the key, as the line under the plot says
      curves <- gamm_plot_data()
      expect_equal(attr(curves, "duration_at"), med, info = st)
      cap <- gamm_c_html(output$gamm_dur_caption)
      expect_match(cap, "Each tone is drawn at its own median duration (dur), in brackets in the key.",
                   fixed = TRUE, info = st)
      key <- levels(ggplot2::ggplot_build(gamm_prediction_plot(curves, gamm_fit_obj()))$plot$data$tone)
      expect_identical(key, sprintf("%s (%s)", c("T1", "T2"),
                                    c(gamm_sig3(med[["T1"]]), gamm_sig3(med[["T2"]]))), info = st)

      # The R code fits the same model and draws the same curves
      session$setInputs(dataset_name = sub("[.]csv$", "", csv), gamm_show_code = 1)
      code <- gamm_c_code(output$gamm_r_code)
      expect_match(code, sub("time,", "time_norm,", ti_by, fixed = TRUE), fixed = TRUE, info = st)
      expect_match(code, 'tok_key  <- interaction(dat$token, dat$tone, drop = TRUE, sep = "\\r")',
                   fixed = TRUE)
      expect_match(code, "tok_dur  <- tapply(dat$dur, tok_key, mean)", fixed = TRUE)
      expect_match(code, "dur_at   <- tapply(tok_dur, factor(tok_tone, levels = tone_levels), median)",
                   fixed = TRUE)
      expect_match(code, sprintf("newdat$dur <- as.numeric(dur_at[as.character(newdat$%s)])", by),
                   fixed = TRUE)
      # The duration terms stay in the curves
      expect_no_match(code, '"s(dur)"', fixed = TRUE)
      expect_no_match(code, "mean(dat$dur", fixed = TRUE)
      run <- gamm_c_run(code)
      expect_equal(run$rho, fit$rho, tolerance = 1e-6, info = st)
      expect_equal(as.numeric(run$dur_at), as.numeric(med), info = st)
      j <- match(paste(curves$tone, round(curves$time, 10)),
                 paste(run$newdat[[by]], round(run$newdat$time_norm, 10)))
      expect_false(anyNA(j), info = st)
      expect_equal(run$newdat$fit[j], curves$f0_predicted, tolerance = 1e-6, info = st)
    })
  }
})

test_that("GAMM: without Duration x tone, or without a duration column, nothing changes", {
  skip_if_not_installed("mgcv")
  d <- gamm_c_dur_data()
  srv <- gamm_c_server(d)
  shiny::testServer(srv$server, {
    # A duration column, the box not ticked: s(dur) alone, at the mean
    do.call(session$setInputs, utils::modifyList(gamm_c_fit_inputs, list(gamm_dur_var = "dur")))
    suppressWarnings(session$setInputs(gamm_button = 1))
    expect_false(gamm_fit_obj()$duration_by_tone)
    expect_match(gamm_formula_str(), ' + s(dur) + s(speaker, bs = "re")', fixed = TRUE)
    expect_null(attr(gamm_plot_data(), "duration_at"))
    expect_null(output$gamm_dur_caption)
    session$setInputs(gamm_show_code = 1)
    code <- gamm_c_code(output$gamm_r_code)
    expect_match(code, 'if (any(s$term %in% c("speaker", "item"))) s$label', fixed = TRUE)
    expect_match(code, 'exclude = c(re_terms, "s(dur)")', fixed = TRUE)
    expect_match(code, "newdat$dur <- mean(dat$dur, na.rm = TRUE)", fixed = TRUE)
    expect_no_match(code, "ti(", fixed = TRUE)

    # The box ticked, then the Duration menu back on None: no duration at all
    session$setInputs(gamm_dur_by_tone = TRUE, gamm_dur_var = "none")
    suppressWarnings(session$setInputs(gamm_button = 2))
    expect_false(gamm_fit_obj()$duration_by_tone)
    expect_null(gamm_fit_obj()$col_names$duration)
    expect_null(output$gamm_dur_caption)
    code <- gamm_c_code(output$gamm_r_code)
    expect_no_match(code, "dat$dur", fixed = TRUE)
    expect_no_match(code, "s(dur", fixed = TRUE)
  })
})

test_that("GAMM: the size warning names the duration x tone terms", {
  d <- gamm_c_dur_data()
  big <- d[rep(seq_len(nrow(d)), 20), ]   # 5280 rows
  srv <- gamm_c_server(big)
  shiny::testServer(srv$server, {
    session$setInputs(gamm_dataset = "uploaded", gamm_rs_type = "none", gamm_ar1 = FALSE,
                      gamm_dur_var = "dur", gamm_dur_by_tone = TRUE)
    expect_match(gamm_c_html(output$gamm_warning),
                 "Large dataset (5,280 rows) with duration \u00d7 tone terms. Fitting may take several minutes.",
                 fixed = TRUE)
    session$setInputs(gamm_rs_type = "ref_diff", gamm_ar1 = TRUE)
    expect_match(gamm_c_html(output$gamm_warning),
                 paste("with complex random effects, AR1 correction and duration \u00d7 tone terms.",
                       "Fitting may take several minutes."), fixed = TRUE)
    # Without a duration column the box does nothing
    session$setInputs(gamm_dur_var = "none")
    expect_match(gamm_c_html(output$gamm_warning),
                 "with complex random effects and AR1 correction. Fitting", fixed = TRUE)
    # AR1 alone is named as AR1 alone
    session$setInputs(gamm_rs_type = "none")
    expect_match(gamm_c_html(output$gamm_warning),
                 "Large dataset (5,280 rows) with AR1 correction. Fitting", fixed = TRUE)
  })
})

test_that("GAMM: with one speaker, the size warning counts only the terms the fit uses", {
  d <- gamm_c_data()
  d <- d[d$speaker == d$speaker[1], ]
  big <- d[rep(seq_len(nrow(d)), ceiling(5100 / nrow(d))), ]
  srv <- gamm_c_server(big)
  shiny::testServer(srv$server, {
    do.call(session$setInputs, utils::modifyList(gamm_c_fit_inputs, list(
      gamm_rs_type = "ref_diff", gamm_ri_item = FALSE, gamm_ar1 = TRUE)))
    # The fit leaves out the speaker smooths, so they are not "complex
    # random effects" here
    expect_identical(gamm_re_use()$rs_type, "none")
    html <- gamm_c_html(output$gamm_warning)
    expect_match(html, "rows) with AR1 correction. Fitting", fixed = TRUE)
    expect_no_match(html, "complex random effects", fixed = TRUE)
    # The coefficients too: as many as with no speaker smooths picked
    coefs <- gamm_model_size()$coefs
    session$setInputs(gamm_rs_type = "none")
    expect_equal(gamm_model_size()$coefs, coefs)
  })
})

# gamm_c_data() with a third tone, T3: T1's tokens 40 Hz higher
gamm_c_data3 <- function() {
  d  <- gamm_c_data()
  t3 <- d[d$tone == "T1", ]
  t3$tone  <- "T3"
  t3$token <- sub("_T1_", "_T3_", t3$token, fixed = TRUE)
  t3$utt   <- paste0(t3$utt, "c")
  for (v in c("f0", "f0_corrected", "f0_smooth")) t3[[v]] <- t3[[v]] + 40
  rbind(d, t3)
}

# The pairwise differences of the R code's run (`diffs`, pairs as "B - A")
# matched to the tab's: same pairs, times and values
gamm_c_expect_diffs <- function(run, app, info = NULL) {
  expect_identical(levels(run$diffs$pair), gsub("\u2212", "-", levels(app$pair), fixed = TRUE),
                   info = info)
  expect_identical(nrow(run$diffs), nrow(app), info = info)
  expect_equal(run$diffs$time_norm, app$time, tolerance = 1e-10, info = info)
  expect_equal(run$diffs$diff, app$diff, tolerance = 1e-6, info = info)
  expect_equal(run$diffs$se, app$se, tolerance = 1e-6, info = info)
}

test_that("GAMM: pairwise tone differences follow any fit, with a menu, a caption and a download", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("ggplot2")
  d   <- gamm_c_data3()
  csv <- tempfile("gamm_pairs_", fileext = ".csv")
  utils::write.csv(d, csv, row.names = FALSE)
  on.exit(unlink(csv), add = TRUE)
  srv <- gamm_c_server(d, plots = TRUE)
  shiny::testServer(srv$server, {
    do.call(session$setInputs, gamm_c_fit_inputs)
    # Nothing before a fit
    expect_null(output$gamm_pairs_ui)
    expect_null(output$gamm_dur_effect_ui)
    suppressWarnings(session$setInputs(gamm_button = 1))
    fit <- gamm_fit_obj()

    html <- gamm_c_html(output$gamm_pairs_ui)
    expect_match(html, "<h4[^>]*>Pairwise tone differences</h4>")
    expect_identical(gamm_c_selected(html, "gamm_pair_mode"), "__all__")
    for (tn in c("T1", "T2", "T3"))
      expect_match(html, sprintf('<option value="%s">Each tone against %s</option>', tn, tn),
                   fixed = TRUE)
    expect_match(html, 'id="gamm_pairs_plot"', fixed = TRUE)
    expect_match(html, 'id="gamm_pairs_download"', fixed = TRUE)
    expect_match(html, "Download pairwise plot", fixed = TRUE)
    # No duration x tone: no duration-effect plot
    expect_null(output$gamm_dur_effect_ui)

    # Every pair, later tone minus earlier tone, as the package computes it
    pd <- gamm_pairs_data()
    expect_identical(levels(pd$pair), paste(c("T2", "T3", "T3"), "\u2212", c("T1", "T1", "T2")))
    expect_equal(pd, gamm_tone_differences(fit, n = 200))
    expect_match(gamm_c_html(output$gamm_pairs_caption), paste(
      "Later tone minus earlier tone, in the order of the Tone menu.",
      "Shaded: pointwise 95% confidence interval. Red: where it excludes 0.",
      "With many pairs, some stretches will be red by chance.</p>"), fixed = TRUE)

    # The plot: one panel per pair, a red line where the interval excludes 0.
    # One row of panels: the y title takes two lines.
    p <- gamm_pairs_plot(pd, fit)
    expect_identical(p$labels$y, paste0("Difference in predicted\n",
                                        srv$helpers$f0_axis_label("f0_corrected")))
    expect_identical(p$facet$params$ncol, 3L)
    b   <- ggplot2::ggplot_build(p)
    red <- which(vapply(p$layers, function(l) identical(l$aes_params$colour, "#c0392b"), logical(1)))
    geom <- unname(vapply(p$layers[red], function(l) class(l$geom)[1], ""))
    expect_identical(geom, c("GeomLine", "GeomPoint"))
    expect_identical(!is.na(b$data[[red[1]]]$y) | !is.na(b$data[[red[2]]]$y), pd$excludes_zero)
    # T3 lies 40 Hz above T1: red all along
    expect_true(all(pd$excludes_zero[pd$tone_b == "T3" & pd$tone_a == "T1"]))
    # The 0-1 axis is labelled 0, 0.5 and 1
    expect_identical(b$layout$panel_params[[1]]$x$get_labels(), c("0", "0.5", "1"))
    img <- output$gamm_pairs_plot
    expect_identical(c(img$width, img$height), c(800, 300))

    # A stretch of one time point is a red dot, not a line
    lone <- pd
    lone$excludes_zero <- FALSE
    lone$excludes_zero[c(50, 120, 121, 260)] <- TRUE
    bl <- ggplot2::ggplot_build(gamm_pairs_plot(lone, fit))
    expect_identical(which(!is.na(bl$data[[red[1]]]$y)), c(120L, 121L))
    expect_identical(which(!is.na(bl$data[[red[2]]]$y)), c(50L, 260L))

    # Each tone against T2: two pairs, a narrower plot, its own first sentence
    session$setInputs(gamm_pair_mode = "T2")
    pd2 <- gamm_pairs_data()
    expect_identical(levels(pd2$pair), c("T1 \u2212 T2", "T3 \u2212 T2"))
    expect_equal(pd2, gamm_tone_differences(fit, against = "T2", n = 200))
    expect_match(gamm_c_html(output$gamm_pairs_caption), "Each tone minus T2. Shaded:", fixed = TRUE)
    img <- output$gamm_pairs_plot
    expect_identical(c(img$width, img$height), c(640, 300))
    expect_identical(gamm_pairs_layout(15), list(ncol = 5L, nrow = 3, width = 800, height = 680))
    expect_identical(gamm_pairs_layout(1)$width, 640)
    # Two rows or more: the y title on one line
    pd6 <- rbind(pd, pd)
    pd6$pair <- paste(pd6$pair, rep(c("a", "b"), each = nrow(pd)))
    pd6$pair <- factor(pd6$pair, levels = unique(pd6$pair))
    p6 <- gamm_pairs_plot(pd6, fit)
    expect_identical(gamm_pairs_layout(6)$nrow, 2)
    expect_identical(p6$labels$y, paste("Difference in predicted",
                                        srv$helpers$f0_axis_label("f0_corrected")))

    # The download is the plot as a PNG
    session$setInputs(gamm_filename = "toy")
    png_path <- output$gamm_pairs_download
    expect_true(file.exists(png_path))
    expect_identical(readBin(png_path, "raw", 8),
                     as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a)))

    # A new fit keeps the menu's choice
    suppressWarnings(session$setInputs(gamm_button = 2))
    expect_identical(gamm_c_selected(gamm_c_html(output$gamm_pairs_ui), "gamm_pair_mode"), "T2")

    # The R code computes every pair the same way, with mgcv alone
    session$setInputs(gamm_pair_mode = "__all__", dataset_name = sub("[.]csv$", "", csv),
                      gamm_show_code = 1)
    code <- gamm_c_code(output$gamm_r_code)
    expect_match(code, "# --- Pairwise tone differences ---", fixed = TRUE)
    expect_match(code, "itsadug::plot_diff()", fixed = TRUE)
    expect_match(code, paste0('Xp    <- predict(model, newdata = newdat, type = "lpmatrix", ',
                              'exclude = re_terms)'), fixed = TRUE)
    expect_match(code, "a <- newdat$tone == p[1]", fixed = TRUE)
    expect_match(code, "pairs <- combn(tone_levels, 2, simplify = FALSE)\n", fixed = TRUE)
    expect_no_match(code, "How duration changes each tone", fixed = TRUE)
    # A stretch of one time point gets a red dot
    expect_match(code, "geom_point(data = diffs[lone, ]", fixed = TRUE)
    gamm_c_expect_diffs(gamm_c_run(code), gamm_pairs_data())

    # Each tone against T2 in the menu: the R code computes those pairs
    session$setInputs(gamm_pair_mode = "T2")
    code <- gamm_c_code(output$gamm_r_code)
    expect_match(code, paste0('against <- "T2"\n',
                              'pairs <- lapply(setdiff(tone_levels, against), function(b) c(against, b))'),
                 fixed = TRUE)
    expect_match(code, "# pairs <- combn(tone_levels, 2, simplify = FALSE)", fixed = TRUE)
    expect_match(code, "# Each tone minus T2. The differences", fixed = TRUE)
    gamm_c_expect_diffs(gamm_c_run(code), gamm_pairs_data())
  })
})

test_that("GAMM: Duration x tone adds the duration plot; the R code draws it and the differences", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("ggplot2")
  d   <- gamm_c_dur_data()
  csv <- tempfile("gamm_dureff_", fileext = ".csv")
  utils::write.csv(d, csv, row.names = FALSE)
  on.exit(unlink(csv), add = TRUE)
  tok <- d[!duplicated(d$token), ]
  srv <- gamm_c_server(d, plots = TRUE)
  shiny::testServer(srv$server, {
    # Speaker + Speaker by Tone smooths: the by-tone ones are left out too
    do.call(session$setInputs, utils::modifyList(gamm_c_fit_inputs, list(
      gamm_dur_var = "dur", gamm_dur_by_tone = TRUE, gamm_smooth_type = "difference",
      gamm_rs_type = "ref_diff", gamm_ri_speaker = FALSE)))
    suppressWarnings(session$setInputs(gamm_button = 1))
    fit <- gamm_fit_obj()
    expect_true(fit$duration_by_tone)

    html <- gamm_c_html(output$gamm_dur_effect_ui)
    expect_match(html, "<h4[^>]*>How duration changes each tone</h4>")
    expect_match(html, 'id="gamm_dur_effect_plot"', fixed = TRUE)
    expect_match(gsub("[[:space:]]+", " ", html), paste(
      "Each panel shows one tone at the 10th, 50th and 90th percentile of its own token",
      "durations (dur). The panel title gives them. Shaded: pointwise 95% confidence",
      "interval. Random effects are left out."), fixed = TRUE)
    # The duration plot comes first, then the pairwise differences
    expect_match(gamm_c_html(output$gamm_pairs_caption),
                 "by chance. Each tone at its own median duration.</p>", fixed = TRUE)

    dc <- gamm_dur_effect_data()
    expect_equal(dc, predict_gamm_duration(fit, n = 200))
    q <- vapply(split(tok$dur, tok$tone), stats::quantile, numeric(3), probs = c(0.1, 0.5, 0.9))
    expect_equal(dc$duration[dc$time == 0], as.numeric(q))
    # One panel per tone, titled with its three durations; light to dark blue
    p <- gamm_dur_effect_plot(dc, fit)
    b <- ggplot2::ggplot_build(p)
    expect_identical(levels(b$plot$data$panel),
                     sprintf("%s (%s)", c("T1", "T2"),
                             apply(q, 2, function(x) paste(gamm_sig3(x), collapse = " / "))))
    expect_identical(p$facet$params$ncol, 3)
    sc <- b$plot$scales$get_scales("colour")
    expect_identical(unname(sc$map(c("short", "median", "long"))), gamm_dur_pal)
    expect_identical(sc$name, "Duration (10th / 50th / 90th percentile of the tone)")
    img <- output$gamm_dur_effect_plot
    expect_identical(c(img$width, img$height), c(800, 370))
    # The 0-1 axis reads 0, 0.5 and 1, with a gap between the panels
    expect_identical(b$layout$panel_params[[1]]$x$get_labels(), c("0", "0.5", "1"))
    expect_s3_class(p$theme$panel.spacing.x, "unit")

    # The saved main plot says what the key's brackets are, as a caption
    # wrapped to the plot's width, and is taller for it
    txt <- gamm_dur_caption_text(gamm_plot_data(), fit)
    expect_identical(txt, "Each tone is drawn at its own median duration (dur), in brackets in the key.")
    cap <- gamm_png_caption(txt, width = 40)$caption
    expect_length(strsplit(cap, "\n")[[1]], 2)
    expect_identical(gsub("\n", " ", cap), txt)
    session$setInputs(gamm_filename = "toy")
    png_path <- output$gamm_download
    hdr <- readBin(png_path, "raw", 24)
    # 6 inches at 300 dpi without a caption
    expect_gt(sum(as.integer(hdr[21:24]) * 256^(3:0)), 1800)

    # The duration curves and the heatmaps download as they are on the page
    # (800 pixels wide there, at 72 to the inch), at 300 dpi
    expect_match(html, 'id="gamm_dur_effect_download"', fixed = TRUE)
    expect_match(html, 'id="gamm_dur_map_download"', fixed = TRUE)
    png_size <- function(path) {
      b <- readBin(path, "raw", 24)
      expect_identical(b[1:8], as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a)))
      c(sum(as.integer(b[17:20]) * 256^(3:0)), sum(as.integer(b[21:24]) * 256^(3:0)))
    }
    devices <- grDevices::dev.list()
    size <- c(800, gamm_dur_curves_height()) / 72 * 300
    expect_true(all(abs(png_size(output$gamm_dur_effect_download) - size) <= 1))
    size <- c(800, gamm_dur_map_height()) / 72 * 300
    pink <- output$gamm_dur_map_download
    expect_true(all(abs(png_size(pink) - size) <= 1))
    expect_match(basename(output$gamm_dur_effect_download), "toy_duration.png", fixed = TRUE)
    expect_match(basename(pink), "toy_heatmaps.png", fixed = TRUE)
    # No graphics device is left open, and the menu's colours are used
    expect_identical(grDevices::dev.list(), devices)
    pink <- readBin(pink, "raw", file.size(pink))
    session$setInputs(gamm_map_colours = "viridis")
    other <- output$gamm_dur_map_download
    expect_false(identical(readBin(other, "raw", file.size(other)), pink))
    session$setInputs(gamm_map_colours = "pink")

    # The R code: the duration curves and the pairwise differences, with the
    # by-speaker smooths by tone left out by name
    session$setInputs(dataset_name = sub("[.]csv$", "", csv), gamm_show_code = 1)
    code <- gamm_c_code(output$gamm_r_code)
    expect_match(code, "# --- How duration changes each tone ---", fixed = TRUE)
    expect_match(code, 'if (any(s$term %in% c("speaker", "item"))) s$label', fixed = TRUE)
    expect_match(code, "exclude = re_terms", fixed = TRUE)
    expect_match(code, paste0("# Run the lines that make re_terms (above) on this model first.\n",
                              "# predict(model, newdata = newdat, exclude = re_terms"), fixed = TRUE)
    expect_match(code, "a <- newdat$tone.ord == p[1]", fixed = TRUE)
    run <- gamm_c_run(code)
    expect_true(all(c("s(time_norm,speaker)", "s(time_norm,speaker):tone.ordT2", "s(item)") %in%
                      run$re_terms))
    curves <- gamm_plot_data()
    j <- match(paste(curves$tone, round(curves$time, 10)),
               paste(run$newdat$tone.ord, round(run$newdat$time_norm, 10)))
    expect_equal(run$newdat$fit[j], curves$f0_predicted, tolerance = 1e-6)
    k <- match(paste(dc$tone, dc$duration_label, round(dc$time, 10)),
               paste(run$dur_curves$tone.ord, run$dur_curves$duration_label,
                     round(run$dur_curves$time_norm, 10)))
    expect_false(anyNA(k))
    expect_equal(run$dur_curves$dur[k], dc$duration, tolerance = 1e-10)
    expect_equal(run$dur_curves$fit[k], dc$f0_predicted, tolerance = 1e-6)
    expect_equal(run$dur_curves$se[k], dc$se, tolerance = 1e-6)
    gamm_c_expect_diffs(run, gamm_pairs_data())
  })
})

test_that("GAMM: Duration x tone adds heatmaps over time and duration; the R code draws them", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("ggplot2")
  d   <- gamm_c_dur_data()
  csv <- tempfile("gamm_map_", fileext = ".csv")
  utils::write.csv(d, csv, row.names = FALSE)
  on.exit(unlink(csv), add = TRUE)
  srv <- gamm_c_server(d, plots = TRUE)
  shiny::testServer(srv$server, {
    do.call(session$setInputs, utils::modifyList(gamm_c_fit_inputs, list(
      gamm_dur_var = "dur", gamm_dur_by_tone = TRUE, gamm_smooth_type = "difference")))
    suppressWarnings(session$setInputs(gamm_button = 1))
    fit <- gamm_fit_obj()
    map <- gamm_dur_map_data()
    dc  <- gamm_dur_effect_data()
    expect_equal(map, predict_gamm_surface(fit, se = FALSE))

    # Heading, colour menu, plot and caption, under the curves
    html <- gsub("[[:space:]]+", " ", gamm_c_html(output$gamm_dur_effect_ui))
    at   <- vapply(c('id="gamm_dur_effect_plot"', "Heatmaps over time and duration</h5>",
                     'id="gamm_map_colours"', 'id="gamm_dur_map_plot"',
                     "from the 5th to the 95th percentile of each tone's token durations (dur)."),
                   function(x) regexpr(x, html, fixed = TRUE)[1], numeric(1))
    expect_true(all(at > 0))
    expect_false(is.unsorted(at))
    expect_no_match(html, "Not drawn|Vertical dashed")
    img <- output$gamm_dur_map_plot
    expect_identical(c(img$width, img$height), c(800, 370))

    # One panel per tone, each filled from edge to edge over its own durations
    p <- gamm_dur_map_plot(map, dc, fit)
    b <- ggplot2::ggplot_build(p)
    expect_identical(levels(b$plot$data$tone), c("T1", "T2"))
    expect_identical(p$facet$params$ncol, 3)
    for (i in 1:2) {
      r <- range(map$duration[map$tone == c("T1", "T2")[i]])
      expect_equal(b$layout$panel_params[[i]]$y.range, r, tolerance = 0.02)
      expect_equal(b$layout$panel_params[[i]]$x.range, c(0, 1))
    }
    # Dashed lines at the durations of the curves
    is_geom <- function(g) which(vapply(p$layers, function(l) inherits(l$geom, g), logical(1)))
    expect_equal(sort(b$data[[is_geom("GeomHline")]]$yintercept),
                 sort(unique(dc[c("tone", "duration")])$duration))

    # Each number is the f0 at its place on the map, clear of the dashed lines
    txt <- b$data[[is_geom("GeomText")]]
    expect_gt(nrow(txt), 0)
    for (i in seq_len(nrow(txt))) {
      m  <- map[map$tone == c("T1", "T2")[txt$PANEL[i]], ]
      ts <- sort(unique(m$time))
      ds <- sort(unique(m$duration))
      z  <- matrix(m$f0_predicted[order(m$duration, m$time)], nrow = length(ts))
      j  <- findInterval(txt$x[i], ts, all.inside = TRUE)
      k  <- findInterval(txt$y[i], ds, all.inside = TRUE)
      expect_gte(as.numeric(txt$label[i]), min(z[j:(j + 1), k:(k + 1)]) - 1e-8)
      expect_lte(as.numeric(txt$label[i]), max(z[j:(j + 1), k:(k + 1)]) + 1e-8)
      marks <- dc$duration[dc$tone == c("T1", "T2")[txt$PANEL[i]]]
      expect_gt(min(abs(txt$y[i] - marks)) / diff(range(ds)), 0.06)
    }

    # The columns of panels line up with those of the curves above
    edges <- function(p, other) {
      grDevices::pdf(NULL, width = 8, height = 4)
      on.exit(grDevices::dev.off(), add = TRUE)
      gamm_draw_aligned(p, other)
      grid::seekViewport("layout")
      n <- ggplot2::ggplotGrob(p)
      vapply(seq_along(n$widths), function(i)
        grid::convertWidth(sum(grid::current.viewport()$layout$widths[i]), "in", valueOnly = TRUE),
        numeric(1))
    }
    curves_p <- gamm_dur_effect_plot(dc, fit)
    expect_equal(edges(curves_p, p), edges(p, curves_p))

    # The Colours menu changes the colours of the plot and of the R code
    fill <- function(pal) ggplot2::ggplot_build(gamm_dur_map_plot(map, dc, fit, pal))$plot$scales$get_scales("fill")
    expect_identical(gamm_map_pick(), "pink")
    expect_identical(gamm_map_pick("none of them"), "pink")
    expect_setequal(gamm_map_choices, names(gamm_map_pals))
    for (pal in names(gamm_map_pals)) {
      sc <- fill(pal)
      expect_equal(sc$get_limits(), range(map$f0_predicted), info = pal)   # all above 0 here
      expect_identical(tolower(sc$map(sc$get_limits())), gamm_map_pals[[pal]][c(1, length(gamm_map_pals[[pal]]))], info = pal)
    }
    expect_identical(tolower(substr(scales::viridis_pal()(6), 1, 7)), gamm_map_pals$viridis)
    # Mint to pink has its middle at 0 when f0 goes both ways
    expect_equal(gamm_map_limits(c(-2, 5), "pink"), c(-5, 5))
    expect_equal(gamm_map_limits(c(-2, 5), "navy"), c(-5, 5))
    expect_equal(gamm_map_limits(c(-2, 5), "mint"), c(-2, 5))
    expect_equal(gamm_map_limits(c(-2, 5), "viridis"), c(-2, 5))
    expect_equal(gamm_map_limits(c(100, 250), "pink"), c(100, 250))

    # A line and its number stand out from the colour they lie on: white on
    # the dark end of navy and viridis, dark elsewhere
    light <- function(h) {
      x <- grDevices::col2rgb(h) / 255
      as.vector(c(0.2126, 0.7152, 0.0722) %*% ifelse(x <= 0.04045, x / 12.92, ((x + 0.055) / 1.055)^2.4))
    }
    at <- seq(0, 1, by = 0.01)
    for (pal in names(gamm_map_pals)) {
      on  <- light(scales::gradient_n_pal(gamm_map_pals[[pal]])(at))
      ink <- gamm_map_line_colour(100 + 50 * at, c(100, 150), pal)
      expect_setequal(ink, c(gamm_map_ink, if (pal %in% c("navy", "viridis")) "white"))
      ratio <- (pmax(on, light(ink)) + 0.05) / (pmin(on, light(ink)) + 0.05)
      expect_gt(min(ratio), if (pal %in% c("navy", "viridis")) 3 else 2.4, label = pal)
    }
    # White between the dashes on those two only
    n_hline <- function(pal) sum(vapply(gamm_dur_map_plot(map, dc, fit, pal)$layers,
                                        function(l) inherits(l$geom, "GeomHline"), logical(1)))
    expect_identical(vapply(names(gamm_map_pals), n_hline, 0L),
                     c(pink = 1L, navy = 2L, mint = 1L, blue = 1L, viridis = 2L))

    # The duration axis: a column of contour_duration() is named in words,
    # with its unit, and any other column keeps its name
    expect_identical(p$labels$y, "dur")
    expect_identical(gamm_dur_label("token_f0_dur", c(0.12, 0.3, NA)), "f\u2080 contour duration (s)")
    expect_identical(gamm_dur_label("token_f0_dur", c(120, 300)), "f\u2080 contour duration (ms)")
    expect_identical(gamm_dur_label("syl_f0_dur", 0.2), "syl f\u2080 contour\nduration (s)")
    expect_identical(gamm_dur_label("token_f0_dur", NA_real_), "f\u2080 contour duration (s)")
    expect_identical(gamm_dur_label("log_dur", -1.6), "log_dur")

    session$setInputs(dataset_name = sub("[.]csv$", "", csv), gamm_show_code = 1)
    for (pal in names(gamm_map_pals)) {
      session$setInputs(gamm_map_colours = pal)
      code <- gamm_c_code(output$gamm_r_code)
      expect_match(code, paste(gamm_map_pals[[pal]], collapse = '", "'), fixed = TRUE)
      run <- gamm_c_run(code)
      j   <- match(paste(map$tone, round(map$duration, 10), round(map$time, 10)),
                   paste(run$surface$tone.ord, round(run$surface$dur, 10),
                         round(run$surface$time_norm, 10)))
      expect_false(anyNA(j))
      expect_identical(nrow(run$surface), nrow(map))
      expect_equal(run$surface$fit[j], map$f0_predicted, tolerance = 1e-6)
      expect_equal(run$f0_limits, range(map$f0_predicted), tolerance = 1e-6)
      # The script's heatmap draws without a warning
      ex  <- parse(text = code, encoding = "UTF-8")
      hit <- which(vapply(ex, function(e) startsWith(paste(deparse(e), collapse = ""),
                                                     "ggplot(surface"), logical(1)))
      expect_length(hit, 1)
      expect_no_warning(sb <- ggplot2::ggplot_build(eval(ex[[hit]], run)))
      # and has the app's line colours at the same f0 values
      cont <- sb$data[[which(vapply(sb$plot$layers, function(l) inherits(l$geom, "GeomContour"), logical(1)))]]
      expect_identical(tolower(cont$colour), tolower(gamm_map_line_colour(cont$level, run$f0_limits, pal)), info = pal)
    }
  })
})

test_that("GAMM: the R code's heatmaps leave out a tone with one duration and take a column named height", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("ggplot2")
  d <- gamm_c_data3()
  set.seed(52)
  toks <- unique(d$token)
  d$height <- unname(stats::setNames(round(stats::runif(length(toks), 0.08, 0.2), 4), toks)[d$token])
  flat <- sort(unique(d$tone))[1]
  d$height[d$tone == flat] <- 0.15
  csv <- tempfile("gamm_height_", fileext = ".csv")
  utils::write.csv(d, csv, row.names = FALSE)
  on.exit(unlink(csv), add = TRUE)
  srv <- gamm_c_server(d, plots = TRUE)
  shiny::testServer(srv$server, {
    do.call(session$setInputs, utils::modifyList(gamm_c_fit_inputs, list(
      gamm_dur_var = "height", gamm_dur_by_tone = TRUE, gamm_smooth_type = "separate")))
    suppressWarnings(session$setInputs(gamm_button = 1))
    map   <- gamm_dur_map_data()
    tones <- gamm_map_tones(map)
    expect_identical(tones, setdiff(sort(unique(d$tone)), flat))
    expect_match(gsub("[[:space:]]+", " ", gamm_c_html(output$gamm_dur_effect_ui)),
                 paste0("Not drawn, as the 5th and 95th percentiles of the durations are the same: ", flat, "."),
                 fixed = TRUE)
    drawn <- map[map$tone %in% tones, ]
    session$setInputs(dataset_name = sub("[.]csv$", "", csv), gamm_show_code = 1)
    code <- gamm_c_code(output$gamm_r_code)
    run  <- gamm_c_run(code)
    expect_identical(nrow(run$surface), nrow(drawn))
    expect_setequal(as.character(run$dur_lines$tone), tones)
    j <- match(paste(drawn$tone, round(drawn$duration, 10), round(drawn$time, 10)),
               paste(run$surface$tone, round(run$surface$height, 10), round(run$surface$time_norm, 10)))
    expect_false(anyNA(j))
    expect_equal(run$surface$fit[j], drawn$f0_predicted, tolerance = 1e-6)
    # The same colour limits as the app's plot
    lim <- ggplot2::ggplot_build(gamm_dur_map_plot(map, gamm_dur_effect_data(), gamm_fit_obj()))
    expect_equal(run$f0_limits, lim$plot$scales$get_scales("fill")$get_limits(), tolerance = 1e-6)
    ex  <- parse(text = code, encoding = "UTF-8")
    hit <- which(vapply(ex, function(e) startsWith(paste(deparse(e), collapse = ""),
                                                   "ggplot(surface"), logical(1)))
    expect_no_warning(b <- ggplot2::ggplot_build(eval(ex[[hit]], run)))
    expect_identical(nrow(b$layout$layout), length(tones))
  })
})

test_that("GAMM heatmaps: a tone with one duration is named, not drawn, and a flat tone has no lines", {
  skip_if_not_installed("ggplot2")
  srv <- gamm_c_server(gamm_c_dur_data(), plots = TRUE)
  shiny::testServer(srv$server, {
    grid <- expand.grid(time = seq(0, 1, length.out = 20), duration = seq(0.1, 0.3, length.out = 10))
    map  <- rbind(data.frame(tone = "A", grid, f0_predicted = 5 * grid$time + 10 * grid$duration),
                  data.frame(tone = "B", grid, f0_predicted = 3.21),
                  data.frame(tone = "C", time = grid$time[1:20], duration = 0.2, f0_predicted = 4))
    attr(map, "time_axis")  <- "unit"
    attr(map, "n_segments") <- 1L
    marks <- data.frame(tone = rep(c("A", "B", "C"), each = 3), duration = c(0.12, 0.2, 0.28, 0.12, 0.2, 0.28, 0.2, 0.2, 0.2))
    expect_identical(gamm_map_tones(map), c("A", "B"))
    html <- gsub("[[:space:]]+", " ", as.character(gamm_dur_map_ui(map, list(duration = "dur", time = "time"))))
    expect_match(html, "Not drawn, as the 5th and 95th percentiles of the durations are the same: C.", fixed = TRUE)
    expect_null(gamm_dur_map_ui(map[map$tone == "C", ], list(duration = "dur")))
    expect_null(gamm_dur_map_ui(NULL, list(duration = "dur")))
    p <- gamm_dur_map_plot(map, marks, list(col_names = list(f0 = "f0_st", time = "time", duration = "dur")))
    expect_no_warning(ggplot2::ggplotGrob(p))
    b <- ggplot2::ggplot_build(p)
    expect_identical(nrow(b$layout$layout), 2L)
    path <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomPath"), logical(1)))
    expect_identical(unique(as.integer(b$data[[path]]$PANEL)), 1L)
    # Nothing to label at all: still a plot
    expect_no_warning(ggplot2::ggplotGrob(gamm_dur_map_plot(
      structure(map[map$tone == "B", ], time_axis = "unit", n_segments = 1L), marks,
      list(col_names = list(f0 = "f0_st", time = "time", duration = "dur")))))
  })
})

test_that("GAMM: a duration column without Duration x tone has no duration plot", {
  skip_if_not_installed("mgcv")
  srv <- gamm_c_server(gamm_c_dur_data())
  shiny::testServer(srv$server, {
    do.call(session$setInputs, utils::modifyList(gamm_c_fit_inputs, list(gamm_dur_var = "dur")))
    suppressWarnings(session$setInputs(gamm_button = 1))
    expect_null(output$gamm_dur_effect_ui)
    expect_null(gamm_dur_effect_data())
    expect_match(gamm_c_html(output$gamm_pairs_ui), "Pairwise tone differences", fixed = TRUE)
    expect_no_match(gamm_c_html(output$gamm_pairs_caption), "median duration", fixed = TRUE)
    # A new file clears the sections with the fit
    session$setInputs(uploadfile = list(name = "x.csv"))
    expect_null(output$gamm_pairs_ui)
  })
})

test_that("GAMM: the guide says what the analyses show, the curves first", {
  srv <- gamm_c_server(gamm_c_data())
  shiny::testServer(srv$server, {
    html <- gsub("[[:space:]]+", " ", gamm_c_html(output$gamm_guide))
    expect_match(html, "<strong[^>]*>Analyses:</strong> <ul[^>]*> <li> <strong>Predicted tone contours:</strong> the average f0 contour")
    expect_match(html, paste0("<strong>How duration changes each tone:</strong> with ",
                              "<strong>Duration \u00d7 tone</strong>, each tone at the 10th"),
                 fixed = TRUE)
    expect_match(html, paste("The heatmaps below them show predicted f0 at every duration from the 5th",
                             "to the 95th percentile."),
                 fixed = TRUE)
    expect_match(html, paste("<strong>Pairwise tone differences:</strong> one tone's curve",
                             "minus another's, with a pointwise 95% confidence interval."),
                 fixed = TRUE)
  })
})

test_that("GAMM: the R code reproduces Duration x tone with AR1 and by-speaker smooths, uneven durations", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("ggplot2")
  # Three tones; a duration per token that varies a little within it, and no
  # duration on some rows (they drop out of the fit, here and in the code)
  d <- gamm_c_data3()
  set.seed(31)
  toks <- unique(d$token)
  dur  <- stats::setNames(round(stats::runif(length(toks), 0.08, 0.2), 4), toks)
  # Rounded, so the CSV the code reads holds the very numbers the app fits:
  # bam(discrete = TRUE) bins the covariates, and a last-digit change can
  # move the fit a little.
  d$dur <- round(unname(dur[d$token]) + stats::rnorm(nrow(d), sd = 0.004), 4)
  d$dur[sample(nrow(d), 30)] <- NA
  csv <- tempfile("gamm_dur_ar1_", fileext = ".csv")
  utils::write.csv(d, csv, row.names = FALSE)
  on.exit(unlink(csv), add = TRUE)
  ok  <- !is.na(d$dur)
  tok_dur  <- tapply(d$dur[ok], d$token[ok], mean)
  tok_tone <- tapply(d$tone[ok], d$token[ok], function(x) x[1])
  med <- tapply(tok_dur, tok_tone, stats::median)

  for (cfg in list(list(st = "difference", rs = "ref_diff", ar1 = TRUE),
                   list(st = "separate", rs = "speaker", ar1 = FALSE))) {
    info <- paste(cfg$st, cfg$rs)
    srv  <- gamm_c_server(d, plots = TRUE)
    shiny::testServer(srv$server, {
      do.call(session$setInputs, utils::modifyList(gamm_c_fit_inputs, list(
        gamm_dur_var = "dur", gamm_dur_by_tone = TRUE, gamm_smooth_type = cfg$st,
        gamm_rs_type = cfg$rs, gamm_ri_speaker = FALSE, gamm_ar1 = cfg$ar1)))
      suppressWarnings(session$setInputs(gamm_button = 1))
      fit <- gamm_fit_obj()
      expect_identical(nrow(fit$model$model), sum(ok), info = info)
      expect_equal(fit$duration_median, c(med), tolerance = 1e-12, info = info)
      curves <- gamm_plot_data()
      dc     <- gamm_dur_effect_data()
      pairs  <- gamm_pairs_data()

      session$setInputs(dataset_name = sub("[.]csv$", "", csv), gamm_show_code = 1)
      run <- gamm_c_run(gamm_c_code(output$gamm_r_code))
      by  <- if (cfg$st == "difference") "tone.ord" else "tone"
      expect_identical(nrow(run$dat), sum(ok), info = info)
      if (cfg$ar1) expect_equal(run$rho, fit$rho, tolerance = 1e-8, info = info)
      expect_equal(as.numeric(run$dur_at), as.numeric(med), tolerance = 1e-12, info = info)
      j <- match(paste(curves$tone, round(curves$time, 10)),
                 paste(run$newdat[[by]], round(run$newdat$time_norm, 10)))
      expect_false(anyNA(j), info = info)
      expect_equal(run$newdat$fit[j], curves$f0_predicted, tolerance = 1e-6, info = info)
      expect_equal(run$newdat$se[j], curves$se, tolerance = 1e-6, info = info)
      k <- match(paste(dc$tone, dc$duration_label, round(dc$time, 10)),
                 paste(run$dur_curves[[by]], run$dur_curves$duration_label,
                       round(run$dur_curves$time_norm, 10)))
      expect_false(anyNA(k), info = info)
      expect_equal(run$dur_curves$dur[k], dc$duration, tolerance = 1e-12, info = info)
      expect_equal(run$dur_curves$fit[k], dc$f0_predicted, tolerance = 1e-6, info = info)
      gamm_c_expect_diffs(run, pairs, info = info)
      # The same stretches are red
      expect_identical(run$diffs$lower > 0 | run$diffs$upper < 0, pairs$excludes_zero, info = info)
    })
  }
})

test_that("GAMM: Duration x tone on a sequential landmark axis draws both plots, and the R code matches", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("ggplot2")
  # Two syllables in sequence: each token's 11 frames run over 0 to 2
  d <- gamm_c_data3()
  d$syl_tseq <- stats::ave(d$time, d$token, FUN = function(t) 2 * (t - min(t)) / (max(t) - min(t)))
  set.seed(41)
  toks <- unique(d$token)
  d$dur <- unname(stats::setNames(round(stats::runif(length(toks), 0.08, 0.2), 4), toks)[d$token])
  csv <- tempfile("gamm_seq_", fileext = ".csv")
  utils::write.csv(d, csv, row.names = FALSE)
  on.exit(unlink(csv), add = TRUE)
  srv <- gamm_c_server(d, plots = TRUE)
  shiny::testServer(srv$server, {
    do.call(session$setInputs, utils::modifyList(gamm_c_fit_inputs, list(
      gamm_time_var = "syl_tseq", gamm_dur_var = "dur", gamm_dur_by_tone = TRUE,
      gamm_smooth_type = "difference")))
    suppressMessages(suppressWarnings(session$setInputs(gamm_button = 1)))
    fit <- gamm_fit_obj()
    expect_identical(fit$time_axis, "sequential")
    dc <- gamm_dur_effect_data()
    pd <- gamm_pairs_data()
    expect_equal(range(dc$time), c(0, 2))
    expect_equal(range(pd$time), c(0, 2))
    # All three plots keep the axis on 0 to 2 with a dashed line at the boundary
    map <- gamm_dur_map_data()
    expect_match(gsub("[[:space:]]+", " ", gamm_c_html(output$gamm_dur_effect_ui)),
                 "Vertical dashed lines show where one syl ends and the next begins.", fixed = TRUE)
    # No number on the heatmaps sits on that line
    mp  <- gamm_dur_map_plot(map, dc, fit)
    txt <- which(vapply(mp$layers, function(l) inherits(l$geom, "GeomText"), logical(1)))
    expect_true(all(abs(ggplot2::ggplot_build(mp)$data[[txt]]$x - 1) > 2 * 0.07))
    expect_equal(range(map$time), c(0, 2))
    for (p in list(gamm_dur_effect_plot(dc, fit), gamm_dur_map_plot(map, dc, fit),
                   gamm_pairs_plot(pd, fit))) {
      b <- ggplot2::ggplot_build(p)
      expect_equal(b$layout$panel_scales_x[[1]]$limits, c(0, 2))
      vl <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomVline"), logical(1)))
      expect_length(vl, 1)
      expect_equal(b$data[[vl]]$xintercept[1], 1)
      expect_match(p$labels$x, "(syl_tseq)", fixed = TRUE)
    }
    # The R code predicts over the same span and gets the same differences.
    # Its four plots each have the boundary line.
    session$setInputs(dataset_name = sub("[.]csv$", "", csv), gamm_show_code = 1)
    code <- gamm_c_code(output$gamm_r_code)
    expect_length(gregexpr("geom_vline(xintercept = seq_len(ceiling(max(dat$time_norm",
                           code, fixed = TRUE)[[1]], 4)
    run <- suppressMessages(gamm_c_run(code))
    curves <- gamm_plot_data()
    j <- match(paste(curves$tone, round(curves$time, 10)),
               paste(run$newdat$tone.ord, round(run$newdat$time_norm, 10)))
    expect_false(anyNA(j))
    expect_equal(run$newdat$fit[j], curves$f0_predicted, tolerance = 1e-6)
    gamm_c_expect_diffs(run, pd)
  })
})

test_that("GAMM: the repeated-smooths warning is a grey note, other warnings keep the yellow box", {
  skip_if_not_installed("mgcv")
  srv <- gamm_c_server(gamm_c_data())
  note  <- "You can ignore the mgcv warning"
  box   <- "Try reducing basis dimension k"
  shiny::testServer(srv$server, {
    # The tab's default model (difference smooths, Speaker + Speaker by Tone)
    do.call(session$setInputs, utils::modifyList(gamm_c_fit_inputs, list(
      gamm_smooth_type = "difference", gamm_rs_type = "ref_diff", gamm_ri_speaker = FALSE)))
    session$setInputs(gamm_button = 1)
    html <- gsub("[[:space:]]+", " ", gamm_c_html(output$gamm_summary))
    expect_match(html, note, fixed = TRUE)
    expect_match(html, "several smooths in the model are over time, in the fixed effects and the random effects (<a", fixed = TRUE)
    expect_match(html, "www.let.rug.nl/wieling/Statistics/GAM-Intro/lab/", fixed = TRUE)
    expect_match(html, ">Wieling, 2025</a>).", fixed = TRUE)
    expect_no_match(html, box, fixed = TRUE)

    # Another warning: the box, next to the note. Two: a list of both.
    gamm_convergence_warning("step failure")
    session$flushReact()
    html <- gsub("[[:space:]]+", " ", gamm_c_html(output$gamm_summary))
    expect_match(html, note, fixed = TRUE)
    expect_match(html, box, fixed = TRUE)
    expect_match(html, " Warning: ", fixed = TRUE)
    gamm_convergence_warning(c("step failure", "not converged"))
    session$flushReact()
    html <- gsub("[[:space:]]+", " ", gamm_c_html(output$gamm_summary))
    expect_match(html, " Warnings: ", fixed = TRUE)
    expect_match(html, "<li>step failure</li> <li>not converged</li>", fixed = TRUE)

    # A model without the warning has neither
    session$setInputs(gamm_smooth_type = "separate", gamm_rs_type = "speaker", gamm_button = 2)
    html <- gamm_c_html(output$gamm_summary)
    expect_no_match(html, note, fixed = TRUE)
    expect_no_match(html, box, fixed = TRUE)
  })
})

test_that("GAMM: the R code explains the repeated-smooths warning for the models that give it", {
  skip_if_not_installed("mgcv")
  d      <- gamm_c_dur_data()
  d$char <- paste(d$item, d$tone, sep = "_")
  srv <- gamm_c_server(d)
  shiny::testServer(srv$server, {
    do.call(session$setInputs, gamm_c_fit_inputs)
    session$setInputs(gamm_show_code = 1)
    grid <- rbind(
      expand.grid(st = c("separate", "difference"),
                  rs = c("none", "speaker", "speaker_tone", "speaker_by_tone", "ref_diff"),
                  dur = "none", bt = FALSE, item = "none", stringsAsFactors = FALSE),
      data.frame(st = "difference", rs = "ref_diff", dur = "dur", bt = c(FALSE, TRUE), item = "none"),
      # Each kind of by-item smooth
      expand.grid(st = c("separate", "difference"), rs = c("none", "speaker", "speaker_by_tone"),
                  dur = "none", bt = FALSE, item = c("item", "item_tone", "item_by_tone", "ref_diff"),
                  stringsAsFactors = FALSE),
      data.frame(st = "separate", rs = "none", dur = "dur", bt = TRUE, item = "ref_diff"))
    for (i in seq_len(nrow(grid))) {
      g <- grid[i, ]
      session$setInputs(gamm_smooth_type = g$st, gamm_rs_type = g$rs, gamm_dur_var = g$dur,
                        gamm_rs_item = g$item,
                        gamm_dur_by_tone = g$bt, gamm_button = i)
      said <- grepl('# You can ignore the warning "model has repeated 1-d smooths',
                    gamm_c_code(output$gamm_r_code), fixed = TRUE)
      expect_identical(said, gamm_fit_obj()$repeated_smooths,
                       label = paste(unlist(g), collapse = "/"))
    }
    expect_error(parse(text = gamm_c_code(output$gamm_r_code)), NA)
  })
})

test_that("GAMM: the item options fit by-item smooths, and the R code fits the same model", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("ggplot2")
  # Items that occur with both tones, as ipa does in the sample data, and
  # items with one tone each, as char
  d       <- gamm_c_dur_data()
  d$char  <- paste(d$item, d$tone, sep = "_")
  csv <- tempfile("gamm_item_", fileext = ".csv")
  utils::write.csv(d, csv, row.names = FALSE)
  on.exit(unlink(csv), add = TRUE)
  srv <- gamm_c_server(d, plots = TRUE)
  shiny::testServer(srv$server, {
    squash <- function(x) gsub("[[:space:]]+", " ", gamm_c_html(x))
    guide <- squash(output$gamm_guide)
    expect_match(guide, "that several tokens share, not the token itself.", fixed = TRUE)
    expect_match(guide, "(i, u, ti, ma, p\u02b0a)", fixed = TRUE)
    expect_match(guide, "Random effects (item):", fixed = TRUE)
    expect_no_match(guide, "does not fit them", fixed = TRUE)
    ui <- squash(output$ui_gamm)
    expect_match(ui, "Items can differ in overall f0, not in contour shape.", fixed = TRUE)
    # Set out like the choice for speakers, with None as the default
    options <- function(id) {
      part <- regmatches(ui, regexpr(sprintf('<div id="%s".*?</div> </div>', id), ui, perl = TRUE))
      list(values = gsub('value="|"', "", regmatches(part, gregexpr('value="[^"]*"', part))[[1]]),
           labels = gsub("<span>|</span>", "", regmatches(part, gregexpr("<span>[^<]*</span>", part))[[1]]))
    }
    as_item <- function(x) sub("Speaker", "Item", sub("Speaker", "Item", sub("speaker", "item", x)))
    expect_identical(options("gamm_rs_item"), lapply(options("gamm_rs_type"), as_item))
    expect_length(options("gamm_rs_item")$values, 5)
    expect_match(ui, '<input type="radio" name="gamm_rs_item" value="none" checked', fixed = TRUE)

    n <- 0
    cases <- rbind(expand.grid(item = "item", st = c("difference", "separate"),
                               choice = c("item", "item_tone", "item_by_tone", "ref_diff"),
                               stringsAsFactors = FALSE),
                   data.frame(item = "char", st = "difference", choice = c("item", "ref_diff")))
    for (i in seq_len(nrow(cases))) {
      item <- cases$item[i]; st <- cases$st[i]; choice <- cases$choice[i]
      by <- if (st == "difference") "tone.ord" else "tone"
      n  <- n + 1
      do.call(session$setInputs, utils::modifyList(gamm_c_fit_inputs, list(
        gamm_smooth_type = st, gamm_item_var = item, gamm_rs_item = choice, gamm_ri_item = FALSE,
        gamm_rs_type = "speaker", gamm_ri_speaker = FALSE, gamm_ar1 = TRUE,
        dataset_name = sub("[.]csv$", "", csv))))
      suppressWarnings(session$setInputs(gamm_button = n))
      fit <- gamm_fit_obj()
      expect_identical(fit$random_smooth_item, choice)
      if (!isTRUE(gamm_code_visible())) session$setInputs(gamm_show_code = 1)
      code <- gamm_c_code(output$gamm_r_code)
      term <- function(x) paste0(' + s(time_norm, ', x, ', bs = "fs", m = 1, k = 5)')
      tail_terms <- switch(choice, item = term(item), item_tone = term(paste0(item, ".tone")),
        item_by_tone = term(paste0(item, ", by = tone")),
        ref_diff = paste0(term(item), term(paste0(item, ", by = ", by))))
      # In both bam() calls, as the last terms of the formula
      expect_length(gregexpr(paste0(tail_terms, ",\n  data = dat"), code, fixed = TRUE)[[1]], 2)
      expect_no_match(code, 'bs = "re"', fixed = TRUE)
      run <- gamm_c_run(code)
      labels <- vapply(run$model$smooth, function(s) s$label, "")
      random <- vapply(run$model$smooth, function(s) inherits(s, "fs.interaction"), NA)
      expect_setequal(run$re_terms, labels[random])
      curves <- gamm_plot_data()
      j <- match(paste(curves$tone, round(curves$time, 10)),
                 paste(run$newdat[[by]], round(run$newdat$time_norm, 10)))
      expect_equal(run$newdat$fit[j], curves$f0_predicted, tolerance = 1e-5,
                   info = paste(item, st, choice))
    }

    # Without any random effect the curves leave nothing out
    session$setInputs(gamm_rs_item = "none", gamm_ri_item = FALSE)
    code <- gamm_c_code(output$gamm_r_code)
    expect_match(code, 'if (any(s$term %in% c("speaker"))) s$label', fixed = TRUE)
    session$setInputs(gamm_rs_type = "none")
    code <- gamm_c_code(output$gamm_r_code)
    expect_no_match(code, "re_terms", fixed = TRUE)
    expect_match(code, "exclude = NULL", fixed = TRUE)
  })
})

test_that("GAMM: Add this model lists the models by AIC at one AR1 value", {
  skip_if_not_installed("mgcv")
  d  <- gamm_c_dur_data()
  dv <- shiny::reactiveVal(0)
  srv <- gamm_c_server(d, data_version = dv)
  rec <- srv$rec
  last <- function() rec$toasts[[length(rec$toasts)]]
  shiny::testServer(srv$server, {
    squash <- function(x) gsub("[[:space:]]+", " ", gamm_c_html(x))
    expect_match(squash(output$gamm_compare_add_ui), "disabled", fixed = TRUE)
    expect_null(output$gamm_compare_ui)

    base <- utils::modifyList(gamm_c_fit_inputs, list(
      gamm_smooth_type = "difference", gamm_rs_type = "speaker", gamm_ri_speaker = FALSE,
      gamm_rs_item = "none", gamm_ar1 = TRUE))
    do.call(session$setInputs, base)
    suppressWarnings(session$setInputs(gamm_button = 1))
    expect_no_match(squash(output$gamm_compare_add_ui), "disabled", fixed = TRUE)
    one <- gamm_fit_obj()
    # The sidebar says which model the fit is, and its button is then off
    text <- function(x) gsub("[[:space:]]+", " ", gsub("<[^>]*>", "", if (is.character(x)) x else gamm_c_html(x)))
    expect_no_match(squash(output$gamm_compare_add_ui), "gamm-model-card", fixed = TRUE)
    n_toasts <- length(rec$toasts)
    session$setInputs(gamm_compare_add = 1)
    expect_length(rec$toasts, n_toasts)
    expect_match(text(output$gamm_compare_add_ui), "The current model is added as Model 1.", fixed = TRUE)
    expect_match(text(output$gamm_compare_add_ui),
                 "The section Model comparison on the right shows how the models differ.", fixed = TRUE)
    expect_match(squash(output$gamm_compare_ui), ">Model comparison</h4>", fixed = TRUE)
    # Its card has the AIC and each term of the formula
    cards <- function() regmatches(
      squash(output$gamm_compare_add_ui),
      gregexpr("<div class=\"gamm-model-card.*?&times;</button>", squash(output$gamm_compare_add_ui), perl = TRUE))[[1]]
    expect_length(cards(), 1)
    expect_match(text(cards()), sprintf("Model 1 current AIC %s f0_corrected ~ tone.ord + s(time, k = 5",
                                        gamm_aic_text(gamm_comparison()$table$AIC)), fixed = TRUE)
    expect_identical(gsub("&quot;", "\"", sub(".*(f0_corrected ~ .*?) (&times;|\u00d7).*", "\\1", text(cards()))),
                     one$formula_str)
    expect_match(squash(output$gamm_compare_add_ui), "disabled", fixed = TRUE)
    html <- squash(output$gamm_compare_ui)
    expect_match(html, "Change a setting, fit again and add that model to compare the two.", fixed = TRUE)
    expect_match(html, one$formula_str, fixed = TRUE)
    expect_match(html, sprintf("(rho = %s)", format(round(one$rho, 4))), fixed = TRUE)

    # The same model again is not added
    session$setInputs(gamm_compare_add = 2)
    expect_identical(nrow(gamm_comparison()$table), 1L)

    # With item smooths: the terms that differ, and the AIC of compare_gamm()
    session$setInputs(gamm_rs_item = "ref_diff")
    suppressWarnings(session$setInputs(gamm_button = 2))
    two <- gamm_fit_obj()
    expect_match(text(output$gamm_compare_add_ui), "Model 1 AIC", fixed = TRUE)
    expect_no_match(text(output$gamm_compare_add_ui), "current", fixed = TRUE)
    expect_no_match(squash(output$gamm_compare_add_ui), "disabled", fixed = TRUE)
    n_toasts <- length(rec$toasts)
    session$setInputs(gamm_compare_add = 3)
    said <- vapply(rec$toasts[-seq_len(n_toasts)], function(x) x$text, "")
    expect_match(said[1], "Fitting this model again with the AR1 value of Model 1...", fixed = TRUE)
    expect_match(text(output$gamm_compare_add_ui), "The current model is added as Model 2.", fixed = TRUE)
    expect_length(cards(), 2)
    expect_identical(grepl("current", cards(), fixed = TRUE), c(FALSE, TRUE))
    want <- compare_gamm(one, two)
    expect_equal(gamm_comparison()$table$AIC, want$AIC)
    expect_equal(gamm_comparison()$table$df, want$df)
    html <- squash(output$gamm_compare_ui)
    expect_match(html, "Model 1, with these changes:", fixed = TRUE)
    expect_match(html, "\u2212 s(item, bs = &quot;re&quot;)|\u2212 s\\(item, bs = \"re\"\\)")
    expect_match(html, "\\+ s\\(time, item, by = tone.ord, bs = ")
    shown <- function(x) formatC(x, format = "f", digits = 1, big.mark = ",")
    for (x in c(want$AIC, want$df, want$delta_AIC)) expect_match(html, shown(x), fixed = TRUE)
    # One shaded row, the one with the lowest AIC
    rows <- regmatches(html, gregexpr("<tr.*?</tr>", html, perl = TRUE))[[1]][-1]
    expect_identical(grepl("#f0faf6", rows, fixed = TRUE), want$delta_AIC == 0)
    expect_identical(grepl("gamm-model-card lowest", cards(), fixed = TRUE), want$delta_AIC == 0)
    expect_identical(grepl("(lowest)", cards(), fixed = TRUE), want$delta_AIC == 0)
    expect_match(cards()[want$delta_AIC > 0], sprintf("(+%s)", gamm_aic_text(max(want$delta_AIC))), fixed = TRUE)

    # The table as a file
    csv <- utils::read.csv(output$gamm_compare_download)
    expect_identical(names(csv), c("model", "formula", "df", "AIC", "delta_AIC", "rho", "note"))
    expect_identical(csv$model, c("Model 1", "Model 2"))
    expect_identical(csv$formula, want$formula)
    expect_equal(csv[c("df", "AIC", "delta_AIC")], want[c("df", "AIC", "delta_AIC")])
    expect_equal(csv$rho, rep(one$rho, 2))

    # Another k, smooth type or f0 column: the whole formula is shown
    default <- paste0('y ~ tone.ord + s(time, k = 10) + s(time, by = tone.ord, k = 10) + ',
                      's(time, speaker, k = 10) + s(time, speaker, by = tone.ord, k = 10) + s(item)')
    expect_null(gamm_formula_change(gsub("k = 10", "k = 12", default, fixed = TRUE), default))
    expect_null(gamm_formula_change(gsub("tone.ord", "tone", sub(" + s(time, k = 10)", "", default,
                                                                 fixed = TRUE), fixed = TRUE), default))
    expect_null(gamm_formula_change(sub("y ~", "z ~", default), default))
    expect_identical(gamm_formula_change(sub("s(item)", "s(time, item)", default, fixed = TRUE), default),
                     list(added = "s(time, item)", removed = "s(item)"))
    expect_identical(gamm_formula_change(default, default),
                     list(added = character(0), removed = character(0)))
    # Speaker and Item in one column: a term can be there twice
    expect_identical(gamm_formula_change("y ~ a + s(b) + s(b)", "y ~ a + s(b)"),
                     list(added = "s(b)", removed = character(0)))
    expect_match(html, "AIC can favour a larger model when there is no effect.", fixed = TRUE)

    # Another f0 column cannot be compared
    session$setInputs(gamm_f0_var = "f0")
    suppressWarnings(session$setInputs(gamm_button = 3))
    session$setInputs(gamm_compare_add = 4)
    expect_match(last()$text, "other f0 values, rows or tokens than the models in the comparison", fixed = TRUE)
    expect_identical(last()$type, "warning")
    expect_identical(nrow(gamm_comparison()$table), 2L)

    # Clear, and start with a model without AR1
    session$setInputs(gamm_compare_clear = 1)
    expect_null(gamm_comparison())
    expect_null(output$gamm_compare_ui)
    session$setInputs(gamm_ar1 = FALSE)
    suppressWarnings(session$setInputs(gamm_button = 4))
    session$setInputs(gamm_compare_add = 5)
    expect_match(squash(output$gamm_compare_ui), "Model 1, the first one added, has no AR1 correction", fixed = TRUE)

    # New rows from the Start page clear the comparison with the fit
    dv(1)
    session$flushReact()
    expect_null(gamm_comparison())
    expect_null(gamm_fit_obj())
  })
})

test_that("GAMM: the comparison tells models on relabelled tones apart", {
  skip_if_not_installed("mgcv")
  d   <- gamm_c_dur_data()
  # As after Curate: some tokens have another tone label, with the f0 as it was
  rel <- d
  rel$tone[rel$token %in% unique(d$token[d$tone == d$tone[1]])[1:3]] <- setdiff(d$tone, d$tone[1])[1]
  srv <- gamm_c_server(d, normalised = rel)
  rec <- srv$rec
  shiny::testServer(srv$server, {
    do.call(session$setInputs, utils::modifyList(gamm_c_fit_inputs, list(
      gamm_dataset = "uploaded", gamm_smooth_type = "difference", gamm_rs_type = "none")))
    for (i in 1:2) {
      session$setInputs(gamm_dataset = c("uploaded", "normalised")[i])
      suppressWarnings(session$setInputs(gamm_button = i))
      session$setInputs(gamm_compare_add = i)
    }
    cmp <- gamm_comparison()
    expect_identical(nrow(cmp$table), 2L)
    expect_identical(cmp$table$formula[1], cmp$table$formula[2])
    expect_false(isTRUE(all.equal(cmp$table$AIC[1], cmp$table$AIC[2])))
    html <- gamm_c_html(output$gamm_compare_ui)
    expect_length(gregexpr("Other values than in Model", html, fixed = TRUE)[[1]], 1)
    expect_match(html, "Other values than in Model 1: tone<", fixed = TRUE)
    expect_identical(utils::read.csv(output$gamm_compare_download, na.strings = NULL)$note,
                     c("", "Other values than in Model 1: tone"))
    # The relabelled one again is a duplicate of Model 2
    expect_match(gamm_c_html(output$gamm_compare_add_ui), "added as Model 2", fixed = TRUE)
    session$setInputs(gamm_compare_add = 3)
    expect_identical(nrow(gamm_comparison()$table), 2L)

    # A third set of labels is told apart from both, also when Model 1 has
    # another formula
    rel2 <- rel
    rel2$tone[rel2$token == rel2$token[rel2$tone == rel2$tone[1]][1]] <- setdiff(d$tone, rel2$tone[1])[1]
    srv$normalised(rel2)
    suppressWarnings(session$setInputs(gamm_button = 3))
    session$setInputs(gamm_compare_add = 4)
    html <- gamm_c_html(output$gamm_compare_ui)
    expect_match(html, "Other values than in Model 2: tone<", fixed = TRUE)
    expect_identical(nrow(gamm_comparison()$table), 3L)
  })
})

test_that("GAMM: a model removed from the comparison leaves the others with their numbers", {
  skip_if_not_installed("mgcv")
  shiny::testServer(gamm_c_server(gamm_c_dur_data())$server, {
    squash <- function(x) gsub("[[:space:]]+", " ", gamm_c_html(x))
    do.call(session$setInputs, utils::modifyList(gamm_c_fit_inputs, list(
      gamm_ri_speaker = FALSE, gamm_ar1 = TRUE)))
    fits <- list()
    for (i in 1:3) {
      session$setInputs(gamm_rs_type = c("speaker", "none", "ref_diff")[i])
      suppressWarnings(session$setInputs(gamm_button = i))
      fits[[i]] <- gamm_fit_obj()
      session$setInputs(gamm_compare_add = i)
    }
    full <- gamm_comparison()
    expect_identical(full$table$id, 1:3)

    # The one in the middle
    session$setInputs(gamm_compare_remove = 2)
    cmp <- gamm_comparison()
    expect_identical(cmp$table$id, c(1L, 3L))
    expect_equal(cmp$table$AIC, full$table$AIC[c(1, 3)])
    expect_length(cmp$predictors, 2)
    expect_match(squash(output$gamm_compare_add_ui), "Remove Model 3", fixed = TRUE)
    expect_no_match(squash(output$gamm_compare_add_ui), "Remove Model 2", fixed = TRUE)
    expect_identical(utils::read.csv(output$gamm_compare_download)$model, c("Model 1", "Model 3"))

    # A new one gets a new number, and the AR1 value stays that of Model 1
    # when Model 1 is gone
    session$setInputs(gamm_compare_remove = 1)
    session$setInputs(gamm_rs_type = "none")
    suppressWarnings(session$setInputs(gamm_button = 4))
    session$setInputs(gamm_compare_add = 4)
    cmp <- gamm_comparison()
    expect_identical(cmp$table$id, 3:4)
    expect_equal(cmp$rho, fits[[1]]$rho)
    expect_equal(cmp$table$AIC, full$table$AIC[c(3, 2)])
    html <- squash(output$gamm_compare_ui)
    expect_match(html, "Model 3, with these changes:", fixed = TRUE)
    expect_match(html, sprintf("the first one added (rho = %s)", format(round(fits[[1]]$rho, 4))), fixed = TRUE)
    # The model on the page can be removed and added again
    session$setInputs(gamm_compare_remove = 4)
    expect_no_match(squash(output$gamm_compare_add_ui), "disabled", fixed = TRUE)
    # Without models, no comparison; the next one starts at Model 1
    session$setInputs(gamm_compare_remove = 3)
    expect_null(gamm_comparison())
    expect_null(output$gamm_compare_ui)
    # and is closed, also when the last Model 1 was open
    session$setInputs(gamm_compare_open_1_1 = TRUE)
    session$setInputs(gamm_compare_add = 5)
    expect_identical(gamm_comparison()$table$id, 1L)
    expect_no_match(squash(output$gamm_compare_add_ui), "<details open", fixed = TRUE)
    session$setInputs(gamm_compare_open_2_1 = TRUE, gamm_rs_type = "speaker")
    suppressWarnings(session$setInputs(gamm_button = 5))
    expect_match(squash(output$gamm_compare_add_ui), "<details open", fixed = TRUE)

    # The same terms without AR1 are Model 1 there, and not the current fit
    session$setInputs(gamm_rs_type = "none", gamm_ar1 = FALSE)
    suppressWarnings(session$setInputs(gamm_button = 6))
    html <- squash(output$gamm_compare_add_ui)
    expect_match(html, "Model 1 has the same terms. The comparison uses one AR1 value", fixed = TRUE)
    expect_no_match(html, "class=\"now\"", fixed = TRUE)
    expect_match(html, "disabled", fixed = TRUE)

    # One model in two ways: both have the lowest AIC, to the digit shown
    expect_identical(gamm_lowest_aic(c(1352.5, 1352.5 + 8e-11, 1352.7)), c(TRUE, TRUE, FALSE))
  })
})

test_that("GAMM: a note says when the item option does not suit the items", {
  d <- gamm_c_dur_data()
  d$char <- paste(d$item, d$tone, sep = "_")
  d$half <- ifelse(d$item == "w1", "x", d$char)   # x has both tones, two others one each
  # One item in five has both tones
  d$fifth <- ifelse(d$char == d$char[1] & d$token != d$token[1], "y",
                    ifelse(d$token == rev(d$token)[1], "y", paste(d$char, d$token)))
  d$one   <- "ma"
  srv <- gamm_c_server(d)
  shiny::testServer(srv$server, {
    note <- function(...) {
      session$setInputs(...)
      x <- output$gamm_item_note
      if (is.null(x)) "" else gsub("[[:space:]]+", " ", gsub("<[^>]*>", "", gamm_c_html(x)))
    }
    do.call(session$setInputs, gamm_c_fit_inputs)
    # Without item smooths, no note
    expect_identical(note(gamm_rs_item = "none", gamm_item_var = "char"), "")
    # Items with one tone each
    expect_identical(note(gamm_rs_item = "item"), "")
    for (choice in c("item_tone", "item_by_tone", "ref_diff")) {
      txt <- note(gamm_rs_item = choice)
      expect_match(txt, "These items do not need a smooth by tone.", fixed = TRUE)
      expect_match(txt, "In char, all 4 items occur with only one tone. Item is enough", fixed = TRUE)
      expect_identical(grepl("gives the same model", txt), choice == "item_tone")
      expect_identical(grepl("vary more in one tone", txt), choice != "item_tone")
      # Not when an item has both tones
      expect_identical(note(gamm_item_var = "half"), "")
      expect_identical(note(gamm_item_var = "item"), "")
      note(gamm_item_var = "char")
    }
    expect_match(note(gamm_item_var = "half", gamm_rs_item = "item"),
                 "Consider Item + Item by Tone. In half, 1 of 3 items occurs with two or more tones", fixed = TRUE)
    share <- tapply(d$tone, d$fifth, function(x) length(unique(x)) > 1)
    expect_identical(sum(share), 1L)
    expect_lt(mean(share), 0.25)
    for (choice in c("item", "ref_diff"))
      expect_identical(note(gamm_item_var = "fifth", gamm_rs_item = choice), "")
    # A single item cannot have a random effect, the intercept included: the
    # note under this one says that the fit leaves it out
    groups <- function() {
      x <- output$gamm_groups_note
      if (is.null(x)) "" else gsub("[[:space:]]+", " ", gsub("<[^>]*>", "", gamm_c_html(x)))
    }
    out <- c(none = "Item under Random intercepts", item = "Item under Random smooths (item)",
             item_tone = "Item \u00d7 Tone under Random smooths (item)",
             item_by_tone = "Item by Tone under Random smooths (item)",
             ref_diff = "Item + Item by Tone under Random smooths (item)")
    for (choice in names(out)) {
      expect_identical(note(gamm_item_var = "one", gamm_rs_item = choice,
                            gamm_ri_item = choice == "none"), "")
      expect_match(groups(), paste0("One item, so no item random effects. The rows with f0 have ",
                                    "one value in one, and a random effect needs two or more. ",
                                    "The fit leaves out ", out[[choice]], "."), fixed = TRUE)
    }
    expect_identical(note(gamm_rs_item = "none", gamm_ri_item = FALSE), "")
    expect_identical(groups(), "")
    note(gamm_item_var = "item")
    txt <- note(gamm_rs_item = "item")
    expect_match(txt, "Consider Item + Item by Tone. In item, all 2 items occur with two or more tones", fixed = TRUE)
  })

  # The rows the model fits count: without a speaker term, those that lack a
  # speaker too
  d <- gamm_c_dur_data()
  items <- unique(as.character(d$item))
  one   <- stats::setNames(rep(unique(as.character(d$tone)), length.out = length(items)), items)
  d$speaker[as.character(d$tone) != one[as.character(d$item)]] <- NA
  shiny::testServer(gamm_c_server(d)$server, {
    do.call(session$setInputs, utils::modifyList(gamm_c_fit_inputs, list(
      gamm_ri_speaker = FALSE, gamm_rs_item = "ref_diff")))
    expect_null(output$gamm_item_note)
    session$setInputs(gamm_rs_type = "speaker")
    expect_match(gamm_c_html(output$gamm_item_note), "only one tone", fixed = TRUE)
  })
})

test_that("GAMM with one speaker leaves out every speaker term, says so, and the R code matches", {
  skip_if_not_installed("mgcv")
  d <- gamm_c_data()
  d <- d[d$speaker == "S1", ]
  csv <- tempfile("gamm_one_", fileext = ".csv")
  utils::write.csv(d, csv, row.names = FALSE)
  on.exit(unlink(csv), add = TRUE)
  shiny::testServer(gamm_c_server(d)$server, {
    squash <- function(x) gsub("[[:space:]]+", " ", gamm_c_html(x))
    # The tab's default random smooths (Speaker + Speaker by Tone), with a
    # speaker intercept too
    do.call(session$setInputs, utils::modifyList(gamm_c_fit_inputs, list(
      gamm_smooth_type = "difference", gamm_rs_type = "ref_diff", gamm_ri_speaker = TRUE,
      gamm_ar1 = TRUE, dataset_name = sub("[.]csv$", "", csv), gamm_show_code = 1)))
    note <- squash(output$gamm_groups_note)
    expect_match(note, paste("One speaker, so no speaker random effects.</strong> The rows with",
                             "f0 have one value in <code>speaker</code>, and a random effect needs",
                             "two or more. The fit leaves out Speaker under Random",
                             "intercepts and Speaker + Speaker by Tone under Random smooths",
                             "(speaker). The results are for this speaker only."), fixed = TRUE)
    expect_no_match(note, "One item", fixed = TRUE)
    # Under the random effects, after the note on the item options
    ui <- gamm_c_html(output$ui_gamm)
    expect_true(regexpr('id="gamm_item_note"', ui, fixed = TRUE) <
                  regexpr('id="gamm_groups_note"', ui, fixed = TRUE))
    # Before a fit, the R code leaves them out too
    left_out <- paste0("# The rows with f0 have one value in speaker, so the model has no ",
                       "speaker\n# random effects, as in the app.\n# Fit initial model")
    code <- gamm_c_code(output$gamm_r_code)
    expect_match(code, left_out, fixed = TRUE)
    expect_no_match(code, "s(time_norm, speaker", fixed = TRUE)
    expect_no_match(code, 's(speaker, bs = "re")', fixed = TRUE)

    # The fit: no mgcv error, and only the item term
    suppressWarnings(session$setInputs(gamm_button = 1))
    fit <- gamm_fit_obj()
    expect_false(is.null(fit))
    expect_identical(fit$random_smooth, "none")
    expect_no_match(fit$formula_str, "speaker", fixed = TRUE)
    expect_match(fit$formula_str, 's(item, bs = "re")', fixed = TRUE)
    # Above the results, an amber note
    html <- squash(output$gamm_summary)
    at <- regexpr(paste("There is one speaker, so the model has no speaker random effects.",
                        "The results are for this speaker only."), html, fixed = TRUE)
    expect_true(at > 0)
    expect_true(at < regexpr("Model formula:", html, fixed = TRUE))
    expect_match(html, "background-color:#fff8e1; border-left:4px solid #e0a800;", fixed = TRUE)
    # The R code fits the same model: the same curves
    code <- gamm_c_code(output$gamm_r_code)
    expect_match(code, left_out, fixed = TRUE)
    run <- gamm_c_run(code)
    curves <- gamm_plot_data()
    j <- match(paste(curves$tone, round(curves$time, 10)),
               paste(run$newdat$tone.ord, round(run$newdat$time_norm, 10)))
    expect_equal(run$newdat$fit[j], curves$f0_predicted, tolerance = 1e-5)

    # Without AR1 the comment is above the one bam() call
    session$setInputs(gamm_ar1 = FALSE)
    expect_match(gamm_c_code(output$gamm_r_code),
                 sub("Fit initial model$", "Fit GAMM", left_out), fixed = TRUE)
    # No speaker option set: no note, and no line above the results
    session$setInputs(gamm_rs_type = "none", gamm_ri_speaker = FALSE)
    expect_null(output$gamm_groups_note)
    expect_no_match(gamm_c_code(output$gamm_r_code), "no speaker random effects", fixed = TRUE)
    suppressWarnings(session$setInputs(gamm_button = 2))
    expect_null(gamm_summary_data()$groups_note)
    expect_no_match(squash(output$gamm_summary), "no speaker random effects", fixed = TRUE)
  })

  # One item: the fit leaves out the item intercept, and fits
  d1 <- gamm_c_data()
  d1$item <- "w1"
  shiny::testServer(gamm_c_server(d1)$server, {
    do.call(session$setInputs, utils::modifyList(gamm_c_fit_inputs, list(gamm_rs_type = "speaker",
                                                                         gamm_ri_speaker = FALSE)))
    expect_match(gamm_c_html(output$gamm_groups_note),
                 "The fit leaves out Item under Random intercepts.", fixed = TRUE)
    suppressWarnings(session$setInputs(gamm_button = 1))
    fit <- gamm_fit_obj()
    expect_false(is.null(fit))
    expect_no_match(fit$formula_str, "item", fixed = TRUE)
    expect_match(gamm_c_html(output$gamm_summary),
                 "There is one item, so the model has no item random effects.", fixed = TRUE)
  })
})

test_that("GAMM: the tone contour plot has a title and, when ticked, a line type for each tone", {
  d <- gamm_c_dur_data()
  csv <- tempfile("gamm_lines_", fileext = ".csv")
  utils::write.csv(d, csv, row.names = FALSE)
  on.exit(unlink(csv), add = TRUE)
  shiny::testServer(gamm_c_server(d, plots = TRUE)$server, {
    expect_error(output$gamm_plot_title, class = "shiny.silent.error")
    expect_error(output$gamm_plot_options, class = "shiny.silent.error")
    expect_error(output$gamm_plot_download, class = "shiny.silent.error")
    do.call(session$setInputs, gamm_c_fit_inputs)
    session$setInputs(gamm_button = 1, gamm_filename = "x", dataset_name = sub("[.]csv$", "", csv))
    expect_match(gamm_c_html(output$gamm_plot_title), "Predicted tone contours", fixed = TRUE)
    expect_match(gamm_c_html(output$gamm_plot_options), "Different line type for each tone (for print)", fixed = TRUE)
    expect_no_match(gamm_c_html(output$gamm_plot_options), "checked", fixed = TRUE)
    # The plot's download is under it, named for the plot, not in the sidebar
    expect_match(gamm_c_html(output$gamm_plot_download), 'id="gamm_download"', fixed = TRUE)
    expect_match(gamm_c_html(output$gamm_plot_download), "Download contour plot", fixed = TRUE)
    expect_no_match(gamm_c_html(output$gamm_plot_options), "gamm_download", fixed = TRUE)

    expect_no_match(gamm_c_html(output$gamm_plot_options), "repeat after", fixed = TRUE)
    lines <- function(...) {
      p   <- gamm_prediction_plot(gamm_plot_data(), gamm_fit_obj(), ...)
      b   <- ggplot2::ggplot_build(p)
      geo <- vapply(p$layers, function(l) class(l$geom)[1], "")
      unique(b$data[[which(geo == "GeomLine")]][c("group", "linetype", "colour")])
    }
    tones <- unique(as.character(gamm_plot_data()$tone))
    expect_gt(length(tones), 1)
    expect_length(unique(lines()$linetype), 1)
    typed <- lines(types = TRUE)
    expect_identical(as.character(typed$linetype), gamm_line_types[seq_along(tones)])
    # The colours are the same with and without
    expect_identical(typed$colour, lines()$colour)
    expect_identical(anyDuplicated(gamm_line_types), 0L)
    # With more than eight tones they start again, and the page says so
    many <- do.call(rbind, lapply(1:9, function(i) transform(gamm_plot_data(), tone = paste0("T", i))))
    old <- gamm_plot_data()
    gamm_plot_data(many)
    session$flushReact()
    expect_identical(as.character(lines(types = TRUE)$linetype), gamm_line_types[c(1:8, 1)])
    expect_match(gamm_c_html(output$gamm_plot_options), "The line types repeat after the eighth tone, while all the tones are shown.", fixed = TRUE)

    # The key takes more rows only when ggplot2's own (at most five tones in
    # a row) would be wider than the saved plot. Nine tones with durations
    # in brackets and line types take three rows, in one key; six numbered
    # tones keep ggplot2's two
    dur <- function(x) paste0(x, " (0.280)")
    yue <- c("\u9634\u5e73", "\u9634\u4e0a", "\u9634\u53bb", "\u9633\u5e73", "\u9633\u4e0a",
             "\u9633\u53bb", "\u4e0a\u9634\u5165", "\u4e0b\u9634\u5165", "\u9633\u5165")
    expect_null(gamm_key_rows(dur(1:6), "tone", TRUE))
    expect_null(gamm_key_rows(as.character(1:9), "tone", TRUE))
    expect_identical(gamm_key_rows(dur(yue), "tone", FALSE), 3)
    expect_null(gamm_key_rows(yue, "tone", TRUE))
    expect_identical(gamm_key_rows(dur(yue), "tone", TRUE), 3)
    expect_identical(gamm_key_rows(dur(yue[1:4]), "tone", TRUE), 2)
    expect_identical(gamm_key_rows(dur(paste0("T", 1:5)), "tone", FALSE), 2)
    expect_null(gamm_key_rows(dur(1), "tone", TRUE))
    key_rows <- function(p) {
      grDevices::pdf(NULL); on.exit(grDevices::dev.off())
      g    <- ggplot2::ggplotGrob(p)
      box  <- g$grobs[[which(grepl("^guide-box", g$layout$name) &
                             !vapply(g$grobs, inherits, TRUE, "zeroGrob"))]]
      legs <- box$grobs[box$layout$name == "guides"]
      nm   <- legs[[1]]$layout$name
      c(keys = length(legs), rows = length(unique(sub("^key-(\\d+)-.*", "\\1", nm[grepl("^key-.*-bg$", nm)]))))
    }
    attr(many, "duration_at") <- stats::setNames(rep(0.28, 9), paste0("T", 1:9))
    expect_identical(key_rows(gamm_prediction_plot(many, gamm_fit_obj(), types = TRUE)), c(keys = 1L, rows = 3L))
    expect_identical(key_rows(gamm_prediction_plot(old, gamm_fit_obj(), types = TRUE)),
                     c(keys = 1L, rows = as.integer(ceiling(length(tones) / 5))))
    gamm_plot_data(old)
    session$flushReact()

    # The download and the R code follow the box, which stays ticked with a
    # new fit
    plain <- readBin(output$gamm_download, "raw", 1e7)
    session$setInputs(gamm_show_code = 1)
    expect_no_match(gamm_c_code(output$gamm_r_code), "linetype_manual", fixed = TRUE)
    session$setInputs(gamm_line_by_tone = TRUE)
    expect_false(identical(plain, readBin(output$gamm_download, "raw", 1e7)))
    session$setInputs(gamm_k = 4)
    session$setInputs(gamm_button = 2)
    expect_match(gamm_c_html(output$gamm_plot_options), "checked", fixed = TRUE)
    code <- gamm_c_code(output$gamm_r_code)
    expect_match(code, "geom_line(aes(linetype = tone), linewidth = 1.2)", fixed = TRUE)
    # The plot of the R code has the app's line types
    plot_code <- regmatches(code, regexpr("(?s)ggplot\\(newdat.*?\n\n", code, perl = TRUE))
    b <- ggplot2::ggplot_build(eval(parse(text = plot_code), gamm_c_run(code)))
    used <- unlist(lapply(b$data, function(x) if (!is.null(x$linetype)) unique(as.character(x$linetype))))
    expect_true(all(gamm_line_types[seq_along(tones)] %in% used))
  })
})

test_that("GAMM: the message under the k check names the flagged smooths and says how to test k", {
  shiny::testServer(gamm_c_server(gamm_c_dur_data())$server, {
    msg <- function(low, ...) {
      all <- c("s(time)", "s(time):tone.ordT2", "s(dur)", "s(dur):tone.ordT2", "ti(dur,time)",
               "ti(dur,time):tone.ordT2", "s(time,speaker)")
      kc  <- data.frame(Smooth = all, k_flag = ifelse(all %in% low, "low", "ok"))
      kc$k_flag[7] <- "na"
      gsub("[[:space:]]+", " ", gsub("<[^>]*>", "", as.character(gamm_k_message(kc, ...))))
    }
    time_advice <- "To test k for time, raise it in the sidebar, refit and compare the contours."
    dur_advice  <- "the app has no setting for the k of duration."
    x <- msg(character(0), "dur")
    expect_match(x, "No smooth is flagged", fixed = TRUE)
    expect_match(x, "The check can miss a k that is too low.", fixed = TRUE)
    x <- msg("s(time)", "dur")
    expect_match(x, "The check flags k for s(time).", fixed = TRUE)
    expect_match(x, "This can happen by chance.", fixed = TRUE)
    expect_match(x, time_advice, fixed = TRUE)
    expect_no_match(x, dur_advice, fixed = TRUE)
    # k in the sidebar is not that of duration
    x <- msg(c("s(dur)", "ti(dur,time)"), "dur")
    expect_match(x, "The check flags k for s(dur) and ti(dur,time).", fixed = TRUE)
    expect_match(x, dur_advice, fixed = TRUE)
    expect_no_match(x, time_advice, fixed = TRUE)
    x <- msg(c("s(time)", "s(dur)", "s(dur):tone.ordT2"), "dur")
    expect_match(x, "for s(time), s(dur) and s(dur):tone.ordT2.", fixed = TRUE)
    expect_match(x, time_advice, fixed = TRUE)
    expect_match(x, dur_advice, fixed = TRUE)
    x <- msg(c("s(time)", "s(dur)", "s(dur):tone.ordT2", "ti(dur,time)", "ti(dur,time):tone.ordT2"), "dur")
    expect_match(x, "for s(time), s(dur), s(dur):tone.ordT2 and 2 more.", fixed = TRUE)
    # Without a duration column
    expect_no_match(msg("s(time)"), dur_advice, fixed = TRUE)

    # In the diagnostics of a fit
    do.call(session$setInputs, gamm_c_fit_inputs)
    session$setInputs(gamm_button = 1, gamm_diagnose = 1)
    html <- gamm_c_html(output$gamm_diagnostics)
    low  <- any(gamm_diag_data()$k_check$k_flag == "low")
    expect_match(html, if (low) "The check flags k for" else "No smooth is flagged", fixed = TRUE)
    expect_no_match(html, "under-resourced", fixed = TRUE)
  })
})

test_that("GAMM: the download of the diagnostic plots is under the plots", {
  shiny::testServer(gamm_c_server(gamm_c_dur_data(), plots = TRUE)$server, {
    do.call(session$setInputs, gamm_c_fit_inputs)
    session$setInputs(gamm_button = 1, gamm_filename = "x")
    expect_no_match(gamm_c_html(output$gamm_diagnostics), "gamm_diag_download", fixed = TRUE)
    session$setInputs(gamm_diagnose = 1)
    html <- gamm_c_html(output$gamm_diagnostics)
    at   <- function(x) regexpr(x, html, fixed = TRUE)
    expect_gt(at("gamm_diag_download"), at("gamm_diag_acf_plot"))
    expect_match(html, "Download diagnostic plots", fixed = TRUE)
    # One button only: an id must not be on the page twice
    expect_no_match(gamm_c_html(output$gamm_diagnose_ui), "gamm_diag_download", fixed = TRUE)
    f <- output$gamm_diag_download
    expect_identical(basename(f), "x_diagnostics.png")
    size <- readBin(f, "raw", 24)[17:24]
    expect_identical(c(sum(as.integer(size[1:4]) * 256^(3:0)), sum(as.integer(size[5:8]) * 256^(3:0))),
                     c(800, 820) %/% 0.24)   # its size on the page, at 300 dpi
  })
})

test_that("GAMM: only the online app advises the local version, for a large model", {
  skip_if_not_installed("mgcv")
  srv <- gamm_c_server(gamm_c_dur_data())
  h   <- srv$helpers
  expect_true(h$app_is_online("chenzixu.shinyapps.io"))
  for (host in list("127.0.0.1", "localhost", "", NULL, "shinyapps.io.example.org", "myshinyapps.io"))
    expect_false(h$app_is_online(host))
  # The ten measured models: TRUE for those with which the app went over 1 GB
  sizes <- data.frame(
    rows  = c(36477, 36477, 36477, 36477, 36477, 36477, 19110, 19110, 8253, 8253),
    coefs = c(214, 864, 1140, 1080, 1115, 1410, 504, 1050, 264, 810),
    dur   = c(FALSE, FALSE, FALSE, FALSE, TRUE, TRUE, FALSE, TRUE, FALSE, TRUE),
    peak  = c(945, 1537, 1692, 1898, 1847, 2171, 1129, 1735, 818, 1330))   # MB
  expect_identical(unname(mapply(h$gamm_needs_local, sizes$rows, sizes$coefs, sizes$dur)),
                   sizes$peak > 1024)
  expect_false(h$gamm_needs_local(1000, NA))

  shiny::testServer(srv$server, {
    squash <- function(x) gsub("[[:space:]]+", " ", gamm_c_html(x))
    # The count of coefficients is that of the fit
    grid <- rbind(
      expand.grid(st = c("separate", "difference"),
                  rs = c("none", "speaker", "speaker_tone", "speaker_by_tone", "ref_diff"),
                  dur = "none", bt = FALSE, item = "none", stringsAsFactors = FALSE),
      expand.grid(st = c("separate", "difference"), rs = "none", dur = "none", bt = FALSE,
                  item = c("item", "item_tone", "item_by_tone", "ref_diff"), stringsAsFactors = FALSE),
      expand.grid(st = c("separate", "difference"), rs = "none", dur = "dur", bt = c(FALSE, TRUE),
                  item = c("none", "ref_diff"), stringsAsFactors = FALSE))
    for (i in seq_len(nrow(grid))) {
      g <- grid[i, ]
      do.call(session$setInputs, utils::modifyList(gamm_c_fit_inputs, list(
        gamm_smooth_type = g$st, gamm_rs_type = g$rs, gamm_ri_speaker = g$rs == "none",
        gamm_dur_var = g$dur, gamm_dur_by_tone = g$bt, gamm_rs_item = g$item,
        gamm_ri_item = g$item == "none", gamm_ar1 = FALSE)))
      suppressWarnings(session$setInputs(gamm_button = i))
      expect_equal(gamm_model_size(), list(rows = nrow(gamm_model()$model),
                                           coefs = length(stats::coef(gamm_model()))),
                   info = paste(unlist(g), collapse = "/"))
    }

    # A local app never shows the advice, and an online one only for a large
    # model
    assign("gamm_needs_local", function(rows, coefs, dur_by_tone) { force(dur_by_tone); TRUE }, envir = h)
    session$setInputs(gamm_k = 6)
    expect_null(output$gamm_warning)
    expect_no_match(squash(output$gamm_diagnose_ui), "local-note", fixed = TRUE)
    assign("app_is_online", function(host) TRUE, envir = h)
    # (AR1 is ticked so that the note is drawn again: the host of a real
    # session does not change)
    session$setInputs(gamm_k = 5, gamm_ar1 = TRUE, gamm_button = nrow(grid) + 1)
    html <- squash(output$gamm_warning)
    expect_match(html, "Large model: we recommend the local version", fixed = TRUE)
    expect_match(html, sprintf("This model (%s rows, about %d coefficients)",
                               format(nrow(gamm_model()$model), big.mark = ","),
                               length(stats::coef(gamm_model()))), fixed = TRUE)
    expect_match(html, h$local_install_url, fixed = TRUE)
    expect_match(squash(output$gamm_diagnose_ui), "Download your plots and model first.", fixed = TRUE)
    assign("gamm_needs_local", function(rows, coefs, dur_by_tone) { force(dur_by_tone); FALSE }, envir = h)
    session$setInputs(gamm_k = 6, gamm_button = nrow(grid) + 2)
    expect_null(output$gamm_warning)
    expect_no_match(squash(output$gamm_diagnose_ui), "local-note", fixed = TRUE)
  })
})

test_that("GAMM: the size in the note counts the rows and levels that the fit uses", {
  skip_if_not_installed("mgcv")
  d <- gamm_c_dur_data()
  d <- d[!(d$speaker == "S1" & d$tone == "T2"), ]   # a speaker without one tone
  d$f0_corrected[seq(4, nrow(d), 7)] <- 0           # 0 Hz is no f0
  # w2 has its second tone only in rows without a speaker, which are fitted
  # when no term needs the speaker
  d$speaker[d$item == "w2" & d$tone == "T2"] <- NA
  shiny::testServer(gamm_c_server(d)$server, {
    i <- 0
    for (rs in c("none", "speaker_tone", "speaker_by_tone")) for (ri in c(FALSE, TRUE))
    for (item in c("item_tone", "ref_diff")) {
      if (rs != "none" && ri) next
      do.call(session$setInputs, utils::modifyList(gamm_c_fit_inputs, list(
        gamm_rs_type = rs, gamm_ri_speaker = ri, gamm_rs_item = item, gamm_ri_item = FALSE)))
      suppressWarnings(session$setInputs(gamm_button = i <- i + 1))
      expect_equal(gamm_model_size(), list(rows = nrow(gamm_model()$model),
                                           coefs = length(stats::coef(gamm_model()))),
                   info = paste(rs, ri, item))
      expect_identical(gamm_fit_obj()$random_smooth, rs)
      expect_identical(gamm_fit_obj()$random_smooth_item, item)
    }
  })
})
