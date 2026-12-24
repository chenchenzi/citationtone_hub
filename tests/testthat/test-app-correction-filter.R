# F0 Correction's speaker and tone filter (inst/app/ui/fp_correction_ui.R)
# reads the metadata added in F0 Extraction and the per-token columns of an
# f0 CSV loaded there, so it needs no upload. The Inspect-tab CSV still
# drives the artefact filter, and gives the speaker and tone variables F0
# Extraction lacks.

# global.R's definitions and a module file, with shiny's exports in reach.
corr_app_env <- function(module) {
  app <- system.file("app", package = "shinytone")
  skip_if(!nzchar(app), "app not found")
  pkgs <- new.env(parent = globalenv())
  for (nm in getNamespaceExports("shiny")) assign(nm, getExportedValue("shiny", nm), envir = pkgs)
  env <- new.env(parent = pkgs)
  defs <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("<-")),
                 as.list(parse(file.path(app, "global.R"), keep.source = FALSE, encoding = "UTF-8")))
  for (e in defs) eval(e, env)
  assign("cache", "", environment(env$cjk_family))   # no CJK font lookup
  sys.source(file.path(app, "ui", module), env, keep.source = FALSE)
  env
}

# F0 Correction bound to its reactives; toasts are recorded in `log$toasts`.
corr_server <- function(f0, meta = NULL, log = new.env(), file_cols = NULL) {
  env <- corr_app_env("fp_correction_ui.R")
  log$toasts <- character(0)
  bound <- function(input, output, session) NULL
  body(bound) <- body(env$fp_correction_ui)
  environment(bound) <- list2env(list(
    fp_audio_data = shiny::reactiveVal(NULL), fp_f0_data = shiny::reactiveVal(f0),
    fp_pitch_candidates = NULL, fp_corrected_data = NULL, fp_decorate_download = NULL,
    fp_token_metadata = meta, fp_file_columns = file_cols,
    showNotification = function(ui, ...) {
      log$toasts <- c(log$toasts, paste(as.character(ui), collapse = " "))
      invisible(NULL)
    }), parent = env)
  bound
}

# The plotly events the module listens to warn while no plot is drawn
quiet_corr <- function(expr) withCallingHandlers(expr, warning = function(w) {
  if (grepl("is not registered", conditionMessage(w), fixed = TRUE)) invokeRestart("muffleWarning")
})

out_html <- function(x) if (is.null(x)) "" else paste(as.character(x$html), collapse = " ")
box_values <- function(x, ticked = FALSE) {
  html  <- out_html(x)
  boxes <- regmatches(html, gregexpr('<input[^>]*type="checkbox"[^>]*>', html))[[1]]
  if (ticked) boxes <- grep('checked="checked"', boxes, value = TRUE)
  sub('.*value="([^"]*)".*', "\\1", boxes)
}
options_of <- function(x) {
  html <- out_html(x)
  opts <- regmatches(html, gregexpr("<option[^>]*>", html))[[1]]
  list(values = sub('.*value="([^"]*)".*', "\\1", opts),
       selected = sub('.*value="([^"]*)".*', "\\1", grep("selected", opts, value = TRUE)))
}
th_of <- function(ui) {
  html <- paste(as.character(ui), collapse = " ")
  sub("<th[^>]*>([^<]*)</th>", "\\1", regmatches(html, gregexpr("<th[^>]*>[^<]*</th>", html))[[1]])
}

toks6 <- paste0("t", 1:6)
f0_6  <- data.frame(token = rep(toks6, each = 3), time = rep(1:3 / 100, 6), f0 = 200,
                    stringsAsFactors = FALSE)
# As fp_token_metadata() gives it: one row per extracted token. t5 has no
# speaker (a filename with fewer parts).
meta_6 <- function(cols = c("speaker", "tone"), matched = 6L) {
  md <- data.frame(token = toks6, speaker = c("S1", "S1", "S2", "S2", NA, "S1"),
                   tone = c("T1", "T2", "T1", "T2", "T1", "T10"), word = "ma",
                   stringsAsFactors = FALSE)[, c("token", cols)]
  attr(md, "matched") <- matched
  md
}

test_that("the speaker and tone filter reads the metadata from F0 Extraction, with no upload", {
  log <- new.env()
  srv <- corr_server(f0_6, shiny::reactiveVal(meta_6(c("speaker", "tone", "word"))), log)
  quiet_corr(shiny::testServer(srv, {
    expect_match(out_html(output$fp_corr_group_source_note),
                 "From the metadata added in F0 Extraction.", fixed = TRUE)
    # The variables, not the token key; speaker and tone are guessed
    sp <- options_of(output$fp_corr_speaker_col_picker)
    expect_identical(sp$values, c("", "speaker", "tone", "word"))
    expect_identical(sp$selected, "speaker")
    expect_identical(options_of(output$fp_corr_tone_col_picker)$selected, "tone")

    session$setInputs(fp_corr_speaker_col = "speaker", fp_corr_tone_col = "tone")
    # Picked, but the keep-lists are not back yet: nothing is hidden
    expect_identical(filtered_tokens(), toks6)
    # Values over the extracted tokens; t5 has none, so "(no metadata)",
    # last. All ticked, so the pick hides no token.
    expect_identical(box_values(output$fp_corr_speaker_keep_picker), c("S1", "S2", "(no metadata)"))
    expect_identical(box_values(output$fp_corr_speaker_keep_picker, ticked = TRUE),
                     c("S1", "S2", "(no metadata)"))
    expect_identical(box_values(output$fp_corr_tone_keep_picker), c("T1", "T2", "T10"))
    expect_identical(box_values(output$fp_corr_tone_keep_picker, ticked = TRUE), c("T1", "T2", "T10"))

    session$setInputs(fp_corr_speaker_keep = c("S1", "S2", "(no metadata)"),
                      fp_corr_tone_keep = c("T1", "T2", "T10"))
    expect_identical(filtered_tokens(), toks6)
    session$setInputs(fp_corr_speaker_keep = "S2")
    expect_identical(filtered_tokens(), c("t3", "t4"))
    session$setInputs(fp_corr_speaker_keep = "(no metadata)")
    expect_identical(filtered_tokens(), "t5")
    session$setInputs(fp_corr_speaker_keep = c("S1", "S2", "(no metadata)"), fp_corr_tone_keep = "T1")
    expect_identical(filtered_tokens(), c("t1", "t3", "t5"))
    # Every box unticked: Shiny sends NULL, read as no filter
    session$setInputs(fp_corr_speaker_keep = NULL)
    expect_identical(filtered_tokens(), c("t1", "t3", "t5"))
    # The "no tokens match" line names only the filters that hide something
    session$setInputs(fp_corr_tone_keep = c("T1", "T2", "T10"), fp_corr_edit_filter = "edited")
    expect_identical(filtered_tokens(), character(0))
    expect_match(output$fp_corr_progress, "active filter (edit status).", fixed = TRUE)
    session$setInputs(fp_corr_tone_keep = "T10")
    expect_match(output$fp_corr_progress, "active filters (tone + edit status).", fixed = TRUE)
    session$setInputs(fp_corr_edit_filter = "all", fp_corr_tone_keep = c("T1", "T2", "T10"))

    # The discard breakdown uses the same variables
    expect_identical(th_of(discard_breakdown_ui("t1")), c("Speaker \\ Tone", "T1", "T2", "T10", "All"))
    expect_match(paste(as.character(discard_breakdown_ui("t1")), collapse = " "),
                 "(no metadata)", fixed = TRUE)

    # With no CSV, the toast does not speak of one
    session$setInputs(fp_corr_clear_filters = 1)
    expect_match(log$toasts[length(log$toasts)], "Now showing all 6 tokens.", fixed = TRUE)
    expect_no_match(log$toasts[length(log$toasts)], "CSV", fixed = TRUE)
  }))
})

test_that("an Inspect-tab CSV gives the variables the metadata lacks; the metadata wins on the rest", {
  srv <- corr_server(f0_6, shiny::reactiveVal(meta_6("speaker")))
  # Long format, keys with ".wav"; t6 has no row. Its speaker values differ
  # from the metadata's, which is read first.
  raw <- data.frame(token = rep(paste0(toks6[1:5], ".wav"), each = 2),
                    speaker = "X", tone = rep(c("T1", "T2", "T1", "T2", "T3"), each = 2),
                    stringsAsFactors = FALSE)
  quiet_corr(shiny::testServer(srv, {
    # The user's picks stay when the CSV adds variables: "(none)" for the
    # speaker, and the metadata's speaker for the tone (not the CSV's tone,
    # the guess)
    expect_identical(options_of(output$fp_corr_speaker_col_picker)$selected, "speaker")
    session$setInputs(fp_corr_speaker_col = "", fp_corr_tone_col = "speaker")
    expect_identical(options_of(output$fp_corr_tone_col_picker)$values, c("", "speaker"))
    fp_flagged_raw(raw)
    session$flushReact()
    expect_identical(options_of(output$fp_corr_tone_col_picker)$selected, "speaker")
    session$setInputs(fp_corr_flagged_col = "token", fp_corr_strip_ext = TRUE)
    expect_match(out_html(output$fp_corr_group_source_note),
                 paste("From the metadata added in F0 Extraction and the Inspect-tab CSV below.",
                       "A variable in both is read from the first."), fixed = TRUE)
    sp <- options_of(output$fp_corr_speaker_col_picker)
    expect_identical(sp$values, c("", "speaker", "token", "tone"))
    expect_identical(sp$selected, "")

    session$setInputs(fp_corr_speaker_col = "speaker", fp_corr_tone_col = "tone")
    expect_identical(box_values(output$fp_corr_speaker_keep_picker), c("S1", "S2", "(no metadata)"))
    expect_identical(box_values(output$fp_corr_tone_keep_picker), c("T1", "T2", "T3", "(no metadata)"))
    session$setInputs(fp_corr_speaker_keep = c("S1", "S2", "(no metadata)"), fp_corr_tone_keep = "T3")
    expect_identical(filtered_tokens(), "t5")
    session$setInputs(fp_corr_tone_keep = "(no metadata)")
    expect_identical(filtered_tokens(), "t6")
  }))
})

test_that("a variable is guessed until the user picks one, also when the names come later", {
  # Derive from filename with the names not typed yet: column_1, column_2
  meta <- shiny::reactiveVal(local({
    md <- meta_6(); names(md) <- c("token", "column_1", "column_2"); md }))
  srv <- corr_server(f0_6, meta)
  quiet_corr(shiny::testServer(srv, {
    expect_identical(options_of(output$fp_corr_speaker_col_picker)$selected, "")
    # The browser sends the rendered "(none)" back
    session$setInputs(fp_corr_speaker_col = "", fp_corr_tone_col = "")
    meta(meta_6())   # the names are typed
    session$flushReact()
    expect_identical(options_of(output$fp_corr_speaker_col_picker)$selected, "speaker")
    expect_identical(options_of(output$fp_corr_tone_col_picker)$selected, "tone")
    # Now "(none)" is the user's pick, and it stays when the choices change
    session$setInputs(fp_corr_speaker_col = "speaker", fp_corr_tone_col = "tone")
    session$setInputs(fp_corr_speaker_col = "")
    meta(meta_6(c("speaker", "tone", "word")))
    session$flushReact()
    expect_identical(options_of(output$fp_corr_speaker_col_picker)$selected, "")
    expect_identical(options_of(output$fp_corr_tone_col_picker)$selected, "tone")
  }))
})

test_that("with the CSV alone, a token missing from it is kept until '(no metadata)' is unticked", {
  srv <- corr_server(f0_6)
  raw <- data.frame(token = toks6[1:4], speaker = c("S1", "S1", "S2", "S2"), stringsAsFactors = FALSE)
  quiet_corr(shiny::testServer(srv, {
    expect_match(out_html(output$fp_corr_group_source_note), "Add metadata in F0 Extraction", fixed = TRUE)
    expect_identical(out_html(output$fp_corr_speaker_col_picker), "")
    fp_flagged_raw(raw)
    session$setInputs(fp_corr_flagged_col = "token", fp_corr_speaker_col = "speaker")
    expect_match(out_html(output$fp_corr_group_source_note), "From the Inspect-tab CSV below.", fixed = TRUE)
    expect_identical(box_values(output$fp_corr_speaker_keep_picker, ticked = TRUE),
                     c("S1", "S2", "(no metadata)"))
    session$setInputs(fp_corr_speaker_keep = c("S1", "S2", "(no metadata)"))
    expect_identical(filtered_tokens(), toks6)
    session$setInputs(fp_corr_speaker_keep = c("S1", "S2"))
    expect_identical(filtered_tokens(), toks6[1:4])
  }))
})

test_that("the per-token columns of an f0 CSV loaded in F0 Extraction are offered, after the metadata", {
  # As fp_file_columns() gives them, e.g. from a resumed all_correctedf0.csv
  fc <- data.frame(token = toks6, speaker = c("A", "A", "B", "B", "B", NA),
                   tone = c("T1", "T2", "T1", "T2", "T3", "T1"), stringsAsFactors = FALSE)
  file_cols <- shiny::reactiveVal(fc)
  meta <- shiny::reactiveVal(NULL)
  srv <- corr_server(f0_6, meta, file_cols = file_cols)
  quiet_corr(shiny::testServer(srv, {
    expect_match(out_html(output$fp_corr_group_source_note),
                 "From the f0 CSV loaded in F0 Extraction.", fixed = TRUE)
    expect_identical(options_of(output$fp_corr_speaker_col_picker)$values, c("", "speaker", "tone"))
    session$setInputs(fp_corr_speaker_col = "speaker", fp_corr_tone_col = "tone")
    expect_identical(box_values(output$fp_corr_speaker_keep_picker, ticked = TRUE),
                     c("A", "B", "(no metadata)"))
    expect_identical(box_values(output$fp_corr_tone_keep_picker), c("T1", "T2", "T3"))
    session$setInputs(fp_corr_speaker_keep = "B", fp_corr_tone_keep = c("T1", "T2", "T3"))
    expect_identical(filtered_tokens(), c("t3", "t4", "t5"))

    # Metadata added too: its speaker is read first, the file's tone still used
    meta(meta_6("speaker"))
    session$flushReact()
    expect_match(out_html(output$fp_corr_group_source_note),
                 paste("From the metadata added in F0 Extraction and the f0 CSV loaded there.",
                       "A variable in both is read from the first."), fixed = TRUE)
    expect_identical(box_values(output$fp_corr_speaker_keep_picker), c("S1", "S2", "(no metadata)"))
    expect_identical(box_values(output$fp_corr_tone_keep_picker), c("T1", "T2", "T3"))
    # The Inspect-tab CSV comes last: its tone does not replace the file's
    fp_flagged_raw(data.frame(token = toks6, other = "x", tone = "TX"))
    session$setInputs(fp_corr_flagged_col = "token")
    expect_match(out_html(output$fp_corr_group_source_note),
                 paste("From the metadata added in F0 Extraction, the f0 CSV loaded there and",
                       "the Inspect-tab CSV below. A variable in more than one is read from",
                       "the first."), fixed = TRUE)
    expect_identical(box_values(output$fp_corr_tone_keep_picker), c("T1", "T2", "T3"))

    # Metadata that matches no token: the note says so, then names the rest
    meta(meta_6(matched = 0L))
    session$flushReact()
    expect_match(out_html(output$fp_corr_group_source_note),
                 paste("matches none of the extracted tokens. Check its filename column there.",
                       "The variables come from the f0 CSV loaded in F0 Extraction and the",
                       "Inspect-tab CSV below. A variable in both is read from the first."),
                 fixed = TRUE)
  }))
})

test_that("metadata that matches no extracted token says so and gives no variables", {
  srv <- corr_server(f0_6, shiny::reactiveVal(meta_6(matched = 0L)))
  quiet_corr(shiny::testServer(srv, {
    note <- out_html(output$fp_corr_group_source_note)
    expect_match(note, "matches none of the extracted tokens. Check its filename column there.", fixed = TRUE)
    expect_no_match(note, "Inspect-tab CSV", fixed = TRUE)
    expect_identical(out_html(output$fp_corr_speaker_col_picker), "")
  }))
})

test_that("the sidebar has one drawer for speaker and tone and one for artefacts", {
  app <- system.file("app", package = "shinytone")
  skip_if(!nzchar(app), "app not found")
  src <- paste(readLines(file.path(app, "ui",
                                   "fp_correction_ui.R"), encoding = "UTF-8"), collapse = "\n")
  expect_match(src, '" Filter by speaker or tone"', fixed = TRUE)
  expect_match(src, '" Filter by potential f0 artefacts"', fixed = TRUE)
  expect_no_match(src, "Filter by speaker, tone, or potential f0 artefacts", fixed = TRUE)
  # The speaker and tone pickers sit in the first drawer, the upload in the second
  at <- function(s) regexpr(s, src, fixed = TRUE)
  expect_true(at('" Filter by speaker or tone"') < at('uiOutput("fp_corr_speaker_col_picker")'))
  expect_true(at('uiOutput("fp_corr_tone_keep_picker")') < at('" Filter by potential f0 artefacts"'))
  expect_true(at('" Filter by potential f0 artefacts"') < at('fileInput("fp_corr_flagged_csv"'))
})

# F0 Extraction bound to its reactives, as in test-app-landmarks.R
# testServer() sees the module's own variables, not these arguments, so a
# test that reads the f0 data passes its own reactiveVal as `f0_data`.
ext_server <- function(audio, f0, metadata = shiny::reactiveVal(NULL),
                       f0_data = shiny::reactiveVal(f0)) {
  env <- corr_app_env("fp_extraction_ui.R")
  bound <- function(input, output, session) NULL
  body(bound) <- body(env$fp_extraction_ui)
  environment(bound) <- list2env(list(
    fp_audio_data = shiny::reactiveVal(audio), fp_f0_data = f0_data,
    fp_pitch_candidates = shiny::reactiveVal(NULL), fp_metadata = metadata,
    fp_corrected_data = shiny::reactiveVal(NULL),
    showNotification = function(...) invisible(NULL)), parent = env)
  bound
}

test_that("F0 Extraction gives F0 Correction the metadata of each extracted token", {
  skip_if_not_installed("DT")
  skip_if_not_installed("plotly")
  toks  <- c("S1_T1_ma", "S2_T2_ma", "S3_T3")
  audio <- data.frame(basename = toks, wav_path = NA_character_, tg_path = NA_character_,
                      pitch_path = NA_character_, pitchtier_path = NA_character_)
  f0 <- data.frame(token = rep(toks, each = 2), time = rep(1:2 / 10, 3), f0 = 200)
  # What the module returns, for server.R
  sess <- shiny::MockShinySession$new()
  ret  <- shiny::withReactiveDomain(sess, ext_server(audio, f0)(sess$input, sess$output, sess))
  expect_identical(names(ret), c("decorate", "token_metadata", "file_columns"))
  expect_true(is.function(ret$decorate))
  expect_true(is.function(ret$token_metadata))
  expect_true(is.function(ret$file_columns))
  sess$close()

  shiny::testServer(ext_server(audio, f0), {
    expect_null(fp_token_metadata())   # no metadata yet

    session$setInputs(fp_meta_source = "filename", fp_meta_split_sep = "_",
                      fp_meta_split_colnames = "speaker tone word", fp_meta_strip_ext = TRUE)
    md <- fp_token_metadata()
    expect_identical(md$token, toks)
    expect_identical(md$speaker, c("S1", "S2", "S3"))
    expect_identical(md$word, c("ma", "ma", NA))
    expect_identical(attr(md, "matched"), 3L)

    # A metadata CSV keyed by filename, with the extension; S3_T3 has no row
    csv <- tempfile(fileext = ".csv")
    write.csv(data.frame(filename = c("S1_T1_ma.wav", "S2_T2_ma.wav", "other.wav"),
                         speaker = c("A", "B", "C")), csv, row.names = FALSE)
    session$setInputs(fp_meta_source = "csv",
                      fp_meta_file = data.frame(name = "meta.csv", datapath = csv),
                      fp_meta_keycol = "filename")
    md <- fp_token_metadata()
    expect_identical(md$token, toks)
    expect_identical(md$speaker, c("A", "B", NA))
    expect_identical(attr(md, "matched"), 2L)
    # The extension kept: no token matches, and F0 Correction is told so
    session$setInputs(fp_meta_strip_ext = FALSE)
    md <- fp_token_metadata()
    expect_identical(md$token, toks)
    expect_true(all(is.na(md$speaker)))
    expect_identical(attr(md, "matched"), 0L)

    session$setInputs(fp_meta_source = "none")
    expect_null(fp_token_metadata())
  })
})

test_that("F0 Extraction offers the per-token columns of a loaded f0 CSV, not its f0 or edit columns", {
  skip_if_not_installed("DT")
  skip_if_not_installed("plotly")
  skip_if_not_installed("tuneR")
  skip_if_not_installed("wrassp")
  toks <- c("tokA", "tokB", "tokC")
  # Short real recordings, so Run extraction can run
  wav_dir <- tempfile("wav")
  dir.create(wav_dir)
  wavs <- file.path(wav_dir, paste0(toks, ".wav"))
  x <- round(8000 * sin(2 * pi * 200 * seq(0, 0.3, length.out = 4800)))
  for (w in wavs) tuneR::writeWave(tuneR::Wave(as.integer(x), samp.rate = 16000, bit = 16), w)
  audio <- data.frame(basename = toks, wav_path = wavs, tg_path = NA_character_,
                      pitch_path = NA_character_, pitchtier_path = NA_character_, dur = 0.3)
  # A resumed all_correctedf0.csv: one value per token in speaker, Tone and
  # dur; phone changes within a token; tokC has no speaker; tokZ has no .wav
  csv <- tempfile(fileext = ".csv")
  write.csv(data.frame(
    token = rep(c(toks, "tokZ"), each = 2), time = rep(1:2 / 10, 4), f0 = 200,
    f0_corrected = 200, edited = FALSE, token_dropped = FALSE, intensity = 60,
    speaker = c("S1", "S1", "S2", "S2", NA, NA, "S9", "S9"),
    Tone = rep(c("T1", "T2", "T1", "T3"), each = 2), dur = rep(c(0.2, 0.3, 0.2, 0.1), each = 2),
    phone = c("m", "a", "m", "a", "m", "a", "m", "a")), csv, row.names = FALSE)
  f0_data <- shiny::reactiveVal(NULL)
  shiny::testServer(ext_server(audio, NULL, f0_data = f0_data), {
    expect_null(fp_file_columns())
    session$setInputs(fp_extract_mode = "csv",
                      fp_f0_upload_file = data.frame(name = "all_correctedf0.csv", datapath = csv),
                      fp_f0_col_token = "token", fp_f0_col_time = "time", fp_f0_col_f0 = "f0")
    expect_identical(sort(unique(f0_data()$token)), toks)
    fc <- fp_file_columns()
    expect_identical(names(fc), c("token", "speaker", "Tone", "dur"))
    expect_identical(fc$token, toks)
    expect_identical(fc$speaker, c("S1", "S2", NA))
    expect_identical(fc$Tone, c("T1", "T2", "T1"))
    # They follow the f0 data, not the f0 source radio: still there while
    # the f0 data still come from the CSV
    session$setInputs(fp_extract_mode = "wrassp")
    expect_identical(fp_file_columns(), fc)
    # Run extraction replaces the f0 data, and they go
    session$setInputs(fp_f0_min = 75, fp_f0_max = 600, fp_window_ms = 10, fp_extract_run = 1)
    expect_null(fp_file_columns())
  })
})

test_that("server.R hands F0 Extraction's token metadata to F0 Correction", {
  app <- system.file("app", package = "shinytone")
  skip_if(!nzchar(app), "app not found")
  src <- paste(readLines(file.path(app, "server.R"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
  expect_match(src, "fp_ext <- fp_extraction_ui(", fixed = TRUE)
  expect_match(src, "fp_token_metadata = fp_ext$token_metadata", fixed = TRUE)
  expect_match(src, "fp_file_columns = fp_ext$file_columns", fixed = TRUE)
  expect_match(src, "fp_decorate_download = fp_ext$decorate", fixed = TRUE)
})
