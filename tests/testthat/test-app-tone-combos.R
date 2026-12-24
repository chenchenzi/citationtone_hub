# Tones of words of two or more syllables (T1T4, 1-4, T1-T2-T3, and
# Normalise's word tones T1T4_1): tone_combos() (inst/app/global.R) splits
# them into the tones before the last syllable and the last syllable's tone.
# The By-first-tone plot of Visualise, GAMM and GCA draws one panel per
# first tone, coloured by the last tone in the same colour everywhere, and
# Summarise shows one first tone at a time in those colours.

# global.R's definitions and the given modules, with the exports of shiny,
# ggplot2 (and `pkgs`) in reach, as in the running app. No CJK font lookup.
tc_app_env <- function(modules = character(0), pkgs = c("shiny", "ggplot2")) {
  app <- system.file("app", package = "shinytone")
  skip_if(!nzchar(app), "app not found")
  pkg_names <- pkgs
  pkgs <- new.env(parent = globalenv())
  for (p in pkg_names)
    for (nm in getNamespaceExports(p)) assign(nm, getExportedValue(p, nm), envir = pkgs)
  env <- new.env(parent = pkgs)
  defs <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("<-")),
                 as.list(parse(file.path(app, "global.R"), keep.source = FALSE, encoding = "UTF-8")))
  for (e in defs) eval(e, env)
  assign("cache", "", environment(env$cjk_family))
  for (f in modules) sys.source(file.path(app, "ui", f), env, keep.source = FALSE)
  env
}
tc_bind <- function(env, name, ...) {
  bound <- function(input, output, session) NULL
  body(bound) <- body(env[[name]])
  environment(bound) <- list2env(list(...), parent = env)
  bound
}
tc_html <- function(x) paste(as.character(x$html), collapse = " ")
tc_limits <- function(p) ggplot2::ggplot_build(p)$plot$scales$get_scales("colour")$get_limits()
tc_panels <- function(p, col) as.character(ggplot2::ggplot_build(p)$layout$layout[[col]])
# The "Show R code" panel as lines of code, with the HTML entities read
tc_code <- function(ui) {
  html <- paste(as.character(ui$html), collapse = "")
  code <- regmatches(html, regexpr("(?s)<code>.*</code>", html, perl = TRUE))
  code <- sub("^<code>", "", sub("</code>$", "", code))
  for (p in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&#39;", "'"),
                 c("&amp;", "&"))) code <- gsub(p[1], p[2], code, fixed = TRUE)
  strsplit(code, "\n", fixed = TRUE)[[1]]
}
# An environment with ggplot2's exports, to run a tab's plotting code in
tc_run_env <- function() {
  gg <- new.env(parent = globalenv())
  for (nm in getNamespaceExports("ggplot2")) assign(nm, getExportedValue("ggplot2", nm), envir = gg)
  new.env(parent = gg)
}

# Two-syllable words of four tones (16 word tones, more than Visualise's 12
# colours): speakers x tones x items x reps, 10 frames per token.
tc_words <- as.vector(t(outer(paste0("T", 1:4), paste0("T", 1:4), paste0)))
tc_data <- function(tones = tc_words, n_spk = 2, n_item = 2) {
  set.seed(4)
  g <- expand.grid(speaker = paste0("S", seq_len(n_spk)), tone = tones,
                   item = paste0("w", seq_len(n_item)), rep = 1:2, stringsAsFactors = FALSE)
  do.call(rbind, lapply(seq_len(nrow(g)), function(i) {
    t <- seq(0, 0.3, length.out = 10)
    k <- match(g$tone[i], tones)
    data.frame(speaker = g$speaker[i], tone = g$tone[i], item = g$item[i],
               token = paste(g$speaker[i], k, g$item[i], g$rep[i], sep = "_"),
               time = t, f0 = 100 + 4 * k + 60 * t * (k %% 3 - 1) + stats::rnorm(10, sd = 2),
               stringsAsFactors = FALSE)
  }))
}

test_that("tone_combos() splits tones of two or more syllables, and nothing else", {
  env <- tc_app_env()
  tc <- env$tone_combos
  r <- tc(tc_words)
  expect_identical(attr(r, "first_levels"), paste0("T", 1:4))
  expect_identical(attr(r, "last_levels"), paste0("T", 1:4))
  expect_identical(attr(r, "n_syl"), 2L)
  expect_identical(r$first[r$tone == "T3T1"], "T3")
  expect_identical(r$last[r$tone == "T3T1"], "T1")
  # At a separator, also Chao numerals; words of three
  expect_identical(tc(c("1-4", "2-1", "1-1"))$last, c("4", "1", "1"))
  expect_identical(tc(c("55-51", "35-51", "55-35"))$first, c("55", "35", "55"))
  r3 <- tc(c("T1T2T3", "T1T2T4", "T2T2T3", "T2T1T4"))
  expect_identical(r3$first, c("T1T2", "T1T2", "T2T2", "T2T1"))
  expect_identical(attr(r3, "n_syl"), 3L)
  expect_identical(tc(c("T1-T2-T3", "T2-T1-T4"))$first, c("T1-T2", "T2-T1"))
  # Spaces around a separator, or as the only separator; separators at the ends
  expect_identical(tc(c("T1 - T4", "T2 - T1", "T1 - T1"))$last, c("T4", "T1", "T1"))
  expect_identical(tc(c("T1 T4", "T2 T1", "T1 T1"))$first, c("T1", "T2", "T1"))
  r <- tc(c("T1-T4-", "T2-T1-", "-T1-T1"))
  expect_identical(r$first, c("T1", "T2", "T1"))
  expect_identical(r$last, c("T4", "T1", "T1"))
  # A tone name with a space stays whole where another separator joins them
  nm <- c("high level", "mid rising", "low falling")
  r <- tc(as.vector(outer(nm, nm, paste, sep = "-")))
  expect_identical(attr(r, "first_levels"), shinytone::sort_tones(nm))
  expect_identical(attr(r, "n_syl"), 2L)
  expect_identical(r$last[r$tone == "low falling-mid rising"], "mid rising")
  # Spaces around a label, NA and blank labels
  r <- tc(c(" T1T4", "T2T1 ", "T1T1", NA, ""))
  expect_identical(r$tone, c(" T1T4", "T2T1 ", "T1T1"))
  expect_identical(r$last, c("T4", "T1", "T1"))
  # Normalise's word tones: the place is set aside first
  w <- tc(c("T1T4_1", "T1T4_2", "T2T1_1", "T2T1_2"), word = TRUE)
  expect_identical(w$word, c("T1T4", "T1T4", "T2T1", "T2T1"))
  expect_identical(w$place, c(1L, 2L, 1L, 2L))
  expect_identical(w$last, c("T4", "T4", "T1", "T1"))
  # A word tone with a separator and its place: two separators, so not three
  # tones unless the place is set aside
  wp <- c("1-4_1", "1-4_2", "2-1_1", "2-1_2", "1-1_1", "1-1_2")
  expect_null(tc(wp))
  w <- tc(wp, word = TRUE)
  expect_identical(w$first, c("1", "1", "2", "2", "1", "1"))
  expect_identical(w$last, c("4", "4", "1", "1", "1", "1"))
  # Not combinations: one tone per label, codes, numbers, names, mixed lengths,
  # labels whose parts share no tone (speaker and tone), too few parts
  for (x in list(paste0("T", 1:13), c("55", "35", "214", "51"), c("14", "21", "11"),
                 c("tone_1", "tone_2", "tone_3"), c(1.5, 2.25, 3.75), c("-1", "1", "2"),
                 c("HL", "LH", "HH"), c("S1_T1", "S1_T2", "S2_T1", "S2_T2"),
                 c("high-level", "high-falling", "low-rising"), c("T1", "T1T4", "T2T4"),
                 c("T1-T4", "T2_T1", "T1-T1"), nm,
                 c("T1T4", "T1T1"), c("T1T4", "T2T4"), "T1T4",
                 c("\u9634\u5e73", "\u9633\u5e73")))
    expect_null(tc(x), label = paste(x, collapse = ","))
  expect_null(tc(c("T1_1", "T2_1", "T3_1"), word = TRUE))
  # The colours: a numbered tone takes the colour of its number, whatever
  # the others; other tones take them in order
  expect_identical(unname(env$combo_tone_cols(c("T0", "T1"))), env$combo_tone_colours[1:2])
  expect_identical(env$combo_tone_cols(c("T1", "T4"))[["T4"]],
                   env$combo_tone_cols(paste0("T", 0:4))[["T4"]])
  expect_identical(unname(env$combo_tone_cols(c("1", "3"))), env$combo_tone_colours[c(2, 4)])
  expect_identical(unname(env$combo_tone_cols(c("35", "51", "55", "214"))),
                   env$combo_tone_colours[1:4])
  expect_identical(unname(env$combo_tone_cols(c("T1", "H1"))), env$combo_tone_colours[1:2])
  expect_identical(env$combo_panel_label("T1"), "T1 + \u2026")
  expect_identical(env$combo_grid(4), c(4, 1))
  expect_identical(env$combo_grid(6), c(3, 2))
  expect_identical(env$combo_grid(4, 2), c(2, 2))
})

test_that("the R code of the split makes the app's panels and colours", {
  env <- tc_app_env()
  for (word in c(FALSE, TRUE)) {
    labs <- if (word) paste0(rep(tc_words, each = 2), "_", 1:2) else tc_words
    combos <- env$tone_combos(labs, word = word)
    d <- data.frame(tone = rev(labs), stringsAsFactors = FALSE)
    app <- env$combo_columns(d, combos, "tone")
    run <- new.env()
    run$dat <- d
    code <- env$combo_code_lines(combos, "tone")
    eval(parse(text = code, encoding = "UTF-8"), run)
    expect_identical(run$dat$first_tone, app$.first)
    expect_identical(run$dat$last_tone, app$.last)
    if (word) expect_identical(run$dat$place, app$.place)
    else expect_null(app$.place)
    cols <- eval(parse(text = env$combo_cols_code(attr(combos, "last_levels"))))
    expect_identical(cols, env$combo_tone_cols(attr(combos, "last_levels")))
  }
})

test_that("Visualise offers the By-first-tone plot, and its R code draws the same", {
  env <- tc_app_env("visualise_ui.R")
  d <- tc_data()
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  utils::write.csv(d, f, row.names = FALSE)
  d <- shinytone::read_csv_utf8(f, stringsAsFactors = FALSE, na.strings = c("NA", "--undefined--"))
  d$tone_one <- paste0("X", match(d$tone, tc_words))
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(d),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = sub("\\.csv$", "", f), x_var = "time", y_var = "f0",
                      tone_var = "tone", speaker_var = "speaker", plot_facet = "none",
                      plot_button = 1, show_code_button = 1)
    radio <- tc_html(output$vis_facet_ui)
    expect_match(radio, 'value="first_tone"', fixed = TRUE)
    expect_match(radio, "one panel per tone of the first syllable, coloured by the tone of the second",
                 fixed = TRUE)
    # All in one plot: 16 tones, more than the colours; the box points to it
    expect_null(current_plot()$mapping$colour)
    warn <- gsub("\\s+", " ", gsub("<[^>]+>", "", tc_html(output$vis_tone_warning)))
    expect_match(warn, paste("has 16 values, more than the 12 colours of this plot, so the contours",
                             "are in one colour. The By-first-tone plot under Graph options gives",
                             "one panel per tone of the first syllable"), fixed = TRUE)
    expect_no_match(warn, "continuous", fixed = TRUE)

    session$setInputs(plot_facet = "first_tone")
    p <- current_plot()
    expect_identical(tc_limits(p), paste0("T", 1:4))
    expect_identical(tc_panels(p, ".first"), paste(paste0("T", 1:4), "+ \u2026"))
    expect_identical(p$labels$colour, "tone, second syllable")
    # T4 is the same colour in every panel
    b <- ggplot2::ggplot_build(p)$data[[1]]
    expect_identical(sort(unique(b$colour[as.character(p$data$.last) == "T4"])),
                     unname(env$combo_tone_cols(paste0("T", 1:4))["T4"]))
    expect_identical(c(plot_width(), plot_height()), c(1460, 550))
    expect_length(output$vis_tone_warning$html, 0)
    # The R code, run on the CSV: the same rows, panels and colours
    code <- tc_code(output$r_code_output)
    expect_true(any(grepl("facet_wrap(~ first_tone, ncol = 4)", code, fixed = TRUE)))
    run <- tc_run_env()
    eval(parse(text = code[2:(which(code == "p") - 1)], encoding = "UTF-8"), run)
    expect_identical(nrow(run$p$data), nrow(p$data))
    expect_identical(tc_limits(run$p), tc_limits(p))
    expect_identical(tc_panels(run$p, "first_tone"), tc_panels(p, ".first"))
    expect_identical(ggplot2::ggplot_build(run$p)$data[[1]]$colour, b$colour)

    # A Tone variable that does not split: no such choice, all in one
    session$setInputs(tone_var = "tone_one")
    expect_no_match(tc_html(output$vis_facet_ui), "first_tone", fixed = TRUE)
    expect_null(current_plot()$mapping$colour)
    expect_false(".first" %in% names(current_plot()$data))
    warn <- gsub("<[^>]+>", "", tc_html(output$vis_tone_warning))
    expect_no_match(warn, "By-first-tone", fixed = TRUE)
    expect_no_match(warn, "continuous", fixed = TRUE)
  })
  # A number column picked as Tone: still called continuous
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(d),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = "x", x_var = "time", y_var = "f0", tone_var = "f0",
                      speaker_var = "speaker", plot_facet = "none", plot_button = 1)
    expect_match(tc_html(output$vis_tone_warning), "looks like a continuous variable", fixed = TRUE)
  })
})

test_that("GAMM and GCA draw the By-first-tone plot when ticked", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("mgcv")
  skip_if_not_installed("emmeans")
  env <- tc_app_env(c("gca_ui.R", "gamm_ui.R"))
  d <- tc_data(n_spk = 2, n_item = 1)
  rv <- function(x = NULL) shiny::reactiveVal(x)
  t4 <- paste0("T", 1:4)
  cols <- env$combo_tone_cols(t4)
  line_cols <- function(p) {
    b <- ggplot2::ggplot_build(p)
    ln <- b$data[[length(b$data)]]
    unique(data.frame(panel = as.integer(ln$PANEL), colour = ln$colour))
  }
  gamm <- tc_bind(env, "gamm_ui", dataset = rv(d), normalised_data = rv(), gamm_pred_data = rv(),
                  curated_data = NULL, cluster_data = NULL, curated_norm_data = NULL)
  shiny::testServer(gamm, {
    session$setInputs(gamm_token_var = "token", gamm_time_var = "time", gamm_speaker_var = "speaker",
                      gamm_tone_var = "tone", gamm_f0_var = "f0", gamm_item_var = "item",
                      gamm_dur_var = "none", gamm_k = "4", gamm_bs = "tp",
                      gamm_smooth_type = "separate", gamm_rs_type = "none",
                      gamm_ri_speaker = TRUE, gamm_ri_item = FALSE, gamm_ar1 = FALSE)
    suppressWarnings(suppressMessages(session$setInputs(gamm_button = 1)))
    opts <- tc_html(output$gamm_plot_options)
    expect_match(opts, "By-first-tone plot: one panel per tone of the first syllable", fixed = TRUE)
    expect_match(opts, "Tones in the plot", fixed = TRUE)
    expect_identical(gamm_plot_height(gamm_plot_data()), 600)
    session$setInputs(gamm_first_panels = TRUE)
    # Every tone shows, so the menu is left out
    opts <- tc_html(output$gamm_plot_options)
    expect_no_match(opts, "Tones in the plot", fixed = TRUE)
    expect_no_match(opts, "repeat after the eighth", fixed = TRUE)
    p <- gamm_prediction_plot(gamm_plot_data(), gamm_fit_obj(), types = TRUE,
                              show = "T1T1", first = gamm_first_on(gamm_plot_data()))
    expect_identical(tc_limits(p), t4)
    expect_identical(tc_panels(p, ".first"), paste(t4, "+ \u2026"))
    lc <- line_cols(p)
    expect_identical(nrow(lc), 16L)
    expect_setequal(lc$colour, unname(cols))
    expect_identical(gamm_plot_height(gamm_plot_data()), 800)
    # The R code: the app's columns, panels and colours, from newdat's tones
    session$setInputs(gamm_show_code = 1)
    code <- tc_code(output$gamm_r_code)
    expect_true(any(grepl("facet_wrap(~ first_tone, ncol = 2) +", code, fixed = TRUE)))
    expect_true(any(grepl("colour = last_tone, fill = last_tone, group = tone", code, fixed = TRUE)))
    expect_false(any(grepl("tones_shown", code, fixed = TRUE)))
    run <- new.env()
    run$newdat <- data.frame(tone = tc_words, stringsAsFactors = FALSE)
    from <- grep("^first_of <- ", code); to <- grep("^tone_cols <- ", code)
    eval(parse(text = code[from:to], encoding = "UTF-8"), run)
    app <- env$combo_columns(run$newdat, env$tone_combos(tc_words), "tone")
    expect_identical(run$newdat$first_tone, app$.first)
    expect_identical(run$tone_cols, cols)
    # Unticked: as before
    session$setInputs(gamm_first_panels = FALSE)
    expect_match(tc_html(output$gamm_plot_options), "Tones in the plot", fixed = TRUE)
    expect_false("first_tone" %in% unlist(strsplit(paste(tc_code(output$gamm_r_code), collapse = " "), "[^a-z_]")))
  })
  gca <- tc_bind(env, "gca_ui", dataset = rv(d), normalised_data = rv(), gca_pred_data = rv(),
                 curated_data = NULL, cluster_data = NULL, curated_norm_data = NULL)
  shiny::testServer(gca, {
    session$setInputs(gca_token_var = "token", gca_time_var = "time", gca_speaker_var = "speaker",
                      gca_tone_var = "tone", gca_f0_var = "f0", gca_item_var = "item",
                      gca_degree = "2", gca_ri_speaker = TRUE, gca_ri_item = FALSE,
                      gca_rs_speaker = FALSE, gca_rs_item = FALSE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    ui <- tc_html(output$gca_plot_tones_ui)
    expect_match(ui, "By-first-tone plot: one panel per tone of the first syllable", fixed = TRUE)
    expect_match(ui, "Tones in the plot", fixed = TRUE)
    session$setInputs(gca_first_panels = TRUE)
    expect_no_match(tc_html(output$gca_plot_tones_ui), "Tones in the plot", fixed = TRUE)
    obs <- gca_obs_data()
    # Observed means of a tone with no curve are left out
    ex <- obs[as.character(obs$tone) == "T1T1", ]; ex$tone <- "T9T9"
    p <- gca_build_plot(gca_plot_data(), rbind(obs, ex), "tone", "f0", overlay = TRUE,
                        first = gca_first_on(gca_plot_data()))
    expect_identical(tc_limits(p), t4)
    expect_identical(tc_panels(p, ".first"), paste(t4, "+ \u2026"))
    pts <- ggplot2::ggplot_build(p)$data[[1]]
    expect_false(anyNA(pts$PANEL))
    expect_setequal(unique(pts$colour), unname(cols))
    expect_setequal(line_cols(p)$colour, unname(cols))
    expect_identical(gca_plot_height(gca_plot_data()), 710)
  })
})

test_that("GAMM and GCA put word tones in a row per first tone and a column per syllable", {
  env <- tc_app_env(c("gca_ui.R", "gamm_ui.R"))
  labs <- paste0(rep(c("T1T4", "T1T2", "T2T4", "T2T1"), each = 2), "_", 1:2)
  pdat <- do.call(rbind, lapply(labs, function(l)
    data.frame(time = seq(0, 1, length.out = 5), f0_predicted = 100 + seq_len(5),
               se = 1, tone = l, stringsAsFactors = FALSE)))
  attr(pdat, "word_tones") <- TRUE
  attr(pdat, "word_col") <- "syllable_tone"
  rv <- function(x = NULL) shiny::reactiveVal(x)
  gamm <- tc_bind(env, "gamm_ui", dataset = rv(), normalised_data = rv(), gamm_pred_data = rv(),
                  curated_data = NULL, cluster_data = NULL, curated_norm_data = NULL)
  shiny::testServer(gamm, {
    session$setInputs(gamm_tone_var = "syllable_tone", gamm_time_var = "syllable_t01",
                      gamm_f0_var = "f0")
    p <- gamm_prediction_plot(pdat, NULL, first = TRUE)
    lay <- ggplot2::ggplot_build(p)$layout$layout
    expect_identical(as.character(lay$.first), rep(paste(c("T1", "T2"), "+ \u2026"), each = 2))
    expect_identical(as.character(lay$.place), rep(c("syllable 1", "syllable 2"), 2))
    expect_identical(tc_limits(p), c("T1", "T2", "T4"))
    expect_identical(p$labels$colour, "syllable_tone, second syllable")
    session$setInputs(gamm_first_panels = TRUE)
    expect_identical(gamm_plot_height(pdat), 200 + 220 * 2)
  })
  # On a sequential axis of two segments, the segment names repeat in every
  # panel
  sq <- do.call(rbind, lapply(c("T1T4", "T1T2", "T2T4", "T2T1"), function(l)
    data.frame(time = seq(0, 2, length.out = 9), f0_predicted = 100 + seq_len(9),
               se = 1, tone = l, stringsAsFactors = FALSE)))
  attr(sq, "time_axis") <- "sequential"
  attr(sq, "n_segments") <- 2L
  shiny::testServer(gamm, {
    session$setInputs(gamm_tone_var = "tone", gamm_time_var = "syllable_tseq", gamm_f0_var = "f0")
    p <- gamm_prediction_plot(sq, NULL, first = TRUE)
    b <- ggplot2::ggplot_build(p)
    txt <- b$data[[which(vapply(b$data, function(x) "label" %in% names(x), TRUE))]]
    expect_identical(sort(unique(txt$label)), c("syllable 1", "syllable 2"))
    expect_identical(nrow(txt), 4L)
    expect_identical(tc_panels(p, ".first"), paste(c("T1", "T2"), "+ \u2026"))
  })
  gca <- tc_bind(env, "gca_ui", dataset = rv(), normalised_data = rv(), gca_pred_data = rv(),
                 curated_data = NULL, cluster_data = NULL, curated_norm_data = NULL)
  shiny::testServer(gca, {
    p <- gca_build_plot(pdat, NULL, "syllable_tone", "f0", overlay = FALSE, first = TRUE)
    lay <- ggplot2::ggplot_build(p)$layout$layout
    expect_identical(as.character(lay$.place), rep(c("syllable 1", "syllable 2"), 2))
    expect_identical(tc_limits(p), c("T1", "T2", "T4"))
  })
})

test_that("Summarise shows one first tone at a time, coloured by the second syllable", {
  env <- tc_app_env(c("summarise_ui.R", "summarise_plot.R"), pkgs = "shiny")
  env$showNotification <- function(...) invisible(NULL)
  words <- as.vector(t(outer(paste0("T", 1:3), paste0("T", 1:3), paste0)))
  tt <- seq(0, 1, length.out = 11)
  d <- do.call(rbind, lapply(seq_along(words), function(w) do.call(rbind, lapply(1:2, function(i)
    data.frame(token = sprintf("%s_%d", words[w], i), tone = sprintf("%s_%d", words[w], i),
               syllable_i = i, time = tt, f0 = 150 + 5 * w + 20 * i * tt))))) 
  rv <- function(x = NULL) shiny::reactiveVal(x)
  srv <- tc_bind(env, "summarise_ui", dataset = rv(d), normalised_data = rv(d),
                 gca_pred_data = rv(), gamm_pred_data = rv(), curated_data = NULL,
                 curated_norm_data = NULL, start_cols = NULL, data_version = NULL,
                 start_settings = NULL)
  shiny::testServer(srv, {
    session$setInputs(sum_source = "raw_hz", sum_raw_token_var = "token", sum_raw_f0_var = "f0",
                      sum_raw_time_var = "time", sum_raw_tone_var = "tone",
                      sum_raw_speaker_var = ".none", sum_boundary_tol = 0.1,
                      sum_turn_threshold = 0.5, sum_button = 1)
    expect_identical(sum_params()$words$word, words)
    pick <- tc_html(output$sum_word_pick)
    expect_match(pick, "One first tone at a time", fixed = TRUE)
    expect_match(pick, "Word tones in the plot", fixed = TRUE)   # the default, as before
    expect_null(sum_word_cols())
    session$setInputs(sum_plot_by = "first")
    pick <- tc_html(output$sum_word_pick)
    expect_no_match(pick, "Word tones in the plot", fixed = TRUE)
    expect_match(pick, "T1 + \u2026", fixed = TRUE)
    expect_identical(sum_word_show(), c("T1T1", "T1T2", "T1T3"))
    session$setInputs(sum_plot_first = "T3")
    expect_identical(sum_word_show(), c("T3T1", "T3T2", "T3T3"))
    cols <- env$combo_tone_cols(paste0("T", 1:3))
    expect_identical(sum_word_cols(), stats::setNames(unname(cols), c("T3T1", "T3T2", "T3T3")))
    expect_identical(sum_plot_data()$words$cols, sum_word_cols())
    png <- tempfile(fileext = ".png")
    grDevices::png(png, width = 980, height = 800)
    expect_no_error(draw_sum_plot())
    grDevices::dev.off()
    unlink(png)
    # Back to the picks: the plot's own colours
    session$setInputs(sum_plot_by = "pick")
    expect_null(sum_word_cols())
    expect_match(tc_html(output$sum_word_pick), "Word tones in the plot", fixed = TRUE)
  })
})
