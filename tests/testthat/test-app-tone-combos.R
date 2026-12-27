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

# Visualise's Tones in the plot and Compare by: the plot and the R code run
# on the CSV, the same rows, colours and panels
tc_vis_same <- function(p, code) {
  run <- tc_run_env()
  eval(parse(text = code[2:(which(code == "p") - 1)], encoding = "UTF-8"), run)
  a <- ggplot2::ggplot_build(p); b <- ggplot2::ggplot_build(run$p)
  expect_identical(nrow(run$p$data), nrow(p$data))
  expect_identical(b$data[[length(b$data)]]$colour, a$data[[length(a$data)]]$colour)
  expect_identical(lapply(b$layout$layout[-(1:3)], as.character)[[1]],
                   lapply(a$layout$layout[-(1:3)], as.character)[[1]])
  invisible(run$p)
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
    # All in one plot: 16 tones, more than the colours, in shades of the
    # second syllable's colour; the box points to the plots with panels
    p <- current_plot()
    expect_identical(rlang::as_label(p$mapping$colour), "tone")
    expect_identical(tc_limits(p), tc_words)
    warn <- gsub("\\s+", " ", gsub("<[^>]+>", "", tc_html(output$vis_tone_warning)))
    expect_match(warn, paste("tone has 16 values, more than the 12 colours of this plot, so each word",
                             "tone takes a shade of its second syllable's colour. For an easier read,",
                             "use the By-first-tone or By-Tone plot under Graph options, or pick fewer",
                             "tones in Tones in the plot."), fixed = TRUE)
    expect_no_match(warn, "continuous", fixed = TRUE)
    tc_vis_same(p, tc_code(output$r_code_output))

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

    # A Tone variable that does not split: no such choice, all in one, its
    # 16 tones along a gradient
    session$setInputs(tone_var = "tone_one")
    expect_no_match(tc_html(output$vis_facet_ui), "first_tone", fixed = TRUE)
    p <- current_plot()
    expect_identical(rlang::as_label(p$mapping$colour), "tone_one")
    expect_false(".first" %in% names(p$data))
    warn <- gsub("\\s+", " ", gsub("<[^>]+>", "", tc_html(output$vis_tone_warning)))
    expect_match(warn, "so the colours follow a gradient and tones next to each other look alike",
                 fixed = TRUE)
    expect_no_match(warn, "By-first-tone", fixed = TRUE)
    expect_no_match(warn, "continuous", fixed = TRUE)
    b <- ggplot2::ggplot_build(p)$data[[length(p$layers)]]
    expect_identical(unique(b$colour[as.character(p$data$tone_one) == "X9"]),
                     unname(env$tone_gradient_cols(paste0("X", 1:16))["X9"]))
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
  # Each time the tone menu is drawn
  n_menu <- 0
  menu_of <- env$pred_tone_menu
  env$pred_tone_menu <- function(...) { n_menu <<- n_menu + 1; menu_of(...) }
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
    # The box's first value, as it is drawn, does not draw the menu again
    # (picks made meanwhile would be lost)
    n0 <- n_menu
    session$setInputs(gamm_first_panels = FALSE)
    tc_html(output$gamm_plot_options)
    expect_identical(n_menu, n0)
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
    n0 <- n_menu
    session$setInputs(gca_first_panels = FALSE)
    tc_html(output$gca_plot_tones_ui)
    expect_identical(n_menu, n0)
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

test_that("combo_end_labels() moves labels apart, tied ends in the order of the key", {
  env <- tc_app_env()
  d <- data.frame(time = rep(c(0, 1), 3), f0_predicted = c(100, 150, 100, 150, 100, 200), se = 0,
                  tone = rep(c("A1", "A2", "A3"), each = 2), stringsAsFactors = FALSE)
  d$.first <- factor("A")
  d$.last  <- factor(rep(c("1", "2", "3"), each = 2))
  at <- c(A1 = 0.2, A2 = 0.25, A3 = 0.3)
  e <- env$combo_end_labels(d, at, function(x) format(x, nsmall = 2))
  expect_identical(e$label, c("0.20", "0.25", "0.30"))
  expect_identical(e$time, c(1, 1, 1))
  # A gap of 6 (0.06 of the range, 100 to 200), the first tone of the key on
  # top, and the labels centred on the ends
  expect_equal(e$y[1] - e$y[2], 6)
  expect_equal(mean(e$y), mean(c(150, 150, 200)))
  expect_gte(e$y[3] - e$y[1], 6)
  # Curves with no duration, or no panel, get no label
  d$.first[d$tone == "A3"] <- NA
  expect_identical(nrow(env$combo_end_labels(d, at[1:2], format)), 2L)
  expect_null(env$combo_end_labels(d, c(B1 = 1), format))
})

test_that("GAMM's By-first-tone plot gives each curve's duration at its end, as its R code does", {
  skip_if_not_installed("mgcv")
  env <- tc_app_env("gamm_ui.R")
  d <- tc_data()
  # Each token's duration, longer when the second syllable is T4
  set.seed(9)
  toks <- unique(d$token)
  tok_dur <- stats::setNames(round(stats::runif(length(toks), 0.18, 0.22), 3), toks)
  d$dur <- unname(tok_dur[d$token]) + ifelse(grepl("T4$", d$tone), 0.1, 0)
  t4 <- paste0("T", 1:4)
  rv <- function(x = NULL) shiny::reactiveVal(x)
  gamm <- tc_bind(env, "gamm_ui", dataset = rv(d), normalised_data = rv(), gamm_pred_data = rv(),
                  curated_data = NULL, cluster_data = NULL, curated_norm_data = NULL)
  shiny::testServer(gamm, {
    session$setInputs(gamm_token_var = "token", gamm_time_var = "time", gamm_speaker_var = "speaker",
                      gamm_tone_var = "tone", gamm_f0_var = "f0", gamm_item_var = "item",
                      gamm_dur_var = "dur", gamm_dur_by_tone = TRUE, gamm_k = "4", gamm_bs = "tp",
                      gamm_smooth_type = "separate", gamm_rs_type = "none",
                      gamm_ri_speaker = TRUE, gamm_ri_item = FALSE, gamm_ar1 = FALSE)
    suppressWarnings(suppressMessages(session$setInputs(gamm_button = 1)))
    pd <- gamm_plot_data()
    at <- attr(pd, "duration_at")
    expect_length(at, 16)
    # The box is offered with duration x tone too
    expect_match(tc_html(output$gamm_plot_options), "By-first-tone plot:", fixed = TRUE)
    session$setInputs(gamm_first_panels = TRUE)
    p <- gamm_prediction_plot(pd, gamm_fit_obj(), first = gamm_first_on(pd))
    # The panel titles are the first tones only
    expect_identical(tc_panels(p, ".first"), paste(t4, "+ \u2026"))
    b <- ggplot2::ggplot_build(p)
    i <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomText"), TRUE))
    expect_length(i, 1)
    lab <- b$data[[i]]
    # One label per curve, its duration, at the curve's end, in its colour
    expect_identical(nrow(lab), 16L)
    combos <- env$tone_combos(levels(factor(pd$tone)))
    end <- pd[pd$time == max(pd$time), ]
    want <- data.frame(PANEL = match(combos$first[match(end$tone, combos$tone)], t4),
                       label = gamm_sig3(at[as.character(end$tone)]),
                       colour = unname(env$combo_tone_cols(t4)[combos$last[match(end$tone, combos$tone)]]))
    key <- function(x) x[order(x$PANEL, x$label, x$colour), c("PANEL", "label", "colour")]
    got <- data.frame(PANEL = as.integer(lab$PANEL), label = lab$label, colour = lab$colour)
    expect_equal(key(got), key(want), ignore_attr = TRUE)
    expect_true(all(lab$x == max(pd$time)))
    # Within a panel, no two labels closer than the gap
    step <- 0.06 * diff(range(c(pd$f0_predicted - 1.96 * pd$se, pd$f0_predicted + 1.96 * pd$se)))
    gaps <- unlist(lapply(split(lab$y, lab$PANEL), function(y) diff(sort(y))))
    expect_true(all(gaps >= step - 1e-8))
    # Room on the right for the labels, and the plot's height as without
    expect_gt(b$layout$panel_params[[1]]$x.range[2], max(pd$time) + 0.15 * diff(range(pd$time)))
    expect_identical(gamm_plot_height(pd), 800)
    expect_identical(gamm_dur_caption_text(pd, gamm_fit_obj()),
                     "Each curve is drawn at its word tone's own median duration (dur), given at its end.")

    # The R code draws the same labels, from newdat's curves
    session$setInputs(gamm_show_code = 1)
    code <- tc_code(output$gamm_r_code)
    expect_true(any(grepl("geom_text(data = ends, aes(label = label)", code, fixed = TRUE)))
    run <- tc_run_env()
    run$newdat <- data.frame(tone = factor(as.character(pd$tone), levels = names(at)),
                             time_norm = pd$time, fit = pd$f0_predicted, se = pd$se,
                             dur = as.numeric(at[as.character(pd$tone)]))
    from <- grep("^first_of <- ", code)
    to   <- from - 1 + grep('theme(legend.position = "bottom"', code[from:length(code)], fixed = TRUE)[1]
    rp <- eval(parse(text = code[from:to], encoding = "UTF-8"), run)
    rb <- ggplot2::ggplot_build(rp)
    rl <- rb$data[[which(vapply(rp$layers, function(l) inherits(l$geom, "GeomText"), TRUE))]]
    pos <- function(x) x[order(as.integer(x$PANEL), x$y), c("x", "y", "label", "colour")]
    expect_equal(pos(rl), pos(lab), ignore_attr = TRUE)
    # Without duration x tone, no labels in the code
    session$setInputs(gamm_first_panels = FALSE)
    expect_false(any(grepl("geom_text(data = ends", tc_code(output$gamm_r_code), fixed = TRUE)))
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
    # With a line type for each tone: one per last tone, as for its colour
    b  <- ggplot2::ggplot_build(gca_build_plot(pdat, NULL, "syllable_tone", "f0", overlay = FALSE,
                                               first = TRUE, types = TRUE))$data
    ln <- unique(b[[length(b)]][c("colour", "linetype")])
    expect_identical(nrow(ln), 3L)
    expect_setequal(as.character(ln$linetype), env$pred_line_types[1:3])
  })
})

test_that("Summarise shows one first tone at a time, coloured by the second syllable", {
  env <- tc_app_env(c("summarise_ui.R", "summarise_plot.R"), pkgs = "shiny")
  env$showNotification <- function(...) invisible(NULL)
  n_menu <- 0
  env$selectizeInput <- function(...) { n_menu <<- n_menu + 1; shiny::selectizeInput(...) }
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
    # The radio's first value, as it is drawn, does not draw the menu again
    n0 <- n_menu
    session$setInputs(sum_plot_by = "pick")
    tc_html(output$sum_word_pick)
    expect_identical(n_menu, n0)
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

# Whole words as tokens, with a label per syllable (Normalise's
# syllable_tone, T1T4_1 and T1T4_2) on syllable_tseq: four word tones, two
# speakers, three of each, 8 frames per syllable.
tc_mixed <- function() {
  set.seed(5)
  shape <- list(T1 = function(t) 200 + 0 * t, T2 = function(t) 150 + 60 * t,
                T4 = function(t) 210 - 90 * t)
  g <- expand.grid(speaker = c("S1", "S2"), word = c("T1T4", "T2T1", "T1T1", "T2T4"),
                   rep = 1:3, stringsAsFactors = FALSE)
  d <- do.call(rbind, lapply(seq_len(nrow(g)), function(k) {
    tn <- regmatches(g$word[k], gregexpr("T[0-9]", g$word[k]))[[1]]
    do.call(rbind, lapply(1:2, function(i) {
      t <- seq(0, 1, length.out = 8)
      data.frame(speaker = g$speaker[k], token = sprintf("w%02d", k), item = g$word[k],
                 tone = g$word[k], time = (i - 1) * 0.2 + t * 0.2,
                 f0 = shape[[tn[i]]](t) + stats::rnorm(8, sd = 2),
                 syllable_start = (i - 1) * 0.2, syllable_end = i * 0.2, syllable_i = i,
                 stringsAsFactors = FALSE)
    }))
  }))
  suppressMessages(shinytone::normalise_time_landmarks(d, "time", "syllable", f0 = "f0",
                                                       token = "token", tone = "tone"))
}

# Predicted curves of four word tones in sequence on 0 to 2, each label
# fitted on its own syllable's stretch
tc_spans <- function() {
  labs <- paste0(rep(c("T1T4", "T1T2", "T2T4", "T2T1"), each = 2), "_", 1:2)
  pdat <- do.call(rbind, lapply(labs, function(l)
    data.frame(time = seq(0, 2, length.out = 21), f0_predicted = 100 + seq_len(21),
               se = 1, tone = l, stringsAsFactors = FALSE)))
  attr(pdat, "word_spans") <- TRUE
  attr(pdat, "time_axis") <- "sequential"
  attr(pdat, "n_segments") <- 2L
  one <- grepl("_1$", labs)
  attr(pdat, "time_coverage") <- data.frame(tone = labs, t_first = ifelse(one, 0, 1),
                                            t_last = ifelse(one, 1, 2), stringsAsFactors = FALSE)
  pdat
}

test_that("whole words with a label per syllable are marked, and their curves cut", {
  env <- tc_app_env(pkgs = c("shiny", "ggplot2", "shinytone"))
  d <- tc_mixed()
  pd <- data.frame(time = 0, f0_predicted = 0, se = 0, tone = "T1T4_1")
  # On syllable_tseq each label's rows fill its syllable's stretch
  m <- env$fit_word_marks(pd, d, "syllable_tseq", "token", "syllable_tone", sequential = TRUE)
  expect_true(attr(m, "word_spans"))
  expect_false(attr(m, "word_tones"))
  # with the data's labels, so that Summarise finds a syllable with no curve
  expect_setequal(attr(m, "word_labels"), unique(d$syllable_tone))
  expect_identical(attr(m, "word_col"), "syllable_tone")
  # On the labels' own syllable_t01 each curve is its syllable, on 0 to 1
  m <- env$fit_word_marks(pd, d, "syllable_t01", "token", "syllable_tone")
  expect_false(attr(m, "word_spans"))
  expect_true(attr(m, "word_tones"))
  # A word's own label is not a label per syllable
  expect_false(attr(env$fit_word_marks(pd, d, "syllable_tseq", "token", "tone", TRUE), "word_spans"))

  # Each curve from its first time to its last, to a grid step (0.1)
  sp  <- tc_spans()
  cut <- env$cut_word_spans(sp)
  r <- tapply(cut$time, cut$tone, range)
  expect_equal(r[["T1T4_1"]], c(0, 1.1))
  expect_equal(r[["T1T4_2"]], c(0.9, 2))
  expect_identical(attr(cut, "n_segments"), 2L)
  expect_identical(attr(cut, "time_coverage"), attr(sp, "time_coverage"))
  # Unmarked, or with no coverage: as it is
  attr(sp, "word_spans") <- FALSE
  expect_identical(env$cut_word_spans(sp), sp)
  attr(sp, "word_spans") <- TRUE; attr(sp, "time_coverage") <- NULL
  expect_identical(env$cut_word_spans(sp), sp)

  # The menu lists word tones, a colour each, which their syllables share
  lv <- levels(factor(tc_spans()$tone, levels = unique(tc_spans()$tone)))
  v  <- env$pred_tone_view(lv, c("T2T1", "T1T4"), spans = TRUE)
  expect_identical(v$shown, c("T1T4_1", "T1T4_2", "T2T1_1", "T2T1_2"))
  expect_identical(v$pos, c(1L, 1L, 4L, 4L))
  ui <- paste(as.character(env$pred_tone_menu("x", tc_spans())), collapse = " ")
  expect_match(ui, "Word tones in the plot", fixed = TRUE)
  expect_match(ui, "All 4 word tones", fixed = TRUE)
  # Past the palette, a colour each still, up to the cap
  many <- paste0(rep(sprintf("W%02d", 1:10), each = 2), "_", 1:2)
  expect_identical(env$pred_tone_max(env$pred_tone_keys(many, TRUE), spans = TRUE), env$pred_tone_cap)
  v <- env$pred_tone_view(many, c("W09", "W02"), spans = TRUE)
  expect_identical(v$pos, c(1L, 1L, 2L, 2L))

  # Durations: one label per word tone, at its last syllable's end
  d2 <- env$combo_columns(env$cut_word_spans(tc_spans()), env$tone_combos(lv, word = TRUE), "tone")
  at <- c(T1T4_1 = 0.18, T1T4_2 = 0.2, T1T2_1 = 0.3, T1T2_2 = 0.3,
          T2T4_1 = 0.2, T2T4_2 = 0.2, T2T1_1 = 0.1, T2T1_2 = 0.25)
  e <- env$combo_end_labels(d2, at, function(x) format(x, nsmall = 2), spans = TRUE)
  expect_identical(nrow(e), 4L)
  expect_setequal(e$label, c("0.18 + 0.20", "0.30", "0.20", "0.10 + 0.25"))
  expect_true(all(e$time == 2))
  expect_false(".place" %in% names(e))
})

test_that("GAMM and GCA draw a word tone's syllables in one colour, one after the other", {
  env <- tc_app_env(c("gca_ui.R", "gamm_ui.R"))
  rv <- function(x = NULL) shiny::reactiveVal(x)
  sp <- tc_spans()
  words <- c("T1T4", "T1T2", "T2T4", "T2T1")
  gamm <- tc_bind(env, "gamm_ui", dataset = rv(), normalised_data = rv(), gamm_pred_data = rv(),
                  curated_data = NULL, cluster_data = NULL, curated_norm_data = NULL)
  shiny::testServer(gamm, {
    session$setInputs(gamm_tone_var = "syllable_tone", gamm_time_var = "syllable_tseq",
                      gamm_f0_var = "f0")
    p <- gamm_prediction_plot(sp, NULL)
    expect_identical(tc_limits(p), words)
    expect_lte(max(p$data$time[p$data$tone == "T1T4_1"]), 1.1)
    expect_gte(min(p$data$time[p$data$tone == "T1T4_2"]), 0.9)
    # Picked: the halves of each word tone in its colour
    p <- gamm_prediction_plot(sp, NULL, types = TRUE, show = c("T2T1", "T1T4"))
    b <- ggplot2::ggplot_build(p)
    ln <- b$data[[which(vapply(p$layers, function(l) inherits(l$geom, "GeomLine"), TRUE))]]
    expect_identical(length(unique(ln$group)), 4L)
    expect_setequal(unique(ln$colour), env$pred_tone_colours[c(1, 4)])
    expect_identical(tc_limits(p), c("T1T4", "T2T1"))
    # By first tone: one panel each, no column per syllable
    session$setInputs(gamm_first_panels = TRUE)
    p <- gamm_prediction_plot(sp, NULL, first = TRUE)
    lay <- ggplot2::ggplot_build(p)$layout$layout
    expect_identical(as.character(lay$.first), paste(c("T1", "T2"), "+ \u2026"))
    expect_false(".place" %in% names(lay))
    expect_identical(tc_limits(p), c("T1", "T2", "T4"))
    expect_lte(max(p$data$time[p$data$tone == "T1T4_1"]), 1.1)
    expect_identical(gamm_plot_height(sp), 200 + 300 * 1)
  })
  gca <- tc_bind(env, "gca_ui", dataset = rv(), normalised_data = rv(), gca_pred_data = rv(),
                 curated_data = NULL, cluster_data = NULL, curated_norm_data = NULL)
  shiny::testServer(gca, {
    p <- gca_build_plot(sp, NULL, "syllable_tone", "f0", overlay = FALSE, show = c("T2T1", "T1T4"))
    expect_identical(tc_limits(p), c("T1T4", "T2T1"))
    expect_lte(max(p$data$time[p$data$tone == "T1T4_1"]), 1.1)
    session$setInputs(gca_first_panels = TRUE)
    p <- gca_build_plot(sp, NULL, "syllable_tone", "f0", overlay = FALSE, first = TRUE)
    expect_false(".place" %in% names(ggplot2::ggplot_build(p)$layout$layout))
    expect_identical(gca_plot_height(sp), 150 + 280 * 1)
  })
})

test_that("GAMM's R code cuts the curves of whole words with a label per syllable, as the app", {
  skip_if_not_installed("mgcv")
  env <- tc_app_env("gamm_ui.R", pkgs = c("shiny", "ggplot2", "shinytone"))
  d <- tc_mixed()
  rv <- function(x = NULL) shiny::reactiveVal(x)
  gamm <- tc_bind(env, "gamm_ui", dataset = rv(d), normalised_data = rv(), gamm_pred_data = rv(),
                  curated_data = NULL, cluster_data = NULL, curated_norm_data = NULL)
  shiny::testServer(gamm, {
    session$setInputs(gamm_token_var = "token", gamm_time_var = "syllable_tseq",
                      gamm_speaker_var = "speaker", gamm_tone_var = "syllable_tone",
                      gamm_f0_var = "f0", gamm_item_var = "item", gamm_dur_var = "none",
                      gamm_k = "4", gamm_bs = "tp", gamm_smooth_type = "separate",
                      gamm_rs_type = "none", gamm_ri_speaker = TRUE, gamm_ri_item = FALSE,
                      gamm_ar1 = FALSE)
    suppressWarnings(suppressMessages(session$setInputs(gamm_button = 1)))
    pd <- gamm_plot_data()
    expect_true(attr(pd, "word_spans"))
    expect_match(tc_html(output$gamm_plot_options), "Word tones in the plot", fixed = TRUE)
    expect_match(tc_html(output$gamm_plot_options), "By-first-tone plot:", fixed = TRUE)
    session$setInputs(gamm_plot_tones = c("T1T4", "T2T1"), gamm_show_code = 1)
    code <- tc_code(output$gamm_r_code)
    expect_true(any(grepl("colour = word_tone, fill = word_tone, group = syllable_tone",
                          code, fixed = TRUE)))
    expect_true(any(grepl('tone_cols <- c("T1T4" = "', code, fixed = TRUE)))
    # The code's cut, on the app's uncut curves, keeps the rows the app keeps
    run <- new.env()
    run$dat <- data.frame(time_norm = d$syllable_tseq, syllable_tone = d$syllable_tone)
    run$newdat <- data.frame(time_norm = pd$time, syllable_tone = pd$tone)
    from <- grep("^t_first   <- ", code); to <- grep("newdat\\$time_norm <= t_last", code)
    eval(parse(text = code[from:to]), run)
    app <- env$cut_word_spans(pd)
    expect_identical(paste(run$newdat$syllable_tone, run$newdat$time_norm),
                     paste(app$tone, app$time))
    # By first tone: one panel per first tone
    session$setInputs(gamm_first_panels = TRUE)
    code <- tc_code(output$gamm_r_code)
    expect_true(any(grepl("facet_wrap(~ first_tone", code, fixed = TRUE)))
    expect_false(any(grepl("facet_grid", code, fixed = TRUE)))
    expect_false(any(grepl("word_tone", code, fixed = TRUE)))
  })
})

test_that("labels per syllable that each span the axis are not cut; end labels skip NA, near ties", {
  env <- tc_app_env(pkgs = c("shiny", "ggplot2", "shinytone"))
  d <- tc_mixed()
  # A vowel tier on frames 3 to 6 of each syllable: whole words hold two
  # vowels, each with 0 to 1 of its own on vowel_t01
  fr <- stats::ave(d$time, d$token, d$syllable_i, FUN = seq_along)
  d$vowel_i <- ifelse(fr >= 3 & fr <= 6, d$syllable_i, NA)
  d$vowel_start <- d$vowel_end <- NA
  d$vowel_t01 <- stats::ave(ifelse(is.na(d$vowel_i), NA, fr), d$token, d$syllable_i,
                            FUN = function(x) (x - min(x, na.rm = TRUE)) / 3)
  pd <- data.frame(time = 0, f0_predicted = 0, se = 0, tone = "T1T4_1")
  m <- env$fit_word_marks(pd, d, "vowel_t01", "token", "syllable_tone")
  expect_false(attr(m, "word_spans"))
  # Every label over the whole axis (as the fit's time_coverage gives it)
  attr(pd, "time_coverage") <- data.frame(tone = c("T1T4_1", "T1T4_2"), t_first = 0, t_last = c(1, 0.98))
  expect_true(env$covers_whole_axis(pd))
  expect_false(attr(env$fit_word_marks(pd, d, "syllable_tseq", "token", "syllable_tone", TRUE),
                    "word_spans"))
  attr(pd, "time_coverage") <- data.frame(tone = c("T1T4_1", "T1T4_2"), t_first = c(0, 1), t_last = c(1, 2))
  expect_false(env$covers_whole_axis(pd))
  expect_true(attr(env$fit_word_marks(pd, d, "syllable_tseq", "token", "syllable_tone", TRUE),
                   "word_spans"))

  # End labels: a curve with no values or no duration gets none. Ends 5
  # apart (the gap is 0.06 of the bands' 108 Hz, 6.48) keep the order of their
  # curves, though the key has A1 first; tied ends take the key's order,
  # the first at the top.
  e <- data.frame(time = rep(c(0, 1), 4), f0_predicted = c(100, 100, 100, 105, 100, 110, NA, NA),
                  se = 25, tone = rep(c("A1", "A2", "A3", "A4"), each = 2), stringsAsFactors = FALSE)
  e$.first <- factor("A"); e$.last <- factor(rep(c("1", "2", "3", "4"), each = 2))
  at <- c(A1 = 0.1, A2 = 0.2, A3 = 0.3, A4 = 0.4)
  out <- env$combo_end_labels(e, at, format)
  expect_identical(out$label[order(out$y)], c("0.1", "0.2", "0.3"))
  expect_true(all(diff(sort(out$y)) >= 0.06 * (10 + 2 * 1.96 * 25) - 1e-9))
  expect_null(env$combo_end_labels(e[e$tone == "A4", ], at, format))
  out <- env$combo_end_labels(e, c(A1 = NA, A2 = 0.2, A3 = 0.3), format)
  expect_identical(sort(out$label), c("0.2", "0.3"))
  tie <- e[e$tone %in% c("A1", "A2"), ]
  tie$f0_predicted[tie$tone == "A2"] <- c(100, 100.5)
  out <- env$combo_end_labels(tie, at, format)
  expect_identical(out$label[order(-out$y)], c("0.1", "0.2"))
  # The room on the right grows with the label and the number of panels
  expect_gt(env$combo_end_room("0.180 + 0.204", 2), env$combo_end_room("0.180", 2))
  expect_gt(env$combo_end_room("0.180", 3), env$combo_end_room("0.180", 2))
  expect_gte(env$combo_end_room("0.180", 2), 0.17)
})

test_that("Duration x tone on whole words with a label per syllable: each syllable's duration", {
  skip_if_not_installed("mgcv")
  env <- tc_app_env("gamm_ui.R", pkgs = c("shiny", "ggplot2", "shinytone"))
  d <- tc_mixed()
  set.seed(8)
  toks <- unique(d$token)
  d$word_dur <- unname(stats::setNames(round(stats::runif(length(toks), 0.35, 0.45), 3), toks)[d$token])
  rv <- function(x = NULL) shiny::reactiveVal(x)
  gamm <- tc_bind(env, "gamm_ui", dataset = rv(d), normalised_data = rv(), gamm_pred_data = rv(),
                  curated_data = NULL, cluster_data = NULL, curated_norm_data = NULL)
  shiny::testServer(gamm, {
    session$setInputs(gamm_token_var = "token", gamm_time_var = "syllable_tseq",
                      gamm_speaker_var = "speaker", gamm_tone_var = "syllable_tone",
                      gamm_f0_var = "f0", gamm_item_var = "item", gamm_dur_var = "word_dur",
                      gamm_dur_by_tone = TRUE, gamm_k = "4", gamm_bs = "tp",
                      gamm_smooth_type = "separate", gamm_rs_type = "none",
                      gamm_ri_speaker = TRUE, gamm_ri_item = FALSE, gamm_ar1 = FALSE)
    suppressWarnings(suppressMessages(session$setInputs(gamm_button = 1)))
    pd <- gamm_plot_data()
    at <- attr(pd, "duration_at")
    # Every label has a duration, the second syllables too, and a curve
    expect_length(at, 8)
    expect_true(all(is.finite(at)))
    expect_false(anyNA(pd$f0_predicted))
    # One word duration, so one value per word tone in the key
    p <- gamm_prediction_plot(pd, gamm_fit_obj())
    expect_false(any(grepl("NA|\\+", tc_limits(p))))
    session$setInputs(gamm_first_panels = TRUE)
    p <- gamm_prediction_plot(pd, gamm_fit_obj(), first = gamm_first_on(pd))
    b <- ggplot2::ggplot_build(p)
    txt <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomText"), TRUE))
    lab <- b$data[[txt[length(txt)]]]
    expect_identical(nrow(lab), 4L)
    expect_true(all(abs(lab$x - 2) < 0.02))
    # The R code: the same labels, and the whole grid again after the plot
    session$setInputs(gamm_show_code = 1)
    code <- tc_code(output$gamm_r_code)
    restore <- grep("^newdat <- newdat_all$", code)
    expect_length(restore, 1)
    expect_true(all(grep("lpmatrix|^nd <- newdat", code) > restore))
    run <- tc_run_env()
    run$dat <- data.frame(time_norm = d$syllable_tseq, syllable_tone = d$syllable_tone)
    run$newdat <- data.frame(syllable_tone = factor(as.character(pd$tone), levels = names(at)),
                             time_norm = pd$time, fit = pd$f0_predicted, se = pd$se,
                             word_dur = as.numeric(at[as.character(pd$tone)]))
    from <- grep("^t_first   <- ", code)
    to   <- from - 1 + grep('theme(legend.position = "bottom"', code[from:length(code)], fixed = TRUE)[1]
    rp <- eval(parse(text = code[from:to], encoding = "UTF-8"), run)
    rt <- which(vapply(rp$layers, function(l) inherits(l$geom, "GeomText"), TRUE))
    rl <- ggplot2::ggplot_build(rp)$data[[rt[length(rt)]]]
    pos <- function(x) x[order(as.integer(x$PANEL), x$y), c("x", "y", "label", "colour")]
    expect_equal(pos(rl), pos(lab), ignore_attr = TRUE)
  })
})


test_that("Visualise's Tones in the plot shows the tones picked, each in a colour of its own", {
  env <- tc_app_env("visualise_ui.R")
  d <- tc_data()
  d$type <- ifelse(d$item == "w1", "lexical", "sandhi")
  d$tone4 <- substr(d$tone, 1, 2)
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  utils::write.csv(d, f, row.names = FALSE)
  d <- shinytone::read_csv_utf8(f, stringsAsFactors = FALSE, na.strings = c("NA", "--undefined--"))
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(d),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = sub("\\.csv$", "", f), x_var = "time", y_var = "f0",
                      tone_var = "tone", speaker_var = "speaker", plot_facet = "none",
                      plot_button = 1, show_code_button = 1)
    menu <- tc_html(output$vis_tones_ui)
    expect_match(menu, "Tones in the plot", fixed = TRUE)
    # No cap: every tone can be picked, and no note on one
    expect_match(menu, '"maxItems":16', fixed = TRUE)
    expect_no_match(menu, "Up to", fixed = TRUE)
    expect_match(menu, "All 16 tones. Pick some to show only those.", fixed = TRUE)
    warn <- gsub("\\s+", " ", gsub("<[^>]+>", "", tc_html(output$vis_tone_warning)))
    expect_match(warn, "or pick fewer tones in Tones in the plot.", fixed = TRUE)
    # Three picked of 16: only those, in the first three colours, and no box
    session$setInputs(vis_tones = c("T3T1", "T1T2", "T4T4"))
    p <- current_plot()
    expect_identical(tc_limits(p), c("T1T2", "T3T1", "T4T4"))
    expect_setequal(as.character(unique(p$data$tone)), c("T1T2", "T3T1", "T4T4"))
    b <- ggplot2::ggplot_build(p)$data[[1]]
    expect_identical(unique(b$colour[as.character(p$data$tone) == "T3T1"]), vis_tone_palette[2])
    expect_length(output$vis_tone_warning$html, 0)
    code <- tc_code(output$r_code_output)
    expect_true(any(grepl('dat <- dat[dat$tone %in% c("T1T2", "T3T1", "T4T4"), ]', code, fixed = TRUE)))
    tc_vis_same(p, code)
    # By-Tone: a panel per tone picked, and the plot as wide as three
    session$setInputs(plot_facet = "tone")
    expect_identical(tc_panels(current_plot(), "tone"), c("T1T2", "T3T1", "T4T4"))
    expect_identical(plot_width(), 700)
    tc_vis_same(current_plot(), tc_code(output$r_code_output))
    # By-first-tone: the panels of the first tones picked
    session$setInputs(plot_facet = "first_tone")
    p <- current_plot()
    expect_identical(tc_panels(p, ".first"), paste(c("T1", "T3", "T4"), "+ \u2026"))
    expect_identical(c(plot_width(), plot_height()), c(1160, 550))
    code <- tc_code(output$r_code_output)
    expect_true(any(grepl("facet_wrap(~ first_tone, ncol = 3)", code, fixed = TRUE)))
    tc_vis_same(p, code)

    # Four tones in all: a tone picked keeps the colour of its place
    session$setInputs(tone_var = "tone4", plot_facet = "none", vis_tones = c("T4", "T2"))
    p <- current_plot()
    b <- ggplot2::ggplot_build(p)$data[[1]]
    expect_identical(unique(b$colour[as.character(p$data$tone4) == "T4"]), vis_tone_palette[4])
    expect_identical(unique(b$colour[as.character(p$data$tone4) == "T2"]), vis_tone_palette[2])
    tc_vis_same(p, tc_code(output$r_code_output))
    # Picks that name no tone of the variable: every tone, as before
    session$setInputs(vis_tones = c("T1T2", "T3T1"))
    expect_identical(tc_limits(current_plot()), paste0("T", 1:4))
    # A continuous column picked as Tone: no menu
    session$setInputs(tone_var = "f0")
    expect_length(output$vis_tones_ui$html, 0)
  })
})

test_that("Visualise's Compare by colours each tone's panel by a column, as its R code does", {
  env <- tc_app_env("visualise_ui.R")
  d <- tc_data()
  d$type <- ifelse(d$item == "w1", "lexical", "sandhi")
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  utils::write.csv(d, f, row.names = FALSE)
  d <- shinytone::read_csv_utf8(f, stringsAsFactors = FALSE, na.strings = c("NA", "--undefined--"))
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(d),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = sub("\\.csv$", "", f), x_var = "time", y_var = "f0",
                      tone_var = "tone", speaker_var = "speaker", plot_facet = "none",
                      plot_button = 1, show_code_button = 1)
    # The columns of 2 to 8 values other than X, Y and Tone: not token (64
    # values) or time (10)
    cmp <- tc_html(output$vis_compare_ui)
    for (v in c("speaker", "item", "type")) expect_match(cmp, sprintf('value="%s"', v), fixed = TRUE)
    for (v in c("token", "time", "f0", "tone")) expect_no_match(cmp, sprintf('value="%s"', v), fixed = TRUE)
    session$setInputs(vis_compare_by = "type", vis_tones = c("T2T3", "T3T3"))
    # The radio offers the layouts with a panel per tone, and By-Tone is drawn
    radio <- tc_html(output$vis_facet_ui)
    expect_no_match(radio, 'value="none"', fixed = TRUE)
    expect_no_match(radio, 'value="first_tone"', fixed = TRUE)
    expect_match(radio, "Compare by colours the contours by <code>type</code>, so each tone",
                 fixed = TRUE)
    p <- current_plot()
    expect_identical(tc_panels(p, "tone"), c("T2T3", "T3T3"))
    expect_identical(tc_limits(p), c("lexical", "sandhi"))
    expect_identical(p$labels$colour, "type")
    expect_length(output$vis_tone_warning$html, 0)
    b <- ggplot2::ggplot_build(p)$data[[1]]
    sandhi <- unique(b$colour[as.character(p$data$type) == "sandhi"])
    expect_identical(sandhi, env$combo_tone_colours[2])
    code <- tc_code(output$r_code_output)
    expect_true(any(grepl('dat$type <- factor(dat$type, levels = c("lexical", "sandhi"))', code, fixed = TRUE)))
    expect_true(any(grepl("facet_wrap(~ tone)", code, fixed = TRUE)))
    tc_vis_same(p, code)
    # By speaker and tone, still coloured by type
    session$setInputs(plot_facet = "speaker_tone")
    p <- current_plot()
    expect_identical(tc_limits(p), c("lexical", "sandhi"))
    tc_vis_same(p, tc_code(output$r_code_output))
    # A value keeps its colour whatever the tones picked
    session$setInputs(vis_tones = "T1T1", plot_facet = "tone")
    b <- ggplot2::ggplot_build(current_plot())$data[[1]]
    expect_identical(unique(b$colour[as.character(current_plot()$data$type) == "sandhi"]), sandhi)
    # Compare by the Tone variable itself: off, and every layout is back
    session$setInputs(tone_var = "type", vis_tones = character(0))
    expect_null(vis_compare_col())
    expect_match(tc_html(output$vis_facet_ui), 'value="none"', fixed = TRUE)
  })
  # No column of 2 to 8 values: a note, no menu
  d2 <- d[, c("token", "time", "f0", "tone")]
  d2$tone <- paste0(d2$tone, "_", d2$token)
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(d2),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = "x", x_var = "time", y_var = "f0", tone_var = "tone",
                      speaker_var = "token", plot_facet = "none", plot_button = 1)
    expect_match(tc_html(output$vis_compare_ui), "No other column has 2 to 8 values.", fixed = TRUE)
    expect_no_match(tc_html(output$vis_compare_ui), "<select", fixed = TRUE)
  })
})

test_that("Visualise's picks of word tones on syllable_tseq: both syllables, as the R code", {
  env <- tc_app_env("visualise_ui.R", pkgs = c("shiny", "ggplot2", "shinytone"))
  d <- tc_mixed()
  d$type <- ifelse(as.integer(sub("w", "", d$token)) %% 2 == 0, "a", "b")
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  utils::write.csv(d, f, row.names = FALSE)
  d <- shinytone::read_csv_utf8(f, stringsAsFactors = FALSE, na.strings = c("NA", "--undefined--"))
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(d),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = sub("\\.csv$", "", f), x_var = "time", y_var = "f0",
                      tone_var = "syllable_tone", speaker_var = "speaker", plot_facet = "none",
                      plot_button = 1, show_code_button = 1, vis_align_by = "syllable",
                      vis_align_layout = "sequential")
    expect_match(tc_html(output$vis_tones_ui), "Word tones in the plot", fixed = TRUE)
    session$setInputs(vis_tones = c("T2T4", "T1T4"))
    p <- current_plot()
    expect_identical(tc_limits(p), c("T1T4_1", "T1T4_2", "T2T4_1", "T2T4_2"))
    # Eight labels in all: each keeps the colour of its place
    lv <- shinytone::sort_tones(d$syllable_tone)
    b <- ggplot2::ggplot_build(p)$data[[3]]
    expect_identical(unique(b$colour[as.character(p$data$syllable_tone) == "T2T4_2"]),
                     vis_tone_palette[match("T2T4_2", lv)])
    code <- tc_code(output$r_code_output)
    expect_true(any(grepl("# Only the word tones picked in Word tones in the plot", code, fixed = TRUE)))
    expect_true(any(grepl("geom_vline(xintercept = 1:1", code, fixed = TRUE)))
    tc_vis_same(p, code)
    # The picked tones by type, and By-first-tone with the picks
    session$setInputs(vis_compare_by = "type")
    tc_vis_same(current_plot(), tc_code(output$r_code_output))
    session$setInputs(vis_compare_by = "__none__", plot_facet = "first_tone")
    p <- current_plot()
    expect_identical(tc_panels(p, ".first"), paste(c("T1", "T2"), "+ \u2026"))
    tc_vis_same(p, tc_code(output$r_code_output))
  })
})

test_that("Visualise's picks and Compare by: blank labels, a grp column, a redrawn panel", {
  env <- tc_app_env("visualise_ui.R", pkgs = c("shiny", "ggplot2", "shinytone"))
  n_menu <- 0
  menu_of <- env$tone_pick_menu
  env$tone_pick_menu <- function(...) { n_menu <<- n_menu + 1; menu_of(...) }
  d <- tc_mixed()
  tok <- as.integer(sub("w", "", d$token))
  d$grp  <- ifelse(tok %% 2 == 0, "control", "patient")
  d$cond <- ifelse(tok %% 3 == 0, "", ifelse(tok %% 3 == 1, "x", "y"))
  # Pause rows: a blank Tone, outside every syllable
  pause <- d[d$syllable_i == 1 & !duplicated(d$token), ]
  pause$time <- pause$time - 0.05
  pause[, c("syllable_start", "syllable_end", "syllable_i", "syllable_t01", "syllable_tseq",
            "syllable_tbound")] <- NA
  pause$tone <- ""
  d <- rbind(pause, d)
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  utils::write.csv(d, f, row.names = FALSE)
  d <- shinytone::read_csv_utf8(f, stringsAsFactors = FALSE, na.strings = c("NA", "--undefined--"))
  norm <- shiny::reactiveVal(NULL)
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(d),
                 normalised_data = norm, curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = sub("\\.csv$", "", f), x_var = "time", y_var = "f0",
                      tone_var = "tone", speaker_var = "speaker", plot_facet = "none",
                      plot_button = 1, show_code_button = 1, vis_align_by = "syllable",
                      vis_align_layout = "sequential")
    # The blank label is no choice; the pause rows are not on the axis, so
    # a tone picked keeps the colour it has without picks
    expect_match(tc_html(output$vis_tones_ui), "All 4 tones.", fixed = TRUE)
    b0 <- ggplot2::ggplot_build(current_plot())$data[[3]]
    t14 <- unique(b0$colour[as.character(current_plot()$data$tone) == "T1T4"])
    session$setInputs(vis_tones = c("T1T4", "T2T4"))
    p <- current_plot()
    b <- ggplot2::ggplot_build(p)$data[[3]]
    expect_identical(unique(b$colour[as.character(p$data$tone) == "T1T4"]), t14)
    tc_vis_same(p, tc_code(output$r_code_output))
    # Compare by a column named grp on the aligned axis: the R code's line
    # groups take another name, and draw the app's lines
    session$setInputs(vis_compare_by = "grp")
    p <- current_plot()
    code <- tc_code(output$r_code_output)
    expect_true(any(grepl("dat$grp2 <- paste(dat$token, dat$syllable_i)", code, fixed = TRUE)))
    rp <- tc_vis_same(p, code)
    expect_identical(length(unique(ggplot2::ggplot_build(rp)$data[[2]]$group)),
                     length(unique(ggplot2::ggplot_build(p)$data[[2]]$group)))
    # Compare by a column with blank cells: they are no value, grey in both,
    # and the R code parses
    session$setInputs(vis_compare_by = "cond")
    p <- current_plot()
    expect_identical(tc_limits(p), c("x", "y", NA))
    tc_vis_same(p, tc_code(output$r_code_output))
    # The side panel drawn again (here by Normalise): the menus are drawn
    # with it, with the picks made since
    n0 <- n_menu
    norm(d)
    session$flushReact()
    expect_match(tc_html(output$ui_visualise), "Normalised data", fixed = TRUE)
    menu <- tc_html(output$vis_tones_ui)
    expect_gt(n_menu, n0)
    expect_match(menu, '<option value="T1T4" selected>', fixed = TRUE)
    expect_match(tc_html(output$vis_compare_ui), '<option value="cond" selected>', fixed = TRUE)
  })
})

test_that("Visualise's picks: the menu's cap, a menu gone, and the speakers of the tones shown", {
  env <- tc_app_env("visualise_ui.R")
  # Word tones of two syllables and of one, with blank labels: the cap is
  # the menu's, and every pick is drawn
  w2 <- c("T1T4", "T2T1", "T3T2", "T4T3"); w1 <- c("T1", "T2", "T3", "T4")
  labs <- c(paste0(rep(w2, each = 2), "_", 1:2), paste0(w1, "_1"), "")
  d <- data.frame(token = rep(seq_along(labs), each = 5), time = rep(1:5, length(labs)),
                  f0 = 100 + seq_len(5 * length(labs)), speaker = "S1",
                  tone = rep(labs, each = 5),
                  syllable_i = rep(c(rep(1:2, 4), rep(1, 4), NA), each = 5),
                  stringsAsFactors = FALSE)
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(d),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = "x", x_var = "time", y_var = "f0", tone_var = "tone",
                      speaker_var = "speaker", plot_facet = "none", plot_button = 1)
    expect_true(env$word_tone_labels(vis_dataset(), "tone"))
    expect_match(tc_html(output$vis_tones_ui), '"maxItems":8', fixed = TRUE)
    session$setInputs(vis_tones = c(w2, w1))
    expect_setequal(vis_tone_view()$shown, labs[nzchar(labs)])
  })
  # A pick left from another Tone variable, with no menu now: every row
  d <- tc_data(tones = paste0("T", 1:4))
  d$one <- ifelse(d$tone == "T1", "T1", NA)
  d$dialect <- ifelse(d$speaker == "S1", "A", "B")
  d$tone_d <- ifelse(d$dialect == "A", d$tone, paste0(d$tone, "b"))
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(d),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = "x", x_var = "time", y_var = "f0", tone_var = "tone",
                      speaker_var = "speaker", plot_facet = "none", plot_button = 1,
                      vis_tones = c("T1", "T2"))
    expect_identical(nrow(current_plot()$data), nrow(d) %/% 2L)
    session$setInputs(tone_var = "one")
    expect_length(output$vis_tones_ui$html, 0)
    expect_null(vis_tone_view()$pos)
    expect_identical(nrow(current_plot()$data), nrow(d))
    # By-Speaker by-Tone: as tall as the speakers of the tones picked
    session$setInputs(tone_var = "tone_d", plot_facet = "speaker_tone", vis_tones = character(0))
    expect_identical(plot_height(), 500)
    session$setInputs(vis_tones = c("T1", "T2"))
    expect_identical(plot_height(), 400)
    expect_identical(plot_width(), 600)
  })
})

test_that("Visualise keeps its tier, layout, plot and R code when the side panel is drawn again", {
  env <- tc_app_env("visualise_ui.R", pkgs = c("shiny", "ggplot2", "shinytone"))
  d <- tc_mixed()
  norm <- shiny::reactiveVal(NULL)
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(d),
                 normalised_data = norm, curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = "x", x_var = "time", y_var = "f0", tone_var = "syllable_tone",
                      speaker_var = "speaker", plot_facet = "tone", plot_button = 1,
                      show_code_button = 1, vis_align_by = "syllable", vis_align_layout = "boundary")
    lab <- current_plot()$labels$x
    norm(d)
    session$flushReact()
    panel <- tc_html(output$ui_visualise)
    expect_match(panel, '<option value="syllable" selected>', fixed = TRUE)
    expect_match(panel, 'value="boundary" checked', fixed = TRUE)
    # The panel's new buttons send 0: the plot stays, the R code stays shown
    session$setInputs(plot_button = 0, show_code_button = 0)
    expect_identical(current_plot()$labels$x, lab)
    expect_match(tc_html(output$r_code_output), "R Code", fixed = TRUE)
    # A click on the new Show R code still hides it
    session$setInputs(show_code_button = 1)
    expect_error(output$r_code_output)
  })
  # Before any click: no plot, and the R code asks for one
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(d),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = "x", x_var = "time", y_var = "f0", tone_var = "syllable_tone",
                      speaker_var = "speaker", plot_facet = "none", plot_button = 0,
                      show_code_button = 1)
    expect_error(current_plot())
    expect_match(tc_html(output$r_code_output), "first to generate the plot", fixed = TRUE)
  })
})

test_that("Visualise's tone menu does not sort a column of many values, and reads word tones once", {
  env <- tc_app_env("visualise_ui.R", pkgs = c("shiny", "ggplot2", "shinytone"))
  n_big <- 0; n_word <- 0
  sort_of <- shinytone::sort_tones; word_of <- env$word_tone_labels
  env$sort_tones <- function(x, ...) { if (length(unique(x)) > 500) n_big <<- n_big + 1; sort_of(x, ...) }
  env$word_tone_labels <- function(...) { n_word <<- n_word + 1; word_of(...) }
  d <- tc_data()
  d$rowid <- seq_len(nrow(d))
  expect_gt(nrow(d), 500)
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(d),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = "x", x_var = "time", y_var = "f0", tone_var = "tone",
                      speaker_var = "speaker", plot_facet = "none", plot_button = 1,
                      show_code_button = 1)
    n_word <<- 0
    session$setInputs(tone_var = "rowid")
    expect_length(output$vis_tones_ui$html, 0)
    output$vis_tone_warning; output$vis_facet_ui; output$r_code_output; current_plot()
    expect_identical(n_big, 0)
    expect_lte(n_word, 1)
  })
})

test_that("GAMM and GCA's tone menu counts every label, as their plots do", {
  env <- tc_app_env()
  labs <- c("", "T1T4_1", "T1T4_2", "T2T1_1", "T2T1_2", "T3T2_1", "T3T2_2", "T1_1", "T2_1")
  pd <- data.frame(tone = labs, stringsAsFactors = FALSE)
  attr(pd, "word_tones") <- TRUE
  menu <- paste(as.character(env$pred_tone_menu("gamm_plot_tones", pd)), collapse = " ")
  n_max <- env$pred_tone_max(env$pred_tone_keys(labs, TRUE))
  expect_match(menu, sprintf('"maxItems":%d', n_max), fixed = TRUE)
  picks <- c("T1T4", "T2T1", "T3T2", "T1", "T2")[seq_len(n_max)]
  expect_length(unique(sub("_[0-9]+$", "", env$pred_tone_view(labs, picks, word = TRUE)$shown)), n_max)
})

test_that("Visualise keeps the gap-kept layout over a redraw on a tier without <tier>_i", {
  env <- tc_app_env("visualise_ui.R", pkgs = c("shiny", "ggplot2", "shinytone"))
  pending <- NULL
  env$updateRadioButtons <- function(session, inputId, ...) { pending <<- list(...)$selected; invisible() }
  d <- tc_mixed(); d$word_start <- 0; d$word_end <- 0.4
  norm <- shiny::reactiveVal(NULL)
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(d),
                 normalised_data = norm, curated_norm_data = NULL)
  shiny::testServer(srv, {
    apply <- function() if (!is.null(pending)) {
      v <- pending; pending <<- NULL; session$setInputs(vis_align_layout = v)
    }
    session$setInputs(dataset_name = "x", x_var = "time", y_var = "f0", tone_var = "syllable_tone",
                      speaker_var = "speaker", plot_facet = "none", plot_button = 1,
                      vis_align_by = "syllable", vis_align_layout = "sequential")
    session$setInputs(vis_align_layout = "boundary")
    session$setInputs(vis_align_by = "word"); apply()
    expect_identical(input$vis_align_layout, "overlay")
    norm(d); session$flushReact()                 # a Normalise run while on word
    expect_match(tc_html(output$ui_visualise), 'value="overlay" checked', fixed = TRUE)
    session$setInputs(plot_button = 0)
    session$setInputs(vis_align_by = "syllable"); apply()
    expect_identical(input$vis_align_layout, "boundary")
    expect_match(current_plot()$labels$x, "gap kept", fixed = TRUE)
  })
})

test_that("Visualise's plot is drawn by clicks only, not by a redrawn button's 0", {
  env <- tc_app_env("visualise_ui.R", pkgs = c("shiny", "ggplot2", "shinytone"))
  n_plot <- 0
  theme_of <- env$cjk_family_theme
  env$cjk_family_theme <- function(...) { n_plot <<- n_plot + 1; theme_of(...) }
  d <- tc_data(tones = paste0("T", 1:4))
  norm <- shiny::reactiveVal(NULL)
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(d),
                 normalised_data = norm, curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = "x", x_var = "time", y_var = "f0", tone_var = "tone",
                      speaker_var = "speaker", plot_facet = "none", plot_button = 1)
    current_plot(); expect_identical(n_plot, 1)
    norm(d); session$flushReact()
    session$setInputs(plot_button = 0)
    current_plot(); expect_identical(n_plot, 1)
    session$setInputs(plot_button = 1)            # a click on the new button
    current_plot(); expect_identical(n_plot, 2)
  })
})

test_that("Visualise's Compare by needs a Tone variable of labels, and no word tones are sought in many values", {
  env <- tc_app_env("visualise_ui.R", pkgs = c("shiny", "ggplot2", "shinytone"))
  n_combo <- 0
  combos_of <- env$tone_combos
  env$tone_combos <- function(...) { n_combo <<- n_combo + 1; combos_of(...) }
  d <- tc_data()
  d$type <- rep(c("a", "b"), length.out = nrow(d))
  d$rowid <- seq_len(nrow(d))
  expect_gt(nrow(d), 500)
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(d),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = "x", x_var = "time", y_var = "f0", tone_var = "tone",
                      speaker_var = "speaker", plot_facet = "none", plot_button = 1,
                      vis_compare_by = "type")
    expect_identical(vis_facet_mode(), "tone")
    # f0 as Tone: continuous, so no Compare by, and the box above the plot
    session$setInputs(tone_var = "f0")
    expect_null(vis_compare_col())
    expect_identical(vis_facet_mode(), "none")
    expect_match(tc_html(output$vis_compare_ui), "needs a Tone category variable", fixed = TRUE)
    expect_match(tc_html(output$vis_tone_warning), "continuous variable", fixed = TRUE)
    # Back to tone: the pick is still there
    session$setInputs(tone_var = "tone")
    expect_identical(vis_compare_col(), "type")
    # A column of more than 500 values: no scan for word tones
    n_combo <<- 0
    session$setInputs(tone_var = "rowid", vis_compare_by = "__none__")
    output$vis_facet_ui
    expect_identical(n_combo, 0)
  })
})

# All 16 word tones of four tones, whole words with syllable landmarks, and
# Normalise's syllable_tone (T1T4_1)
tc_mixed16 <- function(words = tc_words) {
  set.seed(6)
  shape <- list(T1 = function(t) 200 + 0 * t, T2 = function(t) 150 + 60 * t,
                T3 = function(t) 160 - 40 * t + 50 * t^2, T4 = function(t) 210 - 90 * t)
  g <- expand.grid(speaker = c("S1", "S2"), word = words, rep = 1:2, stringsAsFactors = FALSE)
  d <- do.call(rbind, lapply(seq_len(nrow(g)), function(k) {
    tn <- regmatches(g$word[k], gregexpr("T[0-9]", g$word[k]))[[1]]
    do.call(rbind, lapply(1:2, function(i) {
      t <- seq(0, 1, length.out = 6)
      data.frame(speaker = g$speaker[k], token = sprintf("w%03d", k), tone = g$word[k],
                 time = (i - 1) * 0.2 + t * 0.2, f0 = shape[[tn[i]]](t) + stats::rnorm(6, sd = 2),
                 syllable_start = (i - 1) * 0.2, syllable_end = i * 0.2, syllable_i = i,
                 stringsAsFactors = FALSE)
    }))
  }))
  suppressMessages(shinytone::normalise_time_landmarks(d, "time", "syllable", f0 = "f0",
                                                       token = "token", tone = "tone"))
}
tc_note <- function(x) trimws(gsub("\\s+", " ", gsub("<[^>]+>", "", tc_html(x))))
tc_vis_csv <- function(d) {
  f <- tempfile(fileext = ".csv")
  utils::write.csv(d, f, row.names = FALSE)
  list(f = f, d = shinytone::read_csv_utf8(f, stringsAsFactors = FALSE,
                                            na.strings = c("NA", "--undefined--")))
}

test_that("the colours past 12: shades of a colour, a gradient, and their R code", {
  env <- tc_app_env()
  # Shades: dark to light, in the colour's hue
  sh <- env$tone_shades("#D55E00", 4)
  lum <- grDevices::convertColor(t(grDevices::col2rgb(sh)) / 255, from = "sRGB", to = "Luv")[, 1]
  expect_length(sh, 4)
  expect_true(all(diff(lum) > 8))
  cb <- env$tone_combos(tc_words)
  cols <- env$combo_shade_cols(cb, cb$tone, cb$tone)
  expect_identical(names(cols), tc_words)
  expect_length(unique(cols), 16)
  # The same shade for the same first tone, the same hue for the same last
  base <- env$combo_tone_cols(paste0("T", 1:4))
  expect_identical(unname(cols[c("T1T4", "T2T4", "T3T4", "T4T4")]), env$tone_shades(base[["T4"]], 4))
  # Past 6 first tones, no shades
  w7 <- as.vector(outer(paste0("T", 1:7), paste0("T", 1:2), paste0))
  cb7 <- env$tone_combos(w7)
  expect_null(env$combo_shade_cols(cb7, cb7$tone, cb7$tone))
  # A gradient: one colour each, in order
  g <- env$tone_gradient_cols(paste0("T", 1:20))
  expect_identical(names(g), paste0("T", 1:20))
  expect_length(unique(g), 20)
  expect_true(all(grepl("^#[0-9A-F]{6}$", g)))
  # As R code, four to a line, that parses back to the same colours
  code <- env$named_cols_code("tone_cols", g)
  expect_length(strsplit(code, "\n")[[1]], 5)
  run <- new.env(); eval(parse(text = code), run)
  expect_identical(run$tone_cols, g)
})

test_that("Visualise colours more than 12 tones: each syllable in its own tone's colour, as its R code does", {
  env <- tc_app_env("visualise_ui.R", pkgs = c("shiny", "ggplot2", "shinytone"))
  x <- tc_vis_csv(tc_mixed16())
  on.exit(unlink(x$f))
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(x$d),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  own <- function(p) {
    b <- ggplot2::ggplot_build(p)$data[[length(p$layers)]]
    tapply(b$colour, as.character(p$data$.syl), function(v) paste(unique(v), collapse = " "))
  }
  want <- env$syllable_tone_cols(paste0("T", 1:4), 2, "syllable")
  shiny::testServer(srv, {
    session$setInputs(dataset_name = sub("\\.csv$", "", x$f), x_var = "time", y_var = "f0",
                      tone_var = "syllable_tone", speaker_var = "speaker", plot_facet = "none",
                      plot_button = 1, show_code_button = 1, vis_align_by = "syllable",
                      vis_align_layout = "sequential")
    # Normalise's word tones: 32 labels, 16 word tones. Each syllable takes
    # its own tone's colour, darker in the first syllable
    p <- current_plot()
    expect_identical(vis_colour_plan()$kind, "syllables")
    expect_identical(rlang::as_label(p$mapping$colour), ".syl")
    expect_identical(p$labels$colour, "syllable_tone,\ntone of each syllable")
    expect_identical(tc_limits(p), names(want))
    expect_identical(as.list(own(p)), as.list(want[sort(names(want))]))
    # T1T4: T1's dark green, then T4's light vermillion
    k <- as.character(p$data$syllable_tone) == "T1T4_1"
    expect_identical(unique(as.character(p$data$.syl[k])), "T1, syllable 1")
    k <- as.character(p$data$syllable_tone) == "T1T4_2"
    expect_identical(unique(as.character(p$data$.syl[k])), "T4, syllable 2")
    # The second syllable lighter, in the same hue
    L <- grDevices::convertColor(t(grDevices::col2rgb(want)) / 255, from = "sRGB", to = "Luv")[, 1]
    expect_true(all(L[c(2, 4, 6, 8)] > L[c(1, 3, 5, 7)] + 15))
    expect_match(tc_note(output$vis_tone_warning),
                 paste("syllable_tone has 32 values in 16 word tones, more than the 12 colours of this",
                       "plot, so each syllable takes the colour of its own tone, darker in the first",
                       "syllable. To tell the word tones apart, use the By-first-tone or By-Tone plot",
                       "under Graph options, or pick fewer tones in Word tones in the plot."), fixed = TRUE)
    code <- tc_code(output$r_code_output)
    expect_true(any(grepl('own_of <- c("T1T1_1" = "T1, syllable 1"', code, fixed = TRUE)))
    expect_true(any(grepl("dat$own_tone <- factor(unname(own_of[as.character(dat$syllable_tone)]), levels = names(tone_cols))",
                          code, fixed = TRUE)))
    expect_true(any(grepl('color = "syllable_tone,\\ntone of each syllable"', code, fixed = TRUE)))
    tc_vis_same(p, code)
    # A panel per tone: no box
    session$setInputs(plot_facet = "tone")
    expect_length(output$vis_tone_warning$html, 0)
    tc_vis_same(current_plot(), tc_code(output$r_code_output))
    # Seven word tones picked: the same colours, the keys drawn only, and
    # no box (14 labels, past 12, but the box is for every tone)
    session$setInputs(plot_facet = "none",
                      vis_tones = c("T1T1", "T1T2", "T1T3", "T1T4", "T2T1", "T2T2", "T2T3"))
    p <- current_plot()
    expect_identical(vis_colour_plan()$kind, "syllables")
    expect_identical(as.list(own(p)), as.list(want[sort(unique(as.character(p$data$.syl)))]))
    expect_false(any(grepl("^T[34], syllable 1$", tc_limits(p))))
    tc_vis_same(p, tc_code(output$r_code_output))
    # Three picked, six labels: still the same colours
    session$setInputs(vis_tones = c("T1T2", "T3T4", "T4T1"))
    p <- current_plot()
    expect_identical(vis_colour_plan()$kind, "syllables")
    expect_identical(as.list(own(p)), as.list(want[sort(unique(as.character(p$data$.syl)))]))
    expect_length(output$vis_tone_warning$html, 0)
    tc_vis_same(p, tc_code(output$r_code_output))
    # The plain word tones (tone), aligned by syllable: the place from
    # syllable_i, in the code too
    session$setInputs(tone_var = "tone", vis_tones = character(0))
    p <- current_plot()
    expect_identical(vis_colour_plan()$kind, "syllables")
    expect_identical(as.list(own(p)), as.list(want[sort(names(want))]))
    code <- tc_code(output$r_code_output)
    expect_true(any(grepl("own_of[paste(dat$tone, dat$syllable_i)]", code, fixed = TRUE)))
    tc_vis_same(p, code)
    # 14 picked: the colours of the plot with every tone, and the box
    session$setInputs(vis_tones = tc_words[1:14])
    p <- current_plot()
    expect_identical(as.list(own(p)), as.list(want[sort(unique(as.character(p$data$.syl)))]))
    expect_match(tc_note(output$vis_tone_warning),
                 "The 14 tones picked are more than the 12 colours of this plot, so each syllable takes",
                 fixed = TRUE)
    tc_vis_same(p, tc_code(output$r_code_output))
    # Not aligned: no syllable is known, so each word tone takes a shade of
    # its second syllable's colour, with the legend as a table
    session$setInputs(vis_tones = character(0), vis_align_by = "__none__")
    p <- current_plot()
    plan <- vis_colour_plan()
    expect_identical(plan$kind, "shades")
    expect_identical(plan$grid, 4L)
    expect_identical(p$labels$colour, "tone\ncolour by second syllable\nshade by first syllable")
    b <- ggplot2::ggplot_build(p)$data[[length(p$layers)]]
    cs <- env$combo_shade_cols(env$tone_combos(tc_words), tc_words, tc_words)
    expect_identical(unique(b$colour[as.character(p$data$tone) == "T3T2"]), unname(cs["T3T2"]))
    code <- tc_code(output$r_code_output)
    expect_true(any(code == "  guides(color = guide_legend(ncol = 4, byrow = TRUE, override.aes = list(alpha = 1))) +"))
    tc_vis_same(p, code)
  })
})

test_that("Visualise colours more than 12 tones: a gradient, the palette past a blank, one colour", {
  env <- tc_app_env("visualise_ui.R", pkgs = c("shiny", "ggplot2", "shinytone"))
  d <- tc_data(tones = paste0("T", 1:20), n_item = 1)
  d$tone12 <- ifelse(d$tone %in% paste0("T", 1:12), d$tone, "")
  d$code <- as.integer(factor(d$token))
  d$tone45 <- paste0("T", (seq_len(nrow(d)) %% 45) + 1)
  x <- tc_vis_csv(d)
  on.exit(unlink(x$f))
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(x$d),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = sub("\\.csv$", "", x$f), x_var = "time", y_var = "f0",
                      tone_var = "tone", speaker_var = "speaker", plot_facet = "none",
                      plot_button = 1, show_code_button = 1)
    # 20 tones that do not split: a gradient in tone order
    p <- current_plot()
    expect_identical(vis_colour_plan()$kind, "gradient")
    expect_identical(tc_limits(p), paste0("T", 1:20))
    b <- ggplot2::ggplot_build(p)$data[[length(p$layers)]]
    g <- env$tone_gradient_cols(paste0("T", 1:20))
    expect_identical(unique(b$colour[as.character(p$data$tone) == "T7"]), unname(g["T7"]))
    expect_identical(tc_note(output$vis_tone_warning),
                     paste("tone has 20 values, more than the 12 colours of this plot, so the colours",
                           "follow a gradient and tones next to each other look alike. For an easier",
                           "read, use the By-Tone plot under Graph options, or pick fewer tones in",
                           "Tones in the plot."))
    tc_vis_same(p, tc_code(output$r_code_output))
    # 12 tones and blank labels: a colour each, blank rows grey, no box
    session$setInputs(tone_var = "tone12")
    p <- current_plot()
    expect_identical(vis_colour_plan()$kind, "keys")
    expect_identical(tc_limits(p), paste0("T", 1:12))
    b <- ggplot2::ggplot_build(p)$data[[length(p$layers)]]
    expect_identical(unique(b$colour[as.character(p$data$tone12) == ""]), "grey80")
    expect_identical(unique(b$colour[as.character(p$data$tone12) == "T12"]), vis_tone_palette[12])
    expect_length(output$vis_tone_warning$html, 0)
    tc_vis_same(p, tc_code(output$r_code_output))
    # Numbers, more than 12: one colour, a continuous column
    session$setInputs(tone_var = "code")
    expect_null(current_plot()$mapping$colour)
    expect_match(tc_note(output$vis_tone_warning), "It looks like a continuous variable", fixed = TRUE)
    # 45 labels, more than a legend holds: one colour
    session$setInputs(tone_var = "tone45")
    expect_null(current_plot()$mapping$colour)
    expect_identical(tc_note(output$vis_tone_warning),
                     paste("tone45 has 45 values, too many to tell apart in colour, so the contours are",
                           "in one colour. For an easier read, use the By-Tone plot under Graph",
                           "options, or pick fewer tones in Tones in the plot."))
    tc_vis_same(current_plot(), tc_code(output$r_code_output))
    # 20 of them picked: a gradient over the picks
    session$setInputs(vis_tones = paste0("T", 1:20))
    expect_identical(vis_colour_plan()$kind, "gradient")
    expect_match(tc_note(output$vis_tone_warning), "The 20 tones picked are more than", fixed = TRUE)
    tc_vis_same(current_plot(), tc_code(output$r_code_output))
  })
})

test_that("past 12: picks keep their colours, codes picked are labels, shades stay apart", {
  env <- tc_app_env()
  # Shades: T1 to T4 keep their By-first-tone colours; T5, a blue like T2,
  # and T0, an orange like T4, take another hue; no grey is left
  for (lv in list(paste0("T", 1:5), paste0("T", 0:4), paste0("T", 1:6))) {
    b <- env$combo_shade_bases(lv)
    expect_identical(b[paste0("T", 1:4)], env$combo_tone_cols(lv)[paste0("T", 1:4)])
    h <- env$tone_hue_chroma(b)[, "h"]
    g <- outer(h, h, function(x, y) abs((x - y + 180) %% 360 - 180)); diag(g) <- NA
    expect_gte(min(g, na.rm = TRUE), 30)
  }
  expect_gte(min(env$tone_hue_chroma(env$combo_shade_bases(paste0("T", 0:11)))[, "C"]), 20)
  # Dark shades keep their hue
  hc <- env$tone_hue_chroma(env$tone_shades("#E69F00", 6))
  expect_lt(max(abs((hc[, "h"] - env$tone_hue_chroma("#E69F00")[1, "h"] + 180) %% 360 - 180)), 3)
})

test_that("Visualise past 12: picks keep the colours of every tone, codes picked take colours", {
  env <- tc_app_env("visualise_ui.R", pkgs = c("shiny", "ggplot2", "shinytone"))
  d <- tc_data(tones = paste0("T", 1:12), n_item = 1)
  d$tone[d$token %in% unique(d$token)[1:2]] <- ""
  d$code <- match(d$tone, paste0("T", 1:12)) + 10L
  d$code[is.na(d$code)] <- 99L
  d$code16 <- (seq_len(nrow(d)) %/% 10) %% 16 + 11L
  x <- tc_vis_csv(d)
  on.exit(unlink(x$f))
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(x$d),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  col_of <- function(p, tv, v) {
    b <- ggplot2::ggplot_build(p)$data[[length(p$layers)]]
    unique(b$colour[as.character(p$data[[tv]]) == v])
  }
  shiny::testServer(srv, {
    session$setInputs(dataset_name = sub("\\.csv$", "", x$f), x_var = "time", y_var = "f0",
                      tone_var = "tone", speaker_var = "speaker", plot_facet = "none",
                      plot_button = 1, show_code_button = 1)
    # 12 tones and a blank label: picks keep each tone's colour
    expect_identical(col_of(current_plot(), "tone", "T6"), vis_tone_palette[6])
    session$setInputs(vis_tones = paste0("T", 5:8))
    p <- current_plot()
    expect_identical(vis_colour_plan()$kind, "keys")
    expect_identical(col_of(p, "tone", "T6"), vis_tone_palette[6])
    expect_identical(tc_limits(p), paste0("T", 5:8))
    tc_vis_same(p, tc_code(output$r_code_output))
    # Codes of a number column: 13 picked take a gradient, and the box
    # counts the picks
    session$setInputs(tone_var = "code16", vis_tones = as.character(11:23))
    p <- current_plot()
    expect_identical(vis_colour_plan()$kind, "gradient")
    expect_length(unique(ggplot2::ggplot_build(p)$data[[1]]$colour), 13)
    expect_match(tc_note(output$vis_tone_warning),
                 "The 13 tones picked are more than the 12 colours of this plot, so the colours follow a gradient",
                 fixed = TRUE)
    tc_vis_same(p, tc_code(output$r_code_output))
    # With none picked, the column's own count
    session$setInputs(vis_tones = character(0))
    expect_match(tc_note(output$vis_tone_warning), "code16 has 16 values", fixed = TRUE)
  })
})

test_that("Visualise past 12: Normalise's word tones picked keep their colours, blanks light grey, the legend room", {
  env <- tc_app_env("visualise_ui.R", pkgs = c("shiny", "ggplot2", "shinytone"))
  d <- tc_mixed16(tc_words[1:7])
  d$long <- paste0(c("yinping", "yangping", "shangsheng", "qusheng")[match(substr(d$tone, 2, 2), 1:4)], "-",
                   c("yinping", "yangping", "shangsheng", "qusheng")[match(substr(d$tone, 4, 4), 1:4)])
  x <- tc_vis_csv(d)
  on.exit(unlink(x$f))
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(x$d),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = sub("\\.csv$", "", x$f), x_var = "time", y_var = "f0",
                      tone_var = "syllable_tone", speaker_var = "speaker", plot_facet = "none",
                      plot_button = 1, show_code_button = 1, vis_align_by = "syllable",
                      vis_align_layout = "sequential")
    # Seven word tones, 14 labels: each syllable in its own tone's colour
    p <- current_plot()
    expect_identical(vis_colour_plan()$kind, "syllables")
    b <- ggplot2::ggplot_build(p)$data[[length(p$layers)]]
    t3 <- unique(b$colour[as.character(p$data$syllable_tone) == "T1T3_2"])
    expect_length(t3, 1)
    # Three picked: the same colours
    session$setInputs(vis_tones = c("T1T2", "T1T3", "T2T1"))
    p <- current_plot()
    expect_identical(vis_colour_plan()$kind, "syllables")
    expect_identical(p$labels$colour, "syllable_tone,\ntone of each syllable")
    b <- ggplot2::ggplot_build(p)$data[[length(p$layers)]]
    expect_identical(unique(b$colour[as.character(p$data$syllable_tone) == "T1T3_2"]), t3)
    tc_vis_same(p, tc_code(output$r_code_output))
    expect_true(any(grepl('na.value = "grey80"', tc_code(output$r_code_output), fixed = TRUE)))
  })
  # Long names in a legend of two columns, too wide for a table: the plot
  # is wider
  d <- tc_data(tones = paste0(rep(c("yinping", "yangping", "shangsheng", "qusheng"), each = 4), "-",
                              rep(c("yinping", "yangping", "shangsheng", "qusheng"), 4)), n_item = 1)
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(d),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = "x", x_var = "time", y_var = "f0", tone_var = "tone",
                      speaker_var = "speaker", plot_facet = "none", plot_button = 1)
    expect_identical(vis_colour_plan()$kind, "shades")
    expect_null(vis_colour_plan()$grid)
    expect_identical(plot_width(), 800 + 7 * nchar("shangsheng-shangsheng") + 40)
  })
})

test_that("Visualise past 500 labels: no layout of a panel each is pointed to, and why Compare by is off", {
  env <- tc_app_env("visualise_ui.R", pkgs = c("shiny", "ggplot2", "shinytone"))
  w <- apply(expand.grid(paste0("T", 1:5), paste0("T", 1:5), paste0("T", 1:5), paste0("T", 1:5)),
             1, paste0, collapse = "")
  d <- data.frame(speaker = "S1", tone = rep(w, each = 3), token = rep(seq_along(w), each = 3),
                  time = rep(c(0, 0.1, 0.2), length(w)), f0 = 100 + seq_len(3 * length(w)) %% 50,
                  type = rep(c("a", "b"), length.out = 3 * length(w)), stringsAsFactors = FALSE)
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(d),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = "x", x_var = "time", y_var = "f0", tone_var = "tone",
                      speaker_var = "speaker", plot_facet = "none", plot_button = 1)
    # 125 first tones: too many panels for the By-first-tone plot
    expect_false(is.null(vis_combo_now()))
    expect_no_match(tc_html(output$vis_facet_ui), 'value="first_tone"', fixed = TRUE)
    expect_match(tc_note(output$vis_compare_ui),
                 "Compare by draws a panel per tone, and tone has 625 values, too many for a panel each.",
                 fixed = TRUE)
    note <- tc_note(output$vis_tone_warning)
    expect_match(note, "tone has 625 values, too many to tell apart in colour, so the contours are in one colour.",
                 fixed = TRUE)
    expect_no_match(note, "By-Tone", fixed = TRUE)
    expect_no_match(note, "By-first-tone", fixed = TRUE)
  })
  # 25 first tones (three syllables, T1 to T5): offered, and named in the
  # note with the By-Tone plot
  w3 <- apply(expand.grid(paste0("T", 1:5), paste0("T", 1:5), paste0("T", 1:5)), 1, paste0, collapse = "")
  d3 <- d[d$token <= 3 * 125, ]
  d3$tone <- rep(w3, each = 3)[seq_len(nrow(d3))]
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(d3),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = "x", x_var = "time", y_var = "f0", tone_var = "tone",
                      speaker_var = "speaker", plot_facet = "none", plot_button = 1)
    expect_match(tc_html(output$vis_facet_ui), 'value="first_tone"', fixed = TRUE)
    expect_match(tc_note(output$vis_tone_warning), "use the By-first-tone or By-Tone plot under Graph options",
                 fixed = TRUE)
  })
})

test_that("Visualise past 12: the legend fits a short plot, the By-first-tone plot draws no tone light grey", {
  env <- tc_app_env("visualise_ui.R", pkgs = c("shiny", "ggplot2", "shinytone"))
  expect_identical(round(env$tone_hue_chroma(env$tone_shades("#009E73", 3))[, "C"] * 0 +
                         grDevices::convertColor(t(grDevices::col2rgb(env$tone_shades("#009E73", 3))) / 255,
                                                 from = "sRGB", to = "Luv")[, 1]), c(40, 58, 76))
  # 14 of the 15 word tones of 3 first and 5 last tones: not a table
  d <- tc_data(tones = as.vector(outer(paste0("T", 1:3), paste0("T", 1:5), paste0))[-1], n_item = 1)
  d$tone[d$token %in% unique(d$token)[1:2]] <- NA
  d$speaker <- "S1"
  x <- tc_vis_csv(d)
  on.exit(unlink(x$f))
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(x$d),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = sub("\\.csv$", "", x$f), x_var = "time", y_var = "f0",
                      tone_var = "tone", speaker_var = "speaker", plot_facet = "speaker_tone",
                      plot_button = 1, show_code_button = 1)
    # 14 shades and an NA entry, one speaker (400 px): two columns
    expect_identical(vis_colour_plan()$kind, "shades")
    expect_null(vis_colour_plan()$grid)
    expect_identical(plot_height(), 400)
    expect_identical(vis_plan_ncol(vis_colour_plan()), 2L)
    expect_true(any(grepl("guide_legend(ncol = 2,", tc_code(output$r_code_output), fixed = TRUE)))
    # A title of two lines (each syllable's tone) or three (shades) takes
    # the room of an entry or two: 13 keys and 12 keys then take two columns
    keys <- function(n) stats::setNames(rep("#000000", n), paste0("k", seq_len(n)))
    expect_identical(vis_plan_ncol(list(kind = "keys", cols = keys(14))), 1L)
    expect_identical(vis_plan_ncol(list(kind = "syllables", cols = keys(13))), 1L)
    expect_identical(vis_plan_ncol(list(kind = "syllables", cols = keys(14))), 2L)
    expect_identical(vis_plan_ncol(list(kind = "shades", cols = keys(12))), 1L)
    expect_identical(vis_plan_ncol(list(kind = "shades", cols = keys(13))), 2L)
    # All in one (600 px): one column of 14 and NA
    session$setInputs(plot_facet = "none")
    expect_identical(vis_plan_ncol(vis_colour_plan()), 1L)
    # The By-first-tone plot: rows with no tone light grey, as in its R code
    session$setInputs(plot_facet = "first_tone")
    p <- current_plot()
    b <- ggplot2::ggplot_build(p)$data[[length(p$layers)]]
    expect_identical(unique(b$colour[is.na(p$data$.last)]), "grey80")
    expect_true(any(grepl('na.value = "grey80"', tc_code(output$r_code_output), fixed = TRUE)))
    tc_vis_same(p, tc_code(output$r_code_output))
  })
})

test_that("Visualise's By-first-tone plot counts the panel of rows with no tone in its size", {
  env <- tc_app_env("visualise_ui.R", pkgs = c("shiny", "ggplot2", "shinytone"))
  d <- tc_data(tones = tc_words, n_spk = 1, n_item = 1)
  d$tone[d$token == d$token[1]] <- NA
  x <- tc_vis_csv(d)
  on.exit(unlink(x$f))
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(x$d),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = sub("\\.csv$", "", x$f), x_var = "time", y_var = "f0",
                      tone_var = "tone", speaker_var = "speaker", plot_facet = "first_tone",
                      plot_button = 1, show_code_button = 1)
    p <- current_plot()
    # Four first tones and the NA panel: five panels in a grid sized for five
    expect_identical(vis_n_first(vis_combo_now()), 5L)
    g <- env$combo_grid(5)
    expect_identical(plot_height(), 200 + 350 * g[2])
    lay <- ggplot2::ggplot_build(p)$layout$layout
    expect_identical(nrow(lay), 5L)
    expect_identical(max(lay$ROW), as.integer(g[2]))
    expect_true(any(grepl(sprintf("facet_wrap(~ first_tone, ncol = %d)", g[1]), tc_code(output$r_code_output), fixed = TRUE)))
    tc_vis_same(p, tc_code(output$r_code_output))
    # Picks leave the rows with no tone out: four panels
    session$setInputs(vis_tones = c("T1T2", "T2T1", "T3T3", "T4T4"))
    expect_identical(vis_n_first(vis_combo_now()), 4L)
  })
})

test_that("Visualise colours each syllable by its tone in words of three, not by parts that are not syllables", {
  env <- tc_app_env("visualise_ui.R", pkgs = c("shiny", "ggplot2", "shinytone"))
  set.seed(3)
  shape <- list(T1 = function(t) 200 + 0 * t, T2 = function(t) 150 + 60 * t,
                T3 = function(t) 160 - 40 * t + 50 * t^2)
  w3 <- apply(expand.grid(paste0("T", 1:3), paste0("T", 1:3), paste0("T", 1:3)), 1, paste0, collapse = "")
  d <- do.call(rbind, lapply(seq_along(w3), function(k) {
    tn <- regmatches(w3[k], gregexpr("T[0-9]", w3[k]))[[1]]
    do.call(rbind, lapply(1:3, function(i) {
      t <- seq(0, 1, length.out = 5)
      data.frame(speaker = "S1", token = sprintf("w%03d", k), tone = w3[k],
                 time = (i - 1) * 0.2 + t * 0.2, f0 = shape[[tn[i]]](t) + stats::rnorm(5, sd = 1),
                 syllable_start = (i - 1) * 0.2, syllable_end = i * 0.2, syllable_i = i,
                 stringsAsFactors = FALSE)
    }))
  }))
  d <- suppressMessages(shinytone::normalise_time_landmarks(d, "time", "syllable", f0 = "f0",
                                                            token = "token", tone = "tone"))
  # Parts that are not syllables: four to a word
  d$seg_i <- pmin(4L, floor(d$time %% 0.6 / 0.15) + 1L)
  d$seg_start <- (d$seg_i - 1) * 0.15 + floor(d$time / 0.6) * 0.6
  d$seg_end <- d$seg_start + 0.15
  x <- tc_vis_csv(d)
  on.exit(unlink(x$f))
  srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(x$d),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = sub("\\.csv$", "", x$f), x_var = "time", y_var = "f0",
                      tone_var = "syllable_tone", speaker_var = "speaker", plot_facet = "none",
                      plot_button = 1, show_code_button = 1, vis_align_by = "syllable",
                      vis_align_layout = "sequential")
    p <- current_plot()
    plan <- vis_colour_plan()
    expect_identical(plan$kind, "syllables")
    expect_identical(plan$n_place, 3L)
    want <- env$syllable_tone_cols(paste0("T", 1:3), 3, "syllable")
    expect_identical(tc_limits(p), names(want))
    k <- as.character(p$data$syllable_tone) == "T1T2T3_3"
    expect_identical(unique(as.character(p$data$.syl[k])), "T3, syllable 3")
    expect_match(tc_note(output$vis_tone_warning),
                 "so each syllable takes the colour of its own tone, darker in earlier syllables.",
                 fixed = TRUE)
    tc_vis_same(p, tc_code(output$r_code_output))
    # The word tones aligned by four parts to a word: a part is not a
    # syllable, so each word tone takes a colour of its own (a gradient:
    # nine first tones are too many for shades)
    session$setInputs(tone_var = "tone", vis_align_by = "seg")
    expect_identical(vis_colour_plan()$kind, "gradient")
    tc_vis_same(current_plot(), tc_code(output$r_code_output))
  })
})

test_that("Visualise does not read a word tier's parts as syllables", {
  env <- tc_app_env("visualise_ui.R", pkgs = c("shiny", "ggplot2", "shinytone"))
  # Whole-word labels aligned by a word tier of one part a token
  d <- tc_mixed16()
  rng <- tapply(d$time, d$token, range)
  d$word_start <- vapply(rng, `[`, 0, 1)[d$token]; d$word_end <- vapply(rng, `[`, 0, 2)[d$token]
  d$word_i <- 1L
  # Utterances of two words: Normalise's labels of a word tier, whose
  # place is the word's in the utterance
  set.seed(5)
  shape <- list(T1 = function(t) 200 + 0 * t, T2 = function(t) 150 + 60 * t,
                T3 = function(t) 160 - 40 * t + 50 * t^2, T4 = function(t) 210 - 90 * t)
  u <- do.call(rbind, lapply(seq_along(tc_words), function(k) {
    w <- c(tc_words[k], rev(tc_words)[k])
    do.call(rbind, lapply(1:2, function(j) {
      tn <- regmatches(w[j], gregexpr("T[0-9]", w[j]))[[1]]
      do.call(rbind, lapply(1:2, function(i) {
        t <- seq(0, 1, length.out = 4); t0 <- (j - 1) * 0.4 + (i - 1) * 0.2
        data.frame(speaker = "S1", token = sprintf("u%03d", k), tone = w[j],
                   time = t0 + t * 0.2, f0 = shape[[tn[i]]](t) + stats::rnorm(4, sd = 1),
                   word_start = (j - 1) * 0.4, word_end = j * 0.4, word_i = j,
                   stringsAsFactors = FALSE)
      }))
    }))
  }))
  u <- suppressMessages(shinytone::normalise_time_landmarks(u, "time", "word", f0 = "f0",
                                                            token = "token", tone = "tone"))
  for (case in list(list(d = d, tv = "tone", align = "word"), list(d = u, tv = "word_tone", align = "__none__"))) {
    x <- tc_vis_csv(case$d)
    srv <- tc_bind(env, "visualise_ui", dataset = shiny::reactiveVal(x$d),
                   normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
    shiny::testServer(srv, {
      session$setInputs(dataset_name = sub("\\.csv$", "", x$f), x_var = "time", y_var = "f0",
                        tone_var = case$tv, speaker_var = "speaker", plot_facet = "none",
                        plot_button = 1, show_code_button = 1, vis_align_by = case$align,
                        vis_align_layout = "sequential")
      expect_null(vis_syl_info())
      expect_false(identical(vis_colour_plan()$kind, "syllables"))
      tc_vis_same(current_plot(), tc_code(output$r_code_output))
    })
    unlink(x$f)
  }
})
