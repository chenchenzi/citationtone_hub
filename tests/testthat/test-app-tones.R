# Tone order in the app's plots, tables, menus and R code: one order
# everywhere, that of sort_tones(): Chinese tone names in traditional order,
# then natural order (T2 before T10, 35 before 214), whether number codes
# are numbers or text. Chinese characters as \u escapes, so the tests read
# the same in any locale.

mandarin <- c("\u9634\u5e73", "\u9633\u5e73", "\u4e0a\u58f0", "\u53bb\u58f0")

# global.R's definitions and the given modules, with the exports of shiny,
# ggplot2 (and `pkgs`) in reach, as in the running app. No CJK font lookup.
app_env <- function(modules = character(0), pkgs = c("shiny", "ggplot2")) {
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

# A module function bound to its extra reactives, for shiny::testServer().
bind_module <- function(env, name, ...) {
  bound <- function(input, output, session) NULL
  body(bound) <- body(env[[name]])
  environment(bound) <- list2env(list(...), parent = env)
  bound
}

# Long-format f0: speakers x tones x items x reps, 10 frames per token.
tone_data <- function(tones, n_spk = 3, n_item = 3) {
  set.seed(2)
  g <- expand.grid(speaker = paste0("S", seq_len(n_spk)), tone = tones,
                   item = paste0("w", seq_len(n_item)), rep = 1:2, stringsAsFactors = FALSE)
  do.call(rbind, lapply(seq_len(nrow(g)), function(i) {
    t <- seq(0, 0.3, length.out = 10)
    data.frame(speaker = g$speaker[i], tone = g$tone[i], item = g$item[i],
               token = paste(g$speaker[i], match(g$tone[i], tones), g$item[i], g$rep[i], sep = "_"),
               time = t, f0 = match(g$tone[i], tones) * 25 + 100 + 60 * t + stats::rnorm(10, sd = 3),
               stringsAsFactors = FALSE)
  }))
}

colour_limits <- function(p) ggplot2::ggplot_build(p)$plot$scales$get_scales("colour")$get_limits()

# The "Show R code" panel as lines of code, with the HTML entities read.
code_lines_of <- function(ui) {
  html <- paste(as.character(ui$html), collapse = "")
  code <- regmatches(html, regexpr("(?s)<code>.*</code>", html, perl = TRUE))
  code <- sub("^<code>", "", sub("</code>$", "", code))
  for (p in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&#39;", "'"),
                 c("&amp;", "&"))) code <- gsub(p[1], p[2], code, fixed = TRUE)
  strsplit(code, "\n", fixed = TRUE)[[1]]
}

# Plots of more than 8 tones repeat colours, and RColorBrewer warns that Set2
# has 8. Only that warning is muffled.
quiet_palette <- function(expr) {
  withCallingHandlers(expr, warning = function(w) {
    if (grepl("palette Set2|that many colors", conditionMessage(w))) invokeRestart("muffleWarning")
  })
}

test_that("tone_factor_code() spells out the order only when as.factor() gives another", {
  h <- app_env()
  expect_true(h$tone_needs_levels(c("T2", "T1", "T10")))
  expect_true(h$tone_needs_levels(c("2", "10", "1")))             # number codes as text
  expect_true(h$tone_needs_levels(c("55", "35", "214", "51")))
  expect_false(h$tone_needs_levels(c("T2", "T1")))
  expect_false(h$tone_needs_levels(c(2L, 10L, 1L)))               # integers: numeric order
  expect_false(h$tone_needs_levels(c(55L, 35L, 214L, 51L)))
  expect_false(h$tone_needs_levels(NULL))
  expect_false(h$tone_needs_levels(factor(rev(mandarin))))
  expect_true(h$tone_needs_levels(rev(mandarin)))
  expect_identical(h$tone_factor_code("tone", c("T1", "T2")), "dat$tone <- as.factor(dat$tone)")
  expect_identical(h$tone_factor_code("tone", c(2L, 10L, 1L)), "dat$tone <- as.factor(dat$tone)")
  expect_identical(h$tone_factor_code("tone", rev(mandarin)),
    "dat$tone <- factor(dat$tone, levels = shinytone::sort_tones(dat$tone))")
  expect_identical(h$tone_factor_code("tone", c("T10", "T2")),
    "dat$tone <- factor(dat$tone, levels = shinytone::sort_tones(dat$tone))")
  expect_identical(h$tone_factor_code("tone", rev(mandarin), ordered = TRUE, to = "tone.ord"),
    "dat$tone.ord <- ordered(dat$tone, levels = shinytone::sort_tones(dat$tone))")
  expect_identical(h$tone_factor_code("tone", NULL, ordered = TRUE, to = "tone.ord"),
                   "dat$tone.ord <- as.ordered(dat$tone)")
})

test_that("tone_choices() tags every column of a Tone menu as used as a factor", {
  h <- app_env()
  d <- data.frame(int = 1:2, num = c(1.5, 2), chr = c("a", "b"), lgl = c(TRUE, FALSE),
                  fct = factor(c("a", "b")), ord = factor(c("a", "b"), ordered = TRUE),
                  stringsAsFactors = FALSE)
  types <- sapply(d, class)
  expect_true(is.list(types))                       # ord has two classes
  got <- h$tone_choices(names(d), types)
  # The values are the column names, as the menu sends them; the labels say
  # the column is used as a factor, whatever it holds
  expect_identical(got, c("int {integer \u2192 factor}" = "int",
                          "num {numeric \u2192 factor}" = "num",
                          "chr {character \u2192 factor}" = "chr",
                          "lgl {logical \u2192 factor}" = "lgl",
                          "fct {factor}" = "fct",
                          "ord {factor}" = "ord"))
  # The arrow is one character, U+2192, not "->"
  arrow <- sub("^int \\{integer (.+) factor\\}$", "\\1", names(got)[1])
  expect_identical(utf8ToInt(arrow), 0x2192L)
  expect_false(any(grepl("->", names(got), fixed = TRUE)))

  # sapply() gives a character vector when no column has two classes
  d1 <- d[c("int", "chr", "fct")]
  expect_false(is.list(sapply(d1, class)))
  expect_identical(h$tone_choices(names(d1), sapply(d1, class)),
                   c("int {integer \u2192 factor}" = "int", "chr {character \u2192 factor}" = "chr",
                     "fct {factor}" = "fct"))
  # A column of two classes that is not a factor: its first class
  d2 <- data.frame(tone = 1:2, when = as.POSIXct(c("2024-01-01", "2024-01-02"), tz = "UTC"))
  expect_identical(names(h$tone_choices(names(d2), sapply(d2, class))),
                   c("tone {integer \u2192 factor}", "when {POSIXct \u2192 factor}"))
  # Before any data: "{NA}", with no arrow, for one placeholder or one per column
  expect_identical(h$tone_choices("No dataset available", "NA"),
                   c("No dataset available {NA}" = "No dataset available"))
  expect_identical(h$tone_choices(c("a", "b"), rep("NA", 2)), c("a {NA}" = "a", "b {NA}" = "b"))
  expect_identical(h$tone_choices(c("a", "b"), "NA"), c("a {NA}" = "a", "b {NA}" = "b"))
  expect_identical(h$tone_choices(c("a", "b"), c(NA, "integer")),
                   c("a {NA}" = "a", "b {integer \u2192 factor}" = "b"))
})

test_that("tone_choices() reads sapply()'s matrix when every column has two classes", {
  h <- app_env()
  d <- data.frame(tone = factor(c("a", "b"), ordered = TRUE),
                  when = as.POSIXct(c("2024-01-01", "2024-01-02"), tz = "UTC"))
  expect_true(is.matrix(sapply(d, class)))
  expect_identical(names(h$tone_choices(names(d), sapply(d, class))),
                   c("tone {factor}", "when {POSIXct \u2192 factor}"))
})

test_that("Visualise orders the legend and facets of Chinese tone names", {
  env <- app_env("visualise_ui.R")
  d <- tone_data(rev(mandarin), n_spk = 2, n_item = 1)
  srv <- bind_module(env, "visualise_ui", dataset = shiny::reactiveVal(d),
                     normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(x_var = "time", y_var = "f0", tone_var = "tone", speaker_var = "speaker",
                      plot_facet = "tone", plot_button = 1)
    p <- current_plot()
    expect_identical(colour_limits(p), mandarin)
    expect_identical(as.character(ggplot2::ggplot_build(p)$layout$layout$tone), mandarin)
    session$setInputs(plot_facet = "speaker_tone")
    expect_identical(colour_limits(current_plot()), mandarin)
    # Show R code reproduces the order
    session$setInputs(show_code_button = 1)
    expect_match(paste(as.character(output$r_code_output$html), collapse = ""),
                 "factor(dat$tone, levels = shinytone::sort_tones(dat$tone))",
                 fixed = TRUE)
  })
})

test_that("Visualise puts Latin labels in natural order, and its R code does too", {
  env <- app_env("visualise_ui.R")
  d <- tone_data(c("T2", "T10", "T1"), n_spk = 2, n_item = 1)
  srv <- bind_module(env, "visualise_ui", dataset = shiny::reactiveVal(d),
                     normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(x_var = "time", y_var = "f0", tone_var = "tone", speaker_var = "speaker",
                      plot_facet = "none", plot_button = 1)
    expect_identical(colour_limits(current_plot()), c("T1", "T2", "T10"))
    expect_identical(levels(current_plot()$data$tone), c("T1", "T2", "T10"))
    session$setInputs(show_code_button = 1)
    code <- code_lines_of(output$r_code_output)
    at <- grep("# Convert tone category to factor", code, fixed = TRUE)
    expect_length(at, 1)
    expect_identical(code[at + 1], "dat$tone <- factor(dat$tone, levels = shinytone::sort_tones(dat$tone))")
  })
  # Where as.factor() gives the same order, the code keeps it
  d2 <- tone_data(c("T2", "T1"), n_spk = 2, n_item = 1)
  srv2 <- bind_module(env, "visualise_ui", dataset = shiny::reactiveVal(d2),
                      normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv2, {
    session$setInputs(x_var = "time", y_var = "f0", tone_var = "tone", speaker_var = "speaker",
                      plot_facet = "none", plot_button = 1, show_code_button = 1)
    expect_identical(colour_limits(current_plot()), c("T1", "T2"))
    code <- code_lines_of(output$r_code_output)
    expect_identical(code[grep("# Convert tone category to factor", code, fixed = TRUE) + 1],
                     "dat$tone <- as.factor(dat$tone)")
    expect_false(any(grepl("sort_tones", code, fixed = TRUE)))
  })
})

test_that("Visualise has no tone factor box, and its R code factors integer tones as the plot does", {
  env <- app_env("visualise_ui.R")
  # Integer tone codes, read from a CSV as the app reads it
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  utils::write.csv(tone_data(c(2L, 10L, 1L), n_spk = 2, n_item = 1), f, row.names = FALSE)
  ds <- shinytone::zero_hz_to_na(shinytone::read_csv_utf8(f, stringsAsFactors = FALSE,
                                                          na.strings = c("NA", "--undefined--")))
  expect_true(is.integer(ds$tone))
  srv <- bind_module(env, "visualise_ui", dataset = shiny::reactiveVal(ds),
                     normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    html <- paste(as.character(output$ui_visualise$html), collapse = " ")
    expect_match(html, 'id="tone_var"', fixed = TRUE)
    expect_no_match(html, "convert_tone_to_factor", fixed = TRUE)
    expect_no_match(html, "as factors", fixed = TRUE)
    session$setInputs(dataset_name = sub("\\.csv$", "", f), x_var = "time", y_var = "f0",
                      tone_var = "tone", speaker_var = "speaker", plot_facet = "tone",
                      plot_button = 1, show_code_button = 1)
    p <- current_plot()
    expect_identical(levels(p$data$tone), c("1", "2", "10"))      # numeric order
    expect_identical(colour_limits(p), c("1", "2", "10"))
    code <- code_lines_of(output$r_code_output)
    at <- grep("# Convert tone category to factor", code, fixed = TRUE)
    expect_length(at, 1)
    expect_identical(code[at + 1], "dat$tone <- as.factor(dat$tone)")
    # The code, run on the uploaded CSV, builds the same plot. library(tidyverse)
    # is left out: ggplot2's exports stand in for it, so the test attaches nothing.
    expect_identical(code[1], "library(tidyverse)")
    gg <- new.env(parent = globalenv())
    for (nm in getNamespaceExports("ggplot2")) assign(nm, getExportedValue("ggplot2", nm), envir = gg)
    run <- new.env(parent = gg)
    eval(parse(text = code[2:(which(code == "p") - 1)]), run)
    expect_true(is.factor(run$dat$tone))
    expect_no_error(ggplot2::ggplot_build(run$p))
    expect_identical(colour_limits(run$p), colour_limits(p))
    expect_identical(as.character(ggplot2::ggplot_build(run$p)$layout$layout$tone), c("1", "2", "10"))
  })
})

# Text labels of a grob tree, in drawing order.
grob_labels <- function(g) {
  if (inherits(g, "text")) return(as.character(g$label))
  kids <- c(if (!is.null(g$grobs)) g$grobs, if (!is.null(g$children)) as.list(g$children))
  unlist(lapply(kids, grob_labels))
}

test_that("the Summarise figure's legend lists Chinese tone names in order", {
  skip_if_not_installed("gridExtra")
  env <- app_env("summarise_plot.R")
  mc <- compute_mean_contour(tone_data(rev(mandarin), n_spk = 1, n_item = 1),
                             time_normalised = "no")
  ch <- contour_to_chao(mc)
  expect_identical(ch$tone, mandarin)                       # the table's row order
  rng <- range(mc$f0_predicted)
  mc$chao_ref <- (mc$f0_predicted - rng[1]) / diff(rng) * 4 + 1
  mc$chao_int <- (mc$f0_predicted - rng[1]) / diff(rng) * 5
  pts <- function(v) do.call(rbind, lapply(seq_len(nrow(ch)), function(i)
    data.frame(time = c(0, 1), chao_val = ch[[v]][[i]], chao_digit = "3", tone = ch$tone[i])))
  mc$tone <- sample(mc$tone)                                # order must not come from the rows
  pdf(NULL); on.exit(grDevices::dev.off())
  g <- env$plot_chao_panels(mc, pts("ref_continuous"), pts("int_continuous"), tol = 0.1)
  labs <- grob_labels(g)
  expect_identical(unname(labs[labs %in% mandarin]), mandarin)
})

test_that("GCA and GAMM prediction plots list Chinese tone names in order", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("mgcv")
  skip_if_not_installed("emmeans")
  env <- app_env(c("gca_ui.R", "gamm_ui.R"))
  d <- tone_data(rev(mandarin))
  rv <- function(x = NULL) shiny::reactiveVal(x)
  gca <- bind_module(env, "gca_ui", dataset = rv(d), normalised_data = rv(), gca_pred_data = rv(),
                     curated_data = NULL, cluster_data = NULL, curated_norm_data = NULL)
  shiny::testServer(gca, {
    session$setInputs(gca_token_var = "token", gca_time_var = "time", gca_speaker_var = "speaker",
                      gca_tone_var = "tone", gca_f0_var = "f0", gca_item_var = "item",
                      gca_degree = "2", gca_ri_speaker = TRUE, gca_ri_item = FALSE,
                      gca_rs_speaker = FALSE, gca_rs_item = FALSE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    expect_identical(gca_tone_estimates()$Tone, mandarin)
    p <- gca_build_plot(gca_plot_data(), gca_obs_data(), "tone", "f0", overlay = TRUE)
    expect_identical(colour_limits(p), mandarin)
  })
  gamm <- bind_module(env, "gamm_ui", dataset = rv(d), normalised_data = rv(), gamm_pred_data = rv(),
                      curated_data = NULL, cluster_data = NULL, curated_norm_data = NULL)
  shiny::testServer(gamm, {
    session$setInputs(gamm_token_var = "token", gamm_time_var = "time", gamm_speaker_var = "speaker",
                      gamm_tone_var = "tone", gamm_f0_var = "f0", gamm_item_var = "item",
                      gamm_dur_var = "none", gamm_k = "4", gamm_bs = "tp",
                      gamm_smooth_type = "separate", gamm_rs_type = "none",
                      gamm_ri_speaker = TRUE, gamm_ri_item = FALSE, gamm_ar1 = FALSE)
    suppressWarnings(suppressMessages(session$setInputs(gamm_button = 1)))
    p <- gamm_prediction_plot(gamm_plot_data(), gamm_fit_obj())
    expect_identical(colour_limits(p), mandarin)
  })
})

test_that("the tone menu of a predicted-contour plot: which tones, and in which colours", {
  env <- app_env()
  # The palette thematic gives the full plot's tones (server.R)
  if (requireNamespace("thematic", quietly = TRUE))
    expect_identical(env$pred_tone_colours, thematic::okabe_ito())
  four <- c("T1", "T2", "T3", "T4")
  # No picks, or none that name a tone: every tone, coloured as before
  expect_identical(env$pred_tone_view(four, NULL), list(shown = four, pos = NULL))
  expect_identical(env$pred_tone_view(four, "nope"), list(shown = four, pos = NULL))
  # Picks: in level order, each in the slot of its place among all
  expect_identical(env$pred_tone_view(four, c("T4", "T2")), list(shown = c("T2", "T4"), pos = c(2L, 4L)))
  # More tones than colours: the tones shown take the palette in order
  many <- sprintf("T%d", 1:12)
  expect_identical(env$pred_tone_view(many, c("T11", "T3")), list(shown = c("T3", "T11"), pos = 1:2))
  # Past the cap, the first picks
  expect_identical(env$pred_tone_view(many, rev(many))$shown, sprintf("T%d", 5:12))
  # Word tones: a pick shows each of its syllables, and the cap counts syllables
  syl <- c("T1T4_1", "T1T4_2", "T2T1_1", "T2T1_2", "T3_1")
  expect_identical(env$pred_tone_view(syl, "T1T4", word = TRUE),
                   list(shown = c("T1T4_1", "T1T4_2"), pos = 1:2))
  # Five labels: each has a slot of its own, so any of the 3 word tones
  expect_identical(env$pred_tone_max(env$pred_tone_keys(syl, TRUE)), 3L)
  # Eight labels of 1 to 3 syllables: still a slot each, so no cap past the
  # four word tones
  mix <- c("T1T4_1", "T1T4_2", "T2T1_1", "T2T1_2", "T3_1", "T1T2T3_1", "T1T2T3_2", "T1T2T3_3")
  expect_identical(env$pred_tone_max(env$pred_tone_keys(mix, TRUE)), 4L)
  expect_identical(env$pred_tone_view(mix, c("T1T4", "T2T1", "T3"), word = TRUE),
                   list(shown = mix[1:5], pos = 1:5))
  # A word tone with more syllables than colours (a sentence of nine): no
  # menu, and every curve shows
  nine <- c(sprintf("S1_%d", 1:9), sprintf("S2_%d", 1:9))
  expect_identical(env$pred_tone_view(nine, "S1", word = TRUE), list(shown = nine, pos = NULL))
  sd <- data.frame(tone = nine); attr(sd, "word_tones") <- TRUE
  expect_null(env$pred_tone_menu("x", sd))
  # Nine labels: the longest word tone sets the cap, 8 %/% 3
  expect_identical(env$pred_tone_max(env$pred_tone_keys(c(mix, "T4_1"), TRUE)), 2L)
  # The menu: tones, or word tones; the cap, with a note when it binds
  h <- function(x) paste(as.character(x), collapse = "")
  pd <- data.frame(tone = four)
  m <- h(env$pred_tone_menu("x", pd))
  expect_match(m, "Tones in the plot", fixed = TRUE)
  expect_match(m, "All 4 tones. Pick some to show only those.", fixed = TRUE)
  expect_match(m, '"maxItems":4', fixed = TRUE)
  expect_no_match(m, "at a time", fixed = TRUE)
  expect_match(h(env$pred_tone_menu("x", data.frame(tone = many))),
               "Up to 8 at a time, so that each has a colour of its own.", fixed = TRUE)
  wd <- data.frame(tone = c(sprintf("W%d_1", 1:5), sprintf("W%d_2", 1:5)))
  attr(wd, "word_tones") <- TRUE
  m <- h(env$pred_tone_menu("x", wd, kept = c("W2", "W9")))
  expect_match(m, "Word tones in the plot", fixed = TRUE)
  expect_match(m, "All 5 word tones.", fixed = TRUE)
  expect_match(m, '"maxItems":4', fixed = TRUE)
  expect_match(m, "Up to 4 at a time, so that each syllable shown has a colour of its own.",
               fixed = TRUE)
  expect_match(m, '<option value="W2" selected>', fixed = TRUE)
  # One tone: no menu
  expect_null(env$pred_tone_menu("x", data.frame(tone = "T1")))
})

test_that("GCA and GAMM plots show only the tones picked, each keeping its colour", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("mgcv")
  skip_if_not_installed("emmeans")
  env <- app_env(c("gca_ui.R", "gamm_ui.R"))
  d <- tone_data(mandarin)
  d$tone_b <- paste0("b", match(d$tone, mandarin))
  rv <- function(x = NULL) shiny::reactiveVal(x)
  h <- function(x) paste(as.character(x$html), collapse = "")
  line_layer <- function(p) {
    b <- ggplot2::ggplot_build(p)$data
    b[[length(b)]]
  }
  # The keys under a plot
  n_keys <- function(p) {
    grDevices::pdf(NULL); on.exit(grDevices::dev.off())
    g   <- ggplot2::ggplotGrob(p)
    box <- g$grobs[[which(grepl("^guide-box", g$layout$name) &
                          !vapply(g$grobs, inherits, TRUE, "zeroGrob"))]]
    sum(box$layout$name == "guides")
  }
  # A fit of n whole words with a label per syllable (W1_1, W1_2, ...) on a
  # time in sequence: a word tone's two syllables share a key
  spans_fit <- function(n) {
    sp <- do.call(rbind, lapply(seq_len(n), function(w) do.call(rbind, lapply(1:2, function(i)
      data.frame(time = seq(0, 2, length.out = 21), f0_predicted = 100 + 10 * w + i, se = 1,
                 tone = paste0("W", w, "_", i), stringsAsFactors = FALSE)))))
    attr(sp, "word_spans") <- TRUE
    attr(sp, "word_tones") <- FALSE
    attr(sp, "time_axis") <- "sequential"
    attr(sp, "n_segments") <- 2L
    attr(sp, "time_coverage") <- data.frame(tone = unique(sp$tone), t_first = rep(c(0, 1), n),
                                            t_last = rep(c(1, 2), n))
    sp
  }
  gca <- bind_module(env, "gca_ui", dataset = rv(d), normalised_data = rv(), gca_pred_data = rv(),
                     curated_data = NULL, cluster_data = NULL, curated_norm_data = NULL)
  shiny::testServer(gca, {
    session$setInputs(gca_token_var = "token", gca_time_var = "time", gca_speaker_var = "speaker",
                      gca_tone_var = "tone", gca_f0_var = "f0", gca_item_var = "item",
                      gca_degree = "2", gca_ri_speaker = TRUE, gca_ri_item = FALSE,
                      gca_rs_speaker = FALSE, gca_rs_item = FALSE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    expect_match(h(output$gca_plot_tones_ui), "All 4 tones. Pick some to show only those.", fixed = TRUE)
    # Not word tones: the stored plot data carries the mark
    expect_false(attr(gca_plot_data(), "word_tones"))
    # All at first: thematic colours the plot
    p <- gca_build_plot(gca_plot_data(), gca_obs_data(), "tone", "f0", overlay = TRUE)
    expect_false(p$scales$has_scale("colour"))
    p <- gca_build_plot(gca_plot_data(), gca_obs_data(), "tone", "f0", overlay = TRUE,
                        show = mandarin[c(4, 2)])
    expect_identical(colour_limits(p), mandarin[c(2, 4)])
    expect_setequal(unique(line_layer(p)$colour), env$pred_tone_colours[c(2, 4)])
    # The observed points of the hidden tones go too
    pts <- ggplot2::ggplot_build(p)$data[[1]]
    expect_setequal(unique(pts$colour), env$pred_tone_colours[c(2, 4)])
    # Observed means of a tone the fit has no curve for: the fit's tones
    # decide, as in the menu, so the picks keep their colours
    obs <- gca_obs_data(); obs$tone <- as.character(obs$tone)
    ex <- obs[obs$tone == obs$tone[1], ]; ex$tone <- "X"
    p <- gca_build_plot(gca_plot_data(), rbind(obs, ex), "tone", "f0", overlay = TRUE,
                        show = mandarin[c(4, 2)])
    expect_identical(colour_limits(p), mandarin[c(2, 4)])
    expect_setequal(unique(line_layer(p)$colour), env$pred_tone_colours[c(2, 4)])

    # A line type for each tone, as on the GAMM tab: the box, unticked at first
    opts <- h(output$gca_plot_tones_ui)
    expect_match(opts, "Different line type for each tone (for print)", fixed = TRUE)
    expect_no_match(opts, "checked", fixed = TRUE)
    expect_no_match(opts, "repeat after", fixed = TRUE)
    plain <- line_layer(gca_build_plot(gca_plot_data(), gca_obs_data(), "tone", "f0", overlay = TRUE))
    expect_length(unique(plain$linetype), 1)
    typed <- gca_build_plot(gca_plot_data(), gca_obs_data(), "tone", "f0", overlay = TRUE, types = TRUE)
    ln <- unique(line_layer(typed)[c("group", "colour", "linetype")])
    expect_identical(as.character(ln$linetype), env$pred_line_types[seq_along(mandarin)])
    # The colours are the same with and without, and the points have no line type
    expect_identical(ln$colour, unique(plain[c("group", "colour")])$colour)
    expect_null(ggplot2::ggplot_build(typed)$data[[1]]$linetype)
    # One key for colour and line type, also with observed means of a tone
    # the fit has no curve for
    expect_identical(typed$labels$linetype, "tone")
    expect_identical(n_keys(typed), 1L)
    expect_identical(n_keys(gca_build_plot(gca_plot_data(), rbind(obs, ex), "tone", "f0",
                                           overlay = TRUE, types = TRUE)), 1L)
    # A tone picked keeps the line type of its slot, as it keeps its colour
    p  <- gca_build_plot(gca_plot_data(), gca_obs_data(), "tone", "f0", overlay = TRUE,
                         show = mandarin[c(4, 2)], types = TRUE)
    ln <- unique(line_layer(p)[c("colour", "linetype")])
    expect_identical(as.character(ln$linetype[match(env$pred_tone_colours[c(2, 4)], ln$colour)]),
                     env$pred_line_types[c(2, 4)])
    # GAMM draws the same line types
    expect_identical(env$pred_line_types, c("solid", "22", "11", "4212", "72", "421212", "44", "7212"))
    # The download follows the box, which stays ticked with a new fit
    session$setInputs(gca_filename = "x")
    before <- readBin(output$gca_download, "raw", 1e7)
    session$setInputs(gca_line_by_tone = TRUE)
    expect_false(identical(before, readBin(output$gca_download, "raw", 1e7)))
    suppressWarnings(suppressMessages(session$setInputs(gca_degree = "3", gca_button = 2)))
    expect_match(h(output$gca_plot_tones_ui), "checked", fixed = TRUE)
    # Past eight tones the line types start again, and the page says so
    many <- do.call(rbind, lapply(1:9, function(i) transform(gca_plot_data(), tone = paste0("T", i))))
    attr(many, "word_tones") <- FALSE
    lt <- unique(line_layer(gca_build_plot(many, NULL, "tone", "f0", overlay = FALSE, types = TRUE))[c("group", "linetype")])
    expect_identical(as.character(lt$linetype), env$pred_line_types[c(1:8, 1)])
    gca_plot_data(many)
    session$flushReact()
    expect_match(h(output$gca_plot_tones_ui),
                 "The line types repeat after the eighth tone, while all the tones are shown.", fixed = TRUE)
    # Whole words with a label per syllable: a word tone's syllables share a
    # line type, so 5 word tones of 10 labels repeat none, and 9 do
    gca_plot_data(spans_fit(5))
    session$flushReact()
    expect_no_match(h(output$gca_plot_tones_ui), "repeat after", fixed = TRUE)
    lt <- unique(line_layer(gca_build_plot(spans_fit(5), NULL, "tone", "f0", overlay = FALSE,
                                           types = TRUE))$linetype)
    expect_identical(as.character(lt), env$pred_line_types[1:5])
    gca_plot_data(spans_fit(9))
    session$flushReact()
    expect_match(h(output$gca_plot_tones_ui), "repeat after", fixed = TRUE)
  })
  gamm_ds <- rv(d)
  gamm <- bind_module(env, "gamm_ui", dataset = gamm_ds, normalised_data = rv(), gamm_pred_data = rv(),
                      curated_data = NULL, cluster_data = NULL, curated_norm_data = NULL)
  shiny::testServer(gamm, {
    session$setInputs(gamm_token_var = "token", gamm_time_var = "time", gamm_speaker_var = "speaker",
                      gamm_tone_var = "tone", gamm_f0_var = "f0", gamm_item_var = "item",
                      gamm_dur_var = "none", gamm_k = "4", gamm_bs = "tp",
                      gamm_smooth_type = "separate", gamm_rs_type = "none",
                      gamm_ri_speaker = TRUE, gamm_ri_item = FALSE, gamm_ar1 = FALSE)
    suppressWarnings(suppressMessages(session$setInputs(gamm_button = 1)))
    opts <- h(output$gamm_plot_options)
    expect_match(opts, "Tones in the plot", fixed = TRUE)
    expect_match(opts, "Different line type for each tone (for print)", fixed = TRUE)
    expect_false(attr(gamm_plot_data(), "word_tones"))
    p <- gamm_prediction_plot(gamm_plot_data(), gamm_fit_obj(), types = TRUE, show = mandarin[c(3, 1)])
    expect_identical(colour_limits(p), mandarin[c(1, 3)])
    ln <- line_layer(p)
    expect_setequal(unique(ln$colour), env$pred_tone_colours[c(1, 3)])
    expect_setequal(unique(as.character(ln$linetype)), gamm_line_types[c(1, 3)])
    # Whole words with a label per syllable: the note counts word tones
    old <- gamm_plot_data()
    gamm_plot_data(spans_fit(5))
    session$flushReact()
    expect_no_match(h(output$gamm_plot_options), "repeat after", fixed = TRUE)
    gamm_plot_data(spans_fit(9))
    session$flushReact()
    expect_match(h(output$gamm_plot_options), "repeat after", fixed = TRUE)
    gamm_plot_data(old)
    session$flushReact()
    # The R code draws the same tones in the same colours
    session$setInputs(gamm_plot_tones = mandarin[c(3, 1)], gamm_show_code = 1)
    code <- h(output$gamm_r_code)
    expect_match(code, sprintf('tones_shown &lt;- c("%s", "%s")', mandarin[1], mandarin[3]), fixed = TRUE)
    expect_match(code, sprintf('"%s" = "%s"', mandarin[3], env$pred_tone_colours[3]), fixed = TRUE)
    expect_match(code, "scale_colour_manual(values = tone_cols)", fixed = TRUE)
    # Another Tone category in the menu, not yet fit: the code reads the menus,
    # so it draws every tone of that column, with no filter from the old fit
    session$setInputs(gamm_tone_var = "tone_b")
    code <- h(output$gamm_r_code)
    expect_no_match(code, "tones_shown", fixed = TRUE)
    expect_no_match(code, "tone_cols", fixed = TRUE)
    # The same column with other labels (a relabel, or another data set), not
    # yet fit: no filter either, since the fit's tones are not in the data
    session$setInputs(gamm_tone_var = "tone")
    expect_match(h(output$gamm_r_code), "tones_shown", fixed = TRUE)
    d2 <- d; d2$tone <- paste0("x", d2$tone)
    gamm_ds(d2)
    session$flushReact()
    code <- h(output$gamm_r_code)
    expect_no_match(code, "tones_shown", fixed = TRUE)
    expect_no_match(code, "tone_cols", fixed = TRUE)
  })
})

# ---------- one tone order in every tab ---------------------------------------

# Label sets, and the order each must come out in: number codes as numbers or
# as text (Curate's relabels make an integer column text), Chao codes, T1..T12
# and Chinese tone names.
one_order <- list(
  int    = list(x = 12:1, want = as.character(1:12)),
  text   = list(x = as.character(12:1), want = as.character(1:12)),
  chao   = list(x = c(55L, 35L, 214L, 51L), want = c("35", "51", "55", "214")),
  chao_t = list(x = c("55", "35", "214", "51"), want = c("35", "51", "55", "214")),
  t12    = list(x = paste0("T", 12:1), want = paste0("T", 1:12)),
  zh     = list(x = rev(mandarin), want = mandarin))

# `d` written to a CSV, with the data the app reads from it (read_data_code()).
tone_csv <- function(d) {
  f <- tempfile(fileext = ".csv")
  utils::write.csv(d, f, row.names = FALSE, fileEncoding = "UTF-8")
  list(path = f, name = sub("\\.csv$", "", f),
       data = shinytone::zero_hz_to_na(shinytone::read_csv_utf8(
         f, stringsAsFactors = FALSE, na.strings = c("NA", "--undefined--"))))
}

# An environment with ggplot2's exports, to run a tab's plotting code in
# without attaching anything.
gg_run_env <- function() {
  gg <- new.env(parent = globalenv())
  for (nm in getNamespaceExports("ggplot2")) assign(nm, getExportedValue("ggplot2", nm), envir = gg)
  new.env(parent = gg)
}

test_that("Visualise's legend, facets and R code use one tone order", {
  env <- app_env("visualise_ui.R")
  for (nm in names(one_order)) {
    cs <- one_order[[nm]]
    csv <- tone_csv(tone_data(cs$x, n_spk = 1, n_item = 1))
    on.exit(unlink(csv$path), add = TRUE)
    d <- csv$data
    d$tone <- if (is.character(cs$x)) as.character(d$tone) else d$tone   # "55" stays text
    srv <- bind_module(env, "visualise_ui", dataset = shiny::reactiveVal(d),
                       normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
    shiny::testServer(srv, {
      session$setInputs(dataset_name = csv$name, x_var = "time", y_var = "f0", tone_var = "tone",
                        speaker_var = "speaker", plot_facet = "tone", plot_button = 1,
                        show_code_button = 1)
      p <- current_plot()
      expect_identical(colour_limits(p), cs$want, info = nm)
      expect_identical(as.character(ggplot2::ggplot_build(p)$layout$layout$tone), cs$want, info = nm)
      # The code, run on the CSV, gives the same legend and facets. The CSV
      # reads number codes as integers, so for text labels the line itself is
      # checked too: as.factor() would sort text as strings.
      code <- code_lines_of(output$r_code_output)
      conv <- code[grep("# Convert tone category to factor", code, fixed = TRUE) + 1]
      expect_identical(conv, if (is.character(cs$x))
        "dat$tone <- factor(dat$tone, levels = shinytone::sort_tones(dat$tone))"
        else "dat$tone <- as.factor(dat$tone)", info = nm)
      run <- gg_run_env()
      eval(parse(text = code[2:(which(code == "p") - 1)], encoding = "UTF-8"), run)
      expect_identical(levels(run$dat$tone), cs$want, info = nm)
      expect_identical(colour_limits(run$p), cs$want, info = nm)
      expect_identical(as.character(ggplot2::ggplot_build(run$p)$layout$layout$tone), cs$want,
                       info = nm)
    })
  }
})

test_that("Visualise facets by tone in the same order past 12 tones, and leaves a column of too many alone", {
  env <- app_env("visualise_ui.R")
  csv <- tone_csv(tone_data(paste0("T", 13:1), n_spk = 1, n_item = 1))
  on.exit(unlink(csv$path))
  srv <- bind_module(env, "visualise_ui", dataset = shiny::reactiveVal(csv$data),
                     normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = csv$name, x_var = "time", y_var = "f0", tone_var = "tone",
                      speaker_var = "speaker", plot_facet = "tone", plot_button = 1,
                      show_code_button = 1)
    # 13 tones: along a gradient, in tone order, as the panels
    p <- current_plot()
    expect_identical(colour_limits(p), paste0("T", 1:13))
    expect_identical(as.character(ggplot2::ggplot_build(p)$layout$layout$tone), paste0("T", 1:13))
    code <- code_lines_of(output$r_code_output)
    run <- gg_run_env()
    eval(parse(text = code[2:(which(code == "p") - 1)]), run)
    expect_identical(as.character(ggplot2::ggplot_build(run$p)$layout$layout$tone),
                     paste0("T", 1:13))
    expect_identical(ggplot2::ggplot_build(run$p)$data[[1]]$colour,
                     ggplot2::ggplot_build(p)$data[[1]]$colour)
  })
  # 45 tones, too many to colour, all in one: the column is left as it is
  csv <- tone_csv(tone_data(paste0("T", 45:1), n_spk = 1, n_item = 1))
  on.exit(unlink(csv$path), add = TRUE)
  srv <- bind_module(env, "visualise_ui", dataset = shiny::reactiveVal(csv$data),
                     normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = csv$name, x_var = "time", y_var = "f0", tone_var = "tone",
                      speaker_var = "speaker", plot_facet = "none", plot_button = 1,
                      show_code_button = 1)
    expect_null(current_plot()$mapping$colour)
    expect_true(is.character(current_plot()$data$tone))
    expect_false(any(grepl("# Convert tone category", code_lines_of(output$r_code_output),
                           fixed = TRUE)))
    # By-Tone: the panels in tone order
    session$setInputs(plot_facet = "tone")
    expect_identical(as.character(ggplot2::ggplot_build(current_plot())$layout$layout$tone),
                     paste0("T", 1:45))
  })
})

# Curate bound to its reactives; updateSelectizeInput() records the choices
# it sends, and notifications are silenced.
curate_bind <- function(env, d, curated) {
  rec <- new.env()
  rec$choices <- list()
  args <- list(dataset_in = shiny::reactiveVal(d), normalised_data = shiny::reactiveVal(NULL),
               curated_data = curated, inspect_result = shiny::reactiveVal(NULL),
               cluster_data = shiny::reactiveVal(NULL), curated_norm_data = shiny::reactiveVal(NULL),
               start_cols = shiny::reactiveVal(list(token = "token", time = "time", f0 = "f0")),
               data_version = shiny::reactiveVal(0L), start_settings = NULL,
               updateSelectizeInput = function(session, inputId, choices = NULL, ...) {
                 rec$choices[[inputId]] <- choices
                 invisible(NULL)
               },
               showNotification = function(...) invisible(NULL))
  bound <- function(input, output, session) NULL
  body(bound) <- body(env$curate_ui)
  environment(bound) <- list2env(args, parent = env)
  list(server = bound, rec = rec)
}
# The option values of a <select> in a renderUI() output.
select_options <- function(ui, id) {
  html <- paste(as.character(ui$html), collapse = " ")
  sel <- regmatches(html, regexpr(sprintf('(?s)<select[^>]* id="%s".*?</select>', id), html,
                                  perl = TRUE))
  m <- regmatches(sel, gregexpr('<option value="[^"]*"', sel))[[1]]
  sub('<option value="([^"]*)"', "\\1", m)
}

test_that("Curate's Tone menu and relabel list use one tone order, and curated data keeps it", {
  env <- app_env("curate_ui.R", pkgs = c("shiny", "ggplot2", "dplyr"))
  for (nm in c("int", "text", "chao", "t12", "zh")) {
    cs <- one_order[[nm]]
    d <- tone_data(cs$x, n_spk = 1, n_item = 1)
    cd <- shiny::reactiveVal(NULL)
    b <- curate_bind(env, d, cd)
    suppressWarnings(shiny::testServer(b$server, {
      session$setInputs(curate_token_var = "token", curate_tone_var = "tone",
                        curate_speaker_var = "speaker", curate_f0_var = "f0",
                        curate_item_var = "__none__")
      Sys.sleep(0.3); session$elapse(300); session$flushReact()
      expect_identical(select_options(output$ui_curate, "curate_new_label"), cs$want, info = nm)
      expect_identical(b$rec$choices[["curate_new_label"]], cs$want, info = nm)
      expect_identical(select_options(output$curate_discovery, "curate_view_tone"),
                       c("__all__", cs$want), info = nm)
      # "All tones": one panel per tone, in the same order, read across
      # each row and then down
      session$setInputs(curate_view_tone = "__all__", curate_view_speaker = "__all__")
      Sys.sleep(0.15); session$elapse(150); session$flushReact()
      ann <- jsonlite::fromJSON(output$curate_plot, simplifyVector = FALSE)$x$layout$annotations
      txt <- vapply(ann, function(a) if (is.null(a$text)) "" else as.character(a$text), "")
      ann <- ann[txt %in% cs$want]
      pos <- order(-vapply(ann, function(a) round(a$y, 3), 0), vapply(ann, function(a) a$x, 0))
      expect_identical(vapply(ann, function(a) as.character(a$text), "")[pos], cs$want, info = nm)
      # A relabel and an exclusion: an integer column becomes text, in the same order
      tok <- unique(d$token)
      rv_relabel(stats::setNames(cs$want[2], tok[1]))
      rv_exclude(tok[length(tok)])
      session$flushReact()
      expect_true(is.character(cd()$tone), info = nm)
      expect_identical(sort_tones(cd()$tone), cs$want, info = nm)
      expect_identical(levels(shinytone:::tone_factor(cd()$tone)), cs$want, info = nm)
    }))
  }
})

test_that("the Summarise table and CSV list tones in one order", {
  env <- app_env(c("summarise_ui.R", "summarise_plot.R"))
  rv <- function(x = NULL) shiny::reactiveVal(x)
  for (nm in names(one_order)) {
    cs <- one_order[[nm]]
    d <- tone_data(cs$x, n_spk = 2, n_item = 1)
    srv <- bind_module(env, "summarise_ui", dataset = rv(d), normalised_data = rv(),
                       gca_pred_data = rv(), gamm_pred_data = rv(), curated_data = NULL,
                       curated_norm_data = NULL, start_cols = NULL, data_version = NULL,
                       start_settings = NULL, showNotification = function(...) invisible(NULL))
    shiny::testServer(srv, {
      session$setInputs(sum_source = "raw_hz", sum_raw_token_var = "token", sum_raw_f0_var = "f0",
                        sum_raw_time_var = "time", sum_raw_tone_var = "tone",
                        sum_raw_speaker_var = "speaker", sum_boundary_tol = 0.1,
                        sum_turn_threshold = 0.5, sum_filename = "chao", sum_button = 1)
      expect_identical(sum_result()$tone, cs$want, info = nm)
      tab <- utils::read.csv(output$sum_download_csv, check.names = FALSE,
                             colClasses = c(Tone = "character"), encoding = "UTF-8")
      expect_identical(tab$Tone, cs$want, info = nm)
    })
  }
})

test_that("the Inspect list of flagged tokens by tone uses one tone order", {
  env <- app_env("inspect_ui.R", pkgs = c("shiny", "dplyr"))
  for (nm in c("int", "t12")) {
    cs <- one_order[[nm]]
    d <- tone_data(cs$x, n_spk = 1, n_item = 1)
    d$intensity <- 60
    first <- !duplicated(d$token) & grepl("_1$", d$token)   # each tone's first token
    spike <- which(d$token %in% d$token[first] & ave(d$time, d$token, FUN = seq_along) == 5)
    d$f0[spike] <- 2 * d$f0[spike]
    srv <- bind_module(env, "inspect_ui", dataset = shiny::reactiveVal(d),
                       inspect_result = shiny::reactiveVal(NULL), start_cols = NULL,
                       data_version = NULL, start_settings = NULL,
                       showNotification = function(...) invisible(NULL))
    shiny::testServer(srv, {
      session$setInputs(inspect_f0_var = "f0", inspect_token_var = "token",
                        inspect_time_var = "time", inspect_speaker_var = "speaker",
                        inspect_tone_var = "tone", inspect_intensity_var = "intensity",
                        inspect_time_unit = "s", inspect_z_thresh = 3,
                        inspect_rise_thresh = 1.263, inspect_fall_thresh = 1.714,
                        inspect_carryover_mult = 1.5, inspect_level_thresh = 3.5,
                        inspect_intensity_drop = 15, inspect_button = 1)
      html <- paste(as.character(output$inspect_summary$html), collapse = " ")
      items <- regmatches(html, gregexpr("<li>[^<:]+: [0-9]+ / [0-9]+ \\(", html))[[1]]
      expect_identical(sub("<li>([^<:]+): .*", "\\1", items), cs$want, info = nm)
    })
  }
})

test_that("the Polynomials table, legend and R code use one tone order", {
  env <- app_env("model_ui.R", pkgs = c("shiny", "ggplot2", "dplyr"))
  rv <- function(x = NULL) shiny::reactiveVal(x)
  # `case`, not `nm`: model_ui() sets its own `nm`, which testServer() would
  # show in place of the test's.
  for (case in c("int", "text", "t12", "zh")) {
    cs <- one_order[[case]]
    d <- tone_data(cs$x, n_spk = 1, n_item = 1)
    srv <- bind_module(env, "model_ui", dataset = rv(d), normalised_data = rv(),
                       curated_data = NULL, cluster_data = NULL, curated_norm_data = NULL,
                       start_cols = NULL, data_version = NULL, start_settings = NULL)
    quiet_palette(shiny::testServer(srv, {
      session$setInputs(model_dataset = "uploaded", model_token_var = "token",
                        model_f0_var = "f0", model_time_var = "time",
                        model_speaker_var = "speaker", model_tone_var = "tone",
                        model_degree = "2", model_plot_x = "c1", model_plot_y = "c2",
                        model_plot_z = "", model_button = 1, model_show_code = 1)
      html <- paste(as.character(output$model_summary$html), collapse = " ")
      rows <- regmatches(html, gregexpr("<td[^>]*>\\s*<strong>[^<]*</strong>", html))[[1]]
      expect_identical(sub(".*<strong>([^<]*)</strong>", "\\1", rows), cs$want, info = case)
      traces <- jsonlite::fromJSON(output$model_plot, simplifyVector = FALSE)$x$data
      expect_identical(vapply(traces, function(t) t$name, ""), cs$want, info = case)
      # The code's legend: factor() with the levels spelled out when as.factor()
      # would give another order
      code <- code_lines_of(output$model_r_code)
      aes_line <- grep("colour = factor(", code, fixed = TRUE, value = TRUE)
      expect_length(aes_line, 1)
      res <- model_result()
      lv <- with(res, levels(eval(parse(text = sub(".*colour = (factor\\(.*\\))\\)\\) \\+$", "\\1",
                                                    aes_line)))))
      expect_identical(lv, cs$want, info = case)
    }))
  }
})

test_that("GCA gives Chao codes the same reference tone as numbers or as text, and its code agrees", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("emmeans")
  env <- app_env("gca_ui.R", pkgs = c("shiny", "ggplot2", "dplyr"))
  rv <- function(x = NULL) shiny::reactiveVal(x)
  csv <- tone_csv(tone_data(c(55L, 35L, 214L, 51L)))
  on.exit(unlink(csv$path))
  want <- c("35", "51", "55", "214")
  fits <- new.env()
  for (as_text in c(FALSE, TRUE)) {
    d <- csv$data
    expect_true(is.integer(d$tone))
    if (as_text) d$tone <- as.character(d$tone)
    srv <- bind_module(env, "gca_ui", dataset = rv(d), normalised_data = rv(), gca_pred_data = rv(),
                       curated_data = NULL, cluster_data = NULL, curated_norm_data = NULL,
                       start_cols = NULL, data_version = NULL, start_settings = NULL)
    shiny::testServer(srv, {
      session$setInputs(dataset_name = csv$name, gca_dataset = "uploaded", gca_token_var = "token",
                        gca_time_var = "time", gca_speaker_var = "speaker", gca_tone_var = "tone",
                        gca_f0_var = "f0", gca_item_var = "item", gca_degree = "2",
                        gca_ri_speaker = TRUE, gca_ri_item = FALSE, gca_rs_speaker = FALSE,
                        gca_rs_item = FALSE, gca_show_code = 1)
      suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
      info <- if (as_text) "text" else "integer"
      expect_identical(levels(gca_model()@frame$.tone), want, info = info)   # reference: 35
      expect_identical(gca_tone_estimates()$Tone, want, info = info)
      expect_identical(gca_fixef_table()$Term[4:6], paste0("tone", want[2:4]), info = info)
      assign(info, lme4::fixef(gca_model()), envir = fits)
      # The R code, run on the CSV, makes the same levels and the same fit
      html <- paste(as.character(output$gca_r_code$html), collapse = "")
      code <- sub("(?s).*<code>(.*)</code>.*", "\\1", html, perl = TRUE)
      for (p in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&#39;", "'"),
                     c("&amp;", "&"))) code <- gsub(p[1], p[2], code, fixed = TRUE)
      run <- new.env(parent = globalenv())
      suppressWarnings(suppressMessages(eval(parse(text = code), run)))
      expect_identical(levels(run$dat$tone), want, info = info)
      expect_equal(unname(lme4::fixef(run$model)), unname(fits[[info]]), tolerance = 1e-6,
                   info = info)
    })
  }
  expect_equal(fits$text, fits$integer)
})

test_that("F0 Correction's Keep tones list and discard breakdown use one tone order", {
  env <- app_env("fp_correction_ui.R", pkgs = "shiny")
  # The plotly events the module listens to warn while no plot is drawn
  quiet_events <- function(expr) withCallingHandlers(expr, warning = function(w) {
    if (grepl("is not registered", conditionMessage(w), fixed = TRUE)) invokeRestart("muffleWarning")
  })
  th_text <- function(ui) {
    html <- paste(as.character(ui), collapse = " ")
    sub("<th[^>]*>([^<]*)</th>", "\\1", regmatches(html, gregexpr("<th[^>]*>[^<]*</th>", html))[[1]])
  }
  for (nm in c("int", "text", "chao_t", "t12", "zh")) {
    cs <- one_order[[nm]]
    toks <- paste0("tok", seq_along(cs$x))
    flagged <- data.frame(token = toks, speaker = "S1", tone = cs$x, stringsAsFactors = FALSE)
    # tokX has no row in the flagged-token CSV: "(no metadata)", last, in
    # the keep-list and the breakdown
    f0 <- data.frame(token = rep(c(toks, "tokX"), each = 3), time = rep(1:3 / 100, length(toks) + 1),
                     f0 = 200, stringsAsFactors = FALSE)
    srv <- bind_module(env, "fp_correction_ui", fp_audio_data = shiny::reactiveVal(NULL),
                       fp_f0_data = shiny::reactiveVal(f0), fp_pitch_candidates = NULL,
                       fp_corrected_data = NULL, fp_decorate_download = NULL,
                       fp_token_metadata = NULL, fp_file_columns = NULL,
                       showNotification = function(...) invisible(NULL))
    quiet_events(shiny::testServer(srv, {
      fp_flagged_raw(flagged)
      session$setInputs(fp_corr_flagged_col = "token", fp_corr_tone_col = "tone",
                        fp_corr_speaker_col = "")
      html <- paste(as.character(output$fp_corr_tone_keep_picker$html), collapse = " ")
      boxes <- regmatches(html, gregexpr('<input[^>]*type="checkbox"[^>]*>', html))[[1]]
      expect_identical(sub('.*value="([^"]*)".*', "\\1", boxes), c(cs$want, "(no metadata)"),
                       info = nm)
      # Tone only, then speaker x tone: the tone columns in the same order
      expect_identical(th_text(discard_breakdown_ui(toks[1])),
                       c("Tone", cs$want, "(no metadata)", "All"), info = nm)
      session$setInputs(fp_corr_speaker_col = "speaker")
      expect_identical(th_text(discard_breakdown_ui(toks[1])),
                       c("Speaker \\ Tone", cs$want, "(no metadata)", "All"), info = nm)
    }))
  }
})
