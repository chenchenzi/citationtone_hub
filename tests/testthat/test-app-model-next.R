# Model: Polynomials, "Next steps with the coefficients" (inst/app/ui/model_ui.R):
# the box after a fit, its amber notes, the optional Item menu, the item
# carried into the table, hover, download and R code, and the code for the
# box's steps 1 to 4 (model_next_code_text()), which the app never runs.

# global.R's definitions and model_ui.R, with the exports of the packages
# the app attaches, as in the running app. No CJK font lookup.
nx_env <- function() {
  app <- system.file("app", package = "shinytone")
  skip_if(!nzchar(app), "app not found")
  pkgs <- new.env(parent = globalenv())
  for (p in c("shiny", "ggplot2", "dplyr"))
    for (nm in getNamespaceExports(p)) assign(nm, getExportedValue(p, nm), envir = pkgs)
  env <- new.env(parent = pkgs)
  defs <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("<-")),
                 as.list(parse(file.path(app, "global.R"), keep.source = FALSE, encoding = "UTF-8")))
  for (e in defs) eval(e, env)
  assign("cache", "", environment(env$cjk_family))
  sys.source(file.path(app, "ui", "model_ui.R"), env, keep.source = FALSE)
  env
}

# model_ui() bound to its extra reactives, for shiny::testServer()
nx_model <- function(env, d, start_settings = NULL) {
  bound <- function(input, output, session) NULL
  body(bound) <- body(env$model_ui)
  environment(bound) <- list2env(list(
    dataset = shiny::reactiveVal(d), normalised_data = shiny::reactiveVal(NULL),
    curated_data = NULL, cluster_data = NULL, curated_norm_data = NULL,
    start_cols = NULL, data_version = NULL, start_settings = start_settings), parent = env)
  bound
}

# Long-format f0, 10 frames per token: speakers x tones x items x repetitions.
# Items are nested in tones (each word carries one tone), or crossed with
# them (the same syllables in every tone). f0 in Hz and in semitones, and a
# `cluster` column such as Cluster adds.
nx_data <- function(n_spk = 3, tones = c("T1", "T2", "T3"), n_item = 2, crossed = FALSE,
                    reps = 2) {
  set.seed(4)
  g <- expand.grid(speaker = paste0("S", seq_len(n_spk)), tone = tones, w = seq_len(n_item),
                   rep = seq_len(reps), stringsAsFactors = FALSE)
  g$char <- if (crossed) paste0("syl", g$w) else paste0(g$tone, "w", g$w)
  spk_eff  <- stats::setNames(stats::rnorm(n_spk, sd = 8), paste0("S", seq_len(n_spk)))
  item_eff <- stats::setNames(stats::rnorm(length(unique(g$char)), sd = 4), unique(g$char))
  d <- do.call(rbind, lapply(seq_len(nrow(g)), function(i) {
    t  <- seq(0.005, 0.095, by = 0.01)
    k  <- match(g$tone[i], tones)
    f0 <- 130 + 12 * k + spk_eff[[g$speaker[i]]] + item_eff[[g$char[i]]] +
          (k - 2) * 400 * (t - 0.05) + 2500 * (k %% 2) * (t - 0.05)^2 + stats::rnorm(10, sd = 2)
    data.frame(token = paste(g$speaker[i], g$tone[i], g$char[i], g$rep[i], sep = "_"),
               speaker = g$speaker[i], tone = g$tone[i], char = g$char[i], time = t,
               f0 = f0, stringsAsFactors = FALSE)
  }))
  d$f0_st <- 12 * log2(d$f0 / 150)
  d$cluster <- as.integer(factor(d$tone))
  d$cluster_id <- d$cluster
  d
}

nx_set <- function(session, f0 = "f0_st", ...) {
  session$setInputs(model_dataset = "uploaded", model_token_var = "token", model_f0_var = f0,
                    model_time_var = "time", model_speaker_var = "speaker",
                    model_tone_var = "tone", model_degree = "2", ...)
}
nx_html <- function(x) paste(as.character(x$html), collapse = " ")
# The HTML entities read, and every run of white space one space
nx_text <- function(html) {
  for (p in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&#39;", "'"),
                 c("&amp;", "&"))) html <- gsub(p[1], p[2], html, fixed = TRUE)
  gsub("\\s+", " ", html)
}
# The text of a code block, unescaped, so it can be run
nx_code <- function(x) {
  html <- nx_html(x)
  code <- sub("(?s).*<code>(.*)</code>.*", "\\1", html, perl = TRUE)
  for (p in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&#39;", "'"),
                 c("&amp;", "&")))
    code <- gsub(p[1], p[2], code, fixed = TRUE)
  code
}
# The option a rendered sidebar selects in the <select> with this id
nx_selected <- function(ui, id) {
  html <- nx_html(ui)
  sel <- regmatches(html, regexpr(sprintf('(?s)<select id="%s".*?</select>', id), html, perl = TRUE))
  if (!length(sel)) return(NULL)
  m <- regmatches(sel, regexpr('<option value="[^"]*" selected>', sel))
  if (!length(m)) return(NULL)
  sub('<option value="([^"]*)" selected>', "\\1", m)
}

# An environment to run generated code in. library() there puts the
# package's exports in reach of that code only, so running it does not
# attach lmerTest, emmeans and the rest to the test session.
nx_run_env <- function(...) {
  pk  <- new.env(parent = globalenv())
  run <- new.env(parent = pk)
  run$library <- function(package, ...) {
    p <- as.character(substitute(package))
    if (p == "lmerTest") run$library(lme4)
    for (nm in getNamespaceExports(p)) assign(nm, getExportedValue(p, nm), envir = pk)
    invisible(p)
  }
  list2env(list(...), run)
  run
}
nx_eval <- function(code, run) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  for (e in parse(text = code, encoding = "UTF-8"))
    suppressMessages(suppressWarnings(withVisible(eval(e, run))))
  invisible(run)
}

# ---- The box ----------------------------------------------------------------

test_that("the Next steps box appears after a fit, with five links to tabs that exist", {
  env <- nx_env()
  # Count the box's renders: each one would reopen it after the user folded it
  n_box <- 0
  gb <- env$guide_box
  env$guide_box <- function(title, ..., open = TRUE) {
    if (identical(title, "Next steps with the coefficients")) n_box <<- n_box + 1
    gb(title, ..., open = open)
  }
  msgs <- list()
  shiny::testServer(nx_model(env, nx_data()), {
    session$sendCustomMessage <- function(type, message)
      msgs[[length(msgs) + 1]] <<- list(type, message)
    nx_set(session, model_item_var = "char")
    expect_error(output$model_next)                       # no fit yet
    session$setInputs(model_button = 1)
    raw  <- nx_html(output$model_next)
    html <- nx_text(raw)
    expect_match(html, "Next steps with the coefficients", fixed = TRUE)
    for (lead in c("Screen the tokens.", "Assess the fit.", "Test tone differences.",
                   "Classify tones.", "Explore unlabelled categories."))
      expect_match(html, paste0("<strong>", lead, "</strong>"), fixed = TRUE)
    expect_match(raw, "Xu &amp; Zhang, 2024", fixed = TRUE)
    expect_match(html, paste("Each row of the table holds one token's coefficients. Download it",
                             "from the sidebar, or analyse it further as outlined below. Code for",
                             "steps 1 to 4 is in"), fixed = TRUE)
    expect_match(gsub("<[^>]+>", "", html), "Show R code. The app does not run it.", fixed = TRUE)
    # Speaker x tone as the GCA tab writes it, and the measured SE ratio
    expect_match(html, paste("The random intercepts are for speaker, speaker \u00d7 tone and item,",
                             "and also for item \u00d7 tone when items occur in more than one",
                             "tone."), fixed = TRUE)
    expect_match(html, "standard errors were 2 to 4 times too small on the sample data",
                 fixed = TRUE)
    # The caveats, folded. Time says what 0 and 1 are on each setting.
    expect_match(html, '<details class="guide-box"> <summary[^>]*>Caveats', perl = TRUE)
    expect_match(gsub("<[^>]+>", "", html),
                 paste("Time is normalised within each token (see Time in the guide above).",
                       "The coefficients therefore carry no information about duration."),
                 fixed = TRUE)
    # The links, in the order of the text; each is a tab title in ui.R, so
    # the about_nav_target observer can switch to it
    tabs <- regmatches(html, gregexpr("F0 Analysis\\|[^']+'", html))[[1]]
    tabs <- sub("F0 Analysis\\|(.*)'", "\\1", tabs)
    expect_identical(tabs, c("Inspect", "Curate", "Model: GCA", "Cluster", "Model: GAMM"))
    expect_match(html, "window.scrollTo(0, 0); Shiny.setInputValue('about_nav_target'", fixed = TRUE)
    ui_src <- paste(readLines(system.file("app", "ui.R", package = "shinytone"), encoding = "UTF-8"),
                    collapse = "\n")
    expect_no_error(parse(text = ui_src, keep.source = FALSE))
    for (tab in tabs) expect_match(ui_src, sprintf('tabPanel("%s"', tab), fixed = TRUE)
    # The lead words in bold, and the code block's highlight and scroll margin
    expect_match(ui_src, "#model_next strong", fixed = TRUE)
    expect_match(ui_src, "watchForCode('model_next_code');", fixed = TRUE)
    expect_match(ui_src, "#model_next_code { scroll-margin-top: 80px; }", fixed = TRUE)
    # No space before the punctuation after a link
    expect_false(grepl("</a>\\s+[,.]", raw))
    # The Show R code link shows the code, never hides it, and scrolls to
    # the Next steps block
    expect_match(html, 'id="model_next_show_code"', fixed = TRUE)
    expect_false(model_code_visible())
    session$setInputs(model_next_show_code = 1)
    expect_true(model_code_visible())
    expect_true(any(vapply(msgs, identical, NA, list("scroll_to_id", "model_next_code"))))
    session$setInputs(model_next_show_code = 2)
    expect_true(model_code_visible())
    # Neither a refit nor a change of menu draws the box again
    expect_identical(n_box, 1)
    session$setInputs(model_degree = "3", model_button = 2)
    session$setInputs(model_item_var = "__none__", model_button = 3)
    expect_null(model_fit_item())
    session$setInputs(model_item_var = "char")
    session$setInputs(model_tone_var = "cluster")
    session$setInputs(model_f0_var = "f0")
    expect_match(nx_text(nx_html(output$model_next_notes)), "f0 is in Hz", fixed = TRUE)
    expect_identical(n_box, 1)
  })
})

test_that("the amber notes say what to change, and only when it applies", {
  env <- nx_env()
  notes_of <- function(out) nx_text(nx_html(out$model_next_notes))
  d <- nx_data()
  shiny::testServer(nx_model(env, d), {
    # No item picked, and the data has a word column
    nx_set(session, model_item_var = "__none__", model_button = 1)
    expect_match(notes_of(output), paste("No Item column is selected. Step 1 requires one, and",
                                         "steps 3 and 4 should use one."), fixed = TRUE)
    expect_match(notes_of(output), "Select it in the sidebar and fit again.", fixed = TRUE)
    expect_false(grepl("in Hz", notes_of(output)))
    # The item picked after the fit
    session$setInputs(model_item_var = "char")
    expect_match(notes_of(output), "Fit again to add <code>char</code> to the table.", fixed = TRUE)
    expect_false(grepl("No Item column", notes_of(output)))
    session$setInputs(model_button = 2)
    expect_false(grepl("Fit again", notes_of(output)))
    # Tone labels from Cluster
    session$setInputs(model_tone_var = "cluster", model_button = 3)
    expect_match(notes_of(output), "These tone labels come from Cluster", fixed = TRUE)
    expect_match(notes_of(output), "Use independently assigned labels for steps 3 and 4.",
                 fixed = TRUE)
    session$setInputs(model_tone_var = "cluster_id", model_button = 4)
    expect_match(notes_of(output), "These tone labels come from Cluster", fixed = TRUE)
    # f0 in Hz
    session$setInputs(model_tone_var = "tone", model_f0_var = "f0", model_button = 5)
    expect_match(notes_of(output), paste("f0 is in Hz, so the coefficients reflect each speaker's",
                                         "pitch level as well as tone."), fixed = TRUE)
    expect_false(grepl("Cluster", notes_of(output)))
  })
  # Data with no word column: nothing to choose, so no note
  shiny::testServer(nx_model(env, d[setdiff(names(d), "char")]), {
    nx_set(session, model_button = 1)
    expect_false(grepl("No Item column", notes_of(output)))
  })
})

# ---- The Item menu and the item in the table ---------------------------------

test_that("the Item menu starts on a word column, else on (none)", {
  env <- nx_env()
  d <- nx_data()
  shiny::testServer(nx_model(env, d), {
    expect_identical(nx_selected(output$ui_model, "model_item_var"), "char")
  })
  shiny::testServer(nx_model(env, d[setdiff(names(d), "char")]), {
    expect_identical(nx_selected(output$ui_model, "model_item_var"), "__none__")
  })
  # A landmark column named like an item is no item
  d2 <- d[setdiff(names(d), "char")]
  d2$syllable_start <- 0
  d2$syllable_t01 <- d2$time
  shiny::testServer(nx_model(env, d2), {
    expect_identical(nx_selected(output$ui_model, "model_item_var"), "__none__")
  })
})

test_that("the item goes into the table, the hover text, the download and the R code", {
  env <- nx_env()
  shiny::testServer(nx_model(env, nx_data()), {
    nx_set(session, model_item_var = "char", model_plot_x = "c1", model_plot_y = "c2",
           model_plot_z = "", model_button = 1, model_show_code = 1, model_filename = "coefs")
    res <- model_result()
    expect_identical(names(res), c("token", "speaker", "tone", "char", "c0", "c1", "c2"))
    expect_identical(model_fit_item(), "char")
    traces <- jsonlite::fromJSON(output$model_plot, simplifyVector = FALSE)$x$data
    expect_match(traces[[1]]$text[[1]], "<br>char: T1w", fixed = TRUE)
    expect_true("char" %in% names(utils::read.csv(output$model_download)))
    code <- nx_code(output$model_r_code)
    expect_match(code, "    char = pick_value(char, time, is.finite(f0_st)),", fixed = TRUE)
    expect_match(code, "  select(token, speaker, tone, char, c0, c1, c2)", fixed = TRUE)
    expect_match(code, "# Speaker, tone and item per token", fixed = TRUE)
    # "(none)": the code as before the menu
    session$setInputs(model_item_var = "__none__")
    code <- nx_code(output$model_r_code)
    expect_false(grepl("\\bchar\\b", code))
    expect_match(code, "  select(token, speaker, tone, c0, c1, c2)", fixed = TRUE)
    expect_match(code, "# Speaker and tone per token", fixed = TRUE)
    # An item that is the tone column counts as none
    session$setInputs(model_item_var = "tone", model_button = 2)
    expect_null(model_fit_item())
    expect_identical(names(model_result()), c("token", "speaker", "tone", "c0", "c1", "c2"))
  })
})

test_that("Show R code adds the Next steps block, and it runs after the tab's code", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("emmeans")
  env <- nx_env()
  d <- nx_data()
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  utils::write.csv(d, f, row.names = FALSE)
  shiny::testServer(nx_model(env, d), {
    session$setInputs(dataset_name = sub("\\.csv$", "", f))
    nx_set(session, model_item_var = "char", model_button = 1)
    expect_error(output$model_next_code)                  # Show R code is off
    session$setInputs(model_show_code = 1)
    html <- nx_text(nx_html(output$model_next_code))
    expect_match(html, "Next steps (optional)", fixed = TRUE)
    expect_match(html, paste("Code for steps 1 to 4 of the Next steps box. Run it after the",
                             "code above. The app runs none of it."), fixed = TRUE)
    main <- nx_code(output$model_r_code)
    nxt  <- nx_code(output$model_next_code)
    expect_false(grepl("Next steps", main, fixed = TRUE))
    expect_true(startsWith(nxt, "# ==== Next steps with the coefficients (optional) ===="))
    run <- nx_run_env()
    nx_eval(main, run)
    nx_eval(nxt, run)
    expect_s4_class(run$m_c1, "lmerModLmerTest")
    expect_length(run$tests, 3)
    expect_true(run$acc > run$chance)
    expect_equal(sum(run$conf), nrow(model_result()))
  })
})

# ---- model_next_code_text() ---------------------------------------------------

# The fit's table for a fixture, and the code built from it
nx_res <- function(d, item = "char", degree = 2, tone = "tone", f0 = "f0_st") {
  shinytone::fit_polynomial(d, f0 = f0, token = "token", time = "time", speaker = "speaker",
                            tone = tone, item = item, degree = degree, time_normalised = "no")
}
nx_build <- function(env, res, item = "char", degree = 2, tone = "tone", time = "time",
                     time_prenorm = FALSE, speaker = "speaker") {
  code <- env$model_next_code_text(res, token = "token", f0 = "f0_st", time = time,
                                   speaker = speaker, tone = tone, item = item, degree = degree,
                                   time_prenorm = time_prenorm)
  expect_silent(parse(text = code, keep.source = FALSE))
  code
}
lines_of <- function(code) strsplit(code, "\n", fixed = TRUE)[[1]]
# The comments read as running text, as the builder wraps them
flat <- function(code) gsub("\n# ", " ", code, fixed = TRUE)

test_that("3 or more speakers: speaker, speaker by tone and item terms, and a speaker x word LDA", {
  env <- nx_env()
  code <- nx_build(env, nx_res(nx_data()))
  rhs <- "tone + (1 | speaker) + (1 | speaker:tone) + (1 | char)"
  for (cf in c("c0", "c1", "c2"))
    expect_match(code, sprintf("m_%s <- lmer(%s ~ %s, data = results)", cf, cf, rhs), fixed = TRUE)
  expect_match(code, "library(lmerTest)", fixed = TRUE)
  expect_false(grepl("library(lme4)", code, fixed = TRUE))
  expect_match(code, 'lmer.df = "satterthwaite", lmerTest.limit = Inf', fixed = TRUE)
  expect_match(code, "# Three coefficients give three tests. Adjust for that (Holm).", fixed = TRUE)
  # The group model keeps the speaker by tone term
  expect_match(code, "#   c1 ~ tone * group + (1 | speaker) + (1 | speaker:tone) + (1 | char)",
               fixed = TRUE)
  expect_match(code, "# Without (1 | speaker:tone) the group test is far too liberal.", fixed = TRUE)
  expect_false(grepl("1 + tone | speaker", code, fixed = TRUE))
  # Step 1 and the LDA left out by speaker and word
  expect_match(code, "geom_text(size = 5", fixed = TRUE)
  expect_match(code, "group_by(char, tone)", fixed = TRUE)
  l <- trimws(lines_of(code))
  expect_true(all(c("for (s in unique(d$speaker)) {", "for (w in unique(d$char)) {",
                    "test <- d$speaker == s & d$char == w", "if (!any(test)) next",
                    "train <- droplevels(d[d$speaker != s & d$char != w, ])") %in% l))
  expect_match(flat(code), "So the accuracy is for speakers and words it has not seen.", fixed = TRUE)
  expect_match(code, 'chance <- max(table(d$tone)) / nrow(d)', fixed = TRUE)
  # Step 2 at degree 2, on the fit's rescale
  expect_match(code, "f0   = c0 + c1 * x + c2 * (3 * x^2 - 1) / 2)", fixed = TRUE)
  expect_match(code, "# Summarise. Where they part, the degree misses part of that tone's shape.",
               fixed = TRUE)
  expect_false(grepl("Degree 3 is the highest", code))
  expect_match(code, 'labs(x = "Normalised time (0 = first f0, 1 = last f0)", y = "f0_st")',
               fixed = TRUE)
  # Every line a comment wraps stays short
  expect_true(all(nchar(grep("^#", lines_of(code), value = TRUE)) <= 76))
})

test_that("2 speakers: no speaker by tone term and no group model; 1 speaker: no speaker term", {
  env <- nx_env()
  code <- nx_build(env, nx_res(nx_data(n_spk = 2)))
  expect_match(code, "m_c1 <- lmer(c1 ~ tone + (1 | speaker) + (1 | char), data = results)",
               fixed = TRUE)
  expect_false(grepl("+ (1 | speaker:tone)", code, fixed = TRUE))
  expect_match(flat(code), paste("With two speakers the models leave (1 | speaker:tone) out, so",
                                 "the tests are for these two speakers only."), fixed = TRUE)
  expect_false(grepl("speaker groups", code, fixed = TRUE))

  code <- nx_build(env, nx_res(nx_data(n_spk = 1)))
  expect_match(code, "m_c1 <- lmer(c1 ~ tone + (1 | char), data = results)", fixed = TRUE)
  expect_false(grepl("(1 | speaker", code, fixed = TRUE))
  expect_false(grepl("singular", code))
  expect_match(flat(code), paste("There is one speaker, so the models have no speaker terms,",
                                 "and the tests are for this speaker only."), fixed = TRUE)
  # One speaker: one word left out at a time
  l <- trimws(lines_of(code))
  expect_true(all(c("for (w in unique(d$char)) {", "test <- d$char == w",
                    "train <- droplevels(d[!test, ])") %in% l))
  expect_false(any(grepl("unique(d$speaker)", l, fixed = TRUE)))
  expect_match(code, 'd <- na.omit(results[, c("tone", "char", "c0", "c1", "c2")])', fixed = TRUE)
})

test_that("items that cross tones get the word term (1 | item:tone) too", {
  env <- nx_env()
  # The same syllables in every tone: the word is the syllable in a tone
  code <- nx_build(env, nx_res(nx_data(crossed = TRUE, n_item = 3)))
  rhs <- "tone + (1 | speaker) + (1 | speaker:tone) + (1 | char) + (1 | char:tone)"
  for (cf in c("c0", "c1", "c2"))
    expect_match(code, sprintf("m_%s <- lmer(%s ~ %s, data = results)", cf, cf, rhs), fixed = TRUE)
  expect_match(flat(code), paste("Items occur in more than one tone, so a word is an item in a",
                                 "tone, and (1 | char:tone) is the word. Keep it."), fixed = TRUE)
  expect_match(flat(code), "for speaker, for speaker by tone, for item and for item by tone",
               fixed = TRUE)
  expect_false(grepl("cannot be told apart", code))
  # The group model keeps it too, wrapped under 77 characters
  expect_match(code, paste0("#   c1 ~ tone * group + (1 | speaker) + (1 | speaker:tone) + (1 | char) +\n",
                            "#     (1 | char:tone)\n"), fixed = TRUE)
  expect_true(all(nchar(grep("^#", lines_of(code), value = TRUE)) <= 76))
  expect_match(code, "test <- d$speaker == s & d$char == w", fixed = TRUE)
  # One syllable in every tone: one item, and one word per tone. No item terms.
  code <- nx_build(env, nx_res(nx_data(crossed = TRUE, n_item = 1)))
  expect_match(code, "m_c1 <- lmer(c1 ~ tone + (1 | speaker) + (1 | speaker:tone), data = results)",
               fixed = TRUE)
  expect_match(flat(code), "Every token here is the same item, so the models leave (1 | char) out",
               fixed = TRUE)
})

test_that("a term with one token in each level is left out, as lmer would stop", {
  env <- nx_env()
  # Each speaker says each tone once (one word per tone)
  code <- nx_build(env, nx_res(nx_data(n_spk = 4, n_item = 1, reps = 1)))
  expect_match(code, "m_c1 <- lmer(c1 ~ tone + (1 | speaker), data = results)", fixed = TRUE)
  expect_match(flat(code), paste("Each speaker says each tone once here, so (1 | speaker:tone)",
                                 "would be the token itself. The models leave it out."), fixed = TRUE)
  expect_false(grepl("speaker groups", code, fixed = TRUE))
  # One speaker reads each word once: no random term left
  code <- nx_build(env, nx_res(nx_data(n_spk = 1, n_item = 3, reps = 1)))
  expect_match(code, "m_c1 <- lm(c1 ~ tone, data = results)", fixed = TRUE)
  expect_match(flat(code), "Each item occurs once here, so (1 | char) would be the token itself.",
               fixed = TRUE)
  expect_match(flat(code), "With no random term left, these are plain linear models.", fixed = TRUE)
  # Crossed syllables, each word once per speaker but read by 3 speakers:
  # the word term has 3 tokens a level, so it stays
  code <- nx_build(env, nx_res(nx_data(crossed = TRUE, n_item = 2, reps = 1)))
  expect_match(code, "(1 | char) + (1 | char:tone), data = results)", fixed = TRUE)
  # The data in place of the table (an item picked since the fit): tokens,
  # not rows, are counted
  d <- nx_data(n_spk = 4, n_item = 1, reps = 1)
  code <- nx_build(env, d)
  expect_match(code, "m_c1 <- lmer(c1 ~ tone + (1 | speaker), data = results)", fixed = TRUE)
})

test_that("an LDA training set with fewer than two tones guesses, and unlabelled counts wrong", {
  env <- nx_env()
  code <- nx_build(env, nx_res(nx_data()))
  l <- trimws(lines_of(code))
  i <- match("train <- droplevels(d[d$speaker != s & d$char != w, ])", l)
  expect_identical(sub("\\s*#.*", "", l[i + 1:4]),
                   c("if (nlevels(train$tone) < 2) {", "pred[test] <- levels(train$tone)[1]",
                     "next", "}"))
  expect_match(code, "acc    <- mean(!is.na(pred) & pred == d$tone)", fixed = TRUE)
  expect_match(code, 'conf <- table(labelled = d$tone, predicted = pred, useNA = "ifany")',
               fixed = TRUE)
})

test_that("one item per tone: no (1 | item), and the LDA leaves out speakers only", {
  env <- nx_env()
  code <- nx_build(env, nx_res(nx_data(n_item = 1)))
  expect_match(code, "m_c1 <- lmer(c1 ~ tone + (1 | speaker) + (1 | speaker:tone), data = results)",
               fixed = TRUE)
  expect_match(flat(code), "Each tone has one item here, so item and tone cannot be told apart.",
               fixed = TRUE)
  expect_match(flat(code), "So it leaves out one speaker at a time, and the accuracy is for these",
               fixed = TRUE)
  l <- trimws(lines_of(code))
  expect_true(all(c("for (s in unique(d$speaker)) {", "test <- d$speaker == s") %in% l))
  expect_false(any(grepl("unique(d$char)", l, fixed = TRUE)))
  # With one speaker too: plain linear models, each token left out in turn
  code <- nx_build(env, nx_res(nx_data(n_spk = 1, n_item = 1)))
  expect_match(code, "m_c1 <- lm(c1 ~ tone, data = results)", fixed = TRUE)
  expect_false(grepl("lmer", code, fixed = TRUE))
  expect_match(code, "tests <- lapply(models, joint_tests)\n", fixed = TRUE)
  expect_match(code, "lapply(models, emmeans, pairwise ~ tone)\n", fixed = TRUE)
  expect_match(code, "pred <- MASS::lda(tone ~ c0 + c1 + c2, data = d, CV = TRUE)$class", fixed = TRUE)
})

test_that("no item: step 1 asks for one, no (1 | item), the LDA leaves out speakers", {
  env <- nx_env()
  code <- nx_build(env, nx_res(nx_data(), item = NULL), item = NULL)
  expect_match(code, "# Step 1 needs an Item column. Choose it in the sidebar and fit again.",
               fixed = TRUE)
  expect_false(grepl("item_means", code))
  expect_match(code, "m_c1 <- lmer(c1 ~ tone + (1 | speaker) + (1 | speaker:tone), data = results)",
               fixed = TRUE)
  expect_match(flat(code), paste("No Item column is chosen, so the models have no (1 | item).",
                                 "Choose one in the sidebar and fit again."), fixed = TRUE)
  expect_match(flat(code), "the accuracy is for words the model has seen.", fixed = TRUE)
  expect_match(code, 'd <- na.omit(results[, c("speaker", "tone", "c0", "c1", "c2")])', fixed = TRUE)
  expect_match(code, "#   c1 ~ tone * group + (1 | speaker) + (1 | speaker:tone)\n", fixed = TRUE)
})

test_that("degree 1 and 3 change the coefficients, step 2's curve and the number of tests", {
  env <- nx_env()
  d <- nx_data()
  code <- nx_build(env, nx_res(d, degree = 1), degree = 1)
  expect_match(code, "f0   = c0 + c1 * x)", fixed = TRUE)
  expect_match(code, "# Two coefficients give two tests.", fixed = TRUE)
  expect_match(code, "MASS::lda(tone ~ c0 + c1, data = train)", fixed = TRUE)
  expect_false(grepl("\\bc2\\b", code))
  code <- nx_build(env, nx_res(d, degree = 3), degree = 3)
  expect_match(code, "c2 * (3 * x^2 - 1) / 2 + c3 * (5 * x^3 - 3 * x) / 2)", fixed = TRUE)
  expect_match(code, "# Degree 3 is the highest here; Model: GAMM can follow more complex shapes.",
               fixed = TRUE)
  expect_match(code, "# Four coefficients give four tests.", fixed = TRUE)
  expect_match(code, "m_c3 <- lmer(c3 ~", fixed = TRUE)
})

test_that("one tone: no steps 3 and 4", {
  env <- nx_env()
  code <- nx_build(env, nx_res(nx_data(tones = "T1")))
  expect_true(endsWith(code, "# Steps 3 and 4 need at least two tones.\n"))
  expect_false(grepl("lmer|lda", code))
})

test_that("text tones get the app's order, and a tone column named otherwise is renamed", {
  env <- nx_env()
  d <- nx_data(tones = c("T2", "T10", "T1"))
  code <- nx_build(env, nx_res(d))
  expect_match(code, "results$tone <- factor(results$tone, levels = shinytone::sort_tones(results$tone))",
               fixed = TRUE)
  code <- nx_build(env, nx_res(nx_data()))
  expect_match(code, "results$tone <- as.factor(results$tone)", fixed = TRUE)
  expect_false(grepl('names(observed)', code, fixed = TRUE))
  d$Tone <- d$tone
  code <- nx_build(env, nx_res(d, tone = "Tone"), tone = "Tone")
  expect_match(code, 'names(observed)[names(observed) == "tone"] <- "Tone"', fixed = TRUE)
  expect_match(code, "observed$Tone <- factor(observed$Tone, levels = levels(results$Tone))",
               fixed = TRUE)
  expect_match(code, "(1 | speaker:Tone)", fixed = TRUE)
})

test_that("column names that are not syntactic go in backticks", {
  env <- nx_env()
  d <- nx_data()
  names(d)[names(d) == "tone"] <- "my tone"
  names(d)[names(d) == "char"] <- "word id"
  res <- nx_res(d, item = "word id", tone = "my tone")
  code <- nx_build(env, res, item = "word id", tone = "my tone")
  expect_match(code, "m_c1 <- lmer(c1 ~ `my tone` + (1 | speaker) + (1 | speaker:`my tone`) + (1 | `word id`), data = results)",
               fixed = TRUE)
  expect_match(code, "group_by(`word id`, `my tone`)", fixed = TRUE)
  expect_match(code, 'd <- na.omit(results[, c("speaker", "my tone", "word id", "c0", "c1", "c2")])',
               fixed = TRUE)
  expect_match(code, "x$`model term` == \"my tone\"", fixed = TRUE)
})

test_that("step 2's time axis says what 0 and 1 are for the time setting", {
  env <- nx_env()
  res <- nx_res(nx_data())
  lab <- function(code) sub('.*labs\\(x = "([^"]*)".*', "\\1",
                            grep('labs(x = "', lines_of(code), fixed = TRUE, value = TRUE)[2])
  expect_identical(lab(nx_build(env, res)), "Normalised time (0 = first f0, 1 = last f0)")
  expect_identical(lab(nx_build(env, res, time = "token_t01", time_prenorm = TRUE)),
                   "Normalised time (0 = first f0, 1 = last f0)")
  code <- nx_build(env, res, time = "time_prop", time_prenorm = TRUE)
  expect_identical(lab(code), "Normalised time (0 and 1 = first and last frames of the region)")
  expect_match(flat(code), "the first and last frames of the extracted region", fixed = TRUE)
  expect_identical(lab(nx_build(env, res, time = "tnorm", time_prenorm = TRUE)),
                   "tnorm (0 to 1, used as it is)")
})

# ---- Running the code ---------------------------------------------------------

test_that("the code runs on the sample data: models, tests and the LDA", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("emmeans")
  env <- nx_env()
  sample_f0 <- get(utils::data("sample_f0", package = "shinytone", envir = environment()))
  # Six speakers keep the run short; the rules are those of the whole sample
  dat <- sample_f0[sample_f0$speaker %in% unique(sample_f0$speaker)[1:6], ]
  dat <- suppressMessages(shinytone::normalise_f0(dat, f0 = "f0_Hz", speaker = "speaker",
                                                  tone = "tone"))
  res <- suppressMessages(shinytone::fit_polynomial(dat, f0 = "f0_st", item = "char"))
  code <- env$model_next_code_text(res, token = "token", f0 = "f0_st", time = "time",
                                   speaker = "speaker", tone = "tone", item = "char")
  run <- nx_eval(code, nx_run_env(results = res, dat = dat, `%>%` = dplyr::`%>%`,
                                  group_by = dplyr::group_by, summarise = dplyr::summarise,
                                  across = dplyr::across, mutate = dplyr::mutate))
  expect_s4_class(run$m_c0, "lmerModLmerTest")
  expect_identical(names(run$tests), c("c0", "c1", "c2"))
  p <- vapply(run$tests, function(x) x$p.value, 0)
  expect_true(all(p < 0.05))
  expect_identical(levels(run$observed$tone), as.character(1:6))
  expect_true(run$acc > run$chance && run$acc < 1)
  expect_equal(sum(run$conf), nrow(stats::na.omit(res)))
  expect_identical(dim(run$conf), c(6L, 6L))
})

test_that("the code runs without an item, and with plain linear models", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("emmeans")
  env <- nx_env()
  dplyr_fns <- list(`%>%` = dplyr::`%>%`, group_by = dplyr::group_by,
                    summarise = dplyr::summarise, across = dplyr::across, mutate = dplyr::mutate)
  d <- nx_data(n_spk = 4)
  res <- nx_res(d, item = NULL)
  code <- env$model_next_code_text(res, token = "token", f0 = "f0_st", time = "time",
                                   speaker = "speaker", tone = "tone", item = NULL)
  run <- nx_eval(code, do.call(nx_run_env, c(list(results = res, dat = d), dplyr_fns)))
  expect_length(run$tests, 3)
  expect_equal(sum(run$conf), nrow(res))
  # One speaker and one word per tone: lm(), each token left out in turn
  d <- nx_data(n_spk = 1, n_item = 1, reps = 4)
  res <- nx_res(d)
  code <- env$model_next_code_text(res, token = "token", f0 = "f0_st", time = "time",
                                   speaker = "speaker", tone = "tone", item = "char")
  run <- nx_eval(code, do.call(nx_run_env, c(list(results = res, dat = d), dplyr_fns)))
  expect_s3_class(run$m_c1, "lm")
  expect_equal(sum(run$conf), nrow(res))
})
