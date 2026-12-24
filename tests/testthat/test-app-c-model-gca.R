# The Model and GCA tabs (inst/app/ui/model_ui.R, gca_ui.R) and the Start
# page: the token and f0 pickers default to the Start-page columns and keep
# the user's own pick, a data_version bump clears the fit, and Show R code
# starts with the Start-page steps (read_data_code() with start_settings).

# global.R's definitions and the two modules, with the exports of the
# packages the app attaches, as in the running app. No CJK font lookup.
mg_env <- function() {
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
  for (f in c("model_ui.R", "gca_ui.R")) sys.source(file.path(app, "ui", f), env, keep.source = FALSE)
  env
}

# A module bound to its extra reactives, for shiny::testServer(). Every
# argument after `session` is given, the three Start-page ones included.
mg_bind <- function(env, name, ...) {
  bound <- function(input, output, session) NULL
  body(bound) <- body(env[[name]])
  environment(bound) <- list2env(list(...), parent = env)
  bound
}
# `d` is the data or a reactiveVal holding it; testServer()'s expression sees
# the module's own variables but not these arguments, so a test that changes
# them keeps its own reactiveVal.
mg_rv <- function(x) if (is.function(x)) x else shiny::reactiveVal(x)
mg_model <- function(env, d, start_cols = NULL, data_version = NULL, start_settings = NULL,
                     normalised = NULL) {
  mg_bind(env, "model_ui", dataset = mg_rv(d),
          normalised_data = shiny::reactiveVal(normalised), curated_data = NULL,
          cluster_data = NULL, curated_norm_data = NULL, start_cols = start_cols,
          data_version = data_version, start_settings = start_settings)
}
mg_gca <- function(env, d, start_cols = NULL, data_version = NULL, start_settings = NULL,
                   gca_pred_data = NULL) {
  mg_bind(env, "gca_ui", dataset = mg_rv(d),
          normalised_data = shiny::reactiveVal(NULL), gca_pred_data = mg_rv(gca_pred_data),
          curated_data = NULL, cluster_data = NULL, curated_norm_data = NULL,
          start_cols = start_cols, data_version = data_version, start_settings = start_settings)
}

# The option a rendered sidebar selects in the <select> with this id.
mg_selected <- function(ui, id) {
  html <- paste(as.character(ui$html), collapse = "")
  sel <- regmatches(html, regexpr(sprintf('(?s)<select id="%s".*?</select>', id), html, perl = TRUE))
  if (!length(sel)) return(NULL)
  m <- regmatches(sel, regexpr('<option value="[^"]*" selected>', sel))
  if (!length(m)) return(NULL)
  sub('<option value="([^"]*)" selected>', "\\1", m)
}
mg_html <- function(x) paste(as.character(x$html), collapse = "")
# The text of the R code block, unescaped, so it can be run.
mg_code <- function(x) {
  html <- mg_html(x)
  code <- sub("(?s).*<code>(.*)</code>.*", "\\1", html, perl = TRUE)
  for (p in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&#39;", "'"),
                 c("&amp;", "&")))
    code <- gsub(p[1], p[2], code, fixed = TRUE)
  code
}

# Long-format f0, 10 ms frames: 3 speakers x 2 tones x 2 items x 2 repetitions.
# f0_corrected and f0_rapt have f0 on every row; f0 lacks it on two rows.
mg_data <- function() {
  set.seed(3)
  g <- expand.grid(speaker = c("S1", "S2", "S3"), tone = c("T1", "T2"), item = c("w1", "w2"),
                   rep = 1:2, stringsAsFactors = FALSE)
  d <- do.call(rbind, lapply(seq_len(nrow(g)), function(i) {
    t   <- seq(0.005, 0.095, by = 0.01)
    up  <- if (g$tone[i] == "T1") 1 else -1
    f0  <- 150 + 30 * (g$tone[i] == "T2") + 400 * up * t + 2000 * (t - 0.05)^2 +
           stats::rnorm(10, sd = 2)
    tok <- paste(g$speaker[i], g$tone[i], g$item[i], g$rep[i], sep = "_")
    data.frame(token = tok, filename = paste0(tok, ".wav"), speaker = g$speaker[i],
               tone = g$tone[i], item = g$item[i], time = t, f0 = f0, f0_corrected = f0,
               f0_rapt = f0 + 1, stringsAsFactors = FALSE)
  }))
  d$f0[c(1, 15)] <- NA
  d
}

mg_set_model <- function(session, f0 = "f0_corrected", ...) {
  session$setInputs(model_dataset = "uploaded", model_token_var = "token", model_f0_var = f0,
                    model_time_var = "time", model_speaker_var = "speaker",
                    model_tone_var = "tone", model_degree = "2", ...)
}
# A small GCA model: a by-speaker intercept, and Speaker x tone only with
# `st = TRUE` (the sidebar ticks it by default).
mg_set_gca <- function(session, f0 = "f0_corrected", st = FALSE, ...) {
  session$setInputs(gca_dataset = "uploaded", gca_token_var = "token", gca_f0_var = f0,
                    gca_time_var = "time", gca_speaker_var = "speaker", gca_tone_var = "tone",
                    gca_item_var = "item", gca_degree = "2", gca_ri_speaker = TRUE,
                    gca_ri_item = FALSE, gca_rs_speaker = FALSE, gca_rs_item = FALSE,
                    gca_rs_speaker_tone = st, ...)
}

test_that("Model and GCA default to the Start page's token and f0 columns", {
  env <- mg_env()
  d <- mg_data()
  # Without the Start columns (an older call): the guesses as before
  shiny::testServer(mg_model(env, d), {
    ui <- output$ui_model
    expect_identical(mg_selected(ui, "model_token_var"), "token")
    expect_identical(mg_selected(ui, "model_f0_var"), "f0")
    expect_identical(mg_selected(ui, "model_time_var"), "time")
  })

  sc <- shiny::reactiveVal(list(token = "token", time = "time", f0 = "f0_corrected"))
  norm <- transform(d, f0_lz = as.numeric(scale(f0_corrected)))
  shiny::testServer(mg_model(env, d, start_cols = sc, data_version = shiny::reactiveVal(0L),
                             normalised = norm), {
    ui <- output$ui_model
    expect_identical(mg_selected(ui, "model_token_var"), "token")
    expect_identical(mg_selected(ui, "model_f0_var"), "f0_corrected")   # not the raw f0
    expect_identical(mg_selected(ui, "model_time_var"), "time")
    # The browser sends back what it was given; pickers left there follow
    # the Start page.
    mg_set_model(session)
    sc(list(token = "filename", time = "time", f0 = "f0_rapt"))
    session$flushReact()
    ui <- output$ui_model
    expect_identical(mg_selected(ui, "model_token_var"), "filename")
    expect_identical(mg_selected(ui, "model_f0_var"), "f0_rapt")
    # A normalised column keeps its priority over the screened column
    session$setInputs(model_token_var = "filename", model_f0_var = "f0_rapt",
                      model_dataset = "normalised")
    ui <- output$ui_model
    expect_identical(mg_selected(ui, "model_f0_var"), "f0_lz")
    expect_identical(mg_selected(ui, "model_token_var"), "filename")
  })

  sc <- shiny::reactiveVal(list(token = "token", time = "time", f0 = "f0_corrected"))
  shiny::testServer(mg_gca(env, d, start_cols = sc, data_version = shiny::reactiveVal(0L)), {
    ui <- output$ui_gca
    expect_identical(mg_selected(ui, "gca_token_var"), "token")
    expect_identical(mg_selected(ui, "gca_f0_var"), "f0_corrected")
    expect_identical(mg_selected(ui, "gca_time_var"), "time")
    expect_identical(mg_selected(ui, "gca_item_var"), "item")
    mg_set_gca(session)
    sc(list(token = "filename", time = "time", f0 = "f0_rapt"))
    session$flushReact()
    ui <- output$ui_gca
    expect_identical(mg_selected(ui, "gca_token_var"), "filename")
    expect_identical(mg_selected(ui, "gca_f0_var"), "f0_rapt")
  })
})

test_that("Model and GCA keep the user's own column while the data still has it", {
  env <- mg_env()
  d <- mg_data()
  for (tab in c("model", "gca")) {
    sc <- shiny::reactiveVal(list(token = "token", time = "time", f0 = "f0_corrected"))
    ds <- shiny::reactiveVal(d)
    srv <- if (tab == "model") mg_model(env, ds, start_cols = sc)
           else mg_gca(env, ds, start_cols = sc)
    shiny::testServer(srv, {
      ui_id <- paste0("ui_", tab)
      id <- function(x) paste0(tab, "_", x)
      set <- if (tab == "model") mg_set_model else mg_set_gca
      output[[ui_id]]
      set(session)
      expect_null(output[[id("f0_note")]])
      # The user's own picks: the raw f0 and the speaker as the tone
      do.call(session$setInputs, stats::setNames(list("f0", "speaker"), id(c("f0_var", "tone_var"))))
      expect_match(mg_html(output[[id("f0_note")]]),
                   "f0 has 2 rows without f0. The Start page screens f0_corrected.",
                   fixed = TRUE, info = tab)
      sc(list(token = "filename", time = "time", f0 = "f0_rapt"))
      session$flushReact()
      ui <- output[[ui_id]]
      expect_identical(mg_selected(ui, id("f0_var")), "f0", info = tab)
      expect_identical(mg_selected(ui, id("tone_var")), "speaker", info = tab)
      expect_identical(mg_selected(ui, id("token_var")), "filename", info = tab)  # not the user's
      expect_match(mg_html(output[[id("f0_note")]]), "The Start page screens f0_rapt.",
                   fixed = TRUE, info = tab)
      # Once the data no longer has it, the default comes back
      ds(d[, names(d) != "f0"])
      session$flushReact()
      expect_identical(mg_selected(output[[ui_id]], id("f0_var")), "f0_rapt", info = tab)
    })
  }
})

test_that("Model and GCA keep the user's pick when the Start default changes and changes back", {
  env <- mg_env()
  d <- mg_data()
  for (tab in c("model", "gca")) {
    sc <- shiny::reactiveVal(list(token = "token", time = "time", f0 = "f0_corrected"))
    srv <- if (tab == "model") mg_model(env, d, start_cols = sc) else mg_gca(env, d, start_cols = sc)
    shiny::testServer(srv, {
      ui_id <- paste0("ui_", tab)
      f0_id <- paste0(tab, "_f0_var")
      output[[ui_id]]
      (if (tab == "model") mg_set_model else mg_set_gca)(session)
      # The user's own pick: the raw f0
      do.call(session$setInputs, stats::setNames(list("f0"), f0_id))
      # The Start f0 passes through the user's column and back
      sc(list(token = "token", time = "time", f0 = "f0"))
      session$flushReact()
      expect_identical(mg_selected(output[[ui_id]], f0_id), "f0", info = tab)
      sc(list(token = "token", time = "time", f0 = "f0_corrected"))
      session$flushReact()
      expect_identical(mg_selected(output[[ui_id]], f0_id), "f0", info = tab)
      # Picking the default again makes the menu follow the Start page
      do.call(session$setInputs, stats::setNames(list("f0_corrected"), f0_id))
      sc(list(token = "token", time = "time", f0 = "f0_rapt"))
      session$flushReact()
      expect_identical(mg_selected(output[[ui_id]], f0_id), "f0_rapt", info = tab)
    })
  }
})

test_that("a data_version bump or a new upload clears the Model fit", {
  env <- mg_env()
  d <- mg_data()
  dv <- shiny::reactiveVal(0L)
  shiny::testServer(mg_model(env, d, data_version = dv), {
    mg_set_model(session, model_button = 1)
    expect_equal(nrow(model_result()), 24L)
    expect_match(mg_html(output$model_summary), "Tokens fitted: 24 / 24", fixed = TRUE)
    dv(1L)
    session$flushReact()
    expect_null(model_result())
    expect_error(output$model_summary)
    session$setInputs(model_button = 2)
    expect_false(is.null(model_result()))
    session$setInputs(uploadfile = list(name = "next.csv"))
    expect_null(model_result())
  })
  # An older harness that binds the body without the three Start-page
  # arguments: they count as left out, and a new upload still clears the fit
  old <- mg_bind(env, "model_ui", dataset = shiny::reactiveVal(d),
                 normalised_data = shiny::reactiveVal(NULL), curated_data = NULL,
                 cluster_data = NULL, curated_norm_data = NULL)
  shiny::testServer(old, {
    expect_identical(mg_selected(output$ui_model, "model_f0_var"), "f0")
    mg_set_model(session, model_button = 1, model_show_code = 1)
    expect_false(is.null(model_result()))
    expect_no_match(mg_code(output$model_r_code), "stopifnot(", fixed = TRUE)
    session$setInputs(uploadfile = list(name = "next.csv"))
    expect_null(model_result())
  })
})

test_that("a data_version bump clears the GCA fit, table, plot and comparisons", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("emmeans")
  env <- mg_env()
  d <- mg_data()
  dv <- shiny::reactiveVal(0L)
  pred <- shiny::reactiveVal(NULL)
  shiny::testServer(mg_gca(env, d, data_version = dv, gca_pred_data = pred), {
    mg_set_gca(session, st = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    # The comparisons are made when first shown
    expect_null(gca_pairwise())
    session$setInputs(gca_show_pairwise = 1)
    fit_state <- function() list(gca_model(), gca_fixef_table(), gca_plot_data(), gca_obs_data(),
                                 gca_formula_str(), gca_tone_estimates(), gca_pairwise(),
                                 gca_speaker_tone(), gca_item_tone(), gca_fit_info())
    expect_false(any(vapply(fit_state(), is.null, logical(1))))
    expect_false(is.null(pred()))
    dv(1L)
    session$flushReact()
    expect_true(all(vapply(fit_state(), is.null, logical(1))))
    expect_null(gca_convergence_warning())
    expect_error(output$gca_summary)
  })
  # An older harness without the three Start-page arguments still fits
  old <- mg_bind(env, "gca_ui", dataset = shiny::reactiveVal(d),
                 normalised_data = shiny::reactiveVal(NULL), gca_pred_data = shiny::reactiveVal(NULL),
                 curated_data = NULL, cluster_data = NULL, curated_norm_data = NULL)
  shiny::testServer(old, {
    expect_identical(mg_selected(output$ui_gca, "gca_f0_var"), "f0")
    mg_set_gca(session)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    expect_false(is.null(gca_model()))
    session$setInputs(uploadfile = list(name = "next.csv"))
    expect_null(gca_model())
  })
})

# A CSV with rows without f0 in f0_corrected at the token edges, and the
# settings the Start page gives read_data_code() for it with removal ticked.
mg_padded_csv <- function() {
  d <- mg_data()
  d$f0_corrected[d$time < 0.01 | d$time > 0.09] <- NA
  d$f0_corrected[d$token == "S1_T1_w1_1" & abs(d$time - 0.045) < 1e-9] <- NA   # a gap
  f <- tempfile(fileext = ".csv")
  utils::write.csv(d, f, row.names = FALSE, na = "")
  raw <- shinytone::zero_hz_to_na(shinytone::read_csv_utf8(f, stringsAsFactors = FALSE,
                                                           na.strings = c("NA", "--undefined--")))
  scr <- shinytone::screen_f0_rows(raw, token = "token", time = "time", f0 = "f0_corrected")
  s <- attr(scr, "summary")
  settings <- list(
    version = as.character(utils::packageVersion("shinytone")), zero_hz = NULL,
    dropped = NULL, metadata = NULL, durations = list(),
    screen = list(token = "token", time = "time", f0 = "f0_corrected", unvoiced = NULL,
                  action = "remove", min_run = 1, rows = nrow(raw),
                  without = s[["rows_without_f0"]], summary = s, rows_after = s[["rows_after"]],
                  gaps_marked = 0, short_rows = 0))
  data <- suppressMessages(shinytone::drop_rows_without_f0(raw, token = "token", time = "time",
                                                           f0 = "f0_corrected"))
  list(file = f, name = sub("\\.csv$", "", f), settings = settings, data = data)
}

test_that("Model's R code starts with the Start-page steps and reproduces the fit", {
  env <- mg_env()
  p <- mg_padded_csv()
  start <- paste(env$read_data_code(paste0(p$name, ".csv"), start = p$settings), collapse = "\n")
  shiny::testServer(mg_model(env, p$data, start_settings = shiny::reactive(p$settings)), {
    session$setInputs(dataset_name = p$name)
    mg_set_model(session, model_show_code = 1)
    code <- mg_code(output$model_r_code)
    expect_true(startsWith(code, paste0("library(dplyr)\n\n", start, "\n\n")))
    at <- vapply(c("stopifnot(utils::packageVersion", "read_csv_utf8(", "zero_hz_to_na(dat)",
                   "screen_f0_rows(dat", "drop_rows_without_f0(dat", "legendre_basis <-"),
                 function(x) regexpr(x, code, fixed = TRUE)[[1]], numeric(1))
    expect_true(all(at > 0))
    expect_false(is.unsorted(at))
    expect_match(code, 'drop_rows_without_f0(dat, token = "token", time = "time", f0 = "f0_corrected")',
                 fixed = TRUE)

    # Run it: the same rows as the app's data, and the same coefficients
    run <- new.env(parent = globalenv())
    suppressMessages(eval(parse(text = code, encoding = "UTF-8"), run))
    expect_equal(nrow(run$dat), nrow(p$data))
    expect_false(anyNA(run$dat$f0_corrected))
    session$setInputs(model_button = 1)
    app <- as.data.frame(model_result())
    got <- as.data.frame(run$results)
    got <- got[match(app$token, got$token), ]
    for (cn in c("c0", "c1", "c2")) expect_equal(got[[cn]], app[[cn]], tolerance = 1e-8)
  })
  # Without start_settings: the read lines only, as before
  shiny::testServer(mg_model(env, p$data), {
    session$setInputs(dataset_name = p$name)
    mg_set_model(session, model_show_code = 1)
    code <- mg_code(output$model_r_code)
    old <- paste(env$read_data_code(paste0(p$name, ".csv")), collapse = "\n")
    expect_true(startsWith(code, paste0("library(dplyr)\n\n", old, "\n\n# Legendre")))
    expect_no_match(code, "stopifnot(", fixed = TRUE)
  })
})

test_that("GCA's R code starts with the Start-page steps and reproduces the fit", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("emmeans")
  env <- mg_env()
  p <- mg_padded_csv()
  start <- paste(env$read_data_code(paste0(p$name, ".csv"), start = p$settings), collapse = "\n")
  shiny::testServer(mg_gca(env, p$data, start_settings = shiny::reactive(p$settings)), {
    session$setInputs(dataset_name = p$name)
    mg_set_gca(session, gca_show_code = 1)
    code <- mg_code(output$gca_r_code)
    expect_true(startsWith(code, paste0("library(dplyr)\nlibrary(lme4)\n\n", start, "\n\n")))
    at <- vapply(c("stopifnot(utils::packageVersion", "read_csv_utf8(", "drop_rows_without_f0(dat",
                   "poly_matrix <-", "model <- lmer("),
                 function(x) regexpr(x, code, fixed = TRUE)[[1]], numeric(1))
    expect_true(all(at > 0))
    expect_false(is.unsorted(at))

    run <- new.env(parent = globalenv())
    suppressWarnings(suppressMessages(eval(parse(text = code, encoding = "UTF-8"), run)))
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    expect_equal(unname(lme4::fixef(run$model)), unname(lme4::fixef(gca_model())),
                 tolerance = 1e-6)
  })
  shiny::testServer(mg_gca(env, p$data), {
    session$setInputs(dataset_name = p$name)
    mg_set_gca(session, gca_show_code = 1)
    code <- mg_code(output$gca_r_code)
    old <- paste(env$read_data_code(paste0(p$name, ".csv")), collapse = "\n")
    expect_true(startsWith(code, paste0("library(dplyr)\nlibrary(lme4)\n\n", old, "\n\n")))
    expect_no_match(code, "stopifnot(", fixed = TRUE)
  })
})

test_that("in the app, Model and GCA follow the Start page and clear on its changes", {
  s <- start_server()
  app <- system.file("app", package = "shinytone")
  # The real Model and GCA tabs instead of the stubs, with the packages the
  # app attaches (dplyr after shiny, as in server.R)
  pkgs <- parent.env(s$env)
  for (p in c("ggplot2", "dplyr"))
    for (nm in getNamespaceExports(p)) assign(nm, getExportedValue(p, nm), envir = pkgs)
  for (f in c("model_ui.R", "gca_ui.R")) sys.source(file.path(app, "ui", f), s$env, keep.source = FALSE)

  # F0 Correction's file: f0 is the tracker's, f0_corrected the corrected
  # track, which fills one row inside S1_a that the tracker missed.
  fx <- start_padded_fixture()
  fx$f0_corrected <- fx$f0
  fx$f0_corrected[fx$token == "S1_a" & is.na(fx$f0)][3] <- 205
  f <- start_write_csv(fx)
  shiny::testServer(s$server, {
    session$setInputs(uploadfile = start_upload(f, "padded.csv"), dataset_name = sub("\\.csv$", "", f))
    expect_identical(start_cols()$f0, "f0_corrected")
    expect_identical(mg_selected(output$ui_model, "model_f0_var"), "f0_corrected")
    expect_identical(mg_selected(output$ui_model, "model_token_var"), "token")
    expect_identical(mg_selected(output$ui_gca, "gca_f0_var"), "f0_corrected")
    expect_identical(mg_selected(output$ui_gca, "gca_token_var"), "token")

    # The raw f0 still lacks f0 on the row the correction filled
    mg_set_model(session, f0 = "f0")
    expect_match(mg_html(output$model_f0_note),
                 "f0 has 1 row without f0. The Start page screens f0_corrected.", fixed = TRUE)
    session$setInputs(model_f0_var = "f0_corrected", model_button = 1)
    expect_match(mg_html(output$model_summary), "Tokens fitted: 4 / 4", fixed = TRUE)
    session$setInputs(model_show_code = 1, gca_show_code = 1)
    mg_set_gca(session)
    for (code in list(mg_code(output$model_r_code), mg_code(output$gca_r_code))) {
      expect_match(code, "stopifnot(utils::packageVersion(\"shinytone\")", fixed = TRUE)
      expect_match(code, paste0('dat <- shinytone::drop_rows_without_f0(dat, token = "token", ',
                                'time = "time", f0 = "f0_corrected")'), fixed = TRUE)
    }

    # Unticking the removal changes the rows: the fit is cleared and the
    # R code says the rows are kept
    session$setInputs(screen_remove = FALSE)
    expect_identical(data_version(), 1L)
    expect_error(output$model_summary)
    expect_match(mg_code(output$model_r_code), "stay (removal unticked)", fixed = TRUE)
    expect_no_match(mg_code(output$gca_r_code), "drop_rows_without_f0(dat", fixed = TRUE)
  })
})

# Disyllabic tokens, 10 ms frames, with a syllable tier (two parts per
# token) and a word tier (one part per token). Rows without f0 at both
# edges and at the syllable boundary. The 0-1 axes come from the package's
# builders, from the first f0 to the last.
mg_disyllabic <- function() {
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

test_that("Model and GCA count the parts of a tier: one part per token is a whole-token axis", {
  env <- mg_env()
  d <- mg_disyllabic()
  expect_identical(env$t01_parts(d, "syllable_t01", "token"), 2L)
  expect_identical(env$t01_parts(d, "word_t01", "token"), 1L)
  # A copy of syllable_t01 under a name whose set has no columns: the parts
  # cannot be counted, so it counts as several
  d$syl_t01 <- d$syllable_t01
  nudge <- "Are you modelling a multisyllabic time axis?"
  for (tab in c("model", "gca")) {
    srv <- if (tab == "model") mg_model(env, d) else mg_gca(env, d)
    set <- if (tab == "model") mg_set_model else mg_set_gca
    ms_id <- paste0(tab, "_multisyl_note")
    tn_id <- paste0(tab, "_timenorm_note")
    tv_id <- paste0(tab, "_time_var")
    shiny::testServer(srv, {
      set(session, f0 = "f0")
      # The stacked syllable tier is the default Time (two parts per token)
      expect_identical(mg_selected(output[[paste0("ui_", tab)]], tv_id), "syllable_tseq")
      for (v in c("syllable_t01", "syllable_tseq", "syllable_tbound", "syl_t01")) {
        do.call(session$setInputs, stats::setNames(list(v), tv_id))
        expect_match(mg_html(output[[ms_id]]), nudge, fixed = TRUE, info = paste(tab, v))
        expect_null(output[[tn_id]])
      }
      # One part per token: no nudge, and the blue note, which says where 0
      # and 1 fall
      do.call(session$setInputs, stats::setNames(list("word_t01"), tv_id))
      expect_null(output[[ms_id]])
      note <- mg_html(output[[tn_id]])
      expect_match(note, "<code>word_t01</code> is already on 0&ndash;1", fixed = TRUE)
      expect_match(note, "its name marks a 0&ndash;1 axis", fixed = TRUE)
      expect_match(note, "each word&rsquo;s first and last f0", fixed = TRUE)
      expect_null(output[[paste0(tab, "_track_edges")]])
      # word_tseq is word_t01 here: no nudge, and the note by its values
      do.call(session$setInputs, stats::setNames(list("word_tseq"), tv_id))
      expect_null(output[[ms_id]])
      expect_match(mg_html(output[[tn_id]]), "<code>word_tseq</code> looks already on 0&ndash;1",
                   fixed = TRUE)
      # So is word_tbound (one part per token)
      do.call(session$setInputs, stats::setNames(list("word_tbound"), tv_id))
      expect_null(output[[ms_id]])
      expect_match(mg_html(output[[tn_id]]), "<code>word_tbound</code> looks already on 0&ndash;1",
                   fixed = TRUE)
      do.call(session$setInputs, stats::setNames(list("token_t01"), tv_id))
      expect_null(output[[ms_id]])
      expect_match(mg_html(output[[tn_id]]), "each token&rsquo;s first and last f0", fixed = TRUE)
    })
  }

  # Only the word tier: the Time menu picks word_t01, not word_tseq
  w <- d[, setdiff(names(d), c(grep("^syl", names(d), value = TRUE), "token_t01"))]
  shiny::testServer(mg_model(env, w), {
    expect_identical(mg_selected(output$ui_model, "model_time_var"), "word_t01")
  })
  shiny::testServer(mg_gca(env, w), {
    expect_identical(mg_selected(output$ui_gca, "gca_time_var"), "word_t01")
  })
})

test_that("the Time menu: GAMM starts on <tier>_tbound, Model and GCA on <tier>_tseq", {
  app <- system.file("app", package = "shinytone")
  env <- mg_env()
  sys.source(file.path(app, "ui", "gamm_ui.R"), env, keep.source = FALSE)
  mg_gamm <- function(d) {
    mg_bind(env, "gamm_ui", dataset = mg_rv(d), normalised_data = shiny::reactiveVal(NULL),
            gamm_pred_data = shiny::reactiveVal(NULL), curated_data = NULL,
            cluster_data = NULL, curated_norm_data = NULL, start_cols = NULL,
            data_version = NULL, start_settings = NULL)
  }
  d <- mg_disyllabic()
  expect_identical(env$t01_parts(d, "syllable_tbound", "token"), 2L)
  expect_identical(env$t01_parts(d, "word_tbound", "token"), 1L)
  # Both of the syllable tier's in-sequence axes: GAMM takes the one with
  # the gap kept, Model and GCA the other. Only one of them: every tab takes
  # it, and a one-part tier's axis (word_tseq, word_tbound) is passed over.
  cases <- list(
    both        = list(d = d, gamm = "syllable_tbound", other = "syllable_tseq"),
    only_tseq   = list(d = d[setdiff(names(d), "syllable_tbound")],
                       gamm = "syllable_tseq", other = "syllable_tseq"),
    only_tbound = list(d = d[setdiff(names(d), "syllable_tseq")],
                       gamm = "syllable_tbound", other = "syllable_tbound"))
  for (nm in names(cases)) {
    cs <- cases[[nm]]
    shiny::testServer(mg_model(env, cs$d), {
      expect_identical(mg_selected(output$ui_model, "model_time_var"), cs$other, info = nm)
    })
    shiny::testServer(mg_gca(env, cs$d), {
      expect_identical(mg_selected(output$ui_gca, "gca_time_var"), cs$other, info = nm)
    })
    shiny::testServer(mg_gamm(cs$d), {
      expect_identical(mg_selected(output$ui_gamm, "gamm_time_var"), cs$gamm, info = nm)
    })
    # guess_time_var() itself, with the data and without it
    v <- names(cs$d)
    expect_identical(env$guess_time_var(v, 3, d = cs$d, token = "token"), cs$other, info = nm)
    expect_identical(env$guess_time_var(v, 3, d = cs$d, token = "token", prefer = "tbound"),
                     cs$gamm, info = nm)
  }
  v <- names(d)
  expect_identical(env$guess_time_var(v, 3), "syllable_tseq")
  expect_identical(env$guess_time_var(v, 3, prefer = "tbound"), "syllable_tbound")
  # One part per token on every tier: the word tier's _t01 either way
  w <- d[, setdiff(names(d), c(grep("^syl", names(d), value = TRUE), "token_t01"))]
  expect_identical(env$guess_time_var(names(w), 3, d = w, token = "token", prefer = "tbound"),
                   "word_t01")
  shiny::testServer(mg_gamm(w), {
    expect_identical(mg_selected(output$ui_gamm, "gamm_time_var"), "word_t01")
  })
  # Time counted from the token start, boundaries on another clock: every
  # token is off the clock, so syllable_tbound is all NA and GAMM, like
  # Model and GCA, starts on syllable_tseq
  oc <- d
  oc$syllable_start <- oc$syllable_start + 10
  oc$syllable_end   <- oc$syllable_end + 10
  oc <- suppressMessages(normalise_time_landmarks(oc, "time", "syllable", f0 = "f0",
                                                  token = "token"))
  expect_true(all(is.na(oc$syllable_tbound)))
  expect_true(any(is.finite(oc$syllable_tseq)))
  v <- names(oc)
  expect_identical(env$guess_time_var(v, 3, d = oc, token = "token", prefer = "tbound"),
                   "syllable_tseq")
  expect_identical(env$guess_time_var(v, 3, d = oc, token = "token"), "syllable_tseq")
  shiny::testServer(mg_model(env, oc), {
    expect_identical(mg_selected(output$ui_model, "model_time_var"), "syllable_tseq")
  })
  shiny::testServer(mg_gca(env, oc), {
    expect_identical(mg_selected(output$ui_gca, "gca_time_var"), "syllable_tseq")
  })
  shiny::testServer(mg_gamm(oc), {
    expect_identical(mg_selected(output$ui_gamm, "gamm_time_var"), "syllable_tseq")
  })
  # Only the empty syllable_tbound: it is passed over, so the word tier's
  # one-part axis gives word_t01, and with no word tier the usual time guess
  ob <- oc[setdiff(names(oc), "syllable_tseq")]
  expect_identical(env$guess_time_var(names(ob), 3, d = ob, token = "token",
                                      prefer = "tbound"), "word_t01")
  ob <- ob[!grepl("^word_", names(ob))]
  expect_identical(env$guess_time_var(names(ob), 3, d = ob, token = "token",
                                      prefer = "tbound"), "time")
})

test_that("GAMM's Time menu passes over a <tier>_tbound that is NA in some tokens", {
  app <- system.file("app", package = "shinytone")
  env <- mg_env()
  sys.source(file.path(app, "ui", "gamm_ui.R"), env, keep.source = FALSE)
  mg_gamm <- function(d) {
    mg_bind(env, "gamm_ui", dataset = mg_rv(d), normalised_data = shiny::reactiveVal(NULL),
            gamm_pred_data = shiny::reactiveVal(NULL), curated_data = NULL,
            cluster_data = NULL, curated_norm_data = NULL, start_cols = NULL,
            data_version = NULL, start_settings = NULL)
  }
  d <- mg_disyllabic()
  toks <- unique(d$token)[1:10]
  d <- d[d$token %in% toks, ]
  rownames(d) <- NULL
  # Every token on the TextGrid's clock: GAMM still starts on syllable_tbound
  v <- names(d)
  expect_identical(env$guess_time_var(v, 3, d = d, token = "token", prefer = "tbound"),
                   "syllable_tbound")
  shiny::testServer(mg_gamm(d), {
    expect_identical(mg_selected(output$ui_gamm, "gamm_time_var"), "syllable_tbound")
  })

  # Two tokens' boundaries on another clock: syllable_tbound is NA in those
  # two tokens only, while syllable_tseq has values in all ten. A GAMM on
  # syllable_tbound would fit 8 tokens, so it starts on syllable_tseq, as
  # Model and GCA do
  off <- toks[c(3, 7)]
  k <- d$token %in% off
  oc <- d
  oc$syllable_start[k] <- oc$syllable_start[k] + 10
  oc$syllable_end[k]   <- oc$syllable_end[k] + 10
  expect_message(oc <- normalise_time_landmarks(oc, "time", "syllable", f0 = "f0",
                                                token = "token"),
                 "syllable_tbound is NA in 2 token(s)", fixed = TRUE)
  empty <- tapply(oc$syllable_tbound, oc$token, function(x) !any(is.finite(x)))
  expect_setequal(names(empty)[empty], off)
  expect_true(all(tapply(oc$syllable_tseq, oc$token, function(x) any(is.finite(x)))))
  v <- names(oc)
  expect_identical(env$guess_time_var(v, 3, d = oc, token = "token", prefer = "tbound"),
                   "syllable_tseq")
  expect_identical(env$guess_time_var(v, 3, d = oc, token = "token"), "syllable_tseq")
  shiny::testServer(mg_gamm(oc), {
    expect_identical(mg_selected(output$ui_gamm, "gamm_time_var"), "syllable_tseq")
  })
  shiny::testServer(mg_model(env, oc), {
    expect_identical(mg_selected(output$ui_model, "model_time_var"), "syllable_tseq")
  })
  shiny::testServer(mg_gca(env, oc), {
    expect_identical(mg_selected(output$ui_gca, "gca_time_var"), "syllable_tseq")
  })
  # Without the data, or without its token, the check cannot run: as before
  expect_identical(env$guess_time_var(v, 3, prefer = "tbound"), "syllable_tbound")
  expect_identical(env$guess_time_var(v, 3, d = oc, prefer = "tbound"), "syllable_tbound")
  # No syllable_tseq twin: the partly NA syllable_tbound is kept
  nt <- oc[setdiff(names(oc), "syllable_tseq")]
  expect_identical(env$guess_time_var(names(nt), 3, d = nt, token = "token", prefer = "tbound"),
                   "syllable_tbound")
})

test_that("Model and GCA: a 0-1 column whose f0 misses 0 or 1 gets the notice, and the note points to it", {
  env <- mg_env()
  d <- mg_disyllabic()
  # token_t01 as shinytone 1.0.0 built it: from each token's first row to
  # its last, rows without f0 included
  d$token_t01 <- stats::ave(d$time, d$token, FUN = function(t) (t - min(t)) / (max(t) - min(t)))
  for (tab in c("model", "gca")) {
    srv <- if (tab == "model") mg_model(env, d) else mg_gca(env, d)
    set <- if (tab == "model") mg_set_model else mg_set_gca
    tv_id <- paste0(tab, "_time_var")
    shiny::testServer(srv, {
      set(session, f0 = "f0")
      do.call(session$setInputs, stats::setNames(list("token_t01"), tv_id))
      edge <- mg_html(output[[paste0(tab, "_track_edges")]])
      expect_match(edge, "is already on 0&ndash;1 and is used as it is", fixed = TRUE)
      expect_match(edge, "in all 16 tokens the f0 does not", fixed = TRUE)
      note <- mg_html(output[[paste0(tab, "_timenorm_note")]])
      expect_match(note, "stay where the column puts them (see the notice above)", fixed = TRUE)
      expect_no_match(note, "each token&rsquo;s first and last f0", fixed = TRUE)
      # The real time column: no notice and no note
      do.call(session$setInputs, stats::setNames(list("time"), tv_id))
      expect_null(output[[paste0(tab, "_track_edges")]])
      expect_null(output[[paste0(tab, "_timenorm_note")]])
    })
  }
})

test_that("GCA tables name the tone column, not the fit's .tone, in terms and contrasts", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("emmeans")
  env <- mg_env()
  d <- mg_data()
  # Integer tones (emmeans writes .tone1 - .tone2 for levels that look like
  # numbers), character tones, and a column name with regex characters and
  # a backslash, which must go in as it is
  odd <- "tone.cat(1)+\\1"
  cases <- list(
    list(tone = c(T1 = 1L, T2 = 2L), name = "tone", lv = c("1", "2")),
    list(tone = c(T1 = "T1", T2 = "T2"), name = "tone", lv = c("T1", "T2")),
    list(tone = c(T1 = 1L, T2 = 2L), name = odd, lv = c("1", "2")))
  for (cs in cases) {
    dd <- d
    dd$tone <- NULL
    dd[[cs$name]] <- unname(cs$tone[d$tone])
    info <- paste(cs$name, class(cs$tone))
    # Contrasts of integer tones carry the column name, as the terms do;
    # character tones read T1 - T2
    pre <- if (is.integer(cs$tone)) cs$name else ""
    shiny::testServer(mg_gca(env, dd), {
      mg_set_gca(session)
      session$setInputs(gca_tone_var = cs$name)
      suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
      t2 <- paste0(cs$name, cs$lv[2])
      expect_identical(gca_fixef_table()$Term,
                       c("(Intercept)", "ot1", "ot2", t2, paste0("ot", 1:2, ":", t2)), info = info)
      # The summary box with the comparisons shown: they are made then
      session$setInputs(gca_show_pairwise = 1)
      pw <- gca_pairwise()
      expect_identical(names(pw), c("Intercept", "ot1", "ot2"))
      for (nm in names(pw))
        expect_identical(as.character(pw[[nm]]$contrast),
                         paste0(pre, cs$lv[1], " - ", pre, cs$lv[2]), info = paste(info, nm))
      # ... and in the summary no internal name at all
      html <- mg_html(output$gca_summary)
      expect_match(html, paste0(">ot1:", t2, "<"), fixed = TRUE, info = info)
      expect_match(html, paste0(">", pre, cs$lv[1], " - ", pre, cs$lv[2], "<"), fixed = TRUE,
                   info = info)
      expect_no_match(html, "\\.(tone|speaker|item|f0)\\b", perl = TRUE, info = info)
    })
  }
})

test_that("a GCA fitting error names the user's columns, not the fit's own", {
  skip_if_not_installed("lme4")
  env <- mg_env()
  d <- mg_data()
  d$row_id <- seq_len(nrow(d))   # one row per level: lme4 refuses it as a grouping factor
  toasts <- character(0)
  srv <- mg_bind(env, "gca_ui", dataset = shiny::reactiveVal(d),
                 normalised_data = shiny::reactiveVal(NULL), gca_pred_data = NULL,
                 curated_data = NULL, cluster_data = NULL, curated_norm_data = NULL,
                 start_cols = NULL, data_version = NULL, start_settings = NULL,
                 showNotification = function(ui, ...) {
                   toasts <<- c(toasts, paste(as.character(ui), collapse = " "))
                   invisible(NULL)
                 },
                 removeNotification = function(id, ...) invisible(NULL))
  shiny::testServer(srv, {
    mg_set_gca(session)
    session$setInputs(gca_item_var = "row_id", gca_ri_item = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    expect_null(gca_model())
    err <- grep("Model fitting error", toasts, value = TRUE)
    expect_length(err, 1)
    expect_match(err, "(problems: row_id)", fixed = TRUE)
    expect_no_match(err, ".item", fixed = TRUE)

    # The renaming itself: one pass, at the start and after ":", "(", a
    # space or a comma, with each name put in as it is
    cols <- c(.tone = ".item", .speaker = "spk\\1", .item = "w$", .f0 = "f0")
    expect_identical(gca_user_names(c(".toneT2", "ot1:.toneT2", "(.tone1) - (.tone2)",
                                      "problems: .speaker, .item", "x.tone", ".f0",
                                      "(problems: .speaker:.tone)"), cols),
                     c(".itemT2", "ot1:.itemT2", "(.item1) - (.item2)",
                       "problems: spk\\1, w$", "x.tone", "f0", "(problems: spk\\1:.item)"))
  })
})

# A CSV of these rows, and the data the app reads from it, so the R code
# reads the same rows the module fits.
mg_csv <- function(d) {
  f <- tempfile(fileext = ".csv")
  utils::write.csv(d, f, row.names = FALSE, na = "")
  data <- shinytone::zero_hz_to_na(shinytone::read_csv_utf8(f, stringsAsFactors = FALSE,
                                                            na.strings = c("NA", "--undefined--")))
  list(name = sub("\\.csv$", "", f), data = data)
}
mg_run_code <- function(code) {
  run <- new.env(parent = globalenv())
  suppressWarnings(suppressMessages(eval(parse(text = code, encoding = "UTF-8"), run)))
  run$model
}

test_that("GCA's Speaker x tone box: ticked by default, in the fit and in the R code", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("emmeans")
  env <- mg_env()
  p <- mg_csv(mg_data())     # 3 speakers
  term <- "(1 + ot1 + ot2 | speaker:tone)"
  shiny::testServer(mg_gca(env, p$data), {
    ui <- mg_html(output$ui_gca)
    expect_match(ui, paste0('<input id="gca_rs_speaker_tone" type="checkbox" ',
                            'class="shiny-input-checkbox" checked="checked"/>'), fixed = TRUE)
    expect_match(ui, "<span>Speaker \u00d7 tone</span>", fixed = TRUE)
    expect_match(ui, "Needs 3 or more speakers.", fixed = TRUE)

    session$setInputs(dataset_name = p$name)
    mg_set_gca(session, st = TRUE, gca_show_code = 1)
    # Before a fit the R code counts the speakers itself
    expect_match(mg_code(output$gca_r_code), paste0("tone + (1 | speaker) + ", term), fixed = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    expect_identical(gca_formula_str(),
                     paste("f0_corrected ~ (ot1 + ot2) * tone + (1 | speaker) +", term))
    expect_true(".speaker:.tone" %in% names(lme4::getME(gca_model(), "flist")))
    html <- mg_html(output$gca_summary)
    expect_match(html, term, fixed = TRUE)
    expect_no_match(html, "left out", fixed = TRUE)
    expect_no_match(html, "\\.(tone|speaker|item|f0)\\b", perl = TRUE)
    code <- mg_code(output$gca_r_code)
    expect_match(code, paste0("tone + (1 | speaker) + ", term, ",\n"), fixed = TRUE)
    expect_no_match(code, "is left out", fixed = TRUE)
    expect_equal(unname(lme4::fixef(mg_run_code(code))), unname(lme4::fixef(gca_model())),
                 tolerance = 1e-6)

    # The R code reads the fit made on this data with these settings, not
    # only the box. With 3 speakers the check cannot say why it was left
    # out, so the comment gives no reason.
    gca_speaker_tone(list(key = gca_st_key(active_data()), on = FALSE, note = "left out"))
    session$flushReact()
    code <- mg_code(output$gca_r_code)
    expect_match(code, paste0("# ", term, " is left out, as in the app.\nmodel <- lmer("),
                 fixed = TRUE)
    expect_match(code, "  f0_corrected ~ (ot1 + ot2) * tone + (1 | speaker),\n", fixed = TRUE)
    # After a change of settings the check on the data decides again: the
    # degree, and a random-effect box
    session$setInputs(gca_degree = "1")
    code <- mg_code(output$gca_r_code)
    expect_match(code, "tone + (1 | speaker) + (1 + ot1 | speaker:tone),\n", fixed = TRUE)
    expect_no_match(code, "is left out", fixed = TRUE)
    session$setInputs(gca_degree = "2")
    expect_match(mg_code(output$gca_r_code), "is left out", fixed = TRUE)
    session$setInputs(gca_ri_item = TRUE)
    code <- mg_code(output$gca_r_code)
    expect_match(code, paste0("tone + (1 | speaker) + ", term, " + (1 | item),\n"), fixed = TRUE)
    expect_no_match(code, "is left out", fixed = TRUE)
    session$setInputs(gca_ri_item = FALSE)

    # Speaker x tone alone: the code still keeps only rows with a speaker
    session$setInputs(gca_degree = "2", gca_ri_speaker = FALSE)
    code <- mg_code(output$gca_r_code)
    expect_match(code, paste0("tone + ", term, ",\n"), fixed = TRUE)
    expect_match(code, "!is.na(speaker)", fixed = TRUE)
    # Unticked: neither the term nor the speaker filter
    session$setInputs(gca_rs_speaker_tone = FALSE)
    code <- mg_code(output$gca_r_code)
    expect_no_match(code, "speaker:tone", fixed = TRUE)
    expect_no_match(code, "!is.na(speaker)", fixed = TRUE)
  })
})

test_that("GCA with 2 speakers leaves Speaker x tone out, says so, and the R code matches", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("emmeans")
  env <- mg_env()
  d <- mg_data()
  p <- mg_csv(d[d$speaker != "S3", ])
  left_out <- paste0("# (1 + ot1 + ot2 | speaker:tone) is left out, as in the app. ",
                     "It needs 3 or\n# more speakers.\nmodel <- lmer(")
  shiny::testServer(mg_gca(env, p$data), {
    session$setInputs(dataset_name = p$name)
    mg_set_gca(session, st = TRUE, gca_show_code = 1)
    # Before a fit, from the count on the data
    expect_match(mg_code(output$gca_r_code), left_out, fixed = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    expect_identical(gca_formula_str(), "f0_corrected ~ (ot1 + ot2) * tone + (1 | speaker)")
    expect_identical(gca_speaker_tone()$on, FALSE)
    # The amber note, above the summary box
    html <- mg_html(output$gca_summary)
    note <- paste("Speaker \u00d7 tone was left out because the rows the model fits have",
                  "only 2 speakers, and it needs at least 3.")
    at <- regexpr(note, html, fixed = TRUE)
    expect_true(at > 0)
    expect_true(at < regexpr("Model formula:", html, fixed = TRUE))
    expect_match(html, "background-color:#fff8e1; border-left:4px solid #e0a800;", fixed = TRUE)
    expect_match(html, "color:#7a5d00;", fixed = TRUE)
    code <- mg_code(output$gca_r_code)
    expect_match(code, left_out, fixed = TRUE)
    expect_match(code, "  f0_corrected ~ (ot1 + ot2) * tone + (1 | speaker),\n", fixed = TRUE)
    expect_equal(unname(lme4::fixef(mg_run_code(code))), unname(lme4::fixef(gca_model())),
                 tolerance = 1e-6)
    # Unticked: no note in the code, and a refit has no note either
    session$setInputs(gca_rs_speaker_tone = FALSE)
    expect_no_match(mg_code(output$gca_r_code), "is left out", fixed = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 2)))
    expect_null(gca_speaker_tone()$note)
    expect_no_match(mg_html(output$gca_summary), "left out", fixed = TRUE)
  })

  # A third speaker with no f0: the note and the Data summary both count
  # the speakers in the rows the model fits
  d3 <- mg_data()
  d3$f0_corrected[d3$speaker == "S3"] <- NA
  shiny::testServer(mg_gca(env, d3), {
    mg_set_gca(session, st = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    html <- mg_html(output$gca_summary)
    expect_match(html, "the rows the model fits have only 2 speakers", fixed = TRUE)
    expect_match(html, "Speakers: 2<", fixed = TRUE)
    expect_match(html, "Tokens: 16<", fixed = TRUE)
    expect_match(html, paste0("Observations: ", nrow(gca_model()@frame), "<"), fixed = TRUE)
  })
})

# The sidebar's own random-effect boxes: a speaker intercept and slopes,
# Speaker x tone and an item intercept
mg_set_gca_defaults <- function(session, ...) {
  mg_set_gca(session, st = TRUE, ...)
  session$setInputs(gca_ri_item = TRUE, gca_rs_speaker = TRUE)
}

test_that("GCA with one speaker leaves out every speaker term, says so, and the R code matches", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("emmeans")
  env <- mg_env()
  d <- mg_data()
  p <- mg_csv(d[d$speaker == "S1", ])
  squish <- function(x) gsub("\\s+", " ", x)
  joined <- function(code) gsub("\n# ", " ", code, fixed = TRUE)
  shiny::testServer(mg_gca(env, p$data), {
    session$setInputs(dataset_name = p$name)
    mg_set_gca_defaults(session, gca_show_code = 1)
    # The note under the boxes, which stay ticked
    note <- squish(mg_html(output$gca_groups_note))
    expect_match(note, paste("One speaker, so no speaker random effects.</strong> The rows with",
                             "f0 have one value in <code>speaker</code>, and a random effect",
                             "needs two or more. The fit leaves out Speaker under",
                             "Random intercepts, Speaker under Random slopes and Speaker \u00d7",
                             "tone. The results are for this speaker only."), fixed = TRUE)
    expect_no_match(note, "One item", fixed = TRUE)
    # Under the random-effect boxes, after the note under Item x tone
    ui <- mg_html(output$ui_gca)
    expect_true(regexpr('id="gca_item_note"', ui, fixed = TRUE) <
                  regexpr('id="gca_groups_note"', ui, fixed = TRUE))
    # Before a fit, the R code leaves them out too
    code <- mg_code(output$gca_r_code)
    expect_match(joined(code), paste("Fit GCA model The rows with f0 have one value in speaker, so the",
                                     "model has no speaker random effects, as in the app.\nmodel <- lmer("),
                 fixed = TRUE)
    expect_match(code, "  f0_corrected ~ (ot1 + ot2) * tone + (1 | item),\n", fixed = TRUE)
    expect_no_match(code, "is left out", fixed = TRUE)
    expect_no_match(code, "!is.na(speaker)", fixed = TRUE)

    # The fit: no lme4 error, and only the item term
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    expect_false(is.null(gca_model()))
    expect_identical(gca_formula_str(), "f0_corrected ~ (ot1 + ot2) * tone + (1 | item)")
    expect_identical(names(lme4::getME(gca_model(), "flist")), ".item")
    expect_false(gca_speaker_tone()$on)
    expect_null(gca_speaker_tone()$note)
    # Above the results, an amber note, and no Speaker x tone note
    html <- mg_html(output$gca_summary)
    lead <- paste("There is one speaker, so the model has no speaker random effects.",
                  "The results are for this speaker only.")
    at <- regexpr(lead, html, fixed = TRUE)
    expect_true(at > 0)
    expect_true(at < regexpr("Model formula:", html, fixed = TRUE))
    expect_match(html, "background-color:#fff8e1; border-left:4px solid #e0a800;", fixed = TRUE)
    expect_no_match(html, "Speaker \u00d7 tone was left out", fixed = TRUE)
    expect_match(html, "Speakers: 1<", fixed = TRUE)
    # The R code after the fit, and it gives the same model
    code <- mg_code(output$gca_r_code)
    expect_match(code, "  f0_corrected ~ (ot1 + ot2) * tone + (1 | item),\n", fixed = TRUE)
    expect_equal(unname(lme4::fixef(mg_run_code(code))), unname(lme4::fixef(gca_model())),
                 tolerance = 1e-6)

    # With only the speaker boxes ticked, the model gets (1 | item), as
    # with no box ticked, and the note says so
    session$setInputs(gca_ri_item = FALSE)
    expect_match(squish(mg_html(output$gca_groups_note)),
                 "With these left out, the model gets <code>(1 | item)</code>, as when no box is ticked.",
                 fixed = TRUE)
    expect_match(mg_code(output$gca_r_code), "  f0_corrected ~ (ot1 + ot2) * tone + (1 | item),\n",
                 fixed = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 2)))
    expect_identical(gca_formula_str(), "f0_corrected ~ (ot1 + ot2) * tone + (1 | item)")

    # No speaker box ticked: no note, in the sidebar, the summary or the code
    session$setInputs(gca_ri_item = TRUE, gca_ri_speaker = FALSE, gca_rs_speaker = FALSE,
                      gca_rs_speaker_tone = FALSE)
    expect_null(output$gca_groups_note$html)
    expect_no_match(mg_code(output$gca_r_code), "no speaker random effects", fixed = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 3)))
    expect_null(gca_fit_info()$groups_note)
    expect_no_match(mg_html(output$gca_summary), "no speaker random effects", fixed = TRUE)
  })

  # A second speaker with no f0 does not count: the rows with f0 have one
  d2 <- d[d$speaker %in% c("S1", "S2"), ]
  d2$f0_corrected[d2$speaker == "S2"] <- NA
  shiny::testServer(mg_gca(env, d2), {
    mg_set_gca_defaults(session)
    expect_match(mg_html(output$gca_groups_note), "One speaker, so no speaker random effects.",
                 fixed = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    expect_identical(gca_formula_str(), "f0_corrected ~ (ot1 + ot2) * tone + (1 | item)")
  })
})

test_that("GCA with one item leaves out every item term; with one speaker too, there is nothing to fit", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("emmeans")
  env <- mg_env()
  d <- mg_data()
  squish <- function(x) gsub("\\s+", " ", x)
  joined <- function(code) gsub("\n# ", " ", code, fixed = TRUE)
  p <- mg_csv(d[d$item == "w1", ])     # 3 speakers, one item
  shiny::testServer(mg_gca(env, p$data), {
    session$setInputs(dataset_name = p$name)
    mg_set_gca(session, gca_rs_item_tone = TRUE, gca_show_code = 1)
    session$setInputs(gca_ri_item = TRUE)
    note <- squish(mg_html(output$gca_groups_note))
    expect_match(note, paste("One item, so no item random effects.</strong> The rows with f0",
                             "have one value in <code>item</code>, and a random effect needs two or",
                             "more. The fit leaves out Item under Random intercepts and Item",
                             "\u00d7 tone."), fixed = TRUE)
    expect_no_match(note, "speaker", fixed = TRUE)
    # The note under Item x tone gives way to this one
    expect_null(output$gca_item_note$html)
    code <- mg_code(output$gca_r_code)
    expect_match(joined(code), paste("Fit GCA model The rows with f0 have one value in item, so the model",
                                     "has no item random effects, as in the app.\nmodel <- lmer("),
                 fixed = TRUE)
    expect_no_match(code, "is left out", fixed = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    expect_identical(gca_formula_str(), "f0_corrected ~ (ot1 + ot2) * tone + (1 | speaker)")
    expect_false(gca_item_tone()$on)
    expect_null(gca_item_tone()$note)
    html <- mg_html(output$gca_summary)
    expect_match(html, "There is one item, so the model has no item random effects.", fixed = TRUE)
    code <- mg_code(output$gca_r_code)
    expect_match(code, "  f0_corrected ~ (ot1 + ot2) * tone + (1 | speaker),\n", fixed = TRUE)
    expect_equal(unname(lme4::fixef(mg_run_code(code))), unname(lme4::fixef(gca_model())),
                 tolerance = 1e-6)

    # With the speaker boxes unticked, no random effect is left: the note
    # says which box to tick, and the fit does not run
    session$setInputs(gca_ri_speaker = FALSE)
    note <- squish(mg_html(output$gca_groups_note))
    expect_match(note, paste("No random effect is left to fit.</strong> A GCA needs one. Tick",
                             "Speaker under Random intercepts or Random slopes."), fixed = TRUE)
    expect_match(joined(mg_code(output$gca_r_code)),
                 paste("effects, as in the app. No random effect is left to fit, and a GCA needs one,",
                       "so the app does not run this fit. The model below falls back to (1 | item),",
                       "which cannot be fitted, as item has fewer than two values."),
                 fixed = TRUE)
    session$setInputs(gca_button = 2)
    expect_identical(gca_formula_str(), "f0_corrected ~ (ot1 + ot2) * tone + (1 | speaker)")
    # No box ticked: the same note, as (1 | item) cannot be fitted either
    session$setInputs(gca_ri_item = FALSE, gca_rs_item_tone = FALSE)
    expect_match(squish(mg_html(output$gca_groups_note)), "No random effect is left to fit.",
                 fixed = TRUE)
  })

  # Two speakers and one item, with Speaker x tone the only speaker term:
  # fit_gca() needs 3 speakers for it, so nothing is left to fit either
  p2 <- mg_csv(d[d$item == "w1" & d$speaker %in% c("S1", "S2"), ])
  shiny::testServer(mg_gca(env, p2$data), {
    session$setInputs(dataset_name = p2$name)
    mg_set_gca_defaults(session)
    session$setInputs(gca_ri_speaker = FALSE, gca_rs_speaker = FALSE, gca_rs_speaker_tone = TRUE,
                      gca_ri_item = FALSE, gca_rs_item = FALSE, gca_rs_item_tone = FALSE)
    note <- squish(mg_html(output$gca_groups_note))
    expect_match(note, paste("No random effect is left to fit.</strong> A GCA needs one, and",
                             "<code>(1 | item)</code> cannot stand in, as <code>item</code> has",
                             "fewer than two values. Speaker \u00d7 tone needs 3 or more speakers.",
                             "Tick Speaker under Random intercepts or Random slopes."), fixed = TRUE)
    session$setInputs(gca_button = 1)
    expect_null(gca_model())
  })

  # One speaker and one item: nothing to fit, and the note points to the
  # Model: Polynomials tab
  p1 <- mg_csv(d[d$item == "w1" & d$speaker == "S1", ])
  shiny::testServer(mg_gca(env, p1$data), {
    session$setInputs(dataset_name = p1$name)
    mg_set_gca_defaults(session, gca_show_code = 1)
    note <- squish(mg_html(output$gca_groups_note))
    expect_match(note, "One speaker, so no speaker random effects.", fixed = TRUE)
    expect_match(note, "One item, so no item random effects.", fixed = TRUE)
    expect_match(note, paste("No random effect is left to fit.</strong> A GCA needs one. The",
                             "Model: Polynomials tab fits each token's curve on its own, with no",
                             "random effects."), fixed = TRUE)
    expect_no_match(note, "With these left out", fixed = TRUE)
    # No fit, so no "results are for this speaker only"
    expect_no_match(note, "for this speaker only", fixed = TRUE)
    session$setInputs(gca_button = 1)
    expect_null(gca_model())
    expect_null(gca_fixef_table())
  })
})

test_that("GCA's R code decides Speaker x tone again on new data with the same settings", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("emmeans")
  env <- mg_env()
  d <- mg_data()
  rv <- shiny::reactiveVal(d)
  term <- "(1 + ot1 + ot2 | speaker:tone)"
  shiny::testServer(mg_gca(env, rv), {
    mg_set_gca(session, st = TRUE, gca_show_code = 1)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    expect_match(mg_code(output$gca_r_code), paste0("+ ", term, ",\n"), fixed = TRUE)
    # New rows under the same settings, with no data_version bump (a Curate
    # re-run that drops a speaker, say): the old fit no longer decides
    rv(d[d$speaker != "S3", ])
    session$flushReact()
    code <- mg_code(output$gca_r_code)
    expect_match(code, "  f0_corrected ~ (ot1 + ot2) * tone + (1 | speaker),\n", fixed = TRUE)
    expect_match(code, "It needs 3 or\n# more speakers.\nmodel <- lmer(", fixed = TRUE)
    # The same rows again: the fit decides once more
    rv(d)
    session$flushReact()
    expect_match(mg_code(output$gca_r_code), paste0("+ ", term, ",\n"), fixed = TRUE)
  })
})

test_that("GCA's Item x tone box: unticked by default, in the fit and in the R code", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("emmeans")
  env <- mg_env()
  p <- mg_csv(mg_data())     # items w1 and w2, each in both tones
  term <- "(1 + ot1 + ot2 | item:tone)"
  shiny::testServer(mg_gca(env, p$data), {
    ui <- mg_html(output$ui_gca)
    expect_match(ui, '<input id="gca_rs_item_tone" type="checkbox" class="shiny-input-checkbox"/>',
                 fixed = TRUE)
    expect_match(ui, "<span>Item \u00d7 tone</span>", fixed = TRUE)
    expect_match(ui, "for items that occur with more than one tone.", fixed = TRUE)

    session$setInputs(dataset_name = p$name)
    mg_set_gca(session, gca_show_code = 1)
    # Unticked, with every item in two tones: the note under the box
    note <- mg_html(output$gca_item_note)
    expect_match(note, "Consider Item \u00d7 tone.", fixed = TRUE)
    expect_match(note, "all 2 items occur with two or more tones. Without Item \u00d7 tone,",
                 fixed = TRUE)
    expect_no_match(mg_code(output$gca_r_code), "item:tone", fixed = TRUE)

    # Ticked: no note, and the term before and after a fit
    session$setInputs(gca_rs_item_tone = TRUE)
    expect_null(output$gca_item_note$html)
    code <- mg_code(output$gca_r_code)
    expect_match(code, paste0("tone + (1 | speaker) + ", term, ",\n"), fixed = TRUE)
    expect_match(code, "!is.na(item)", fixed = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    expect_identical(gca_formula_str(),
                     paste("f0_corrected ~ (ot1 + ot2) * tone + (1 | speaker) +", term))
    expect_true(".item:.tone" %in% names(lme4::getME(gca_model(), "flist")))
    expect_identical(gca_item_tone()$on, TRUE)
    html <- mg_html(output$gca_summary)
    expect_match(html, term, fixed = TRUE)
    expect_no_match(html, "left out", fixed = TRUE)
    code <- mg_code(output$gca_r_code)
    expect_match(code, paste0("tone + (1 | speaker) + ", term, ",\n"), fixed = TRUE)
    expect_no_match(code, "is left out", fixed = TRUE)
    expect_equal(unname(lme4::fixef(mg_run_code(code))), unname(lme4::fixef(gca_model())),
                 tolerance = 1e-6)
    # The box is in the key of the fit's record: unticked, the record no
    # longer matches the settings; ticked again, it does
    key_matches <- function() identical(gca_item_tone()$key, gca_st_key(active_data()))
    expect_true(key_matches())
    session$setInputs(gca_rs_item_tone = FALSE)
    expect_false(key_matches())
    session$setInputs(gca_rs_item_tone = TRUE)
    expect_true(key_matches())
    # With Speaker x tone and an item intercept too, in the fit's order
    session$setInputs(gca_rs_speaker_tone = TRUE, gca_ri_item = TRUE)
    expect_match(mg_code(output$gca_r_code),
                 paste0("tone + (1 | speaker) + (1 + ot1 + ot2 | speaker:tone) + (1 | item) + ",
                        term, ",\n"), fixed = TRUE)
    # The fit's record no longer matches the settings: the box is in the key
    expect_false(identical(gca_item_tone()$key, gca_st_key(active_data())))
  })
})

test_that("GCA leaves Item x tone out as fit_gca() does, with a grey or amber note", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("emmeans")
  env <- mg_env()
  # Each item carries one tone (T1_w1, T2_w1, ...), so Item x tone is the
  # same as by-item slopes
  d <- mg_data()
  d$item <- paste(d$tone, d$item, sep = "_")
  p <- mg_csv(d)
  squish <- function(x) gsub("\\s+", " ", x)
  # The code with its comment lines joined
  joined <- function(code) gsub("\n# ", " ", code, fixed = TRUE)
  # (the first comment line joins the one before it, so no "# " here)
  lead <- "(1 + ot1 + ot2 | item:tone) is left out, as in the app. Each item has only one tone,"
  repeat_code <- paste(lead, "so the term is the same as (1 + ot1 + ot2 | item)",
                       "below.\nmodel <- lmer(")
  icpt_code <- paste(lead, "so the intercept of the term would repeat (1 | item). For each",
                     "item's own shape, use (1 + ot1 + ot2 | item) in place of (1 | item).\nmodel <- lmer(")
  # The amber notes of the summary
  ambers <- function(html) regmatches(html, gregexpr(
    '<div style="background-color:#fff8e1; border-left:4px solid #e0a800;.*?</div>', html))[[1]]
  no_need <- paste("These items do not need Item \u00d7 tone.</strong> In <code>item</code>,",
                   "all 4 items occur with only one tone, so Item \u00d7 tone is the same",
                   "grouping as Item.")
  shiny::testServer(mg_gca(env, p$data), {
    session$setInputs(dataset_name = p$name)
    mg_set_gca(session, gca_rs_item_tone = TRUE, gca_show_code = 1)

    # Next to by-item slopes: it would repeat them, so a grey line
    session$setInputs(gca_rs_item = TRUE)
    note <- squish(mg_html(output$gca_item_note))
    expect_match(note, paste(no_need, "Item under Random slopes already gives each item its",
                             "own height and shape, so the fit leaves it out."), fixed = TRUE)
    # Before a fit, from the check on the data
    expect_match(joined(mg_code(output$gca_r_code)), repeat_code, fixed = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    expect_identical(gca_formula_str(),
                     "f0_corrected ~ (ot1 + ot2) * tone + (1 | speaker) + (1 + ot1 + ot2 | item)")
    expect_false(gca_item_tone()$on)
    expect_true(gca_item_tone()$calm)
    # A grey line above the summary box, not an amber note
    html <- mg_html(output$gca_summary)
    at <- regexpr("The by-item slopes already give each item its own height and shape.", html,
                  fixed = TRUE)
    expect_true(at > 0)
    expect_true(at < regexpr("Model formula:", html, fixed = TRUE))
    expect_match(html, "color:#666; font-size:0.85rem;", fixed = TRUE)
    expect_false(any(grepl("Item \u00d7 tone", ambers(html), fixed = TRUE)))
    code <- mg_code(output$gca_r_code)
    expect_match(joined(code), repeat_code, fixed = TRUE)
    expect_equal(unname(lme4::fixef(mg_run_code(code))), unname(lme4::fixef(gca_model())),
                 tolerance = 1e-6)

    # Next to the item intercept only: its intercept would repeat that one,
    # and the item shapes are lost, so an amber note that points to slopes
    session$setInputs(gca_rs_item = FALSE, gca_ri_item = TRUE)
    note <- squish(mg_html(output$gca_item_note))
    expect_match(note, paste(no_need, "The fit leaves it out. Item under Random slopes gives",
                             "each item its own shape."), fixed = TRUE)
    expect_match(joined(mg_code(output$gca_r_code)), icpt_code, fixed = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 2)))
    expect_identical(gca_formula_str(),
                     "f0_corrected ~ (ot1 + ot2) * tone + (1 | speaker) + (1 | item)")
    expect_false(gca_item_tone()$on)
    expect_false(gca_item_tone()$calm)
    html <- squish(mg_html(output$gca_summary))
    expect_match(html, paste("Item \u00d7 tone was left out because each item has only one",
                             "tone in the rows the model fits, so item and tone pairs are the",
                             "same groups as items. The intercept of Item \u00d7 tone would",
                             "repeat the by-item intercept. By-item slopes give each item its",
                             "own shape."), fixed = TRUE)
    expect_true(any(grepl("The intercept of Item \u00d7 tone would repeat", ambers(html),
                          fixed = TRUE)))
    code <- mg_code(output$gca_r_code)
    expect_match(joined(code), icpt_code, fixed = TRUE)
    expect_equal(unname(lme4::fixef(mg_run_code(code))), unname(lme4::fixef(gca_model())),
                 tolerance = 1e-6)

    # No by-item box: Item x tone is the only item term, and it stays, as
    # by-item slopes
    session$setInputs(gca_ri_item = FALSE)
    note <- squish(mg_html(output$gca_item_note))
    expect_match(note, paste(no_need, "Item under Random slopes gives the same model."),
                 fixed = TRUE)
    expect_no_match(note, "leaves it out", fixed = TRUE)
    code <- mg_code(output$gca_r_code)
    expect_match(code, "tone + (1 | speaker) + (1 + ot1 + ot2 | item:tone),\n", fixed = TRUE)
    expect_no_match(code, "is left out", fixed = TRUE)
  })

  # One item per tone (w1 in T1, w2 in T2), with no by-item term: amber.
  # Each item has one tone too, but with no by-item term the fit's reason
  # is the one item per tone.
  d1 <- mg_data()
  d1 <- d1[(d1$tone == "T1") == (d1$item == "w1"), ]
  p1 <- mg_csv(d1)
  words_code <- paste0("# (1 + ot1 + ot2 | item:tone) is left out, as in the app. Each tone ",
                       "has\n# only one item, so item and tone pairs are the same groups as ",
                       "tones.\nmodel <- lmer(")
  shiny::testServer(mg_gca(env, p1$data), {
    session$setInputs(dataset_name = p1$name)
    mg_set_gca(session, gca_rs_item_tone = TRUE, gca_show_code = 1)
    note <- gsub("\\s+", " ", mg_html(output$gca_item_note))
    expect_match(note, paste("Item \u00d7 tone cannot be used here.</strong> In <code>item</code>,",
                             "each tone has only one item, so item and tone pairs are the same",
                             "groups as tones. The fit leaves it out."), fixed = TRUE)
    expect_match(mg_code(output$gca_r_code), words_code, fixed = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    expect_identical(gca_formula_str(), "f0_corrected ~ (ot1 + ot2) * tone + (1 | speaker)")
    expect_false(gca_item_tone()$calm)
    html <- mg_html(output$gca_summary)
    expect_match(html, paste("Item \u00d7 tone was left out because each tone has only one item",
                             "in the rows the model fits"), fixed = TRUE)
    expect_match(html, "background-color:#fff8e1; border-left:4px solid #e0a800;", fixed = TRUE)
    code <- mg_code(output$gca_r_code)
    expect_match(code, words_code, fixed = TRUE)
    expect_equal(unname(lme4::fixef(mg_run_code(code))), unname(lme4::fixef(gca_model())),
                 tolerance = 1e-6)
    # With an item intercept too, the reason is still the one item per
    # tone (item, item:tone and tone are the same groups), checked first
    session$setInputs(gca_ri_item = TRUE)
    expect_match(gsub("\\s+", " ", mg_html(output$gca_item_note)),
                 "Item \u00d7 tone cannot be used here.", fixed = TRUE)
    expect_match(mg_code(output$gca_r_code), sub("\nmodel <- lmer\\($", "", words_code),
                 fixed = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 3)))
    expect_match(gca_item_tone()$note, "each tone has only one item", fixed = TRUE)
    expect_identical(gca_formula_str(), "f0_corrected ~ (ot1 + ot2) * tone + (1 | speaker) + (1 | item)")
    expect_false(gca_item_tone()$calm)
    session$setInputs(gca_ri_item = FALSE)
    # Unticked: no note, and a refit has none either
    session$setInputs(gca_rs_item_tone = FALSE)
    expect_no_match(mg_code(output$gca_r_code), "is left out", fixed = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 4)))
    expect_null(gca_item_tone()$note)
    expect_no_match(mg_html(output$gca_summary), "left out", fixed = TRUE)
  })
})

test_that("GCA's note under Item x tone: a quarter of the items, and never with one item per tone", {
  env <- mg_env()
  d <- mg_data()                       # w1 and w2, each in both tones
  # w2 split into one item per tone, and w1's second repetition in T1 made
  # an item of its own: w1 is in both tones, a, b and c in one each
  d4 <- d
  d4$item[d4$item == "w2"] <- ifelse(d4$tone[d4$item == "w2"] == "T1", "a", "b")
  rep2 <- grepl("_2$", d4$token)
  d4$item[d4$item == "w1" & rep2 & d4$tone == "T1"] <- "c"
  # One more such item: 1 of 5, under a quarter
  d5 <- d4
  d5$item[d5$item == "w1" & rep2 & d5$tone == "T2"] <- "e"
  # One item in both tones: each tone has one item
  d1 <- d
  d1$item <- "w1"
  # Two items, A in T1 and T2 and B in T3: A occurs with two tones, but
  # each tone has one item, so Item x tone cannot be used
  d3 <- d
  d3$item <- "A"
  t3 <- d[d$tone == "T1", ]
  t3$tone <- "T3"
  t3$item <- "B"
  t3$token <- paste0(t3$token, "_t3")
  d3 <- rbind(d3, t3)
  for (case in list(list(d = d4, note = "1 of 4 items occurs with two or more tones."),
                    list(d = d5, note = NULL), list(d = d1, note = NULL),
                    list(d = d3, note = NULL))) {
    p <- mg_csv(case$d)
    shiny::testServer(mg_gca(env, p$data), {
      session$setInputs(dataset_name = p$name)
      mg_set_gca(session)
      html <- gsub("\\s+", " ", mg_html(output$gca_item_note))
      if (is.null(case$note)) {
        expect_null(output$gca_item_note$html)
      } else {
        expect_match(html, paste0("Consider Item \u00d7 tone.</strong> In <code>item</code>, ",
                                  case$note), fixed = TRUE)
      }
    })
  }
})

test_that("GCA leaves Item x tone out with too few rows, as fit_gca() does", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("emmeans")
  env <- mg_env()
  # 3 items x 3 tones, one token each with 3 f0 samples: 27 rows, and the
  # term has 27 random effects at degree 2 (3 for each item and tone pair)
  set.seed(6)
  g <- expand.grid(item = paste0("w", 1:3), tone = paste0("T", 1:3), stringsAsFactors = FALSE)
  d <- do.call(rbind, lapply(seq_len(nrow(g)), function(i) {
    t <- c(0, 0.05, 0.1)
    data.frame(token = paste0(g$item[i], g$tone[i]), speaker = "S1", item = g$item[i],
               tone = g$tone[i], time = t,
               f0_corrected = 150 + 20 * i + 100 * t + stats::rnorm(3),
               stringsAsFactors = FALSE)
  }))
  p <- mg_csv(d)
  rows_code <- paste("(1 + ot1 + ot2 | item:tone) is left out, as in the app. It needs more",
                     "f0 samples than its random effects, 3 for each item and tone pair.\nmodel <- lmer(")
  shiny::testServer(mg_gca(env, p$data), {
    session$setInputs(dataset_name = p$name)
    mg_set_gca(session)
    session$setInputs(gca_ri_speaker = FALSE, gca_rs_item_tone = TRUE, gca_show_code = 1)
    expect_match(gsub("\n# ", " ", mg_code(output$gca_r_code), fixed = TRUE), rows_code,
                 fixed = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    expect_identical(gca_formula_str(), "f0_corrected ~ (ot1 + ot2) * tone + (1 | item)")
    expect_false(gca_item_tone()$on)
    expect_false(gca_item_tone()$calm)
    html <- gsub("\\s+", " ", mg_html(output$gca_summary))
    expect_match(html, paste("only 27 f0 samples, and it needs more than 27 (3 for each of the",
                             "9 item and tone pairs). How an item differs between its tones is",
                             "then not modelled"), fixed = TRUE)
    expect_match(html, "background-color:#fff8e1; border-left:4px solid #e0a800;", fixed = TRUE)
    # A degree 1 curve has 2 random effects per pair: the term stays
    session$setInputs(gca_degree = "1")
    code <- mg_code(output$gca_r_code)
    expect_match(code, "(1 + ot1 | item:tone),\n", fixed = TRUE)
    expect_no_match(code, "is left out", fixed = TRUE)
  })
})

test_that("GCA's R code decides Item x tone again on new data with the same settings", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("emmeans")
  env <- mg_env()
  d <- mg_data()                       # each item in both tones
  rv <- shiny::reactiveVal(d)
  term <- "(1 + ot1 + ot2 | item:tone)"
  shiny::testServer(mg_gca(env, rv), {
    mg_set_gca(session, gca_rs_item_tone = TRUE, gca_show_code = 1)
    session$setInputs(gca_ri_item = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    expect_true(gca_item_tone()$on)
    expect_match(mg_code(output$gca_r_code), paste0("(1 | item) + ", term, ",\n"), fixed = TRUE)
    # Count the checks on the data: the fit's record decides when it matches
    n_chk <- 0
    chk <- session$env$gca_terms_check
    assign("gca_terms_check", function(...) { n_chk <<- n_chk + 1; chk(...) },
           envir = session$env)
    # New rows under the same settings, with no data_version bump: each item
    # now has one tone, so the old fit no longer decides
    d1 <- d
    d1$item <- paste(d1$tone, d1$item, sep = "_")
    rv(d1)
    session$flushReact()
    code <- gsub("\n# ", " ", mg_code(output$gca_r_code), fixed = TRUE)
    expect_match(code, "tone + (1 | speaker) + (1 | item),\n", fixed = TRUE)
    expect_match(code, "so the intercept of the term would repeat (1 | item).", fixed = TRUE)
    expect_gt(n_chk, 0)
    # The same rows again: the fit decides once more, with no check
    n_chk <- 0
    rv(d)
    session$flushReact()
    code <- mg_code(output$gca_r_code)
    expect_match(code, paste0("(1 | item) + ", term, ",\n"), fixed = TRUE)
    expect_no_match(code, "is left out", fixed = TRUE)
    expect_identical(n_chk, 0)
  })
})

# 5 speakers x 3 tones x 2 items x 3 repetitions, with variation in the
# speaker intercepts and in the intercepts, slopes and curvature of each
# speaker x tone pair, so the default model with Speaker x tone fits
# without a singularity.
mg_varied <- function(seed = 3) {
  set.seed(seed)
  g <- expand.grid(speaker = paste0("S", 1:5), tone = c("T1", "T2", "T3"),
                   item = c("w1", "w2"), rep = 1:3, stringsAsFactors = FALSE)
  spk <- stats::setNames(stats::rnorm(5, sd = 15), paste0("S", 1:5))
  pr  <- unique(paste(g$speaker, g$tone))
  sti <- stats::setNames(stats::rnorm(length(pr), sd = 8), pr)
  sts <- stats::setNames(stats::rnorm(length(pr), sd = 200), pr)
  stc <- stats::setNames(stats::rnorm(length(pr), sd = 5000), pr)
  do.call(rbind, lapply(seq_len(nrow(g)), function(i) {
    t <- seq(0.005, 0.095, by = 0.01)
    k <- paste(g$speaker[i], g$tone[i])
    shape <- c(T1 = 400, T2 = -400, T3 = 0)[[g$tone[i]]]
    f0 <- 150 + 20 * (g$tone[i] == "T2") + spk[[g$speaker[i]]] + sti[[k]] +
      (shape + sts[[k]]) * (t - 0.05) + stc[[k]] * ((t - 0.05)^2 - 0.00083) +
      stats::rnorm(10, sd = 2)
    tok <- paste(g$speaker[i], g$tone[i], g$item[i], g$rep[i], sep = "_")
    data.frame(token = tok, speaker = g$speaker[i], tone = g$tone[i], item = g$item[i],
               time = t, f0 = f0, f0_corrected = f0, stringsAsFactors = FALSE)
  }))
}

test_that("the singular-fit note is grey when only the speaker intercepts are at or near 0", {
  env  <- mg_env()
  cols <- c(.tone = "tone", .speaker = "talker", .item = "item", .f0 = "f0")
  nm   <- c("(Intercept)", "ot1", "ot2")
  st   <- c("(Intercept)" = 4, ot1 = 4, ot2 = 0.2)
  # A correlation matrix of intercept, ot1 and ot2 from its three
  # correlations
  cr <- function(i1 = 0, i2 = 0, s12 = 0)
    matrix(c(1, i1, i2, i1, 1, s12, i2, s12, 1), 3, dimnames = list(nm, nm))
  st_r <- cr(0.2, -0.7, 0.4)
  r1   <- function(n) matrix(1, 1, 1, dimnames = list(n, n))
  calm_mid <- paste("This is expected when f0 is centred on each speaker (f0_st, z-scores), as",
                    "Speaker \u00d7 tone absorbs the variation in speaker intercepts.")
  generic  <- paste("The fixed effects can still be read, but a simpler structure for these",
                    "random effects may fit the data equally well.")
  shiny::testServer(mg_gca(env, mg_data()), {
    txt <- function(spk, spk_r, n0, sig = 2, extra = list(), extra_r = list(), st_in = TRUE) {
      sds  <- c(if (st_in) list(".speaker:.tone" = st), list(.speaker = spk), extra)
      cors <- c(if (st_in) list(".speaker:.tone" = st_r), list(.speaker = spk_r), extra_r)
      gca_singular_text(sds, cors, sig, n0, cols)
    }
    n0_1 <- c(".speaker:.tone" = 0, .speaker = 1)
    # Grey. Speaker intercepts at 0, with speaker slopes
    n <- txt(c("(Intercept)" = 0, ot1 = 3, ot2 = 1), cr(NaN, NaN, 0.3), n0_1)
    expect_true(n$calm)
    expect_identical(n$text, paste(
      "The fit is singular because the talker intercepts are estimated at 0.", calm_mid,
      "Replacing (1 + ot1 + ot2 | talker) with (0 + ot1 + ot2 | talker) in Show R code",
      "gives practically the same estimates."))
    # ... with a by-speaker intercept only
    n <- txt(c("(Intercept)" = 0), r1("(Intercept)"), n0_1)
    expect_true(n$calm)
    expect_identical(n$text, paste(
      "The fit is singular because the talker intercepts are estimated at 0.", calm_mid,
      "Unticking Random intercepts \u203a Speaker gives practically the same estimates."))
    # Near 0 (under a tenth of the residual SD) and perfectly correlated with
    # the ot1 slopes, as on a curated set of f0_st
    n <- txt(c("(Intercept)" = 0.03, ot1 = 0.14, ot2 = 0.12), cr(-1, 0.012, -0.012), n0_1,
             sig = 0.97)
    expect_true(n$calm)
    expect_match(n$text, paste("The fit is singular because the talker intercepts are estimated",
                               "near 0 and are perfectly correlated with the ot1 slopes."),
                 fixed = TRUE)
    # Near 0, the model without them is a different one, whose refit can stay
    # singular: the line says how to fit it, not that it gives the same
    expect_match(n$text, paste("The fixed effects can still be read. To fit without those",
                               "intercepts, replace (1 + ot1 + ot2 | talker) with (0 + ot1 +",
                               "ot2 | talker) in Show R code."), fixed = TRUE)
    expect_no_match(n$text, "same estimates", fixed = TRUE)
    # Near 0 and an exact combination of the two slopes, with no correlation
    # at -1 or 1 (the correlation matrix has determinant 0)
    n <- txt(c("(Intercept)" = 0.03, ot1 = 0.14, ot2 = 0.12), cr(-0.6, 0.8, 0), n0_1,
             sig = 0.97)
    expect_true(n$calm)
    expect_match(n$text, "near 0 and are linearly dependent on the talker slopes.", fixed = TRUE)

    # Amber. The intercepts are not near 0
    n <- txt(c("(Intercept)" = 0.5, ot1 = 0.14, ot2 = 0.12), cr(-1, 0, 0), n0_1, sig = 0.97)
    expect_false(n$calm)
    expect_identical(n$text, paste("The fit is singular. Some of the talker random effects are",
                                   "linearly dependent, so one is perfectly predicted by the",
                                   "others.", generic))
    # ... near 0, but with no speaker x tone term
    n <- txt(c("(Intercept)" = 0.03, ot1 = 0.14, ot2 = 0.12), cr(-1, 0, 0), c(.speaker = 1),
             sig = 0.97, st_in = FALSE)
    expect_false(n$calm)
    expect_match(n$text, generic, fixed = TRUE)
    # ... at 0, with no speaker x tone term
    n <- gca_singular_text(list(.speaker = c("(Intercept)" = 0)),
                           list(.speaker = r1("(Intercept)")), 2, c(.speaker = 1), cols)
    expect_false(n$calm)
    expect_match(n$text, generic, fixed = TRUE)
    # ... the speaker slopes are perfectly correlated too (a slope pair at -1
    # or 1, or 0.99997), so the fit may stay singular without the intercepts
    for (r12 in c(-1, 0.99997)) {
      n <- txt(c("(Intercept)" = 0, ot1 = 3, ot2 = 1), cr(NaN, NaN, r12),
               c(".speaker:.tone" = 0, .speaker = if (r12 == -1) 2 else 1))
      expect_false(n$calm)
      expect_identical(n$text, paste(
        "The fit is singular. The model finds no variation in the talker intercepts. The",
        "talker intercepts at 0 are expected when f0 is centred on each speaker (f0_st,",
        "z-scores), as Speaker \u00d7 tone absorbs the variation in speaker intercepts. To",
        "leave them out, use (0 + ot1 + ot2 | talker) in the formula from Show R code. The",
        "talker ot1 and ot2 slopes are also perfectly correlated, so the fit may stay",
        "singular without the intercepts."))
    }
    # ... a small intercept tied to both slopes, which are tied to each other
    n <- txt(c("(Intercept)" = 0.0529, ot1 = 0.2021, ot2 = 0.039), cr(-1, 1, -1), n0_1, sig = 1)
    expect_false(n$calm)
    # ... a speaker slope with no variation
    n <- txt(c("(Intercept)" = 0, ot1 = 3, ot2 = 0), cr(NaN, NaN, NaN),
             c(".speaker:.tone" = 0, .speaker = 2))
    expect_false(n$calm)
    expect_match(n$text, "no variation in the talker intercepts and talker ot2 slopes.",
                 fixed = TRUE)
    expect_match(n$text, "The remaining random effects may call for a simpler structure.",
                 fixed = TRUE)
    expect_no_match(n$text, "slopes are also", fixed = TRUE)
    # ... three slopes linearly dependent with no pair at -1 or 1 (degree 3:
    # their correlation matrix has determinant 0)
    nm4 <- c("(Intercept)", "ot1", "ot2", "ot3")
    r4  <- matrix(c(1, NaN, NaN, NaN,  NaN, 1, -0.6, 0.8,  NaN, -0.6, 1, 0,  NaN, 0.8, 0, 1), 4,
                  dimnames = list(nm4, nm4))
    n <- txt(c("(Intercept)" = 0, ot1 = 3, ot2 = 1, ot3 = 1), r4,
             c(".speaker:.tone" = 0, .speaker = 1))
    expect_false(n$calm)
    expect_match(n$text, paste("use (0 + ot1 + ot2 + ot3 | talker) in the formula from Show R",
                               "code. The talker slopes are also linearly dependent, so the fit",
                               "may stay singular without the intercepts."), fixed = TRUE)
    # ... the same three slopes independent: grey
    r4[2:4, 2:4] <- diag(3)
    expect_true(txt(c("(Intercept)" = 0, ot1 = 3, ot2 = 1, ot3 = 1), r4,
                    c(".speaker:.tone" = 0, .speaker = 1))$calm)
    # ... speaker x tone is singular too
    n <- txt(c("(Intercept)" = 0, ot1 = 3, ot2 = 1), cr(NaN, NaN, 0.3),
             c(".speaker:.tone" = 1, .speaker = 1))
    expect_false(n$calm)
    expect_identical(n$text, paste(
      "The fit is singular. The model finds no variation in the talker intercepts. The",
      "talker intercepts at 0 are expected when f0 is centred on each speaker (f0_st,",
      "z-scores), as Speaker \u00d7 tone absorbs the variation in speaker intercepts. To",
      "leave them out, use (0 + ot1 + ot2 | talker) in the formula from Show R code. The",
      "remaining random effects may call for a simpler structure."))
    # ... the item intercepts at 0 as well
    n <- txt(c("(Intercept)" = 0, ot1 = 3, ot2 = 1), cr(NaN, NaN, 0.3),
             c(".speaker:.tone" = 0, .speaker = 1, .item = 1),
             extra = list(.item = c("(Intercept)" = 0)),
             extra_r = list(.item = r1("(Intercept)")))
    expect_false(n$calm)
    expect_match(n$text, "no variation in the talker intercepts and item intercepts.",
                 fixed = TRUE)
    expect_match(n$text, "The remaining random effects may call for a simpler structure.",
                 fixed = TRUE)

    # The dimensions a term lacks come from its covariance, not from the
    # zero diagonals of its factor: with the intercept's diagonal at 0, the
    # ot2 diagonal can be near 0 while the two slopes still vary freely
    L <- matrix(c(0, 0.15, 0.05,  0, 0.088, 0.1,  0, 0, 6e-5), 3)
    expect_identical(sum(abs(diag(L)) < 1e-4), 2L)
    expect_identical(gca_lacking(L), 1L)
    expect_identical(gca_lacking(diag(3)), 0L)
    expect_identical(gca_lacking(matrix(0, 1, 1)), 1L)
  })
})

test_that("GCA shows the singular-fit note above the results, grey or amber", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("emmeans")
  env <- mg_env()
  amber <- "background-color:#fff8e1; border-left:4px solid #e0a800;"
  grey  <- "color:#666; font-size:0.85rem;"
  # Every speaker says the same tokens, so there is no speaker variation and
  # the fit is singular
  d <- mg_data()
  d <- d[d$speaker == "S1", ]
  d <- do.call(rbind, lapply(c("S1", "S2", "S3"), function(s)
    transform(d, speaker = s, token = sub("^S1", s, token))))
  shiny::testServer(mg_gca(env, d), {
    mg_set_gca(session, st = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    expect_true(lme4::isSingular(gca_model()))
    # The note reads the Tlist of each term by the names VarCorr() gives it
    expect_setequal(names(lme4::getME(gca_model(), "Tlist")), names(lme4::VarCorr(gca_model())))
    sn <- gca_fit_info()$singular_note
    expect_false(sn$calm)
    expect_match(sn$text, "^The fit is singular\\. ")
    html <- mg_html(output$gca_summary)
    at <- regexpr(sn$text, html, fixed = TRUE)
    expect_true(at > 0)
    expect_true(at < regexpr("Model formula:", html, fixed = TRUE))
    expect_match(html, paste0(amber, ".*", "The fit is singular"))
    expect_no_match(html, grey, fixed = TRUE)
    expect_no_match(html, "\\.(tone|speaker|item|f0)\\b", perl = TRUE)
    # An expected singularity: a grey line in the same place, not amber
    gca_fit_info(utils::modifyList(gca_fit_info(),
                                   list(singular_note = list(calm = TRUE, text = "Grey line."))))
    session$flushReact()
    html <- mg_html(output$gca_summary)
    expect_match(html, paste0(grey, ".*Grey line\\..*Model formula:"))
    expect_no_match(html, amber, fixed = TRUE)
  })
  # A fit that is not singular has no such note
  shiny::testServer(mg_gca(env, mg_varied()), {
    mg_set_gca(session, st = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    expect_false(lme4::isSingular(gca_model()))
    expect_null(gca_fit_info()$singular_note)
    expect_no_match(mg_html(output$gca_summary), "singular", fixed = TRUE)
  })
})

test_that("the Tone menus of Model and GCA say the column is used as a factor", {
  env <- mg_env()
  # Model (Polynomials): tones as text
  d <- mg_data()
  shiny::testServer(mg_model(env, d), {
    ui <- output$ui_model
    opts <- expect_tone_menu(ui, "model_tone_var", d, plain_id = "model_speaker_var")
    expect_identical(names(opts)[opts == "tone"], "tone {character \u2192 factor}")
    expect_identical(mg_selected(ui, "model_tone_var"), "tone")
  })
  # GCA: Chao tone codes as integers
  di <- transform(d, tone = ifelse(tone == "T1", 55L, 35L))
  shiny::testServer(mg_gca(env, di), {
    ui <- output$ui_gca
    opts <- expect_tone_menu(ui, "gca_tone_var", di, plain_id = "gca_speaker_var")
    expect_identical(names(opts)[opts == "tone"], "tone {integer \u2192 factor}")
    expect_identical(mg_selected(ui, "gca_tone_var"), "tone")
  })
})

test_that("GCA's R code brings back a left-out term and names the other term, as fit_gca() does", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("emmeans")
  env <- mg_env()
  # Missing values written as NA, so they are read back as NA (mg_csv()
  # writes blank cells, which come back as "")
  csv_na <- function(d) {
    f <- tempfile(fileext = ".csv")
    utils::write.csv(d, f, row.names = FALSE, na = "NA")
    list(name = sub("[.]csv$", "", f),
         data = shinytone::zero_hz_to_na(shinytone::read_csv_utf8(
           f, stringsAsFactors = FALSE, na.strings = c("NA", "--undefined--"))))
  }
  joined <- function(code) gsub("\n# ", " ", code, fixed = TRUE)
  # One item per tone, and S3 has no item. Speaker x tone is first judged
  # on the rows with an item (S1 and S2), then Item x tone is left out,
  # and Speaker x tone comes back on all 3 speakers.
  d <- mg_data()
  d$item <- ifelse(d$tone == "T1", "wA", "wB")
  d$item[d$speaker == "S3"] <- NA
  p <- csv_na(d)
  shiny::testServer(mg_gca(env, p$data), {
    session$setInputs(dataset_name = p$name)
    mg_set_gca(session, st = TRUE, gca_rs_item_tone = TRUE, gca_show_code = 1)
    code <- mg_code(output$gca_r_code)
    expect_match(code, "tone + (1 | speaker) + (1 + ot1 + ot2 | speaker:tone),\n", fixed = TRUE)
    expect_match(joined(code), "Each tone has only one item", fixed = TRUE)
    expect_no_match(code, "speaker:tone) is left out", fixed = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    expect_identical(gca_formula_str(), paste("f0_corrected ~ (ot1 + ot2) * tone + (1 | speaker) +",
                                              "(1 + ot1 + ot2 | speaker:tone)"))
    expect_true(gca_speaker_tone()$on)
    expect_identical(mg_code(output$gca_r_code), code)
    expect_equal(unname(lme4::fixef(mg_run_code(code))), unname(lme4::fixef(gca_model())),
                 tolerance = 1e-6)
  })

  # Each term passes on its own rows, but not together: with Item x tone
  # in, the model would fit only the rows with an item, which have 2
  # speakers
  set.seed(1)
  tok <- function(id, spk, tone, item, nf) data.frame(
    token = id, speaker = spk, tone = tone, item = item, time = seq(0, 0.1, length.out = nf),
    f0_corrected = 150 + 20 * (tone == "T2") + stats::rnorm(nf, sd = 3), stringsAsFactors = FALSE)
  g <- expand.grid(s = c("S1", "S2"), t = c("T1", "T2"), w = c("w1", "w2"),
                   stringsAsFactors = FALSE)
  d2 <- rbind(
    do.call(rbind, lapply(1:8, function(i) tok(paste0("a", i), g$s[i], g$t[i], g$w[i], 8))),
    do.call(rbind, lapply(1:4, function(i)
      tok(paste0("b", i), "S3", c("T1", "T2")[(i %% 2) + 1], NA, 8))),
    do.call(rbind, lapply(1:30, function(i)
      tok(paste0("c", i), NA, c("T1", "T2")[(i %% 2) + 1], paste0("v", i), 1))))
  p2 <- csv_na(d2)
  shiny::testServer(mg_gca(env, p2$data), {
    session$setInputs(dataset_name = p2$name)
    mg_set_gca(session, st = TRUE, gca_rs_item_tone = TRUE, gca_show_code = 1)
    session$setInputs(gca_ri_speaker = FALSE)
    code <- mg_code(output$gca_r_code)
    expect_match(code, "tone + (1 + ot1 + ot2 | speaker:tone),\n", fixed = TRUE)
    expect_match(joined(code), paste(
      "(1 + ot1 + ot2 | item:tone) is left out, as in the app. With it in, the model would fit",
      "only the rows with an item, and (1 + ot1 + ot2 | speaker:tone) could not be used on",
      "those rows.\nmodel <- lmer("), fixed = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    expect_identical(gca_formula_str(),
                     "f0_corrected ~ (ot1 + ot2) * tone + (1 + ot1 + ot2 | speaker:tone)")
    expect_match(gca_item_tone()$note, "with it in, the model would fit only the rows with an item",
                 fixed = TRUE)
    expect_identical(mg_code(output$gca_r_code), code)
  })
})

test_that("GCA: one token per syllable with the word's own tone gets its own warning", {
  env <- mg_env()
  set.seed(2)
  d <- do.call(rbind, lapply(1:4, function(w) do.call(rbind, lapply(1:2, function(i)
    data.frame(token = sprintf("w%d", w), tone = if (w <= 2) "T1T4" else "T2T1",
               speaker = "S1", item = sprintf("i%d", w), time = 0.25 * (i - 1) + seq(0, 0.2, 0.02),
               f0 = 200 + stats::rnorm(11), syllable_start = c(0, 0.22)[i],
               syllable_end = c(0.22, 0.47)[i], syllable_i = i)))))
  d <- normalise_time_landmarks(d, "time", "syllable", f0 = "f0", token = "token", tone = "tone")
  shiny::testServer(mg_gca(env, d), {
    session$setInputs(gca_dataset = "uploaded", gca_time_var = "syllable_t01",
                      gca_token_var = "syllable_position", gca_tone_var = "tone")
    warn <- mg_html(output$gca_multisyl_note)
    expect_match(warn, paste("The Tone category variable is the same on every syllable of each",
                             "word, so each tone&rsquo;s curve would pool the syllables of its words. For one curve per tone and syllable, pick",
                             "<code>syllable_tone</code>, the word&rsquo;s tone with the syllable&rsquo;s",
                             "place, as the Tone category."),
                 fixed = TRUE)
    session$setInputs(gca_tone_var = "syllable_tone")
    expect_null(output$gca_multisyl_note)
    # Whole words on syllable_t01: the nudge to GAMM, as before
    session$setInputs(gca_token_var = "token", gca_tone_var = "tone")
    expect_match(mg_html(output$gca_multisyl_note), "Are you modelling a multisyllabic time axis?",
                 fixed = TRUE)
  })
  # The predictions carry the mark that Summarise refuses: the word's tone
  # pools the syllables, a tone per syllable does not
  # (two speakers: the random intercept by speaker needs more than one)
  skip_if_not_installed("lme4")
  d2 <- rbind(d, transform(d, speaker = "S2", token = paste0(token, "b"),
                           syllable_position = sub("_", "b_", syllable_position),
                           f0 = f0 + 5))
  pred <- shiny::reactiveVal(NULL)
  shiny::testServer(mg_gca(env, d2, gca_pred_data = pred), {
    mg_set_gca(session, f0 = "f0")
    session$setInputs(gca_time_var = "syllable_t01", gca_token_var = "syllable_position")
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 1)))
    expect_false(is.null(pred()))
    expect_identical(attr(pred(), "pooled"), "tone")
    session$setInputs(gca_tone_var = "syllable_tone")
    suppressWarnings(suppressMessages(session$setInputs(gca_button = 2)))
    expect_true(all(grepl("_[12]$", pred()$tone)))
    expect_null(attr(pred(), "pooled"))
  })
})
