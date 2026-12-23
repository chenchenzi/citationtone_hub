# Part D: lines in the Curate and Visualise plots break at the gaps that
# voiced_run marks (inst/app/ui/curate_ui.R, visualise_ui.R).
# - Curate groups its lines by token and voiced run. Its select, click and
#   hover stay keyed by the token in customdata.
# - Visualise, aligned by a TextGrid tier: each part from its first f0 to its last,
#   by normalise_time_landmarks(), in the plot and the R code. Lines are
#   grouped by token, part and voiced run in both layouts. The token is the
#   Start page's token column (D8). Its R code builds the same groups.

# global.R's definitions and the two modules, with shiny's, dplyr's and
# ggplot2's exports in reach, as in the running app.
dp_env <- function() {
  app <- system.file("app", package = "shinytone")
  skip_if(!nzchar(app), "app not found")
  pkgs <- new.env(parent = globalenv())
  for (p in c("shiny", "dplyr", "ggplot2"))
    for (nm in getNamespaceExports(p)) assign(nm, getExportedValue(p, nm), envir = pkgs)
  env <- new.env(parent = pkgs)
  defs <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("<-")),
                 as.list(parse(file.path(app, "global.R"), keep.source = FALSE, encoding = "UTF-8")))
  for (e in defs) eval(e, env)
  for (f in c("curate_ui.R", "visualise_ui.R"))
    sys.source(file.path(app, "ui", f), env, keep.source = FALSE)
  env
}

# A module's body bound to its extra arguments, for shiny::testServer().
dp_bind <- function(env, name, ...) {
  bound <- function(input, output, session) NULL
  body(bound) <- body(env[[name]])
  environment(bound) <- list2env(list(...), parent = env)
  bound
}

# Curate's events are read before the plot is drawn, so plotly warns that
# they are not registered. Those warnings only are muffled.
dp_quiet <- function(expr) {
  withCallingHandlers(expr, warning = function(w) {
    if (grepl("is not registered", conditionMessage(w), fixed = TRUE))
      invokeRestart("muffleWarning")
  })
}

# Curate bound to data `d`, with the Start page's columns. showNotification()
# is `notify` (silent by default; dp_notes() keeps the messages); pass
# `curated` or `inspect` to read what Curate publishes or to set Inspect's
# result, and `data_in` to change the data later.
dp_curate <- function(env, d, notify = function(...) invisible(NULL),
                      curated = shiny::reactiveVal(NULL), inspect = shiny::reactiveVal(NULL),
                      data_in = shiny::reactiveVal(d)) {
  dp_bind(env, "curate_ui", dataset_in = data_in,
          normalised_data = shiny::reactiveVal(NULL), curated_data = curated,
          inspect_result = inspect, cluster_data = shiny::reactiveVal(NULL),
          curated_norm_data = shiny::reactiveVal(NULL),
          start_cols = shiny::reactiveVal(list(token = "token", time = "time", f0 = "f0")),
          data_version = shiny::reactiveVal(0L), start_settings = NULL,
          showNotification = notify)
}
# Inside testServer: show every tone (or one), then wait out the debounce.
dp_curate_view <- function(session, tone = "__all__") {
  session$setInputs(curate_token_var = "token", curate_tone_var = "tone",
                    curate_speaker_var = "speaker", curate_f0_var = "f0",
                    curate_item_var = "__none__", curate_view_tone = tone,
                    curate_view_speaker = "__all__")
  Sys.sleep(0.15); session$elapse(150); session$flushReact()
}

# The traces of a rendered plotly output.
dp_traces <- function(out) jsonlite::fromJSON(out, simplifyVector = FALSE)$x$data
dp_num <- function(l) vapply(l, function(v) if (is.null(v)) NA_real_ else as.numeric(v), 0)
dp_chr <- function(l) vapply(l, function(v) if (is.null(v)) NA_character_ else as.character(v), "")
# The pieces the line traces draw: each run of points with x and y, one row
# per point, with the trace's name (the status colour) and its customdata.
dp_pieces <- function(traces) {
  out <- list()
  for (tr in traces) {
    if (!grepl("lines", tr$mode, fixed = TRUE)) next
    x <- dp_num(tr$x); y <- dp_num(tr$y); cd <- dp_chr(tr$customdata)
    ok <- !is.na(x) & !is.na(y)
    r <- rle(ok); ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1
    for (k in which(r$values)) {
      i <- starts[k]:ends[k]
      out[[length(out) + 1]] <- data.frame(piece = length(out) + 1L, token = cd[i], time = x[i],
                                            f0 = y[i], status = tr$name, stringsAsFactors = FALSE)
    }
  }
  do.call(rbind, out)
}
# One row per piece: its token, first and last time and points, as text.
dp_piece_keys <- function(P) {
  s <- lapply(split(P, P$piece), function(p)
    sprintf("%s %.6f %.6f %d", p$token[1], min(p$time), max(p$time), nrow(p)))
  sort(unlist(s, use.names = FALSE))
}
# The segments a piece draws between two voiced runs (looked up in `ref` by
# token and time), and between two tokens.
dp_bridges <- function(P, ref) {
  k  <- function(tok, t) paste(tok, sprintf("%.9f", t))
  vr <- ref$voiced_run[match(k(P$token, P$time), k(as.character(ref$token), ref$time))]
  same <- P$piece[-1] == P$piece[-nrow(P)]
  i <- which(same & vr[-1] != vr[-nrow(P)])
  list(n = length(i), tokens = sum(same & P$token[-1] != P$token[-nrow(P)]),
       st = abs(12 * log2(P$f0[i + 1] / P$f0[i])), lookup_na = sum(is.na(vr)))
}

# Long-format f0 like f0_long.csv: 10 ms frames, rows without f0 at the
# edges, a 2-row gap in S1_a, a 1-row gap in S2_a, none in S1_b.
dp_raw <- function() {
  mk <- function(tok, f0, tone) data.frame(token = tok, time = round(0.005 + 0.01 * (seq_along(f0) - 1), 4),
                                           f0 = f0, speaker = substr(tok, 1, 2), tone = tone,
                                           stringsAsFactors = FALSE)
  rbind(mk("S1_a", c(NA, 200, 202, 204, NA, NA, 230, 232, 234, NA), "T1"),
        mk("S1_b", c(NA, 190, 191, 192, 193, 194, 195, NA), "T1"),
        mk("S2_a", c(NA, 150, 151, NA, 160, 161, 162, NA), "T2"))
}

test_that("Curate's lines break at the gaps voiced_run marks, keyed by the token", {
  skip_if_not_installed("plotly")
  env <- dp_env()
  raw <- dp_raw()
  d   <- suppressMessages(drop_rows_without_f0(raw))
  expect_identical(d$voiced_run[d$token == "S1_a"], c(1L, 1L, 1L, 2L, 2L, 2L))

  dp_quiet(shiny::testServer(dp_curate(env, d), {
    dp_curate_view(session)
    tr <- dp_traces(output$curate_plot)
    P  <- dp_pieces(tr)
    # One piece per token and run: S1_a 2, S1_b 1, S2_a 2
    expect_identical(length(unique(P$piece)), 5L)
    expect_identical(as.vector(table(tapply(P$token, P$piece, `[`, 1))[c("S1_a", "S1_b", "S2_a")]),
                     c(2L, 1L, 2L))
    b <- dp_bridges(P, d)
    expect_identical(b$lookup_na, 0L)
    expect_identical(b$n, 0L)
    expect_identical(b$tokens, 0L)
    # Each piece's customdata is still its token, on the lines and the points
    expect_true(all(tapply(P$token, P$piece, function(x) length(unique(x))) == 1))
    pts <- Filter(function(t) grepl("markers", t$mode, fixed = TRUE), tr)
    cd  <- unlist(lapply(pts, function(t) dp_chr(t$customdata)))
    expect_setequal(cd, unique(d$token))
    expect_identical(length(cd), nrow(d))

    # A box selection that catches only the second piece of S1_a selects the
    # token: both its pieces are drawn as selected
    sel <- data.frame(curveNumber = 0L, pointNumber = 3L, x = 0.075, y = 232, customdata = "S1_a")
    session$setInputs(`plotly_selected-curate_plot` = as.character(jsonlite::toJSON(sel)))
    expect_identical(rv_selection(), "S1_a")
    P2 <- dp_pieces(dp_traces(output$curate_plot))
    hit <- P2[P2$status == "selected", ]
    expect_identical(unique(hit$token), "S1_a")
    expect_identical(length(unique(hit$piece)), 2L)
    expect_identical(sort(hit$time), sort(d$time[d$token == "S1_a"]))
    # A click on a point of S2_a's first piece adds S2_a; a click on
    # S1_a's first piece takes S1_a out again
    clk <- data.frame(curveNumber = 1L, pointNumber = 0L, x = 0.015, y = 150, customdata = "S2_a")
    session$setInputs(`plotly_click-curate_plot` = as.character(jsonlite::toJSON(clk)))
    expect_setequal(rv_selection(), c("S1_a", "S2_a"))
    clk <- data.frame(curveNumber = 0L, pointNumber = 0L, x = 0.015, y = 200, customdata = "S1_a")
    session$setInputs(`plotly_click-curate_plot` = as.character(jsonlite::toJSON(clk)))
    expect_identical(rv_selection(), "S2_a")
    # Hover shows the token (nothing is curated yet), on every point
    for (t in pts) {
      expect_identical(t$hoverinfo, "text")
      txt <- unname(dp_chr(t$text))
      cdt <- unname(dp_chr(t$customdata))
      if (length(txt) == 1) txt <- rep(txt, length(cdt))   # plotly writes one text for all
      expect_identical(txt, cdt)
    }
  }))
})

test_that("Curate without voiced_run groups by token, and rows kept draw the same pieces", {
  skip_if_not_installed("plotly")
  env <- dp_env()
  raw <- dp_raw()
  d   <- suppressMessages(drop_rows_without_f0(raw))

  pieces_of <- function(data) {
    got <- new.env()
    dp_quiet(shiny::testServer(dp_curate(env, data), {
      dp_curate_view(session)
      got$P <- dp_pieces(dp_traces(output$curate_plot))
    }))
    got$P
  }
  # The rows removed but no voiced_run (as before Part D): one line per
  # token, which joins the samples on either side of each gap
  token_only <- pieces_of(d[setdiff(names(d), "voiced_run")])
  expect_identical(length(unique(token_only$piece)), 3L)
  b <- dp_bridges(token_only, d)
  expect_identical(b$n, 2L)
  expect_equal(b$st, abs(12 * log2(c(230 / 204, 160 / 151))))

  # The rows kept: the lines break at the rows without f0, the same pieces as
  # the rows removed with voiced_run
  kept    <- pieces_of(raw)
  removed <- pieces_of(d)
  expect_identical(dp_piece_keys(kept), dp_piece_keys(removed))
  expect_identical(nrow(kept), nrow(d))

  # A voiced_run of NA (a row with f0 but no time) is a group of its own, one
  # per token. S1_a and S1_b are both T1, so their NA runs share a panel:
  # paste() keeps them apart, where interaction() would make them one group
  # and draw a segment from one token to the other.
  d2 <- d
  d2$voiced_run[d2$token == "S1_b"][3] <- NA
  d2$voiced_run[d2$token == "S1_a"][2] <- NA
  P <- pieces_of(d2)
  expect_identical(sum(P$token == "S1_b"), sum(d2$token == "S1_b"))
  expect_identical(nrow(P), nrow(d2))
  expect_identical(dp_bridges(P, d2)$tokens, 0L)
  expect_true(all(tapply(P$token, P$piece, function(x) length(unique(x))) == 1))
})

test_that("on f0_long.csv after removal, Curate's All tones view draws no line across a gap", {
  skip_if_not_installed("plotly")
  f <- test_path("..", "..", "test", "f0_long.csv")
  skip_if_not(file.exists(f), "test/f0_long.csv not found")
  env <- dp_env()
  raw <- zero_hz_to_na(read_csv_utf8(f, stringsAsFactors = FALSE,
                                     na.strings = c("NA", "--undefined--")))
  raw$tone    <- sub("^dc[0-9]+[^0-9]+([0-9])s[0-9.]+$", "\\1", raw$token, perl = TRUE)
  raw$speaker <- sub("^(dc[0-9]+).*$", "\\1", raw$token)
  expect_setequal(unique(raw$tone), as.character(1:6))
  d <- suppressMessages(drop_rows_without_f0(raw, token = "token", time = "time", f0 = "f0"))
  expect_identical(nrow(d), 52431L)
  expect_identical(sum(tapply(d$voiced_run, d$token, max) - 1L), 109L)

  pieces_of <- function(data) {
    got <- new.env()
    dp_quiet(shiny::testServer(dp_curate(env, data), {
      dp_curate_view(session)
      got$P <- dp_pieces(dp_traces(output$curate_plot))
    }))
    got$P
  }
  fixed <- pieces_of(d)
  b <- dp_bridges(fixed, d)
  expect_identical(b$lookup_na, 0L)
  expect_identical(b$n, 0L)
  expect_identical(length(unique(fixed$piece)), 1853L + 109L)

  # Grouped by token only, the same data draw 109 bridges, a median jump of
  # about 7.3 semitones
  old <- dp_bridges(pieces_of(d[setdiff(names(d), "voiced_run")]), d)
  expect_identical(old$n, 109L)
  expect_identical(old$tokens, 0L)
  expect_equal(stats::median(old$st), 7.3, tolerance = 0.01)

  # The rows kept (removal unticked): the same pieces
  expect_identical(dp_piece_keys(pieces_of(raw)), dp_piece_keys(fixed))
})

# ---- Curate: the next group, Undo, what the plot shows, the keys ------------
# Relabel, Exclude and Clear curation empty the selection for the next group;
# Undo last step puts back a step and the selection it acted on; the plot
# draws relabelled tokens in blue and excluded ones dotted, the selection in
# red over both; a box or lasso started with Option / Alt takes tokens out;
# the status box counts what is curated; the page script (window.curatePlot
# and the keys), run in node with a stand-in page.

# A showNotification() for dp_curate() that keeps each message in rec$notes.
dp_notes <- function() {
  rec <- new.env()
  rec$notes <- character(0)
  rec$notify <- function(ui, ...) {
    rec$notes <- c(rec$notes, paste(as.character(ui), collapse = ""))
    invisible(NULL)
  }
  rec
}
dp_last_note <- function(rec) rec$notes[length(rec$notes)]

# Inside testServer: press an action button once more.
dp_press <- function(session, id) {
  n <- shiny::isolate(session$input[[id]])
  do.call(session$setInputs, stats::setNames(list(if (is.null(n)) 1L else n + 1L), id))
}

# Inside testServer: a box or lasso over the lines of `toks`, or a click on
# one, as the plot sends it. Each event differs from the one before (in
# pointNumber), as in the browser, where each is sent as an event.
dp_event <- function(session, event, toks) {
  n <- session$userData$dp_n
  n <- if (is.null(n)) 1L else n + 1L
  session$userData$dp_n <- n
  ev <- data.frame(curveNumber = 0L, pointNumber = 100L * n + seq_along(toks) - 1L,
                   x = 0.015, y = 200, customdata = toks)
  do.call(session$setInputs, stats::setNames(list(as.character(jsonlite::toJSON(ev))),
                                              paste0(event, "-curate_plot")))
}
dp_box   <- function(session, toks) dp_event(session, "plotly_selected", toks)
dp_click <- function(session, tok)  dp_event(session, "plotly_click", tok)

# The points of a rendered Curate plot's line (mode "lines") or point
# ("markers") traces, one row each: the trace's name (the status), the token
# (customdata), the hover text, the colour and the line's dash.
dp_points <- function(traces, mode = "markers") {
  rows <- lapply(Filter(function(t) grepl(mode, t$mode, fixed = TRUE), traces), function(t) {
    cd <- dp_chr(t$customdata)
    tx <- dp_chr(t$text)
    if (length(tx) == 1) tx <- rep(tx, length(cd))
    col <- if (mode == "lines") t$line$color else t$marker$color
    data.frame(status = t$name, token = cd, text = tx,
               colour = if (is.null(col)) NA_character_ else col,
               dash = if (is.null(t$line$dash)) NA_character_ else t$line$dash,
               stringsAsFactors = FALSE)[!is.na(cd), , drop = FALSE]
  })
  do.call(rbind, rows)
}
# One value of `col` per token (several, comma-separated, would be a bug).
dp_by_token <- function(P, col) {
  sapply(split(P[[col]], P$token), function(s) paste(unique(s), collapse = ","))
}

test_that("Curate's Relabel, Exclude and Clear curation empty the selection, and a second group keeps its own label", {
  skip_if_not_installed("plotly")
  env <- dp_env()
  d   <- suppressMessages(drop_rows_without_f0(dp_raw()))
  rec <- dp_notes()
  curated_data <- shiny::reactiveVal(NULL)
  dp_quiet(shiny::testServer(dp_curate(env, d, notify = rec$notify, curated = curated_data), {
    dp_curate_view(session)
    invisible(output$curate_plot)
    tone_of <- function(tok) unique(curated_data()$tone[curated_data()$token == tok])

    # The first group: S1_a to "x", with a reason
    dp_box(session, "S1_a")
    expect_identical(rv_selection(), "S1_a")
    session$setInputs(curate_new_label = "x", curate_note = "colloquial")
    dp_press(session, "curate_relabel_apply")
    expect_identical(rv_relabel(), c(S1_a = "x"))
    expect_identical(rv_note(), c(S1_a = "colloquial"))
    expect_identical(rv_selection(), character(0))
    expect_identical(tone_of("S1_a"), "x")

    # The next group: S2_a to "y". S1_a is no longer selected, so it stays
    # "x" (when the selection was kept, S1_a went to "y" as well)
    dp_box(session, "S2_a")
    expect_identical(rv_selection(), "S2_a")
    session$setInputs(curate_new_label = "y", curate_note = "")
    dp_press(session, "curate_relabel_apply")
    expect_identical(rv_relabel(), c(S1_a = "x", S2_a = "y"))
    expect_identical(rv_note(), c(S1_a = "colloquial"))
    expect_identical(rv_selection(), character(0))
    expect_identical(c(tone_of("S1_a"), tone_of("S2_a"), tone_of("S1_b")), c("x", "y", "T1"))
    expect_identical(rv_log()$token, c("S1_a", "S2_a"))
    expect_identical(rv_log()$to, c("x", "y"))

    # Exclude S1_b: it leaves the curated data, the relabels stay
    dp_box(session, "S1_b")
    session$setInputs(curate_note = "creaky")
    dp_press(session, "curate_exclude_apply")
    expect_identical(rv_exclude(), "S1_b")
    expect_identical(rv_note(), c(S1_a = "colloquial", S1_b = "creaky"))
    expect_identical(rv_selection(), character(0))
    expect_false("S1_b" %in% curated_data()$token)
    expect_identical(rv_relabel(), c(S1_a = "x", S2_a = "y"))

    # Clear curation on S1_a and S1_b: their relabel, exclusion and note go
    dp_box(session, c("S1_a", "S1_b"))
    dp_press(session, "curate_clear_apply")
    expect_identical(rv_relabel(), c(S2_a = "y"))
    expect_identical(rv_exclude(), character(0))
    expect_length(rv_note(), 0)
    expect_identical(rv_selection(), character(0))
    expect_identical(tail(rv_log()$action, 2), c("clear", "clear"))
    expect_identical(c(tone_of("S1_a"), tone_of("S1_b")), c("T1", "T1"))

    # With nothing selected, each one says so and changes nothing, and
    # leaves no step to undo
    n_undo <- length(rv_undo())
    for (b in c("curate_relabel_apply", "curate_exclude_apply", "curate_clear_apply"))
      dp_press(session, b)
    expect_identical(rv_relabel(), c(S2_a = "y"))
    expect_identical(rv_exclude(), character(0))
    expect_length(rv_undo(), n_undo)
    expect_identical(sum(rec$notes == "Select one or more tokens first."), 2L)
  }))
})

test_that("Curate: a box or lasso started with Option / Alt takes its tokens out, other drags add, a click toggles", {
  skip_if_not_installed("plotly")
  env <- dp_env()
  d   <- suppressMessages(drop_rows_without_f0(dp_raw()))
  dp_quiet(shiny::testServer(dp_curate(env, d), {
    dp_curate_view(session)
    invisible(output$curate_plot)
    # No drag seen yet (no mode): a box adds
    dp_box(session, c("S1_a", "S2_a"))
    expect_identical(rv_selection(), c("S1_a", "S2_a"))
    session$setInputs(curate_sel_mode = "add")
    dp_box(session, c("S2_a", "S1_b"))
    expect_identical(rv_selection(), c("S1_a", "S2_a", "S1_b"))

    # Option / Alt held: the tokens dragged over leave the selection
    session$setInputs(curate_sel_mode = "remove")
    dp_box(session, c("S1_a", "S1_b"))
    expect_identical(rv_selection(), "S2_a")
    # ... and tokens not selected are left as they are
    dp_box(session, "S1_a")
    expect_identical(rv_selection(), "S2_a")
    # The next drag without Option adds again
    session$setInputs(curate_sel_mode = "add")
    dp_box(session, "S1_a")
    expect_identical(rv_selection(), c("S2_a", "S1_a"))

    # A click toggles one token, whatever the last drag was
    session$setInputs(curate_sel_mode = "remove")
    dp_click(session, "S1_b")
    expect_identical(rv_selection(), c("S2_a", "S1_a", "S1_b"))
    dp_click(session, "S1_b")
    expect_identical(rv_selection(), c("S2_a", "S1_a"))
    session$setInputs(curate_sel_mode = "add")
    dp_click(session, "S2_a")
    expect_identical(rv_selection(), "S1_a")
    P <- dp_points(dp_traces(output$curate_plot))
    expect_identical(unique(P$token[P$status == "selected"]), "S1_a")

    # The buttons the keys A, I and Q press: all in the view, invert, clear
    dp_press(session, "curate_sel_all")
    expect_setequal(rv_selection(), c("S1_a", "S1_b", "S2_a"))
    dp_press(session, "curate_invert")
    expect_identical(rv_selection(), character(0))
    dp_box(session, "S1_b")
    dp_press(session, "curate_clear_selection")
    expect_identical(rv_selection(), character(0))
  }))
})

test_that("Curate's Undo puts back each step and the selection it acted on, the last step first", {
  skip_if_not_installed("plotly")
  env <- dp_env()
  d   <- suppressMessages(drop_rows_without_f0(dp_raw()))
  rec <- dp_notes()
  curated_data <- shiny::reactiveVal(NULL)
  dp_quiet(shiny::testServer(dp_curate(env, d, notify = rec$notify, curated = curated_data), {
    dp_curate_view(session)
    invisible(output$curate_plot)
    state <- function() list(relabel = rv_relabel(), exclude = rv_exclude(), note = rv_note(),
                             log = rv_log(), selection = rv_selection())
    undo  <- function() { dp_press(session, "curate_undo"); state() }

    # Nothing done yet
    s0 <- state()
    expect_identical(undo(), s0)
    expect_identical(dp_last_note(rec), "Nothing to undo.")

    # 1. Relabel S1_a and S1_b to "x", with a reason
    dp_box(session, c("S1_a", "S1_b"))
    session$setInputs(curate_new_label = "x", curate_note = "why")
    sel1 <- rv_selection()
    dp_press(session, "curate_relabel_apply")
    s1 <- state()
    # 2. Exclude S2_a
    dp_box(session, "S2_a")
    session$setInputs(curate_note = "")
    dp_press(session, "curate_exclude_apply")
    s2 <- state()
    # 3. Clear curation on S1_b
    dp_box(session, "S1_b")
    dp_press(session, "curate_clear_apply")
    expect_identical(rv_relabel(), c(S1_a = "x"))
    # 4. Exclude all relabelled (S1_a), with S2_a selected: the selection stays
    dp_box(session, "S2_a")
    s3 <- state()
    dp_press(session, "curate_exclude_relabelled")
    expect_identical(rv_exclude(), c("S2_a", "S1_a"))
    expect_identical(rv_selection(), "S2_a")
    # 5. Reset all curation, with S1_b selected too
    dp_box(session, "S1_b")
    s4 <- state()
    dp_press(session, "curate_reset")
    expect_identical(state()[c("relabel", "exclude", "note", "selection")],
                     s0[c("relabel", "exclude", "note", "selection")])
    expect_identical(nrow(rv_log()), 0L)
    expect_length(rv_undo(), 5)

    # Each Undo puts back the step before, with the selection it acted on
    expect_identical(undo(), s4)
    expect_identical(dp_last_note(rec), "Undone: reset all curation.")
    expect_identical(undo(), s3)
    expect_identical(dp_last_note(rec), "Undone: exclude all 1 relabelled token(s).")
    expect_identical(undo(), modifyList(s2, list(selection = "S1_b")))
    expect_identical(dp_last_note(rec), "Undone: clear curation on 1 token(s).")
    expect_identical(undo(), modifyList(s1, list(selection = "S2_a")))
    expect_identical(dp_last_note(rec), "Undone: exclude 1 token(s).")
    expect_identical(undo(), modifyList(s0, list(selection = sel1)))
    expect_identical(dp_last_note(rec), "Undone: relabel 2 token(s) to \"x\".")
    expect_null(curated_data())
    expect_length(rv_undo(), 0)
    # Nothing more to undo; the state stays
    expect_identical(undo(), modifyList(s0, list(selection = sel1)))
    expect_identical(dp_last_note(rec), "Nothing to undo.")

    # An undone step can be done again, and undone again
    dp_press(session, "curate_relabel_apply")
    expect_identical(rv_relabel(), c(S1_a = "x", S1_b = "x"))
    expect_identical(rv_selection(), character(0))
    expect_identical(undo()$relabel, s0$relabel)
  }))
})

test_that("Curate's Undo after a resume from file; a new upload empties the undo list; it keeps the last 50 steps", {
  skip_if_not_installed("plotly")
  env <- dp_env()
  d   <- suppressMessages(drop_rows_without_f0(dp_raw()))
  # An Annotated CSV: S1_a relabelled to "x" (with a note), S2_a excluded
  ann <- d
  ann$tone_relabelled <- ifelse(ann$token == "S1_a", "x", ann$tone)
  ann$excluded <- ann$token == "S2_a"
  ann$curate_note <- ifelse(ann$token == "S1_a", "from file", "")
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f), add = TRUE)
  utils::write.csv(ann, f, row.names = FALSE)

  rec <- dp_notes()
  dp_quiet(shiny::testServer(dp_curate(env, d, notify = rec$notify), {
    dp_curate_view(session)
    invisible(output$curate_plot)
    # Before the resume: S1_b relabelled to "z"
    dp_box(session, "S1_b")
    session$setInputs(curate_new_label = "z", curate_note = "")
    dp_press(session, "curate_relabel_apply")
    before <- list(rv_relabel(), rv_exclude(), rv_note(), rv_log())
    session$setInputs(curate_resume_file = list(name = "annotated.csv", datapath = f,
                                                size = file.size(f), type = "text/csv"))
    expect_identical(rv_relabel(), c(S1_a = "x"))
    expect_identical(rv_exclude(), "S2_a")
    expect_identical(rv_note(), c(S1_a = "from file"))
    expect_identical(rv_log()$action, c("relabel (restored)", "exclude (restored)"))
    # Undo: the curation from before the resume
    dp_press(session, "curate_undo")
    expect_identical(list(rv_relabel(), rv_exclude(), rv_note(), rv_log()), before)
    expect_identical(dp_last_note(rec), "Undone: resume from annotated.csv.")

    # A new upload starts a new curation, with nothing to undo
    dp_box(session, "S2_a")
    dp_press(session, "curate_exclude_apply")
    expect_length(rv_undo(), 2)
    session$setInputs(uploadfile = list(name = "other.csv", datapath = tempfile()))
    expect_length(rv_undo(), 0)
    expect_length(rv_relabel(), 0)
    expect_length(rv_exclude(), 0)
    dp_press(session, "curate_undo")
    expect_identical(dp_last_note(rec), "Nothing to undo.")
    expect_length(rv_exclude(), 0)

    # The list keeps the last 50 steps: after S1_a to "x" and 50 relabels of
    # S1_b, the first relabel can no longer be undone, the others can
    dp_box(session, "S1_a")
    session$setInputs(curate_new_label = "x")
    dp_press(session, "curate_relabel_apply")
    for (i in 1:50) {
      dp_box(session, "S1_b")
      session$setInputs(curate_new_label = paste0("v", i))
      dp_press(session, "curate_relabel_apply")
    }
    expect_length(rv_undo(), 50)
    expect_identical(rv_undo()[[1]]$what, "relabel 1 token(s) to \"v1\"")
    for (i in 1:50) dp_press(session, "curate_undo")
    expect_identical(rv_relabel(), c(S1_a = "x"))
    dp_press(session, "curate_undo")
    expect_identical(dp_last_note(rec), "Nothing to undo.")
    expect_identical(rv_relabel(), c(S1_a = "x"))
  }))
})

test_that("Curate's plot: relabelled in blue, excluded dotted, the selection in red over both; the hover says what was done", {
  skip_if_not_installed("plotly")
  env <- dp_env()
  d   <- suppressMessages(drop_rows_without_f0(dp_raw()))
  inspect_result <- shiny::reactiveVal(NULL)
  dp_quiet(shiny::testServer(dp_curate(env, d, inspect = inspect_result), {
    dp_curate_view(session)
    # Inspect flagged all three
    inspect_result(data.frame(token = c("S1_a", "S1_b", "S2_a"), flagged_token = TRUE))
    session$flushReact()
    # S1_a relabelled to "x"; S2_a relabelled to "y" and excluded; S1_b only flagged
    dp_box(session, "S1_a")
    session$setInputs(curate_new_label = "x", curate_note = "")
    dp_press(session, "curate_relabel_apply")
    dp_box(session, "S2_a")
    session$setInputs(curate_new_label = "y")
    dp_press(session, "curate_relabel_apply")
    dp_box(session, "S2_a")
    dp_press(session, "curate_exclude_apply")

    tr <- dp_traces(output$curate_plot)
    expect_true(all(c("relabelled", "excluded", "flagged (Inspect)") %in% vapply(tr, `[[`, "", "name")))
    for (mode in c("lines", "markers")) {
      P <- dp_points(tr, mode)
      # Excluded over relabelled over flagged
      expect_identical(dp_by_token(P, "status"),
                       c(S1_a = "relabelled", S1_b = "flagged (Inspect)", S2_a = "excluded"), label = mode)
      # The colours: blue, amber, grey
      expect_match(P$colour[P$status == "relabelled"], "^rgba\\(59,125,216,", label = mode)
      expect_match(P$colour[P$status == "flagged (Inspect)"], "^rgba\\(224,168,0,", label = mode)
      expect_match(P$colour[P$status == "excluded"], "^rgba\\(138,150,160,", label = mode)
      # The hover names the token and what was done to it; customdata is
      # the token alone
      expect_identical(dp_by_token(P, "text"),
                       c(S1_a = "S1_a<br>relabelled to x", S1_b = "S1_b",
                         S2_a = "S2_a<br>relabelled to y<br>excluded"), label = mode)
    }
    # The excluded lines are dotted, and no others
    L <- dp_points(tr, "lines")
    expect_identical(unique(L$dash[L$status == "excluded"]), "dot")
    expect_false(any(L$dash[L$status != "excluded"] %in% "dot"))
    expect_true(all(vapply(Filter(function(t) grepl("markers", t$mode, fixed = TRUE), tr),
                           function(t) identical(t$hoverinfo, "text"), NA)))

    # The selection is red over excluded and relabelled; the hover still
    # says what was done
    dp_box(session, c("S2_a", "S1_a"))
    tr <- dp_traces(output$curate_plot)
    for (mode in c("lines", "markers")) {
      P <- dp_points(tr, mode)
      expect_identical(dp_by_token(P, "status"),
                       c(S1_a = "selected", S1_b = "flagged (Inspect)", S2_a = "selected"), label = mode)
      expect_match(P$colour[P$status == "selected"], "^rgba\\(217,83,79,", label = mode)
      expect_identical(dp_by_token(P, "text")[["S2_a"]], "S2_a<br>relabelled to y<br>excluded")
    }
    L <- dp_points(tr, "lines")
    expect_false(any(L$dash %in% "dot"))
    expect_false(any(c("excluded", "relabelled") %in% vapply(tr, `[[`, "", "name")))
  }))
})

test_that("Curate's plot sends no hover events and binds window.curatePlot with a key of the view alone", {
  skip_if_not_installed("plotly")
  env <- dp_env()
  d   <- suppressMessages(drop_rows_without_f0(dp_raw()))
  data_in <- shiny::reactiveVal(d)
  dp_quiet(shiny::testServer(dp_curate(env, d, data_in = data_in), {
    dp_curate_view(session)
    widget <- function() jsonlite::fromJSON(output$curate_plot, simplifyVector = FALSE)
    w <- widget()
    ev <- unlist(w$x$shinyEvents)
    expect_false("plotly_hover" %in% ev)
    expect_true(all(c("plotly_selected", "plotly_click") %in% ev))
    expect_identical(w$x$source, "curate_plot")
    hooks <- w$jsHooks$render
    expect_length(hooks, 1)
    expect_match(hooks[[1]]$code, "window.curatePlot.bind(el, data.view, data.height)", fixed = TRUE)
    view <- function() widget()$jsHooks$render[[1]]$data$view
    v0 <- view()
    # tone shown | speaker shown | facet | item column | token, tone, speaker
    # and f0 columns | source | a fingerprint of the data
    key_re <- function(tone, spk)
      sprintf("^%s\\|%s\\|\\|__none__\\|token\\|tone\\|speaker\\|f0\\|uploaded\\|[0-9a-f]{32}$", tone, spk)
    expect_match(v0, key_re("__all__", "__all__"))

    # The selection, a relabel and an exclusion leave the key as it is, so a
    # re-draw keeps the zoom and the box / lasso
    dp_box(session, "S1_a")
    expect_identical(view(), v0)
    session$setInputs(curate_new_label = "x", curate_note = "")
    dp_press(session, "curate_relabel_apply")
    expect_identical(view(), v0)
    dp_box(session, "S2_a")
    dp_press(session, "curate_exclude_apply")
    expect_identical(view(), v0)
    # Another tone, speaker or facet is another view
    session$setInputs(curate_view_tone = "T1")
    v1 <- view()
    session$setInputs(curate_view_speaker = "S1")
    v2 <- view()
    session$setInputs(curate_facet_by = "__speaker__")
    v3 <- view()
    expect_identical(length(unique(c(v0, v1, v2, v3))), 4L)
    expect_match(v2, key_re("T1", "S1"))
    dp_box(session, "S1_b")
    expect_identical(view(), v3)

    # So is another item column, and other data with the same columns (a
    # new upload): the zoom of the old plot is not put on the new one
    session$setInputs(curate_facet_by = "__item__", curate_item_var = "speaker")
    v4 <- view()
    d2 <- d; d2$f0 <- d2$f0 + 1
    data_in(d2); session$flushReact()
    v5 <- view()
    expect_identical(length(unique(c(v3, v4, v5))), 3L)
    expect_identical(sub("[0-9a-f]{32}$", "", v5), sub("[0-9a-f]{32}$", "", v4))
    # the same data again is the same view
    data_in(d); session$flushReact()
    expect_identical(view(), v4)
  }))
})

# The place of each panel in a rendered Curate plot: one row per panel
# (its x and y axis) with the box the panel's axes span, from the traces.
dp_panel_boxes <- function(out) {
  w <- jsonlite::fromJSON(out, simplifyVector = FALSE)$x
  ax <- function(id, k) {
    nm <- paste0(k, "axis", sub("^[xy]", "", id))
    unlist(w$layout[[nm]]$domain)
  }
  pairs <- unique(t(vapply(w$data, function(t) c(t$xaxis %||% "x", t$yaxis %||% "y"), c("", ""))))
  do.call(rbind, lapply(seq_len(nrow(pairs)), function(i) {
    x <- ax(pairs[i, 1], "x"); y <- ax(pairs[i, 2], "y")
    data.frame(xa = pairs[i, 1], ya = pairs[i, 2], x0 = x[1], x1 = x[2], y0 = y[1], y1 = y[2])
  }))
}

test_that("Curate's faceted plot puts each panel in its own place, also with 4 panels", {
  skip_if_not_installed("plotly")
  env <- dp_env()
  # plotly takes the columns to be ceiling(panels / rows): the panels per row
  # given to ggplot must agree with that for every count of panels
  for (n in 1:40) {
    k <- env$plotly_facet_ncol(n)
    expect_lte(k, 3)
    expect_identical(ceiling(n / ceiling(n / k)), k, info = paste(n, "panels"))
  }
  expect_identical(env$plotly_facet_ncol(4), 2)
  expect_identical(vapply(c(3, 5, 6, 7, 13), env$plotly_facet_ncol, 0), c(3, 3, 3, 3, 3))

  # One tone, one speaker, 4 items, 3 tokens each, faceted by item (the
  # sample data's tone 6 for one speaker: 4 characters)
  mk <- function(tok, item, tone, base) data.frame(
    token = tok, time = round(0.005 + 0.01 * (0:5), 4), f0 = base + 0:5, speaker = "S1",
    item = item, tone = tone, stringsAsFactors = FALSE)
  items <- c("w1", "w2", "w3", "w4")
  d <- do.call(rbind, unlist(lapply(seq_along(items), function(i) lapply(1:3, function(j)
    mk(sprintf("S1_%s_%d", items[i], j), items[i], "T6", 100 * i + 10 * j))), recursive = FALSE))
  d <- suppressMessages(drop_rows_without_f0(d))
  overlap <- function(b) {
    hit <- FALSE
    for (i in seq_len(nrow(b))) for (j in seq_len(nrow(b))) if (i < j)
      hit <- hit || (b$x0[i] < b$x1[j] && b$x0[j] < b$x1[i] && b$y0[i] < b$y1[j] && b$y0[j] < b$y1[i])
    hit
  }
  dp_quiet(shiny::testServer(dp_curate(env, d), {
    dp_curate_view(session, tone = "T6")
    session$setInputs(curate_facet_by = "__item__", curate_item_var = "item")
    b <- dp_panel_boxes(output$curate_plot)
    expect_identical(nrow(b), 4L)
    expect_false(overlap(b))
    # 2 a row: two columns, two rows
    expect_identical(length(unique(round(b$x0, 3))), 2L)
    expect_identical(length(unique(round(b$y0, 3))), 2L)
    # each panel draws its own item's tokens
    tr <- jsonlite::fromJSON(output$curate_plot, simplifyVector = FALSE)$x$data
    for (t in tr) {
      toks <- unique(unlist(t$customdata))
      toks <- toks[!is.na(toks)]
      if (length(toks)) expect_length(unique(sub("_[0-9]$", "", toks)), 1L)
    }
  }))

  # 2, 3 and 5 panels: up to 3 a row, each in its own place
  for (keep in list(items[1:3], c(items, "w5"), items[1:2])) {
    d2 <- d[d$item %in% keep, ]
    if ("w5" %in% keep) {
      e <- d[d$item == "w1", ]; e$item <- "w5"; e$token <- sub("w1", "w5", e$token)
      d2 <- rbind(d2, e)
    }
    dp_quiet(shiny::testServer(dp_curate(env, d2), {
      dp_curate_view(session, tone = "T6")
      session$setInputs(curate_facet_by = "__item__", curate_item_var = "item")
      b <- dp_panel_boxes(output$curate_plot)
      expect_identical(nrow(b), length(keep))
      expect_false(overlap(b))
      expect_identical(length(unique(round(b$x0, 3))), min(3L, length(keep)))
    }))
  }

  # "All tones" with 4 tones: one panel per tone, each in its own place
  d4 <- d; d4$tone <- c(w1 = "T1", w2 = "T2", w3 = "T3", w4 = "T4")[d4$item]
  dp_quiet(shiny::testServer(dp_curate(env, d4), {
    dp_curate_view(session)
    b <- dp_panel_boxes(output$curate_plot)
    expect_identical(nrow(b), 4L)
    expect_false(overlap(b))
  }))
})

test_that("Curate's faceted plot keeps one panel shape: equal panels, a height that follows the width", {
  skip_if_not_installed("plotly")
  env <- dp_env()
  f <- env$facet_px
  # The pixel height gives panels 1.5 times as wide as tall, at the width
  # the page gives the plot
  panel <- function(w, rows, cols) {
    h <- env$facet_plot_px(w, rows, cols)
    c(w = (w - f$left - f$right - (cols - 1) * f$col_gap) / cols,
      h = (h - f$top - f$bottom - (rows - 1) * f$row_gap) / rows)
  }
  for (w in c(300, 600, 1000, 1600)) for (rc in list(c(5, 3), c(2, 2), c(1, 3), c(3, 3), c(1, 1))) {
    p <- panel(w, rc[1], rc[2])
    expect_lt(abs(p[["h"]] - max(p[["w"]] / 1.5, 30)), 1)
  }
  expect_equal(panel(1000, 5, 3)[["w"]] / panel(1000, 5, 3)[["h"]], 1.5, tolerance = 0.01)
  expect_equal(panel(1600, 1, 1)[["w"]] / panel(1600, 1, 1)[["h"]], 1.5, tolerance = 0.01)
  # The CSS height is the same formula on the box's width (100cqw), with a
  # panel at most three quarters as tall as the window allows (100vh)
  css <- env$facet_plot_css(5, 3)
  expect_match(css, "^calc\\(.*100cqw.*\\)$")
  expect_true(endsWith(css, paste0(env$facet_panel_cap_css, "))")))
  num <- as.numeric(regmatches(css, gregexpr("[0-9.]+", css))[[1]])
  # calc(A px + rows * clamp(min px, k * (100cqw - B px), max(C px, s * (100vh - D px))))
  cap <- function(vh) max(num[7], num[8] * (vh - num[10]))
  at <- function(w, vh) num[1] + num[2] * min(max(num[4] * (w - num[6]), num[3]), cap(vh))
  for (w in c(200, 600, 1000, 1600, 2600)) for (vh in c(400, 900, 1300))
    expect_lt(abs(at(w, vh) - env$facet_plot_px(w, 5, 3, max_panel = cap(vh))), 1)
  # The cap: three quarters of the window's height less the plot's margins
  # and 120 pixels for the page's navigation bar, and at least 300 pixels;
  # the server's facet_panel_cap_px() is the same
  expect_identical(c(num[7], num[8], num[10]), c(300, 0.75, f$top + f$bottom + 120))
  for (vh in c(300, 652, 900, 994, 1440)) expect_equal(env$facet_panel_cap_px(vh), cap(vh))
  # Where the cap applies, the box is as wide as panels of that height need,
  # so the height from the width alone (the server's) is the browser's
  for (cols in 1:3) {
    mw <- env$facet_plot_max_width_css(cols)
    expect_true(startsWith(mw, paste0("calc(", cols * 1.5, " * ", env$facet_panel_cap_css, " + ")))
    expect_match(mw, " \\+ [0-9]+px\\)$")
    m <- as.numeric(regmatches(mw, gregexpr("[0-9.]+", mw))[[1]])
    # calc(k * max(C px, s * (100vh - D px)) + B px)
    for (vh in c(400, 900, 1300)) {
      W <- m[1] * max(m[2], m[3] * (vh - m[5])) + m[6]
      for (rows in 1:3)
        expect_lt(abs(env$facet_plot_px(W, rows, cols) -
                      (f$top + f$bottom + (rows - 1) * f$row_gap + rows * cap(vh))), 1)
    }
  }
  # A very narrow plot still gets panels 30 pixels tall
  expect_identical(env$facet_plot_px(100, 2, 3), 42 + 90 + 45 + 2 * 30)

  # 15 items: 5 rows of 3. ggplotly() gives the edge rows and columns more
  # room; after plotly_even_facets() every panel is the same size. With 5
  # rows, a plot laid out at ggplotly()'s own size (640 x 480) would have
  # wide gaps and flat panels, so the shape and the gaps in pixels show
  # that it was laid out at the size it is drawn.
  mk <- function(tok, item, base, speaker = "S1") data.frame(
    token = tok, time = round(0.005 + 0.01 * (0:5), 4), f0 = base + 0:5, speaker = speaker,
    item = item, tone = "T6", stringsAsFactors = FALSE)
  items <- paste0("w", 1:15)
  d <- do.call(rbind, unlist(lapply(seq_along(items), function(i) lapply(1:2, function(j)
    mk(sprintf("S1_%s_%d", items[i], j), items[i], 100 * i + 10 * j))), recursive = FALSE))
  d <- suppressMessages(drop_rows_without_f0(d))
  dp_quiet(shiny::testServer(dp_curate(env, d), {
    dp_curate_view(session, tone = "T6")
    session$setInputs(curate_facet_by = "__item__", curate_item_var = "item")
    w <- jsonlite::fromJSON(output$curate_plot, simplifyVector = FALSE)$x
    b <- dp_panel_boxes(output$curate_plot)
    expect_identical(nrow(b), 15L)
    expect_lt(diff(range(b$x1 - b$x0)), 1e-6)
    expect_lt(diff(range(b$y1 - b$y0)), 1e-6)
    xs <- unique(round(b[order(b$x0), c("x0", "x1")], 9)); ys <- unique(round(b[order(b$y0), c("y0", "y1")], 9))
    expect_identical(c(nrow(xs), nrow(ys)), c(3L, 5L))
    expect_lt(diff(range(xs$x0[-1] - xs$x1[-3])), 1e-6)   # the gaps stay equal
    expect_lt(diff(range(ys$y0[-1] - ys$y1[-5])), 1e-6)
    expect_equal(c(xs$x0[1], xs$x1[3], ys$y0[1], ys$y1[5]), c(0, 1, 0, 1), tolerance = 1e-6)
    # The panels' shape at the width the plot was laid out for (the width
    # Shiny reports, else 1000): about 1.5
    W <- shiny::isolate(session$clientData$output_curate_plot_width)
    if (!(is.numeric(W) && length(W) == 1 && W > 0)) W <- 1000
    m <- w$layout$margin; H <- env$facet_plot_px(W, 5, 3)
    ratio <- (b$x1[1] - b$x0[1]) * (W - m$l - m$r) / ((b$y1[1] - b$y0[1]) * (H - m$t - m$b))
    expect_gt(ratio, 1.4); expect_lt(ratio, 1.6)
    # The gaps in pixels, at the size the plot is laid out for less the
    # margins ggplotly() set: facet_px's between rows (ggplotly() means less
    # for the strip), at least facet_px's between columns (more if the y
    # tick labels need it)
    expect_equal((ys$y0[2] - ys$y1[1]) * (H - m$t - m$b), f$row_gap, tolerance = 1e-6)
    expect_gte((xs$x0[2] - xs$x1[1]) * (W - m$l - m$r), f$col_gap - 1e-6)
    # The size comes from the page, not from the plot
    expect_null(w$layout$width); expect_null(w$layout$height)
    # The legend sits at the bottom edge at any height
    expect_equal(w$layout$legend[c("yref", "y", "yanchor")],
                 list(yref = "container", y = 0, yanchor = "bottom"))
    expect_equal(m$b, f$bottom)
    # Strips and their labels moved with their panels: each strip sits on
    # top of a panel and spans it; each label is centred over a panel
    strips <- Filter(function(s) identical(s$ysizemode, "pixel"), w$layout$shapes)
    expect_length(strips, 15L)
    for (s in strips) {
      hit <- abs(b$y1 - s$yanchor) < 1e-6 & abs(b$x0 - s$x0) < 1e-6 & abs(b$x1 - s$x1) < 1e-6
      expect_true(any(hit))
    }
    labs <- Filter(function(a) a$text %in% items, w$layout$annotations)
    expect_length(labs, 15L)
    for (a in labs) expect_true(any(abs((b$x0 + b$x1) / 2 - a$x) < 1e-6 & abs(b$y1 - a$y) < 1e-6))
    # The holder: a box whose width the height follows, and a pixel height
    # before it for browsers without container units
    html <- as.character(output$curate_plot_holder$html)
    expect_match(html, "container-type: inline-size", fixed = TRUE)
    expect_match(html, paste0("max-width:", env$facet_plot_max_width_css(3), ";height:", H,
                              "px;height:", env$facet_plot_css(5, 3), ";"), fixed = TRUE)
    expect_match(html, paste0('data-height="', env$facet_plot_css(5, 3), '"'), fixed = TRUE)

    # One panel without Facet by: the same box for one panel, laid out at
    # the same size, and the legend at the bottom too
    session$setInputs(curate_facet_by = "__none__")
    html <- as.character(output$curate_plot_holder$html)
    expect_match(html, paste0("max-width:", env$facet_plot_max_width_css(1), ";height:",
                              env$facet_plot_px(W, 1, 1), "px;height:",
                              env$facet_plot_css(1, 1), ";"), fixed = TRUE)
    expect_match(html, paste0('data-height="', env$facet_plot_css(1, 1), '"'), fixed = TRUE)
    one <- jsonlite::fromJSON(output$curate_plot, simplifyVector = FALSE)
    expect_identical(nrow(dp_panel_boxes(output$curate_plot)), 1L)
    expect_null(one$x$layout$width); expect_null(one$x$layout$height)
    expect_equal(one$x$layout$legend[c("yref", "y", "yanchor")],
                 list(yref = "container", y = 0, yanchor = "bottom"))
    expect_equal(one$jsHooks$render[[1]]$data$height, env$facet_plot_px(W, 1, 1))
    # No strip, but facet_px's top margin all the same (ggplotly() would
    # give it less), so its panel has the shape of one speaker's
    expect_equal(one$x$layout$margin[c("t", "b")], list(t = f$top, b = f$bottom))
  }))

  # 6 items: 2 rows of 3. ggplotly() makes a gap a fraction of the whole
  # height, margins included, so on its own the gap between 2 rows would be
  # smaller than the strip; it keeps facet_px's size
  dp_quiet(shiny::testServer(dp_curate(env, d[d$item %in% items[1:6], ]), {
    dp_curate_view(session, tone = "T6")
    session$setInputs(curate_facet_by = "__item__", curate_item_var = "item")
    b <- dp_panel_boxes(output$curate_plot)
    expect_identical(nrow(b), 6L)
    W <- shiny::isolate(session$clientData$output_curate_plot_width)
    if (!(is.numeric(W) && length(W) == 1 && W > 0)) W <- 1000
    H <- env$facet_plot_px(W, 2, 3)
    m <- jsonlite::fromJSON(output$curate_plot, simplifyVector = FALSE)$x$layout$margin
    ys <- unique(round(b[order(b$y0), c("y0", "y1")], 9))
    expect_identical(nrow(ys), 2L)
    expect_equal((ys$y0[2] - ys$y1[1]) * (H - m$t - m$b), f$row_gap, tolerance = 1e-6)
    expect_lt(diff(range(b$y1 - b$y0)), 1e-6)
  }))
})

test_that("plotly_even_facets() gives each gap the pixels ggplotly() meant, and at least facet_px's", {
  env <- dp_env()
  f <- env$facet_px
  # A layout like ggplotly()'s: 3 columns and 2 rows, with gaps of `gx` of
  # the whole width and `gy` of the whole height
  fake <- function(gx, gy) {
    pw <- (1 - 2 * gx) / 3; ph <- (1 - gy) / 2
    lay <- list(shapes = list(), annotations = list())
    for (i in 1:3) lay[[paste0("xaxis", if (i > 1) i)]] <- list(domain = list((i - 1) * (pw + gx), (i - 1) * (pw + gx) + pw))
    for (j in 1:2) lay[[paste0("yaxis", if (j > 1) j)]] <- list(domain = list((j - 1) * (ph + gy), (j - 1) * (ph + gy) + ph))
    list(x = list(layout = lay))
  }
  gaps <- function(gg) {
    lay <- gg$x$layout
    x <- t(sapply(lay[c("xaxis", "xaxis2", "xaxis3")], function(a) unlist(a$domain)))
    y <- t(sapply(lay[c("yaxis", "yaxis2")], function(a) unlist(a$domain)))
    c(x = unname(x[2, 1] - x[1, 2]), y = unname(y[2, 1] - y[1, 2]), w = diff(range(x[, 2] - x[, 1])))
  }
  W <- 1000; H <- 500
  # Wide gaps (80 and 60 pixels meant): kept in pixels, so a larger share
  # of the panels' part than of the whole
  g <- gaps(env$plotly_even_facets(fake(0.08, 0.12), width = W, height = H))
  expect_equal(g[["x"]], 0.08 * W / (W - f$left - f$right), tolerance = 1e-9)
  expect_equal(g[["y"]], 0.12 * H / (H - f$top - f$bottom), tolerance = 1e-9)
  expect_lt(g[["w"]], 1e-9)
  # Narrow gaps (20 and 10 pixels meant): facet_px's instead
  g <- gaps(env$plotly_even_facets(fake(0.02, 0.02), width = W, height = H))
  expect_equal(g[["x"]], f$col_gap / (W - f$left - f$right), tolerance = 1e-9)
  expect_equal(g[["y"]], f$row_gap / (H - f$top - f$bottom), tolerance = 1e-9)
  # Without a size, the gaps stay as they are
  g <- gaps(env$plotly_even_facets(fake(0.02, 0.05)))
  expect_equal(unname(g[c("x", "y")]), c(0.02, 0.05), tolerance = 1e-9)
})

test_that("Curate draws a faceted plot again at a new width, in the same holder", {
  skip_if_not_installed("plotly")
  env <- dp_env()
  f <- env$facet_px
  n <- 0L
  real <- plotly::plotlyOutput
  testthat::local_mocked_bindings(plotlyOutput = function(...) { n <<- n + 1L; real(...) },
                                  .package = "plotly")
  mk <- function(tok, item, base) data.frame(
    token = tok, time = round(0.005 + 0.01 * (0:5), 4), f0 = base + 0:5, speaker = "S1",
    item = item, tone = "T6", stringsAsFactors = FALSE)
  items <- paste0("w", 1:6)
  d <- do.call(rbind, unlist(lapply(seq_along(items), function(i) lapply(1:2, function(j)
    mk(sprintf("S1_%s_%d", items[i], j), items[i], 100 * i + 10 * j))), recursive = FALSE))
  d <- suppressMessages(drop_rows_without_f0(d))
  dp_quiet(shiny::testServer(dp_curate(env, d), {
    # A width that can change, as in the browser
    session$clientData <- shiny::reactiveValues(output_curate_plot_width = 600)
    dp_curate_view(session, tone = "T6")
    session$setInputs(curate_facet_by = "__item__", curate_item_var = "item")
    row_gap <- function(W) {
      b <- dp_panel_boxes(output$curate_plot)
      m <- jsonlite::fromJSON(output$curate_plot, simplifyVector = FALSE)$x$layout$margin
      ys <- unique(round(b[order(b$y0), c("y0", "y1")], 9))
      (ys$y0[2] - ys$y1[1]) * (env$facet_plot_px(W, 2, 3) - m$t - m$b)
    }
    height <- function() jsonlite::fromJSON(output$curate_plot, simplifyVector = FALSE)$jsHooks$render[[1]]$data$height
    expect_equal(row_gap(600), f$row_gap, tolerance = 1e-6)
    expect_equal(height(), env$facet_plot_px(600, 2, 3))
    holders <- n
    # A wider window: the plot is laid out again for the new width (the gap
    # between rows stays 45 pixels), and the holder stays
    session$clientData$output_curate_plot_width <- 900
    session$flushReact()
    expect_equal(row_gap(900), f$row_gap, tolerance = 1e-6)
    expect_equal(height(), env$facet_plot_px(900, 2, 3))
    expect_identical(n, holders)
    # A width of 0 is left out
    session$clientData$output_curate_plot_width <- 0
    session$flushReact()
    expect_equal(height(), env$facet_plot_px(900, 2, 3))
  }))
})

test_that("Curate lays a plot out at once for the width of its new box", {
  skip_if_not_installed("plotly")
  env <- dp_env()
  f <- env$facet_px
  # Each draw of the plot calls ggplotly() once
  k <- 0L
  real <- plotly::ggplotly
  testthat::local_mocked_bindings(ggplotly = function(...) { k <<- k + 1L; real(...) },
                                  .package = "plotly")
  # The box's width from the column's width and the window's height: one
  # column of panels is capped by the window's height (panels at most
  # 0.75 * (1000 - 252) = 561 tall: 1.5 * 561 + 69 = 910.5), three columns
  # are not
  cap <- 0.75 * (1000 - f$top - f$bottom - 120)
  expect_equal(env$facet_plot_box_px(1666.5, 1000, 1), 1.5 * cap + f$left + f$right)
  expect_equal(env$facet_plot_box_px(1666.5, 1000, 3), 1666.5)
  expect_equal(env$facet_plot_box_px(800, 1000, 1), 800)
  expect_equal(env$facet_plot_box_px(1666.5, 400, 1), 1.5 * 300 + f$left + f$right)  # at least 300
  # Two or three columns capped by a short window: their gaps count too
  # (panels at most 0.75 * (800 - 252) = 411 tall)
  expect_equal(env$facet_plot_box_px(1666.5, 800, 2), 3 * 411 + f$left + f$right + f$col_gap)
  expect_equal(env$facet_plot_box_px(5000, 800, 3), 4.5 * 411 + f$left + f$right + 2 * f$col_gap)
  # The same width as the box's CSS max-width, min(column, max-width), at
  # any column, window height and number of columns
  for (cols in 1:3) {
    m <- as.numeric(regmatches(env$facet_plot_max_width_css(cols),
                               gregexpr("[0-9.]+", env$facet_plot_max_width_css(cols)))[[1]])
    # calc(K * max(least px, s * (100vh - less px)) + B px)
    for (vh in c(300, 652, 700, 1000, 1440)) for (col in c(400, 900, 1666.5, 4000))
      expect_equal(env$facet_plot_box_px(col, vh, cols),
                   min(col, m[1] * max(m[2], m[3] * (vh - m[5])) + m[6]), label = paste(cols, vh, col))
  }
  # The CSS has the same numbers
  expect_identical(env$facet_panel_cap_css, "max(300px, 0.75 * (100vh - 252px))")
  mk <- function(tok, item, base) data.frame(
    token = tok, time = round(0.005 + 0.01 * (0:5), 4), f0 = base + 0:5, speaker = "S1",
    item = item, tone = "T6", stringsAsFactors = FALSE)
  items <- paste0("w", 1:6)
  d <- do.call(rbind, unlist(lapply(seq_along(items), function(i) lapply(1:2, function(j)
    mk(sprintf("S1_%s_%d", items[i], j), items[i], 100 * i + 10 * j))), recursive = FALSE))
  d <- suppressMessages(drop_rows_without_f0(d))
  dp_quiet(shiny::testServer(dp_curate(env, d), {
    # Shiny reports the plot's width; once the page has reported the room
    # the plot has, the width comes from that
    session$clientData <- shiny::reactiveValues(output_curate_plot_width = 1666.5)
    dp_curate_view(session, tone = "T6")
    session$setInputs(curate_plot_room = list(w = 1666.5, h = 1000))
    height <- function() jsonlite::fromJSON(output$curate_plot, simplifyVector = FALSE)$jsHooks$render[[1]]$data$height
    holder <- function() as.character(output$curate_plot_holder$html)
    one <- env$facet_plot_box_px(1666.5, 1000, 1)
    expect_equal(height(), env$facet_plot_px(one, 1, 1))
    # One panel to six (2 rows of 3): drawn once, at the full width, in a
    # new holder whose height in pixels is for that width
    k0 <- k
    session$setInputs(curate_facet_by = "__item__", curate_item_var = "item")
    expect_equal(height(), env$facet_plot_px(1666.5, 2, 3))
    expect_match(holder(), paste0(";height:", env$facet_plot_px(1666.5, 2, 3), "px;"), fixed = TRUE)
    expect_identical(k, k0 + 1L)
    # And back: drawn once, at the narrower width
    session$setInputs(curate_facet_by = "__none__")
    expect_equal(height(), env$facet_plot_px(one, 1, 1))
    expect_identical(k, k0 + 2L)
    # A shorter window narrows the one panel's box: drawn again
    session$setInputs(curate_plot_room = list(w = 1666.5, h = 700))
    expect_equal(height(), env$facet_plot_px(env$facet_plot_box_px(1666.5, 700, 1), 1, 1))
    expect_identical(k, k0 + 3L)
    # With six panels, a taller window leaves the box as wide as the
    # column, so the plot is not drawn again
    session$setInputs(curate_facet_by = "__item__")
    k1 <- k
    session$setInputs(curate_plot_room = list(w = 1666.5, h = 1100))
    invisible(output$curate_plot)
    expect_identical(k, k1)
    # Sizes that are not positive are left out
    session$setInputs(curate_plot_room = list(w = 0, h = 1100))
    invisible(output$curate_plot)
    expect_identical(k, k1)
    expect_equal(height(), env$facet_plot_px(1666.5, 2, 3))
  }))
})

test_that("Curate draws the plot holder again only when the panels' rows or columns change", {
  skip_if_not_installed("plotly")
  env <- dp_env()
  # Only the holder calls plotlyOutput(); each call makes a new plot
  # element, which plotly then draws twice
  n <- 0L
  real <- plotly::plotlyOutput
  testthat::local_mocked_bindings(plotlyOutput = function(...) { n <<- n + 1L; real(...) },
                                  .package = "plotly")
  # 3 speakers, 2 tones; every speaker says every item
  mk <- function(spk, item, tone, j) data.frame(
    token = sprintf("%s_%s_%d", spk, item, j), time = round(0.005 + 0.01 * (0:5), 4),
    f0 = 100 + 10 * j + 0:5, speaker = spk, item = item, tone = tone, stringsAsFactors = FALSE)
  d <- do.call(rbind, unlist(lapply(c("S1", "S2", "S3"), function(s)
    lapply(1:2, function(j) rbind(mk(s, "a", "T1", j), mk(s, "b", "T2", j)))), recursive = FALSE))
  d <- suppressMessages(drop_rows_without_f0(d))
  dp_quiet(shiny::testServer(dp_curate(env, d), {
    holder <- function() invisible(output$curate_plot_holder)
    # All tones: 2 panels, for all speakers and for each one
    dp_curate_view(session); holder(); n0 <- n
    expect_gt(n0, 0L)
    for (s in c("S1", "S2", "__all__")) { session$setInputs(curate_view_speaker = s); holder() }
    expect_identical(n, n0)
    # One tone, one panel: drawn once, then not again for each speaker
    session$setInputs(curate_view_tone = "T1"); holder()
    n1 <- n; expect_identical(n1, n0 + 1L)
    for (s in c("S1", "S2", "__all__")) { session$setInputs(curate_view_speaker = s); holder() }
    expect_identical(n, n1)
    # Facet by speaker: 3 panels for all speakers, 1 for one speaker
    session$setInputs(curate_facet_by = "__speaker__"); holder()
    n2 <- n; expect_identical(n2, n1 + 1L)
    session$setInputs(curate_view_speaker = "S1"); holder()
    expect_identical(n, n2 + 1L)
    session$setInputs(curate_view_speaker = "S2"); holder()   # still 1 panel
    expect_identical(n, n2 + 1L)
    # Without facets: 1 panel, so the same holder
    session$setInputs(curate_facet_by = "__none__"); holder()
    expect_identical(n, n2 + 1L)
  }))
})

test_that("Curate's status box counts what is curated, by new label, with a link to the log", {
  skip_if_not_installed("plotly")
  env <- dp_env()
  d   <- suppressMessages(drop_rows_without_f0(dp_raw()))
  dp_quiet(shiny::testServer(dp_curate(env, d), {
    dp_curate_view(session)
    box <- function() paste(as.character(output$curate_status_box$html), collapse = "")
    expect_false(grepl("Curated so far", box(), fixed = TRUE))
    expect_false(grepl("curate_log_anchor", box(), fixed = TRUE))
    # The log's heading is where the link goes, and it stops below the
    # sticky navbar
    expect_match(paste(output$curate_log_block$html, collapse = ""),
                 '<h4 id="curate_log_anchor" style="[^"]*scroll-margin-top: 80px;[^"]*">Curation log</h4>')

    # Only an exclusion: no labels to list
    dp_box(session, "S1_b")
    dp_press(session, "curate_exclude_apply")
    b <- box()
    expect_match(b, "Curated so far", fixed = TRUE)
    expect_match(b, "<strong>0</strong> relabelled &middot; <strong>1</strong> excluded", fixed = TRUE)
    expect_match(b, '<a href="#curate_log_anchor"[^>]*>see the curation log</a>')
    expect_false(grepl("to [^ ]+: [0-9]", b))

    # Relabels: per new label, in the order of the Tone menu (T2 before T10)
    dp_box(session, c("S1_a", "S1_b"))
    session$setInputs(curate_new_label = "T10", curate_note = "")
    dp_press(session, "curate_relabel_apply")
    dp_box(session, "S2_a")
    session$setInputs(curate_new_label = "T2")
    dp_press(session, "curate_relabel_apply")
    b <- box()
    expect_match(b, "<strong>3</strong> relabelled &middot; <strong>1</strong> excluded", fixed = TRUE)
    # The link comes first, so a long list of labels cannot hide it; the
    # list is also the line's tooltip
    expect_match(b, '<div [^>]*title="to T2: 1 \u00b7 to T10: 2">\\s*<a href="#curate_log_anchor"[^>]*>see the curation log</a>\\s*\u00b7 to T2: 1 \u00b7 to T10: 2\\s*</div>',
                 perl = TRUE)

    # Everything reset: the chip goes
    dp_press(session, "curate_reset")
    expect_false(grepl("Curated so far", box(), fixed = TRUE))
  }))
})

test_that("Curate takes each box, lasso and click, also one that sends the same points as the one before", {
  skip_if_not_installed("plotly")
  env <- dp_env()
  d   <- suppressMessages(drop_rows_without_f0(dp_raw()))
  dp_quiet(shiny::testServer(dp_curate(env, d), {
    dp_curate_view(session)
    invisible(output$curate_plot)
    # The same payload each time, as plotly sends for the same points (box
    # a group, Q, box it again: the tokens are back in the same trace)
    same <- function(event, toks) {
      ev <- data.frame(curveNumber = 0L, pointNumber = seq_along(toks) - 1L, x = 0.015, y = 200,
                       customdata = toks)
      do.call(session$setInputs, stats::setNames(list(as.character(jsonlite::toJSON(ev))),
                                                  paste0(event, "-curate_plot")))
    }
    same("plotly_selected", c("S1_a", "S1_b"))
    expect_identical(rv_selection(), c("S1_a", "S1_b"))
    dp_press(session, "curate_clear_selection")
    expect_identical(rv_selection(), character(0))
    # (with plotly's default priority, this box was dropped as a repeat)
    same("plotly_selected", c("S1_a", "S1_b"))
    expect_identical(rv_selection(), c("S1_a", "S1_b"))
    # Option / Alt over the same points takes them out
    session$setInputs(curate_sel_mode = "remove")
    same("plotly_selected", c("S1_a", "S1_b"))
    expect_identical(rv_selection(), character(0))
    # The same line clicked twice: in, then out
    session$setInputs(curate_sel_mode = "add")
    same("plotly_click", "S2_a")
    expect_identical(rv_selection(), "S2_a")
    same("plotly_click", "S2_a")
    expect_identical(rv_selection(), character(0))
    # A deselect (NULL), and the empty event that follows when the page
    # drops plotly's box, change nothing
    same("plotly_selected", "S1_b")
    session$setInputs(`plotly_selected-curate_plot` = NULL)
    session$setInputs(`plotly_selected-curate_plot` = "[]")
    session$setInputs(`plotly_click-curate_plot` = NULL)
    expect_identical(rv_selection(), "S1_b")
  }))
})

test_that("Curate's hover text shows a label with < or & as typed, not as markup", {
  skip_if_not_installed("plotly")
  env <- dp_env()
  d   <- suppressMessages(drop_rows_without_f0(dp_raw()))
  dp_quiet(shiny::testServer(dp_curate(env, d), {
    dp_curate_view(session)
    dp_box(session, "S1_a")
    session$setInputs(curate_new_label = "<b>X&Y", curate_note = "")
    dp_press(session, "curate_relabel_apply")
    expect_identical(rv_relabel(), c(S1_a = "<b>X&Y"))
    P <- dp_points(dp_traces(output$curate_plot))
    expect_identical(dp_by_token(P, "text")[["S1_a"]], "S1_a<br>relabelled to &lt;b&gt;X&amp;Y")
    expect_identical(dp_by_token(P, "text")[["S1_b"]], "S1_b")
  }))
})

test_that("Curate's Reset and Exclude all relabelled add no undo step when they change nothing", {
  skip_if_not_installed("plotly")
  env <- dp_env()
  d   <- suppressMessages(drop_rows_without_f0(dp_raw()))
  rec <- dp_notes()
  dp_quiet(shiny::testServer(dp_curate(env, d, notify = rec$notify), {
    dp_curate_view(session)
    # Nothing curated: Reset says so, keeps the selection, adds no step
    dp_box(session, "S1_a")
    dp_press(session, "curate_reset")
    expect_identical(dp_last_note(rec), "Nothing to reset.")
    expect_length(rv_undo(), 0)
    expect_identical(rv_selection(), "S1_a")
    # S1_a relabelled, then all relabelled excluded: two steps
    session$setInputs(curate_new_label = "x", curate_note = "")
    dp_press(session, "curate_relabel_apply")
    dp_press(session, "curate_exclude_relabelled")
    expect_identical(rv_exclude(), "S1_a")
    expect_length(rv_undo(), 2)
    # Again, with every relabelled token excluded already: no step, no log row
    dp_press(session, "curate_exclude_relabelled")
    expect_identical(dp_last_note(rec), "Every relabelled token is already excluded.")
    expect_length(rv_undo(), 2)
    expect_identical(rv_log()$action, c("relabel", "exclude (all relabelled)"))
    # So one Undo takes back the exclusion itself
    dp_press(session, "curate_undo")
    expect_identical(dp_last_note(rec), "Undone: exclude all 1 relabelled token(s).")
    expect_identical(rv_exclude(), character(0))
    # A log with rows is something to reset, even with no relabel left
    dp_box(session, "S1_a")
    dp_press(session, "curate_clear_apply")
    expect_length(rv_relabel(), 0)
    n <- length(rv_undo())
    dp_press(session, "curate_reset")
    expect_identical(dp_last_note(rec), "All curation reset.")
    expect_length(rv_undo(), n + 1)
    expect_identical(nrow(rv_log()), 0L)
  }))
})

# The page script in Curate's discovery panel (where it defines
# window.curatePlot and the keys).
dp_cur_js <- function(html) {
  s <- regmatches(html, gregexpr("(?s)<script>.*?</script>", html, perl = TRUE))[[1]]
  s <- s[grepl("window.curatePlot =", s, fixed = TRUE)]
  sub("(?s)^<script>(.*)</script>$", "\\1", s, perl = TRUE)
}

test_that("Curate's discovery panel lists the keyboard shortcuts and defines window.curatePlot once", {
  skip_if_not_installed("plotly")
  env <- dp_env()
  d   <- suppressMessages(drop_rows_without_f0(dp_raw()))
  dp_quiet(shiny::testServer(dp_curate(env, d), {
    dp_curate_view(session)
    html <- paste(as.character(output$curate_discovery$html), collapse = "")
    strip <- function(x) trimws(gsub("\\s+", " ", gsub("<[^>]+>", " ", x)))

    # The keys, in the order of the list, and what Q does
    keys <- regmatches(html, gregexpr('(?s)<div class="kbd-keys">.*?</div>', html, perl = TRUE))[[1]]
    expect_identical(strip(keys), c("Q", "A", "I", "B / L", "Option + drag", "Enter", "X",
                                    "Cmd / Ctrl + Z", ", / ."))
    desc <- strip(regmatches(html, gregexpr('(?s)<div class="kbd-desc">.*?</div>', html, perl = TRUE))[[1]])
    expect_match(desc[1], "^Clear the selection \\(as in F0 Correction\\)")
    # Q is also named in the hint above the plot, which is always shown
    expect_match(strip(html), "and press Q to clear the selection, as in F0 Correction.", fixed = TRUE)
    # Undo names every step it takes back
    expect_match(desc[8], "^Undo the last relabel, exclusion, Clear curation, Reset all curation or resume from file\\.$")
    expect_match(html, "Keyboard shortcuts", fixed = TRUE)
    expect_match(html, '<details[^>]*>\\s*<summary', perl = TRUE)

    # One script defines window.curatePlot, and only when the page has none
    js <- dp_cur_js(html)
    expect_length(js, 1)
    expect_identical(lengths(regmatches(html, gregexpr("window.curatePlot =", html, fixed = TRUE))), 1L)
    expect_match(js, "window.curatePlot = window.curatePlot || (function() {", fixed = TRUE)
    expect_match(js, "if (!window._curateKeys) {", fixed = TRUE)
    expect_match(js, "Shiny.setInputValue('curate_sel_mode', ev.altKey ? 'remove' : 'add', {priority: 'event'})",
                 fixed = TRUE)

    # The buttons the keys press are on the page: the selection buttons
    # here, Relabel, Exclude and Undo in the sidebar
    ids <- unique(sub("click\\('([^']+)'\\)", "\\1",
                      regmatches(js, gregexpr("click\\('[^']+'\\)", js))[[1]]))
    expect_setequal(ids, c("curate_undo", "curate_clear_selection", "curate_sel_all", "curate_invert",
                           "curate_exclude_apply", "curate_relabel_apply"))
    page <- paste(html, paste(as.character(output$ui_curate$html), collapse = ""))
    for (id in ids)
      expect_match(page, sprintf('<button[^>]*id="%s"', id), label = id)
    expect_match(page, '(?s)<button[^>]*id="curate_undo"[^>]*>(?:(?!</button>).)*Undo last step', perl = TRUE)

    # The guide names the colours
    g <- strip(paste(as.character(output$curate_guide$html), collapse = ""))
    expect_match(g, "relabelled are blue , excluded ones dotted, and your current selection red", fixed = TRUE)
  }))
})

# Runs `js` in node and returns what it prints, read as JSON.
dp_node <- function(js) {
  f <- tempfile(fileext = ".js")
  on.exit(unlink(f), add = TRUE)
  writeLines(js, f, useBytes = TRUE)
  out <- suppressWarnings(system2(Sys.which("node"), shQuote(f), stdout = TRUE, stderr = TRUE))
  if (!is.null(attr(out, "status"))) stop(paste(out, collapse = "\n"))
  jsonlite::fromJSON(paste(out, collapse = "\n"), simplifyVector = FALSE)
}
# A stand-in for the page, for the script: buttons that record their
# clicks, the plot (on screen or not), the Speaker menu, Plotly.relayout(),
# Plotly.restyle() and Shiny.setInputValue() that record their calls, and
# the element with the keyboard focus.
dp_page_js <- r"(
var log = {clicks: [], relayouts: [], restyles: [], inputs: [], keydown: 0};
var keydown = null, plotOnScreen = true, plotThere = true, modalOpen = false;
var plotDiv = {_fullLayout: null, contains: function(n) { return n === plotDiv || !!(n && n.inPlot); }};
Object.defineProperty(plotDiv, 'offsetParent', {get: function() { return plotOnScreen ? {} : null; }});
var speaker = {selectize: {v: '__all__',
  options: {S2: {$order: 3}, '__all__': {$order: 1}, S1: {$order: 2}},
  getValue: function() { return this.v; }, setValue: function(x) { this.v = x; }}};
var document = {
  addEventListener: function(type, f) { if (type === 'keydown') { log.keydown++; keydown = f; } },
  getElementById: function(id) {
    if (id === 'curate_plot') return plotThere ? plotDiv : null;
    if (id === 'curate_view_speaker') return speaker;
    return {click: function() { log.clicks.push(id); }};
  },
  body: {tagName: 'BODY'}, activeElement: null,
  querySelector: function(s) { return modalOpen && s.indexOf('.modal') >= 0 ? {} : null; },
  createElementNS: function(ns, tag) {
    return {tag: tag, style: {}, innerHTML: '', attrs: {},
            setAttribute: function(k, v) { this.attrs[k] = v; }};
  }
};
var window = {};
var Plotly = {relayout: function(el, upd) { log.relayouts.push(upd); },
              restyle: function(el, upd) { log.restyles.push(upd); }};
window.Plotly = Plotly;
var Shiny = {setInputValue: function(name, value, opts) {
  log.inputs.push([name, value, opts ? opts.priority : null]); }};
window.Shiny = Shiny;
function getComputedStyle(el) { return {position: el.style.position || 'static'}; }
)"

test_that("Curate's keys press the buttons they name, only while the plot is on screen and no text box has focus", {
  skip_if_not_installed("plotly")
  skip_if(!nzchar(Sys.which("node")), "node not found")
  env <- dp_env()
  d   <- suppressMessages(drop_rows_without_f0(dp_raw()))
  got <- new.env()
  dp_quiet(shiny::testServer(dp_curate(env, d), {
    dp_curate_view(session)
    got$html <- paste(as.character(output$curate_discovery$html), collapse = "")
  }))
  js <- dp_cur_js(got$html)
  out <- dp_node(paste0(dp_page_js, js, "\n", js, "\n", r"(
function key(k, o) {
  var e = {key: k, target: {tagName: 'BODY'}, metaKey: false, ctrlKey: false, altKey: false,
           shiftKey: false, prevented: false, preventDefault: function() { this.prevented = true; }};
  if (o) for (var p in o) e[p] = o[p];
  log.clicks = []; log.relayouts = []; log.restyles = [];
  keydown(e);
  return {clicks: log.clicks.slice(), relayouts: log.relayouts.slice(), restyles: log.restyles.slice(),
          prevented: e.prevented};
}
var out = {keydownListeners: log.keydown, plain: {}};
['q', 'Q', 'a', 'A', 'i', 'I', 'x', 'X', 'Enter', 'b', 'l', 'z', 'k'].forEach(function(k) {
  out.plain[k] = key(k); });
out.undo = [key('z', {metaKey: true}), key('Z', {ctrlKey: true})];
out.notUndo = [key('z', {metaKey: true, shiftKey: true}), key('z', {ctrlKey: true, altKey: true})];
out.modified = [key('a', {metaKey: true}), key('x', {ctrlKey: true}), key('q', {altKey: true}),
                key('a', {ctrlKey: true})];
out.textbox = ['INPUT', 'TEXTAREA', 'SELECT'].map(function(t) {
  return key('x', {target: {tagName: t}}); });
out.editable = key('x', {target: {tagName: 'DIV', isContentEditable: true}});
out.enterOnButton = key('Enter', {target: {tagName: 'BUTTON'}});
// Enter elsewhere with the focus (a link, a table heading, a summary) is
// left to it; on the plot itself it relabels
out.enterElsewhere = ['A', 'TH', 'SUMMARY', 'DIV'].map(function(t) {
  return key('Enter', {target: {tagName: t}}); });
out.enterInPlot = key('Enter', {target: {tagName: 'DIV', inPlot: true}});
// A key held down acts once
out.repeat = [key('x', {repeat: true}), key('Enter', {repeat: true}), key('z', {metaKey: true, repeat: true})];
// Q also drops a box plotly still holds; with none, it leaves plotly alone
plotDiv.layout = {selections: [{x0: 1}]}; plotDiv.data = [{}];
out.qWithBox = key('q');
plotDiv.layout = {selections: []};
out.qNoBox = key('q');
plotDiv._dragging = true; plotDiv.layout = {selections: [{x0: 1}]};
out.qDragging = key('q');
plotDiv._dragging = false; plotDiv.layout = undefined; plotDiv.data = undefined;
modalOpen = true; out.modal = key('x'); modalOpen = false;
plotOnScreen = false; out.hidden = key('x'); plotOnScreen = true;
plotThere = false; out.noPlot = key('q'); plotThere = true;
out.speakers = [];
['.', '.', '.', ',', ','].forEach(function(k) { key(k); out.speakers.push(speaker.selectize.v); });
console.log(JSON.stringify(out));
)"))

  # The script ran twice (the panel drawn again): one key listener
  expect_identical(out$keydownListeners, 1L)
  clicks <- function(r) unlist(r$clicks)
  # Q clears the selection, as in F0 Correction; A, I, X and Enter
  expect_identical(lapply(out$plain[c("q", "Q", "a", "A", "i", "I", "x", "X", "Enter")], clicks),
                   list(q = "curate_clear_selection", Q = "curate_clear_selection",
                        a = "curate_sel_all", A = "curate_sel_all",
                        i = "curate_invert", I = "curate_invert",
                        x = "curate_exclude_apply", X = "curate_exclude_apply",
                        Enter = "curate_relabel_apply"))
  expect_true(out$plain$q$prevented)
  # B and L pick the box and the lasso, and press no button
  expect_identical(out$plain$b$relayouts, list(list(dragmode = "select")))
  expect_identical(out$plain$l$relayouts, list(list(dragmode = "lasso")))
  expect_null(clicks(out$plain$b))
  # z alone, or a key with no shortcut, does nothing
  expect_null(clicks(out$plain$z))
  expect_null(clicks(out$plain$k))
  expect_false(out$plain$k$prevented)
  # Cmd+Z and Ctrl+Z undo; Cmd+Shift+Z (redo) and Ctrl+Alt+Z do not
  expect_identical(lapply(out$undo, clicks), list("curate_undo", "curate_undo"))
  expect_identical(lapply(out$notUndo, clicks), list(NULL, NULL))
  # The browser's own Cmd / Ctrl / Alt shortcuts are left alone
  expect_identical(lapply(out$modified, clicks), list(NULL, NULL, NULL, NULL))
  expect_false(any(vapply(out$modified, function(r) isTRUE(r$prevented), NA)))
  # Not while typing, on a button (Enter), with a dialog open, or when the
  # Curate plot is not on screen
  for (r in c(out$textbox, list(out$editable, out$enterOnButton, out$modal, out$hidden, out$noPlot)))
    expect_null(clicks(r))
  # Enter on a link, a table heading (the log's sort), a summary or any
  # other element with the focus does what it does there; on the plot it
  # relabels
  expect_identical(lapply(out$enterElsewhere, clicks), list(NULL, NULL, NULL, NULL))
  expect_identical(clicks(out$enterInPlot), "curate_relabel_apply")
  # A key held down (repeat) presses nothing more
  expect_identical(lapply(out$`repeat`, clicks), list(NULL, NULL, NULL))
  # Q drops a box plotly still holds, then clears the selection; not in
  # the middle of a drag
  expect_identical(clicks(out$qWithBox), "curate_clear_selection")
  expect_equal(out$qWithBox$relayouts, list(list(selections = list())))
  expect_length(out$qNoBox$relayouts, 0)
  expect_identical(clicks(out$qNoBox), "curate_clear_selection")
  expect_length(out$qDragging$relayouts, 0)
  # , and . step through the Speaker menu, in its order, round the ends
  expect_identical(unlist(out$speakers), c("S1", "S2", "__all__", "S2", "S1"))
})

test_that("window.curatePlot keeps the zoom and the box / lasso across re-draws of one view, and draws the hovered line", {
  skip_if_not_installed("plotly")
  skip_if(!nzchar(Sys.which("node")), "node not found")
  env <- dp_env()
  d   <- suppressMessages(drop_rows_without_f0(dp_raw()))
  got <- new.env()
  dp_quiet(shiny::testServer(dp_curate(env, d), {
    dp_curate_view(session)
    got$html <- paste(as.character(output$curate_discovery$html), collapse = "")
  }))
  js <- dp_cur_js(got$html)
  out <- dp_node(paste0(dp_page_js, js, "\n", r"(
// The plot's div: plotly purges and draws it again on each render, in the
// same element, and the onRender hook calls bind() each time.
var el = {h: {}, listeners: [], style: {}, child: null, data: [], _fullLayout: null,
  on: function(ev, f) { this.h[ev] = f; },
  querySelector: function(s) { return s === 'svg.cur-hl' ? this.child : null; },
  querySelectorAll: function() { return []; },
  addEventListener: function(t, f, cap) { this.listeners.push({type: t, f: f, capture: cap}); },
  appendChild: function(c) { this.child = c; }};
function redraw(view) {
  el.h = {}; log.relayouts = [];
  window.curatePlot.bind(el, view);
  return log.relayouts.slice();
}
var out = {};
out.first = redraw('v1');
el.h.plotly_relayout({dragmode: 'lasso', 'xaxis.range[0]': 1, 'xaxis.range[1]': 2,
                      'yaxis2.range': [100, 200]});
out.same = redraw('v1');
el.h.plotly_relayout({'xaxis.autorange': true});
out.afterAutorange = redraw('v1');
out.other = redraw('v2');
out.backToFirst = redraw('v1');
out.mousedown = el.listeners.filter(function(l) { return l.type === 'mousedown'; }).length;
out.capture = el.listeners[0].capture;
log.inputs = [];
el.listeners[0].f({altKey: true});
out.curRemove = [el._curRemove];
el.listeners[0].f({altKey: false});
out.curRemove.push(el._curRemove);
out.inputs = log.inputs.slice();
// The mousedown lets go of the keyboard focus held elsewhere (a button,
// the note box), not of the page itself or of a part of the plot
function focusOn(o) { var f = {blurred: 0, blur: function() { this.blurred++; }};
  for (var p in o) f[p] = o[p]; document.activeElement = f; el.listeners[0].f({altKey: false}); return f.blurred; }
el.contains = function(n) { return !!n.inPlot; };
out.blur = {button: focusOn({tagName: 'BUTTON'}), note: focusOn({tagName: 'INPUT'}),
            inPlot: focusOn({tagName: 'A', inPlot: true})};
document.activeElement = document.body; el.listeners[0].f({altKey: false});
out.blur.body = 'no error';
document.activeElement = null;


// Hover: the token's line in the panel hovered, broken at its gaps
function axis(id, off, len, f) { return {_id: id, _offset: off, _length: len, l2p: f}; }
el._fullLayout = {xaxis: axis('x', 50, 400, function(v) { return 100 * v; }),
                  yaxis: axis('y', 20, 300, function(v) { return 300 - v; }),
                  xaxis2: axis('x2', 500, 400, function(v) { return 100 * v; }),
                  yaxis2: axis('y2', 20, 300, function(v) { return 300 - v; })};
el.data = [
  {mode: 'lines', x: [1, 2, null, 3, 4], y: [10, 20, null, 30, 40], customdata: ['A', 'A', null, 'A', 'A']},
  {mode: 'lines', x: [1, 2], y: [50, 60], customdata: ['B', 'B']},
  {mode: 'lines', xaxis: 'x2', yaxis: 'y2', x: [1, 2], y: [70, 80], customdata: ['A', 'A']},
  {mode: 'markers', x: [1], y: [10], customdata: ['A']}];
redraw('v1');
el.h.plotly_hover({points: [{customdata: 'A', xaxis: {_name: 'xaxis'}, yaxis: {_name: 'yaxis'}}]});
out.hover = el.child.innerHTML;
out.overlay = el.child.attrs['class'];
el.h.plotly_unhover();
out.unhover = el.child.innerHTML;
el.h.plotly_hover({points: [{xaxis: {_name: 'xaxis'}, yaxis: {_name: 'yaxis'}}]});
out.noToken = el.child.innerHTML;
el.h.plotly_hover({points: [{customdata: 'A', xaxis: {_name: 'xaxis2'}, yaxis: {_name: 'yaxis2'}}]});
out.hover2 = el.child.innerHTML;
el.h.plotly_relayout({'xaxis.range[0]': 0});
out.afterZoom = el.child.innerHTML;

// In the page, the line's layer goes right after plotly's top layer (so
// under the hover label), and a re-draw starts with a fresh one
var inserted = [];
var parent = {insertBefore: function(c, ref) { c.parentNode = parent; inserted.push([c.attrs['class'], ref]); el.child = c; },
              removeChild: function(c) { if (el.child === c) el.child = null; }};
el.child = null;
el._fullLayout._toppaper = {node: function() { return {parentNode: parent, nextSibling: 'modebar'}; }};
el.h.plotly_hover({points: [{customdata: 'A', xaxis: {_name: 'xaxis'}, yaxis: {_name: 'yaxis'}}]});
out.inserted = inserted;
out.overlayStyle = el.child.style.cssText;
redraw('v1');
out.afterRedraw = el.child === null;

// Once a box or lasso has been sent, plotly forgets it, just after the
// event. The points it dimmed come back with the re-draw; when the drag
// changes nothing (no re-draw), they are put back here. Nothing for
// plotly's own events without a range or lasso, or during a new drag.
function sent(d, o) {
  el.layout = {selections: [{x0: 1}]};
  el.data = [{name: 'selected', mode: 'lines', customdata: ['A', 'A']},
             {name: 'other', mode: 'markers', customdata: ['B'], selectedpoints: [0]}];
  el._dragging = !!o.dragging; el._curRemove = !!o.remove;
  log.relayouts = []; log.restyles = [];
  el.h.plotly_selected(d);
  return log.relayouts.length + log.restyles.length;
}
var box = function(tok) { return {range: {x: [0, 1]}, points: tok ? [{customdata: tok}] : []}; };
var cases = [
  ['addNew', box('B'), {}], ['addSelected', box('A'), {}], ['empty', box(null), {}],
  ['lassoNew', {lassoPoints: {x: [0, 1, 1]}, points: [{customdata: 'B'}]}, {}],
  ['removeSelected', box('A'), {remove: true}], ['removeNew', box('B'), {remove: true}],
  ['echo', {points: []}, {}], ['click', undefined, {}], ['dragging', box('A'), {dragging: true}]];
out.box = {};
function next(i) {
  if (i >= cases.length) { console.log(JSON.stringify(out)); return; }
  var c = cases[i], atOnce = sent(c[1], c[2]);
  setTimeout(function() {
    out.box[c[0]] = {atOnce: atOnce, relayouts: log.relayouts.slice(), restyles: log.restyles.slice()};
    next(i + 1);
  }, 5);
}
next(0);
)"))

  # The first draw of a view has nothing to put back
  expect_length(out$first, 0)
  # A re-draw of the same view puts back the box / lasso and the zoom
  expect_equal(out$same, list(list(dragmode = "lasso", `xaxis.range[0]` = 1, `xaxis.range[1]` = 2,
                                   `yaxis2.range` = list(100, 200))))
  # A double-click (autorange) on x forgets x's zoom only
  expect_equal(out$afterAutorange, list(list(dragmode = "lasso", `yaxis2.range` = list(100, 200))))
  # Another view starts afresh, and so does the first one after it
  expect_length(out$other, 0)
  expect_length(out$backToFirst, 0)
  # One mousedown listener (capture), however often the plot is drawn: it
  # says whether a drag started with Option / Alt held
  expect_identical(out$mousedown, 1L)
  expect_true(out$capture)
  expect_identical(out$inputs, list(list("curate_sel_mode", "remove", "event"),
                                    list("curate_sel_mode", "add", "event")))
  # The hovered token's line, darker, in its panel only, clipped to it and
  # broken at the gap
  expect_identical(out$overlay, "cur-hl")
  expect_match(out$hover, 'd="M150.0,310.0L250.0,300.0M350.0,290.0L450.0,280.0"', fixed = TRUE)
  expect_match(out$hover, '<rect x="50" y="20" width="400" height="300"/>', fixed = TRUE)
  expect_match(out$hover, 'stroke="#2c4a5e"', fixed = TRUE)
  expect_identical(out$unhover, "")
  expect_identical(out$noToken, "")
  expect_match(out$hover2, 'd="M600.0,250.0L700.0,240.0"', fixed = TRUE)
  expect_identical(out$afterZoom, "")
  # In the page: the layer sits right after plotly's top layer, below the
  # hover label and the toolbar, with no z-index of its own; a re-draw
  # removes it
  expect_identical(out$inserted, list(list("cur-hl", "modebar")))
  expect_false(grepl("z-index", out$overlayStyle, fixed = TRUE))
  expect_true(out$afterRedraw)
  # The mousedown lets go of the focus a button or the note box kept
  expect_identical(out$blur, list(button = 1L, note = 1L, inPlot = 0L, body = "no error"))
  expect_identical(out$curRemove, list(TRUE, FALSE))
  # plotly forgets the box once it is sent (not at once); the dimmed points
  # are put back only when no re-draw will: a drag that adds nothing new,
  # or with Option / Alt takes out nothing selected
  drop <- list(list(selections = list())); undim <- list(list(selectedpoints = list(NULL)))
  B <- out$box
  expect_true(all(vapply(B, function(r) r$atOnce == 0L, NA)))
  for (k in c("addNew", "lassoNew", "removeSelected")) {
    expect_equal(B[[k]]$relayouts, drop, label = k)
    expect_length(B[[k]]$restyles, 0)
  }
  for (k in c("addSelected", "empty", "removeNew")) {
    expect_equal(B[[k]]$relayouts, drop, label = k)
    expect_equal(B[[k]]$restyles, undim, label = k)
  }
  for (k in c("echo", "click", "dragging"))
    expect_length(c(B[[k]]$relayouts, B[[k]]$restyles), 0)
})

test_that("Curate's page tells the server the plot's room: at once when it is first shown or a tab is shown, else a moment after a change", {
  skip_if_not_installed("plotly")
  skip_if(!nzchar(Sys.which("node")), "node not found")
  env <- dp_env()
  d   <- suppressMessages(drop_rows_without_f0(dp_raw()))
  got <- new.env()
  dp_quiet(shiny::testServer(dp_curate(env, d), {
    dp_curate_view(session)
    got$html <- paste(as.character(output$curate_discovery$html), collapse = "")
  }))
  js <- dp_cur_js(got$html)
  out <- dp_node(paste0(dp_page_js, "var curJs = ", jsonlite::toJSON(js, auto_unbox = TRUE), ";\n", r"(
// The holder (the column the plot sits in) and its width, the window's
// height as CSS's 100vh (read from a probe element), the window's and
// jQuery's listeners, and a ResizeObserver that reports at once the
// holder it is given (as browsers do) and then each change it is told of
var holderW = 0, winH = 900, probes = 0;
function holder() { return {getBoundingClientRect: function() { return {width: holderW, height: 10}; }}; }
var H1 = holder(), H2 = holder(), current = H1;
var get0 = document.getElementById;
document.getElementById = function(id) { return id === 'curate_plot_holder' ? current : get0(id); };
document.createElement = function(tag) { probes++; return {tag: tag, style: {}, isConnected: true,
  getBoundingClientRect: function() { return {width: 0, height: winH}; }}; };
document.body.appendChild = function(c) { c.appended = true; };
var winListeners = {}, tabHandlers = [], observers = [];
window.addEventListener = function(t, f) { (winListeners[t] = winListeners[t] || []).push(f); };
window.jQuery = function(target) { return {on: function(ev, f) {
  if (ev === 'shown.bs.tab' && target === document) tabHandlers.push(f); }}; };
window.ResizeObserver = function(f) {
  var o = {f: f, els: [], on: true}; observers.push(o);
  this.observe = function(el) { o.els.push(el); setTimeout(function() { if (o.on) { o.fired = true; f([]); } }, 0); };
  this.disconnect = function() { o.on = false; };
};
function resized() { observers.forEach(function(o) { if (o.on && o.els.indexOf(current) >= 0) o.f([]); }); }
function windowResized() { (winListeners.resize || []).forEach(function(f) { f(); }); }
function wait(ms) { return new Promise(function(r) { setTimeout(r, ms); }); }
// Waits until the script watches its holder (it starts a moment after it
// runs), however slow the machine is
async function watching(k) {
  for (var i = 0; i < 600 && !(observers.length === k && observers[k - 1].fired); i++) await wait(5);
}
function rooms() {
  return log.inputs.filter(function(i) { return i[0] === 'curate_plot_room'; }).map(function(i) { return i[1]; });
}
var out = {};
(async function() {
  // The Curate page is drawn while its tab is hidden: nothing is sent
  eval(curJs);
  await watching(1);
  out.hidden = rooms().length;
  // The plot is shown for the first time: sent at once
  holderW = 800; resized();
  out.shown = rooms().slice();
  // A narrower column: sent a moment later, not at once
  holderW = 600; resized();
  out.narrowAtOnce = rooms().length;
  await wait(320);
  out.narrow = rooms().slice(-1)[0];
  // Changes in a row (the window, then the column): one send, for the last
  var n = rooms().length;
  winH = 700; windowResized();
  await wait(100);
  holderW = 640; resized();
  await wait(320);
  out.burst = rooms().slice(n);
  // The plot is hidden (another tab): nothing is sent, even when the
  // window changes
  n = rooms().length;
  holderW = 0; resized(); winH = 650; windowResized();
  await wait(320);
  out.whileHidden = rooms().length - n;
  // A tab is shown: sent at once, so it reaches the server with the news
  // that the plot is shown
  holderW = 640;
  tabHandlers.forEach(function(f) { f({}); });
  out.tabShown = rooms().slice(n);
  // The Curate page is drawn again, with a new holder: the script watches
  // the new holder only, and adds no second window or tab listener
  current = H2; holderW = 700;
  eval(curJs);
  await watching(2);
  await wait(320);
  out.redrawn = rooms().slice(-1)[0];
  out.observers = observers.map(function(o) { return {on: o.on, holder: o.els[0] === H2 ? 2 : 1}; });
  out.listeners = {resize: (winListeners.resize || []).length, tab: tabHandlers.length};
  out.probes = probes;
  console.log(JSON.stringify(out));
})();
)"))
  expect_identical(out$hidden, 0L)
  expect_equal(out$shown, list(list(w = 800, h = 900)))
  expect_identical(out$narrowAtOnce, 1L)
  expect_equal(out$narrow, list(w = 600, h = 900))
  expect_equal(out$burst, list(list(w = 640, h = 700)))
  expect_identical(out$whileHidden, 0L)
  expect_equal(out$tabShown, list(list(w = 640, h = 650)))
  expect_equal(out$redrawn, list(w = 700, h = 650))
  expect_equal(out$observers, list(list(on = FALSE, holder = 1), list(on = TRUE, holder = 2)))
  expect_equal(out$listeners, list(resize = 1, tab = 1))
  expect_identical(out$probes, 1L)
})

# ---- Visualise, aligned by a TextGrid tier ----------------------------------

# Two-syllable tokens: syllable 1 is 0-0.1 s, syllable 2 is 0.1-0.2 s, 10 ms
# frames. A has a gap inside syllable 1, B one across the boundary, C none.
# filename names the token too.
dp_lm_raw <- function() {
  mk <- function(tok, tone, gap) {
    t  <- round(0.005 + 0.01 * (0:19), 4)
    f0 <- 180 + 2 * (0:19) + if (tone == "T2") 30 else 0
    f0[gap] <- NA
    s1 <- t < 0.1
    data.frame(token = tok, filename = paste0(tok, ".wav"), time = t, f0 = f0,
               tone = tone, speaker = "S1",
               syllable_start = ifelse(s1, 0, 0.1), syllable_end = ifelse(s1, 0.1, 0.2),
               syllable_i = ifelse(s1, 1L, 2L), stringsAsFactors = FALSE)
  }
  rbind(mk("A", "T1", c(1, 4, 5, 20)), mk("B", "T2", c(10, 11, 12)), mk("C", "T1", integer(0)))
}

# The Start page's settings for a removal on token column `tok`, as
# server.R's start_settings() gives them.
dp_settings <- function(rd, ds, tok) {
  s <- attr(screen_f0_rows(rd, token = tok, time = "time", f0 = "f0"), "summary")
  list(version = "0.0.1", zero_hz = attr(rd, "zero_hz"), dropped = NULL,
       metadata = NULL, durations = list(),
       screen = list(token = tok, time = "time", f0 = "f0", unvoiced = NULL,
                     action = "remove", min_run = 1, rows = nrow(rd),
                     without = s[["rows_without_f0"]], summary = s,
                     rows_after = nrow(ds),
                     gaps_marked = s[["gaps_time_only"]] + s[["gaps_run"]],
                     short_rows = s[["short_rows"]]))
}

# The R code a "Show R code" panel shows, as lines.
dp_code <- function(ui) {
  html <- paste(as.character(ui$html), collapse = "")
  code <- regmatches(html, regexpr("(?s)<code>.*</code>", html, perl = TRUE))
  code <- sub("^<code>", "", sub("</code>$", "", code))
  for (p in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&#39;", "'"),
                 c("&amp;", "&"))) code <- gsub(p[1], p[2], code, fixed = TRUE)
  strsplit(code, "\n", fixed = TRUE)[[1]]
}

# The labels of the vis_align_layout radio in a rendered UI, in order.
dp_radio_labels <- function(html) {
  m <- regmatches(html, gregexpr(paste0('name="vis_align_layout" value="[^"]*"( checked="checked")?/>',
                                        '\\s*<span>[^<]*</span>'), html))[[1]]
  sub("^.*<span>([^<]*)</span>$", "\\1", m)
}

# The Plotting guide's item on aligning by a tier, its spaces collapsed.
dp_vis_guide_item <- paste(
  "<strong>Align by TextGrid tier (optional):</strong> Appears when the data have TextGrid tier",
  "columns (e.g. <code>syllable_start</code> / <code>syllable_end</code>, added by F0 Extraction",
  "when you choose TextGrid tiers). Pick a tier, and the X axis is rebuilt from it. <em>In",
  "sequence</em> puts syllable 1 at 0 to 1, syllable 2 at 1 to 2, and so on, each from its first",
  "f0 to its last. <em>In sequence, gap kept</em> puts the TextGrid boundaries at 1, 2, ..., with",
  "the token&rsquo;s first f0 at 0 and its last f0 at the end. <em>Overlaid</em> puts every",
  "syllable on one 0&ndash;1 axis, each from its first f0 to its last. Rows with f0 are read from",
  "the Start page&rsquo;s f0 variable.",
  "When Normalise uses the same f0 variable, these axes equal <code>&lt;tier&gt;_tseq</code>,",
  "<code>&lt;tier&gt;_tbound</code> and <code>&lt;tier&gt;_t01</code>.")

# Draw the aligned plot in each layout; return the plot data, the line
# layer's groups and the R code's data (run up to the plot) for each. `y` is
# the Y variable, `x` the X (time) variable.
dp_vis_run <- function(env, ds, csv, start_cols = NULL, settings = NULL, y = "f0",
                       layouts = c("sequential", "overlay"), x = "time") {
  srv <- dp_bind(env, "visualise_ui", dataset = shiny::reactiveVal(ds),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL,
                 start_cols = start_cols,
                 start_settings = if (!is.null(settings)) shiny::reactive(settings))
  got <- new.env()
  shiny::testServer(srv, {
    # The code button toggles the code, so it is pressed once
    session$setInputs(show_code_button = 1)
    for (lay in layouts) {
      session$setInputs(dataset_name = sub("\\.csv$", "", csv), x_var = x, y_var = y,
                        tone_var = "tone", speaker_var = "speaker", plot_facet = "none",
                        vis_align_by = "syllable", vis_align_layout = lay,
                        plot_button = 1)
      p    <- current_plot()
      code <- dp_code(output$r_code_output)
      at   <- grep("# Create the plot", code, fixed = TRUE)
      run  <- new.env()
      # The package's notes (a part on another clock, no <set>_i) stay quiet
      suppressMessages(eval(parse(text = code[3:(at - 1)]), run))
      li <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomLine"), NA))
      vl <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomVline"), NA))
      got[[lay]] <- list(data = p$data, code = code, dat = run$dat,
                         vlines = if (length(vl)) ggplot2::layer_data(p, vl)$xintercept,
                         line_groups = length(unique(ggplot2::layer_data(p, li)$group)),
                         line_map = rlang::as_label(p$layers[[li]]$mapping$group),
                         lines = ggplot2::layer_data(p, li), x_lab = p$labels$x,
                         x_labels = p$scales$get_scales("x")$labels)
    }
  })
  as.list(got)
}

test_that("Visualise's aligned lines break at the gaps in both layouts, as its R code does", {
  env <- dp_env()
  raw <- dp_lm_raw()
  f <- tempfile(fileext = ".csv")
  utils::write.csv(raw, f, row.names = FALSE, na = "")
  on.exit(unlink(f))
  rd <- zero_hz_to_na(read_csv_utf8(f, stringsAsFactors = FALSE,
                                    na.strings = c("NA", "--undefined--")))
  ds <- suppressMessages(drop_rows_without_f0(rd, token = "token", time = "time", f0 = "f0"))
  expect_identical(c(tapply(ds$voiced_run, ds$token, max)), c(A = 2L, B = 2L, C = 1L))

  got <- dp_vis_run(env, ds, f,
                    start_cols = shiny::reactiveVal(list(token = "token", time = "time", f0 = "f0")),
                    settings = dp_settings(rd, ds, "token"))
  for (lay in c("sequential", "overlay")) {
    g <- got[[lay]]
    pd <- g$data
    expect_identical(g$line_map, ".grp")
    # No group spans two runs, two tokens or two parts
    expect_true(all(tapply(pd$voiced_run, pd$.grp, function(x) length(unique(x))) == 1))
    expect_true(all(tapply(pd$token, pd$.grp, function(x) length(unique(x))) == 1))
    expect_true(all(tapply(pd$syllable_i, pd$.grp, function(x) length(unique(x))) == 1))
    # The line layer draws one line per group
    expect_identical(g$line_groups, length(unique(pd$.grp)))
    # The R code's data and groups are the plot's
    expect_true(any(grepl("dat <- shinytone::drop_rows_without_f0(dat", g$code, fixed = TRUE)))
    expect_identical(nrow(g$dat), nrow(pd))
    expect_equal(g$dat$aligned_x, pd$.aligned_x)
    expect_identical(g$dat$grp, pd$.grp)
  }
  # Both layouts: per token, part and run (part.run). A: 1.1, 1.2, 2.2; B:
  # 1.1, 2.2; C: 1.1, 2.1. In sequence, part 1's last f0 and part 2's first
  # f0 both sit at 1, so a line across parts would only add a vertical join.
  for (lay in c("sequential", "overlay")) {
    expect_identical(length(unique(got[[lay]]$data$.grp)), 7L)
    expect_true(any(got[[lay]]$code == "dat$grp <- paste(dat$token, dat$syllable_i, dat$voiced_run)"))
  }
})

test_that("Visualise joins the Start page's token, and leaves voiced_run out when there is none", {
  env <- dp_env()
  raw <- dp_lm_raw()
  f <- tempfile(fileext = ".csv")
  utils::write.csv(raw, f, row.names = FALSE, na = "")
  on.exit(unlink(f))
  rd <- zero_hz_to_na(read_csv_utf8(f, stringsAsFactors = FALSE,
                                    na.strings = c("NA", "--undefined--")))

  # The Start page's token is filename (vis_token_col() would pick token)
  ds <- suppressMessages(drop_rows_without_f0(rd, token = "filename", time = "time", f0 = "f0"))
  expect_identical(env$vis_token_col(names(ds)), "token")
  got <- dp_vis_run(env, ds, f,
                    start_cols = shiny::reactiveVal(list(token = "filename", time = "time", f0 = "f0")),
                    settings = dp_settings(rd, ds, "filename"))
  expect_true(all(startsWith(got$sequential$data$.grp, got$sequential$data$filename)))
  for (lay in c("sequential", "overlay"))
    expect_true(any(got[[lay]]$code ==
                      "dat$grp <- paste(dat$filename, dat$syllable_i, dat$voiced_run)"))
  for (lay in c("sequential", "overlay"))
    expect_identical(got[[lay]]$dat$grp, got[[lay]]$data$.grp)

  # A Start token the data do not have: the first token-like column, as before
  got <- dp_vis_run(env, ds, f,
                    start_cols = shiny::reactiveVal(list(token = "id", time = "time", f0 = "f0")),
                    settings = dp_settings(rd, ds, "filename"))
  expect_true(any(got$sequential$code == "dat$grp <- paste(dat$token, dat$syllable_i, dat$voiced_run)"))
  expect_identical(got$sequential$dat$grp, got$sequential$data$.grp)

  # No voiced_run (every row has f0, no gaps): groups as before, no
  # voiced_run in the code
  full <- rd[!rd$token %in% c("A", "B"), ]
  f2 <- tempfile(fileext = ".csv")
  utils::write.csv(full, f2, row.names = FALSE, na = "")
  on.exit(unlink(f2), add = TRUE)
  got <- dp_vis_run(env, full, f2,
                    start_cols = shiny::reactiveVal(list(token = "token", time = "time", f0 = "f0")))
  expect_false("voiced_run" %in% names(got$sequential$data))
  expect_false(any(grepl("voiced_run", c(got$sequential$code, got$overlay$code))))
  for (lay in c("sequential", "overlay"))
    expect_true(any(got[[lay]]$code == "dat$grp <- paste(dat$token, dat$syllable_i)"))
  for (lay in c("sequential", "overlay"))
    expect_identical(got[[lay]]$dat$grp, got[[lay]]$data$.grp)
})

test_that("Visualise keeps a voiced_run of NA as a group of its own, one per token", {
  env <- dp_env()
  raw <- dp_lm_raw()
  f <- tempfile(fileext = ".csv")
  utils::write.csv(raw, f, row.names = FALSE, na = "")
  on.exit(unlink(f))
  rd <- zero_hz_to_na(read_csv_utf8(f, stringsAsFactors = FALSE,
                                    na.strings = c("NA", "--undefined--")))
  ds <- suppressMessages(drop_rows_without_f0(rd, token = "token", time = "time", f0 = "f0"))
  # An NA run in A and in C (both T1, both in syllable 2)
  ds$voiced_run[ds$token == "A"][12] <- NA
  ds$voiced_run[ds$token == "C"][15] <- NA

  got <- dp_vis_run(env, ds, f,
                    start_cols = shiny::reactiveVal(list(token = "token", time = "time", f0 = "f0")),
                    settings = dp_settings(rd, ds, "token"))
  for (lay in c("sequential", "overlay")) {
    pd <- got[[lay]]$data
    expect_identical(sum(is.na(pd$voiced_run)), 2L)
    expect_false(anyNA(pd$.grp))
    expect_true(all(tapply(pd$token, pd$.grp, function(x) length(unique(x))) == 1))
    # One line per token, part and run, the NA runs included
    key <- paste(pd$token, pd$syllable_i, pd$voiced_run)
    expect_identical(got[[lay]]$line_groups, length(unique(key)))
  }
})

test_that("Visualise's R code drops a row in a part with one f0 point, as the plot does", {
  env <- dp_env()
  raw <- dp_lm_raw()
  # Two frames of C in syllable 2 get a part of zero length, each its own
  # part with one f0 point, so no span to run from 0 to 1: one at 0.2 s, away
  # from the frame's time, one at the frame's own time
  i <- which(raw$token == "C")[15]
  j <- which(raw$token == "C")[16]
  raw$syllable_start[i] <- raw$syllable_end[i] <- 0.2
  raw$syllable_start[j] <- raw$syllable_end[j] <- raw$time[j]
  f <- tempfile(fileext = ".csv")
  utils::write.csv(raw, f, row.names = FALSE, na = "")
  on.exit(unlink(f))
  rd <- zero_hz_to_na(read_csv_utf8(f, stringsAsFactors = FALSE,
                                    na.strings = c("NA", "--undefined--")))
  ds <- suppressMessages(drop_rows_without_f0(rd, token = "token", time = "time", f0 = "f0"))

  got <- dp_vis_run(env, ds, f,
                    start_cols = shiny::reactiveVal(list(token = "token", time = "time", f0 = "f0")),
                    settings = dp_settings(rd, ds, "token"))
  for (lay in c("sequential", "overlay")) {
    g <- got[[lay]]
    # The plot drops both frames; so does the code, with the same x and groups
    expect_identical(nrow(g$data), nrow(ds) - 2L)
    expect_false(any(g$data$token == "C" & g$data$time %in% raw$time[c(i, j)]))
    expect_identical(nrow(g$dat), nrow(g$data))
    expect_equal(g$dat$aligned_x, g$data$.aligned_x)
    expect_identical(g$dat$grp, g$data$.grp)
    expect_true(any(grepl("al <- shinytone::normalise_time_landmarks(dat, time = \"time\", set = \"syllable\",",
                          g$code, fixed = TRUE)))
  }
})

# The segments a line layer draws: consecutive points of a group, both with
# a y, as "x0 y0 x1 y1" text.
dp_segments <- function(ld) {
  out <- character(0)
  for (g in split(ld, ld$group)) {
    g <- g[order(g$x), ]
    if (nrow(g) < 2) next
    k <- which(is.finite(g$y[-1]) & is.finite(g$y[-nrow(g)]))
    out <- c(out, sprintf("%.6f %.4f %.6f %.4f", g$x[k], g$y[k], g$x[k + 1], g$y[k + 1]))
  }
  sort(out)
}

test_that("Visualise aligns each part from its first f0 to its last, with or without the rows without f0", {
  env <- dp_env()
  raw <- dp_lm_raw()
  raw$intensity <- 60 + (seq_len(nrow(raw)) %% 7)
  f <- tempfile(fileext = ".csv")
  utils::write.csv(raw, f, row.names = FALSE, na = "")
  on.exit(unlink(f))
  rd <- zero_hz_to_na(read_csv_utf8(f, stringsAsFactors = FALSE,
                                    na.strings = c("NA", "--undefined--")))
  ds <- suppressMessages(drop_rows_without_f0(rd, token = "token", time = "time", f0 = "f0"))
  sc <- shiny::reactiveVal(list(token = "token", time = "time", f0 = "f0"))
  # Rows kept: the 2 rows without f0 inside A's syllable 1 have an x and no
  # y, which ggplot2 leaves out of the points with a warning
  kept <- withCallingHandlers(dp_vis_run(env, rd, f, start_cols = sc), warning = function(w) {
    if (grepl("Removed 2 rows containing missing values", conditionMessage(w), fixed = TRUE))
      invokeRestart("muffleWarning")
  })
  removed <- dp_vis_run(env, ds, f, start_cols = sc, settings = dp_settings(rd, ds, "token"))
  key <- function(d) paste(d$token, sprintf("%.4f", d$time))
  for (lay in c("sequential", "overlay")) {
    for (g in list(kept[[lay]], removed[[lay]])) {
      pd <- g$data[is.finite(g$data$f0), ]
      # Each part runs from its first f0 to its last: i - 1 to i in
      # sequence, 0 to 1 overlaid (the old axis gave A1 0.15-0.95, B2 0.25-0.95)
      lo <- c(tapply(pd$.aligned_x, paste(pd$token, pd$syllable_i), min))
      hi <- c(tapply(pd$.aligned_x, paste(pd$token, pd$syllable_i), max))
      i  <- as.integer(sub("^.* ", "", names(lo)))
      off <- if (lay == "sequential") i - 1 else rep(0, length(i))
      expect_equal(unname(lo), off)
      expect_equal(unname(hi), off + 1)
      # The code calls the same function, with the Start page's f0 and token
      expect_true(any(g$code == '                                          f0 = "f0", token = "token")'))
      expect_identical(nrow(g$dat), nrow(g$data))
      expect_equal(g$dat$aligned_x, g$data$.aligned_x)
      expect_identical(g$dat$grp, g$data$.grp)
    }
    # Rows with f0 sit at the same place with the rows without f0 kept or removed
    k <- kept[[lay]]$data[is.finite(kept[[lay]]$data$f0), ]
    r <- removed[[lay]]$data
    expect_identical(k$.aligned_x[match(key(r), key(k))], r$.aligned_x)
    # ... and the lines draw the same segments (kept: broken at NA f0;
    # removed: grouped by voiced run)
    expect_identical(dp_segments(kept[[lay]]$lines), dp_segments(removed[[lay]]$lines))
  }
  expect_identical(kept$sequential$x_lab, "syllables in sequence, first to last f0 in each")
  # In sequence: each syllable's name at its middle, as in the R code; the
  # boundaries at 1, 2, ... are the dashed lines
  expect_identical(kept$sequential$x_labels[1:2], c("syllable 1", "syllable 2"))
  expect_true(any(grepl('labels = paste("syllable", 1:', kept$sequential$code, fixed = TRUE)))
  expect_true(any(grepl('# (rows with f0 in column "f0")', kept$sequential$code, fixed = TRUE)))
  # The code's comment says what <tier>_tseq is, not the 0-1 time within each
  expect_true(any(kept$sequential$code == paste("# The syllables in sequence: syllable 1 at 0 to 1,",
                                                "syllable 2 at 1 to 2, and so on,")))
  expect_true(any(kept$sequential$code == "# each from its first f0 to its last"))
  expect_false(any(grepl("# Time within each", kept$sequential$code, fixed = TRUE)))
  expect_true(any(kept$overlay$code ==
                    "# Time within each syllable: 0 at its first f0 and 1 at its last f0"))
  expect_identical(kept$overlay$x_lab, "time within each syllable, first to last f0 (0\u20131)")

  # Y is intensity: which rows have f0 still comes from the Start page's f0
  int <- dp_vis_run(env, ds, f, start_cols = sc, settings = dp_settings(rd, ds, "token"),
                    y = "intensity")
  for (lay in c("sequential", "overlay")) {
    expect_true(any(int[[lay]]$code == '                                          f0 = "f0", token = "token")'))
    expect_equal(int[[lay]]$data$.aligned_x, removed[[lay]]$data$.aligned_x)
    expect_equal(int[[lay]]$dat$aligned_x, int[[lay]]$data$.aligned_x)
  }
  # A Start f0 the data do not have: the Y variable decides, in both
  int <- dp_vis_run(env, rd, f, start_cols = shiny::reactiveVal(list(token = "token", time = "time",
                                                                     f0 = "pitch")),
                    y = "intensity")
  for (lay in c("sequential", "overlay")) {
    expect_true(any(int[[lay]]$code == '                                          f0 = "intensity", token = "token")'))
    expect_identical(nrow(int[[lay]]$dat), nrow(int[[lay]]$data))
    expect_equal(int[[lay]]$dat$aligned_x, int[[lay]]$data$.aligned_x)
  }
})

test_that("Visualise's third layout puts the boundaries at 1, 2, ... with the gap kept, as its R code does", {
  env <- dp_env()
  raw <- dp_lm_raw()
  f <- tempfile(fileext = ".csv")
  utils::write.csv(raw, f, row.names = FALSE, na = "")
  on.exit(unlink(f))
  rd <- zero_hz_to_na(read_csv_utf8(f, stringsAsFactors = FALSE,
                                    na.strings = c("NA", "--undefined--")))
  ds <- suppressMessages(drop_rows_without_f0(rd, token = "token", time = "time", f0 = "f0"))
  sc <- shiny::reactiveVal(list(token = "token", time = "time", f0 = "f0"))
  # Rows kept: the rows without f0 inside a token (A's two in syllable 1,
  # B's three in the gap, which keeps its room) have an x and no y, which
  # ggplot2 leaves out with a warning
  kept <- withCallingHandlers(dp_vis_run(env, rd, f, start_cols = sc, layouts = "boundary"),
                              warning = function(w) {
    if (grepl("Removed [0-9]+ rows containing missing values", conditionMessage(w)))
      invokeRestart("muffleWarning")
  })
  removed <- dp_vis_run(env, ds, f, start_cols = sc, settings = dp_settings(rd, ds, "token"),
                        layouts = "boundary")
  ref <- normalise_time_landmarks(rd, "time", "syllable", f0 = "f0", token = "token")
  key <- function(d) paste(d$token, sprintf("%.4f", d$time))
  for (g in list(kept$boundary, removed$boundary)) {
    pd <- g$data
    # The plot's x is syllable_tbound, as Normalise makes it
    expect_equal(pd$.aligned_x, ref$syllable_tbound[match(key(pd), key(ref))])
    # 0 at each token's first f0, 2 at its last; B keeps its gap around 1
    v <- pd[is.finite(pd$f0), ]
    expect_equal(unname(c(tapply(v$.aligned_x, v$token, min))), rep(0, 3))
    expect_equal(unname(c(tapply(v$.aligned_x, v$token, max))), rep(2, 3))
    b <- v[v$token == "B", ]
    expect_equal(max(b$.aligned_x[b$syllable_i == 1]), (0.085 - 0.005) / (0.1 - 0.005))
    expect_equal(min(b$.aligned_x[b$syllable_i == 2]), 1 + (0.125 - 0.1) / (0.195 - 0.1))
    # The axis: the dashed boundary at 1, each syllable named at its middle
    expect_identical(g$x_lab, "syllables in sequence, gap kept at the TextGrid boundaries")
    expect_identical(g$x_labels[1:2], c("syllable 1", "syllable 2"))
    expect_equal(g$vlines, 1)
    # The R code: the same call and column, the same rows and groups
    expect_true(any(g$code == 'dat$aligned_x <- al[["syllable_tbound"]]'))
    expect_true(any(grepl("# The syllables in sequence, gap kept: 0 at the token's first f0, the TextGrid",
                          g$code, fixed = TRUE)))
    expect_true(any(grepl('geom_vline(xintercept = 1:1, linetype = "dashed"', g$code, fixed = TRUE)))
    expect_true(any(grepl('labels = paste("syllable", 1:2))', g$code, fixed = TRUE)))
    expect_true(any(grepl('labs(x = "syllables in sequence, gap kept at the TextGrid boundaries"', g$code,
                          fixed = TRUE)))
    expect_identical(nrow(g$dat), nrow(g$data))
    expect_equal(g$dat$aligned_x, g$data$.aligned_x)
    expect_identical(g$dat$grp, g$data$.grp)
  }
  # Rows with f0 sit at the same place with the rows without f0 kept or removed
  k <- kept$boundary$data[is.finite(kept$boundary$data$f0), ]
  r <- removed$boundary$data
  expect_identical(k$.aligned_x[match(key(r), key(k))], r$.aligned_x)

  # The radio offers the layout, between the other two
  srv <- dp_bind(env, "visualise_ui", dataset = shiny::reactiveVal(rd),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL,
                 start_cols = sc)
  shiny::testServer(srv, {
    html <- paste(as.character(output$ui_visualise$html), collapse = " ")
    vals <- regmatches(html, gregexpr('name="vis_align_layout" value="[^"]*"', html))[[1]]
    expect_identical(sub('.*value="([^"]*)"', "\\1", vals), c("sequential", "boundary", "overlay"))
    # Each label names the tier's column (the only tier here: syllable)
    expect_identical(dp_radio_labels(html),
                     c("In sequence (syllable_tseq)", "In sequence, gap kept (syllable_tbound)",
                       "Overlaid (syllable_t01)"))
    expect_match(html, 'value="sequential" checked="checked"', fixed = TRUE)
    # The hint: one short sentence per layout, in the radio's order, in the
    # tier's words
    hint <- gsub("\\s+", " ", paste(as.character(output$vis_align_hint$html), collapse = " "))
    expect_match(hint, paste("<em>In sequence</em>: syllable 1 at 0 to 1, syllable 2 at 1 to 2, and so",
                             "on, each from its first f0 to its last. <em>In sequence, gap kept</em>: the",
                             "TextGrid boundaries sit at 1, 2, ..., so the gap between syllables keeps its",
                             "room. <em>Overlaid</em>: every syllable on one 0\u20131 axis.</div>"),
                 fixed = TRUE)
    # The second layout has the radio's name, not "Gap kept" alone
    expect_no_match(hint, "<em>Gap kept</em>", fixed = TRUE)
    # No space before a comma, colon or full stop (other than the "..." in "1, 2, ...")
    expect_no_match(hint, " [,:;]| \\.[^.]", perl = TRUE)
    expect_no_match(html, "Rows without f0 before or after that are left out.", fixed = TRUE)
    expect_no_match(html, "Rows without f0 outside these ends are left out.", fixed = TRUE)
    expect_no_match(html, "Side by side|stacked|landmark")
    guide <- paste(as.character(output$visualise_guide$html), collapse = " ")
    expect_match(guide, "<strong>Align by TextGrid tier (optional):</strong>", fixed = TRUE)
    expect_match(gsub("\\s+", " ", guide), dp_vis_guide_item, fixed = TRUE)
    expect_no_match(guide, "Side by side|side by side|stacked|landmark")
  })

  # Without syllable_i the two layouts in sequence fall back to overlaid
  noi <- rd[setdiff(names(rd), "syllable_i")]
  f2 <- tempfile(fileext = ".csv")
  utils::write.csv(noi, f2, row.names = FALSE, na = "")
  on.exit(unlink(f2), add = TRUE)
  got <- withCallingHandlers(dp_vis_run(env, noi, f2, start_cols = sc, layouts = "boundary"),
                             warning = function(w) invokeRestart("muffleWarning"))
  expect_identical(got$boundary$x_lab, "time within each syllable, first to last f0 (0\u20131)")
  expect_true(any(got$boundary$code == 'dat$aligned_x <- al[["syllable_t01"]]'))
})

test_that("Visualise's gap-kept layout says why the plot is empty when time is on another clock", {
  env <- dp_env()
  raw <- dp_lm_raw()
  raw$time_ms <- raw$time * 1000
  sc <- shiny::reactiveVal(list(token = "token", time = "time", f0 = "f0"))
  srv <- dp_bind(env, "visualise_ui", dataset = shiny::reactiveVal(raw),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL,
                 start_cols = sc)
  shiny::testServer(srv, {
    session$setInputs(dataset_name = "ms", x_var = "time_ms", y_var = "f0",
                      tone_var = "tone", speaker_var = "speaker", plot_facet = "none",
                      vis_align_by = "syllable", vis_align_layout = "boundary", plot_button = 1)
    err <- tryCatch(current_plot(), error = function(e) e)
    expect_s3_class(err, "shiny.silent.error")
    expect_match(conditionMessage(err), "syllable_tbound is NA in 3 token", fixed = TRUE)
    expect_match(conditionMessage(err), "same clock", fixed = TRUE)
    # The plot says it, so the note above the plot stays away
    expect_null(output$vis_align_warning)
    # In sequence needs only the order and spacing of time: it still draws
    # (A's two rows without f0 inside syllable 1 have no y, and are left out)
    withCallingHandlers({
      session$setInputs(vis_align_layout = "sequential")
      expect_s3_class(current_plot(), "ggplot")
      expect_gt(nrow(current_plot()$data), 0)
    }, warning = function(w) {
      if (grepl("Removed 2 rows containing missing values", conditionMessage(w), fixed = TRUE))
        invokeRestart("muffleWarning")
    })
  })
})

test_that("Visualise's gap-kept layout says which tokens it leaves out when others are still drawn", {
  env <- dp_env()
  # A one-syllable token D next to the two-syllable A, B and C: on another
  # clock, D keeps its syllable_tbound (its f0 span sets 0 and 1, so the
  # boundaries are not used) and the others lose theirs
  raw <- dp_lm_raw()
  d1  <- raw[raw$token == "C", ]
  d1$token <- "D"; d1$filename <- "D.wav"
  d1$syllable_start <- 0; d1$syllable_end <- 0.2; d1$syllable_i <- 1L
  raw <- rbind(raw, d1)
  raw$time_ms <- raw$time * 1000
  f <- tempfile(fileext = ".csv")
  utils::write.csv(raw, f, row.names = FALSE, na = "")
  on.exit(unlink(f))
  sc <- shiny::reactiveVal(list(token = "token", time = "time", f0 = "f0"))
  quiet <- function(expr) withCallingHandlers(expr, warning = function(w) {
    if (grepl("Removed [0-9]+ rows containing missing values", conditionMessage(w)))
      invokeRestart("muffleWarning")
  })
  got <- quiet(dp_vis_run(env, raw, f, start_cols = sc, layouts = c("boundary", "sequential"),
                          x = "time_ms"))
  # (In sequence keeps A's and B's rows without f0 inside a token, which
  # have an x and no y: ggplot2 leaves them out with a warning, muffled)
  g <- got$boundary
  expect_identical(unique(as.character(g$data$token)), "D")
  # Only syllable 1 is drawn: no dashed line at 1 and no "syllable 2" over
  # an empty stretch, in the plot and in the R code
  expect_null(g$vlines)
  expect_identical(g$x_labels, "syllable 1")
  expect_false(any(grepl("geom_vline", g$code, fixed = TRUE)))
  expect_true(any(grepl('labels = paste("syllable", 1:1))', g$code, fixed = TRUE)))
  expect_identical(nrow(g$dat), nrow(g$data))
  expect_equal(g$dat$aligned_x, g$data$.aligned_x)
  # In sequence draws every token, with both syllables
  s <- got$sequential
  expect_setequal(unique(as.character(s$data$token)), c("A", "B", "C", "D"))
  expect_equal(s$vlines, 1)
  expect_identical(s$x_labels, c("syllable 1", "syllable 2"))

  # The note above the plot, on the gap-kept layout only
  srv <- dp_bind(env, "visualise_ui", dataset = shiny::reactiveVal(raw),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL,
                 start_cols = sc)
  # (The plot is drawn at each change: on the other layouts, as above)
  quiet(shiny::testServer(srv, {
    session$setInputs(dataset_name = "ms", x_var = "time_ms", y_var = "f0",
                      tone_var = "tone", speaker_var = "speaker", plot_facet = "none",
                      vis_align_by = "syllable", vis_align_layout = "boundary", plot_button = 1)
    note <- paste(as.character(output$vis_align_warning$html), collapse = " ")
    expect_match(note, "3 tokens are not drawn.", fixed = TRUE)
    expect_match(note, "syllable_tbound is NA in 3 token(s)", fixed = TRUE)
    expect_match(note, "must be on the same clock", fixed = TRUE)
    expect_match(note, "In sequence (syllable_tseq) and Overlaid (syllable_t01) draw them.",
                 fixed = TRUE)
    session$setInputs(vis_align_layout = "sequential")
    expect_null(output$vis_align_warning)
    # Time and the boundaries both in seconds: no note
    session$setInputs(x_var = "time", vis_align_layout = "boundary")
    expect_null(output$vis_align_warning)
    expect_setequal(unique(as.character(current_plot()$data$token)), c("A", "B", "C", "D"))
  }))
})

test_that("Visualise without a token column offers no alignment, with a hint", {
  env <- dp_env()
  raw <- dp_lm_raw()
  names(raw)[names(raw) == "token"] <- "rec"
  raw$filename <- NULL
  srv <- dp_bind(env, "visualise_ui", dataset = shiny::reactiveVal(raw),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    html <- paste(as.character(output$ui_visualise$html), collapse = " ")
    expect_false(grepl('id="vis_align_by"', html, fixed = TRUE))
    expect_match(html, paste("No token variable, so contours cannot be aligned by a TextGrid tier:",
                             "each part runs from its first f0 to its last within a token."), fixed = TRUE)
    expect_match(html, "Align by TextGrid tier", fixed = TRUE)
  })
  # With a token column, the selector and the help
  srv <- dp_bind(env, "visualise_ui", dataset = shiny::reactiveVal(dp_lm_raw()),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    html <- paste(as.character(output$ui_visualise$html), collapse = " ")
    expect_true(grepl('id="vis_align_by"', html, fixed = TRUE))
    expect_match(html, "Align by TextGrid tier", fixed = TRUE)
    hint <- paste(as.character(output$vis_align_hint$html), collapse = " ")
    expect_match(hint, "and so on, each from its first f0 to its last.", fixed = TRUE)
    guide <- paste(as.character(output$visualise_guide$html), collapse = " ")
    expect_match(guide, "rebuilt from it. <em>In sequence</em> puts syllable 1 at 0 to 1",
                 fixed = TRUE)
    # Only In sequence and Overlaid run each syllable from its first f0 to
    # its last; with the gap kept, the inner ends are the TextGrid boundaries
    expect_false(grepl("rebuilt from it: each syllable", guide, fixed = TRUE))
  })
  # No tier columns: the heading and a hint on where to add them
  srv <- dp_bind(env, "visualise_ui",
                 dataset = shiny::reactiveVal(dp_lm_raw()[c("token", "time", "f0", "tone", "speaker")]),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL)
  shiny::testServer(srv, {
    html <- gsub("\\s+", " ", paste(as.character(output$ui_visualise$html), collapse = " "))
    expect_false(grepl('id="vis_align_by"', html, fixed = TRUE))
    expect_match(html, '<h5> Align by TextGrid tier <span style="font-weight:400; color:#888; font-size:0.8rem;">(optional)</span> </h5>',
                 fixed = TRUE)
    expect_match(html, paste("No TextGrid tier columns in this dataset. Add them in F0 Extraction",
                             "(choose TextGrid tiers) to align by a tier."), fixed = TRUE)
  })
})

test_that("Visualise's layout radio names the columns of the tier picked, and keeps the layout", {
  env <- dp_env()
  # Two tiers: syllable (a unit word) and tier2 (not one), each with its parts
  raw <- dp_lm_raw()
  raw$tier2_start <- raw$syllable_start; raw$tier2_end <- raw$syllable_end
  raw$tier2_i <- raw$syllable_i
  calls <- new.env()
  calls$log <- list()
  srv <- dp_bind(env, "visualise_ui", dataset = shiny::reactiveVal(raw),
                 normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL,
                 start_cols = shiny::reactiveVal(list(token = "token", time = "time", f0 = "f0")),
                 updateRadioButtons = function(session, inputId, ...)
                   calls$log[[length(calls$log) + 1]] <- c(list(id = inputId), list(...)))
  # (The plot is drawn at each change; A's and B's rows without f0 have no y,
  # and ggplot2 leaves them out with a warning, muffled)
  quiet <- function(expr) withCallingHandlers(expr, warning = function(w) {
    if (grepl("Removed [0-9]+ rows containing missing values", conditionMessage(w)))
      invokeRestart("muffleWarning")
  })
  quiet(shiny::testServer(srv, {
    # Drawn with the first tier's columns while it is hidden
    html <- paste(as.character(output$ui_visualise$html), collapse = " ")
    expect_identical(dp_radio_labels(html),
                     c("In sequence (syllable_tseq)", "In sequence, gap kept (syllable_tbound)",
                       "Overlaid (syllable_t01)"))
    expect_match(html, '<option value="tier2">tier2</option>', fixed = TRUE)
    session$setInputs(x_var = "time", y_var = "f0", tone_var = "tone", speaker_var = "speaker", plot_facet = "none",
                      vis_align_by = "__none__", vis_align_layout = "sequential")
    # No tier picked: nothing to rename
    expect_length(calls$log, 0)

    # tier2 with the gap-kept layout picked: its columns, the layout kept
    session$setInputs(vis_align_layout = "boundary")
    session$setInputs(vis_align_by = "tier2")
    expect_length(calls$log, 1)
    u <- calls$log[[1]]
    expect_identical(u$id, "vis_align_layout")
    expect_identical(u$choiceNames, c("In sequence (tier2_tseq)", "In sequence, gap kept (tier2_tbound)",
                                      "Overlaid (tier2_t01)"))
    expect_identical(u$choiceValues, c("sequential", "boundary", "overlay"))
    expect_identical(u$selected, "boundary")
    expect_null(u$choices)
    # The hint in tier2's words ("tier2 part", "tier2 parts")
    hint <- gsub("\\s+", " ", paste(as.character(output$vis_align_hint$html), collapse = " "))
    expect_match(hint, paste("<em>In sequence</em>: tier2 part 1 at 0 to 1, tier2 part 2 at 1 to 2,",
                             "and so on, each from its first f0 to its last. <em>In sequence, gap",
                             "kept</em>: the TextGrid boundaries sit at 1, 2, ..., so the gap between",
                             "tier2 parts keeps its room. <em>Overlaid</em>: every tier2 part on one",
                             "0\u20131 axis."), fixed = TRUE)
    # The plot still follows the layout picked, on tier2's column
    session$setInputs(plot_button = 1)
    expect_identical(vis_aligned()$layout, "boundary")
    expect_identical(current_plot()$labels$x, "tier2 parts in sequence, gap kept at the TextGrid boundaries")

    # Back to syllable, now overlaid: syllable's columns, Overlaid kept
    session$setInputs(vis_align_layout = "overlay")
    session$setInputs(vis_align_by = "syllable")
    expect_length(calls$log, 2)
    u <- calls$log[[2]]
    expect_identical(u$choiceNames, c("In sequence (syllable_tseq)", "In sequence, gap kept (syllable_tbound)",
                                      "Overlaid (syllable_t01)"))
    expect_identical(u$selected, "overlay")
    hint <- gsub("\\s+", " ", paste(as.character(output$vis_align_hint$html), collapse = " "))
    expect_match(hint, "<em>Overlaid</em>: every syllable on one 0\u20131 axis.", fixed = TRUE)
    expect_identical(vis_aligned()$layout, "overlay")
    expect_identical(current_plot()$labels$x, "time within each syllable, first to last f0 (0\u20131)")

    # Back to the raw X axis: the labels stay as they are
    session$setInputs(vis_align_by = "__none__")
    expect_length(calls$log, 2)
    expect_null(vis_aligned())
  }))
})

test_that("Visualise offers Overlaid only for a tier without <tier>_i, and all three again for one with it", {
  env <- dp_env()
  # Two tiers: syllable with syllable_i, tier2 without tier2_i (so no
  # tier2_tseq or tier2_tbound)
  raw <- dp_lm_raw()
  raw$tier2_start <- raw$syllable_start; raw$tier2_end <- raw$syllable_end
  three <- function(set) c(sprintf("In sequence (%s_tseq)", set),
                           sprintf("In sequence, gap kept (%s_tbound)", set),
                           sprintf("Overlaid (%s_t01)", set))
  hint_of <- function(output) gsub("\\s+", " ", paste(as.character(output$vis_align_hint$html),
                                                      collapse = " "))
  one_hint <- paste("<em>Overlaid</em>: every tier2 part on one 0\u20131 axis. <em>In sequence</em>",
                    "needs a tier2_i column.</div>")
  quiet <- function(expr) withCallingHandlers(expr, warning = function(w) {
    if (grepl("Removed [0-9]+ rows containing missing values", conditionMessage(w)))
      invokeRestart("muffleWarning")
  })
  calls <- new.env()
  calls$log <- list()
  mk_srv <- function(d) dp_bind(env, "visualise_ui", dataset = shiny::reactiveVal(d),
    normalised_data = shiny::reactiveVal(NULL), curated_norm_data = NULL,
    start_cols = shiny::reactiveVal(list(token = "token", time = "time", f0 = "f0")),
    updateRadioButtons = function(session, inputId, ...)
      calls$log[[length(calls$log) + 1]] <- c(list(id = inputId), list(...)))
  last <- function() calls$log[[length(calls$log)]]

  quiet(shiny::testServer(mk_srv(raw), {
    # syllable is the first tier: the radio is drawn with all three
    html <- paste(as.character(output$ui_visualise$html), collapse = " ")
    expect_identical(dp_radio_labels(html), three("syllable"))
    session$setInputs(x_var = "time", y_var = "f0", tone_var = "tone", speaker_var = "speaker", plot_facet = "none",
                      vis_align_by = "__none__", vis_align_layout = "sequential")
    # syllable, then the gap-kept layout
    session$setInputs(vis_align_by = "syllable")
    expect_identical(last()$choiceNames, three("syllable"))
    expect_identical(last()$selected, "sequential")
    session$setInputs(vis_align_layout = "boundary")

    # tier2 has no tier2_i: Overlaid only, picked
    session$setInputs(vis_align_by = "tier2")
    u <- last()
    expect_identical(u$id, "vis_align_layout")
    expect_identical(u$choiceNames, "Overlaid (tier2_t01)")
    expect_identical(u$choiceValues, "overlay")
    expect_identical(u$selected, "overlay")
    # The hint describes Overlaid only, and says why
    expect_match(hint_of(output), one_hint, fixed = TRUE)
    expect_no_match(hint_of(output), "gap kept|tseq|tbound")
    # The page sends the layout the radio now has; the plot is overlaid
    session$setInputs(vis_align_layout = "overlay", plot_button = 1)
    expect_identical(vis_aligned()$layout, "overlay")
    expect_identical(current_plot()$labels$x, "time within each tier2 part, first to last f0 (0\u20131)")

    # Back to syllable: all three again, with the gap-kept layout picked before
    session$setInputs(vis_align_by = "syllable")
    u <- last()
    expect_identical(u$choiceNames, three("syllable"))
    expect_identical(u$choiceValues, c("sequential", "boundary", "overlay"))
    expect_identical(u$selected, "boundary")
    expect_match(hint_of(output), "<em>In sequence, gap kept</em>: the TextGrid", fixed = TRUE)
    session$setInputs(vis_align_layout = "boundary")
    expect_identical(vis_aligned()$layout, "boundary")

    # Overlaid picked on syllable, then tier2 and back: Overlaid kept
    session$setInputs(vis_align_layout = "overlay")
    session$setInputs(vis_align_by = "tier2")
    expect_identical(last()$selected, "overlay")
    session$setInputs(vis_align_by = "syllable")
    expect_identical(last()$selected, "overlay")
  }))

  # tier2 first: the radio is drawn with Overlaid only, checked, and the
  # hint says so; syllable then offers all three, starting In sequence
  lm <- c("syllable_start", "syllable_end", "syllable_i")
  raw2 <- raw[c(setdiff(names(raw), lm), lm)]
  calls$log <- list()
  quiet(shiny::testServer(mk_srv(raw2), {
    html <- paste(as.character(output$ui_visualise$html), collapse = " ")
    expect_identical(dp_radio_labels(html), "Overlaid (tier2_t01)")
    expect_match(html, 'value="overlay" checked="checked"', fixed = TRUE)
    expect_no_match(html, 'value="sequential"', fixed = TRUE)
    expect_match(hint_of(output), one_hint, fixed = TRUE)
    session$setInputs(x_var = "time", y_var = "f0", tone_var = "tone", speaker_var = "speaker", plot_facet = "none",
                      vis_align_by = "__none__", vis_align_layout = "overlay")
    session$setInputs(vis_align_by = "syllable")
    expect_identical(last()$choiceNames, three("syllable"))
    expect_identical(last()$selected, "sequential")
    session$setInputs(vis_align_layout = "sequential")
    session$setInputs(vis_align_by = "tier2")
    expect_identical(last()$choiceNames, "Overlaid (tier2_t01)")
    expect_identical(last()$selected, "overlay")
  }))
})

test_that("the Curate and Visualise texts are ASCII in the source, with no em dash", {
  app <- system.file("app", package = "shinytone")
  skip_if(!nzchar(app), "app not found")
  for (f in c("curate_ui.R", "visualise_ui.R")) {
    ex <- parse(file.path(app, "ui", f), keep.source = TRUE, encoding = "UTF-8")
    pd <- utils::getParseData(ex)
    s  <- utils::getParseText(pd, pd$id[pd$token == "STR_CONST"])
    # Written as \u escapes, a character outside ASCII reads the same in any
    # locale (server.R sources these files with the default encoding)
    expect_identical(s[grepl("[^\\x01-\\x7F]", s, perl = TRUE)], character(0), label = f)
    # No em dash in what the user reads
    v <- vapply(s, function(x) eval(parse(text = x, keep.source = FALSE)), "", USE.NAMES = FALSE)
    expect_identical(v[grepl("\u2014|&mdash;|&#8212;", v)], character(0), label = f)
  }
})
