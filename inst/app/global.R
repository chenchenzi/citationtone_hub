# global.R — sourced by Shiny into the global environment before each
# session. Define helpers here that the ui_*.R modules need to reach,
# since those modules are also defined in globalenv (via source(...)
# calls inside server.R) and cannot see definitions made in server.R's
# own sourcing environment.

# Disable Shiny's automatic loading of files in ./R. We're a package now,
# so Shiny would otherwise auto-source the package functions in addition
# to our explicit loop below — harmless duplication, but it triggers
# `warn_if_app_dir_is_package()` on every launch. We do the loading
# ourselves so we stay in control of order.
options(shiny.autoload.r = FALSE)

# ---------------------------------------------------------------------------
# Shared helper for smart selectInput defaults.
# guess_var(vars, patterns, fallback_idx) returns the first column in
# `vars` whose name matches any of the regex `patterns` (case-insensitive),
# falling back to vars[fallback_idx] (or vars[1]) if nothing matches.
# var_patterns is a registry of common role -> patterns so callers can do
#   selected = guess_var(vars, var_patterns$f0, 2)
# without repeating the pattern list across tabs.
# ---------------------------------------------------------------------------
guess_var <- function(vars, patterns, fallback_idx = 1) {
  for (pat in patterns) {
    m <- grep(pat, vars, ignore.case = TRUE, value = TRUE)
    if (length(m) > 0) return(m[1])
  }
  # The fallback never picks voiced_run, the gap column the Start page adds
  # (D4): it is no token, tone, speaker or f0.
  pool <- vars[vars != "voiced_run"]
  if (!length(pool)) pool <- vars
  if (fallback_idx <= length(pool)) pool[fallback_idx] else pool[1]
}

# ---------------------------------------------------------------------------
# source_picker(): the selected entry of a tab's "Select dataset" menu. Keeps
# the user's current choice while it is still offered, but selects `prefer`
# (the curated + normalised data, the furthest-processed dataset) once per
# Normalise run that made it: `stamp` identifies the run (attr "run"), so a
# new run is picked up even if the user had switched away from an older one.
# Create one per menu, in the module body:
#   pick_dataset <- source_picker()
#   selected = pick_dataset(input$model_dataset, ds_choices, "normalised",
#                           stamp = attr(curated_norm_data(), "run"))
# ---------------------------------------------------------------------------
source_picker <- function(prefer = "curated_norm") {
  seen <- NULL
  function(current, choices, fallback, stamp = NULL) {
    has   <- prefer %in% choices
    fresh <- has && !identical(stamp, seen)
    if (has) seen <<- stamp
    if (fresh) prefer
    else if (!is.null(current) && current %in% choices) current
    else fallback
  }
}

# ---------------------------------------------------------------------------
# column_picker(): the user's own picks in a tab's menus. A value a menu
# sends that differs from the default it was last drawn with is the user's
# pick. It is kept until the user picks the menu's current default again, or
# the data no longer has it, so a default that changes and changes back (a
# Start-page column, say) never undoes it. The value a menu sends when it is
# drawn is its default, so it is not a pick. Create one per tab, in the
# module body, with the ids of the menus it covers:
#   pick <- column_picker(input, c("model_token_var", "model_f0_var"))
#   selectInput("model_f0_var", ..., selected = pick("model_f0_var", vars, default))
# ---------------------------------------------------------------------------
column_picker <- function(input, ids) {
  shown  <- new.env(parent = emptyenv())   # the default each menu was last drawn with
  picked <- new.env(parent = emptyenv())   # the user's own picks
  for (i in ids) local({
    id <- i
    observeEvent(input[[id]], {
      v <- input[[id]]
      picked[[id]] <- if (!identical(v, shown[[id]])) v
    }, ignoreInit = TRUE)
  })
  function(id, choices, default) {
    shown[[id]] <- default
    v <- picked[[id]]
    if (is.character(v) && length(v) == 1 && !is.na(v) && v %in% choices) return(v)
    picked[[id]] <- NULL
    default
  }
}

# ---------------------------------------------------------------------------
# curated_reminder(): a note under a modelling tab's "Select dataset" menu
# while "Curated data" is chosen. Any normalised columns in it were computed
# before curation, so point to normalising the curated data (About page,
# path 5: Curate, then Normalise).
# ---------------------------------------------------------------------------
curated_reminder <- function(input_id) {
  conditionalPanel(sprintf("input.%s == 'curated'", input_id),
    tags$div(style = paste("font-size: 0.75rem; color: #6b5a1e; background: #fff8e1;",
                           "border-radius: 4px; padding: 5px 8px; margin: -6px 0 10px 0;"),
      icon("lightbulb"),
      HTML(paste(" Any normalised columns here were computed before curation. For analysis,",
                 "normalise the curated data (<strong>Normalise</strong> tab, data source",
                 "<strong>Curated data</strong>) and choose <strong>Curated + normalised data</strong>."))))
}

# ---------------------------------------------------------------------------
# read_data_code(): the lines a tab's "Show R code" uses to read the uploaded
# CSV the way raw_dataset() (server.R) does: any text encoding, Praat's
# --undefined-- as NA and 0 Hz f0 as NA. A plain read.csv() would keep the
# zeros the app reads as NA, so the snippet would not reproduce the app's
# plot or fit.
# With `start` (server.R's start_settings(), which the tabs pass on as it is)
# it also repeats the Start-page steps, in the order dataset() runs them:
# the discarded-token exclusion, the metadata join, the duration columns and
# the screen of rows without f0 (after the flags and the drop of the
# flagged tokens, when done), with their counts in comments. Without
# `start` the lines are the read and zero_hz_to_na() only, as before.
# ---------------------------------------------------------------------------
read_data_code <- function(ds_name, start = NULL) {
  read <- c("# Read your data as the app does (adjust the path to where the file is):",
            "# any text encoding, Praat's --undefined-- as NA, and 0 Hz f0 as NA",
            paste0("dat <- shinytone::read_csv_utf8(", encodeString(ds_name, quote = '"'),
                   ", stringsAsFactors = FALSE,"),
            '                                na.strings = c("NA", "--undefined--"))',
            "dat <- shinytone::zero_hz_to_na(dat)")
  if (is.null(start)) return(read)
  q <- function(x) encodeString(as.character(x), quote = '"')
  out <- character(0)
  if (length(start$version) && !is.na(start$version)) {
    out <- c(out,
      "# The Start-page steps below need this version of shinytone or later",
      sprintf('stopifnot(utils::packageVersion("shinytone") >= %s)', q(start$version)))
  }
  out <- c(out, read)
  z <- start$zero_hz
  if (length(z) && sum(z) > 0) {
    out <- c(out, paste0("# 0 Hz read as NA: ",
                         paste(sprintf("%s (%s)", names(z), count_label(z, "row")),
                               collapse = ", ")))
  }

  # 1. Tokens discarded in F0 Correction
  dr <- start$dropped
  if (!is.null(dr)) {
    what <- if (isTRUE(dr$rows == 0)) "no token is marked"
            else if (!is.null(dr$tokens)) sprintf("%s, %s", count_label(dr$tokens, "token"),
                                                  count_label(dr$rows, "row"))
            else count_label(dr$rows, "row")
    out <- c(out, "",
      sprintf("# Start page: exclude what F0 Correction discarded (token_dropped = TRUE: %s)", what),
      "dat <- dat[!(as.logical(dat$token_dropped) %in% TRUE), ]",
      "dat$token_dropped <- NULL",
      "rownames(dat) <- NULL")
  }

  # 2. Attached metadata
  m <- start$metadata
  if (!is.null(m) && length(m$cols)) {
    src <- m$source
    if (identical(src$type, "csv") && length(src$file) && length(src$meta_key)) {
      key_fun <- if (isTRUE(src$strip))
        "key  <- function(x) tolower(trimws(tools::file_path_sans_ext(as.character(x))))"
      else "key  <- function(x) tolower(trimws(as.character(x)))"
      out <- c(out, "",
        sprintf("# Start page: attach %s from %s, matching %s to its %s column",
                paste(m$cols, collapse = ", "), src$file, m$key, src$meta_key),
        sprintf("# (case and spaces ignored%s; adjust the path)",
                if (isTRUE(src$strip)) ", file extensions stripped" else ""),
        paste0("meta <- shinytone::read_csv_utf8(", q(src$file), ", stringsAsFactors = FALSE)"),
        key_fun,
        sprintf("meta <- meta[!duplicated(key(meta[[%s]])), ]", q(src$meta_key)),
        sprintf("row  <- match(key(dat[[%s]]), key(meta[[%s]]))", q(m$key), q(src$meta_key)),
        sprintf("for (col in %s) dat[[col]] <- meta[[col]][row]", code_vector(m$cols)))
    } else if (identical(src$type, "derive") && length(src$sep) && length(src$names)) {
      n <- length(src$names)
      out <- c(out, "",
        sprintf("# Start page: split %s at %s into %s", m$key, q(src$sep),
                paste(src$names, collapse = ", ")),
        sprintf("seg <- lapply(strsplit(as.character(dat[[%s]]), %s, fixed = TRUE), `[`, seq_len(%d))",
                q(m$key), q(src$sep), n))
      for (cn in m$cols) {
        k <- match(cn, src$names)
        if (!is.na(k)) out <- c(out, sprintf('dat[[%s]] <- vapply(seg, `[`, "", %d)', q(cn), k))
      }
    } else {
      out <- c(out, "",
        sprintf("# Start page: metadata columns %s were attached by %s; join them to dat",
                paste(m$cols, collapse = ", "), m$key))
    }
  }

  # 3. Contour-duration columns
  for (s in start$durations) {
    args <- paste0("token = ", q(s$token), ", time = ", q(s$time), ", f0 = ", q(s$f0),
                   if (!is.null(s$set)) paste0(", set = ", q(s$set)) else "",
                   ", name = ", q(s$name))
    if (length(s$unvoiced)) {
      # Measured with the values the screen reads as no f0 set to NA, on a
      # copy: dat keeps them until the screen below.
      out <- c(out, "",
        sprintf("# Start page: contour duration (%s), reading %s in %s as no f0, as the screen does",
                s$name, paste(s$unvoiced, collapse = " and "), s$f0),
        "dur <- dat",
        sprintf("dur[[%s]][dur[[%s]] %%in%% %s] <- NA", q(s$f0), q(s$f0),
                deparse(as.numeric(s$unvoiced))),
        sprintf("dat[[%s]] <- shinytone::contour_duration(dur, %s)[[%s]]", q(s$name), args, q(s$name)),
        "rm(dur)")
    } else {
      out <- c(out, "", sprintf("# Start page: contour duration (%s)", s$name),
        paste0("dat <- shinytone::contour_duration(dat, ", args, ")"))
    }
  }

  # 4. Rows without f0
  sc <- start$screen
  if (!is.null(sc) && length(sc$f0)) {
    unv <- if (length(sc$unvoiced)) paste0(", unvoiced = ", deparse(as.numeric(sc$unvoiced)))
           else ""
    args <- if (length(sc$token)) paste0("dat, token = ", q(sc$token), ", time = ", q(sc$time),
                                         ", f0 = ", q(sc$f0)) else NULL
    out <- c(out, "")
    if (!length(sc$token)) {
      out <- c(out, if (!is.null(sc$error))
        sprintf("# Start page: the rows without f0 in column %s could not be screened (%s)",
                sc$f0, sc$error)
      else if (isTRUE(sc$without == 0))
        sprintf(paste("# Start page: every row has f0 in column %s (%s); no token variable,",
                      "so gaps were not checked"),
                sc$f0, count_label(sc$rows, "row"))
      else sprintf(paste("# Start page: %s of %s %s no f0 in column %s; choose the token variable",
                         "under Data screening on the Start page to remove them"),
                   fmt_count(sc$without), count_label(sc$rows, "row"),
                   n_verb(sc$without, "has", "have"), sc$f0))
    } else {
      out <- c(out, "# The Start page's Data screening report:",
               paste0("# shinytone::screen_f0_rows(", args, unv, ")"))
      # Before the removal: flag the tokens with an issue (when some token
      # is flagged) and drop them (when ticked). The values read as no f0
      # become NA first, so the flags read them as no f0.
      fg <- sc$flag
      if (!is.null(fg)) {
        if (length(sc$unvoiced)) {
          out <- c(out, sprintf("# Read %s in %s as no f0", paste(sc$unvoiced, collapse = " and "), sc$f0),
                   sprintf("dat[[%s]][dat[[%s]] %%in%% %s] <- NA", q(sc$f0), q(sc$f0),
                           deparse(as.numeric(sc$unvoiced))))
        }
        n_f <- fg$tokens
        out <- c(out,
          sprintf('# Flag %s in a screen_flag column ("" for the other tokens)', count_label(n_f, "token")),
          paste0("dat <- shinytone::flag_f0_tokens(", args, ")"))
        if (isTRUE(fg$drop)) {
          out <- c(out,
            sprintf("# Drop the %s (%s)",
                    if (n_f == 1) "flagged token" else paste(fmt_count(n_f), "flagged tokens"),
                    count_label(fg$rows, "row")),
            'dat <- dat[dat[["screen_flag"]] == "", , drop = FALSE]',
            "rownames(dat) <- NULL",
            'dat[["screen_flag"]] <- NULL')
        }
      }
      # An upload's own screen_flag column, from an earlier screening, when
      # no token is flagged now
      if (isTRUE(sc$old_flag)) {
        out <- c(out, "# No token is flagged now, so the file's own screen_flag column goes",
                 'dat[["screen_flag"]] <- NULL')
      }
      # The removal's counts: after the drop, when done
      s <- if (!is.null(sc$post)) sc$post else sc$summary
      # "the row" for one row, "the 16 rows" for more
      n_w <- s[["rows_without_f0"]]
      rows_w <- if (n_w == 1) "row" else paste(fmt_count(n_w), "rows")
      if (identical(sc$action, "remove")) {
        out <- c(out, sprintf("# Remove the %s without f0 and add voiced_run", rows_w))
      } else if (identical(sc$action, "mark")) {
        out <- c(out, strwrap(sprintf("Every row %shas f0. Mark the %s the time steps show in voiced_run.",
                                      if (!is.null(sc$post)) "left " else "",
                                      count_label(sc$gaps_marked, "gap")),
                              width = 78, prefix = "# "))
      } else if (n_w > 0) {
        out <- c(out, sprintf("# The %s without f0 %s (removal unticked)", rows_w,
                              n_verb(n_w, "stays", "stay")))
      } else if (isTRUE(sc$rows_after == 0)) {
        out <- c(out, "# No rows are left")
      } else if (!is.null(sc$post)) {
        out <- c(out, sprintf("# Every row left has f0 in column %s; nothing to remove", sc$f0))
      } else {
        out <- c(out, sprintf("# Every row has f0 in column %s; nothing to remove", sc$f0))
      }
      if (sc$action %in% c("remove", "mark") && isTRUE(sc$min_run > 1)) {
        out <- c(out, sprintf("# min_run = 3 also removes %s in short runs at a token's start or end",
                              count_label(sc$short_rows, "sample")))
      }
      if (sc$action %in% c("remove", "mark")) {
        out <- c(out, paste0("dat <- shinytone::drop_rows_without_f0(", args,
                             if (isTRUE(sc$min_run > 1)) paste0(", min_run = ", sc$min_run) else "",
                             unv, ")"))
      }
    }
    # (Already done above when tokens were flagged)
    if (!(sc$action %in% c("remove", "mark")) && length(sc$unvoiced) && is.null(sc$flag)) {
      out <- c(out, sprintf("# Read %s in %s as no f0", paste(sc$unvoiced, collapse = " and "), sc$f0),
               sprintf("dat[[%s]][dat[[%s]] %%in%% %s] <- NA", q(sc$f0), q(sc$f0),
                       deparse(as.numeric(sc$unvoiced))))
    }
  }
  out
}

# Counts as text: 30870 -> "30,870"; count_label(3, "token") -> "3 tokens".
fmt_count <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
count_label <- function(n, unit) {
  paste(fmt_count(n), ifelse(n == 1, unit, paste0(unit, "s")))
}
# The verb for a count: n_verb(1, "has", "have") -> "has", for "1 of 20 rows has".
n_verb <- function(n, one, many) if (isTRUE(n == 1)) one else many

# compute_mean_contour() and cluster_features() send a message when a token
# has two or more rows at the same time in one segment, so their f0 values
# there are averaged (note_averaged_ties() in R/time_norm.R). A message only
# reaches the R console, so this handler for withCallingHandlers() shows that
# one as a warning toast and muffles it, with the count of tokens written as
# 1,200 like the app's other counts. Other messages, such as "already
# normalised", pass on unchanged.
averaged_ties_toast <- function(m) {
  txt <- conditionMessage(m)
  if (grepl("have the same time, so their f0 values there are averaged", txt, fixed = TRUE)) {
    n <- regmatches(txt, regexec("^In ([0-9]+) token", txt))[[1]]
    if (length(n) == 2L)
      txt <- paste0("In ", fmt_count(as.numeric(n[2])), substring(txt, nchar(n[1]) - 5L))
    showNotification(trimws(txt), type = "warning", duration = 15)
    invokeRestart("muffleMessage")
  }
}
# A character vector as R code: c("a", "b"), or "a" for one value.
code_vector <- function(x) {
  x <- encodeString(as.character(x), quote = '"')
  if (length(x) == 1) x else paste0("c(", paste(x, collapse = ", "), ")")
}
# The first few values, then "and N more": "a, b, c and 12 more".
list_some <- function(x, n = 5) {
  x <- as.character(x)
  if (length(x) <= n) {
    if (length(x) <= 1) return(paste(x, collapse = ""))
    return(paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)]))
  }
  paste0(paste(x[seq_len(n)], collapse = ", "), " and ", fmt_count(length(x) - n), " more")
}

# The version of shinytone the app runs on, for the version check in the R
# code: the loaded package, or the source tree's DESCRIPTION when the app
# runs from a checkout. NULL when neither can be read.
shinytone_version <- function() {
  v <- tryCatch(if ("shinytone" %in% loadedNamespaces())
                  as.character(getNamespaceVersion("shinytone")),
                error = function(e) NULL)
  if (length(v)) return(unname(v))
  for (f in c("../../DESCRIPTION", "DESCRIPTION")) {
    d <- tryCatch(read.dcf(f, fields = c("Package", "Version")), error = function(e) NULL)
    if (!is.null(d) && identical(unname(d[1, "Package"]), "shinytone")) return(unname(d[1, "Version"]))
  }
  tryCatch(as.character(utils::packageVersion("shinytone")), error = function(e) NULL)
}

# ---------------------------------------------------------------------------
# Start-page columns: the token, time and f0 pickers in the "Rows without
# f0" box of the Start sidebar. The screen runs on them (server.R:
# start_cols(), f0_screen(), dataset()) and every tab takes its defaults
# from them.
#   start_screen_choices(raw)   the columns each picker offers
#   start_screen_defaults(raw)  the column each picker selects first
#   resolve_start_cols(raw, token, time, f0)
#     the picks checked against the upload, so a NULL or stale value falls
#     back to the default the picker shows. token "" means "no token
#     column" and gives NULL; it is offered only for a file where no column
#     looks like a token column.
# Token: vis_token_col(), and never a fallback such as the first column, as
# a file without a token column (point-per-row data such as dc21f0.csv) would
# then be grouped by its point number. Time: never a *_t01, *_tseq or
# *_tbound axis, which restart or change step at every segment and read as
# false gaps.
# f0: f0_corrected next to f0 (F0 Correction's file), f0 next to f0_original
# (F0 Extraction's export with corrections), otherwise the first Hz column.
# ---------------------------------------------------------------------------
start_screen_choices <- function(raw) {
  vars <- names(raw)
  num  <- vars[vapply(raw, function(x) is.numeric(x) || is.logical(x), logical(1))]
  # "" (no token column) is offered only when no column looks like one, so a
  # "" left from a file without a token column is not kept for the next file.
  list(token = if (is.null(vis_token_col(vars))) c("", vars) else vars,
       time  = vars[!grepl("_(t01|tseq|tbound)$", vars)],
       f0    = if (length(num)) num else vars)
}

start_screen_defaults <- function(raw) {
  vars <- names(raw)
  ch   <- start_screen_choices(raw)
  tok  <- vis_token_col(vars)
  f0 <- if (all(c("f0", "f0_corrected") %in% ch$f0)) "f0_corrected"
        else if ("f0" %in% ch$f0 && "f0_original" %in% vars) "f0"
        else {
          hz <- intersect(tryCatch(hz_f0_columns(raw), error = function(e) character(0)), ch$f0)
          # The guess prefers an f0-like name with some values: an all-NA f0
          # next to another f0 column would leave no rows after removal.
          pats <- c("^f0_hz$", "^f0$", var_patterns$f0)
          some <- ch$f0[vapply(ch$f0, function(cn) {
            x <- raw[[cn]]
            any(is.finite(suppressWarnings(as.numeric(if (is.factor(x)) as.character(x) else x))))
          }, logical(1))]
          named <- unlist(lapply(pats, grep, x = some, ignore.case = TRUE, value = TRUE))
          if (length(hz)) hz[1]
          else if (length(named)) named[1]
          else if (length(ch$f0)) guess_var(ch$f0, pats, 1)
          else NULL
        }
  time <- NULL
  if (length(ch$time)) {
    m <- unlist(lapply(var_patterns$time, grep, x = ch$time, ignore.case = TRUE, value = TRUE))
    num_t <- setdiff(intersect(ch$time, ch$f0), c(tok, f0))
    time <- if (length(m)) m[1] else if (length(num_t)) num_t[1] else ch$time[1]
  }
  list(token = tok, time = time, f0 = f0)
}

resolve_start_cols <- function(raw, token = NULL, time = NULL, f0 = NULL) {
  if (is.null(raw) || !length(names(raw))) return(NULL)
  ch  <- start_screen_choices(raw)
  def <- start_screen_defaults(raw)
  keep <- function(cur, choices, fallback) {
    if (is.character(cur) && length(cur) == 1 && !is.na(cur) && cur %in% choices) cur
    else fallback
  }
  tok <- keep(token, ch$token, def$token)
  list(token = if (identical(tok, "")) NULL else tok,
       time  = keep(time, ch$time, def$time),
       f0    = keep(f0, ch$f0, def$f0))
}

# start_change_text(): what changed on the Start page between two snapshots
# of its settings (server.R's start_state()), for the toast that says why
# results were cleared: '"Remove rows without f0" was unticked'.
start_change_text <- function(old, new) {
  if (is.null(old) || is.null(new)) return("the data changed")
  out <- character(0)
  boxes <- c(exclude = "Exclude discarded tokens", remove = "Remove rows without f0",
             short = "Also remove runs of 1\u20132 samples", unvoiced = "Read 0 / -1 as no f0",
             mark = "Mark the gaps in a voiced_run column",
             drop_flagged = "Drop the flagged tokens")
  for (k in names(boxes)) {
    if (!identical(isTRUE(old[[k]]), isTRUE(new[[k]])))
      out <- c(out, sprintf("\"%s\" was %s", boxes[[k]],
                            if (isTRUE(new[[k]])) "ticked" else "unticked"))
  }
  for (k in c("token", "time", "f0")) {
    if (!identical(old[[k]], new[[k]]))
      out <- c(out, sprintf("the %s variable is now %s", k,
                            if (is.null(new[[k]])) "none" else new[[k]]))
  }
  if (!identical(old$meta, new$meta))
    out <- c(out, if (is.null(new$meta)) "the metadata was detached" else "metadata was attached")
  if (!identical(old$dur, new$dur))
    out <- c(out, if (length(new$dur) > length(old$dur)) "a duration column was added"
                  else "the duration columns changed")
  if (!length(out)) return("the data changed")
  list_some(out, 4)
}

# ---------------------------------------------------------------------------
# start_col(): one of the Start-page columns ("token", "time" or "f0") from
# the start_cols reactive the server passes to each tab, or NULL: before an
# upload, when there is no such column, or when the tab got no start_cols.
# A tab's picker defaults to it when it is among the picker's choices.
# ---------------------------------------------------------------------------
start_col <- function(start_cols, key) {
  if (!is.function(start_cols)) return(NULL)
  sc <- tryCatch(start_cols(), error = function(e) NULL)
  if (!is.list(sc)) return(NULL)
  v <- sc[[key]]
  if (is.character(v) && length(v) == 1 && !is.na(v) && nzchar(v)) v else NULL
}

# ===========================================================================
# Start page data report (start_ui.R, output$f0_screen_report): the facts in
# its "Your data" card. Everything is read from the uploaded rows
# (prepared(): discarded tokens excluded, metadata joined), before any
# removal, so the counts do not change with the Start page's boxes and are
# the same on a raw file and on the same file with its rows without f0
# removed beforehand.
#   start_role_col(vars, role)    the speaker or tone column, by the name
#                                 patterns the tabs guess with; NULL when no
#                                 name matches (no fallback column)
#   start_step_text(x, unit)      a time step as text in ms: "10 ms"
#   start_f0_kind(d, token, time) how the f0 is sampled: "frames", "points"
#                                 (equidistant) or "uneven", with the step,
#                                 the points per token and the tokens with
#                                 fewer or more
#   start_grid_problems(sc, kind, has_run)
#                                 the time-step problems that matter: only
#                                 when gaps could come from the time steps
#                                 alone and the steps could not be read
#   start_data_facts(d, scr)      all of it, for one upload
# ===========================================================================
start_role_col <- function(vars, role) {
  vars <- setdiff(vars, "voiced_run")
  for (pat in var_patterns[[role]]) {
    m <- grep(pat, vars, ignore.case = TRUE, value = TRUE)
    if (length(m)) return(m[1])
  }
  NULL
}

# A step in the time column's units as milliseconds, by Inspect's rule: a
# median step below 1 means seconds. A no-break space keeps "10 ms" on one
# line.
start_step_text <- function(x, unit) {
  ms <- if (identical(unit, "s")) x * 1000 else x
  paste0(format(signif(ms, 3), trim = TRUE, scientific = FALSE), "\u00a0ms")
}

# How finely the times are written: 10^-d for the fewest decimals d (0 to 9)
# that every time has, 0 when they need more than 9 (as screen_f0_rows()).
start_time_resolution <- function(x) {
  x <- unique(x[is.finite(x)])
  if (!length(x)) return(NA_real_)
  for (dd in 0:9) {
    s <- x * 10^dd
    if (all(abs(s - round(s)) <= 1e-6)) return(10^-dd)
  }
  0
}

# A step read from times written too coarsely for it, as shown: a whole
# number of units of the rounding when it is within 2% of one (10 ms frames
# written to 0.01), else to the nearest 0.5 ms (12.5 ms, not 12.56).
start_snap_step <- function(x, res, unit) {
  if (!is.finite(x) || !isTRUE(res > 0)) return(x)
  k <- round(x / res)
  if (k >= 1 && abs(x / res - k) <= 0.02 * k) return(k * res)
  f <- if (identical(unit, "s")) 2000 else 2
  round(x * f) / f
}

# Frames, equidistant points or uneven points. Steps are taken between
# consecutive rows of a token in time order (rows without f0 included, as
# Inspect does). When the times are written too coarsely for the steps
# (written to 0.01 for 12.5 ms frames), a token's step is its span over its
# steps instead, which the rounding moves by at most one unit over the span,
# and `about` is TRUE unless the step is a whole number of units.
#   frames: most tokens (90%) share one step, within 5%
#   points: a time_prop column, or most tokens (80%) have the same number of
#           rows and are evenly spaced within the token
#   uneven: neither
start_f0_kind <- function(d, token, time) {
  num <- function(x) suppressWarnings(as.numeric(if (is.factor(x)) as.character(x) else x))
  tk   <- as.character(d[[token]])
  utok <- unique(tk)
  tid  <- match(tk, utok)
  nt   <- length(utok)
  n_rows <- tabulate(tid, nt)
  tv <- num(d[[time]])
  ok <- which(is.finite(tv))
  o  <- ok[order(tid[ok], tv[ok], method = "radix")]
  g  <- tid[o]
  t  <- tv[o]
  m  <- length(o)
  same <- c(FALSE, g[-1L] == g[-m])
  st <- c(NA_real_, diff(t))
  st[!same] <- NA_real_
  pos <- !is.na(st) & st > 0
  out <- list(kind = NA_character_, tokens = nt, n_rows = n_rows, unit = NA_character_,
              step = NA_real_, resolution = NA_real_)
  if (!any(pos)) return(out)
  unit <- if (stats::median(st[pos]) < 1) "s" else "ms"
  fg   <- factor(g, levels = seq_len(nt))
  med  <- vapply(split(st[pos], fg[pos]), function(v) if (length(v)) stats::median(v) else NA_real_,
                 numeric(1), USE.NAMES = FALSE)
  n_t  <- tabulate(g, nt)
  lo   <- vapply(split(t, fg), function(v) if (length(v)) min(v) else NA_real_, numeric(1), USE.NAMES = FALSE)
  hi   <- vapply(split(t, fg), function(v) if (length(v)) max(v) else NA_real_, numeric(1), USE.NAMES = FALSE)
  span_st <- ifelse(n_t >= 2L, (hi - lo) / pmax(n_t - 1L, 1L), NA_real_)
  res  <- start_time_resolution(t)
  coarse <- isTRUE(res > stats::median(med, na.rm = TRUE) / 5 * (1 + 1e-9))
  est  <- if (coarse) span_st else med
  est[!is.finite(est) | est <= 0] <- NA_real_
  step <- stats::median(est, na.rm = TRUE)
  # Rounded times move a token's span by up to one unit of the rounding
  slack <- if (coarse) res / pmax(n_t - 1L, 1L) else 0
  common <- is.finite(step) &&
    mean(abs(est - step) <= 0.05 * step + slack, na.rm = TRUE) >= 0.9
  # Equal row counts, and evenly spaced: every step of the token within 5%
  # of its usual step (or one unit of the rounding).
  tab   <- tabulate(n_rows)
  n_pts <- which.max(tab)
  share <- max(tab) / nt
  tol   <- pmax(0.05 * med[g], 1.01 * res)
  bad   <- !is.na(st) & abs(st - med[g]) > tol
  even  <- tabulate(g[bad], nt) == 0L & n_t >= 2L
  at_n  <- n_rows == n_pts
  has_tp <- "time_prop" %in% names(d)
  kind <- if (has_tp) "points"
          else if (common) "frames"
          else if (nt >= 2L && n_pts >= 3L && share >= 0.8 && mean(even[at_n]) >= 0.8) "points"
          else "uneven"
  out$kind <- kind
  out$unit <- unit
  # Times written to the step itself (10 ms frames written to 0.01): nearly
  # every step is one unit, and the longer ones are gaps, which a span would
  # count in. Otherwise the span gives the step (12.5 ms written to 0.01).
  if (coarse) {
    ku <- round(st[pos] / res)
    step <- if (stats::median(ku) == 1 && mean(ku == 1) >= 0.85) res
            else start_snap_step(step, res, unit)
  }
  out$step <- step
  out$about <- coarse && !isTRUE(abs(step / res - round(step / res)) < 1e-6)
  out$resolution <- res
  out$span_step <- span_st
  if (kind == "points") {
    out$n_points <- n_pts
    grp <- function(sel, decreasing) {
      if (!any(sel)) return(list())
      cnt <- sort(unique(n_rows[sel]), decreasing = decreasing)
      lapply(stats::setNames(cnt, cnt), function(k) utok[sel & n_rows == k])
    }
    out$fewer <- grp(n_rows < n_pts, TRUE)
    out$more  <- grp(n_rows > n_pts, FALSE)
  } else if (kind == "uneven") {
    q <- stats::quantile(st[pos], c(0.05, 0.95), names = FALSE)
    out$range <- q
  }
  out
}

# The time-step problems the report shows, each a list(key, n, tokens, ...)
# that start_ui.R words. They matter only when gaps inside tokens could come
# from the time steps alone: the file (or, for a token set aside, the token)
# has no rows without f0 inside its f0 span, and no voiced_run column marks
# its gaps. Equidistant points are left out: a missing point shows in the
# count of points per token instead. When everything can be read, the list
# is empty.
start_grid_problems <- function(sc, kind, has_run = FALSE) {
  out <- list()
  if (is.null(sc) || isTRUE(has_run) || identical(kind$kind, "points")) return(out)
  s    <- attr(sc, "summary")
  grid <- attr(sc, "grid")
  why  <- names(grid$why)
  # Frames with the same number in every token are counted as points, in
  # the Your data card and in the Data screening card (equal_rows)
  noun <- if (identical(kind$kind, "frames") && !isTRUE(attr(sc, "equal_rows"))) "frames"
          else "points"
  if (!isTRUE(grid$regular) && s[["inside"]] == 0L) {
    if (any(c("units", "resolution", "set_aside") %in% why) && isTRUE(grid$resolution > 0)) {
      out$rounded <- list(resolution = grid$resolution, step = kind$step, unit = kind$unit,
                          noun = noun)
    } else if ("ambiguous" %in% why) {
      out$uneven <- list(noun = noun)
    } else if ("nonincreasing" %in% why) {
      out$repeated <- list(all = TRUE, tokens = character(0))
    }
  }
  if (isTRUE(grid$regular)) {
    inside <- as.character(sc[[1L]])[sc$n_inside > 0L]
    rep <- setdiff(attr(sc, "repeated_time"), inside)
    oth <- setdiff(attr(sc, "other_step"), inside)
    if (length(rep)) out$repeated <- list(all = FALSE, tokens = rep)
    if (length(oth)) {
      sp <- kind$span_step
      tk <- as.character(sc[[1L]])
      st <- start_snap_step(stats::median(sp[match(oth, tk)], na.rm = TRUE), grid$resolution,
                            kind$unit)
      out$other_step <- list(tokens = oth, resolution = grid$resolution, step = st,
                             usual = kind$step, unit = kind$unit, noun = noun)
    }
  }
  out
}

# Decimals to write a step of `x` (in the time column's units) so that gaps
# can be read from it: enough for its 3 significant digits, and a rounding
# of at most a fifth of the step.
start_decimals <- function(x) {
  if (!is.finite(x) || x <= 0) return(NA_integer_)
  s <- signif(x, 3)
  d1 <- 0L
  while (d1 < 9L && abs(s * 10^d1 - round(s * 10^d1)) > 1e-6) d1 <- d1 + 1L
  max(d1, as.integer(ceiling(-log10(x / 5) - 1e-9)), 0L)
}

start_data_facts <- function(d, scr) {
  if (is.null(d) || is.null(scr) || is.null(scr$cols)) return(NULL)
  cols <- scr$cols
  vars <- names(d)
  used <- unlist(cols[c("token", "time", "f0")], use.names = FALSE)
  out  <- list(rows = nrow(d), without = scr$without, cols = cols)
  spk  <- start_role_col(setdiff(vars, used), "speaker")
  if (!is.null(spk)) {
    v <- as.character(d[[spk]])
    out$speakers <- list(col = spk, n = length(unique(v[!is.na(v) & nzchar(v)])))
  }
  tone <- start_role_col(setdiff(vars, c(used, spk)), "tone")
  if (!is.null(tone)) {
    v <- tryCatch(sort_tones(d[[tone]]), error = function(e) unique(as.character(d[[tone]])))
    v <- v[!is.na(v) & nzchar(v)]
    out$tones <- list(col = tone, n = length(v), values = if (length(v) <= 10) v)
  }
  sc <- scr$screen
  if (!is.null(sc) && !is.null(cols$token) && !is.null(cols$time) &&
      all(c(cols$token, cols$time) %in% vars)) {
    s <- attr(sc, "summary")
    out$tokens <- s[["tokens"]]
    kind <- tryCatch(start_f0_kind(d, cols$token, cols$time), error = function(e) NULL)
    if (!is.null(kind) && identical(kind$kind, "frames")) {
      # As voiced_run counts them: rows without f0 inside a token's f0 span,
      # steps the time steps show with no such rows in them, and gaps an
      # existing voiced_run column marks.
      kind$gaps <- s[["gaps"]] + s[["gaps_time_only"]] + s[["gaps_run"]]
      kind$gap_tokens <- s[["run_tokens"]]
    }
    out$kind <- kind
    out$problems <- if (!is.null(kind))
      start_grid_problems(sc, kind, "voiced_run" %in% vars) else list()
  }
  out
}
# ===================== end of the Start page data report ===================

# ---------------------------------------------------------------------------
# Contour-duration columns from the Start page (server.R's prepared(), the
# toast in start_ui.R and the R code in read_data_code()).
#   duration_unvoiced(d, f0, start_cols, screen_box)
#     the values the duration reads as no f0: those the "Read 0 / -1 as no
#     f0" box reads in the screened column (suggest_unvoiced()), when the
#     duration is measured on that column and the box is ticked. NULL
#     otherwise. contour_duration() counts 0 and -1 as f0, and the durations
#     come before the screen (D7), so without this a duration would count
#     samples the screen reads as no f0.
#   add_duration(d, spec, unvoiced)
#     d with the column spec$name from contour_duration(), measured with the
#     `unvoiced` values read as no f0 (the other columns are not changed).
# ---------------------------------------------------------------------------
duration_unvoiced <- function(d, f0, start_cols, screen_box) {
  scr <- start_col(start_cols, "f0")
  if (is.null(d) || is.null(scr) || !identical(f0, scr) || !f0 %in% names(d) ||
      !is.function(screen_box)) return(NULL)
  sug <- suggest_unvoiced(d[[f0]])
  if (length(sug) && isTRUE(screen_box("unvoiced"))) sug else NULL
}
add_duration <- function(d, spec, unvoiced = NULL) {
  src <- d
  if (length(unvoiced)) {
    x <- src[[spec$f0]]
    src[[spec$f0]][!is.na(x) & x %in% unvoiced] <- NA
  }
  res <- contour_duration(src, token = spec$token, time = spec$time, f0 = spec$f0,
                          set = spec$set, name = spec$name)
  d[[spec$name]] <- res[[spec$name]]
  d
}

# ---------------------------------------------------------------------------
# screened_f0_note(): a one-line note under a tab's f0 picker when the tab
# analyses another f0 column than the one the Start page screens, and that
# column still has rows without f0 in `data`. NULL otherwise.
# ---------------------------------------------------------------------------
screened_f0_note <- function(data, f0_col, start_cols) {
  scr <- start_col(start_cols, "f0")
  if (is.null(data) || is.null(scr) || !is.character(f0_col) || length(f0_col) != 1 ||
      identical(f0_col, scr) || !f0_col %in% names(data)) return(NULL)
  x <- data[[f0_col]]
  if (is.factor(x)) x <- as.character(x)
  n <- sum(!is.finite(suppressWarnings(as.numeric(x))))
  if (n == 0) return(NULL)
  tags$div(style = paste("font-size: 0.75rem; color: #6b5a1e; background: #fff8e1;",
                         "border-radius: 4px; padding: 5px 8px; margin: -6px 0 10px 0;"),
    icon("lightbulb"),
    sprintf(" %s has %s without f0. The Start page screens %s.",
            f0_col, count_label(n, "row"), scr))
}

# ---------------------------------------------------------------------------
# tone_choices(): the choices of a Tone menu. As in the other menus each
# column reads "name {type}", and here the tag also says that the column is
# used as a factor, whatever it holds: "tone {integer -> factor}" (with an
# arrow), so numbers read as tone labels, not amounts. A factor column reads
# "{factor}". `types` is sapply(data, class) or "NA" before any data.
# sapply() gives a character vector when each column has one class, a list
# when only some have two, and a matrix (one column per data column) when
# every column has two, as with an ordered factor next to a date-time.
# ---------------------------------------------------------------------------
tone_choices <- function(vars, types) {
  if (is.matrix(types)) types <- lapply(seq_len(ncol(types)), function(j) types[, j])
  types <- rep_len(if (is.list(types)) types else as.list(types), length(vars))
  base  <- vapply(types, function(t) as.character(t)[1], "")
  fac   <- vapply(types, function(t) any(t %in% c("factor", "ordered")), logical(1))
  tag   <- ifelse(fac, "factor",
                  ifelse(is.na(base) | base == "NA", base, paste(base, "\u2192 factor")))
  stats::setNames(vars, paste0(vars, " {", tag, "}"))
}

# ---------------------------------------------------------------------------
# tone_factor_code(): the "Show R code" line that makes tone column `var` a
# factor (ordered = TRUE: an ordered factor, named `to`) with the levels the
# app uses, those of shinytone::sort_tones() (the fits' tone_factor()).
# as.factor() sorts text by locale, which puts Chinese tone names out of
# order and T10 before T2, so when sort_tones() gives another order for `x`
# (the column as the app has it), the line uses sort_tones() too. Integer
# codes are in numeric order either way, so they keep as.factor().
# ---------------------------------------------------------------------------
tone_needs_levels <- function(x) {
  !is.null(x) && !is.factor(x) &&
    !identical(sort_tones(x), levels(factor(x)))
}

# ---------------------------------------------------------------------------
# Panels per row for a faceted ggplot that plotly draws (ggplotly): at most
# `max_cols`, and laid out the way plotly expects. plotly takes the number of
# columns to be ceiling(panels / rows). With 4 panels at 3 a row, ggplot
# makes 3 + 1 and plotly works out 2 columns, so the panels' axes go to the
# wrong places: the first panel is drawn over the second and its own space
# is left empty. This gives 4 panels 2 a row; other counts keep 3.
# ---------------------------------------------------------------------------
plotly_facet_ncol <- function(n, max_cols = 3) {
  n <- max(1, n)
  ceiling(n / ceiling(n / max_cols))
}

# ---------------------------------------------------------------------------
# The height of a ggplotly() plot of one or more panels (Curate's), so
# that each panel keeps one shape at any page size: `ratio` times as wide
# as it is tall, and at least `min_panel` pixels tall (so that a very narrow
# plot still has room for its panels). The height is the fixed parts
# (margins and the gaps between rows) plus the panels, whose height follows
# their width. facet_px holds those fixed parts in pixels, as ggplotly()
# draws the app's facet plots with the legend below: margins of 42 at the
# top, 90 at the bottom (axis and legend), about 58 on the left and 11 on
# the right, 48 between columns (the y tick labels) and 45 between rows
# (the strip, and room so that a strip is clear of the panel above).
# plotly_even_facets() (below) makes the gaps at least these sizes, and
# wider where the y tick labels need more room. The left margin also grows
# with the width of the y tick labels, so the shape is close to `ratio`,
# not exact.
# A panel is at most three quarters as tall as the window allows
# (facet_panel_cap_css: 0.75 times the window's height less the plot's
# margins and room for the page's navigation bar, and at least 300
# pixels), so that one or two panels on a wide page keep their shape and
# the whole plot fits on the screen, with the controls above it. The page
# does that in CSS: the box the plot sits in is at most as wide as panels
# of that height need (facet_plot_max_width_css()), and narrower than the
# page when the window is wide, with blank space to its right.
# facet_plot_css() is the height as a CSS calc() on the width of the box
# the plot sits in (100cqw), so the browser keeps the shape as the window
# changes. That box needs container-type: inline-size. A legend that wraps
# onto more lines needs a taller bottom margin than 90, and on a very
# narrow plot it can be taller than the panels; the page then makes the
# box taller (window.curatePlot in curate_ui.R).
# facet_plot_px() is the height at one width, the width the page gives the
# plot: ggplotly() lays the plot out for it, and it is the height in
# browsers without cqw. It needs no cap of its own: where the window's cap
# applies, the box is as wide as panels of that height need.
# facet_plot_box_px() is the width of that box in pixels, from the width of
# the column it sits in and the window's height, as the page reports them.
# So the server knows the width a plot of a new number of columns will
# have before the page has drawn its box.
# ---------------------------------------------------------------------------
facet_px <- list(top = 42, bottom = 90, left = 58, right = 11, col_gap = 48, row_gap = 45)
facet_cap_px <- list(least = 300, share = 0.75, less = facet_px$top + facet_px$bottom + 120)
facet_panel_cap_css <- sprintf("max(%gpx, %g * (100vh - %gpx))",
                               facet_cap_px$least, facet_cap_px$share, facet_cap_px$less)
facet_panel_cap_px <- function(window_h) {
  max(facet_cap_px$least, facet_cap_px$share * (window_h - facet_cap_px$less))
}
facet_plot_box_px <- function(column, window_h, cols, ratio = 1.5) {
  f <- facet_px
  min(column, cols * ratio * facet_panel_cap_px(window_h) + f$left + f$right + (cols - 1) * f$col_gap)
}
facet_plot_px <- function(width, rows, cols, ratio = 1.5, min_panel = 30, max_panel = Inf) {
  f <- facet_px
  panel_w <- (width - f$left - f$right - (cols - 1) * f$col_gap) / cols
  panel_h <- min(max(panel_w / ratio, min_panel), max_panel)
  round(f$top + f$bottom + (rows - 1) * f$row_gap + rows * panel_h)
}
facet_plot_css <- function(rows, cols, ratio = 1.5, min_panel = 30, max_panel = facet_panel_cap_css) {
  f <- facet_px
  if (is.numeric(max_panel)) max_panel <- sprintf("%gpx", max_panel)
  sprintf("calc(%gpx + %d * clamp(%gpx, %.5f * (100cqw - %gpx), %s))",
          f$top + f$bottom + (rows - 1) * f$row_gap, as.integer(rows), min_panel,
          1 / (cols * ratio), f$left + f$right + (cols - 1) * f$col_gap, max_panel)
}
facet_plot_max_width_css <- function(cols, ratio = 1.5, max_panel = facet_panel_cap_css) {
  f <- facet_px
  if (is.numeric(max_panel)) max_panel <- sprintf("%gpx", max_panel)
  sprintf("calc(%g * %s + %gpx)", cols * ratio, max_panel,
          f$left + f$right + (cols - 1) * f$col_gap)
}

# ---------------------------------------------------------------------------
# Panels of one size in a facet_wrap() plot that ggplotly() has drawn (a
# plotly_build() result). ggplotly() takes half a gap off each side of a
# panel but none at the edges of the plot, so the panels in the first and
# last column come out wider than those between them, and those in the
# first and last row taller. This gives every column the same width and
# every row the same height. Given the `width` and `height` ggplotly() laid
# the plot out for, it also puts the gaps right. ggplotly() works out the
# room a gap needs in pixels (for the y tick labels between columns, the
# strip between rows) but stores it as a fraction of the whole width or
# height, margins included, while plotly reads it as a fraction of the
# panels' part only; so on a short plot the gap between rows comes out
# smaller than its strip. Each gap then gets the pixels ggplotly() meant,
# and at least facet_px's col_gap and row_gap, as a fraction of the panels'
# part (the size less the margins ggplotly() set, else facet_px's). What
# is placed by its fraction of the plot's width or height (the strips,
# panel backgrounds and labels) moves with its panel; nothing outside the
# panels moves.
# ---------------------------------------------------------------------------
plotly_even_facets <- function(gg, width = NULL, height = NULL, px = facet_px) {
  lay <- gg$x$layout
  # A map from the old positions to the new ones along one direction,
  # straight within each panel and each gap. Identity unless the axes'
  # domains form a row of at least two panels with gaps between them.
  # fig: the pixels ggplotly() laid this direction out for; area: the
  # panels' part of it; least: the smallest gap in pixels
  even <- function(axes, fig = NULL, area = NULL, least = 0) {
    doms <- lapply(lay[axes], function(a) as.numeric(unlist(a$domain)))
    doms <- doms[lengths(doms) == 2]
    if (length(doms) < 2) return(identity)
    dom <- unique(round(do.call(rbind, doms), 9))
    dom <- dom[order(dom[, 1]), , drop = FALSE]
    k <- nrow(dom)
    if (k < 2) return(identity)
    gaps <- dom[-1, 1] - dom[-k, 2]
    if (any(gaps <= 0)) return(identity)
    span <- dom[k, 2] - dom[1, 1]
    if (is.numeric(fig) && length(fig) == 1 && is.finite(fig) &&
        is.numeric(area) && length(area) == 1 && is.finite(area) && area > 0) {
      g <- pmax(gaps * fig, least) / area
      if (sum(g) < 0.8 * span) gaps <- g
    }
    w <- (span - sum(gaps)) / k
    start <- dom[1, 1] + (seq_len(k) - 1) * w + c(0, cumsum(gaps))
    old <- as.vector(t(dom)); new <- as.vector(rbind(start, start + w))
    function(v) {
      if (!is.numeric(v)) return(v)
      inside <- !is.na(v) & v >= old[1] & v <= old[2 * k]
      v[inside] <- stats::approx(old, new, v[inside])$y
      v
    }
  }
  xs <- grep("^xaxis[0-9]*$", names(lay), value = TRUE)
  ys <- grep("^yaxis[0-9]*$", names(lay), value = TRUE)
  m <- function(side, alt) {
    v <- lay$margin[[side]]
    if (is.numeric(v) && length(v) == 1) v else alt
  }
  fx <- even(xs, width, width - m("l", px$left) - m("r", px$right), px$col_gap)
  fy <- even(ys, height, height - m("t", px$top) - m("b", px$bottom), px$row_gap)
  for (a in xs) lay[[a]]$domain <- fx(as.numeric(unlist(lay[[a]]$domain)))
  for (a in ys) lay[[a]]$domain <- fy(as.numeric(unlist(lay[[a]]$domain)))
  lay$shapes <- lapply(lay$shapes, function(s) {
    if (identical(s$xref, "paper")) {
      if (identical(s$xsizemode, "pixel")) s$xanchor <- fx(s$xanchor)
      else { s$x0 <- fx(s$x0); s$x1 <- fx(s$x1) }
    }
    if (identical(s$yref, "paper")) {
      if (identical(s$ysizemode, "pixel")) s$yanchor <- fy(s$yanchor)
      else { s$y0 <- fy(s$y0); s$y1 <- fy(s$y1) }
    }
    s
  })
  lay$annotations <- lapply(lay$annotations, function(a) {
    if (identical(a$xref, "paper")) a$x <- fx(a$x)
    if (identical(a$yref, "paper")) a$y <- fy(a$y)
    a
  })
  gg$x$layout <- lay
  gg
}
tone_factor_code <- function(var, x = NULL, ordered = FALSE, to = var) {
  fun <- if (ordered) "ordered" else "factor"
  if (tone_needs_levels(x))
    paste0("dat$", to, " <- ", fun, "(dat$", var,
           ", levels = shinytone::sort_tones(dat$", var, "))")
  else paste0("dat$", to, " <- as.", fun, "(dat$", var, ")")
}

# ---------------------------------------------------------------------------
# role_var(): the default column for a role ("tone" or "speaker") in a tab's
# variable menus. Data from Curate carries the variables used there (attr
# "curate_vars"; the Normalise tab updates it for the curated + normalised
# data), e.g. a `cluster` tone, so curated data is analysed with the labels
# that were curated. Otherwise guess as usual.
# ---------------------------------------------------------------------------
role_var <- function(d, role, vars, patterns, fallback_idx = 1) {
  v <- attr(d, "curate_vars")[[role]]
  if (!is.null(v) && v %in% vars) v else guess_var(vars, patterns, fallback_idx)
}

# ---------------------------------------------------------------------------
# curated_key(): a fingerprint of the curated data that curated + normalised
# data depends on: which tokens are kept, their tone labels, speakers and Hz
# values (`cols`). Columns added by a later Normalise run on the base data do
# not change it. Character values, so a factor column and a character column
# with the same labels give the same key.
# ---------------------------------------------------------------------------
curated_key <- function(d, cols) {
  cols <- intersect(cols, names(d))
  rlang::hash(lapply(d[cols], as.character))
}

# ---------------------------------------------------------------------------
# nows(): render inline children with NO whitespace between them.
# htmltools writes each child of a tag on its own line, and the browser
# renders that newline as a space. So
#   tags$li("In ", tags$span(class = "tab-chip", "Start"), ", upload ...")
# comes out as "In Start , upload ...", with a gap before the comma. Wrapping
# the run in nows() concatenates the rendered HTML directly, so punctuation
# sits flush against the preceding chip / code / bold span:
#   tags$li(nows("In ", tags$span(class = "tab-chip", "Start"), ", upload ..."))
# Only needed where a tag is followed by punctuation; ordinary prose is fine.
# ---------------------------------------------------------------------------
nows <- function(...) {
  parts <- lapply(list(...), function(x) paste0(as.character(x), collapse = ""))
  htmltools::HTML(paste0(unlist(parts), collapse = ""))
}

# ---------------------------------------------------------------------------
# Bulk-discard offer.
# When a corpus is large but only a small share of its tokens is flagged,
# repairing every flagged token one by one is rarely worth the time; the
# F0 Correction tab's "Discard all flagged tokens" + review loop is the
# faster route. The Inspect summary and the F0 Correction flagged-CSV
# loader both call offer_bulk_triage() to decide when to surface that
# suggestion, so the two tabs stay in sync on the thresholds.
# ---------------------------------------------------------------------------
TRIAGE_OFFER_MIN_TOKENS       <- 1000
TRIAGE_OFFER_MAX_FLAGGED_PROP <- 0.15
offer_bulk_triage <- function(n_tokens, n_flagged) {
  isTRUE(n_tokens >= TRIAGE_OFFER_MIN_TOKENS) &&
    isTRUE(n_flagged > 0) &&
    isTRUE(n_flagged / n_tokens <= TRIAGE_OFFER_MAX_FLAGGED_PROP)
}

# An item column named char (one character, the word, as in the sample
# data) counts too, as on the Curate tab.
var_patterns <- list(
  token    = c("^token$", "^token", "^filename", "^basename", "^item$", "^segment", "^id$"),
  f0       = c("^f0_st$", "^f0_zscore$", "^f0_lz$", "^f0_norm", "^f0_hz$", "^f0$", "^f0_", "^pitch"),
  time     = c("^time$", "^time", "^t$", "^timepoint", "^measurement"),
  speaker  = c("^speaker$", "^speaker", "^spk", "^subject", "^subj"),
  tone     = c("^tone$", "^tone", "^category", "^tonecat", "^label"),
  item     = c("^item$", "^word", "^syllable", "^syl", "^char$"),
  duration = c("^duration$", "^dur")
)

# Normalise a join key so that e.g. "S01_T1.wav" and "s01_t1" match: optionally
# strip a file extension, then lowercase and trim. Used by the metadata joins
# in both the F0 Extraction tab and the Start tab.
make_token_key <- function(x, strip_ext = TRUE) {
  k <- as.character(x)
  if (isTRUE(strip_ext)) k <- tools::file_path_sans_ext(k)
  tolower(trimws(k))
}

# ---------------------------------------------------------------------------
# Shortest audio duration (seconds) the pitch analyser can return a frame for.
# A pitch-floor autocorrelation window spans 3 periods of the floor, so a clip
# shorter than 3 / f0_min yields no f0 (and, being even shorter than the wider
# intensity window, no intensity either). Used to flag/skip too-short files in
# the F0 Processing Start preview and the wrassp extraction loop.
# ---------------------------------------------------------------------------
min_audio_dur <- function(f0_min = 75) {
  f0_min <- suppressWarnings(as.numeric(f0_min)[1])
  if (length(f0_min) == 0 || is.na(f0_min) || f0_min <= 0) f0_min <- 75
  3 / f0_min
}

# ---------------------------------------------------------------------------
# Landmark sets in a column-name vector. A "set" is a base name X for which
# both X_start and X_end exist (as written by the F0 Extraction landmark step,
# e.g. syllable_start / syllable_end). X_i (segment index) is optional. Returns
# a named list base -> list(start, end, idx, has_i). Used by the Visualise tab
# to offer landmark-based time alignment.
# ---------------------------------------------------------------------------
landmark_sets <- function(vars) {
  out <- list()
  for (s in grep("_start$", vars, value = TRUE)) {
    base <- sub("_start$", "", s)
    e <- paste0(base, "_end")
    if (nzchar(base) && e %in% vars) {
      out[[base]] <- list(start = s, end = e,
                          idx = paste0(base, "_i"),
                          has_i = paste0(base, "_i") %in% vars)
    }
  }
  out
}

# First column name matching a token-like pattern, or NULL if none. Used to
# connect points into per-token contour lines when aligning by landmarks.
# A normalised time axis (token_t01, <tier>_t01, <tier>_tseq,
# <tier>_tbound) is never the token, though token_t01 starts with "token".
vis_token_col <- function(vars) {
  vars <- vars[!grepl("_(t01|tseq|tbound)$", vars)]
  for (pat in var_patterns$token) {
    m <- grep(pat, vars, ignore.case = TRUE, value = TRUE)
    if (length(m)) return(m[1])
  }
  NULL
}

# Smart default for a model's Time variable: prefer a landmark in-sequence
# column when one exists, so multisyllabic data lands on the
# syllable-aligned axis automatically; otherwise fall back to the usual time
# guess. `prefer` sets which comes first: "tseq" (Model and GCA, the
# default) tries every <tier>_tseq, then every <tier>_tbound; "tbound" (the
# GAMM tab) the other way round, since on <tier>_tbound the gap at a
# boundary is kept, so one smooth can follow an f0 jump there. A <tier>_t01
# of a tier with several parts per token restarts at 0 in every part, so it
# is never the default for a whole-word model; it suits syllables modelled
# one by one, each its own token.
# With the data `d` (and its token column), an in-sequence axis
# (<tier>_tseq or <tier>_tbound, held in `stacked` below) is preferred only
# when some token has more than one part (t01_parts()). A tier with one part
# per token (a rhyme or vowel tier) gives the same values in <tier>_tseq,
# <tier>_tbound and <tier>_t01, so its <tier>_t01, a 0-1 axis by name, is
# picked instead. An in-sequence column of `d` with no value at all is passed
# over first: normalise_time_landmarks() leaves <tier>_tbound NA for a token
# whose time is not on the TextGrid's clock, so the column is all NA when no
# token is. When only some tokens are off the clock, <tier>_tbound is NA in
# those tokens while its <tier>_tseq twin (same tier) has values there, so
# a model on <tier>_tbound would fit fewer tokens than one on <tier>_tseq.
# So with `d` and its token column, a <tier>_tbound is kept only when it has
# a value in every token where its <tier>_tseq has one; otherwise it is
# passed over, in either order, and <tier>_tseq is used. A <tier>_tbound
# with no <tier>_tseq twin is kept as before. Other NA parts (the set's
# columns or the token are missing) count as several, as without `d`.
guess_time_var <- function(vars, fallback_idx = 1, d = NULL, token = NULL,
                           prefer = c("tseq", "tbound")) {
  prefer <- match.arg(prefer)
  ends <- c("_tseq$", "_tbound$")
  if (prefer == "tbound") ends <- rev(ends)
  stacked <- unlist(lapply(ends, grep, vars, value = TRUE))
  if (!is.null(d) && length(stacked)) {
    fin <- function(x) {
      if (is.factor(x)) x <- as.character(x)
      is.finite(suppressWarnings(as.numeric(x)))
    }
    filled <- vapply(stacked, function(v) {
      x <- d[[v]]
      if (is.null(x)) return(TRUE)
      any(fin(x))
    }, logical(1))
    stacked <- stacked[filled]
    if (is.character(token) && length(token) == 1 && !is.na(token) &&
        token %in% names(d)) {
      tk <- as.character(d[[token]])
      covers <- vapply(stacked, function(v) {
        twin <- sub("_tbound$", "_tseq", v)
        if (identical(twin, v) || !twin %in% vars || is.null(d[[v]]) ||
            is.null(d[[twin]])) return(TRUE)
        has_seq <- tapply(fin(d[[twin]]), tk, any)
        has_bnd <- tapply(fin(d[[v]]), tk, any)
        !any(has_seq & !has_bnd, na.rm = TRUE)
      }, logical(1))
      stacked <- stacked[covers]
    }
    one <- vapply(stacked, function(v) identical(t01_parts(d, v, token), 1L),
                  logical(1))
    if (any(!one)) return(stacked[!one][1])
    t01 <- intersect(sub("_(tseq|tbound)$", "_t01", stacked), vars)
    if (length(t01)) return(t01[1])
    return(guess_var(vars, var_patterns$time, fallback_idx))
  }
  if (length(stacked)) return(stacked[1])
  guess_var(vars, var_patterns$time, fallback_idx)
}

# ---------------------------------------------------------------------------
# Pretty y-axis label for an f0 column. Maps the column *name* to a typeset
# label with a subscript zero (f0 -> f₀):
#   *_hz / raw f0 -> "f₀ (Hz)"        *_st / semitone -> "f₀ (semitone)"
#   *_zscore, *_lz -> "normalised f₀"  other *_norm    -> "normalised f₀"
# Anything unrecognised falls back to the column name unchanged, so a custom
# column still gets a sensible axis title. Shared by the Visualise and Curate
# plots so both label the f0 axis consistently.
# ---------------------------------------------------------------------------
f0_axis_label <- function(col) {
  if (is.null(col) || !nzchar(col)) return("f₀")
  c0 <- tolower(col)
  if (grepl("zscore|z[._-]?score|_lz$", c0)) return("normalised f₀")
  if (grepl("semitone|_st$|_st[._]", c0))  return("f₀ (st)")
  if (grepl("hz", c0))                     return("f₀ (Hz)")
  if (grepl("norm", c0))                   return("normalised f₀")
  if (grepl("^f_?0$|^pitch", c0))          return("f₀ (Hz)")
  col
}

# ---------------------------------------------------------------------------
# Foldable guide box. Wraps a tab's explanatory guide in a native
# <details>/<summary> element so the (often long) guide can be collapsed to
# free up room for plots and output. Open by default. The visual styling
# lives in ui.R (selector `details.guide-box`).
#   guide_box("Inspect guide", tags$ul(...), tags$p(...))
# ---------------------------------------------------------------------------
guide_box <- function(title, ..., open = TRUE) {
  tags$details(
    class = "guide-box",
    open  = if (isTRUE(open)) NA else NULL,
    tags$summary(class = "guide-summary", style = "font-weight: 700;", title),
    tags$div(class = "guide-body", ...)
  )
}

# ---------------------------------------------------------------------------
# tab_link(): a link in running text to another F0 Analysis tab, such as
# "Inspect" or "Model: GCA". `tab` must be the tab's tabPanel title. It
# reuses the About cards' about_nav_target observer (server.R), and scrolls
# to the top first: switching tabs keeps the scroll position, so a link far
# down a page would land mid-way down the next one. No wrap, so
# "Model: GAMM" stays on one line.
# ---------------------------------------------------------------------------
tab_link <- function(tab, label = tab) {
  tags$a(href = "#", style = "color: #2c5f4f; font-weight: 600; white-space: nowrap;",
         onclick = sprintf(paste0("window.scrollTo(0, 0); Shiny.setInputValue('about_nav_target', ",
                                  "'F0 Analysis|%s', {priority: 'event'}); return false;"), tab),
         label)
}

# ---------------------------------------------------------------------------
# "What each tab does" on the two Start pages: F0 Analysis Start
# (ui/start_ui.R) and F0 Processing Start (ui/fp_start_ui.R). Both build
# their list with these two helpers, so the lists cannot drift apart.
# tab_item(): one row. The tab's icon (`ic`, a Font Awesome name for
# shiny::icon(), as in the rest of the app) sits on a pale circle, then the
# tab's name and, in `...`, what the tab does: text and inline tags such as
# tags$code(), joined with no whitespace between them (as nows()), so no
# stray space comes before punctuation; the text is escaped. `stage`
# colours the circle and the name by the stage of the work, from the app's
# theme colours: data (blue), prep(are) (mint), expl(ore) (yellow), model
# (pink), sum(marise) (orange). The name takes the stage's dark shade.
#   tab_list(tab_item("folder-open", "Start", "data", "Upload your data."))
# tab_list(): the rows in a <ul class="st-tabs">, after the style they need.
# ---------------------------------------------------------------------------
tab_item <- function(ic, name, stage = c("data", "prep", "expl", "model", "sum"), ...) {
  stage <- match.arg(stage)
  desc <- lapply(list(...), function(x) {
    if (is.null(x)) return("")
    if (is.character(x) && !inherits(x, "html")) return(htmltools::htmlEscape(paste(x, collapse = "")))
    paste(as.character(x), collapse = "")
  })
  tags$li(class = paste0("st-tab-", stage),
          tags$span(class = "st-tab-ico", icon(ic)),
          tags$span(tags$strong(name), " ", HTML(paste0(unlist(desc), collapse = ""))))
}
tab_list <- function(...) {
  tagList(
    tags$style(HTML(paste(
      "ul.st-tabs{list-style:none;padding:0;margin:0 0 12px;}",
      "ul.st-tabs>li{display:flex;align-items:flex-start;gap:10px;padding:3px 0;}",
      "ul.st-tabs .st-tab-ico{flex:none;width:26px;height:26px;border-radius:50%;font-size:0.74rem;",
      "display:inline-flex;align-items:center;justify-content:center;}",
      ".st-tab-data .st-tab-ico{background:#e3f4f8;color:#24707f;}.st-tab-data strong{color:#24707f;}",
      ".st-tab-prep .st-tab-ico{background:#e3f3ec;color:#2c5f4f;}.st-tab-prep strong{color:#2c5f4f;}",
      ".st-tab-expl .st-tab-ico{background:#fff3d1;color:#7a5a00;}.st-tab-expl strong{color:#7a5a00;}",
      ".st-tab-model .st-tab-ico{background:#fde6e7;color:#9e3c43;}.st-tab-model strong{color:#9e3c43;}",
      ".st-tab-sum .st-tab-ico{background:#ffe6dd;color:#a83a17;}.st-tab-sum strong{color:#a83a17;}"))),
    tags$ul(class = "st-tabs", ...)
  )
}

# ---------------------------------------------------------------------------
# edge_f0_line(): the amber notice at the top of the Model, GCA, GAMM and
# Summarise tabs (F4, D12). The fits rescale each token's time from its
# first f0 (0) to its last (1) (resolve_time_norm(f0 =)), so rows without f0
# at a token's edges move nothing. Only a time column the fits use as it is
# (already on 0-1, by its name or its values: the fits' own decision) can
# leave f0 short of 0 or 1: time_prop over a region whose end points have
# no f0, a 0-1 column made by an older version or from another f0 column,
# or a subset taken after the column was made.
# A <set>_t01 (not token_t01) runs from 0 to 1 within each part of the set,
# so it is judged per part (token x <set>_i, or x <set>_start and
# <set>_end); any other column per token. The notice counts the tokens or
# parts whose f0 misses 0 or 1, and its advice keeps the same unit: make
# the same column again in Normalise (so a per-syllable analysis stays per
# syllable), or, for time_prop and other columns, use the real time column
# or token_t01; from an f0 column in Hz, as Normalise needs. What removing
# the rows without f0 does is said for this column: nothing for a 0-1 name,
# and for a column taken as 0-1 by its values, the rescale when the rows
# with f0 alone no longer look like 0-1 per token. The text says "the app",
# not "the fits": Summarise averages contours and fits nothing.
# NULL when none miss, or the columns cannot be read.
# ---------------------------------------------------------------------------
edge_f0_line <- function(d, token, f0, time) {
  one <- function(x) is.character(x) && length(x) == 1 && !is.na(x) && nzchar(x)
  if (is.null(d) || !one(token) || !one(f0) || !one(time) ||
      !all(c(token, f0, time) %in% names(d))) return(NULL)
  if (!isTRUE(tryCatch(time_already_normalised(d[[time]], d[[token]], name = time),
                       error = function(e) FALSE))) return(NULL)
  num <- function(x) {
    if (is.factor(x)) x <- as.character(x)
    suppressWarnings(as.numeric(x))
  }
  tm <- num(d[[time]])
  x  <- num(d[[f0]])
  # Has f0 (D3): above 0 in an Hz column, any number in another column
  hz <- f0 %in% hz_f0_columns(d[f0])
  ok <- is.finite(tm) & is.finite(x) & (!hz | x > 0) & !is.na(d[[token]])
  set  <- if (grepl("_t01$", time) && !identical(time, "token_t01")) sub("_t01$", "", time)
  part <- NULL
  if (!is.null(set)) {
    ic <- paste0(set, "_i"); sc <- paste0(set, "_start"); ec <- paste0(set, "_end")
    if (ic %in% names(d)) {
      part <- as.character(d[[ic]])
    } else if (all(c(sc, ec) %in% names(d))) {
      st <- num(d[[sc]]); en <- num(d[[ec]])
      part <- ifelse(is.finite(st) & is.finite(en), paste(st, en), NA_character_)
    }
    if (!is.null(part)) ok <- ok & !is.na(part)
  }
  if (!any(ok)) return(NULL)
  tok <- match(d[[token]][ok], unique(d[[token]][ok]))
  key <- if (is.null(part)) tok else paste(tok, part[ok], sep = "\r")
  key <- match(key, unique(key))
  lo  <- tapply(tm[ok], key, min)
  hi  <- tapply(tm[ok], key, max)
  n_unit <- length(lo)
  n_edge <- sum(lo > 1e-8 | hi < 1 - 1e-8)
  if (n_edge == 0) return(NULL)
  big <- function(n) format(n, big.mark = ",")
  # "in 3 of 8 tokens", "in both tokens", "in all 1,853 tokens"
  count_in <- function(noun) {
    if (n_edge < n_unit) sprintf("in %s of %s %s the f0 does", big(n_edge), big(n_unit), noun)
    else if (n_unit == 2) sprintf("in both %s the f0 does", noun)
    else sprintf("in all %s %s the f0 does", big(n_unit), noun)
  }
  who <- if (!is.null(part)) {
           if (n_unit == 1) sprintf("the f0 of its one <code>%s</code> part does", set)
           else count_in(sprintf("<code>%s</code> parts", set))
         } else if (n_unit == 1) "the token&rsquo;s f0 does"
         else count_in("tokens")
  # Normalise builds the axes from an f0 column in Hz, and refuses a
  # normalised one (f0_st, f0_lz, ...).
  from_f0 <- if (hz) "from the same f0 variable"
             else sprintf("from the f0 (Hz) variable that <code>%s</code> was made from", f0)
  to_token <- sprintf(paste("To run each token from its first f0 (0) to its last (1), choose the",
                            "real time variable, which the app rescales that way, or make",
                            "<code>token_t01</code> in <strong>Normalise</strong> %s."), from_f0)
  advice <- if (identical(time, "token_t01")) {
    sprintf(paste("Make <code>token_t01</code> again in <strong>Normalise</strong> with",
                  "<em>Whole token (0&ndash;1)</em> %s: it then runs each token from its first",
                  "f0 (0) to its last (1). Or choose the real time variable, which the app",
                  "rescales that way."), from_f0)
  } else if (!is.null(set)) {
    sprintf(paste("Make <code>%s</code> again in <strong>Normalise</strong> (by the",
                  "<code>%s</code> tier) %s: it then runs each part from its first f0 (0)",
                  "to its last (1)."), time, set, from_f0)
  } else if (identical(time, "time_prop")) {
    paste("<code>time_prop</code> runs over the frames of the extracted region, so its",
          "0 and 1 are the region&rsquo;s first and last frames, which can have no f0.",
          to_token)
  } else to_token
  # A <tier>_t01, token_t01 or time_prop is taken as 0-1 by its name, with
  # or without the rows without f0. Any other column only by its values
  # (time_already_normalised()), and with those rows gone it may no longer
  # look like 0-1 per token: the app then rescales it instead, and the
  # notice goes. Say which, for this column.
  by_name <- grepl("_t01$", time) || identical(time, "time_prop")
  has_f0  <- is.finite(x) & (!hz | x > 0)
  stays <- by_name || isTRUE(tryCatch(
    time_already_normalised(d[[time]][has_f0], d[[token]][has_f0], name = time),
    error = function(e) FALSE))
  removal <- if (stays) "Removing rows on the Start page does not change this. "
             else paste("With the rows without f0 removed on the Start page, the column no",
                        "longer looks like 0&ndash;1 per token, so the app rescales each token",
                        "from its first f0 to its last instead. ")
  tags$div(
    style = paste("background-color:#fff8e1; border-left:4px solid #e0a800;",
                  "padding:10px 14px; margin:8px 0; border-radius:4px;",
                  "color:#7a5d00; font-size:0.9rem;"),
    tags$span(style = "color:#e0a800;", icon("lightbulb")),
    HTML(sprintf(paste(
      " <code>%s</code> is already on 0&ndash;1 and is used as it is, but %s not",
      "reach 0 or 1 on it (f0 variable <code>%s</code>). %s%s"), time, who, f0, removal, advice)))
}

# ---------------------------------------------------------------------------
# t01_parts(): for a <set>_t01, <set>_tseq or <set>_tbound time column (not
# token_t01), the most parts of the set that one token has among its rows
# with a value on the column: 1 for a word, rhyme or vowel tier, 2 or more
# for a syllable tier of longer words. NA when `time` is not such a column or
# the set's columns are missing. A <set>_t01, <set>_tseq or <set>_tbound with
# one part per token is a whole-token axis, like token_t01 (Model, GCA and
# GAMM notes, and guess_time_var()).
# ---------------------------------------------------------------------------
t01_parts <- function(d, time, token) {
  if (is.null(d) || !is.character(time) || length(time) != 1 || is.na(time) ||
      !grepl("_(t01|tseq|tbound)$", time) || identical(time, "token_t01") ||
      !is.character(token) || length(token) != 1 || is.na(token) ||
      !all(c(time, token) %in% names(d))) return(NA_integer_)
  set <- sub("_(t01|tseq|tbound)$", "", time)
  ic <- paste0(set, "_i"); sc <- paste0(set, "_start"); ec <- paste0(set, "_end")
  part <- if (ic %in% names(d)) as.character(d[[ic]])
          else if (all(c(sc, ec) %in% names(d)))
            ifelse(is.na(d[[sc]]) | is.na(d[[ec]]), NA_character_, paste(d[[sc]], d[[ec]]))
          else return(NA_integer_)
  tv <- d[[time]]
  if (is.factor(tv)) tv <- as.character(tv)
  ok <- is.finite(suppressWarnings(as.numeric(tv))) & !is.na(part) & !is.na(d[[token]])
  if (!any(ok)) return(NA_integer_)
  tk  <- match(d[[token]][ok], unique(d[[token]][ok]))
  one <- !duplicated(paste(tk, part[ok], sep = "\r"))
  as.integer(max(tabulate(tk[one])))
}

# ---------------------------------------------------------------------------
# set_unit_word(): the noun for one part of a landmark set in the texts: the
# set's own name when it names a unit ("syllable"), else "<set> part"
# ("tier1 part", "syllable_2 part").
# ---------------------------------------------------------------------------
set_unit_word <- function(set) {
  units <- c("syllable", "word", "rhyme", "rime", "vowel", "nucleus", "mora", "foot",
             "phrase", "segment", "phone", "onset", "coda", "tone", "interval")
  if (tolower(set) %in% units) set else paste(set, "part")
}
# The plural of set_unit_word()'s unit: nuclei and feet, else an "s"
set_unit_plural <- function(u) {
  irr <- c(nucleus = "nuclei", foot = "feet")
  if (tolower(u) %in% names(irr)) irr[[tolower(u)]] else paste0(u, "s")
}
# The unit that holds the parts in the notes' words: a word, or an
# utterance when the parts are themselves words or phrases
set_unit_whole <- function(u) if (tolower(u) %in% c("word", "phrase")) "utterance" else "word"
# The parts of a time in sequence (<set>_tseq or <set>_tbound), in the words
# of set_unit_word(); "segment" for any other time
seg_unit_word <- function(time) {
  if (!is.character(time) || length(time) != 1L || is.na(time) ||
      !grepl("_(tseq|tbound)$", time)) return("segment")
  set_unit_word(sub("_(tseq|tbound)$", "", time))
}

# ---------------------------------------------------------------------------
# t01_word_labels(): on a <set>_t01, each part of each word with its tone:
# the part's most frequent non-empty tone on rows with a time (so a stray
# row at an edge does not count), as compute_mean_contour() takes a token's
# tone. The words:
# * every token ends in "_<i>" (as <set>_position does, with <set>_i as an
#   integer, so "01" matches "_1"): the word is the token without it;
# * some token holds two or more parts: the tokens are whole words;
# * otherwise each token is one part, named in a way that does not say its
#   word (as syl001 or w01-1): NULL, since the words cannot be told.
# A word's parts are counted over all its rows with a part number, so a part
# with no f0 (no time) or no tone still counts. With words from "_<i>", a
# word whose only part is not part 1 has more than one. Rows with a blank
# token are left out.
# list(lab, word, n: the number of parts of the part's word), or NULL.
# ---------------------------------------------------------------------------
t01_word_labels <- function(d, time, token, tone) {
  if (is.null(d) || !is.character(time) || length(time) != 1 || is.na(time) ||
      !grepl("_t01$", time) || identical(time, "token_t01") ||
      !is.character(token) || length(token) != 1 || !is.character(tone) ||
      length(tone) != 1 || !all(c(time, token, tone) %in% names(d))) return(NULL)
  ic <- paste0(sub("_t01$", "", time), "_i")
  if (!ic %in% names(d)) return(NULL)
  i  <- as.character(d[[ic]]); tk <- as.character(d[[token]]); tn <- as.character(d[[tone]])
  tm <- suppressWarnings(as.numeric(d[[time]]))
  has <- !is.na(i) & nzchar(trimws(i)) & !is.na(tk) & nzchar(trimws(tk))
  if (!any(has)) return(NULL)
  i <- i[has]; tk <- tk[has]; tn <- tn[has]; tm <- tm[has]
  ii <- suppressWarnings(as.integer(i))
  i  <- ifelse(is.na(ii), trimws(i), as.character(ii))
  end <- paste0("_", i)
  from_end <- all(endsWith(tk, end))
  if (from_end) {
    word <- substr(tk, 1, nchar(tk) - nchar(end))
  } else {
    if (all(tapply(i, tk, function(x) length(unique(x)) == 1))) return(NULL)
    word <- tk
  }
  words <- unique(word)
  n_of  <- vapply(split(i, factor(word, levels = words)), function(x) {
    top <- if (from_end) suppressWarnings(max(as.integer(x), na.rm = TRUE)) else NA
    max(length(unique(x)), if (is.finite(top)) top else 0L)
  }, 0)
  ok <- !is.na(tn) & nzchar(trimws(tn)) & is.finite(tm)
  if (!any(ok)) return(NULL)
  part <- paste(word, i, sep = "\r")[ok]
  lab  <- vapply(split(tn[ok], factor(part, levels = unique(part))), function(x) {
    u <- unique(x); u[which.max(tabulate(match(x, u)))]
  }, "")
  pw <- word[ok][match(names(lab), part)]
  list(lab = unname(lab), word = pw, n = unname(n_of[match(pw, words)]))
}

# ---------------------------------------------------------------------------
# t01_word_tone(): TRUE when the tone is the same on every part of each word
# of two or more parts, as a word's own label (T1T4) is: each tone's contour
# then pools the syllables of its words. A label that one-part words
# (monosyllables) also carry, as T1 on both syllables of a reduplicated
# word, is a syllable's tone, so TRUE needs at least one label that only
# words of two or more parts carry. Works with whole words as tokens and
# with one token per part.
# ---------------------------------------------------------------------------
t01_word_tone <- function(d, time, token, tone) {
  w <- t01_word_labels(d, time, token, tone)
  if (is.null(w)) return(FALSE)
  multi <- w$n >= 2
  if (!any(multi)) return(FALSE)
  same <- tapply(w$lab[multi], w$word[multi], function(x) length(unique(x)) == 1)
  all(same) && length(setdiff(w$lab[multi], w$lab[!multi])) > 0
}

# ---------------------------------------------------------------------------
# t01_pooled(): why mean contours on a <set>_t01 would pool the parts of a
# word, or NULL (Summarise's own means, compute_mean_contour()). "token":
# the tokens hold two or more parts (whole words), counted by t01_parts();
# a token has one tone, so its parts are mixed whatever the tone. "tone":
# one token per part, but the tone is a word's own label (t01_word_tone()).
# Summarise warns and stops on both.
# t01_fit_pooled(): the same for a GCA or GAMM fit, which fits one curve per
# tone, so only the tone counts: "tone" or NULL. The tabs mark their
# predictions with it (attr "pooled"), and Summarise refuses those.
# ---------------------------------------------------------------------------
t01_pooled <- function(d, time, token, tone) {
  if (is.null(d) || !is.character(time) || length(time) != 1 || is.na(time) ||
      !grepl("_t01$", time) || identical(time, "token_t01") || !is.character(token) ||
      length(token) != 1 || !token %in% names(d)) return(NULL)
  if (isTRUE(t01_parts(d, time, token) >= 2L)) return("token")
  if (isTRUE(t01_word_tone(d, time, token, tone))) return("tone")
  NULL
}
# fit_unit_per_token(): TRUE when a GCA or GAMM fit puts each token of
# `token` on 0 to 1 of its own on `time`. A fit rescales each token from its
# first f0 to its last, unless the column is sequential (GAMM keeps a
# <set>_tseq or <set>_tbound in sequence: `sequential`) or already on 0-1 by
# its name or values (time_already_normalised(), as the fits decide it). A
# column used as it is puts each token on 0-1 only when each token spans it
# (as in a token_t01 made with one token per syllable); on time_prop, or a
# token_t01 of whole words, a syllable token covers only its part of the
# word. `later`: the rows of a word's second or later syllable, which only
# words of two or more syllables have. Their tokens decide when there are
# any, so that monosyllables (which span the axis either way) do not hide
# the syllables of longer words: nine in ten must span 0.9.
fit_unit_per_token <- function(d, time, token, sequential = FALSE, later = NULL) {
  if (isTRUE(sequential) || !is.data.frame(d) || !is.character(time) || length(time) != 1 ||
      is.na(time) || !is.character(token) || length(token) != 1 || is.na(token) ||
      !all(c(time, token) %in% names(d))) return(FALSE)
  tv <- suppressWarnings(as.numeric(as.character(d[[time]])))
  ok <- is.finite(tv) & !is.na(d[[token]])
  if (!any(ok)) return(FALSE)
  as_is <- isTRUE(tryCatch(time_already_normalised(tv[ok], d[[token]][ok], name = time),
                           error = function(e) FALSE))
  if (!as_is) return(TRUE)
  if (length(later) == nrow(d)) {
    l <- ok & !is.na(later) & later
    if (any(l)) ok <- l
  }
  spans <- tapply(tv[ok], as.character(d[[token]][ok]), function(x) max(x) - min(x))
  isTRUE(mean(spans >= 0.9, na.rm = TRUE) >= 0.9)
}

# later_part_rows(): the rows of a set's second or later part (<set>_i of 2
# or more), for fit_unit_per_token(); NULL without <set>_i.
later_part_rows <- function(d, set) {
  ic <- paste0(set, "_i")
  if (!ic %in% names(d)) return(NULL)
  i <- suppressWarnings(as.integer(trimws(as.character(d[[ic]]))))
  !is.na(i) & i >= 2L
}

# landmark_t01(): TRUE for the <set>_t01 of a set whose parts are numbered
# in the data (<set>_i), as the checks on the tone need: not token_t01, a
# column only named so, or a set with only <set>_start and <set>_end (as a
# vowel tier normalised on its own). Those are judged as any other 0-1
# column (fit_t01_col()).
landmark_t01 <- function(d, time) {
  if (!is.data.frame(d) || !is.character(time) || length(time) != 1 || is.na(time) ||
      !grepl("_t01$", time) || identical(time, "token_t01")) return(FALSE)
  paste0(sub("_t01$", "", time), "_i") %in% names(d)
}

# A fit gives each token its own 0 to 1 on more axes than <set>_t01
# (fit_unit_per_token()). With one part of a set per token, as with
# <set>_position, its curves then pool the syllables of a word as on
# <set>_t01. fit_t01_col(): the column to check the tone on as if the fit
# were on it: `time` itself when the <set>_t01 of a landmark set
# (landmark_t01()); else, when the fit puts each token on 0-1, the set's
# <set>_t01 when each token is one part of the set. The set comes from a
# <set>_position token, else from a <set>_tseq or <set>_tbound time (another
# tier's sequence, as word_tseq with syllable tokens, still puts each
# syllable on 0-1). NULL otherwise.
fit_t01_col <- function(d, time, token, sequential = FALSE) {
  if (!is.data.frame(d) || !is.character(time) || length(time) != 1 || is.na(time))
    return(NULL)
  if (landmark_t01(d, time)) return(time)
  sets <- c(if (is.character(token) && length(token) == 1 && !is.na(token) &&
                grepl("_position$", token)) sub("_position$", "", token),
            if (grepl("_(tseq|tbound)$", time)) sub("_(tseq|tbound)$", "", time))
  for (set in unique(sets)) {
    t01 <- paste0(set, "_t01")
    if (t01 %in% names(d) && identical(t01_parts(d, t01, token), 1L) &&
        fit_unit_per_token(d, time, token, sequential, later_part_rows(d, set))) return(t01)
  }
  NULL
}
t01_fit_pooled <- function(d, time, token, tone, sequential = FALSE) {
  t01 <- fit_t01_col(d, time, token, sequential)
  if (!is.null(t01) && isTRUE(t01_word_tone(d, t01, token, tone))) "tone" else NULL
}

# ---------------------------------------------------------------------------
# Word tones, for Summarise's view of syllables in sequence.
#
# word_tone_labels(): TRUE when the labels of `tone` are a word tone and the
# syllable's place in the word, as Normalise makes them in <set>_tone
# (T1T4_1, T1T4_2). Every row with a tone must end in "_" and a number, and
# for some <set>_i column that number must be the row's segment number on
# every such row; zero-padded numbers ("01") count as numbers. Some word
# tone must also have two or more places, so a file of one-syllable words
# stays as it is. Labels that only look alike, such as tone_1 to tone_4 for
# four tones, do not follow a <set>_i and stay as they are too.
# With `token`, each token must also hold one place, so that it is one
# syllable (<set>_position): a whole word as a token holds T1T4_1 and
# T1T4_2, and its contour, or curve, is then the whole word's. A stray row
# with another word tone's label at the same place does not count.
word_tone_labels <- function(d, tone, token = NULL) {
  if (!is.data.frame(d) || !is.character(tone) || length(tone) != 1 ||
      is.na(tone) || !tone %in% names(d)) return(FALSE)
  lab <- trimws(as.character(d[[tone]]))
  has <- !is.na(lab) & nzchar(lab)
  if (!any(has) || !all(grepl("_[0-9]+$", lab[has]))) return(FALSE)
  part <- suppressWarnings(as.integer(sub("^.*_", "", lab[has])))
  word <- sub("_[0-9]+$", "", lab[has])
  if (!any(tapply(part, word, function(p) length(unique(p)) >= 2))) return(FALSE)
  if (!is.null(token) && !tokens_one_place(d, token, tone)) return(FALSE)
  !is.null(word_tone_set(d, tone))
}

# word_tone_sets(): every set whose <set>_i column gives the place number
# of every label of `tone` (as word_tone_labels() asks). Tiers with the same
# intervals (a tone tier aligned with the syllable tier) all count.
# word_tone_set(): one of them, or NULL: the tone column's own set
# (<set>_tone), else one Normalise has split by (<set>_t01 in the data),
# else the first.
word_tone_sets <- function(d, tone) {
  if (!is.data.frame(d) || !is.character(tone) || length(tone) != 1 ||
      is.na(tone) || !tone %in% names(d)) return(character(0))
  lab <- trimws(as.character(d[[tone]]))
  has <- !is.na(lab) & nzchar(lab)
  if (!any(has)) return(character(0))
  part <- suppressWarnings(as.integer(sub("^.*_", "", lab[has])))
  if (anyNA(part)) return(character(0))
  ics <- setdiff(grep("_i$", names(d), value = TRUE), tone)
  ok <- vapply(ics, function(ic) {
    i <- suppressWarnings(as.integer(trimws(as.character(d[[ic]][has]))))
    !anyNA(i) && all(i == part)
  }, TRUE)
  sub("_i$", "", ics[ok])
}
word_tone_set <- function(d, tone) {
  sets <- word_tone_sets(d, tone)
  if (!length(sets)) return(NULL)
  own <- sub("_tone$", "", tone)
  if (own %in% sets) return(own)
  split <- sets[paste0(sets, "_t01") %in% names(d)]
  if (length(split)) split[1] else sets[1]
}

# trim_word_labels(): word-tone labels without spaces around them, and a
# blank label as NA, so that labels that differ only by spaces are one tone
# and a blank one is left out, as NA is (Summarise, before its mean
# contours, and its R code).
trim_word_labels <- function(x) {
  x <- trimws(as.character(x))
  x[!is.na(x) & !nzchar(x)] <- NA
  x
}

# fit_word_marks(): the marks a GCA or GAMM tab puts on its predictions for
# Summarise. "pooled": t01_fit_pooled() (`sequential`: the fit keeps a
# <set>_tseq or <set>_tbound in sequence, as GAMM does). "word_tones": the
# Tone gives each syllable's place in its word (word_tone_labels()), and
# each label's curve is one syllable on 0 to 1. On the labels' own
# <set>_t01 it is, whatever the token. Elsewhere each token must hold one
# syllable, and the fit must put each token on 0-1 (fit_unit_per_token()):
# it does on a vowel tier's <vowel>_t01, but on time_prop, or a word tier's
# <word>_t01, a syllable's curve covers only part of the axis. "word_labels" and "word_col": the data's labels and
# their column, so that Summarise marks a syllable with no curve "?", and
# its R code does the same. "word_spans": the same labels on any other time
# (whole words as tokens on <set>_tseq, <set>_tbound, token_t01 or their
# own time), where each label's rows fill only its syllable's stretch of
# the axis; the plots draw each curve only there (cut_word_spans()). Not on
# another tier's <tier>_t01 with two or more of its parts per token (whole
# words on vowel_t01), where each part has 0 to 1 of its own, nor where the
# fit's time_coverage has every label over the whole axis.
fit_word_marks <- function(pdat, d, time, token, tone, sequential = FALSE) {
  if (is.null(pdat)) return(pdat)
  attr(pdat, "pooled") <- t01_fit_pooled(d, time, token, tone, sequential)
  attr(pdat, "time_col") <- time   # Summarise names the parts by it (seg_unit_word())
  # The labels' own <set>_t01, whatever the token; else (another tier's
  # <tier>_t01 too, as a vowel tier inside the syllables) one syllable per
  # token, each put on 0-1. On another tier's <tier>_t01 each token must
  # also hold one part of it: a syllable of two phones on a phone_t01 lays
  # them over each other, as Summarise's own means refuse (t01_pooled()).
  lm <- landmark_t01(d, time)
  word <- (lm && word_tone_labels(d, tone) &&
             sub("_t01$", "", time) %in% word_tone_sets(d, tone)) ||
          (word_tone_labels(d, tone, token) &&
           (!lm || identical(t01_parts(d, time, token), 1L)) && {
            lab <- trimws(as.character(d[[tone]]))
            pl  <- suppressWarnings(as.integer(sub("^.*_", "", lab)))
            fit_unit_per_token(d, time, token, sequential,
                               grepl("_[0-9]+$", lab) & !is.na(pl) & pl >= 2L)
          })
  attr(pdat, "word_tones") <- word
  attr(pdat, "word_spans") <- !word && word_tone_labels(d, tone) &&
    (!lm || identical(t01_parts(d, time, token), 1L)) && !covers_whole_axis(pdat)
  if (word || isTRUE(attr(pdat, "word_spans"))) {
    attr(pdat, "word_labels") <- unique(as.character(d[[tone]]))
    attr(pdat, "word_col") <- tone
  }
  pdat
}

# covers_whole_axis(): TRUE when the fit's time_coverage (attr of `pdat`)
# has every tone from the axis's first time to its last, to 5% of it, so
# that no curve stops short. FALSE without time_coverage.
covers_whole_axis <- function(pdat) {
  cov <- attr(pdat, "time_coverage")
  if (!is.data.frame(cov) || !nrow(cov) || !all(c("t_first", "t_last") %in% names(cov)))
    return(FALSE)
  lo <- min(cov$t_first, na.rm = TRUE); hi <- max(cov$t_last, na.rm = TRUE)
  if (!is.finite(lo) || !is.finite(hi) || hi <= lo) return(FALSE)
  all(cov$t_last - cov$t_first >= 0.95 * (hi - lo), na.rm = TRUE)
}

# cut_word_spans(): with "word_spans" (fit_word_marks()), each curve kept
# where its label's fitted rows are, from their first time to their last
# (the fit's time_coverage), to a grid step of slack, so that the curves of
# a word's syllables meet where their rows do; beyond that the curve is
# extrapolated. Its attributes are kept. As it is in every other case, and
# for a fit made by an earlier version (no time_coverage).
cut_word_spans <- function(pdat) {
  cov <- attr(pdat, "time_coverage")
  if (is.null(pdat) || !isTRUE(attr(pdat, "word_spans")) || !is.data.frame(cov) || !nrow(cov) ||
      !all(c("tone", "t_first", "t_last") %in% names(cov))) return(pdat)
  i    <- match(as.character(pdat$tone), as.character(cov$tone))
  grid <- sort(unique(pdat$time))
  tol  <- if (length(grid) > 1) max(diff(grid)) else 0
  keep <- is.na(i) | (pdat$time >= cov$t_first[i] - tol & pdat$time <= cov$t_last[i] + tol)
  out  <- pdat[keep, , drop = FALSE]
  rownames(out) <- NULL
  for (a in setdiff(names(attributes(pdat)), c("names", "row.names", "class")))
    attr(out, a) <- attr(pdat, a)
  out
}

# cut_fit_coverage(): each tone's curve of a GCA or GAMM fit from the first
# time of its fitted rows to the last (the fit's time_coverage), with f0 at
# those two times interpolated: past them the curve is extrapolated. Tones
# in the order of time_coverage; one with fewer than two rows or no span
# is left out. Only tone, time and f0_predicted are kept, with the
# attributes. As it is without time_coverage. Summarise's whole-contour
# reading uses it, and its R code does the same.
cut_fit_coverage <- function(pdat) {
  cov <- attr(pdat, "time_coverage")
  if (is.null(pdat) || !is.data.frame(cov) || !nrow(cov) ||
      !all(c("tone", "t_first", "t_last") %in% names(cov))) return(pdat)
  out <- do.call(rbind, lapply(seq_len(nrow(cov)), function(k) {
    td <- pdat[as.character(pdat$tone) == as.character(cov$tone[k]) &
                 is.finite(pdat$time) & is.finite(pdat$f0_predicted), , drop = FALSE]
    a <- cov$t_first[k]; b <- cov$t_last[k]
    if (nrow(td) < 2 || !is.finite(a) || !is.finite(b) || b <= a) return(NULL)
    t <- sort(unique(c(a, td$time[td$time > a & td$time < b], b)))
    data.frame(tone = as.character(cov$tone[k]), time = t,
               f0_predicted = stats::approx(td$time, td$f0_predicted, xout = t, ties = mean)$y,
               stringsAsFactors = FALSE)
  }))
  if (is.null(out)) out <- data.frame(tone = character(0), time = numeric(0),
                                      f0_predicted = numeric(0), stringsAsFactors = FALSE)
  for (a in setdiff(names(attributes(pdat)), c("names", "row.names", "class")))
    attr(out, a) <- attr(pdat, a)
  out
}

# span_labels_t01(): with "word_spans" (fit_word_marks()), each label's curve
# cut to its own rows (cut_fit_coverage()) and put on 0 to 1 of its own, so
# that Summarise reads each syllable's numeral as from a fit on <set>_t01.
# Only word-tone labels (T1T4_1) are kept. The result is marked
# "word_tones", on a "unit" axis of one segment, with a time_coverage of 0
# to 1 for each label. As it is without the mark or time_coverage.
span_labels_t01 <- function(pdat) {
  if (is.null(pdat) || !isTRUE(attr(pdat, "word_spans")) ||
      !is.data.frame(attr(pdat, "time_coverage"))) return(pdat)
  out <- cut_fit_coverage(pdat)
  out <- out[grepl("_[0-9]+$", trimws(out$tone)), , drop = FALSE]
  for (tn in unique(out$tone)) {
    k <- out$tone == tn
    out$time[k] <- (out$time[k] - min(out$time[k])) / (max(out$time[k]) - min(out$time[k]))
  }
  for (a in setdiff(names(attributes(pdat)), c("names", "row.names", "class")))
    attr(out, a) <- attr(pdat, a)
  attr(out, "word_spans") <- FALSE
  attr(out, "word_tones") <- TRUE
  attr(out, "time_axis")  <- "unit"
  attr(out, "n_segments") <- 1L
  tn <- unique(out$tone)
  attr(out, "time_coverage") <- data.frame(tone = tn, t_first = rep(0, length(tn)),
                                           t_last = rep(1, length(tn)),
                                           stringsAsFactors = FALSE)
  out
}

# span_bounds(): a word_spans fit's time_coverage with only word-tone labels
# (T1T4_1), and where two syllables of a word overlap, as on a time over
# the whole word such as token_t01 with syllables of different lengths,
# each cut at the middle of the overlap. Attr "overlap": TRUE when one was.
span_bounds <- function(cov) {
  lab <- trimws(as.character(cov$tone))
  cov <- cov[!is.na(lab) & grepl("_[0-9]+$", lab), , drop = FALSE]
  lab <- trimws(as.character(cov$tone))
  word  <- sub("_[0-9]+$", "", lab)
  place <- suppressWarnings(as.integer(sub("^.*_", "", lab)))
  cut <- FALSE
  for (w in unique(word)) {
    k <- which(word == w); k <- k[order(place[k])]
    for (j in seq_len(length(k) - 1L)) {
      a <- k[j]; b <- k[j + 1L]
      if (isTRUE(cov$t_last[a] > cov$t_first[b])) {
        cov$t_last[a] <- cov$t_first[b] <- (cov$t_last[a] + cov$t_first[b]) / 2
        cut <- TRUE
      }
    }
  }
  attr(cov, "overlap") <- cut
  cov
}

# join_word_spans(): with "word_spans", each word-tone label's curve cut to
# its own rows (cut_fit_coverage(), with span_bounds()) and named by its word
# tone (T1T4_1 and T1T4_2 as T1T4), so that the syllables of each word tone
# follow each other on the axis as one contour, for Summarise's
# whole-contour reading. Where two syllables meet, both rows are kept. A
# word tone with no curve for one of its syllables (among the fit's labels
# and the data's, attr "word_labels") is left out, since the rest of it
# would be read as the whole word: attr "words_left_out" names each, with
# the numbers of its syllables that have none. Attr "spans_overlap": TRUE
# when syllables were cut at the middle of an overlap. As
# cut_fit_coverage() gives it otherwise.
join_word_spans <- function(pdat) {
  spans <- isTRUE(attr(pdat, "word_spans"))
  cov <- attr(pdat, "time_coverage")
  if (!spans || !is.data.frame(cov) || !nrow(cov) ||
      !all(c("tone", "t_first", "t_last") %in% names(cov))) return(cut_fit_coverage(pdat))
  cov <- span_bounds(cov)
  overlap <- isTRUE(attr(cov, "overlap")); attr(cov, "overlap") <- NULL
  attr(pdat, "time_coverage") <- cov
  out <- cut_fit_coverage(pdat)
  if (is.null(out) || !nrow(out)) return(out)
  lab   <- trimws(as.character(out$tone))
  place <- suppressWarnings(as.integer(sub("^.*_", "", lab)))
  all_lab <- unique(c(lab, trimws(as.character(attr(pdat, "word_labels")))))
  all_lab <- all_lab[!is.na(all_lab) & grepl("_[0-9]+$", all_lab)]
  word  <- sub("_[0-9]+$", "", all_lab)
  part  <- suppressWarnings(as.integer(sub("^.*_", "", all_lab)))
  miss <- list()
  for (w in sort_tones(unique(word))) {
    need <- seq_len(max(part[word == w], na.rm = TRUE))
    gone <- need[!need %in% place[sub("_[0-9]+$", "", lab) == w]]
    if (length(gone)) miss[[w]] <- gone
  }
  at <- attributes(out)
  out$tone <- sub("_[0-9]+$", "", lab)
  out <- out[!out$tone %in% names(miss), , drop = FALSE]
  rownames(out) <- NULL
  for (a in setdiff(names(at), c("names", "row.names", "class"))) attr(out, a) <- at[[a]]
  attr(out, "words_left_out") <- if (length(miss)) miss
  attr(out, "spans_overlap") <- overlap
  out
}

# tokens_one_place(): TRUE when every token of `token` holds one place of
# the word-tone labels of `tone` (the number after the last "_"; rows with
# no label aside). FALSE without the token column.
tokens_one_place <- function(d, token, tone) {
  if (!is.character(token) || length(token) != 1 || is.na(token) || !token %in% names(d))
    return(FALSE)
  lab <- trimws(as.character(d[[tone]]))
  tok <- as.character(d[[token]])
  ok  <- !is.na(lab) & nzchar(lab) & !is.na(tok)
  if (!any(ok)) return(FALSE)
  place <- suppressWarnings(as.integer(sub("^.*_", "", lab[ok])))
  all(tapply(place, tok[ok], function(x) length(unique(x)) == 1L))
}

# split_word_tones(): each label (T1T4_2) with its word tone (T1T4) and its
# place in the word (2). A label with no "_<number>" at its end is a word
# tone of one syllable.
split_word_tones <- function(labels) {
  lab <- unique(as.character(labels))
  lab <- lab[!is.na(lab) & nzchar(trimws(lab))]
  num <- grepl("_[0-9]+$", trimws(lab))
  data.frame(tone = lab,
             word = ifelse(num, sub("_[0-9]+$", "", trimws(lab)), trimws(lab)),
             part = ifelse(num, suppressWarnings(as.integer(sub("^.*_", "", trimws(lab)))), 1L),
             stringsAsFactors = FALSE)
}

# ---------------------------------------------------------------------------
# Tones of words of two or more syllables, drawn by their first syllables
# and their last: one panel per first-syllable tone, and one colour per
# last-syllable tone, the same in every panel, and for numbered tones
# (T4) in every tab.
#
# tone_combos(): for tone labels that join the tones of a word's syllables
# (T1T4, t1t4, 1-4, T1_T4, T1-T2-T3, 55-51), each label (`tone`) with its
# word tone (`word`), its panel (`first`: the tones before the last
# syllable, T1, or T1T2 in a word of three) and its colour (`last`: the
# last syllable's tone, T4). With word = TRUE the labels are a word tone and
# a place, as Normalise makes them and word_tone_labels() finds them
# (T1T4_1): the place is set aside first (`place`, else NA), and the word
# tone is split. A word tone splits at a separator (- _ + / , ; : |, the
# same one in every label), else at spaces where no label has such a
# separator, else before each letters-and-number part (T1T4). Bare numbers
# (14, 55, 214) and a decimal point do not split: they read as one tone.
# NULL unless every word tone splits into the same number of syllables, two
# or more, with two or more first and two or more last tones, a tone found
# at two places in the word (so that labels such as S1_T1, speaker and
# tone, or high-level, do not count), and no more last tones
# than combo_tone_colours has colours. Attributes: "first_levels" and
# "last_levels", in the order of sort_tones(), "n_syl", and "word_parts",
# the tones of each word tone's syllables in order, by word tone.
# ---------------------------------------------------------------------------
combo_tone_colours <- c("#E69F00", "#009E73", "#0072B2", "#CC79A7", "#D55E00", "#56B4E9",
                        "#8E6CA8", "#7E9B3E", "#B5654A", "#5566A0", "#999999", "#A88B2D")

tone_combos <- function(labels, word = FALSE) {
  lab <- unique(as.character(labels))
  lab <- lab[!is.na(lab) & nzchar(trimws(lab))]
  if (length(lab) < 2) return(NULL)
  if (isTRUE(word)) {
    sw <- split_word_tones(lab)
    w <- sw$word[match(lab, sw$tone)]; place <- sw$part[match(lab, sw$tone)]
  } else {
    w <- trimws(lab); place <- rep(NA_integer_, length(lab))
  }
  wu  <- unique(w)
  # Separators at either end set aside
  wt  <- gsub("^[-_+/,;:|[:space:]]+|[-_+/,;:|[:space:]]+$", "", wu)
  # At a separator, with or without spaces around it, the same one in every
  # label (so that 1-4_1, a word tone and its place, is not three tones);
  # else, with no such separator anywhere, at spaces (so that a tone name
  # with a space, high level-mid rising, stays whole)
  joins <- function(sep) {
    j <- regmatches(wt, gregexpr(sep, wt))
    all(lengths(j) >= 1) && length(unique(trimws(unlist(j)))) == 1
  }
  main <- "[[:space:]]*[-_+/,;:|]+[[:space:]]*"
  sep  <- if (joins(main)) main
          else if (!any(grepl(main, wt)) && joins("[[:space:]]+")) "[[:space:]]+"
  if (!is.null(sep)) {
    parts <- strsplit(wt, sep)
    if (!all(nzchar(unlist(parts)))) return(NULL)
    # The text before the last separator
    at_sep <- gregexpr(sep, wt)
    first  <- vapply(seq_along(wt), function(i) {
      s <- at_sep[[i]]
      substr(wt[i], 1, s[length(s)] - 1)
    }, "")
  } else if (all(grepl("^([A-Za-z]*[0-9]+)+$", wt))) {
    # Before each letters-and-number part: T1T4 is T1 and T4
    parts <- regmatches(wt, gregexpr("[A-Za-z]*[0-9]+", wt))
    first <- substr(wt, 1, nchar(wt) - nchar(vapply(parts, function(p) p[length(p)], "")))
  } else return(NULL)
  k <- lengths(parts)
  if (any(k < 2) || length(unique(k)) != 1) return(NULL)
  last <- vapply(parts, function(p) p[length(p)], "")
  # The tones found at each place in the word, one set per place
  at <- lapply(seq_len(k[1]), function(j) unique(vapply(parts, `[`, "", j)))
  if (length(unique(first)) < 2 || length(unique(last)) < 2 ||
      length(unique(last)) > length(combo_tone_colours) ||
      length(unique(unlist(at))) == length(unlist(at))) return(NULL)
  m   <- match(w, wu)
  out <- data.frame(tone = lab, word = w, first = first[m], last = last[m], place = place,
                    stringsAsFactors = FALSE)
  attr(out, "first_levels") <- sort_tones(unique(first))
  attr(out, "last_levels")  <- sort_tones(unique(last))
  attr(out, "n_syl")        <- k[1]
  attr(out, "word_parts")   <- stats::setNames(parts, wu)
  out
}

# The colour of each last-syllable tone (`last_levels`, from tone_combos()),
# and the words for it: "second syllable" in words of two, else "last
# syllable". combo_panel_label(): a panel's title, "T1 + ...".
# Numbered tones (T0 to T11, or 0 to 11, each number once) take the colour
# of their number, so that T4 has the same colour whatever the other tones
# of a tab's data. Other tones take the colours in the order of
# `last_levels`.
combo_tone_cols <- function(last_levels) {
  lv <- as.character(last_levels)
  n  <- if (length(lv) && all(grepl("^[A-Za-z]*[0-9]{1,2}$", lv)))
          as.integer(sub("^[A-Za-z]*", "", lv))
  i  <- if (length(n) && all(n < length(combo_tone_colours)) && !anyDuplicated(n)) n + 1L
        else seq_along(lv)
  stats::setNames(combo_tone_colours[i], lv)
}
# Colours for more tones than a palette has (Visualise past its 12).
# tone_shades(): `k` shades of one colour, dark to light, in its own hue
# (polar CIE Luv, base R's hcl()), with less chroma at the light end so
# that the shade stays calm. A shade out of the sRGB gamut takes less
# chroma, at the same hue and lightness, rather than the clipping of
# hcl(fixup = TRUE), which shifts the hue of dark shades. With few shades,
# the darkest is less dark: there, the hues of many colours draw close.
tone_shades <- function(hex, k, l = c(if (k <= 3) 40 else if (k == 4) 32 else 28, 76)) {
  luv <- grDevices::convertColor(t(grDevices::col2rgb(hex)) / 255, from = "sRGB", to = "Luv")
  h <- atan2(luv[1, 3], luv[1, 2]) * 180 / pi
  C <- sqrt(luv[1, 2]^2 + luv[1, 3]^2)
  L <- if (k == 1) luv[1, 1] else seq(l[1], l[2], length.out = k)
  vapply(L, function(li) {
    ci <- C * if (li > 65) 0.75 else 1
    x  <- grDevices::hcl(h, ci, li, fixup = FALSE)
    while (is.na(x) && ci > 1) { ci <- ci * 0.95; x <- grDevices::hcl(h, ci, li, fixup = FALSE) }
    if (is.na(x)) grDevices::hcl(h, 0, li) else x
  }, "")
}
# The hue (degrees, polar CIE Luv) and chroma of colours
tone_hue_chroma <- function(hex) {
  luv <- grDevices::convertColor(t(grDevices::col2rgb(hex)) / 255, from = "sRGB", to = "Luv")
  cbind(h = (atan2(luv[, 3], luv[, 2]) * 180 / pi) %% 360, C = sqrt(luv[, 2]^2 + luv[, 3]^2))
}
# combo_shade_bases(): the colour whose shades each last tone takes. In the
# shades, lightness tells the first tones apart, so the hue alone tells the
# last tones apart: each keeps its By-first-tone colour (combo_tone_cols())
# while that hue is at least `min_gap` degrees from those kept, else it
# takes the free colour farthest in hue from them (another of the
# palette, else a hue of its own). A grey (no hue) is replaced too. Numbered tones are kept in the order T1, T2, ..., then T0,
# so that T1 to T4 keep their colours; other tones in their order.
combo_shade_bases <- function(last_levels, min_gap = 30) {
  base <- combo_tone_cols(last_levels)
  gap  <- function(h, hs) if (!length(hs)) Inf else min(abs((h - hs + 180) %% 360 - 180))
  # Free colours: the others of the palette, then hues every 30 degrees,
  # so that a tone is never left grey
  pool <- c(setdiff(c(combo_tone_colours, "#2FA89B", "#CB5E84"), base),
            grDevices::hcl(seq(15, 345, by = 30), 55, 55))
  pool <- pool[tone_hue_chroma(pool)[, "C"] >= 20]
  num  <- suppressWarnings(as.integer(sub("^[A-Za-z]*", "", names(base))))
  ord  <- if (!anyNA(num)) order(num == 0, num) else seq_along(base)
  kept <- numeric(0)
  for (i in ord) {
    x  <- tone_hue_chroma(base[[i]])
    gx <- if (x[1, "C"] < 20) -1 else gap(x[1, "h"], kept)
    if (gx < min_gap && length(pool)) {
      g <- vapply(tone_hue_chroma(pool)[, "h"], gap, 0, hs = kept)
      j <- which.max(g)
      if (g[j] > gx) {
        base[[i]] <- pool[j]; kept <- c(kept, tone_hue_chroma(pool[j])[1, "h"]); pool <- pool[-j]
        next
      }
    }
    kept <- c(kept, x[1, "h"])
  }
  base
}
# combo_shade_cols(): a colour for each word tone of tone_combos(), named
# by `keys`, with `labels` one label of each: a shade of the colour of its
# last syllable's tone (combo_shade_bases()), dark to light in the order
# of the tones before it ("first_levels"), the same shade for the same
# first tones in every colour. NULL past `max_shades` first tones, too
# many shades of one colour to tell apart, or for a label tone_combos()
# does not list.
combo_shade_cols <- function(combos, keys, labels, max_shades = 6) {
  fl <- attr(combos, "first_levels")
  k  <- match(labels, combos$tone)
  if (length(fl) > max_shades || anyNA(k)) return(NULL)
  base <- combo_shade_bases(attr(combos, "last_levels"))
  sh   <- lapply(base, tone_shades, k = length(fl))
  cols <- vapply(k, function(i) sh[[combos$last[i]]][match(combos$first[i], fl)], "")
  stats::setNames(cols, keys)
}
# tone_gradient_cols(): a colour for each of `keys`, in their order, along
# the viridis gradient (base R's hcl.colors()), short of its pale yellow
# end, which is faint on a light plot
tone_gradient_cols <- function(keys) {
  n <- length(keys)
  stats::setNames(substr(grDevices::hcl.colors(ceiling(n / 0.88), "viridis")[seq_len(n)], 1, 7), keys)
}
# combo_syllable_tone(): the tone of the syllable at `place` (1, 2, ...)
# of each label's word tone (tone_combos()), as T4 for the second syllable
# of T1T4; NA where `combos` does not list the label or the word tone has
# no such syllable.
combo_syllable_tone <- function(combos, labels, place) {
  parts <- attr(combos, "word_parts")[combos$word[match(as.character(labels), combos$tone)]]
  vapply(seq_along(parts), function(i) {
    p <- parts[[i]]; j <- place[i]
    if (is.null(p) || is.na(j) || j < 1 || j > length(p)) NA_character_ else p[[j]]
  }, "")
}
# syllable_tone_cols(): a colour for each syllable's tone and place, named
# "T1, syllable 1": the hue of its tone (combo_shade_bases(), so T1 to T4
# keep the colours of the By-first-tone plot), darker in the first
# syllable and lighter in each later one (`n_place` shades). `tones` in
# their order; the keys run by tone, then place. `unit` names the part
# (set_unit_word()).
syllable_tone_key <- function(tone, place, unit) paste0(tone, ", ", unit, " ", place)
syllable_tone_cols <- function(tones, n_place, unit, l = if (n_place <= 2) c(40, 64) else c(36, 70)) {
  base <- combo_shade_bases(tones)
  sh   <- lapply(base, tone_shades, k = n_place, l = l)
  keys <- syllable_tone_key(rep(tones, each = n_place), rep(seq_len(n_place), length(tones)), unit)
  stats::setNames(unlist(sh, use.names = FALSE), keys)
}
# A named colour vector as R code, `name <- c("T1" = "#...", ...)`, four
# to a line
named_cols_code <- function(name, cols) {
  e    <- paste0(encodeString(names(cols), quote = '"'), ' = "', unname(cols), '"')
  rows <- vapply(split(e, ceiling(seq_along(e) / 4)), paste, "", collapse = ", ")
  pre  <- paste0(name, " <- c(")
  paste0(pre, paste(rows, collapse = paste0(",\n", strrep(" ", nchar(pre)))), ")")
}

combo_last_word <- function(combos)
  if (identical(attr(combos, "n_syl"), 2L)) "second syllable" else "last syllable"
combo_panel_label <- function(first) paste(first, "+ \u2026")

# combo_columns(): `d` with the columns of the plot by first tone for its
# tone column `col`: .first (the panel, "T1 + ..."), .last (the colour) and,
# for word tones (a `place` in `combos`), .place (the syllable, "syllable
# 1", in the words of set_unit_word(set)), as factors in the app's order.
# A row whose tone `combos` does not list has NA in each.
combo_columns <- function(d, combos, col = "tone", set = "syllable") {
  k <- match(as.character(d[[col]]), combos$tone)
  first <- combo_panel_label(combos$first[k]); first[is.na(k)] <- NA
  d$.first <- factor(first, levels = combo_panel_label(attr(combos, "first_levels")))
  d$.last  <- factor(combos$last[k], levels = attr(combos, "last_levels"))
  if (any(!is.na(combos$place))) {
    u  <- set_unit_word(set)
    pl <- sort(unique(combos$place[!is.na(combos$place)]))
    place <- paste(u, combos$place[k]); place[is.na(k) | is.na(combos$place[k])] <- NA
    d$.place <- factor(place, levels = paste(u, pl))
  }
  d
}

# combo_end_labels(): for curves each drawn at a duration of its own (`at`,
# named by tone, as a GAMM with duration x tone draws them), a label for
# the end of each curve of `d` (after combo_columns()): its duration, with
# `fmt` for the number. Where labels in one panel would overlap, they are
# moved apart by `gap` (a share of the y range, the curves' bands included)
# and kept centred on the curves' ends; labels of curves that end within a
# third of that of each other (all but tied) stack in the order of the key,
# the first at the top, and the others keep the order of their curves'
# ends. Curves with no duration or no end value get no label. NULL with no
# such curve. With `spans` (the syllables of a word tone in sequence on
# the axis, cut_word_spans()), one label per word tone, at its last
# syllable's end: one duration, or each syllable's in turn when they
# differ ("0.180 + 0.204"). Columns time, y, label, .first, .last, and
# .place for word tones.
combo_end_labels <- function(d, at, fmt, gap = 0.06, spans = FALSE) {
  d <- d[!is.na(d$.first) & is.finite(d$f0_predicted) & is.finite(d$time) &
           as.character(d$tone) %in% names(at)[is.finite(at)], , drop = FALSE]
  if (!nrow(d)) return(NULL)
  ends <- do.call(rbind, lapply(split(d, as.character(d$tone)),
                                function(x) x[which.max(x$time), , drop = FALSE]))
  lab <- fmt(at[as.character(ends$tone)])
  if (isTRUE(spans) && ".place" %in% names(ends)) {
    wk  <- paste(ends$.first, ends$.last, sep = "\r")
    pl  <- as.integer(ends$.place)   # "syllable 1", "syllable 2": in order
    lab <- vapply(seq_len(nrow(ends)), function(j) {
      v <- lab[wk == wk[j]][order(pl[wk == wk[j]])]
      if (length(unique(v)) == 1) v[1] else paste(v, collapse = " + ")
    }, "")
    last <- vapply(seq_len(nrow(ends)), function(j) pl[j] == max(pl[wk == wk[j]]), TRUE)
    ends <- ends[last, , drop = FALSE]; lab <- lab[last]
    ends$.place <- NULL
  }
  out <- data.frame(time = ends$time, y = ends$f0_predicted, label = lab, stringsAsFactors = FALSE)
  out$.first <- ends$.first; out$.last <- ends$.last
  if (".place" %in% names(ends)) out$.place <- ends$.place
  band <- if ("se" %in% names(d)) c(d$f0_predicted - 1.96 * d$se, d$f0_predicted + 1.96 * d$se)
          else d$f0_predicted
  step <- gap * diff(range(band, na.rm = TRUE))
  pk <- if (".place" %in% names(out)) paste(out$.first, out$.place) else as.character(out$.first)
  for (k in unique(pk)) {
    o  <- which(pk == k)
    o  <- o[order(out$y[o])]
    # Runs of all but tied ends: the key's order, the first at the top
    run <- cumsum(c(TRUE, diff(out$y[o]) >= step / 3))
    o  <- o[order(run, -as.integer(out$.last[o]))]
    yy <- sort(out$y[o])
    for (j in seq_along(yy)[-1]) yy[j] <- max(yy[j], yy[j - 1] + step)
    out$y[o] <- yy - (mean(yy) - mean(out$y[o]))
  }
  out
}

# combo_end_room(): the room on the right of each panel for the labels of
# combo_end_labels(), as the right share of expansion(mult =), so that the
# longest label fits in a panel of `ncol` side by side. It is worked out
# for the narrower of the plot's two drawings, the 8-inch PNG (the app
# draws it 800 px wide at 72 dpi, 11.1 in): about 80 pt for the f0 axis
# and margins, 14 pt between panels, and 6.5 pt per character of a label
# of size 4 (11.4 pt), drawn from 0.15 of its width to the right of the
# curve's end. The left share is 0.04.
combo_end_room <- function(labels, ncol, width_in = 8) {
  ncol  <- max(1L, as.integer(ncol))
  panel <- (width_in * 72 - 80 - 14 * (ncol - 1)) / ncol
  need  <- 1.15 * 6.5 * max(nchar(as.character(labels)), 1L) + 4
  f     <- min(0.6, need / panel)
  ceiling(100 * f * 1.04 / (1 - f)) / 100
}

# The tier of a prediction plot's word-tone labels (<set>_tone, the
# "word_col" fit_word_marks() gives), for the names of its syllable panels
combo_word_set <- function(pdat) {
  wc <- attr(pdat, "word_col")
  if (is.character(wc) && length(wc) == 1 && grepl("_tone$", wc)) sub("_tone$", "", wc) else "syllable"
}

# The panels of a plot by first tone in rows of up to `max_cols`, as even
# as can be: c(columns, rows)
combo_grid <- function(n, max_cols = 4) {
  nc <- if (n <= max_cols) n else ceiling(n / ceiling(n / max_cols))
  c(nc, ceiling(n / nc))
}

# The menu text of the plot by first tone: "one panel per tone of the first
# syllable, coloured by the tone of the second"
combo_plot_words <- function(combos) {
  if (identical(attr(combos, "n_syl"), 2L))
    "one panel per tone of the first syllable, coloured by the tone of the second"
  else "one panel per tones of the syllables before the last, coloured by the tone of the last"
}

# The "Show R code" lines that give data frame `d` (its name) the panel and
# colour columns of tone_combos() for its tone column `var`: first_of and
# last_of name each label's first syllables and last syllable, then
# first_tone (with the panels' titles) and last_tone, in the app's order;
# for word tones also place_of and place ("syllable 1", combo_columns()).
# combo_cols_code(): the colours, as values for scale_colour_manual().
combo_code_lines <- function(combos, var, d = "dat", set = "syllable") {
  q   <- function(x) encodeString(as.character(x), quote = '"')
  # Five labels to a line, so that a long list reads down the page
  nv  <- function(name, v) {
    e <- paste0(q(combos$tone), " = ", q(v))
    rows <- split(e, ceiling(seq_along(e) / 5))
    pad <- strrep(" ", nchar(name) + 6)
    paste0(name, " <- c(", paste(vapply(rows, paste, "", collapse = ", "),
                                 collapse = paste0(",\n", pad)), ")")
  }
  fl  <- attr(combos, "first_levels"); ll <- attr(combos, "last_levels")
  col <- paste0(d, "$", var)
  c(sprintf("# Each tone's %s (the panels) and %s (the colours)",
            if (identical(attr(combos, "n_syl"), 2L)) "first syllable" else "syllables before the last",
            combo_last_word(combos)),
    nv("first_of", combos$first),
    nv("last_of", combos$last),
    sprintf("%s$first_tone <- factor(unname(first_of[as.character(%s)]), levels = %s,",
            d, col, code_vector(fl)),
    sprintf("%slabels = paste(%s, \"+ \u2026\"))", strrep(" ", nchar(d) + 22), code_vector(fl)),
    sprintf("%s$last_tone <- factor(unname(last_of[as.character(%s)]), levels = %s)",
            d, col, code_vector(ll)),
    if (any(!is.na(combos$place))) {
      u  <- set_unit_word(set)
      pl <- paste(u, sort(unique(combos$place[!is.na(combos$place)])))
      c(nv("place_of", paste(u, combos$place)),
        sprintf("%s$place <- factor(unname(place_of[as.character(%s)]), levels = %s)",
                d, col, code_vector(pl)))
    })
}
combo_cols_code <- function(last_levels) {
  cols <- combo_tone_cols(last_levels)
  paste0("c(", paste0(encodeString(names(cols), quote = '"'), " = \"", cols, "\"",
                      collapse = ", "), ")")
}

# join_word_numerals(): per word tone, in the order of sort_tones(), the
# numerals of its syllables joined in order ("55-51"), by each method, and
# their tone letters (a space between syllables). `parts` is
# split_word_tones() of every tone with a contour; `tone`, `refline` and
# `interval` are the numerals per syllable. A syllable with no numeral (too
# little f0 in the part read, or no contour) is "?". `n` is the number of
# syllables, the highest place in the word; `missing` lists the places
# with "?".
join_word_numerals <- function(parts, tone, refline, interval) {
  letters_of <- function(x) {
    out <- x; ok <- x != "?"
    out[ok] <- chao_to_letters(x[ok])
    paste(out, collapse = " ")
  }
  words <- sort_tones(unique(parts$word))
  out <- lapply(words, function(w) {
    n <- max(parts$part[parts$word == w])
    pick <- function(num) vapply(seq_len(n), function(k) {
      lab <- parts$tone[parts$word == w & parts$part == k]
      v <- if (length(lab)) num[match(lab[1], tone)] else NA_character_
      if (is.na(v) || !nzchar(v)) "?" else as.character(v)
    }, "")
    ref <- pick(refline); int <- pick(interval)
    data.frame(word = w, n = n,
               refline = paste(ref, collapse = "-"), interval = paste(int, collapse = "-"),
               ref_letters = letters_of(ref), int_letters = letters_of(int),
               missing = paste(which(ref == "?" | int == "?"), collapse = ","),
               stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# ---------------------------------------------------------------------------
# The "Tones in the plot" menu above a predicted-contour plot (GAMM, GCA),
# and what the plot then shows. Empty, as at first: every tone, overlaid
# and coloured as before. With picks, only those, at most pred_tone_cap
# curves at a time: the palette below has that many colours, and GAMM as
# many line types, so each curve shown keeps a colour of its own. With word
# tones (word_tone_labels()), the menu lists the word tones and a pick shows
# each of its syllables (T1T4 is T1T4_1 and T1T4_2), so the cap counts
# syllables: 4 word tones of two syllables.
#
# pred_tone_colours: thematic's qualitative palette, Okabe-Ito in its order
# (thematic::okabe_ito()), which thematic_shiny() in server.R gives the
# tones of an app plot while they are no more than 8. A filtered plot names
# its colours (scale_colour_manual()), so that while all the tones fit the
# palette, each keeps the colour of its place among all, and hiding a tone
# does not recolour the rest. With more tones than colours, the full plot
# has evenly spaced hues, too close to tell apart, and the tones shown take
# the palette in order.
# ---------------------------------------------------------------------------
pred_tone_colours <- c("#E69F00", "#009E73", "#0072B2", "#CC79A7",
                       "#999999", "#D55E00", "#F0E442", "#56B4E9")
pred_tone_cap <- length(pred_tone_colours)

# With "Different line type for each tone (for print)" (GAMM, GCA), each
# tone has its own line type as well as its colour, for print and for
# readers who do not see the colours apart. A tone keeps the line type of
# its slot, as it keeps its colour (pred_tone_view()). The types start again
# after the eighth.
pred_line_types <- c("solid", "22", "11", "4212", "72", "421212", "44", "7212")

# The rows of the key under a predicted-contour plot. ggplot2 puts at most
# five tones in a row; with long tone names, durations in brackets or line
# types, five can be wider than the saved plot (8 inches), and the key is
# cut at its edges. ggplot2 centres the key under the panel, which starts
# right of the y axis, so the key stays inside the image while it is no
# wider than the panel, about 7 inches. So the key takes as few more rows as
# keep it within 7 inches, on the page too. The widths are estimates, in
# inches, for the app's theme (base size 16), at or a little above those
# that ragg measures: a column of the key takes 0.5 besides its widest
# label, 0.28 more with line types; a label 0.095 a character and 0.18 a
# Chinese, Japanese or Korean one; the title 1.25 times as much, and 0.29
# besides. ggplot2 fills a key column by column. NULL: ggplot2's own rows
# fit.
pred_key_rows <- function(labels, title, types) {
  n <- length(labels)
  if (n < 2) return(NULL)
  wide   <- function(x) nchar(gsub("[^\u2e80-\u9fff\uac00-\ud7af\uf900-\ufaff\uff00-\uffef]", "", x))
  text_w <- function(x) 0.095 * (nchar(x) - wide(x)) + 0.18 * wide(x)
  lw     <- text_w(labels)
  key_w  <- function(rows)
    0.29 + 1.25 * text_w(title) +
      sum(vapply(split(lw, ceiling(seq_len(n) / rows)),
                 function(w) 0.5 + (if (types) 0.28 else 0) + max(w), numeric(1)))
  first <- ceiling(n / 5)
  rows  <- first
  while (rows < n && key_w(rows) > 7) rows <- rows + 1
  if (rows > first) rows
}

# The menu's keys for each tone label: the label, or with word tones its
# word tone. How many picks the cap allows: pred_tone_cap curves, over the
# syllables of the longest word tone.
pred_tone_keys <- function(levels, word = FALSE) {
  levels <- as.character(levels)
  if (isTRUE(word)) sub("_[0-9]+$", "", levels) else levels
}
pred_tone_max <- function(keys, spans = FALSE, cap = pred_tone_cap) {
  if (!length(keys)) return(cap)
  # Word tones whose syllables share a colour (`spans`): a colour each
  if (isTRUE(spans)) return(min(length(unique(keys)), cap))
  # Every curve has a slot of its own: no cap past the number of choices
  if (length(keys) <= cap) return(length(unique(keys)))
  max(1L, cap %/% max(table(keys)))
}

# What a plot of these tone labels (in level order) shows for these picks:
# shown, the labels kept, in level order; pos, each one's slot in
# pred_tone_colours (and GAMM's line types), or NULL for no filter (every
# tone, coloured by thematic as before). Picks that name no tone are
# dropped, and those past the cap. With `spans` ("word_spans",
# fit_word_marks()), the syllables of a word tone follow each other on the
# axis, and share its slot.
pred_tone_view <- function(levels, picks, word = FALSE, spans = FALSE, cap = pred_tone_cap) {
  levels <- as.character(levels)
  spans  <- isTRUE(spans)
  keys   <- pred_tone_keys(levels, word || spans)
  # A word tone with more syllables than the palette has colours: no picks
  # (pred_tone_menu() draws no menu), and every tone shows, as before
  if (!spans && length(keys) && max(table(keys)) > cap)
    return(list(shown = levels, pos = NULL))
  picks  <- utils::head(intersect(as.character(picks), unique(keys)), pred_tone_max(keys, spans, cap))
  if (!length(picks)) return(list(shown = levels, pos = NULL))
  shown <- levels[keys %in% picks]
  pos   <- if (spans) {
             sk <- keys[keys %in% picks]
             if (length(unique(keys)) <= cap) match(sk, unique(keys)) else match(sk, unique(sk))
           } else if (length(levels) <= cap) match(shown, levels) else seq_along(shown)
  list(shown = shown, pos = pos)
}

# The menu, for a plot's data (its tone column, and attrs "word_tones" and
# "word_spans", which both list word tones). `kept`: the last picks, kept
# where the same tones are there. NULL for fewer than two tones, or for a
# word tone with more syllables than the palette has colours (as a sentence
# of nine), where the plot shows them all, unless its syllables share a
# colour ("word_spans").
pred_tone_menu <- function(id, pdat, kept = NULL)
  tone_pick_menu(id, unique(as.character(pdat$tone)), isTRUE(attr(pdat, "word_tones")),
                 isTRUE(attr(pdat, "word_spans")), kept)

# tone_pick_menu(): the menu itself, for tone `labels` in the plot's order,
# with `word` and `spans` as above. Its cap counts every label given, as
# pred_tone_view() does for the same labels. Visualise draws it with a cap
# of its own palette's 12 colours, in its side panel (`style`), and gives
# it the labels other than blank ones.
tone_pick_menu <- function(id, labels, word = FALSE, spans = FALSE, kept = NULL,
                           cap = pred_tone_cap, style = "margin: 6px 0 2px; max-width: 800px;") {
  spans  <- isTRUE(spans)
  word   <- isTRUE(word) || spans
  keys <- pred_tone_keys(unique(as.character(labels)), word)
  choices <- unique(keys)
  if (length(choices) < 2 || (!spans && max(table(keys)) > cap)) return(NULL)
  n_max <- pred_tone_max(keys, spans, cap)
  what  <- if (word) "word tones" else "tones"
  tags$div(style = style,
    selectizeInput(id, if (word) "Word tones in the plot" else "Tones in the plot",
                   choices = choices, multiple = TRUE, width = "100%",
                   selected = utils::head(intersect(as.character(kept), choices), n_max),
                   options = list(plugins = list("remove_button"), maxItems = n_max,
                                  placeholder = sprintf("All %d %s. Pick some to show only those.",
                                                        length(choices), what))),
    if (length(choices) > n_max)
      tags$div(style = "color: #888; font-size: 0.78rem; margin-top: -8px;",
               if (word && !spans)
                 sprintf("Up to %d at a time, so that each syllable shown has a colour of its own.",
                         n_max)
               else
                 sprintf("Up to %d at a time, so that each has a colour of its own.", n_max)))
}

# ---------------------------------------------------------------------------
# t01_tone_text(): the "tone" case in words, for Summarise (menu "Tone",
# what "contour") and the GCA and GAMM notes ("Tone category", "curve" or
# "smooth"). No example label and no column name in the first sentence:
# the menu above shows the pick, and the labels vary from file to file. The
# Tone to pick: <set>_tone when Normalise made it (its values end in the
# part's number), with where to get it when it is missing; otherwise
# (another column of that name, or no <set>_i to make it) a Tone that
# labels each part on its own.
# ---------------------------------------------------------------------------
t01_tone_text <- function(d, time, token, tone, menu = "Tone", what = "contour", html = TRUE) {
  esc <- if (html) htmltools::htmlEscape else identity
  cd  <- if (html) function(x) sprintf("<code>%s</code>", htmltools::htmlEscape(x)) else identity
  ap  <- if (html) "&rsquo;" else "'"
  set <- sub("_t01$", "", time); u <- set_unit_word(set)
  us  <- esc(set_unit_plural(u)); wd <- set_unit_whole(u); u <- esc(u)
  ic  <- paste0(set, "_i"); tc <- paste0(set, "_tone")
  made <- tc %in% names(d) && ic %in% names(d) && {
    v <- as.character(d[[tc]]); k <- !is.na(v)
    iv <- as.character(d[[ic]][k]); ii <- suppressWarnings(as.integer(iv))
    any(k) && all(endsWith(v[k], paste0("_", ifelse(is.na(ii), iv, as.character(ii)))))
  }
  head <- sprintf(paste("The %s variable is the same on every %s of each %s, so each",
                        "tone%ss %s would pool the %s of its %ss. For one %s, pick"),
                  menu, u, wd, ap, what, us, wd,
                  if (what == "contour") paste("numeral per", u) else paste(what, "per tone and", u))
  place <- sprintf("%s, the %s%ss tone with the %s%ss place, as the %s.", cd(tc), wd, ap, u, ap, menu)
  if (made) paste(head, place)
  else if (!tc %in% names(d) && ic %in% names(d))
    sprintf("%s %s Normalise adds it when it normalises time by the %s tier, with %s as its Tone category.",
            head, place, esc(set), cd(tone))
  else
    sprintf("%s a %s variable that labels each %s on its own.", head, menu, u)
}

# t01_word_tone_note(): the amber warning for the "tone" case on the GAMM
# and GCA tabs (`what`: "smooth" or "curve"), or NULL: when the fit's curves
# would pool the syllables of each word (t01_fit_pooled(), as the tabs mark
# their fits; `sequential` as there), in the words for the set's <set>_t01.
t01_word_tone_note <- function(d, time, token, tone, what = "smooth", sequential = FALSE) {
  t01 <- if (identical(t01_fit_pooled(d, time, token, tone, sequential), "tone"))
           fit_t01_col(d, time, token, sequential)
  if (is.null(t01)) return(NULL)
  tags$div(
    style = paste("background-color:#fff8e1; border-left:4px solid #e0a800;",
                  "padding:10px 14px; margin:8px 0; border-radius:4px;",
                  "color:#7a5d00; font-size:0.9rem;"),
    tags$span(style = "color:#c0392b;", icon("triangle-exclamation")),
    HTML(paste0(" ", t01_tone_text(d, t01, token, tone, "Tone category", what))))
}

# ---------------------------------------------------------------------------
# norm_time_lines(): the Normalise step in the exported code's data-source
# note (Model, GCA and GAMM). The time columns there need the f0 (Hz) and
# token columns that tab used, since each token, or each part of a tier,
# runs from its first f0 to its last. A time column the data had before
# Normalise (`before`) gets the general line. A token <set>_position and a
# tone <set>_tone that Normalise made (each part a token of its own) are
# made by the same call, also with a plain time column, from the word's
# token and tone columns, which this tab does not know ("<token>", "<tone>").
# ---------------------------------------------------------------------------
norm_time_lines <- function(time_var, token_var, before = NULL, tone_var = NULL) {
  q   <- function(x) encodeString(x, quote = '"')
  new <- function(x) is.character(x) && length(x) == 1 && !x %in% names(before)
  tier <- grepl("_(t01|tseq|tbound)$", time_var) && !identical(time_var, "token_t01")
  # The set from the time column, else (on a plain time column) from a
  # token <set>_position or a tone <set>_tone that the file before
  # Normalise does not have
  set  <- if (tier) sub("_(t01|tseq|tbound)$", "", time_var) else {
    cand <- c(if (new(token_var) && grepl("._position$", token_var))
                sub("_position$", "", token_var),
              if (new(tone_var) && grepl("._tone$", tone_var))
                sub("_tone$", "", tone_var))
    if (length(cand) && !is.null(before)) cand[1] else ""
  }
  pos  <- nzchar(set) && identical(token_var, paste0(set, "_position")) && new(token_var)
  ton  <- nzchar(set) && identical(tone_var, paste0(set, "_tone")) && new(tone_var)
  if (new(time_var) && identical(time_var, "token_t01")) {
    c("# token_t01, made with the time, token and f0 (Hz) columns that tab used:",
      sprintf('#   dat <- shinytone::normalise_time_token(dat, "<time>", %s,', q(token_var)),
      '#                                          f0 = "<f0 (Hz)>")')
  } else if ((tier && new(time_var)) || pos || ton) {
    made <- c(if (tier) time_var, if (pos) token_var, if (ton) tone_var)
    made <- if (length(made) > 1)
              paste(paste(made[-length(made)], collapse = ", "), "and", made[length(made)])
            else made
    c(sprintf("# %s, made with the time, token%s and f0 (Hz) columns that tab used:", made,
              if (ton) ", tone" else ""),
      sprintf('#   dat <- shinytone::normalise_time_landmarks(dat, "<time>", %s,', q(set)),
      sprintf('#                                              f0 = "<f0 (Hz)>", token = %s%s',
              if (pos) '"<token>"' else q(token_var), if (ton) "," else ")"),
      if (ton) '#                                              tone = "<tone>")')
  } else {
    c("# if it made a time column, normalise_time_token() or normalise_time_landmarks()",
      "# with the f0 (Hz) and token columns that tab used (f0 =, token =).")
  }
}

# ---------------------------------------------------------------------------
# Chinese characters in static plots.
# renderPlot() and ggsave() draw with ragg, one font family per text element.
# The app font (Open Sans) has no Chinese glyphs, and the system fallback can
# pick a font without simplified characters (on macOS 阴 and 阳 vanish, so
# 阴平 and 阳平 both read 平). So when a plot's text contains CJK, that plot
# switches to a font that has it:
#   1. a font file in the app's cjk-font/ folder, if there is one (none is
#      bundled now; see cjk-font/README.md). A file with "bold" in its name
#      is used for bold text.
#   2. else the first installed family in .cjk_candidates that has both
#      simplified and traditional characters (checked glyph by glyph).
# Plots whose text has no CJK are left exactly as they were. If no font is
# found, one notification per session says so. Interactive (plotly) plots
# draw text in the browser and need none of this.
#   p + cjk_family_theme(p)    # a ggplot: add after any complete theme
#   label_family(tones)        # a family name, or "" (no CJK, or no font)
# ---------------------------------------------------------------------------
.cjk_font_dir <- file.path(getwd(), "cjk-font")   # global.R runs with the app dir as wd
# Glyphs a font must have: 阴阳发调 (simplified), 陰陽發調 (traditional), 平上去入声聲
.cjk_probe <- "阴阳发调陰陽發調平上去入声聲"
# Installed families to try, in order. Never "PingFang SC": FreeType cannot
# open its file on macOS. Names are checked against system_fonts() first,
# because match_fonts() can hang on a name the system does not have.
.cjk_candidates <- c(
  "Noto Sans CJK SC", "Noto Sans SC", "Source Han Sans SC", "Source Han Sans CN",
  "Hiragino Sans GB", "Microsoft YaHei", "WenQuanYi Zen Hei", "WenQuanYi Micro Hei",
  "Droid Sans Fallback", "Noto Sans CJK TC", "AR PL UMing CN", "AR PL SungtiL GB",
  "Songti SC", "SimHei", "Arial Unicode MS")

# Character values in x: vectors, factors (the levels in use), nested lists,
# plotmath expressions. Numbers, functions and waivers give nothing.
.text_values <- function(x) {
  if (is.null(x) || is.function(x) || is.environment(x)) return(character(0))
  if (is.factor(x)) return(as.character(unique(x)))
  if (is.character(x)) return(unique(x))
  if (is.expression(x)) return(as.character(x))
  if (is.language(x)) return(paste(deparse(x), collapse = " "))
  if (is.list(x)) return(unlist(lapply(unclass(x), .text_values), use.names = FALSE))
  character(0)
}

# TRUE if any text in x has a CJK character. Code points, not a regex class:
# a \x{3000} class errors in PCRE when R is not in UTF-8 mode.
.is_cjk_cp <- function(cp)
  (cp >= 0x2E80 & cp <= 0x9FFF) |    # radicals, CJK punctuation, kana, ideographs
  (cp >= 0xAC00 & cp <= 0xD7AF) |    # Hangul syllables
  (cp >= 0xF900 & cp <= 0xFAFF) |    # compatibility ideographs
  (cp >= 0xFF00 & cp <= 0xFFEF) |    # full-width forms
  (cp >= 0x20000 & cp <= 0x3134F)    # ideograph extensions B to G
has_cjk <- function(x) {
  x <- .text_values(x)
  x <- enc2utf8(x[!is.na(x) & nzchar(x)])
  x <- x[validUTF8(x)]
  if (!length(x)) return(FALSE)
  any(.is_cjk_cp(utf8ToInt(paste(x, collapse = ""))))
}
# The number of CJK characters in each string of x (0 for NA), by the same
# code points: about 1 em wide each, where Latin letters and digits are
# about 0.6 (the width of a label, as in the Summarise plot's Word column).
cjk_count <- function(x) {
  x <- enc2utf8(as.character(x))
  vapply(x, function(s) {
    if (is.na(s) || !nzchar(s) || !validUTF8(s)) return(0L)
    sum(.is_cjk_cp(utf8ToInt(s)))
  }, 0L, USE.NAMES = FALSE)
}

# The CJK family to use, or "". Not cached: cjk_family() caches it.
.find_cjk_family <- function(dir = .cjk_font_dir, candidates = .cjk_candidates,
                             probe = .cjk_probe) {
  if (!requireNamespace("systemfonts", quietly = TRUE)) return("")
  covers <- function(path, index = 0L) {
    gi <- tryCatch(systemfonts::glyph_info(probe, path = path, index = index),
                   error = function(e) NULL)
    !is.null(gi) && nrow(gi) > 0 && all(gi$index > 0)
  }
  # 1. A font file dropped into cjk-font/
  files <- list.files(dir, pattern = "\\.(otf|ttf|ttc)$", ignore.case = TRUE,
                      full.names = TRUE)
  if (length(files)) {
    bold  <- grepl("bold", basename(files), ignore.case = TRUE)
    slant <- grepl("italic|oblique", basename(files), ignore.case = TRUE)
    plain <- Filter(covers, files[!bold & !slant])
    if (length(plain)) {
      bold <- c(Filter(covers, files[bold & !slant]), plain)[1]
      fam <- "shinytone CJK"
      if (!fam %in% systemfonts::registry_fonts()$family)
        systemfonts::register_font(fam, plain = plain[1], bold = bold)
      return(fam)
    }
  }
  # 2. An installed family
  have <- tryCatch(unique(systemfonts::system_fonts()$family),
                   error = function(e) character(0))
  for (f in intersect(candidates, have)) {
    m <- tryCatch(systemfonts::match_fonts(f), error = function(e) NULL)
    if (!is.null(m) && nrow(m) && covers(m$path[1], m$index[1])) return(f)
  }
  ""
}

# Cached for the R process: the font lookup runs once, the first time a plot
# has CJK text.
cjk_family <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) cache <<- tryCatch(.find_cjk_family(), error = function(e) "")
    cache
  }
})

# One notification per session when CJK text has no font. Silent outside a
# session.
cjk_font_notice <- function() {
  session <- shiny::getDefaultReactiveDomain()
  if (is.null(session)) return(invisible(FALSE))
  tryCatch({
    ud <- session$userData
    if (!is.environment(ud) || isTRUE(ud$cjk_font_notice)) return(invisible(FALSE))
    ud$cjk_font_notice <- TRUE
    shiny::showNotification(
      paste("No Chinese font was found on this server, so static plots may drop",
            "Chinese characters. Interactive plots are unaffected."),
      type = "warning", duration = 15, session = session)
    invisible(TRUE)
  }, error = function(e) invisible(FALSE))
}

# The family for text with these labels: a CJK family when they have CJK
# (and one is found), else "" (leave the family alone).
label_family <- function(...) {
  if (!has_cjk(list(...))) return("")
  fam <- cjk_family()
  if (!nzchar(fam)) cjk_font_notice()
  fam
}

# The text a ggplot can show: its labels, the text values of its mappings
# (except `group`) and facets, text-layer labels and scale names and labels.
.plot_text <- function(p) {
  value_of <- function(q, d, name = TRUE) {
    e <- rlang::quo_get_expr(q)
    nm <- NULL                                  # a default axis or legend title
    if (name && is.symbol(e)) nm <- as.character(e)
    if (name && is.call(e) && length(e) == 3 && identical(e[[2]], quote(.data))) {
      nm <- if (identical(e[[1]], quote(`$`))) as.character(e[[3]])
            else tryCatch(rlang::eval_tidy(e[[3]], env = rlang::quo_get_env(q)),
                          error = function(err) NULL)
    }
    v <- if (is.data.frame(d))
      tryCatch(rlang::eval_tidy(q, data = d), error = function(err) NULL)
    c(.text_values(nm), if (is.character(v) || is.factor(v)) .text_values(v))
  }
  maps <- function(m, d) lapply(m[setdiff(names(m), "group")], value_of, d = d)
  dat <- p$data
  out <- list(p$labels, maps(p$mapping, dat))
  for (l in p$layers) {
    ld <- if (is.data.frame(l$data)) l$data else dat
    out <- c(out, list(maps(l$mapping, ld), l$aes_params$label))
    if (isTRUE(l$inherit.aes) && is.data.frame(l$data)) out <- c(out, list(maps(p$mapping, ld)))
  }
  fp <- p$facet$params
  for (q in c(fp$facets, fp$rows, fp$cols)) out <- c(out, list(value_of(q, dat, name = FALSE)))
  for (s in p$scales$scales) out <- c(out, list(s$name, s$labels, s$limits))
  .text_values(out)
}

# Theme that switches a ggplot to the CJK family when its text has CJK; NULL
# (no change) otherwise. Add it after any complete theme such as theme_bw(),
# which would reset it. With ggplot2 >= 4 it also sets the family of text
# geoms (annotate(), geom_text()); thematic overrides that in renderPlot, so
# pass `family` to such layers too.
cjk_family_theme <- function(p) {
  txt <- tryCatch(.plot_text(p), error = function(e) character(0))
  fam <- label_family(txt)
  if (!nzchar(fam)) return(NULL)
  th <- ggplot2::theme(text = ggplot2::element_text(family = fam))
  if (utils::packageVersion("ggplot2") >= "4.0.0")
    th <- th + ggplot2::theme(geom = ggplot2::element_geom(family = fam))
  th
}

# ---------------------------------------------------------------------------
# The online app (shinyapps.io) has a fixed amount of memory and closes when
# an analysis needs more. Users are told so before a large GAMM (GAMM tab)
# and when the app has disconnected (ui.R). Local users see neither.
# ---------------------------------------------------------------------------
online_memory     <- "1 GB"   # of the shinyapps.io plan
local_install_url <- "https://github.com/chenchenzi/citationtone_hub#2-local-r-package-full-control"

# `host` is session$clientData$url_hostname. ui.R has the same test in
# JavaScript.
app_is_online <- function(host)
  length(host) == 1 && grepl("(^|[.])shinyapps[.]io$", host, ignore.case = TRUE)

# What a GAMM, its plots and its diagnostics add to the memory of the loaded
# app, in MB: it grows with rows x coefficients, and the duration x tone
# plots take some more. Fitted to ten models on the sample data (8,000 to
# 36,000 rows, 200 to 1,400 coefficients, macOS), and within 20% of each up
# to the diagnostics. Fitting again in the same session took a little more.
gamm_memory_mb <- function(rows, coefs, dur_by_tone = FALSE)
  170 + 21 * rows * coefs / 1e6 + 330 * dur_by_tone

# TRUE when the online app may not have room for that. The app with its data
# took about 600 MB in the same measurements, which leaves about 400 MB of
# 1 GB. At 350, the limit parts the seven models that went over 1 GB, some
# of them only when fitted again, from the three that did not.
gamm_needs_local <- function(rows, coefs, dur_by_tone = FALSE)
  isTRUE(gamm_memory_mb(rows, coefs, dur_by_tone) > 350)

# ---------------------------------------------------------------------------
# Make the package's analytical functions (normalise_f0, fit_gca, ...)
# reachable from the running app. Three launch paths to support:
#
#  1. `shinytone::run_app()` after the package is installed
#       -> library(shinytone) attaches the exported functions.
#  2. `shiny::shinyAppDir("inst/app")` from the repo root (also the
#     shinyapps.io case — the whole repo gets deployed)
#       -> source ../../R/*.R  (the package source tree).
#  3. `shiny::runApp("inst/app")` started directly from inside inst/app
#       -> same as #2; CWD is inst/app, so ../../R resolves.
# ---------------------------------------------------------------------------
# Three cases, in priority order:
#  1. The package namespace is already loaded (e.g. via devtools::load_all
#     during development, or already library()'d in this session). Just
#     attach it and stop — sourcing the files again would create
#     globalenv copies that mask the namespace ones and trigger conflict
#     warnings.
#  2. We're sitting in the package source tree (dev repo, or shinyapps.io
#     deploy bundling the whole repo). Source ../../R/*.R into globalenv.
#  3. We're running from an installed copy with no source tree nearby
#     (e.g. shinytone::run_app() after install). library() it.
if ("shinytone" %in% loadedNamespaces()) {
  if (!"package:shinytone" %in% search()) {
    suppressPackageStartupMessages(library(shinytone))
  }
} else {
  pkg_r <- if (dir.exists("../../R") && file.exists("../../DESCRIPTION")) {
    "../../R"
  } else if (dir.exists("R") && file.exists("DESCRIPTION")) {
    "R"
  } else {
    NULL
  }

  if (!is.null(pkg_r)) {
    for (.f in list.files(pkg_r, pattern = "\\.R$", full.names = TRUE)) {
      source(.f, local = FALSE)
    }
    rm(.f)
  } else if (requireNamespace("shinytone", quietly = TRUE)) {
    suppressPackageStartupMessages(library(shinytone))
  } else {
    stop("shinytone package functions not found. ",
         "Either install the shinytone package, or run the app from a ",
         "checkout of the source repository.", call. = FALSE)
  }
}
