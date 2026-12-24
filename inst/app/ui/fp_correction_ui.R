###############################################
# F0 Processing → F0 Correction subtab (MVP)
#
# Reads:  fp_audio_data (.wav paths) and fp_f0_data (extracted contours).
# Lets the user step through tokens, listen, inspect waveform + f0,
# select frames (single click or box-select), and apply fixes:
#   * Halve f0 (octave-doubling fix)
#   * Double f0 (octave-halving fix)
#   * Delete frame(s)
#   * Discard / Restore the whole token (beyond-repair tokens; also as a
#     bulk action over every Inspect-flagged token)
#   * Undo
# Output: corrected f0 CSV with original, corrected, and token_dropped
# columns.
###############################################

# ---- Tier-name labels in the plot's left margin ----
# Plotly does not size margins to annotations, so the width of each tier name
# is estimated here. Widths (in em) of printable ASCII, chr(32) to chr(126),
# in Verdana: the wider of plotly's default fonts ("Open Sans", verdana), so
# the estimate errs towards a little spare room. Other characters count as
# 0.65 em, CJK and full-width ones as 1 em, combining marks as 0.
tier_label_em <- c(
  0.35, 0.39, 0.46, 0.82, 0.64, 1.08, 0.73, 0.27, 0.45, 0.45, 0.64, 0.82, 0.36,
  0.45, 0.36, 0.45, 0.64, 0.64, 0.64, 0.64, 0.64, 0.64, 0.64, 0.64, 0.64, 0.64,
  0.45, 0.45, 0.82, 0.82, 0.82, 0.55, 1.00, 0.68, 0.69, 0.70, 0.77, 0.63, 0.57,
  0.78, 0.75, 0.42, 0.45, 0.69, 0.56, 0.84, 0.75, 0.79, 0.60, 0.79, 0.70, 0.68,
  0.62, 0.73, 0.68, 0.99, 0.69, 0.62, 0.69, 0.45, 0.45, 0.45, 0.82, 0.64, 0.64,
  0.60, 0.62, 0.52, 0.62, 0.60, 0.35, 0.62, 0.63, 0.27, 0.34, 0.59, 0.27, 0.97,
  0.63, 0.61, 0.62, 0.62, 0.43, 0.52, 0.39, 0.63, 0.59, 0.82, 0.59, 0.59, 0.53,
  0.63, 0.45, 0.63, 0.82)

tier_label_px <- function(x, size = 14) {
  vapply(x, function(s) {
    if (is.na(s) || !nzchar(s)) return(0)
    cp <- utf8ToInt(enc2utf8(s))
    if (anyNA(cp)) return(nchar(s, type = "chars", allowNA = TRUE) * 0.65 * size)
    ch <- intToUtf8(cp, multiple = TRUE)
    w <- ifelse(cp >= 32 & cp <= 126, tier_label_em[pmin(pmax(cp - 31, 1), 95)], 0.65)
    w[grepl("^\\p{M}$", ch, perl = TRUE)] <- 0
    w[grepl("^[\\p{Han}\\p{Hiragana}\\p{Katakana}\\p{Hangul}]$", ch, perl = TRUE) |
      (cp >= 0x3000 & cp <= 0x303F) | (cp >= 0xFF00 & cp <= 0xFFEF)] <- 1
    sum(w) * size
  }, numeric(1), USE.NAMES = FALSE)
}

# The name if it fits in `avail` px, else its start plus an ellipsis.
fit_tier_label <- function(s, avail, size = 14) {
  if (tier_label_px(s, size) <= avail) return(s)
  ch <- strsplit(s, "")[[1]]
  while (length(ch) > 1 &&
         tier_label_px(paste0(paste(ch, collapse = ""), "…"), size) > avail)
    ch <- ch[-length(ch)]
  paste0(paste(ch, collapse = ""), "…")
}

fp_correction_ui <- function(input, output, session, fp_audio_data, fp_f0_data,
                             fp_pitch_candidates = NULL,
                             fp_corrected_data = NULL,
                             fp_decorate_download = NULL,
                             fp_token_metadata = NULL,
                             fp_file_columns = NULL) {

  # ---- Reactive state ----
  # Named list: token -> data.frame(time, f0)  (corrected contour)
  fp_corrections <- reactiveVal(list())
  # Named list: token -> list of past states (for undo)
  fp_history <- reactiveVal(list())
  # Chronological log of finalised edits. One row per apply_edit() call.
  # When the user undoes an edit, the matching row is removed from the
  # log (rather than appending an "Undo" row), so the log captures only
  # the edits the user kept.
  # Surfaced in the "Edit log" table and downloadable as CSV.
  #   date           : YYYY-MM-DD when the edit was applied
  #   token          : which token
  #   action         : edit type ("Halve", "Smooth", ...)
  #   n_frames       : how many frames were touched
  #   frame_indices  : 1-based positions in the contour (comma-separated)
  #   frame_times_s  : the corresponding within-token times in seconds
  #   frame_pct      : positions normalised to [0, 100]% within the token
  #                    (useful for comparing where in the tonal contour the
  #                    edit happened across tokens of different durations)
  #   details        : free-text method / parameters (e.g., "median, window=3")
  #   note           : the user's own free-text note (typed in the sidebar's
  #                    "Note for the next edit" box) explaining WHY, e.g. a
  #                    reason to discard the token or remove frames
  fp_edit_log <- reactiveVal(data.frame(
    date          = character(0),
    token         = character(0),
    action        = character(0),
    n_frames      = integer(0),
    frame_indices = character(0),
    frame_times_s = character(0),
    frame_pct     = character(0),
    details       = character(0),
    note          = character(0),
    stringsAsFactors = FALSE
  ))
  log_edit <- function(token, action, n_frames, details = "",
                       indices = integer(0), times = numeric(0), n_total = NA_integer_) {
    # Format multi-frame fields as compact comma-separated strings.
    fmt_int <- function(x) if (length(x) == 0) NA_character_
                           else paste(x, collapse = ",")
    fmt_num <- function(x, digits = 3)
      if (length(x) == 0) NA_character_
      else paste(formatC(x, format = "f", digits = digits), collapse = ",")
    pct <- if (length(indices) == 0 || is.na(n_total) || n_total <= 1) numeric(0)
           else (indices - 1) / (n_total - 1) * 100
    # The sidebar note box rides along on whatever edit is logged next,
    # then is cleared so it cannot leak onto later, unrelated actions.
    note <- isolate(input$fp_corr_edit_note)
    note <- if (is.null(note)) "" else trimws(note)
    cur <- fp_edit_log()
    new_row <- data.frame(
      date          = format(Sys.Date(), "%Y-%m-%d"),
      token         = as.character(token),
      action        = as.character(action),
      n_frames      = as.integer(n_frames),
      frame_indices = fmt_int(indices),
      frame_times_s = fmt_num(times, 3),
      frame_pct     = fmt_num(pct, 1),
      details       = as.character(details),
      note          = note,
      stringsAsFactors = FALSE
    )
    fp_edit_log(rbind(cur, new_row))
    if (nzchar(note)) updateTextAreaInput(session, "fp_corr_edit_note", value = "")
  }
  # Whole-token discards: token names the user marked as "drop the whole
  # token" (instead of repairing frames). Non-destructive — the contour keeps
  # its values; downloads carry a token_dropped column so downstream steps
  # can filter, and Restore brings a token back at any time. Restoring also
  # removes the token's "Discard token" row(s) from the edit log, mirroring
  # how undo removes finalised edit rows.
  fp_dropped <- reactiveVal(character(0))
  # Signature of the discard set last applied from an uploaded CSV. The
  # extraction tab's auto-load observer re-fires on unrelated changes (an
  # extra .wav upload, a column-picker tweak) and re-emits fp_f0_data from
  # the SAME file; without this guard every re-fire would clobber the
  # discards and restores made since the upload. "" = nothing applied yet,
  # which also matches a dataset with no discards.
  fp_dropped_sig <- reactiveVal("")
  # Previous filtered token list (non-reactive; UX hint only). When the
  # current token vanishes from the filtered list (e.g. Restore under
  # "Only discarded"), we advance to the nearest FOLLOWING token instead
  # of snapping back to the first — otherwise the bulk-triage loop
  # (discard all, review, restore keepers) restarts from the top on every
  # Restore.
  fp_prev_tokens <- character(0)
  remove_discard_rows <- function(toks) {
    cur <- fp_edit_log()
    if (nrow(cur) == 0) return(invisible())
    keep <- !(cur$token %in% toks & cur$action == "Discard token")
    if (!all(keep)) fp_edit_log(cur[keep, , drop = FALSE])
  }

  # Optional flagged-token filter: raw uploaded CSV + extracted token IDs.
  # fp_flagged_frames (if the CSV came from the Inspect tab) holds per-frame
  # flag info keyed by token: a named list, token -> data.frame(time, note).
  fp_flagged_raw    <- reactiveVal(NULL)
  fp_flagged_tokens <- reactiveVal(NULL)
  fp_flagged_frames <- reactiveVal(NULL)

  # Per-token flag CLASSES parsed from the CSV's flag_notes column, so the
  # user can work one artefact type at a time ("show me only the octave
  # jumps"). fp_flag_types: named list, normalised token key -> character
  # vector of classes; fp_flag_type_levels: the classes actually present,
  # in canonical order, used to build the checkbox group.
  fp_flag_types       <- reactiveVal(NULL)
  fp_flag_type_levels <- reactiveVal(character(0))

  # Low-intensity frames from the same CSV, keyed by normalised token: a named
  # list of numeric time vectors. Drawn as an amber marker ring rather than a
  # red fill, since low intensity is advisory (the f0 there is less reliable)
  # rather than a probable tracking error.
  fp_lowint_frames <- reactiveVal(NULL)

  # flag_notes is free text assembled by inspect_f0(); group the individual
  # notes into the classes a user would filter by. Order is canonical
  # (token-level checks first, then frame-level, advisory last).
  FLAG_CLASSES <- list(
    "Extreme value (max / min)" = "max too high|min too low",
    "Level (speaker x tone)"    = "level too",
    "Octave jump"               = "octave jump",
    "Jump (rate of change)"     = "jump \\((rise|fall)\\)",
    "Carryover"                 = "carryover",
    "Low intensity"             = "low intensity"
  )
  classify_flag_notes <- function(notes) {
    notes <- notes[!is.na(notes) & nzchar(notes)]
    if (length(notes) == 0) return(character(0))
    hit <- vapply(FLAG_CLASSES, function(pat) any(grepl(pat, notes)), logical(1))
    names(FLAG_CLASSES)[hit]
  }

  # Remembers the user's x-axis zoom/pan, keyed by token, so a selection-driven
  # re-render does not discard a keyboard pan. uirevision keeps mouse zoom (a
  # "user edit") but not programmatic Plotly.relayout from the keyboard handler.
  fp_xrange <- reactiveVal(NULL)   # list(token = ..., range = c(lo, hi))

  # Current token's TextGrid read with read_textgrid(): list(tg, encoding,
  # reason, note, stray_lines), or NULL when the token has no TextGrid.
  current_tg_read <- reactive({
    tok <- input$fp_corr_token
    audio <- fp_audio_data()
    if (is.null(tok) || is.null(audio)) return(NULL)
    row <- audio[audio$basename == tok, , drop = FALSE]
    if (nrow(row) == 0 || is.na(row$tg_path[1])) return(NULL)
    tryCatch(read_textgrid(row$tg_path[1], name = paste0(tok, ".TextGrid")),
             error = function(e) list(tg = NULL, reason = conditionMessage(e)))
  })
  # Its tiers (each with $name, $type, intervals/points), or NULL.
  current_textgrid <- reactive({
    r <- current_tg_read()
    if (is.null(r)) NULL else r$tg
  })
  # A note under the plot when the token's TextGrid could not be read, or
  # was read in a guessed 8-bit code page or with bytes that are not UTF-8.
  output$fp_corr_tg_note <- renderUI({
    r <- current_tg_read()
    if (is.null(r) || is.null(r$reason) && is.null(r$note)) return(NULL)
    tags$div(style = "color: #8a5a00; font-size: 0.82rem; margin: 4px 0 0;",
      icon("triangle-exclamation"), " ",
      if (!is.null(r$reason))
        sprintf("Could not read the TextGrid for %s: %s.", input$fp_corr_token, r$reason)
      else r$note)
  })
  # TRUE when that TextGrid has an interval tier, i.e. something a click on
  # the TextGrid strip can select (point tiers have no span).
  has_interval_tier <- reactive({
    tg <- current_textgrid()
    length(tg) > 0 && any(vapply(tg, function(t) identical(t$type, "interval"), logical(1)))
  })
  # Every tier name in the uploaded TextGrids (a quick text scan, about 2 ms
  # per file), so the plot's left margin is sized once for the whole dataset
  # and does not shift from token to token.
  tg_name_set <- reactive({
    audio <- fp_audio_data()
    if (is.null(audio) || !"tg_path" %in% names(audio)) return(character(0))
    tg_tier_names(audio$tg_path)
  })

  # Current token's contour (corrected if edited, else original)
  current_f0 <- reactive({
    req(input$fp_corr_token)
    tok <- input$fp_corr_token
    corr <- fp_corrections()
    if (tok %in% names(corr)) return(corr[[tok]])
    df <- fp_f0_data()
    if (is.null(df)) return(NULL)
    sub <- df[df$token == tok, c("time", "f0")]
    sub[order(sub$time), , drop = FALSE]
  })

  # Cross-session resume: when the user uploads a previously downloaded
  # all_correctedf0.csv (via F0 Extraction > Upload existing f0 CSV),
  # rehydrate the in-memory corrections so that:
  #   * current_f0() returns the corrected values for previously edited
  #     tokens, not the original,
  #   * the plot shows ghost markers + the edit-status banner, and
  #   * ✎ / ✗ keep showing in the picker (whole-token discards come back
  #     from the token_dropped column).
  # Runs whenever fp_f0_data() changes; only fires if the data carries
  # both f0_corrected and edited columns (the resume schema).
  observeEvent(fp_f0_data(), {
    df <- fp_f0_data()
    if (is.null(df)) return()

    # Prune corrections that no longer align with the data. Re-extracting
    # (other engine, other frame step) replaces fp_f0_data but used to leave
    # fp_corrections keyed by the same token names holding contours on the
    # OLD frame grid. current_f0() then serves the stale contour and
    # edit_diff() returns NULL on the row-count mismatch, so edits appear to
    # apply but ghost markers, halos, and the edited banner all silently
    # vanish. A correction survives only if the new data has the same frames
    # for its token (same count, same times); the resume path below re-adds
    # aligned corrections from an uploaded CSV afterwards.
    corr <- fp_corrections()
    if (length(corr) > 0) {
      stale <- vapply(names(corr), function(tk) {
        tt <- sort(df$time[df$token == tk])
        length(tt) != nrow(corr[[tk]]) ||
          !isTRUE(all.equal(tt, corr[[tk]]$time, tolerance = 1e-8))
      }, logical(1))
      if (any(stale)) {
        gone <- names(corr)[stale]
        fp_corrections(corr[!stale])
        h <- fp_history(); h[gone] <- NULL; fp_history(h)
        lg <- fp_edit_log()
        if (nrow(lg) > 0) {
          # Frame edits die with their grid; whole-token discards are
          # name-keyed and still apply to the re-extracted token (fp_dropped
          # keeps them), so their log rows stay.
          fp_edit_log(lg[!(lg$token %in% gone &
                             lg$action != "Discard token"), , drop = FALSE])
        }
        showNotification(
          sprintf(paste("The extracted data changed (new engine or frame",
                        "grid), so earlier edits no longer line up:",
                        "cleared the edits of %d token(s). The new",
                        "extraction is shown unedited."), length(gone)),
          type = "warning", duration = 8, id = "fp_corr_stale_edits")
      }
    }

    # Whole-token discards. Runs before the resume-schema guard so a swap
    # to data WITHOUT the column (fresh extraction, an older save file)
    # also resyncs — otherwise stale ✗ marks would leak token_dropped =
    # TRUE into the downloads of a dataset the user never discarded from.
    # The signature guard keeps re-emissions of the SAME file (extra .wav
    # upload, column-picker tweak) from clobbering in-session discards and
    # restores; the trade-off is that deliberately re-uploading an
    # unchanged file does not re-apply its discard set.
    toks_dropped <- character(0)
    if ("token_dropped" %in% names(df)) {
      td <- suppressWarnings(as.logical(df$token_dropped))
      toks_dropped <- unique(as.character(df$token[!is.na(td) & td]))
    }
    sig <- paste(sort(toks_dropped), collapse = "\r")
    dropped_applied <- FALSE
    if (!identical(fp_dropped_sig(), sig)) {
      fp_dropped(toks_dropped)
      fp_dropped_sig(sig)
      dropped_applied <- TRUE
      # This session's "Discard token" log rows described the pre-resync
      # state; restored-from-CSV discards carry no log rows, so keeping
      # them would leave phantom rows that Undo/Restore can't reconcile.
      remove_discard_rows(unique(fp_edit_log()$token))
    }

    if (!all(c("f0_corrected", "edited") %in% names(df))) return()

    edited_mask <- !is.na(df$edited) & df$edited
    toks <- unique(df$token[edited_mask])
    if (length(toks) == 0 && !(dropped_applied && length(toks_dropped) > 0)) {
      return()
    }

    if (length(toks) > 0) {
      new_corr <- list()
      for (tok in toks) {
        sub <- df[df$token == tok, , drop = FALSE]
        sub <- sub[order(sub$time), , drop = FALSE]
        new_corr[[tok]] <- data.frame(
          time = sub$time,
          f0   = sub$f0_corrected,
          stringsAsFactors = FALSE
        )
      }
      fp_corrections(new_corr)
      fp_history(list())   # fresh undo stack; previous history is unrecoverable
    }
    parts <- c(
      if (length(toks) > 0) sprintf("%d edited token(s)", length(toks)),
      if (dropped_applied && length(toks_dropped) > 0)
        sprintf("%d discarded token(s)", length(toks_dropped)))
    showNotification(
      sprintf(paste0("Restored %s from the uploaded CSV. ✎ / ✗ markers and ",
                     "ghost dots reflect the earlier session."),
              paste(parts, collapse = " and ")),
      type = "message", duration = 6
    )
  }, ignoreNULL = TRUE)

  # Set of "edited" tokens, combining two sources so the workflow holds
  # across sessions:
  #
  #   (a) In-session edits: tokens that appear in the (undo-aware) edit
  #       log because the user halved / doubled / set / picked something
  #       this session.
  #   (b) Carry-over edits from a previously uploaded corrected CSV:
  #       tokens that have at least one row whose `edited` column is
  #       TRUE. This is exactly the column build_corrected_df() writes
  #       on download, so re-uploading a session's output recovers the
  #       set without needing to re-run any edits.
  #
  # The ✎ token-picker marker and the "Show by edit status" filter both
  # read from here, so both work uniformly whether the edits happened in
  # this session or a previous one.
  edited_tokens_set <- reactive({
    in_session <- {
      log_df <- fp_edit_log()
      # "Discard token" rows are whole-token markers, not frame edits: a
      # token that was only discarded must not show ✎ or count as edited.
      log_df <- log_df[log_df$action != "Discard token", , drop = FALSE]
      if (nrow(log_df) > 0) unique(log_df$token) else character(0)
    }
    from_csv <- {
      df <- fp_f0_data()
      if (!is.null(df) && "edited" %in% names(df)) {
        ed <- suppressWarnings(as.logical(df$edited))
        unique(df$token[!is.na(ed) & ed])
      } else {
        character(0)
      }
    }
    union(in_session, from_csv)
  })

  # Original (pre-edit) f0 contour for the current token. Used by the
  # plot's "ghost markers" trace and by the edit-status banner so the
  # user can see what changed and where.
  original_f0 <- reactive({
    req(input$fp_corr_token)
    df <- fp_f0_data()
    if (is.null(df)) return(NULL)
    tok <- input$fp_corr_token
    sub <- df[df$token == tok, c("time", "f0")]
    sub[order(sub$time), , drop = FALSE]
  })

  # Per-frame edit diff for the current token. Returns NULL when there
  # are no edits (so callers can short-circuit), otherwise a data frame
  # with the indices, times, original and current f0 values of every
  # frame that changed.
  edit_diff <- reactive({
    orig <- original_f0()
    cur  <- current_f0()
    if (is.null(orig) || is.null(cur) || nrow(orig) != nrow(cur)) return(NULL)
    changed <- mapply(function(a, b) {
      if (is.na(a) && is.na(b)) return(FALSE)
      if (is.na(a) || is.na(b)) return(TRUE)
      abs(a - b) > 1e-6
    }, orig$f0, cur$f0)
    if (!any(changed)) return(NULL)
    idx <- which(changed)
    data.frame(
      idx          = idx,
      time         = orig$time[idx],
      original_f0  = orig$f0[idx],
      current_f0   = cur$f0[idx],
      stringsAsFactors = FALSE
    )
  })

  # Status banner shown above the plot whenever the current token has
  # been edited this session.
  output$fp_corr_edit_status <- renderUI({
    diff <- edit_diff()
    if (is.null(diff)) return(NULL)
    n <- nrow(diff)
    tags$div(
      style = paste(
        "background: #fff3e0;",
        "border-left: 3px solid #e0712d;",
        "padding: 8px 12px;",
        "margin: 8px 0;",
        "border-radius: 4px;",
        "font-size: 0.88rem;",
        "color: #5a3010;"
      ),
      icon("pen-to-square"), " ",
      tags$strong(sprintf("%d frame%s edited in this token.",
                          n, if (n == 1) "" else "s")),
      " Original values are shown on the plot as outlined grey markers."
    )
  })

  # ---- Display toggle for the plot's candidate overlay ----
  # Greyed out (and unticked) when the data carries no Praat candidates, so
  # the control reads as "not applicable here" rather than as an option that
  # is on but does nothing. Same idiom as the GAMM tab's diagnostics button.
  # Re-renders only when candidate availability changes (i.e. on extraction),
  # at which point the box returns to its ticked default.
  output$fp_corr_candidates_toggle <- renderUI({
    cands <- if (is.null(fp_pitch_candidates)) NULL else fp_pitch_candidates()
    has_cands <- !is.null(cands) && length(cands) > 0
    cb <- checkboxInput("fp_corr_show_candidates",
                        "Top-3 Praat candidates on f0 plot",
                        value = has_cands)
    caption <- function(colour, ...) tags$div(
      style = sprintf("color:%s; font-size:0.72rem; font-style:italic; margin-top:-6px;",
                      colour), ...)
    if (has_cands) {
      tagList(cb, caption("#888",
        "Grey dots: 1 is the value Praat chose, 2 and 3 are its next ",
        "alternatives for that frame. Click one to apply it. Not every frame ",
        "has three candidates, and the unvoiced candidate is not numbered."))
    } else {
      tagList(
        # tagQuery reaches the <input> itself; tagAppendAttributes would put
        # the attribute on the wrapping form-group div, where it does nothing.
        # The browser only dims the box, not the label, so grey that too or
        # the row still reads as active.
        htmltools::tagQuery(cb)$
          find("input")$addAttrs(disabled = NA)$
          resetSelected()$
          find("label")$addAttrs(style = "color:#a0a0a0; cursor:not-allowed;")$
          allTags(),
        caption("#aaa",
          "Not available: this data carries no Praat candidates. Upload ",
          tags$code(".Pitch"), " files to enable it.")
      )
    }
  })
  outputOptions(output, "fp_corr_candidates_toggle", suspendWhenHidden = FALSE)

  # ---- Plot mark legend ----
  # Names every non-obvious mark on the f0 panel. Colours and sizes here
  # mirror the traces in output$fp_corr_plot; keep them in step if those
  # change. Entries that depend on data (candidates, flagged frames, ghost
  # markers) appear only once that data exists, so the strip stays short on
  # a plain .wav session.
  output$fp_corr_plot_legend <- renderUI({
    swatch <- function(css) tags$span(style = paste0(
      "display:inline-block; border-radius:50%; vertical-align:middle; ", css))
    item <- function(mark, text) tags$span(
      style = "display:inline-flex; align-items:center; gap:5px; margin-right:14px;",
      mark, tags$span(text))

    entries <- list(
      item(swatch("width:9px; height:9px; background:#5cb89a; border:1px solid #2c5f4f;"),
           "f0 value"),
      item(swatch("width:9px; height:9px; background:#1f6feb; border:1px solid #2c5f4f;"),
           "selected")
    )

    tok <- input$fp_corr_token
    cands <- if (is.null(fp_pitch_candidates)) NULL else fp_pitch_candidates()
    if (!is.null(cands) && !is.null(tok) && tok %in% names(cands)) {
      entries <- c(entries, list(item(
        tags$span(style = "display:inline-flex; align-items:center; gap:2px;",
          swatch("width:6px; height:6px; background:#777; opacity:0.75;"),
          tags$span(style = "font-size:0.72rem; color:#888;", "1 2 3")),
        "Praat candidates: 1 is Praat's own pick (click one to apply it)")))
    }

    frames_by_tok <- fp_flagged_frames()
    if (!is.null(frames_by_tok) && length(frames_by_tok) > 0) {
      entries <- c(entries, list(item(
        swatch("width:9px; height:9px; background:#d9534f; border:1px solid #2c5f4f;"),
        "sample-level flag (jump or carryover)")))
    }
    lowint_by_tok <- fp_lowint_frames()
    if (!is.null(lowint_by_tok) && length(lowint_by_tok) > 0) {
      entries <- c(entries, list(item(
        # Ring only: the amber ring is the mark and it can sit on any fill
        # (green normal, red flagged, blue selected), so the swatch shows no
        # particular dot colour.
        swatch("width:9px; height:9px; background:transparent; border:2px solid #e0a800;"),
        "sample-level flag (low intensity)")))
    }

    if (!is.null(edit_diff())) {
      entries <- c(entries, list(
        item(swatch(paste0("width:9px; height:9px; background:#5cb89a; ",
                           "border:1px solid #2c5f4f; ",
                           "box-shadow: 0 0 0 3px rgba(230,160,0,0.4);")),
             "edited frame"),
        item(swatch("width:9px; height:9px; background:transparent; border:1.6px solid #8a8a8a;"),
             "value before the edit")))
    }

    # Second line: what the flags amount to for THIS token, as a tinted box
    # in the same idiom as the edit-status / discard banners. Kept off the
    # key itself so the legend stays a simple key; this is where "no red
    # dots" is disambiguated (clean vs flagged-at-token-level, where the
    # whole contour needs a look rather than particular frames). Amber for
    # any flagged state, green for the all-clear.
    tok_line <- NULL
    if (!is.null(frames_by_tok) && length(frames_by_tok) > 0 &&
        !is.null(tok) && nzchar(tok)) {
      key <- make_corr_key(tok, isTRUE(input$fp_corr_strip_ext))
      n_fl <- if (key %in% names(frames_by_tok)) nrow(frames_by_tok[[key]]) else 0L
      n_li <- if (!is.null(lowint_by_tok) && key %in% names(lowint_by_tok))
                length(lowint_by_tok[[key]]) else 0L
      flagged_set <- fp_flagged_tokens()
      tok_flagged <- !is.null(flagged_set) &&
        key %in% make_corr_key(flagged_set, isTRUE(input$fp_corr_strip_ext))
      classes <- {
        m <- fp_flag_types()
        if (!is.null(m) && key %in% names(m)) m[[key]] else character(0)
      }
      flag_box <- function(bg, border, colr, ic, ...) tags$div(
        style = sprintf(paste(
          "background:%s; border-left:3px solid %s; color:%s;",
          "padding:6px 12px; margin:0 0 8px 0; border-radius:4px;",
          "font-size:0.82rem; line-height:1.55;"), bg, border, colr),
        icon(ic), " ", ...)
      # Flags are screens, not verdicts; say so wherever a flag is reported.
      # A block div, so the reminder sits on its own line under the counts.
      not_a_verdict <- tags$div(style = "opacity:0.85; margin-top:3px;",
        nows(tags$em("Flags are leads, not errors"),
             ": verify by eye and ear before editing."))
      # Box colour: light coral (dot-red border) whenever the token is
      # flagged, at frame or token level; amber when the only signal is the
      # advisory low-intensity ring; green for the all-clear.
      coral <- function(...) flag_box("#fdf3f2", "#d9534f", "#7a2e26", "flag", ...)
      amber <- function(...) flag_box("#fff8e1", "#e0a800", "#6b5310", "flag", ...)
      tok_line <- if (n_fl > 0) {
        coral(
          nows(tags$strong("This token: "),
               sprintf("%d flagged frame%s", n_fl, if (n_fl == 1) "" else "s"),
               if (n_li > 0) sprintf(", %d low-intensity frame%s", n_li,
                                     if (n_li == 1) "" else "s"),
               if (length(classes) > 0)
                 paste0(" (", paste(classes, collapse = ", "), ")"),
               "."),
          not_a_verdict)
      } else if (tok_flagged) {
        coral(
          nows(tags$strong("This token: "),
               "no flagged frames, but it is flagged at token level",
               if (length(classes) > 0)
                 paste0(" (", paste(classes, collapse = ", "), ")"),
               ", so look at the whole contour rather than particular ",
               "frames."),
          not_a_verdict)
      } else if (n_li > 0) {
        amber(
          nows(tags$strong("This token: "),
               sprintf("not flagged; %d low-intensity frame%s where the f0 is less reliable.",
                       n_li, if (n_li == 1) "" else "s")))
      } else {
        flag_box("#e8f5f0", "#78c2ad", "#2c5f4f", "circle-check",
                 nows(tags$strong("This token: "),
                      "nothing flagged by Inspect."))
      }
    }

    tagList(
      tags$p(style = paste("color:#888; font-size:0.82rem; margin:0 0 6px 0;",
                           "line-height:1.9; display:flex; flex-wrap:wrap;",
                           "align-items:center;"),
        tags$strong(style = "margin-right:8px;", "Marks:"), entries),
      tok_line)
  })

  # Banner shown above the plot when the current token has been discarded
  # (whole-token drop). Complements the ✗ picker marker so the state is
  # visible while actually looking at the token.
  output$fp_corr_dropped_status <- renderUI({
    tok <- input$fp_corr_token
    if (is.null(tok) || !nzchar(tok) || !(tok %in% fp_dropped())) return(NULL)
    tags$div(
      style = paste(
        "background: #fdecea;",
        "border-left: 3px solid #d9534f;",
        "padding: 8px 12px;",
        "margin: 8px 0;",
        "border-radius: 4px;",
        "font-size: 0.88rem;",
        "color: #5a1f1a;"
      ),
      icon("ban"), " ",
      tags$strong("This token is discarded."),
      " Its f0 values are kept and it stays in the downloads with ",
      tags$code("token_dropped = TRUE"), " (drop those rows in your ",
      "analysis), or click ", tags$strong("Restore token"),
      " in the sidebar to keep it."
    )
  })

  # Helper: push a snapshot of the current corrected contour onto the undo stack
  push_history <- function(tok, snapshot) {
    h <- fp_history()
    stack <- if (tok %in% names(h)) h[[tok]] else list()
    stack[[length(stack) + 1]] <- snapshot
    if (length(stack) > 50) stack <- tail(stack, 50)  # cap depth
    h[[tok]] <- stack
    fp_history(h)
  }

  # Helper: apply an edit fn to selected indices for current token
  # action  : short verb shown in the Edit log (e.g., "Halve", "Smooth")
  # details : extra context (e.g., "median, window=3")  — optional
  apply_edit <- function(edit_fn, action, details = "") {
    tok <- input$fp_corr_token
    sel <- selected_indices()
    if (length(sel) == 0) {
      showNotification("Select one or more f0 points first (click or box-select on the plot).",
                       type = "warning", duration = 4)
      return()
    }
    cur <- current_f0()
    if (is.null(cur)) return()
    push_history(tok, cur)
    new_df <- edit_fn(cur, sel)
    corr <- fp_corrections()
    corr[[tok]] <- new_df
    fp_corrections(corr)
    # Capture which frames were edited and their within-token times for the log
    sel_sorted <- sort(sel)
    times_at_sel <- if ("time" %in% names(cur)) cur$time[sel_sorted] else numeric(0)
    log_edit(tok, action, length(sel), details,
             indices = sel_sorted, times = times_at_sel, n_total = nrow(cur))
    showNotification(sprintf("%s applied to %d frame(s).", action, length(sel)),
                     type = "message", duration = 2)
  }

  # Selected point indices, derived from plotly events.
  # Box/lasso (plotly_selected) and single click (plotly_click) BOTH set the
  # selection, and whichever fired most recently wins. The previous rule
  # ("a live box selection always beats the click") meant that after any
  # box-select, clicking a single dot silently kept the stale box selection:
  # Delete then hit the old frames -- often already-NA ones -- which read as
  # "the Delete button sometimes does nothing". plotly only nulls the
  # selection input on an explicit deselect (double-click / the q key),
  # never on a plain click, so recency has to be tracked on our side.
  fp_selected <- reactiveVal(integer(0))

  # Frame indices carried in an event's customdata; NULL when it has none.
  # Defensive against malformed payloads (plotly sends "NA" as JSON for
  # empty events, which Shiny can't parse cleanly), and against clicks on
  # "cand_..." candidate markers, which must not touch the frame selection
  # (the pick-candidate flow reads it).
  event_frames <- function(ev) {
    if (is.null(ev) || !is.data.frame(ev) || nrow(ev) == 0 ||
        !"customdata" %in% names(ev)) return(NULL)
    cd <- suppressWarnings(as.integer(ev$customdata))
    cd <- cd[!is.na(cd)]
    if (length(cd) == 0) return(NULL)
    unique(cd)
  }

  # suppressWarnings() silences plotly's startup-time "event not
  # registered" warning. The event handlers ARE registered via
  # plotly::event_register() in the renderPlotly block, but the plot
  # is built lazily, so these may evaluate before the plot has had a
  # chance to register. Once the user navigates to the F0 Correction
  # tab and the plot renders, registration takes hold and the
  # event_data calls return real selections.
  # priority = "event": the default ("input") keeps the last value in a
  # deduplicating store, so clicking the same dot (or boxing the same dots)
  # again after a waveform drag or TextGrid click had changed the selection
  # was silently ignored, and edits hit the old frames.
  corr_event <- function(event) {
    tryCatch(
      suppressWarnings(plotly::event_data(event, source = "fp_corr_plot", priority = "event")),
      error = function(e) NULL
    )
  }

  observeEvent(corr_event("plotly_selected"), {
    ev <- corr_event("plotly_selected")
    if (is.null(ev)) { fp_selected(integer(0)); return() }  # deselect / q key
    sel <- event_frames(ev)
    if (!is.null(sel)) fp_selected(sel)
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  observeEvent(corr_event("plotly_click"), {
    ev <- corr_event("plotly_click")
    if (is.null(ev)) { fp_selected(integer(0)); return() }  # deselect / q key
    sel <- event_frames(ev)
    if (!is.null(sel)) fp_selected(sel)
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  # A drag on the waveform or a click on a TextGrid interval selects every
  # dot in that time span; an f0 box that holds no dots clears the frame
  # selection (its band still plays). window.fpPlay sends the frames
  # (possibly none), so the dots picked for editing stay inside the grey band.
  observeEvent(input$fp_corr_span_frames, {
    # Frames picked on the previous token's plot while the next one loads
    # would land on the wrong rows.
    if (!identical(input$fp_corr_span_frames$token, input$fp_corr_token)) return()
    fr <- suppressWarnings(as.integer(unlist(input$fp_corr_span_frames$frames)))
    fp_selected(unique(fr[!is.na(fr)]))
  })

  # A fresh token starts with nothing selected: the event inputs are keyed
  # to the plot source, not the token, so without this the previous token's
  # selection would silently map onto the same row numbers of the new
  # contour.
  observeEvent(input$fp_corr_token, fp_selected(integer(0)), ignoreInit = TRUE)

  selected_indices <- reactive(fp_selected())

  # ---- Sidebar ----
  # We render the sidebar ONCE per session, with an empty/placeholder dropdown.
  # An observer (below) updates the dropdown's choices via updateSelectInput()
  # as filtered_tokens() changes — so uploading the flagged-tokens CSV updates
  # the token list WITHOUT re-rendering (and therefore resetting) the sidebar,
  # the open <details> drawer, or the fileInput element.
  #
  # suspendWhenHidden = FALSE is required: this uiOutput lives inside a
  # conditionalPanel and Shiny does not always call bindAll() on the new
  # content when the panel becomes visible, leaving input$fp_corr_token
  # unregistered. Eager rendering side-steps that.
  #
  # Plain (non-selectize) select is also intentional — selectize caused
  # brittle Shiny bind state on first render of dynamic content.
  output$ui_fp_correction <- renderUI({
    token_choices  <- c("(run F0 Extraction first)" = "")
    token_selected <- ""
    tagList(
      # ---- Per-group styling (injected once per re-render of this sidebar) ----
      tags$style(HTML("
        .fp-edit-group {
          background: #f7faf9;
          border-left: 3px solid #78c2ad;
          padding: 6px 10px 8px 10px;
          margin-top: 8px;
          border-radius: 3px;
        }
        .fp-edit-group-label {
          font-size: 0.72rem;
          text-transform: uppercase;
          letter-spacing: 0.6px;
          color: #4a7868;
          font-weight: 700;
          margin-bottom: 5px;
        }
        .fp-edit-row {
          display: flex; gap: 4px; flex-wrap: wrap; align-items: center;
        }
        .fp-edit-meta { font-size: 0.80rem; color: #666; }
      ")),

      # ---- Token + progress + nav ----
      selectInput("fp_corr_token", "Token:",
                  choices = token_choices, selected = token_selected,
                  selectize = FALSE),
      tags$div(style = "color: #888; font-size: 0.72rem; margin-top: -8px; margin-bottom: 4px; font-style: italic; line-height: 1.45;",
        HTML(paste(
          "<strong>✎</strong> = has edited frames (this session, or from a previously uploaded corrected CSV);",
          "<strong>✗</strong> = discarded (whole token; kept in downloads with <code>token_dropped = TRUE</code>);",
          "<strong>●</strong> = has frame-level f0 artefact flags from the Inspect tab.",
          "Unprefixed tokens are flagged for out-of-range values only (look at the whole contour) or haven't been edited yet.",
          sep = "<br>"))),
      verbatimTextOutput("fp_corr_progress", placeholder = TRUE),
      div(style = "display:flex; gap:4px; align-items:center; margin-top: 6px;",
        actionButton("fp_corr_prev", HTML("&#9664;"),
                     title = "Previous token  (,)"),
        actionButton("fp_corr_next", HTML("&#9654;"),
                     title = "Next token  (.)")
      ),

      # ---- Speaker / tone filter (collapsible, optional) ----
      # Reads the metadata added in F0 Extraction and the per-token columns
      # of an f0 CSV loaded there, so it needs no upload, then the
      # Inspect-tab CSV of the drawer below. All filters AND together.
      tags$details(style = "margin-top: 8px; margin-bottom: 4px;",
        tags$summary(style = "cursor:pointer; font-size: 0.85rem; color: #4a7868; font-weight: 600;",
                     icon("filter"), " Filter by speaker or tone"),
        div(style = "padding: 6px 0 0 0;",
          uiOutput("fp_corr_group_source_note"),
          uiOutput("fp_corr_speaker_col_picker"),
          uiOutput("fp_corr_speaker_keep_picker"),
          uiOutput("fp_corr_tone_col_picker"),
          uiOutput("fp_corr_tone_keep_picker")
        )
      ),

      # ---- Artefact filter (collapsible, optional) ----
      # Needs an uploaded Inspect-tab CSV: flagged-token subset, flag types
      # and the bulk discard.
      tags$details(style = "margin-top: 4px; margin-bottom: 4px;",
        tags$summary(style = "cursor:pointer; font-size: 0.85rem; color: #4a7868; font-weight: 600;",
                     icon("triangle-exclamation"), " Filter by potential f0 artefacts"),
        div(style = "padding: 6px 0 0 0;",
          fileInput("fp_corr_flagged_csv", NULL,
                    accept = c(".csv", "text/csv"),
                    placeholder = "Upload Inspect-tab CSV"),
          tags$div(style = "color: #888; font-size: 0.72rem; font-style: italic; margin-top: -8px; margin-bottom: 6px;",
            HTML("Either the <strong>full</strong> or the <strong>flagged-only</strong> ",
                 "download from the Inspect tab works.")),
          uiOutput("fp_corr_flagged_col_picker"),
          uiOutput("fp_corr_flag_type_picker"),
          checkboxInput("fp_corr_only_flagged",
                        "Only show flagged tokens", value = FALSE),
          # Bulk triage: discard every Inspect-flagged token in one click,
          # then step through them and Restore the ones worth repairing.
          # Rendered only once a flagged set has been identified.
          uiOutput("fp_corr_bulk_discard_ui")
        )
      ),

      # ---- Edit-status filter (independent, always available) ----
      # Works whether or not a CSV has been uploaded. Pairs with the ✎
      # marker: "Only unedited" lets the user resume work, either from
      # mid-session or from a re-uploaded corrected CSV.
      tags$details(style = "margin-top: 4px; margin-bottom: 4px;",
        tags$summary(style = "cursor:pointer; font-size: 0.85rem; color: #4a7868; font-weight: 600;",
                     icon("pen-to-square"), " Filter by edit / discard status"),
        div(style = "padding: 6px 0 2px 0;",
          radioButtons("fp_corr_edit_filter",
                       label = NULL,
                       choices = c("All tokens"     = "all",
                                   "Only unedited"  = "unedited",
                                   "Only edited"    = "edited"),
                       selected = "all",
                       inline = TRUE),
          # Discard-status filter: "Only discarded" reviews what a bulk
          # discard marked; "Only kept" hides discarded tokens from further
          # editing passes. ANDs with the edit-status radio above.
          radioButtons("fp_corr_drop_filter",
                       label = NULL,
                       choices = c("Kept + discarded" = "all",
                                   "Only kept"        = "kept",
                                   "Only discarded"   = "discarded"),
                       selected = "all",
                       inline = TRUE)
        )
      ),

      # ---- Clear all filters (resets both drawers in one click) ----
      tags$div(style = "margin-top: 4px;",
        actionButton("fp_corr_clear_filters", "Clear filters",
                     icon = icon("filter-circle-xmark"),
                     title = "Reset all filters. An uploaded CSV stays loaded.",
                     class = "btn-sm")
      ),

      tags$hr(),

      # ---- Edit section heading ----
      h5("F0 Correction"),

      # ---- Selection readout ----
      verbatimTextOutput("fp_corr_selection_text", placeholder = TRUE),

      # ---- Group 1: Quick edits ----
      div(class = "fp-edit-group",
        div(class = "fp-edit-group-label", "Quick edits"),
        div(class = "fp-edit-row",
          actionButton("fp_corr_halve",  "÷ 2",    icon = icon("arrow-down"),
                       title = "Halve f0 (fix octave doubling)"),
          actionButton("fp_corr_double", "× 2",    icon = icon("arrow-up"),
                       title = "Double f0 (fix octave halving)"),
          actionButton("fp_corr_delete", "Delete", icon = icon("trash"),
                       title = "Set selected frame(s) to NA")
        )
      ),

      # ---- Group 2: Smooth ----
      div(class = "fp-edit-group",
        div(class = "fp-edit-group-label", "Smooth"),
        div(class = "fp-edit-row",
          actionButton("fp_corr_smooth", "Smooth", icon = icon("broom"),
                       title = "Replace each selected frame with a centered window aggregate (median or mean)"),
          selectInput("fp_corr_smooth_method", NULL,
                      choices = c("median" = "median", "mean" = "mean"),
                      selected = "median", width = "90px"),
          tags$span(class = "fp-edit-meta",
                    title = "Number of consecutive frames (centered on the selected frame) the median/mean is computed over.",
                    "window:"),
          selectInput("fp_corr_smooth_window", NULL,
                      choices = c("3" = 3, "5" = 5, "7" = 7),
                      selected = 3, width = "70px")
        )
      ),

      # ---- Group 3: Interpolate / Extrapolate ----
      div(class = "fp-edit-group",
        div(class = "fp-edit-group-label", "Interpolate / Extrapolate"),
        div(class = "fp-edit-row",
          actionButton("fp_corr_interp", "Interpolate", icon = icon("wave-square"),
                       title = "Replace each selected frame by a fit through the N nearest non-selected valid frames"),
          selectInput("fp_corr_interp_method", NULL,
                      choices = c("linear"   = "linear",
                                  "parabola" = "parabola",
                                  "spline"   = "spline"),
                      selected = "linear", width = "100px"),
          tags$span(class = "fp-edit-meta",
                    title = "Number of nearest non-selected valid frames used as anchors for the fit. 'all' uses every valid frame.",
                    "window:"),
          selectInput("fp_corr_interp_window", NULL,
                      choices = c("2" = 2, "3" = 3, "5" = 5, "7" = 7, "all" = -1),
                      selected = 2, width = "70px")
        )
      ),

      # ---- Group 4: Manual entry ----
      div(class = "fp-edit-group",
        div(class = "fp-edit-group-label", "Manual entry"),
        div(class = "fp-edit-row",
          tags$span(class = "fp-edit-meta", "Set to (Hz):"),
          numericInput("fp_corr_manual_value", NULL, value = NA,
                       min = 30, max = 800, width = "100px"),
          actionButton("fp_corr_manual_apply", "Apply", icon = icon("check"))
        )
      ),

      # ---- Group 5: Praat candidates ----
      # Picking a candidate writes to the contour, pushes undo history and
      # logs an edit row, so it belongs with the edit groups rather than
      # under Display (where it used to sit). The body is rendered by
      # fp_corr_candidates_ui: the candidate list when the current token
      # came from a .Pitch file, otherwise a short hint that the option
      # exists, so wav-only users can discover it.
      div(class = "fp-edit-group",
        div(class = "fp-edit-group-label", "Praat candidates"),
        uiOutput("fp_corr_candidates_ui")
      ),

      # ---- Group 6: Whole token ----
      # Discard drops the whole token instead of repairing frames; Restore
      # brings it back. The button toggles with the current token's state
      # (rendered in fp_corr_discard_ui).
      div(class = "fp-edit-group",
        div(class = "fp-edit-group-label", "Whole token"),
        div(class = "fp-edit-row",
          uiOutput("fp_corr_discard_ui")
        )
      ),

      # ---- Group 7: Note for the next edit ----
      # Free text saved (as the `note` column) with the Edit log row of the
      # NEXT edit or discard, then cleared so it cannot leak onto later,
      # unrelated actions. The prime use case is recording WHY: a reason to
      # discard a token, or why frames were removed.
      div(class = "fp-edit-group",
        div(class = "fp-edit-group-label", "Note (optional)"),
        textAreaInput("fp_corr_edit_note", NULL, value = "",
                      rows = 2, resize = "vertical", width = "100%",
                      placeholder = "Why this edit / discard? e.g. creaky tail, f0 untrackable"),
        tags$div(style = "color:#888; font-size:0.72rem; font-style:italic; margin-top:-6px;",
          "Saved with the next edit as the ", tags$code("note"),
          " column of the Edit log, then cleared.")
      ),

      # ---- Undo (separated from edit groups) ----
      div(style = "margin-top: 12px;",
        actionButton("fp_corr_undo", "Undo last edit",
                     icon = icon("rotate-left"))
      ),

      tags$hr(),
      tags$strong("Display:"),
      div(style = "margin-top: 4px;",
        checkboxInput("fp_corr_show_pulses",
                      "Glottal pulses on waveform",
                      value = FALSE),
        uiOutput("fp_corr_candidates_toggle")
      ),

      tags$hr(),
      h5("Download"),
      div(style = "display:flex; gap:6px; flex-wrap: wrap;",
        downloadButton("fp_corr_download_current", "Current token"),
        downloadButton("fp_corr_download_all",     "All tokens")
      ),
      tags$small(style = "color:#888; display:block; margin-top:4px; line-height: 1.5;",
        HTML(paste0(
          "<strong>Current token</strong> &rarr; <code>&lt;token&gt;_f0.csv</code><br>",
          "<strong>All tokens</strong> &rarr; <code>all_correctedf0.csv</code><br>",
          "Both include the landmark and metadata columns set up in ",
          "<strong>F0 Extraction</strong>. ",
          "Discarded tokens stay in both files, marked ",
          "<code>token_dropped = TRUE</code>. Drop those rows in your ",
          "analysis, e.g. <code>subset(d, !token_dropped)</code>.")))
    )
  })
  # Eager render so Shiny binds the selectInput even before the conditional
  # panel becomes visible (avoids unbound input$fp_corr_token).
  outputOptions(output, "ui_fp_correction", suspendWhenHidden = FALSE)
  # NOTE: outputOptions for the filter-drawer child uiOutputs
  # (fp_corr_flagged_col_picker, _speaker_col_picker, etc.) is set further
  # down, *after* each output$... <- renderUI(...) is defined. Setting
  # them here errors with "not in list of output objects".

  # Keep the token dropdown in sync with filtered_tokens() WITHOUT re-rendering
  # the sidebar. The currently-selected token is preserved if it still appears
  # in the new filtered list; otherwise we fall back to the first token.
  # Display labels are prefixed with small symbols so users can see at a
  # glance which tokens they have already edited (✎) and which carry
  # per-frame flags from the Inspect tab (●). Underlying values stay as
  # plain token names so all downstream matching logic keeps working.
  # Re-fires when fp_edit_log changes so the ✎ marker appears / disappears
  # as the user edits or undoes.
  observe({
    toks <- filtered_tokens()
    if (length(toks) == 0) {
      df <- fp_f0_data()
      placeholder <- if (is.null(df) || nrow(df) == 0) {
        "(run F0 Extraction first)"
      } else {
        "(no tokens match active filters)"
      }
      updateSelectInput(session, "fp_corr_token",
                        choices  = setNames("", placeholder),
                        selected = "")
      return()
    }

    # Tokens that have at least one edit, either in this session OR
    # carried over from a previously uploaded corrected CSV (see the
    # edited_tokens_set() reactive for details).
    edited_set  <- edited_tokens_set()
    dropped_set <- fp_dropped()

    # Tokens that have per-frame flags from an uploaded Inspect-tab CSV.
    frames_by_tok <- fp_flagged_frames()
    strip_ext     <- isTRUE(input$fp_corr_strip_ext)
    tok_keys      <- if (!is.null(frames_by_tok) && length(frames_by_tok) > 0)
                       make_corr_key(toks, strip_ext)
                     else
                       character(length(toks))
    flagged_set   <- if (!is.null(frames_by_tok)) names(frames_by_tok) else character(0)

    labels <- vapply(seq_along(toks), function(i) {
      tok      <- toks[i]
      key      <- tok_keys[i]
      prefix   <- ""
      if (tok %in% dropped_set)       prefix <- paste0(prefix, "✗ ")
      if (tok %in% edited_set)        prefix <- paste0(prefix, "✎ ")
      if (key %in% flagged_set)       prefix <- paste0(prefix, "● ")
      paste0(prefix, tok)
    }, character(1))
    named_choices <- setNames(toks, labels)

    current  <- isolate(input$fp_corr_token)
    selected <- if (!is.null(current) && nzchar(current) && current %in% toks) {
      current
    } else {
      # The current token just left the filtered list (typically: Restore
      # under "Only discarded", or a filter change). Advance to the nearest
      # token that FOLLOWED it in the previous list, so triage loops keep
      # moving forward instead of snapping back to the first token.
      pos <- if (!is.null(current)) match(current, fp_prev_tokens) else NA
      nxt <- if (!is.na(pos)) {
        after <- fp_prev_tokens[-seq_len(pos)]
        cand  <- toks[toks %in% after]
        if (length(cand) > 0) cand[1] else toks[length(toks)]
      } else {
        toks[1]
      }
      nxt
    }
    fp_prev_tokens <<- toks
    updateSelectInput(session, "fp_corr_token",
                      choices  = named_choices,
                      selected = selected)
  })

  # Prev / Next handlers — step through the *filtered* token list, wrap at ends
  observeEvent(input$fp_corr_prev, {
    tokens <- filtered_tokens()
    if (length(tokens) == 0) return()
    idx <- match(input$fp_corr_token, tokens)
    new <- if (is.na(idx) || idx <= 1) length(tokens) else idx - 1
    updateSelectInput(session, "fp_corr_token", selected = tokens[new])
  })
  observeEvent(input$fp_corr_next, {
    tokens <- filtered_tokens()
    if (length(tokens) == 0) return()
    idx <- match(input$fp_corr_token, tokens)
    new <- if (is.na(idx) || idx >= length(tokens)) 1 else idx + 1
    updateSelectInput(session, "fp_corr_token", selected = tokens[new])
  })

  # ---- Flagged-token filter handlers ----
  # Clear filters: reset all filter inputs back to "off" state, but keep the
  # CSV uploaded so the user can re-enable filtering without re-uploading.
  observeEvent(input$fp_corr_clear_filters, {
    updateSelectInput(session,     "fp_corr_speaker_col", selected = "")
    updateSelectInput(session,     "fp_corr_tone_col",    selected = "")
    updateCheckboxInput(session,   "fp_corr_only_flagged", value = FALSE)
    updateRadioButtons(session,    "fp_corr_edit_filter", selected = "all")
    updateRadioButtons(session,    "fp_corr_drop_filter", selected = "all")
    updateCheckboxGroupInput(session, "fp_corr_flag_types",
                             selected = fp_flag_type_levels())
    # Confirm the effect explicitly: the selected token stays put after a clear,
    # so report how many tokens are now visible to make it obvious the filters
    # lifted (the alternative reads as "nothing happened").
    df <- fp_f0_data()
    n_all <- if (is.null(df)) 0L else length(unique(as.character(df$token)))
    showNotification(
      sprintf("Filters cleared. Now showing all %d token%s%s.",
              n_all, if (n_all == 1L) "" else "s",
              if (!is.null(fp_flagged_raw())) " (the uploaded CSV stays loaded)" else ""),
      type = "message", duration = 4)
  })

  observeEvent(input$fp_corr_flagged_csv, {
    req(input$fp_corr_flagged_csv)
    fi <- input$fp_corr_flagged_csv
    df <- tryCatch(
      read_csv_utf8(fi$datapath, stringsAsFactors = FALSE, name = fi$name),
      error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 10)
        NULL
      }
    )
    if (is.null(df)) return()
    if (ncol(df) == 0) {
      showNotification("Could not read flagged-tokens CSV.",
                       type = "warning", duration = 4)
      return()
    }
    note <- attr(df, "encoding_note")
    if (!is.null(note)) showNotification(note, type = "warning", duration = 10)
    fp_flagged_raw(df)
    showNotification(sprintf("Loaded CSV: %d rows, %d columns. Pick the token variable below.",
                             nrow(df), ncol(df)),
                     type = "message", duration = 4)
  })

  output$fp_corr_flagged_col_picker <- renderUI({
    df <- fp_flagged_raw()
    if (is.null(df)) return(NULL)
    cols <- names(df)
    default <- if ("token" %in% cols) "token"
               else if ("token_id" %in% cols) "token_id"
               else cols[1]
    tagList(
      selectInput("fp_corr_flagged_col",
                  "Token ID variable (match key)",
                  choices = cols, selected = default, width = "100%"),
      tags$div(style = "color: #888; font-size: 0.75rem; margin-top: -8px; margin-bottom: 6px; font-style: italic;",
        "Values of this variable must match the audio file basenames ",
        "(e.g. ", tags$code("S01_T1_001"), " for ", tags$code("S01_T1_001.wav"), ")."),
      checkboxInput("fp_corr_strip_ext",
                    "Strip file extensions when matching",
                    value = TRUE)
    )
  })

  # ---- Speaker / tone filter: where its variables come from ----
  # Read in this order, so the filter needs no upload when F0 Extraction
  # has them: the metadata added in F0 Extraction, one row per extracted
  # token (NULL when there is none, or it matches no token); the columns of
  # an f0 CSV loaded there that hold one value per token, such as those of a
  # resumed all_correctedf0.csv; the uploaded Inspect-tab CSV. A variable in
  # more than one is read from the first.
  corr_meta <- reactive({
    md <- if (is.function(fp_token_metadata)) fp_token_metadata() else NULL
    if (is.null(md) || nrow(md) == 0 || !("token" %in% names(md)) ||
        !isTRUE(attr(md, "matched") > 0)) return(NULL)
    md
  })
  corr_file <- reactive({
    fc <- if (is.function(fp_file_columns)) fp_file_columns() else NULL
    if (is.null(fc) || nrow(fc) == 0 || !("token" %in% names(fc)) || ncol(fc) < 2) return(NULL)
    fc
  })
  meta_vars <- function(md) if (is.null(md)) character(0) else setdiff(names(md), "token")
  group_vars <- reactive({
    raw <- fp_flagged_raw()
    unique(c(meta_vars(corr_meta()), meta_vars(corr_file()), if (!is.null(raw)) names(raw)))
  })

  # The value of `col` for each extracted token, named by token: NA where
  # the token has no row or an empty value. NULL when no source has `col`.
  # The sources are checked in order, so a variable F0 Extraction holds
  # does not depend on the Inspect-tab CSV and its pickers.
  group_values_of <- function(col) {
    df <- fp_f0_data()
    if (is.null(df) || is.null(col) || !nzchar(col)) return(NULL)
    toks <- unique(as.character(df$token))
    pick <- function(tok, val, key_of) {
      ok  <- !is.na(tok) & !is.na(val) & nzchar(trimws(val))
      tok <- key_of(tok[ok]); val <- val[ok]
      first <- !duplicated(tok)   # one row per token: the CSV has one per frame
      stats::setNames(val[first][match(key_of(toks), tok[first])], toks)
    }
    md <- corr_meta()
    if (col %in% meta_vars(md))
      return(pick(as.character(md$token), as.character(md[[col]]), identity))
    fc <- corr_file()
    if (col %in% meta_vars(fc))
      return(pick(as.character(fc$token), as.character(fc[[col]]), identity))
    raw <- fp_flagged_raw()
    key <- input$fp_corr_flagged_col
    if (is.null(raw) || !(col %in% names(raw)) || is.null(key) || !(key %in% names(raw)))
      return(NULL)
    strip <- isTRUE(input$fp_corr_strip_ext)
    pick(as.character(raw[[key]]), as.character(raw[[col]]),
         function(x) make_corr_key(x, strip))
  }
  corr_speaker_values <- reactive(group_values_of(input$fp_corr_speaker_col))
  corr_tone_values    <- reactive(group_values_of(input$fp_corr_tone_col))
  # Tokens with no value for the variable, in the keep-lists and the
  # discard breakdown
  NO_GROUP <- "(no metadata)"

  output$fp_corr_group_source_note <- renderUI({
    md     <- if (is.function(fp_token_metadata)) fp_token_metadata() else NULL
    has_md <- !is.null(corr_meta())
    from <- c(if (has_md) "the metadata added in F0 Extraction",
              if (!is.null(corr_file()))
                if (has_md) "the f0 CSV loaded there" else "the f0 CSV loaded in F0 Extraction",
              if (!is.null(fp_flagged_raw())) "the Inspect-tab CSV below")
    srcs <- if (length(from) > 1)
      paste(paste(from[-length(from)], collapse = ", "), "and", from[length(from)])
    else from
    more <- if (length(from) == 2) " A variable in both is read from the first."
            else if (length(from) > 2) " A variable in more than one is read from the first."
            else ""
    txt <- if (!is.null(md) && !has_md)
      paste0("The metadata added in F0 Extraction matches none of the extracted ",
             "tokens. Check its filename column there.",
             if (length(from)) paste0(" The variables come from ", srcs, ".", more))
    else if (length(from))
      paste0("From ", srcs, ".", more)
    else
      paste("Add metadata in F0 Extraction, from the filenames or a CSV, and its",
            "variables show here. An Inspect-tab CSV uploaded below works too.")
    tags$div(style = "color: #888; font-size: 0.75rem; font-style: italic; margin-bottom: 6px;", txt)
  })

  # A variable picker guesses its variable while the user has not picked
  # one, so a guess follows the choices (say, filename parts named after the
  # first render). A pick of the user's, "(none)" included, is kept when the
  # choices change, as long as it is still one of them. `auto_pick` holds
  # what each picker last chose by itself.
  auto_pick <- new.env()
  group_col_picker <- function(id, label, pattern) {
    vars <- group_vars()
    if (length(vars) == 0) return(NULL)
    cur   <- isolate(input[[id]])
    guess <- vars[grepl(pattern, vars, ignore.case = TRUE)]
    guess <- if (length(guess)) guess[1] else ""
    users <- !is.null(cur) && !identical(cur, auto_pick[[id]]) && (cur == "" || cur %in% vars)
    sel <- if (users) cur else guess
    if (!users) auto_pick[[id]] <- sel
    selectInput(id, label, choices = c("(none)" = "", vars), selected = sel, width = "100%")
  }
  # Keep-list for one variable: its values over the extracted tokens, all
  # ticked, then "(no metadata)" when some tokens have no value.
  group_keep_picker <- function(id, label, v, tone = FALSE) {
    if (is.null(v)) return(NULL)
    lv   <- unique(v[!is.na(v)])
    levs <- if (tone) sort_tones(lv) else sort(lv)   # tones in the F0 Analysis order
    if (anyNA(v)) levs <- c(levs, NO_GROUP)
    checkboxGroupInput(id, label, choices = levs, selected = levs, inline = TRUE)
  }

  output$fp_corr_speaker_col_picker <- renderUI(
    group_col_picker("fp_corr_speaker_col", "Speaker variable (optional)",
                     "^(speaker|spk|talker|subject|participant)$"))
  output$fp_corr_speaker_keep_picker <- renderUI(
    group_keep_picker("fp_corr_speaker_keep", "Keep speakers:", corr_speaker_values()))
  output$fp_corr_tone_col_picker <- renderUI(
    group_col_picker("fp_corr_tone_col", "Tone category variable (optional)",
                     "^(tone|tone_cat|tonecat|category|tonal_category)$"))
  output$fp_corr_tone_keep_picker <- renderUI(
    group_keep_picker("fp_corr_tone_keep", "Keep tones:", corr_tone_values(), tone = TRUE))

  # ---- Flag-type keep-list (only when the CSV carries flag_notes) ----
  output$fp_corr_flag_type_picker <- renderUI({
    levs <- fp_flag_type_levels()
    if (length(levs) == 0) return(NULL)
    tagList(
      checkboxGroupInput("fp_corr_flag_types", "Keep flag types:",
                         choices = levs, selected = levs),
      tags$div(style = "color: #888; font-size: 0.72rem; font-style: italic; margin-top: -8px; margin-bottom: 6px;",
        "Untick a type to work one artefact at a time. Tokens carrying none ",
        "of the ticked types are hidden, and ",
        tags$strong("Discard all flagged tokens"),
        " then acts only on the ticked types. Unticking everything is ",
        "treated as no filter.")
    )
  })

  # The filter drawer's child uiOutputs sit inside a <details> element that is
  # closed on first render. Without suspendWhenHidden = FALSE, Shiny suspends
  # them and skips re-evaluation when fp_flagged_raw() (CSV upload) or the
  # F0 Extraction metadata updates, so the speaker / tone pickers never appear.
  outputOptions(output, "fp_corr_flagged_col_picker",  suspendWhenHidden = FALSE)
  outputOptions(output, "fp_corr_group_source_note",   suspendWhenHidden = FALSE)
  outputOptions(output, "fp_corr_speaker_col_picker",  suspendWhenHidden = FALSE)
  outputOptions(output, "fp_corr_speaker_keep_picker", suspendWhenHidden = FALSE)
  outputOptions(output, "fp_corr_tone_col_picker",     suspendWhenHidden = FALSE)
  outputOptions(output, "fp_corr_tone_keep_picker",    suspendWhenHidden = FALSE)
  outputOptions(output, "fp_corr_flag_type_picker",    suspendWhenHidden = FALSE)

  # Normalised token keys carrying at least one of the ticked flag types, or
  # NULL when the selection imposes no restriction: no flag_notes in the CSV,
  # every type ticked, or none ticked (Shiny reports an empty checkbox group
  # as NULL, and "show nothing" would be a confusing reading of that).
  flag_type_keys <- reactive({
    levs <- fp_flag_type_levels()
    sel  <- input$fp_corr_flag_types
    if (length(levs) == 0 || is.null(sel) || setequal(sel, levs)) return(NULL)
    m <- fp_flag_types()
    if (is.null(m) || length(m) == 0) return(character(0))
    names(m)[vapply(m, function(cl) any(cl %in% sel), logical(1))]
  })

  # ---- Whole-token discard: toggle button + restore-all ----
  # The main button reflects the current token's state (Discard ↔ Restore);
  # "Restore all" appears once anything is discarded. A re-rendered
  # actionButton resets its input value to 0, which observeEvent ignores
  # (shinyActionButtonValue semantics), so the toggle re-render is safe.
  output$fp_corr_discard_ui <- renderUI({
    tok <- input$fp_corr_token
    has_tok <- !is.null(tok) && nzchar(tok)
    dropped <- fp_dropped()
    tagList(
      if (has_tok && tok %in% dropped)
        actionButton("fp_corr_restore", "Restore token",
                     icon = icon("rotate-left"),
                     title = "Keep this token after all (un-discard it)")
      else
        actionButton("fp_corr_discard", "Discard token",
                     icon = icon("ban"),
                     title = paste("Drop the whole token instead of repairing",
                                   "it. Non-destructive: values are kept and",
                                   "downloads mark it token_dropped = TRUE.")),
      if (length(dropped) > 0)
        actionButton("fp_corr_restore_all",
                     sprintf("Restore all (%d)", length(dropped)),
                     class = "btn-sm",
                     title = "Un-discard every discarded token"),
      if (length(dropped) > 0)
        actionButton("fp_corr_discard_breakdown", "Breakdown",
                     icon = icon("table-cells"), class = "btn-sm",
                     title = paste("Discarded share of the corpus: total and",
                                   "by speaker / tone (needs the speaker /",
                                   "tone variables picked in the filter",
                                   "drawer)"))
    )
  })
  outputOptions(output, "fp_corr_discard_ui", suspendWhenHidden = FALSE)

  # Bulk triage: shown in the CSV-filter drawer once a flagged set exists.
  output$fp_corr_bulk_discard_ui <- renderUI({
    flagged <- fp_flagged_tokens()
    if (is.null(flagged) || length(flagged) == 0) return(NULL)
    tagList(
      actionButton("fp_corr_discard_flagged", "Discard all flagged tokens",
                   icon = icon("ban"), class = "btn-sm",
                   title = "Mark every flagged token as discarded (asks for confirmation)"),
      tags$div(style = "color: #888; font-size: 0.72rem; font-style: italic; margin-top: 4px;",
        nows("If the flagged set is small enough to look through, review it ",
             "first: step through with ", tags$kbd("."), " and press ",
             tags$kbd("X"), " on the tokens beyond repair. For a big set, ",
             "discard it here in one click, then review it (",
             tags$em("Only discarded"),
             " in the edit / discard filter) and Restore any worth repairing."))
    )
  })
  outputOptions(output, "fp_corr_bulk_discard_ui", suspendWhenHidden = FALSE)

  # Extract the set of "flagged tokens" whenever the user (re-)picks the column.
  # Detection rules (first match wins):
  #   1. CSV has 'flagged_token'  -> use rows where flagged_token == TRUE
  #      (token-level flag from the Inspect tab: out-of-range OR jump-flagged)
  #   2. CSV has 'flagged_jump'   -> use rows where flagged_jump == TRUE
  #      (frame-level only — token is flagged if any of its frames are)
  #   3. Neither column           -> every row is treated as a flagged entry
  #      (CSV is treated as a pre-filtered list of bad tokens)
  #
  # If the CSV has flagged_jump + time, also build per-frame info so individual
  # samples get highlighted in the plot.
  observeEvent(input$fp_corr_flagged_col, {
    df <- fp_flagged_raw()
    col <- input$fp_corr_flagged_col
    req(df, col, col %in% names(df))

    # --- 1) Token-level flag detection ---
    if ("flagged_token" %in% names(df)) {
      flagged_df <- df[as.logical(df$flagged_token) %in% TRUE, , drop = FALSE]
      flag_source <- "flagged_token column"
    } else if ("flagged_jump" %in% names(df)) {
      flagged_df <- df[as.logical(df$flagged_jump) %in% TRUE, , drop = FALSE]
      flag_source <- "flagged_jump column (any-frame match)"
    } else {
      flagged_df <- df
      flag_source <- "every row in CSV"
    }
    toks <- unique(as.character(flagged_df[[col]]))
    toks <- toks[!is.na(toks) & nzchar(toks)]
    fp_flagged_tokens(toks)

    showNotification(
      sprintf("Flagged tokens identified from %s: %d unique.",
              flag_source, length(toks)),
      type = "message", duration = 4
    )

    # --- 1b) Per-token flag classes (for the "Keep flag types" filter) ---
    # Built from every row with a non-empty flag_notes, so advisory notes
    # that do not set flagged_token (low intensity) are filterable too.
    if ("flag_notes" %in% names(df)) {
      nt  <- as.character(df$flag_notes)
      has <- !is.na(nt) & nzchar(nt)
      if (any(has)) {
        keys <- make_corr_key(df[[col]][has], isTRUE(input$fp_corr_strip_ext))
        by_tok <- lapply(split(nt[has], keys), classify_flag_notes)
        by_tok <- by_tok[lengths(by_tok) > 0]
        present <- names(FLAG_CLASSES)[
          names(FLAG_CLASSES) %in% unique(unlist(by_tok))]
        fp_flag_types(by_tok)
        fp_flag_type_levels(present)
      } else {
        fp_flag_types(NULL); fp_flag_type_levels(character(0))
      }
    } else {
      fp_flag_types(NULL); fp_flag_type_levels(character(0))
    }

    # Bulk-discard offer (thresholds in global.R): large corpus, small
    # flagged share, so suggest discarding the set and reviewing it rather
    # than stepping through every flagged token.
    f0_now <- fp_f0_data()
    if (!is.null(f0_now)) {
      n_total   <- length(unique(as.character(f0_now$token)))
      n_matched <- length(bulk_discard_targets())
      if (offer_bulk_triage(n_total, n_matched)) {
        showNotification(
          sprintf(paste("Tip: only %.1f%% of your %s tokens are flagged.",
                        "If that is few enough to look through, step",
                        "through them with . and press X on the ones",
                        "beyond repair. Otherwise click \u201cDiscard all",
                        "flagged tokens\u201d in the filter drawer, then",
                        "review with \u201cOnly discarded\u201d and Restore",
                        "any worth keeping. See the guide above the plot."),
                  100 * n_matched / max(n_total, 1), fmt_count(n_total)),
          type = "message", duration = 12, id = "fp_corr_triage_tip")
      }
    }

    # --- 2) Per-frame flag info (for in-plot highlighting) ---
    has_jump <- "flagged_jump" %in% names(df)
    has_time <- "time" %in% names(df) || any(grepl("^time$", names(df), ignore.case = TRUE))
    if (has_jump && has_time) {
      time_col <- if ("time" %in% names(df)) "time"
                  else grep("^time$", names(df), ignore.case = TRUE, value = TRUE)[1]
      notes_col <- if ("flag_notes" %in% names(df)) "flag_notes" else NULL
      sub <- df[as.logical(df$flagged_jump) %in% TRUE, , drop = FALSE]
      sub <- sub[!is.na(sub[[col]]) & !is.na(sub[[time_col]]), , drop = FALSE]
      if (nrow(sub) > 0) {
        # Normalise key (strip ext + lowercase) so per-frame lookup matches the
        # extracted basenames regardless of how the CSV stored the filenames.
        keys <- make_corr_key(sub[[col]], isTRUE(input$fp_corr_strip_ext))
        frames_by_token <- split(
          data.frame(
            time = as.numeric(sub[[time_col]]),
            note = if (!is.null(notes_col)) as.character(sub[[notes_col]]) else "",
            stringsAsFactors = FALSE
          ),
          keys
        )
        fp_flagged_frames(frames_by_token)
        showNotification(
          sprintf("Per-frame highlights: %d flagged frames across %d tokens.",
                  nrow(sub), length(frames_by_token)),
          type = "message", duration = 4
        )
      } else {
        fp_flagged_frames(NULL)
      }
    } else {
      fp_flagged_frames(NULL)
    }

    # --- 3) Low-intensity frames (advisory, marked with an amber ring) ---
    # Kept separate from the jump flags on purpose: red fill means "probably a
    # tracking error", whereas low intensity only means the estimate is less
    # reliable there. Read from flag_low_intensity when present, else from the
    # flag_notes text, so either Inspect download works.
    lowint_col <- if ("flag_low_intensity" %in% names(df)) "flag_low_intensity" else NULL
    time_col2  <- if ("time" %in% names(df)) "time"
                  else grep("^time$", names(df), ignore.case = TRUE, value = TRUE)[1]
    li_mask <- if (!is.null(lowint_col)) {
      suppressWarnings(as.logical(df[[lowint_col]])) %in% TRUE
    } else if ("flag_notes" %in% names(df)) {
      grepl("low intensity", as.character(df$flag_notes))
    } else {
      rep(FALSE, nrow(df))
    }
    if (any(li_mask) && !is.na(time_col2) && length(time_col2) > 0) {
      sub_li <- df[li_mask, , drop = FALSE]
      sub_li <- sub_li[!is.na(sub_li[[col]]) & !is.na(sub_li[[time_col2]]), , drop = FALSE]
      if (nrow(sub_li) > 0) {
        fp_lowint_frames(split(
          as.numeric(sub_li[[time_col2]]),
          make_corr_key(sub_li[[col]], isTRUE(input$fp_corr_strip_ext))))
      } else {
        fp_lowint_frames(NULL)
      }
    } else {
      fp_lowint_frames(NULL)
    }
  })

  # Normalise a token-like string for matching:
  # optionally strip file extension, then trim whitespace and lowercase.
  make_corr_key <- function(x, strip_ext = TRUE) {
    k <- as.character(x)
    if (isTRUE(strip_ext)) k <- tools::file_path_sans_ext(k)
    tolower(trimws(k))
  }

  # Filtered list of tokens to populate the dropdown.
  # Filters AND together (intersected with the set of extracted tokens):
  #   - flagged-tokens checkbox (token IDs from the CSV's token column)
  #   - flag-type keep-list (when the CSV carries flag_notes)
  #   - speaker keep-list (when a speaker variable is picked, from the
  #     metadata added in F0 Extraction, the f0 CSV loaded there, or the
  #     Inspect-tab CSV; see group_values_of())
  #   - tone keep-list    (same, for the tone variable)
  #   - edit status, then discard status
  # All comparisons normalise via make_corr_key() so case + extension
  # differences don't cause silent mismatches.
  filtered_tokens <- reactive({
    df <- fp_f0_data()
    if (is.null(df)) return(character(0))
    all_t <- sort(unique(df$token))
    strip_ext <- isTRUE(input$fp_corr_strip_ext)
    all_key <- make_corr_key(all_t, strip_ext)
    keep <- all_t

    # 1) Flagged-tokens checkbox
    if (isTRUE(input$fp_corr_only_flagged)) {
      flagged <- fp_flagged_tokens()
      if (!is.null(flagged) && length(flagged) > 0) {
        keep <- keep[all_key %in% make_corr_key(flagged, strip_ext)]
        all_key <- make_corr_key(keep, strip_ext)
      }
    }

    # 2) Flag-type keep-list. Restricts to tokens carrying at least one of
    # the ticked artefact classes, so a whole pass can be spent on (say)
    # octave jumps alone. NULL = no restriction (see flag_type_keys()).
    ft_keys <- flag_type_keys()
    if (!is.null(ft_keys)) {
      keep <- keep[all_key %in% ft_keys]
      all_key <- make_corr_key(keep, strip_ext)
    }

    # 3) Speaker and 4) tone keep-lists, from the metadata added in F0
    # Extraction, the f0 CSV loaded there, or the Inspect-tab CSV (see
    # group_values_of()). Applied
    # only once the variable AND its keep-list are registered. A NULL
    # keep-list is skipped: just after a pick, before the keep-list
    # renderUI completes, so the dropdown doesn't briefly empty out, and
    # when every box is unticked, as Shiny reports an empty checkbox group
    # as NULL. Tokens with no value are "(no metadata)" in the keep-list.
    by_group <- function(vals, kept) {
      if (is.null(vals) || is.null(kept)) return(keep)
      g <- unname(vals[as.character(keep)])
      g[is.na(g)] <- NO_GROUP
      keep[g %in% kept]
    }
    keep <- by_group(corr_speaker_values(), input$fp_corr_speaker_keep)
    keep <- by_group(corr_tone_values(),    input$fp_corr_tone_keep)

    # 5) Edit-status filter ("All" / "Only unedited" / "Only edited").
    # Uses the combined set of edited tokens (in-session + uploaded CSV),
    # so re-uploading a previous session's all_correctedf0.csv lets the
    # user filter to unedited tokens and pick up exactly where they
    # left off.
    edit_mode <- input$fp_corr_edit_filter
    if (!is.null(edit_mode) && edit_mode %in% c("unedited", "edited")) {
      edited_set <- edited_tokens_set()
      if (edit_mode == "unedited") {
        keep <- keep[!(keep %in% edited_set)]
      } else {
        keep <- keep[keep %in% edited_set]
      }
    }

    # 6) Discard-status filter ("Kept + discarded" / "Only kept" /
    # "Only discarded"). "Only discarded" is the review pass after a bulk
    # discard; "Only kept" excludes discarded tokens from further editing.
    drop_mode <- input$fp_corr_drop_filter
    if (!is.null(drop_mode) && drop_mode %in% c("kept", "discarded")) {
      dropped <- fp_dropped()
      keep <- if (drop_mode == "kept") keep[!(keep %in% dropped)]
              else                     keep[keep %in% dropped]
    }

    keep
  })

  # NOTE: the sidebar (ui_fp_correction) is rendered once with an empty
  # placeholder dropdown. The observer above (next to the Prev / Next handlers)
  # keeps fp_corr_token's choices in sync with filtered_tokens() via
  # updateSelectInput, so uploading the flagged-tokens CSV no longer
  # re-renders the sidebar and reset the file input / drawer state.

  # Progress counter: current position + how many tokens have been edited
  output$fp_corr_progress <- renderText({
    df <- fp_f0_data()
    has_data <- !is.null(df) && nrow(df) > 0
    if (!has_data) return("")          # no extraction yet — keep area quiet
    toks <- filtered_tokens()
    if (length(toks) == 0) {
      # Data exists but the active filter(s) exclude everything.
      active <- character(0)
      if (isTRUE(input$fp_corr_only_flagged)) active <- c(active, "flagged list")
      # A speaker or tone variable counts only when its keep-list hides a value
      hides <- function(vals, kept) {
        if (is.null(vals) || is.null(kept)) return(FALSE)
        levs <- unique(c(vals[!is.na(vals)], if (anyNA(vals)) NO_GROUP))
        !all(levs %in% kept)
      }
      if (hides(corr_speaker_values(), input$fp_corr_speaker_keep)) active <- c(active, "speaker")
      if (hides(corr_tone_values(),    input$fp_corr_tone_keep))    active <- c(active, "tone")
      if (!is.null(flag_type_keys()))         active <- c(active, "flag type")
      if (!is.null(input$fp_corr_edit_filter) && input$fp_corr_edit_filter != "all")
        active <- c(active, "edit status")
      if (!is.null(input$fp_corr_drop_filter) && input$fp_corr_drop_filter != "all")
        active <- c(active, "discard status")
      if (length(active) > 0) {
        return(sprintf("No tokens match the active filter%s (%s).",
                       if (length(active) > 1) "s" else "",
                       paste(active, collapse = " + ")))
      }
      return("")
    }
    cur <- input$fp_corr_token
    idx <- if (is.null(cur) || !nzchar(cur)) 0L
           else { m <- match(cur, toks); if (is.na(m)) 0L else m }
    n_edited  <- length(fp_corrections())
    ds        <- discard_share()
    dropped_part <- if (ds$n > 0)
                      sprintf("  ·  Discarded: %d of %d (%.1f%%)",
                              ds$n, ds$total, ds$pct)
                    else ""
    flagged_total <- if (isTRUE(input$fp_corr_only_flagged) &&
                         !is.null(fp_flagged_tokens())) {
      sprintf("  ·  Flagged: %d", length(toks))
    } else {
      ""
    }
    sprintf("Token %d / %d  ·  Edited: %d%s%s",
            idx, length(toks), n_edited, dropped_part, flagged_total)
  })

  # Selection text: count + time / f0 readout of selected frame(s)
  output$fp_corr_selection_text <- renderText({
    sel <- selected_indices()
    if (length(sel) == 0) {
      return(paste0("No frames selected.\nClick a point, drag on the plot",
                    if (has_interval_tier()) ", or click a TextGrid interval" else "", "."))
    }
    cur <- current_f0()
    if (is.null(cur)) return(sprintf("Selected: %d frame(s).", length(sel)))
    sub <- cur[sel, , drop = FALSE]
    if (nrow(sub) == 1) {
      sprintf("Selected frame %d:\n  time: %.3f s\n  f0:   %s",
              sel, sub$time,
              if (is.na(sub$f0)) "NA" else sprintf("%.2f Hz", sub$f0))
    } else {
      sprintf(paste0("Selected: %d frames\n",
                     "  time: %.3f → %.3f s\n",
                     "  f0:   %.1f → %.1f Hz"),
              nrow(sub),
              min(sub$time, na.rm = TRUE), max(sub$time, na.rm = TRUE),
              min(sub$f0, na.rm = TRUE), max(sub$f0, na.rm = TRUE))
    }
  })

  # ---- Audio player (base64 data URI) ----
  output$fp_corr_audio <- renderUI({
    req(input$fp_corr_token)
    tok <- input$fp_corr_token
    audio <- fp_audio_data()
    if (is.null(audio)) return(NULL)
    row <- audio[audio$basename == tok, , drop = FALSE]
    if (nrow(row) == 0 || is.na(row$wav_path[1])) {
      return(tags$div(style = "color:#888; font-style:italic;",
        "No .wav file for this token."))
    }
    bin <- readBin(row$wav_path[1], "raw", n = file.info(row$wav_path[1])$size)
    uri <- paste0("data:audio/wav;base64,", base64enc::base64encode(bin))
    tags$audio(controls = NA, src = uri, type = "audio/wav",
               style = "width: 100%; max-width: 600px;")
  })

  # ---- Play bar above the plot: play part of the token ----
  # Sits on the plot it acts on. The buttons and the readout are driven
  # entirely in the browser by window.fpPlay (installed with the guide): the
  # readout shows the selected span, matching the grey band drawn on the plot.
  output$fp_corr_playbar <- renderUI({
    req(input$fp_corr_token)
    audio <- fp_audio_data()
    if (is.null(audio)) return(NULL)
    row <- audio[audio$basename == input$fp_corr_token, , drop = FALSE]
    if (nrow(row) == 0 || is.na(row$wav_path[1])) return(NULL)
    btn <- function(label, js, ic, tip, cls = "") {
      tags$button(type = "button", class = paste("btn btn-default", cls),
                  onclick = js, title = tip, icon(ic), label)
    }
    has_tg <- has_interval_tier()
    tags$div(id = "fp-playbar", class = "fp-playbar",
      tags$style(HTML("
        .fp-playbar{display:flex;align-items:center;gap:12px;flex-wrap:wrap;
          background:#f6f7f8;border:1px solid #e3e6e8;border-radius:6px;
          padding:5px 10px;margin:4px 0 6px;font-size:0.84rem;}
        .fp-playbar .btn-group .btn{padding:3px 10px;font-size:0.82rem;}
        .fp-playbar.fp-playing .fp-stop{background:#d9534f;border-color:#c9302c;color:#fff;}
        .fp-sel-readout{color:#999;font-style:italic;padding:1px 8px;
          border-left:2px solid transparent;border-right:2px solid transparent;
          font-variant-numeric:tabular-nums;}
        .fp-playbar.fp-has-sel .fp-sel-readout{color:#333;font-style:normal;
          background:#efefef;border-color:#cfcfcf;}
        .fp-playbar-hint{margin-left:auto;color:#999;}
      ")),
      tags$div(class = "btn-group btn-group-sm",
        btn(" Selection", "fpPlay.playSelection()", "play",
            "Play the grey selection (the visible part if no stretch is selected). Key: Tab"),
        btn(" Visible", "fpPlay.playVisible()", "play",
            "Play the part of the token currently in view"),
        btn("", "fpPlay.stop()", "stop", "Stop", cls = "fp-stop")),
      tags$span(id = "fp-sel-text", class = "fp-sel-readout",
                "No stretch selected: plays the visible part"),
      tags$span(class = "fp-playbar-hint",
        if (has_tg) "drag, or click a TextGrid interval, to select; " else "drag on the plot to select; ",
        tags$kbd("Tab"), " plays the recording, ", tags$kbd("S"), " the f0 contour"))
  })

  # ---- Sonify the contour: original vs corrected ----
  # Reuses sonify_f0() to render the f0 numbers as a synthetic glide (complex
  # tone or a vowel), so the user can *hear* whether an edit fixed the pitch
  # track. When the token has edits we show an Original/Corrected A/B pair;
  # otherwise a single player (the two would be identical). Re-renders as the
  # contour is edited, giving live feedback. Synthesis is cheap (one short wav).
  output$fp_corr_sonify <- renderUI({
    req(input$fp_corr_token)
    tok <- input$fp_corr_token
    cur <- current_f0(); req(cur)
    src   <- input$fp_corr_sonify_source %||% "complex"
    vowel <- input$fp_corr_sonify_vowel %||% "a"
    # The f0 here is raw Hz, so play it faithfully -- no smoothing. The point is
    # to *hear* stray frames (and confirm an edit removed them), so every frame
    # must stay audible. sonify_f0() synthesises only the stretch from the first
    # to the last voiced frame, so the duration must be that stretch's span for
    # the timing to match the recording above. (Using the span of every frame,
    # silence included, played the voiced part slowed to fill the whole file.)
    times <- cur$time
    voiced_span <- function(f0_vec) {
      vt <- times[is.finite(f0_vec)]
      if (length(vt) < 2) return(NULL)
      sp <- diff(range(vt))
      if (!is.finite(sp) || sp <= 0) return(NULL)
      list(t0 = min(vt), span = sp, dur = max(0.15, min(4, sp)))
    }
    # Per-frame intensity (dB), aligned to the f0 frames, so the synth swells and
    # fades like the syllable. Same for original/corrected (intensity is not
    # edited). NULL when the data carries no intensity column.
    intens <- {
      raw <- fp_f0_data()
      if (!is.null(raw) && "intensity" %in% names(raw)) {
        s <- raw[raw$token == tok, c("time", "intensity")]
        s[order(s$time), ]$intensity
      } else NULL
    }
    # sonify_f0() expects dB. .Pitch-frame intensity is Praat's relative 0-1
    # scale, so convert it to dB below peak; CSV intensity is already dB.
    if (!is.null(intens) && any(is.finite(intens)) &&
        max(intens[is.finite(intens)]) <= 1.5) {
      intens <- 20 * log10(pmax(intens, 1e-3))
    }

    make_player <- function(f0_vec, label, colour) {
      iv  <- if (!is.null(intens) && length(intens) == length(f0_vec)) intens else NULL
      vs  <- voiced_span(f0_vec)
      dur <- if (is.null(vs)) 0.7 else vs$dur
      wav <- tryCatch(sonify_f0(f0_vec, dur = dur, source = src, vowel = vowel,
                                intensity = iv),
                      error = function(e) NULL)
      if (is.null(wav)) {
        return(tags$div(style = "color:#888; font-style:italic; font-size:0.82rem;",
          paste0("Could not synthesise the ", tolower(label),
                 " contour (no usable f0 values).")))
      }
      tf <- tempfile(fileext = ".wav")
      tuneR::writeWave(wav, tf, extensible = FALSE)
      bin <- readBin(tf, "raw", n = file.info(tf)$size); unlink(tf)
      uri <- paste0("data:audio/wav;base64,", base64enc::base64encode(bin))
      # data-t0 / data-span / data-dur let the partial player (window.fpPlay)
      # map a span on the plot onto this synth's own clock. The S key plays
      # the row marked data-current (the contour as it stands now).
      tags$div(class = "fp-player-row",
        `data-current` = if (label %in% c("Contour", "Corrected")) "1",
        style = "display:flex; align-items:center; gap:10px; margin-bottom:5px;",
        tags$span(style = paste0("flex:0 0 84px; font-weight:600; font-size:0.84rem; color:",
                                 colour, ";"), label),
        tags$audio(controls = NA, src = uri, type = "audio/wav",
                   style = "flex:1; max-width:520px;",
                   `data-t0` = if (!is.null(vs)) format(vs$t0, digits = 15),
                   `data-span` = if (!is.null(vs)) format(vs$span, digits = 15),
                   `data-dur` = if (!is.null(vs)) format(vs$dur, digits = 15)),
        tags$button(type = "button", class = "btn btn-default btn-sm",
                    onclick = "fpPlay.playSelection(this)",
                    title = paste0("Play the ",
                                   if (label == "Contour") "" else paste0(tolower(label), " "),
                                   "contour over the grey selection ",
                                   "(the visible part if no stretch is selected)",
                                   if (label %in% c("Contour", "Corrected")) ". Key: S" else ""),
                    icon("play"), " Selection"))
    }

    if (is.null(edit_diff())) {
      tagList(
        make_player(cur$f0, "Contour", "#2c5f4f"),
        tags$p(style = "color:#888; font-size:0.8rem; font-style:italic; margin:2px 0 0;",
          "No edits yet, so the extracted and corrected contours are identical."))
    } else {
      orig <- original_f0(); req(orig)
      tagList(
        make_player(orig$f0, "Extracted", "#999"),
        make_player(cur$f0,  "Corrected", "#2c5f4f"))
    }
  })

  # ---- Combined waveform + f0 plot (single plot_ly w/ stacked y-axes) ----
  # Using one plot_ly() with yaxis (f0) + yaxis2 (waveform) avoids the
  # source-ambiguity problem that subplot() introduces, so plotly_click /
  # plotly_selected events fire reliably under one source.
  output$fp_corr_plot <- plotly::renderPlotly({
    req(input$fp_corr_token, current_f0())
    tok <- input$fp_corr_token
    f0_df <- current_f0()
    sel <- selected_indices()

    audio <- fp_audio_data()
    row <- if (!is.null(audio)) audio[audio$basename == tok, , drop = FALSE] else NULL

    # --- Optional waveform downsampled for plotting ---
    wav <- NULL
    if (!is.null(row) && nrow(row) > 0 && !is.na(row$wav_path[1])) {
      w <- tryCatch(tuneR::readWave(row$wav_path[1]), error = function(e) NULL)
      if (!is.null(w)) {
        samp <- as.integer(w@left)
        n <- length(samp)
        max_pts <- 5000
        if (n > max_pts) {
          idx <- round(seq(1, n, length.out = max_pts))
          samp_plot <- samp[idx]
          t_wav <- (idx - 1) / w@samp.rate
        } else {
          samp_plot <- samp
          t_wav <- (seq_along(samp) - 1) / w@samp.rate
        }
        wav <- list(t = t_wav, y = samp_plot / max(abs(samp_plot)))
      }
    }

    # --- Per-frame flag lookup (from Inspect-tab CSV, if uploaded) ---
    # Match frames whose time is within half a frame-step of a flagged time.
    flagged_idx <- integer(0); flag_notes_full <- rep("", nrow(f0_df))
    frames_by_tok <- fp_flagged_frames()
    tok_key <- make_corr_key(tok, isTRUE(input$fp_corr_strip_ext))
    if (!is.null(frames_by_tok) && tok_key %in% names(frames_by_tok)) {
      fl <- frames_by_tok[[tok_key]]
      step <- if (nrow(f0_df) >= 2) median(diff(f0_df$time), na.rm = TRUE) else 0.005
      if (is.na(step) || step <= 0) step <- 0.005
      tol <- step / 2
      for (k in seq_len(nrow(fl))) {
        i <- which(abs(f0_df$time - fl$time[k]) <= tol)
        if (length(i) > 0) {
          flagged_idx <- c(flagged_idx, i[1])
          flag_notes_full[i[1]] <- fl$note[k]
        }
      }
      flagged_idx <- unique(flagged_idx)
    }

    # Low-intensity frames from the same CSV, matched the same way.
    lowint_idx <- integer(0)
    lowint_by_tok <- fp_lowint_frames()
    if (!is.null(lowint_by_tok) && tok_key %in% names(lowint_by_tok)) {
      lt <- lowint_by_tok[[tok_key]]
      step <- if (nrow(f0_df) >= 2) median(diff(f0_df$time), na.rm = TRUE) else 0.005
      if (is.na(step) || step <= 0) step <- 0.005
      tol <- step / 2
      for (k in seq_along(lt)) {
        i <- which(abs(f0_df$time - lt[k]) <= tol)
        if (length(i) > 0) lowint_idx <- c(lowint_idx, i[1])
      }
      lowint_idx <- unique(lowint_idx)
    }

    # --- Pre-filter NA rows before plotting ---
    # Plotly silently drops NA y-values from x/y but KEEPS per-point arrays
    # (marker.color, .size) at their original length, mis-aligning colors with
    # displayed points. Filtering in R first keeps every per-point array in
    # lockstep. customdata preserves the *original* frame index so click events
    # and edit handlers stay correct.
    plot_idx <- which(!is.na(f0_df$f0))
    f0_plot <- f0_df[plot_idx, , drop = FALSE]
    flag_notes <- flag_notes_full[plot_idx]

    # Map flagged + selected indices from full-data → plot-data positions
    flagged_in_plot <- match(flagged_idx, plot_idx)
    flagged_in_plot <- flagged_in_plot[!is.na(flagged_in_plot)]
    lowint_in_plot <- match(lowint_idx, plot_idx)
    lowint_in_plot <- lowint_in_plot[!is.na(lowint_in_plot)]
    sel_in_plot <- match(sel, plot_idx)
    sel_in_plot <- sel_in_plot[!is.na(sel_in_plot)]

    # --- Dot size encodes per-frame intensity (louder = bigger) ---
    # Pull the token's intensity (dB) and align it to the plotted frames by time.
    # Scale to a visible size band; frames with no intensity fall back to the
    # default size, so behaviour is unchanged when the data has no dB column.
    intens_plot <- rep(NA_real_, nrow(f0_plot))
    raw_int <- fp_f0_data()
    if (!is.null(raw_int) && "intensity" %in% names(raw_int)) {
      si <- raw_int[raw_int$token == tok, c("time", "intensity")]
      intens_plot <- si$intensity[match(round(f0_plot$time, 6), round(si$time, 6))]
    }
    # Scale finite intensities into [sz_lo, sz_hi]; every NA / no-dB frame keeps
    # the default size (start from default, then overwrite only finite frames).
    # The band tops out below the flagged/selected sizes so those stay clearly
    # larger than even the loudest normal dot (size + colour both signal them).
    sz_lo <- 8; sz_hi <- 14; sz_default <- 8
    base_sizes <- rep(sz_default, nrow(f0_plot))
    if (any(is.finite(intens_plot))) {
      fin <- is.finite(intens_plot)
      rng <- range(intens_plot[fin])
      base_sizes[fin] <- if (diff(rng) > 1e-6)
        sz_lo + (intens_plot[fin] - rng[1]) / diff(rng) * (sz_hi - sz_lo)
      else (sz_lo + sz_hi) / 2
    }

    point_colors <- rep("#5cb89a", nrow(f0_plot))
    point_sizes  <- base_sizes
    # Marker ring: the fill says what the frame IS (normal / flagged /
    # selected), the ring carries the advisory low-intensity cue, so the two
    # can co-occur on one dot without either hiding the other.
    point_borders <- rep("#2c5f4f", nrow(f0_plot))
    border_widths <- rep(1, nrow(f0_plot))
    if (length(lowint_in_plot) > 0) {
      point_borders[lowint_in_plot] <- "#e0a800"   # amber ring — low intensity
      border_widths[lowint_in_plot] <- 2.5
    }
    if (length(flagged_in_plot) > 0) {
      # Colour only — keep the intensity-driven size; red already marks the flag.
      point_colors[flagged_in_plot] <- "#d9534f"   # red — Inspect-flagged
    }
    if (length(sel_in_plot) > 0) {
      point_colors[sel_in_plot] <- "#1f6feb"       # blue — selected
      point_sizes [sel_in_plot] <- 16              # a touch above the band (max 14)
    }

    # Hover text — original frame index, time, f0, and flag note if any
    hover_text <- sprintf("frame %d<br>time: %.3fs<br>f0: %.1f Hz",
                          plot_idx, f0_plot$time, f0_plot$f0)
    # CSV intensity is dB; .Pitch-frame intensity is Praat's relative 0-1 scale.
    has_int <- is.finite(intens_plot)
    if (any(has_int)) {
      hover_text[has_int] <- if (max(intens_plot[has_int]) > 1.5)
        sprintf("%s<br>intensity: %.1f dB", hover_text[has_int], intens_plot[has_int])
      else
        sprintf("%s<br>intensity: %.2f (relative)", hover_text[has_int], intens_plot[has_int])
    }
    if (length(lowint_in_plot) > 0) {
      hover_text[lowint_in_plot] <- paste0(
        hover_text[lowint_in_plot],
        "<br><b>low intensity</b> (f0 here is less reliable)")
    }
    if (length(flagged_in_plot) > 0) {
      hover_text[flagged_in_plot] <- paste0(hover_text[flagged_in_plot],
                                            "<br><b>⚑ flagged:</b> ",
                                            flag_notes[flagged_in_plot])
    }

    p <- plotly::plot_ly(source = "fp_corr_plot")

    if (!is.null(wav)) {
      p <- plotly::add_trace(
        p,
        x = wav$t, y = wav$y,
        type = "scatter", mode = "lines",
        yaxis = "y2",
        line = list(width = 0.6, color = "#5a5a5a"),
        showlegend = FALSE, hoverinfo = "skip"
      )
    }

    # --- Praat alternative pitch candidates as grey markers (under main f0) ---
    # Only when the current token came from a .Pitch file (so per-frame
    # candidates exist) AND the user has the toggle on.
    # Rank is carried by the printed number plus opacity (size is reserved for
    # intensity on this plot).
    # Each marker carries customdata of the form "cand_<frame_idx>_<freq>" so
    # the click handler below can route it to the same Pick-candidate logic
    # that the sidebar list uses (skipping the "select frame first" step).
    if (isTRUE(input$fp_corr_show_candidates) && !is.null(fp_pitch_candidates)) {
      cands_by_tok <- fp_pitch_candidates()
      cands_list   <- if (!is.null(cands_by_tok) && tok %in% names(cands_by_tok))
                        cands_by_tok[[tok]] else NULL
      if (!is.null(cands_list) && length(cands_list) == nrow(f0_df)) {
        n_top <- 3L
        cand_x <- numeric(0); cand_y <- numeric(0); cand_rank <- integer(0)
        cand_str <- numeric(0); cand_frame <- integer(0); cand_live <- logical(0)
        for (i in seq_along(cands_list)) {
          cs <- cands_list[[i]]
          if (is.null(cs) || nrow(cs) == 0) next
          # Drop the 0 Hz unvoiced placeholder BEFORE ranking: Praat swaps the
          # path winner into slot 1, which usually parks the unvoiced candidate
          # in slot 2 of voiced frames; numbering the remainder keeps the 1/2/3
          # labels consecutive, with rank 1 = Praat's chosen pitch (the row of
          # "1"s shows the contour follows the top candidate). A candidate that
          # COINCIDES with the frame's current value (normally that rank-1
          # winner) is drawn label-only -- no hover, no click -- because it sits
          # under the green dot, and a click there must select the frame, not
          # re-apply the same value (junk edit-log rows).
          voiced <- cs[is.finite(cs$frequency) & cs$frequency > 0, , drop = FALSE]
          cur_v <- f0_df$f0[i]
          n_show <- min(n_top, nrow(voiced))
          for (j in seq_len(n_show)) {
            freq <- voiced$frequency[j]
            cand_x     <- c(cand_x, f0_df$time[i])
            cand_y     <- c(cand_y, freq)
            cand_rank  <- c(cand_rank, j)
            cand_str   <- c(cand_str, voiced$strength[j])
            cand_frame <- c(cand_frame, i)
            cand_live  <- c(cand_live, !(is.finite(cur_v) && abs(freq - cur_v) <= 0.5))
          }
        }
        if (length(cand_x) > 0) {
          cand_hover <- sprintf(
            "candidate %d  (click to apply)<br>time: %.3fs<br>f0: %.1f Hz<br>strength: %.2f",
            cand_rank, cand_x, cand_y, cand_str
          )
          # Uniform size: on this plot size means intensity (main f0 dots), so
          # candidates must not reuse it for rank. 6 px sits below the intensity
          # band's 8 px minimum, keeping candidates visually subordinate. Rank is
          # carried by the printed 1/2/3 label plus opacity. Coincident points
          # (cand_live = FALSE) keep their label but are inert: per-point
          # hoverinfo "skip" removes them from hover AND click eventing, and
          # their customdata is blanked as a second guard.
          opacity_by_rank <- c(0.75, 0.55, 0.40)
          cand_sizes      <- rep(6L, length(cand_rank))
          cand_opacities  <- opacity_by_rank[cand_rank]
          p <- plotly::add_trace(
            p,
            x = cand_x, y = cand_y,
            type = "scatter", mode = "markers+text",
            yaxis = "y",
            marker = list(size = cand_sizes, color = "#777777",
                          opacity = cand_opacities,
                          line = list(width = 0)),
            text = as.character(cand_rank),            # tiny "1" / "2" / "3" label
            textposition = "top right",
            textfont = list(size = 9, color = "#888888"),
            hovertext = cand_hover,
            hoverinfo = ifelse(cand_live, "text", "skip"),
            customdata = ifelse(cand_live,
                                sprintf("cand_%d_%.4f", cand_frame, cand_y), ""),
            showlegend = FALSE
          )
        }
      }
    }

    # --- Edited-frame halo ---------------------------------------------------
    # Mark every frame whose value changed this session (or via a re-uploaded
    # corrected CSV) with a soft amber halo drawn UNDERNEATH the dot.
    # edit_diff() is action-agnostic, so Halve/Double/Set/Smooth/Interpolate/
    # Pick-candidate all qualify, including values ADDED where the original was
    # NA (which get no ghost marker). Fill colour still encodes state and size
    # still encodes intensity; the halo is a separate layer.
    ediff <- edit_diff()
    if (!is.null(ediff)) {
      ed_pos <- match(ediff$idx, plot_idx)
      keep_ed <- !is.na(ed_pos)
      if (any(keep_ed)) {
        pos <- ed_pos[keep_ed]
        was <- ediff$original_f0[keep_ed]
        hover_text[pos] <- paste0(
          hover_text[pos], "<br><b>✎ edited:</b> ",
          ifelse(is.na(was), "added (was unvoiced/NA)", sprintf("was %.1f Hz", was)))
        p <- plotly::add_trace(
          p,
          x = f0_plot$time[pos], y = f0_plot$f0[pos],
          type = "scatter", mode = "markers",
          yaxis = "y",
          marker = list(size = point_sizes[pos] + 8,
                        color = "rgba(230, 160, 0, 0.40)",
                        line = list(width = 0)),
          hoverinfo = "skip",
          showlegend = FALSE
        )
      }
    }

    p <- plotly::add_trace(
      p,
      x = f0_plot$time, y = f0_plot$f0,
      type = "scatter", mode = "markers+lines",
      yaxis = "y",
      marker = list(size = point_sizes, color = point_colors,
                    line = list(width = border_widths, color = point_borders)),
      line = list(color = "#5cb89a", width = 1),
      customdata = plot_idx,               # original frame index
      text = hover_text, hoverinfo = "text",
      name = "fp_f0",                      # found by name in window.fpPlay
      showlegend = FALSE
    )

    # --- Ghost markers for original f0 at edited frames ---
    # Shows the pre-edit value as an outlined grey circle next to the
    # current (edited) value, so users see both old and new without
    # losing the corrected contour. NA-original frames are skipped
    # (nothing to draw at the original location).
    diff <- edit_diff()
    if (!is.null(diff)) {
      ghost <- diff[!is.na(diff$original_f0), , drop = FALSE]
      if (nrow(ghost) > 0) {
        ghost_hover <- sprintf(
          "ORIGINAL frame %d<br>time: %.3fs<br>old f0: %.1f Hz<br>now: %s",
          ghost$idx, ghost$time, ghost$original_f0,
          ifelse(is.na(ghost$current_f0),
                 "(removed)",
                 sprintf("%.1f Hz", ghost$current_f0))
        )
        p <- plotly::add_trace(
          p,
          x = ghost$time, y = ghost$original_f0,
          type = "scatter", mode = "markers",
          yaxis = "y",
          marker = list(size = 9, color = "rgba(0,0,0,0)",
                        line = list(width = 1.6, color = "#8a8a8a")),
          opacity = 0.8,
          hovertext = ghost_hover, hoverinfo = "text",
          showlegend = FALSE
        )
      }
    }

    # --- Optional TextGrid annotation strip below f0 ---
    tg <- current_textgrid()
    n_tiers <- if (!is.null(tg)) length(tg) else 0
    shapes <- list(); annotations <- list()
    # Left margin: wide enough for the longest tier name in the dataset (and
    # this token's, in case the scan missed a file), from 60 px up to a cap of
    # 150 px. A longer name is shortened with an ellipsis and shows in full on
    # hover.
    tier_font <- 14
    margin_l <- 60
    if (n_tiers > 0) {
      tier_names <- unique(c(tg_name_set(),
                             vapply(tg, function(t) if (is.null(t$name)) "" else t$name, "")))
      margin_l <- min(150, max(60, ceiling(max(tier_label_px(tier_names, tier_font)) + 10)))
    }
    tier_avail <- margin_l - 8   # the label sits a few px left of the plot
    # Interval tiers in paper coordinates, so a click on the strip can be
    # turned into that interval's time span by window.fpPlay.
    tg_js <- list()

    if (n_tiers > 0) {
      # Stack: waveform (top) → f0 (middle) → TextGrid (bottom).
      # The shared x-axis is pinned to paper y=0 (in the bottom margin) so
      # the time-axis labels don't collide with the TextGrid strip.
      tg_bottom <- 0.00
      tg_top    <- 0.24
      tier_h    <- (tg_top - tg_bottom) / n_tiers
      f0_dom    <- c(0.32, 0.62)
      wav_dom   <- c(0.66, 1.00)

      for (k in seq_along(tg)) {
        tier <- tg[[k]]
        # First tier goes at the TOP of the TextGrid strip
        y_max <- tg_top - (k - 1) * tier_h
        y_min <- y_max - tier_h

        # Separator line between tiers (top of this tier)
        shapes[[length(shapes) + 1]] <- list(
          type = "line", xref = "paper", yref = "paper",
          x0 = 0, x1 = 1, y0 = y_max, y1 = y_max,
          line = list(color = "#ddd", width = 1)
        )
        # Tier name on the left margin (escaped: plotly reads annotation text
        # as HTML).
        lbl <- fit_tier_label(tier$name, tier_avail, tier_font)
        ann <- list(
          x = -0.005, y = (y_min + y_max) / 2,
          xref = "paper", yref = "paper",
          xanchor = "right", yanchor = "middle",
          text = htmltools::htmlEscape(lbl),
          showarrow = FALSE,
          font = list(size = tier_font, color = "#666")
        )
        if (!identical(lbl, tier$name)) ann$hovertext <- htmltools::htmlEscape(tier$name)
        annotations[[length(annotations) + 1]] <- ann

        if (identical(tier$type, "interval")) {
          n_iv <- length(tier$t1)
          tg_js[[length(tg_js) + 1]] <- list(ymin = y_min, ymax = y_max,
                                             t1 = I(tier$t1), t2 = I(tier$t2))
          for (j in seq_len(n_iv)) {
            # Right boundary — extend from this tier's bottom UP through f0
            # and waveform, so the line is visible against the audio + f0.
            if (j < n_iv) {
              shapes[[length(shapes) + 1]] <- list(
                type = "line", xref = "x", yref = "paper",
                x0 = tier$t2[j], x1 = tier$t2[j],
                y0 = y_min, y1 = 1,
                line = list(color = "#999", width = 0.6, dash = "dot")
              )
            }
            lbl <- tier$label[j]
            if (!is.na(lbl) && nzchar(lbl)) {
              annotations[[length(annotations) + 1]] <- list(
                x = (tier$t1[j] + tier$t2[j]) / 2,
                y = (y_min + y_max) / 2,
                xref = "x", yref = "paper",
                xanchor = "center", yanchor = "middle",
                text = lbl, showarrow = FALSE,
                font = list(size = 15, color = "#222")
              )
            }
          }
        } else if (identical(tier$type, "point")) {
          for (j in seq_along(tier$t)) {
            shapes[[length(shapes) + 1]] <- list(
              type = "line", xref = "x", yref = "paper",
              x0 = tier$t[j], x1 = tier$t[j],
              y0 = y_min, y1 = 1,
              line = list(color = "#5a8caa", width = 1, dash = "dot")
            )
            lbl <- tier$label[j]
            if (!is.na(lbl) && nzchar(lbl)) {
              annotations[[length(annotations) + 1]] <- list(
                x = tier$t[j], y = y_min,
                xref = "x", yref = "paper",
                xanchor = "left", yanchor = "bottom",
                text = paste0(" ", lbl), showarrow = FALSE,
                font = list(size = 14, color = "#5a8caa")
              )
            }
          }
        }
      }
    } else {
      f0_dom  <- c(0,    0.6)
      wav_dom <- c(0.65, 1)
    }

    # --- Vertical guide line for a single selected frame ---
    # Spans from the bottom of the f0 panel up to the top of the waveform,
    # so you can read off the frame's time position against both the audio
    # and the f0 contour. Drawn in the selection orange to match the marker.
    # A multi-frame selection is shown by the grey band instead (drawn by
    # window.fpPlay), so it gets no comb of lines.
    if (length(sel) == 1) {
      sel_times <- f0_df$time[sel]
      sel_times <- sel_times[!is.na(sel_times)]
      for (st in sel_times) {
        shapes[[length(shapes) + 1]] <- list(
          type = "line", xref = "x", yref = "paper",
          x0 = st, x1 = st,
          y0 = f0_dom[1], y1 = wav_dom[2],
          line = list(color = "#e0712d", width = 1, dash = "dot")
        )
      }
    }

    # --- Optional glottal pulse markers on the waveform ---
    # For each continuous voiced segment, walk forward one period = 1/f0 at
    # a time, interpolating f0 between frames. Each step lands on a glottal
    # pulse boundary. Drawn as short vertical lines within the waveform
    # y-axis (yref = "y2"), spanning the full waveform amplitude.
    if (!is.null(wav) && isTRUE(input$fp_corr_show_pulses)) {
      voiced_idx <- which(!is.na(f0_df$f0))
      if (length(voiced_idx) >= 2) {
        # Group consecutive voiced frames into segments
        gaps <- which(diff(voiced_idx) > 1)
        seg_starts <- c(1, gaps + 1)
        seg_ends   <- c(gaps, length(voiced_idx))
        for (s in seq_along(seg_starts)) {
          seg <- voiced_idx[seg_starts[s]:seg_ends[s]]
          if (length(seg) < 2) next
          t_seg <- f0_df$time[seg]
          f_seg <- f0_df$f0[seg]
          t_cur <- t_seg[1]
          t_end <- t_seg[length(t_seg)]
          # Cap pulses per segment to keep plotly fast for long tokens
          max_pulses_per_seg <- 1500
          count <- 0
          while (t_cur < t_end && count < max_pulses_per_seg) {
            shapes[[length(shapes) + 1]] <- list(
              type = "line", xref = "x", yref = "y2",
              x0 = t_cur, x1 = t_cur,
              y0 = -1, y1 = 1,
              line = list(color = "#7fb1d6", width = 0.6)
            )
            f_cur <- tryCatch(stats::approx(t_seg, f_seg, t_cur, rule = 2)$y,
                              error = function(e) NA_real_)
            if (is.na(f_cur) || f_cur <= 0) break
            t_cur <- t_cur + 1 / f_cur
            count <- count + 1
          }
        }
      }
    }

    # When TextGrid is shown the x-axis is detached from the f0 yaxis and
    # pinned to paper y=0 so it sits below the TextGrid strip.
    if (n_tiers > 0) {
      xaxis_def <- list(title = "time (s)", domain = c(0, 1),
                        anchor = "free", position = 0)
      bottom_margin <- 60
    } else {
      xaxis_def <- list(title = "time (s)", domain = c(0, 1))
      bottom_margin <- 40
    }

    # Restore a remembered zoom/pan for this token (survives selection re-renders).
    xr <- isolate(fp_xrange())
    if (!is.null(xr) && identical(xr$token, tok)) xaxis_def$range <- xr$range

    # f0-panel y-range: frame the real (voiced) contour, not stray extremes.
    # Extraction already drops Praat's voiceless placeholders (candidates at or
    # above the analysis ceiling), so this is just tight framing: anchor on the
    # plotted f0 values and include candidates up to ~1 octave up (doubling
    # errors) and ~x3 down (the f0/2 and f0/3 subharmonic rows Praat shows).
    # A fixed floor-to-ceiling axis like Praat's editor would flatten the
    # contour; the editing task wants the shape readable.
    f0_vals <- f0_plot$f0[is.finite(f0_plot$f0)]
    yaxis_f0 <- list(title = "f0 (Hz)", domain = f0_dom, fixedrange = TRUE)
    if (length(f0_vals) > 0) {
      f0_hi <- max(f0_vals); f0_lo <- min(f0_vals)
      cy <- if (exists("cand_y", inherits = FALSE)) cand_y else numeric(0)
      near <- cy[is.finite(cy) & cy <= f0_hi * 2.5 & cy >= f0_lo / 3.3]
      # Ghost markers sit at the ORIGINAL values of edited frames, which for
      # the usual fix (delete/halve a stray spike) lie outside the corrected
      # contour. Anchoring only on current values would clip them off-screen
      # with no way back in (fixedrange blocks y-zoom), so include them.
      gy <- {
        ed <- edit_diff()
        if (is.null(ed)) numeric(0) else ed$original_f0[is.finite(ed$original_f0)]
      }
      top <- max(c(f0_vals, near, gy)); bot <- min(c(f0_vals, near, gy))
      yaxis_f0$range <- c(max(0, bot * 0.85), top * 1.12)
    }

    layout_args <- list(
      xaxis = xaxis_def,
      yaxis = yaxis_f0,
      dragmode = "select",
      shapes = shapes,
      annotations = annotations,
      margin = list(l = margin_l, r = 20, t = 20, b = bottom_margin),
      # `uirevision` keyed on the token keeps Plotly's UI state (zoom,
      # pan, current selection) across re-renders triggered by data
      # changes inside the same token. Switching tokens changes the key,
      # so the view resets to default for a new contour.
      uirevision = tok
    )
    if (!is.null(wav)) {
      layout_args$yaxis2 <- list(title = "waveform",
                                 domain = wav_dom, anchor = "x",
                                 fixedrange = TRUE)
    }
    p <- do.call(plotly::layout, c(list(p), layout_args))
    # Register the click event so plotly::event_data("plotly_click", ...)
    # receives clicks without the per-session "event not registered" warning.
    p <- plotly::event_register(p, "plotly_click")
    p <- plotly::event_register(p, "plotly_selected")
    p <- plotly::event_register(p, "plotly_relayout")
    p <- plotly::config(p, displaylogo = FALSE, scrollZoom = TRUE)
    # Tell the selection / playback script (window.fpPlay) about this render,
    # so it can track the selected span, reset on a new token, and map clicks
    # on the TextGrid strip to intervals.
    htmlwidgets::onRender(p, "
      function(el, x, data) {
        if (window.fpPlay) window.fpPlay._onPlotRender(el, data);
        else window._fpPendingPlot = {el: el, data: data};
      }", data = list(token = tok, tiers = tg_js))
  })

  # Preserve the x-axis zoom/pan (including keyboard pan, which is programmatic
  # and so not kept by uirevision) across selection-driven re-renders.
  observeEvent(plotly::event_data("plotly_relayout", source = "fp_corr_plot"), {
    ev <- plotly::event_data("plotly_relayout", source = "fp_corr_plot")
    if (is.null(ev)) return()
    tok <- isolate(input$fp_corr_token)
    if (isTRUE(ev[["xaxis.autorange"]])) { fp_xrange(NULL); return() }
    lo <- ev[["xaxis.range[0]"]]; hi <- ev[["xaxis.range[1]"]]
    if (!is.null(lo) && !is.null(hi))
      fp_xrange(list(token = tok, range = c(as.numeric(lo), as.numeric(hi))))
  }, ignoreNULL = TRUE)

  # ---- Main panel layout ----
  # The guide is rendered unconditionally so users can read it
  # before uploading audio / extracting f0.
  output$fp_correction_guide <- renderUI({
    box_style <- "background-color: #f0faf7; border-left: 4px solid #78c2ad; padding: 10px 14px; margin-bottom: 12px; border-radius: 4px; font-size: 0.88rem; color: #555;"
    tagList(
      # Partial playback, installed once per session. Plays an exact time
      # slice through the Web Audio API: an audio element's file is decoded once
      # into an AudioBuffer, and AudioBufferSourceNode.start(0, from, duration)
      # plays [from, to] sample-accurately. (Stopping an <audio> element at an
      # end time needs its timeupdate event, which fires only every ~250 ms:
      # too coarse for a vowel onset.) The range is the span dragged on the
      # plot; with nothing selected it is the visible window, which is Praat's
      # rule. A playhead sweeps the plot while it plays.
      #
      # Each source maps plot time to its own audio time. The recording shares
      # the plot's clock (the waveform is drawn at (sample - 1) / rate, seconds
      # from the start of the file), so the map is the identity. A sonified
      # contour carries data-t0 / data-span / data-dur: sonify_f0() spreads the
      # frames at proportional positions 0..1 over dur, so audio time
      # s = (t - t0) / span * dur, exact for a uniform frame grid.
      tags$script(HTML("
        (function(){
          if (window.fpPlay) return;
          var ctx = null, node = null, gainNode = null, raf = null, seq = 0, pending = false;
          // Each slice fades in and out over 5 ms (less for a slice under
          // 20 ms), so cutting the sound mid-wave does not click.
          var FADE = 0.005;
          var cache = {}, cacheKeys = [];
          var playFrom = 0, playTo = 0, startedAt = 0, playMap = {t0: 0, k: 1};
          var sel = null, lastTok = null, tiers = [], quietDeselect = false;

          function recordingEl(){ return document.querySelector('#fp_corr_audio audio'); }
          function plotEl(){ return document.getElementById('fp_corr_plot'); }
          function allPlayers(){
            return document.querySelectorAll('#fp_corr_audio audio, #fp_corr_sonify audio');
          }

          // Created and resumed synchronously inside the click / keydown, so
          // the browser's autoplay policy treats it as user-initiated.
          function getCtx(){
            if (!ctx) {
              var AC = window.AudioContext || window.webkitAudioContext;
              if (!AC) return null;
              ctx = new AC();
            }
            if (ctx.state === 'suspended') ctx.resume();
            return ctx;
          }

          // Small cache: a sonified contour gets a new src on every edit.
          function loadBuffer(c, el){
            if (!el || !el.src) return Promise.resolve(null);
            var src = el.src;
            if (cache[src]) return Promise.resolve(cache[src]);
            return fetch(src)
              .then(function(r){ return r.arrayBuffer(); })
              // callback form of decodeAudioData, which older Safari needs
              .then(function(ab){ return new Promise(function(res, rej){ c.decodeAudioData(ab, res, rej); }); })
              .then(function(b){
                cache[src] = b; cacheKeys.push(src);
                if (cacheKeys.length > 6) delete cache[cacheKeys.shift()];
                return b;
              });
          }

          function mapping(el){
            var t0 = parseFloat(el.getAttribute('data-t0')),
                span = parseFloat(el.getAttribute('data-span')),
                dur = parseFloat(el.getAttribute('data-dur'));
            if (isFinite(t0) && span > 0 && dur > 0) return {t0: t0, k: dur / span};
            return {t0: 0, k: 1};
          }

          function overlay(){
            var g = plotEl(); if (!g) return null;
            var host = g.querySelector('.svg-container'); if (!host) return null;
            if (getComputedStyle(host).position === 'static') host.style.position = 'relative';
            var o = host.querySelector('.fp-playhead');
            if (!o) {
              o = document.createElement('div');
              o.className = 'fp-playhead';
              o.style.cssText = 'position:absolute;top:0;width:2px;margin-left:-1px;' +
                                'background:#d9534f;pointer-events:none;z-index:5;display:none;';
              host.appendChild(o);
            }
            return o;
          }
          function hidePlayhead(){ var o = overlay(); if (o) o.style.display = 'none'; }

          // Light grey band over the selected time span, across the whole plot
          // (waveform, f0, TextGrid): the one marker of the selection, however
          // it was made. Plotly's own dashed box shows only while dragging (the
          // style below hides the box it leaves behind, and its resize handles).
          // Multiply blending tints the background without washing out the
          // traces drawn over it; pointer-events:none keeps dragging working.
          function band(){
            var g = plotEl(); if (!g) return null;
            var host = g.querySelector('.svg-container'); if (!host) return null;
            if (getComputedStyle(host).position === 'static') host.style.position = 'relative';
            var b = host.querySelector('.fp-selband');
            if (!b) {
              b = document.createElement('div');
              b.className = 'fp-selband';
              b.style.cssText = 'position:absolute;top:0;pointer-events:none;z-index:4;display:none;' +
                                'background:#efefef;mix-blend-mode:multiply;' +
                                'border-left:1px solid #cfcfcf;border-right:1px solid #cfcfcf;';
              host.appendChild(b);
            }
            return b;
          }
          // Redrawn from the axis on every zoom, pan and re-render, so it stays
          // on the same stretch of time; clipped to the plotting area.
          function drawSel(){
            var bar = document.getElementById('fp-playbar');
            var txt = document.getElementById('fp-sel-text');
            if (bar) bar.classList.toggle('fp-has-sel', !!sel);
            if (txt) txt.textContent = sel
              ? sel[0].toFixed(3) + '–' + sel[1].toFixed(3) + ' s  ·  ' +
                (sel[1] - sel[0]).toFixed(3) + ' s'
              : 'No stretch selected: plays the visible part';
            var b = band(), g = plotEl();
            if (!b) return;
            if (!sel || !g || !g._fullLayout || !g._fullLayout.xaxis) { b.style.display = 'none'; return; }
            var fl = g._fullLayout, xa = fl.xaxis;
            var x0 = xa._offset + xa.l2p(sel[0]), x1 = xa._offset + xa.l2p(sel[1]);
            var a = Math.max(xa._offset, Math.min(x0, x1)),
                z = Math.min(xa._offset + xa._length, Math.max(x0, x1));
            if (z <= a) { b.style.display = 'none'; return; }
            b.style.left = a + 'px';  b.style.width = (z - a) + 'px';
            b.style.top = fl._size.t + 'px';  b.style.height = fl._size.h + 'px';
            b.style.display = 'block';
          }
          function setPlaying(on){
            var bar = document.getElementById('fp-playbar');
            if (bar) bar.classList.toggle('fp-playing', !!on);
          }
          // Recomputed from the axis every frame, so the line follows the
          // plot if it is zoomed or panned mid-playback.
          function drawPlayhead(t){
            var g = plotEl(), o = overlay();
            if (!g || !o || !g._fullLayout || !g._fullLayout.xaxis) return;
            var fl = g._fullLayout, xa = fl.xaxis, r = xa.range;
            if (t < Math.min(r[0], r[1]) || t > Math.max(r[0], r[1])) { o.style.display = 'none'; return; }
            o.style.left   = (xa._offset + xa.l2p(t)) + 'px';
            o.style.top    = fl._size.t + 'px';
            o.style.height = fl._size.h + 'px';
            o.style.display = 'block';
          }

          function tick(){
            if (!node) return;
            var s = playFrom + (ctx.currentTime - startedAt);
            if (s >= playTo) { stop(); return; }
            drawPlayhead(playMap.t0 + s / playMap.k);       // audio time -> plot time
            raf = requestAnimationFrame(tick);
          }

          function stop(){
            seq++;                                  // cancels a play still decoding
            pending = false;
            if (node) {
              // Stopped part-way: a quick fade-out instead of a cut. The old
              // nodes finish on their own, so a new slice can start at once.
              var n = node, g = gainNode;
              node = null; gainNode = null;
              n.onended = null;
              try {
                var now = ctx.currentTime;
                g.gain.cancelScheduledValues(now);
                g.gain.setValueAtTime(g.gain.value, now);
                g.gain.linearRampToValueAtTime(0, now + FADE);
                n.stop(now + FADE);
              } catch (e) { try { n.stop(); } catch (e2) {} }
              setTimeout(function(){
                try { n.disconnect(); } catch (e) {}
                try { g.disconnect(); } catch (e) {}
              }, FADE * 1000 + 50);
            }
            if (raf) { cancelAnimationFrame(raf); raf = null; }
            hidePlayhead();
            setPlaying(false);
          }

          // a, b in plot time (seconds); el is the audio element to play.
          function play(a, b, el){
            stop();
            var my = seq;
            el = el || recordingEl();
            var c = getCtx(); if (!c || !el) return;
            Array.prototype.forEach.call(allPlayers(), function(x){ if (!x.paused) x.pause(); });
            var m = mapping(el);
            pending = true;                         // decoding: a 2nd press must stop
            loadBuffer(c, el).then(function(B){
              if (my !== seq) return;
              pending = false;
              if (!B) return;
              var sa = Math.max(0, Math.min((a - m.t0) * m.k, B.duration)),
                  sb = Math.max(0, Math.min((b - m.t0) * m.k, B.duration));
              if (sb - sa < 0.005) return;
              var dur = sb - sa, f = Math.min(FADE, dur / 4), t0 = c.currentTime;
              node = c.createBufferSource();
              node.buffer = B;
              gainNode = c.createGain();
              gainNode.gain.setValueAtTime(0, t0);
              gainNode.gain.linearRampToValueAtTime(1, t0 + f);
              gainNode.gain.setValueAtTime(1, t0 + dur - f);
              gainNode.gain.linearRampToValueAtTime(0, t0 + dur);
              node.connect(gainNode);
              gainNode.connect(c.destination);
              node.onended = function(){ if (node) stop(); };
              playMap = m; playFrom = sa; playTo = sb; startedAt = t0;
              node.start(t0, sa, dur);
              setPlaying(true);
              raf = requestAnimationFrame(tick);
            });
          }

          function visible(){
            var g = plotEl();
            var xa = g && g._fullLayout && g._fullLayout.xaxis;
            if (!xa || !xa.range) return null;
            return [Math.min(xa.range[0], xa.range[1]), Math.max(xa.range[0], xa.range[1])];
          }
          // A band too narrow to play (under play()'s 5 ms floor) falls back
          // to the visible window.
          function range(){ return (sel && sel[1] - sel[0] >= 0.005) ? sel : visible(); }
          // A button can pass itself; the audio element sharing its row plays.
          function srcFor(btn){
            if (!btn || !btn.closest) return null;
            var row = btn.closest('.fp-player-row');
            return row ? row.querySelector('audio') : null;
          }
          function playSelection(btn){ var r = range(); if (r) play(r[0], r[1], srcFor(btn)); }
          function playVisible(btn){ var r = visible(); if (r) play(r[0], r[1], srcFor(btn)); }
          function toggle(){ if (node || pending) stop(); else playSelection(); }
          // S key: the synthesised contour as it stands (corrected, once edited).
          function toggleSynth(){
            if (node || pending) { stop(); return; }
            var el = document.querySelector('#fp_corr_sonify .fp-player-row[data-current] audio');
            var r = range(); if (el && r) play(r[0], r[1], el);
          }

          // ---- Selection: one time span for playing and for editing ----
          // A box or lasso on the f0 panel edits the dots inside it (plotly
          // reports them to Shiny itself). A drag on the waveform or a click on
          // a TextGrid interval edits every dot in its time span, sent from
          // here; an f0 box that holds no dots sends an empty list.
          function arr(x){ return x == null ? [] : [].concat(x); }
          function f0Trace(g){
            var d = (g && g.data) || [];
            for (var i = 0; i < d.length; i++) if (d[i].name === 'fp_f0') return {i: i, tr: d[i]};
            return null;
          }
          function framesIn(a, b){
            var f = f0Trace(plotEl()); if (!f) return [];
            var xs = arr(f.tr.x), cd = arr(f.tr.customdata), out = [];
            for (var i = 0; i < xs.length; i++) if (xs[i] >= a && xs[i] <= b) out.push(cd[i]);
            return out;
          }
          function sendFrames(fr){
            if (window.Shiny && Shiny.setInputValue)
              Shiny.setInputValue('fp_corr_span_frames', {token: lastTok, frames: fr}, {priority: 'event'});
          }
          function hasDots(el, ev){
            var f = f0Trace(el);
            return !!(f && ev && ev.points &&
                      ev.points.some(function(p){ return p.curveNumber === f.i; }));
          }
          function onWave(ev){
            var o = (ev && (ev.range || ev.lassoPoints)) || {};
            return Object.prototype.hasOwnProperty.call(o, 'y2');
          }
          // The interval under a click on the TextGrid strip, as [t1, t2].
          function tgSpanAt(g, e){
            if (!tiers.length || !g._fullLayout || !g._fullLayout.xaxis) return null;
            var svg = g.querySelector('.main-svg'); if (!svg) return null;
            var r = svg.getBoundingClientRect(), fl = g._fullLayout, xa = fl.xaxis, s = fl._size;
            var px = e.clientX - r.left, py = e.clientY - r.top;
            if (px < xa._offset || px > xa._offset + xa._length) return null;
            var yp = 1 - (py - s.t) / s.h, t = xa.p2l(px - xa._offset);
            for (var k = 0; k < tiers.length; k++) {
              var T = tiers[k];
              if (yp < T.ymin || yp > T.ymax) continue;
              var t1 = arr(T.t1), t2 = arr(T.t2);
              for (var j = 0; j < t1.length; j++) if (t >= t1[j] && t <= t2[j]) return [t1[j], t2[j]];
            }
            return null;
          }
          // Drop plotly's own box and the dimming it puts on the dots outside
          // it. Plotly answers with an empty plotly_selected (and may emit a
          // deselect); quietDeselect makes the handlers below ignore those.
          function clearPlotlySel(g, then){
            then = then || function(){};
            if (!(g && window.Plotly && g.layout &&
                  ((g.layout.selections && g.layout.selections.length) ||
                   (g.data || []).some(function(t){ return t.selectedpoints != null; })))) {
              then(); return;
            }
            quietDeselect = true;
            Plotly.update(g, {selectedpoints: [null]}, {selections: []}).then(function(){
              quietDeselect = false; setTimeout(then, 0);
            }, function(){ quietDeselect = false; then(); });
          }
          function selectSpan(span){
            sel = span; drawSel();
            clearPlotlySel(plotEl(), function(){
              sel = span; drawSel();
              sendFrames(framesIn(span[0], span[1]));
            });
          }

          function pick(obj){
            if (!obj) return null;
            var k = Object.keys(obj).filter(function(k){ return /^x[0-9]*$/.test(k); })[0];
            return k ? obj[k] : null;
          }
          // Called by the plot's htmlwidgets::onRender on every render. The
          // plot re-renders whenever the selection changes (to highlight the
          // picked frames), so the stored range survives re-renders and is
          // only dropped on a deselect or a change of token.
          function onPlotRender(el, data){
            var tok = data && data.token;
            if (tok !== lastTok) { sel = null; stop(); lastTok = tok; }
            tiers = arr(data && data.tiers);
            if (el._fpSelH) {
              el.removeListener('plotly_selected', el._fpSelH);
              el.removeListener('plotly_selecting', el._fpSelingH);
              el.removeListener('plotly_deselect', el._fpDeselH);
              el.removeListener('plotly_click', el._fpClickH);
              el.removeListener('plotly_relayout', el._fpDrawH);
              el.removeListener('plotly_afterplot', el._fpDrawH);
            }
            // Plain DOM listeners: the TextGrid strip is not a plotly subplot,
            // so plotly reports nothing for clicks on it.
            // A drag along the strip selects from the interval under the
            // press to the interval under the release, like a Shift-click.
            if (!el._fpTgClick) {
              el._fpTgDown = function(e){
                el._fpTgPress = {x: e.clientX, y: e.clientY, span: tgSpanAt(el, e)};
              };
              el._fpTgClick = function(e){
                var span = tgSpanAt(el, e), d = el._fpTgPress;
                el._fpTgPress = null;
                if (d && Math.abs(e.clientX - d.x) + Math.abs(e.clientY - d.y) > 4) {
                  if (!span || !d.span) return;
                  span = [Math.min(d.span[0], span[0]), Math.max(d.span[1], span[1])];
                } else if (!span) return;
                if (e.shiftKey && sel) span = [Math.min(sel[0], span[0]), Math.max(sel[1], span[1])];
                selectSpan(span);
              };
              el._fpTgMove = function(e){
                var on = !!tgSpanAt(el, e);
                if (on !== !!el._fpTgHover) { el._fpTgHover = on; el.style.cursor = on ? 'pointer' : ''; }
              };
              el.addEventListener('mousedown', el._fpTgDown);
              el.addEventListener('click', el._fpTgClick);
              el.addEventListener('mousemove', el._fpTgMove);
            }
            el._fpDrawH = function(){ drawSel(); };
            el.on('plotly_relayout', el._fpDrawH);
            el.on('plotly_afterplot', el._fpDrawH);
            function spanOf(ev){
              var r = null, xs = null;
              var box = pick(ev.range);
              if (box) r = box.slice();
              if (!r) { xs = pick(ev.lassoPoints); }
              if (!r && !xs && ev.points && ev.points.length) {
                xs = ev.points.map(function(p){ return +p.x; }).filter(isFinite);
              }
              if (!r && xs && xs.length) r = [Math.min.apply(null, xs), Math.max.apply(null, xs)];
              return r ? [Math.min(r[0], r[1]), Math.max(r[0], r[1])] : null;
            }
            el._fpSelH = function(ev){
              // Echo of our own clearPlotlySel(): keep the span just chosen.
              if (quietDeselect) return;
              // A plain click emits plotly_selected(undefined). R keeps its
              // frames on a plain click, so the band stays too; a dot click,
              // a double-click or q clears both.
              if (!ev) return;
              sel = spanOf(ev); drawSel();
              var drag = pick(ev.range) || pick(ev.lassoPoints);
              if (!sel || !drag) return;
              if (onWave(ev)) sendFrames(framesIn(sel[0], sel[1]));
              else if (!hasDots(el, ev)) {
                // Nothing inside the box: plotly has dimmed every dot.
                sendFrames([]);
                setTimeout(function(){ clearPlotlySel(el); }, 0);
              }
            };
            // While dragging, the band follows the mouse as in Praat.
            el._fpSelingH = function(ev){
              if (quietDeselect) return;
              if (ev && (pick(ev.range) || pick(ev.lassoPoints))) { sel = spanOf(ev); drawSel(); }
            };
            el._fpDeselH = function(){ if (quietDeselect) return; sel = null; drawSel(); };
            // Clicking a single dot selects just that frame, which spans no
            // time worth playing: the band goes, and Tab plays the visible part.
            el._fpClickH = function(ev){ if (hasDots(el, ev)) { sel = null; drawSel(); } };
            el.on('plotly_selected', el._fpSelH);
            el.on('plotly_selecting', el._fpSelingH);
            el.on('plotly_deselect', el._fpDeselH);
            el.on('plotly_click', el._fpClickH);
            drawSel();
          }

          var st = document.createElement('style');
          st.textContent = '#fp_corr_plot .selectionlayer path, #fp_corr_plot .outline-controllers' +
                           '{display:none !important;}';
          document.head.appendChild(st);

          // Starting any full-length <audio> player stops a slice that is playing.
          document.addEventListener('play', function(e){
            if (node && e.target && e.target.closest &&
                e.target.closest('#fp_corr_audio, #fp_corr_sonify')) stop();
          }, true);

          window.fpPlay = {
            play: play, stop: stop, toggle: toggle, toggleSynth: toggleSynth,
            playSelection: playSelection, playVisible: playVisible,
            _onPlotRender: onPlotRender, _selectSpan: selectSpan,
            _drawPlayhead: drawPlayhead,
            _state: function(){
              return { selection: sel, visible: visible(), playing: !!node,
                       fromAudio: playFrom, toAudio: playTo, map: playMap,
                       fromPlot: playMap.t0 + playFrom / playMap.k,
                       toPlot: playMap.t0 + playTo / playMap.k,
                       cached: cacheKeys.length, context: ctx ? ctx.state : null };
            }
          };
          // The plot may have rendered before this script ran.
          if (window._fpPendingPlot) {
            onPlotRender(window._fpPendingPlot.el, window._fpPendingPlot.data);
            window._fpPendingPlot = null;
          }
        })();
      ")),
      # Keyboard zoom/pan handler — installed once per session
      tags$script(HTML("
        (function(){
          if (window._fpCorrKeyboardZoom) return;
          window._fpCorrKeyboardZoom = true;
          document.addEventListener('keydown', function(e){
            // Skip if focus is in a text-y input
            var t = e.target && e.target.tagName ? e.target.tagName.toLowerCase() : '';
            if (t === 'input' || t === 'textarea' || t === 'select') return;
            // Skip while any modal is open (e.g. the bulk-discard
            // confirmation): Delete/Backspace etc. must not edit the
            // contour behind the dialog.
            if (document.querySelector('.modal.in, .modal.show, .modal[style*=\"display: block\"]')) return;
            // Only act when F0 Correction tab is visible
            var fp = window.Shiny && Shiny.shinyapp ? Shiny.shinyapp.$inputValues : null;
            if (!fp || fp.tabs_fp !== 'F0 Correction') return;
            var nav = document.querySelector('.navbar .nav-link.active');
            if (!nav || nav.textContent.trim() !== 'F0 Processing') return;

            // Action-button shortcuts (don't need the plot to exist).
            // Delete / Backspace → mark selected frames as NA.
            if ((e.key === 'Delete' || e.key === 'Backspace') &&
                !e.metaKey && !e.ctrlKey && !e.altKey) {
              var delBtn = document.getElementById('fp_corr_delete');
              if (delBtn) { e.preventDefault(); delBtn.click(); }
              return;
            }
            // Cmd+Z (Mac) or Ctrl+Z (Win/Linux) → undo last edit.
            if ((e.key === 'z' || e.key === 'Z') &&
                (e.metaKey || e.ctrlKey) && !e.altKey && !e.shiftKey) {
              var undoBtn = document.getElementById('fp_corr_undo');
              if (undoBtn) { e.preventDefault(); undoBtn.click(); }
              return;
            }
            // , / .  → previous / next token (filtered list).
            // Same convention Praat's editor uses; works on every
            // keyboard layout (US, AZERTY, QWERTZ, etc.) without
            // modifiers.
            if (e.key === ',' && !e.metaKey && !e.ctrlKey && !e.altKey) {
              var prevBtn = document.getElementById('fp_corr_prev');
              if (prevBtn) { e.preventDefault(); prevBtn.click(); }
              return;
            }
            if (e.key === '.' && !e.metaKey && !e.ctrlKey && !e.altKey) {
              var nextBtn = document.getElementById('fp_corr_next');
              if (nextBtn) { e.preventDefault(); nextBtn.click(); }
              return;
            }
            // x → discard the current token, or restore it if already
            // discarded (the sidebar renders exactly one of the two buttons,
            // matching the token's state; ✗ is the picker marker, hence x).
            if ((e.key === 'x' || e.key === 'X') && !e.metaKey && !e.ctrlKey && !e.altKey) {
              var xBtn = document.getElementById('fp_corr_discard') ||
                         document.getElementById('fp_corr_restore');
              if (xBtn) { e.preventDefault(); xBtn.click(); }
              return;
            }
            // Tab (Praat's play key) or p → play the grey selection on the plot,
            // or the visible window when nothing is selected; again to stop.
            // Text fields return early above, so Tab still moves between
            // inputs; only page-level Tab is taken on this tab.
            if ((e.key === 'Tab' && !e.shiftKey || e.key === 'p' || e.key === 'P') &&
                !e.metaKey && !e.ctrlKey && !e.altKey) {
              if (window.fpPlay) { e.preventDefault(); window.fpPlay.toggle(); }
              return;
            }
            // s → the same span, played from the synthesised f0 contour.
            if ((e.key === 's' || e.key === 'S') && !e.metaKey && !e.ctrlKey && !e.altKey) {
              if (window.fpPlay) { e.preventDefault(); window.fpPlay.toggleSynth(); }
              return;
            }
            // q → quit / clear the current point / box / lasso selection, so you
            // can start a fresh selection (or just drop the highlighted frames)
            // without dragging an empty box. (Esc is avoided as browsers bind it
            // to stop-loading / exit-fullscreen.) Removes the visual outline and
            // nulls the Shiny-side selection inputs the plot reads from.
            if ((e.key === 'q' || e.key === 'Q') && !e.metaKey && !e.ctrlKey && !e.altKey) {
              var pdiv = document.getElementById('fp_corr_plot');
              if (pdiv) {
                try {
                  var zl = pdiv._fullLayout && pdiv._fullLayout._zoomlayer;
                  if (zl) zl.selectAll('.select-outline').remove();
                  if (typeof pdiv.emit === 'function') pdiv.emit('plotly_deselect');
                } catch (err) {}
              }
              if (window.Shiny && Shiny.setInputValue) {
                Shiny.setInputValue('plotly_selected-fp_corr_plot', null, {priority: 'event'});
                Shiny.setInputValue('plotly_click-fp_corr_plot', null, {priority: 'event'});
              }
              e.preventDefault();
              return;
            }

            var gd = document.getElementById('fp_corr_plot');
            if (!gd || !gd._fullLayout || !gd._fullLayout.xaxis) return;
            var xa = gd._fullLayout.xaxis;
            var range = xa.range; if (!range || range.length !== 2) return;
            var lo = range[0], hi = range[1], span = hi - lo, mid = (lo + hi) / 2;
            var newRange = null, reset = false, prevent = true;
            switch (e.key) {
              case '+': case '=':
                newRange = [mid - span * 0.4,  mid + span * 0.4]; break;   // zoom in
              case '-': case '_':
                newRange = [mid - span * 0.625, mid + span * 0.625]; break; // zoom out
              case 'ArrowLeft':
                newRange = [lo - span * 0.2, hi - span * 0.2]; break;       // pan left
              case 'ArrowRight':
                newRange = [lo + span * 0.2, hi + span * 0.2]; break;       // pan right
              case '0':
                reset = true; break;                                        // reset
              default:
                prevent = false; return;
            }
            // stopPropagation (in capture phase, see addEventListener below)
            // keeps the focused tab's Bootstrap arrow-key navigation from
            // swallowing Left/Right and switching sub-tabs instead of panning.
            if (prevent) { e.preventDefault(); e.stopPropagation(); }
            if (reset)  Plotly.relayout(gd, {'xaxis.autorange': true});
            else        Plotly.relayout(gd, {'xaxis.range': newRange});
          }, true);
        })();
      ")),
      guide_box("F0 Correction guide",
        tags$p(style = "margin: 6px 0 6px 0;",
          nows("Work on one token at a time. Pick one in the sidebar, or step ",
               "through with ", HTML("&#9664;"), " / ", HTML("&#9654;"), ". ",
               "Select frames on the plot, listen, then apply one of the edits in the sidebar.")),
        tags$ul(style = "margin-bottom: 4px; padding-left: 18px;",
          tags$li(nows(tags$strong("Selecting:"),
            " one selection serves both listening and editing, and its stretch is shaded grey.",
            tags$ul(style = "padding-left: 16px; margin: 2px 0;",
              tags$li("A ", tags$strong("box / lasso"), " on the f0 dots selects the dots inside it."),
              tags$li("A drag on the waveform, or a click on a TextGrid interval (",
                      tags$kbd("Shift"), "-click or drag along the tier to span several), ",
                      "selects every dot in that stretch."),
              tags$li("A click on one dot selects just that frame, marked by an orange line; ",
                      tags$kbd("Tab"), " then plays the visible part."),
              tags$li("A double-click on the plot, or ", tags$kbd("Q"), ", clears the selection.")))),
          tags$li(nows(tags$strong("Listening:"),
            tags$ul(style = "padding-left: 16px; margin: 2px 0;",
              tags$li(nows(tags$kbd("Tab"), " or ", tags$code("Selection"),
                      " on the play bar above the plot plays the grey stretch, as in Praat, ",
                      "or the visible part if no stretch is selected.")),
              tags$li(nows(tags$kbd("S"), " plays the same stretch from the synthesised f0 ",
                      "contour (the corrected one once you have edited), to compare with the recording.")),
              tags$li("Press the key again to stop. A red line follows the playback, and each ",
                      "stretch fades in and out over 5 ms so its edges do not click."),
              tags$li("A few dots' worth sounds more like a click than a pitch: to judge the ",
                      "contour, select a vowel or more.")))),
          tags$li(nows(tags$strong("Quick edits:"), " ", tags$code("÷ 2"),
            " (fix octave doubling), ", tags$code("× 2"),
            " (fix octave halving), ", tags$code("Delete"),
            " (set selected frames to NA).")),
          tags$li(nows(tags$strong("Smooth:"),
            " replace each selected frame by a centered ", tags$em("median"),
            " (recommended for f0) or ", tags$em("mean"), " over the ",
            tags$em("window"), ", i.e. ", tags$em("N"),
            " consecutive frames (3 / 5 / 7) centered on the selected one.")),
          tags$li(nows(tags$strong("Interpolate / Extrapolate:"),
            " replace selected frames by a ", tags$em("linear"), ", ",
            tags$em("parabola"), " (local quadratic) or ",
            tags$em("spline"), " (cubic) fit through the nearest ",
            tags$em("N"), " non-selected valid frames (the ", tags$em("window"),
            "). If a selected frame is past the last valid anchor, the same fit ",
            "extrapolates.")),
          tags$li(tags$strong("Manual entry:"),
            " type a specific Hz value and click ", tags$code("Apply"),
            " to set every selected frame to it."),
          tags$li(nows(tags$strong("Whole token:"), " ",
            tags$code("Discard token"),
            " drops the token instead of repairing it. Non-destructive: the ",
            "values are kept and the downloads mark it ",
            tags$code("token_dropped = TRUE"), " for you to filter out ",
            "downstream. ", tags$code("Restore token"), " brings it back.")),
          tags$li(nows(tags$strong("Note (optional):"),
            " type a reason before applying an edit or discard — it is ",
            "saved with that action as the ", tags$code("note"),
            " column of the Edit log, then cleared.")),
          tags$li(tags$strong("Praat candidates"),
            " (only when the token came from a ", tags$code(".Pitch"),
            " file): when exactly one frame is selected, alternative ",
            "Praat-extracted candidates appear in the sidebar with their ",
            "strengths, then click one to pick it.")
        ),
        tags$p(style = "margin: 6px 0 0 0;",
          tags$strong("Undo last edit"), " reverts the most recent change. ",
          "When you're done, download the corrected f0 from the sidebar."
        ),
        # Collapsible keyboard reference
        tags$details(style = "margin-top: 8px;",
          tags$summary(style = "cursor: pointer; color: #2c5f4f; font-weight: 600; font-size: 0.88rem;",
                       icon("keyboard"), " Keyboard shortcuts"),
          tags$div(class = "kbd-ref",
            tags$div(class = "kbd-set-title", "Edits"),
            tags$div(class = "kbd-row",
              tags$div(class = "kbd-keys",
                tags$kbd("Delete"), tags$span(class = "sep", "/"), tags$kbd("Backspace")),
              tags$div(class = "kbd-desc", "Mark the selected frames as NA (deleted).")),
            tags$div(class = "kbd-row",
              tags$div(class = "kbd-keys",
                tags$kbd("Cmd"), "+", tags$kbd("Z"),
                tags$span(class = "sep", "/"),
                tags$kbd("Ctrl"), "+", tags$kbd("Z")),
              tags$div(class = "kbd-desc", "Undo the last edit.")),
            tags$div(class = "kbd-row",
              tags$div(class = "kbd-keys", tags$kbd("X")),
              tags$div(class = "kbd-desc",
                       "Discard the whole token (✗), or restore it if already discarded.")),

            tags$div(class = "kbd-set-title", "Selection"),
            tags$div(class = "kbd-row",
              tags$div(class = "kbd-keys", tags$kbd("Q")),
              tags$div(class = "kbd-desc", "Clear the current point / box / lasso selection.")),

            tags$div(class = "kbd-set-title", "Playback"),
            tags$div(class = "kbd-row",
              tags$div(class = "kbd-keys",
                tags$kbd("Tab"), tags$span(class = "sep", "/"), tags$kbd("P")),
              tags$div(class = "kbd-desc",
                       "Play the grey selection, or the visible part if no stretch is selected (as in Praat). Press again to stop.")),
            tags$div(class = "kbd-row",
              tags$div(class = "kbd-keys", tags$kbd("S")),
              tags$div(class = "kbd-desc",
                       "Play the same stretch from the synthesised f0 contour (the corrected one once you have edited). Press again to stop.")),

            tags$div(class = "kbd-set-title", "Navigation"),
            tags$div(class = "kbd-row",
              tags$div(class = "kbd-keys", tags$kbd(",")),
              tags$div(class = "kbd-desc", "Previous token.")),
            tags$div(class = "kbd-row",
              tags$div(class = "kbd-keys", tags$kbd(".")),
              tags$div(class = "kbd-desc", "Next token.")),

            tags$div(class = "kbd-set-title", "Plot zoom / pan"),
            tags$div(class = "kbd-row",
              tags$div(class = "kbd-keys",
                tags$kbd("+"), tags$span(class = "sep", "/"), tags$kbd("-")),
              tags$div(class = "kbd-desc", "Zoom in / out (or use the mouse wheel).")),
            tags$div(class = "kbd-row",
              tags$div(class = "kbd-keys",
                tags$kbd("←"), tags$span(class = "sep", "/"), tags$kbd("→")),
              tags$div(class = "kbd-desc", "Pan left / right.")),
            tags$div(class = "kbd-row",
              tags$div(class = "kbd-keys", tags$kbd("0")),
              tags$div(class = "kbd-desc", "Reset zoom (time axis only)."))
          )
        )
      ),

      # ---- Resume-across-sessions illustration (collapsible) ----
      tags$style(HTML("
        .resume-wrap {
          background: #fffaf0;
          border: 1px solid #f0e2bf;
          border-radius: 8px;
          padding: 7px 18px 9px 18px;
          margin-bottom: 8px;
        }
        .resume-wrap > summary {
          cursor: pointer;
          font-weight: 700;
          color: #6b4d10;
          font-size: 0.95rem;
          padding: 1px 0;
          list-style: none;
        }
        .resume-wrap > summary::before {
          content: '▸';
          display: inline-block;
          color: #c89c30;
          margin-right: 8px;
          transition: transform 0.15s ease;
        }
        .resume-wrap[open] > summary::before { transform: rotate(90deg); }
        .resume-flow {
          display: flex;
          align-items: stretch;
          gap: 14px;
          margin-top: 14px;
          flex-wrap: wrap;
        }
        .resume-card {
          flex: 1 1 280px;
          background: #ffffff;
          border: 1px solid #e6dec3;
          border-radius: 8px;
          padding: 14px 16px;
          font-size: 0.86rem;
          color: #444;
          box-shadow: 0 1px 3px rgba(123, 99, 26, 0.05);
        }
        .resume-card .resume-card-title {
          color: #2c5f4f;
          font-weight: 700;
          font-size: 0.95rem;
          margin: 0 0 4px 0;
          display: flex;
          align-items: center;
          gap: 8px;
        }
        /* Numbered step circles */
        .resume-steps {
          list-style: none;
          padding-left: 0;
          margin: 0;
          counter-reset: step;
        }
        .resume-steps > li {
          counter-increment: step;
          position: relative;
          padding-left: 32px;
          margin-bottom: 10px;
          line-height: 1.5;
        }
        .resume-steps > li::before {
          content: counter(step);
          position: absolute;
          left: 0; top: 1px;
          width: 22px; height: 22px;
          background: #78c2ad;
          color: #ffffff;
          border-radius: 50%;
          text-align: center;
          font-size: 0.74rem;
          font-weight: 700;
          line-height: 22px;
        }
        /* Inline 'tab name' chip — no margin so adjacent punctuation
           (e.g. periods, commas) sits flush against the chip. */
        .tab-chip {
          display: inline-block;
          background: #e8f5f0;
          color: #2c5f4f;
          padding: 1px 9px;
          border-radius: 10px;
          font-family: 'SFMono-Regular', Menlo, Consolas, monospace;
          font-size: 0.76rem;
          font-weight: 600;
          white-space: nowrap;
        }
        /* Inline 'button' chip — same reasoning as .tab-chip above. */
        .btn-chip {
          display: inline-block;
          background: #ffffff;
          border: 1px solid #c8d4cf;
          color: #2c5f4f;
          padding: 1px 8px;
          border-radius: 4px;
          font-size: 0.78rem;
          font-weight: 600;
          white-space: nowrap;
          box-shadow: 0 1px 2px rgba(0,0,0,0.04);
        }
        /* Tab-path subtitle under each step card title */
        .resume-card-subtitle {
          font-size: 0.78rem;
          color: #777;
          margin: -8px 0 12px 0;
          padding-bottom: 8px;
          border-bottom: 1px solid #f0e9d4;
        }
        .resume-card-subtitle .tab-chip {
          font-size: 0.72rem;
          padding: 1px 7px;
        }
        /* Centre column: animated arrow + CSV file pill */
        .resume-arrow {
          display: flex;
          flex-direction: column;
          align-items: center;
          justify-content: center;
          min-width: 130px;
          padding: 8px 0;
        }
        .resume-arrow .resume-arrow-svg {
          font-size: 1.8rem;
          color: #78c2ad;
          line-height: 1;
          margin-bottom: 6px;
          animation: resume-bounce 2.2s ease-in-out infinite;
        }
        @keyframes resume-bounce {
          0%, 100% { transform: translateX(0); }
          50%      { transform: translateX(6px); }
        }
        .resume-arrow .resume-file {
          background: #fff3d4;
          border: 1px solid #e8c860;
          color: #5a4010;
          padding: 5px 10px;
          border-radius: 6px;
          font-family: 'SFMono-Regular', Menlo, Consolas, monospace;
          font-size: 0.78rem;
          font-weight: 600;
          white-space: nowrap;
          box-shadow: 0 2px 5px rgba(184, 132, 26, 0.10);
        }
        .resume-arrow .resume-file-note {
          color: #777;
          font-size: 0.74rem;
          text-align: center;
          margin-top: 6px;
          max-width: 130px;
        }
        @media (max-width: 720px) {
          .resume-arrow { min-width: auto; flex-direction: row; gap: 10px; padding: 6px 0; }
          .resume-arrow .resume-arrow-svg { transform: rotate(90deg); margin: 0; animation: none; }
        }
      ")),

      # ---- Speaker / tone / flagged filter workflow (collapsible) ----
      # Reuses the same .resume-* CSS classes from the resume illustration
      # above for visual consistency.
      tags$details(class = "resume-wrap",
        tags$summary(icon("filter"),
                     " Want to filter by speaker, tone, or potential f0 artefacts? ",
                     tags$span(style = "color: #b08a35; font-weight: 400; font-size: 0.82rem;",
                               "(click to expand)")),
        tags$p(style = "margin: 10px 0 0 0; color: #5a4d2c; font-size: 0.88rem;",
          tags$strong("Speaker and tone"),
          " come from the metadata added in F0 Extraction, or from the f0 CSV ",
          "loaded there, with no upload here. ",
          tags$strong("Potential f0 artefacts"),
          " (tokens that pitch tracking may have got wrong, such as octave ",
          "jumps or out-of-range values) come from a CSV you download from the ",
          tags$span(class = "tab-chip", "Inspect"),
          " tab in F0 Analysis and upload here."),
        tags$div(class = "resume-flow",

          # ----- Step 1: Extract + tag metadata -----
          tags$div(class = "resume-card",
            tags$div(class = "resume-card-title",
              icon("microphone-lines"), " Step 1. Extract f0 + tag metadata"),
            tags$div(class = "resume-card-subtitle",
              tags$span(class = "tab-chip", "F0 Processing"),
              HTML(" &rarr; "),
              tags$span(class = "tab-chip", "F0 Extraction")),
            tags$ol(class = "resume-steps",
              tags$li("Under ", tags$strong("Metadata"),
                      ", attach speaker / tone / etc. either by ",
                      tags$span(class = "btn-chip", "Upload metadata CSV"),
                      " or ",
                      tags$span(class = "btn-chip", "Derive from filename"),
                      "."),
              tags$li("Run extraction on your ", tags$code(".wav"),
                      " files (or upload a pre-extracted CSV)."),
              tags$li("Click ",
                      tags$span(class = "btn-chip", icon("download"), " Download f0 (CSV)"),
                      " and keep the file handy.")
            )
          ),

          # ----- Step 2: Inspect in F0 Analysis -----
          tags$div(class = "resume-card",
            tags$div(class = "resume-card-title",
              icon("magnifying-glass"), " Step 2. Inspect for artefacts"),
            tags$div(class = "resume-card-subtitle",
              tags$span(class = "tab-chip", "F0 Analysis"),
              HTML(" &rarr; "),
              tags$span(class = "tab-chip", "Inspect")),
            tags$ol(class = "resume-steps",
              tags$li("In ",
                      tags$span(class = "tab-chip", "Start"),
                      ", upload the f0 CSV from step 1."),
              tags$li("Open ",
                      tags$span(class = "tab-chip", "Inspect"),
                      ", run the inspection (it flags tokens with potential ",
                      "f0 artefacts)."),
              tags$li("Click ",
                      tags$span(class = "btn-chip", icon("download"), " Download Inspected Data"),
                      " (or the flagged-only subset).")
            )
          ),

          # ----- Step 3: Upload back here as filter -----
          tags$div(class = "resume-card",
            tags$div(class = "resume-card-title",
              icon("filter"), " Step 3. Apply as filter"),
            tags$div(class = "resume-card-subtitle",
              tags$span(class = "tab-chip", "F0 Processing"),
              HTML(" &rarr; "),
              tags$span(class = "tab-chip", "F0 Correction")),
            tags$ol(class = "resume-steps",
              tags$li("Open the ",
                      tags$strong("Filter by potential f0 artefacts"),
                      " drawer in the sidebar."),
              tags$li("Upload the CSV and pick its token ID variable."),
              tags$li("The speaker and tone filter needs no upload. Under ",
                      tags$strong("Filter by speaker or tone"),
                      ", it reads the metadata from Step 1."),
              tags$li("Filters become live, and tokens with frame-level ",
                      "artefact flags get a ",
                      tags$strong("●"),
                      " in the token picker."),
              tags$li(nows("Big corpus? Click ",
                           tags$span(class = "btn-chip", icon("ban"),
                                     " Discard all flagged tokens"),
                           " to mark the whole flagged set as discarded in ",
                           "one go, then review it and ", tags$strong("Restore"),
                           " any worth repairing."))
            )
          )
        ),

        # Shortcut: speaker/tone only without inspection
        tags$div(style = paste(
            "margin-top: 14px; padding: 10px 14px;",
            "background: #fff8f0; border-left: 3px solid #e8c860;",
            "border-radius: 4px; font-size: 0.85rem; color: #5a4d2c;"),
          tags$strong(icon("bolt"), " Shortcut:"),
          " if you only need ", tags$em("speaker"), " or ",
          tags$em("tone"), " filtering (no artefact flagging), skip steps 2 ",
          "and 3. ", tags$strong("Filter by speaker or tone"),
          " reads the metadata from step 1."
        )
      ),

      # ---- Bulk-discard workflow for big corpora (collapsible) ----
      # Discard the flagged set, then review it. Same .resume-* CSS classes
      # as the illustrations above for visual consistency; the Inspect
      # summary and the flagged-CSV loader point here when the corpus size
      # and flagged share make this route attractive (offer_bulk_triage()
      # in global.R). nows() keeps punctuation flush against chips; see
      # its definition in global.R.
      tags$details(class = "resume-wrap",
        # bolt, matching the other two fast-path surfaces: the Inspect
        # summary's offer box and the "Shortcut" note in the filter card.
        tags$summary(icon("bolt"),
                     " Big corpus, small flagged set? Bulk discard and review ",
                     tags$span(style = "color: #b08a35; font-weight: 400; font-size: 0.82rem;",
                               "(click to expand)")),
        tags$p(style = "margin: 10px 0 0 0; color: #5a4d2c; font-size: 0.88rem;",
          nows("When only a small share of a large corpus is flagged, repairing ",
               "every flagged token is rarely worth the time. If the flagged set ",
               "is small enough to look through, review it before discarding: ",
               "step through the flagged tokens and press ", tags$kbd("X"),
               " on the ones beyond repair. For a set too large for that, discard the whole ",
               "flagged set in one click, then review the discards and keep back ",
               "any worth repairing. Reviewing is optional: you can discard the ",
               "set and move on. Discarding is ", tags$strong("non-destructive"),
               ": every f0 value is kept, and the downloads mark the tokens with ",
               tags$code("token_dropped = TRUE"), ".")),
        tags$div(class = "resume-flow",

          # ----- Step 1: flag artefacts -----
          tags$div(class = "resume-card",
            tags$div(class = "resume-card-title",
              icon("magnifying-glass"), " Step 1. Flag artefacts"),
            tags$div(class = "resume-card-subtitle",
              tags$span(class = "tab-chip", "F0 Analysis"),
              HTML(" &rarr; "),
              tags$span(class = "tab-chip", "Inspect")),
            tags$ol(class = "resume-steps",
              tags$li(nows("In ", tags$span(class = "tab-chip", "Start"),
                           ", upload the extracted f0 CSV.")),
              tags$li(nows("Run the inspection in ",
                           tags$span(class = "tab-chip", "Inspect"), ".")),
              tags$li(nows("Click ",
                           tags$span(class = "btn-chip", icon("download"),
                                     " Download Inspected Data"),
                           " (or the flagged-only subset)."))
            )
          ),

          # ----- Step 2: discard all flagged -----
          tags$div(class = "resume-card",
            tags$div(class = "resume-card-title",
              icon("ban"), " Step 2. Discard all flagged"),
            tags$div(class = "resume-card-subtitle",
              tags$span(class = "tab-chip", "F0 Processing"),
              HTML(" &rarr; "),
              tags$span(class = "tab-chip", "F0 Correction")),
            tags$ol(class = "resume-steps",
              tags$li(nows("Upload the CSV in the ",
                           tags$strong("Filter by potential f0 artefacts"),
                           " drawer.")),
              tags$li(nows("Optionally untick some ",
                           tags$strong("Keep flag types"),
                           " to work one artefact class at a time, e.g. octave ",
                           "jumps only.")),
              tags$li(nows("Click ",
                           tags$span(class = "btn-chip", icon("ban"),
                                     " Discard all flagged tokens"),
                           " and confirm. The dialog reports what share of the ",
                           "corpus that is — overall and per speaker × tone, ",
                           "with fully discarded groups highlighted — and the ",
                           "whole set gets ", tags$strong("✗"), " in one go.")),
              tags$li(nows("Afterwards, ",
                           tags$span(class = "btn-chip", icon("table-cells"),
                                     " Breakdown"),
                           " (next to the Discard / Restore buttons) reopens ",
                           "the same by-speaker / by-tone table for the ",
                           "current state."))
            )
          ),

          # ----- Step 3: review (optional) -----
          tags$div(class = "resume-card",
            tags$div(class = "resume-card-title",
              icon("rotate-left"), " Step 3. Review (optional)"),
            tags$div(class = "resume-card-subtitle",
              tags$span(class = "tab-chip", "F0 Correction"),
              HTML(" &rarr; "),
              tags$span(class = "tab-chip", "Filter by edit / discard status")),
            tags$ol(class = "resume-steps",
              tags$li(nows("Pick ", tags$span(class = "btn-chip", "Only discarded"),
                           " and step through with ", tags$kbd(","), " / ",
                           tags$kbd("."), ", listening and checking the waveform.")),
              tags$li(nows("Click ",
                           tags$span(class = "btn-chip", icon("rotate-left"),
                                     " Restore token"),
                           " for any contour worth repairing (the picker advances ",
                           "to the next discard), then fix its frames.")),
              tags$li(nows("Happy to drop them all? Skip this step. Either way, ",
                           "download ",
                           tags$span(class = "btn-chip", icon("download"),
                                     " All tokens"), " when done."))
            )
          )
        ),

        # Downstream note
        tags$div(style = paste(
            "margin-top: 14px; padding: 10px 14px;",
            "background: #fff8f0; border-left: 3px solid #e8c860;",
            "border-radius: 4px; font-size: 0.85rem; color: #5a4d2c;"),
          nows(tags$strong(icon("arrow-right"), " Downstream:"),
               " re-upload the downloaded CSV in ",
               tags$span(class = "tab-chip", "F0 Analysis"),
               HTML(" &rarr; "),
               tags$span(class = "tab-chip", "Start"),
               " and the discarded tokens are detected and excluded ",
               "automatically (a sidebar checkbox brings them back). Outside ",
               "the app, drop them yourself: ",
               tags$code("subset(d, !token_dropped)"), ".")
        )
      ),

      # ---- Link to the full waveform-reading guide (Data Collection tab) ----
      tags$details(class = "resume-wrap",
        tags$summary(icon("wave-square"),
          " Not sure if an f0 value is a tracking error or genuine?",
          tags$span(style = "color: #b08a35; font-weight: 400; font-size: 0.82rem;",
                    " (click to expand)")),
        tags$p(style = "margin:10px 0 10px 0; color:#5a4d2c; font-size:0.88rem;",
          "The waveform is the ground truth. An illustrated guide covering the ",
          "glottal period, octave errors, voice-quality patterns, and how to tell a ",
          "genuine tracking error (correct it) from real-but-messy phonation ",
          "(prevent over cleaning) lives under ",
          HTML("<strong>Data Collection</strong>.")),
        tags$a(href = "#", class = "btn btn-sm",
          style = "background:#78c2ad; color:#fff; font-weight:600; border:none;",
          onclick = "Shiny.setInputValue('about_nav_target', 'Data Collection|Reading waveform', {priority:'event'}); return false;",
          icon("arrow-right"),
          " Open the guide")
      ),

      # ---- Resume across sessions (placed below the other guides) ----
      tags$details(class = "resume-wrap",
        tags$summary(icon("rotate"),
                     " Continue later? Resume work across sessions ",
                     tags$span(style = "color: #b08a35; font-weight: 400; font-size: 0.82rem;",
                               "(click to expand)")),
        tags$p(style = "margin: 10px 0 0 0; color: #5a4d2c; font-size: 0.88rem;",
          tags$strong("Before you close the app or leave it idle"),
          ", click ",
          tags$span(class = "btn-chip", icon("download"), " Download all tokens"),
          " from the sidebar. The downloaded CSV is your save file. ",
          "Re-upload it in ",
          tags$span(class = "tab-chip", "F0 Extraction"),
          " next time, and the ",
          tags$span(class = "tab-chip", "F0 Correction"),
          " tab will restore your progress automatically:"),
        tags$div(class = "resume-flow",

          # ----- Session 1 -----
          tags$div(class = "resume-card",
            tags$div(class = "resume-card-title",
              icon("pen-to-square"), " Session 1: edit + download"),
            tags$ol(class = "resume-steps",
              tags$li(nows("Make your edits in ",
                      tags$span(class = "tab-chip", "F0 Correction"), ".")),
              tags$li("Click ",
                      tags$span(class = "btn-chip", icon("download"), " Download all tokens"),
                      " and save ", tags$code("all_correctedf0.csv"),
                      " somewhere safe."),
              tags$li("(Recommended) Click ",
                      tags$span(class = "btn-chip", icon("download"), " Download edit log (CSV)"),
                      " to keep an action-by-action history of what you ",
                      "changed."),
              tags$li("Close the app whenever.")
            )
          ),

          # ----- Arrow + file -----
          tags$div(class = "resume-arrow",
            tags$div(class = "resume-arrow-svg", HTML("&#10142;")),
            tags$div(class = "resume-file",
                     icon("file-csv"), " all_correctedf0.csv"),
            tags$div(class = "resume-file-note",
              "carries ", tags$code("f0_corrected"), " + ", tags$code("edited"),
              " + ", tags$code("token_dropped"),
              ", plus any landmark and metadata columns, kept on re-upload"),
            tags$div(class = "resume-file", style = "margin-top: 12px;",
                     icon("file-csv"), " edit_log_....csv"),
            tags$div(class = "resume-file-note",
              tags$em("(optional)"), " action-by-action history")
          ),

          # ----- Session 2 -----
          tags$div(class = "resume-card",
            tags$div(class = "resume-card-title",
              icon("play"), " Session 2: upload + continue"),
            tags$ol(class = "resume-steps",
              tags$li("Open the app. In ",
                      tags$span(class = "tab-chip", "Start"),
                      ", re-upload your ", tags$code(".wav"), " files."),
              tags$li("Go to ",
                      tags$span(class = "tab-chip", "F0 Extraction"),
                      ", choose ",
                      tags$span(class = "btn-chip", "Upload existing f0 CSV"),
                      ", and pick the ", tags$code("all_correctedf0.csv"),
                      " you saved at the end of session 1."),
              tags$li("Open ",
                      tags$span(class = "tab-chip", "F0 Correction"),
                      ": a notification confirms the restore, and ✎ / ✗ marks, ",
                      "edited dots, discards, and the edit-status banner ",
                      "recover automatically."),
              tags$li("(Optional) Still in ",
                      tags$span(class = "tab-chip", "F0 Correction"),
                      ", click ",
                      tags$span(class = "btn-chip", icon("upload"), " Upload edit log"),
                      " and pick the ", tags$code("edit_log_....csv"),
                      " you saved to bring the action-by-action history back into the Edit log table."),
              tags$li("Open the ",
                      tags$strong("Filter by edit / discard status"),
                      " drawer and pick ",
                      tags$span(class = "btn-chip", "Only unedited"),
                      " to pick up exactly where you left off.")
            )
          )
        )
      ),

      # Idle-timeout reminder: arm a client-side timer that nudges the user to
      # save before shinyapps.io drops an inactive session. Resets on any
      # interaction; fires input$fp_idle_warning after ~10 idle minutes.
      # The first interaction after the warning fires also dismisses it
      # (fp_idle_resume -> removeNotification), so the message does not sit
      # stale while the user is back at work; it returns after the next
      # ten idle minutes.
      tags$script(HTML("(function(){ if(window.__shinytoneIdleWarn) return; window.__shinytoneIdleWarn=true; var IDLE_MS=10*60*1000, t=null, fired=false; function arm(){ if(t) clearTimeout(t); if(fired){ fired=false; if(window.Shiny && Shiny.setInputValue){ Shiny.setInputValue('fp_idle_resume', Date.now(), {priority:'event'}); } } t=setTimeout(function(){ if(window.Shiny && Shiny.setInputValue){ fired=true; Shiny.setInputValue('fp_idle_warning', Date.now(), {priority:'event'}); } }, IDLE_MS); } ['mousemove','mousedown','keydown','scroll','touchstart','click'].forEach(function(ev){ document.addEventListener(ev, arm, {passive:true}); }); arm(); })();")),

      tags$h4("Audio"),
      uiOutput("fp_corr_audio"),
      tags$h4(style = "margin-top: 14px;", "Waveform + f0"),
      tags$p(style = "color: #888; font-size: 0.82rem; margin: 0 0 6px 0; line-height: 1.7;",
        tags$strong("Plot:"), " mouse wheel or ",
        tags$kbd("+"), " / ", tags$kbd("-"), " to zoom, ",
        tags$kbd("←"), " / ", tags$kbd("→"), " to pan, ",
        tags$kbd("0"), " to reset (time axis only).",
        tags$br(),
        tags$strong("Edits:"), " ",
        tags$kbd("Delete"), " (or ", tags$kbd("Backspace"),
        ") mark selected frames as NA, ",
        tags$kbd("Cmd"), "+", tags$kbd("Z"),
        " / ", tags$kbd("Ctrl"), "+", tags$kbd("Z"),
        " undo the last edit, ",
        tags$kbd("X"), " discard / restore the token, ",
        tags$kbd(","), " / ", tags$kbd("."), " previous / next token.",
        tags$br(),
        tags$span(style = "display:inline-flex; align-items:center; gap:6px; vertical-align:middle;",
          tags$strong("Dot size = intensity:"),
          tags$span(style = "display:inline-block; width:8px; height:8px; border-radius:50%; background:#5cb89a; border:1px solid #2c5f4f;"),
          tags$span(style = "display:inline-block; width:11px; height:11px; border-radius:50%; background:#5cb89a; border:1px solid #2c5f4f;"),
          tags$span(style = "display:inline-block; width:14px; height:14px; border-radius:50%; background:#5cb89a; border:1px solid #2c5f4f;"),
          tags$span("quieter → louder, scaled within each token (hover for value); uniform size if the data has no intensity"))),
      uiOutput("fp_corr_plot_legend"),
      uiOutput("fp_corr_dropped_status"),
      uiOutput("fp_corr_edit_status"),
      uiOutput("fp_corr_playbar"),
      plotly::plotlyOutput("fp_corr_plot", height = "560px"),
      uiOutput("fp_corr_tg_note"),
      # Sonify the (edited) contour, placed below the plot so the top stays
      # uncluttered. Synthetic only (complex tone or vowel) via sonify_f0() --
      # not the recorded voice. Boxed + lightly tinted to set it apart.
      tags$div(
        style = paste0("margin-top: 16px; background:#f4faf8; ",
                       "border:1px solid #dcebe4; border-radius:8px; padding:12px 16px;"),
        tags$h4(style = "margin-top: 0;", icon("headphones"), " Hear the f0 contour"),
        tags$p(style = "color:#777; font-size:0.82rem; margin:0 0 8px; line-height:1.6;",
          "A synthesised glide that traces the contour and intensity above, so you can ",
          "hear whether your edit improved the pitch track. Not the recorded voice."),
        tags$div(style = "display:flex; gap:10px; flex-wrap:wrap; align-items:center; margin-bottom:8px;",
          tags$strong(style = "font-size:0.86rem; cursor:help;",
            title = paste("Complex tone: a buzzy harmonic tone (12 harmonics,",
                          "amplitude roll-off 0.7). Vowel: source-filter synthesis (/a/, /i/, /u/).",
                          "Both glide along the f0; only the timbre differs."),
            "Timbre:"),
          tags$div(style = "margin-bottom:-1rem;",      # cancel radioButtons' bottom margin
            radioButtons("fp_corr_sonify_source", NULL,
                         c("Complex tone" = "complex", "Vowel" = "vowel"),
                         selected = "complex", inline = TRUE)),
          conditionalPanel("input.fp_corr_sonify_source == 'vowel'",
            tags$div(style = "margin-bottom:-1rem;",
              selectInput("fp_corr_sonify_vowel", NULL,
                          c("/a/" = "a", "/i/" = "i", "/u/" = "u"),
                          selected = "a", width = "84px")))),
        uiOutput("fp_corr_sonify")),
      tags$h4(style = "margin-top: 16px;", "Edit log"),
      tags$div(style = "display: flex; align-items: center; gap: 12px; margin-bottom: 4px; flex-wrap: wrap;",
        downloadButton("fp_corr_log_download", "Download edit log (CSV)",
                       icon = icon("download")),
        actionButton("fp_corr_log_clear", "Clear log", icon = icon("eraser"),
                     class = "btn-sm"),
        tags$span(style = "color: #888; font-size: 0.8rem; font-style: italic;",
                  "Chronological record of every edit applied in this session.")
      ),
      tags$div(style = "margin-bottom: 6px; max-width: 420px;",
        tags$div(style = "color:#333; font-size:0.82rem; font-weight:500; margin-bottom:4px;",
                 "Restore a saved log:"),
        fileInput("fp_corr_log_upload", NULL, accept = ".csv",
                  buttonLabel = "Upload edit log", placeholder = "edit_log_....csv")
      ),
      DT::dataTableOutput("fp_corr_edits_table")
    )
  })

  # Chronological edit log: one row per finalised apply_edit this session
  # (undo removes the corresponding row rather than appending its own).
  output$fp_corr_edits_table <- DT::renderDataTable({
    df <- fp_edit_log()
    if (nrow(df) == 0) {
      return(DT::datatable(
        data.frame(date = character(0), token = character(0), action = character(0),
                   `n frames` = integer(0), `frame indices` = character(0),
                   `frame times (s)` = character(0), `frame %` = character(0),
                   details = character(0), note = character(0),
                   stringsAsFactors = FALSE, check.names = FALSE),
        rownames = FALSE,
        options = list(pageLength = 10, dom = "tip",
                       language = list(emptyTable = "No edits yet."))
      ))
    }
    # Show most-recent first; readable column names
    df_show <- df[seq.int(nrow(df), 1L), , drop = FALSE]
    names(df_show) <- c("date", "token", "action", "n frames",
                        "frame indices", "frame times (s)", "frame %", "details",
                        "note")
    DT::datatable(
      df_show, rownames = FALSE,
      options = list(pageLength = 10, dom = "tip", scrollX = TRUE,
                     columnDefs = list(list(className = "dt-center", targets = c(0, 3))))
    )
  })

  output$fp_corr_log_download <- downloadHandler(
    filename = function() {
      sprintf("edit_log_%s.csv", format(Sys.time(), "%Y%m%d_%H%M%S"))
    },
    content = function(file) {
      df <- fp_edit_log()
      if (nrow(df) == 0) {
        writeLines("# Shinytone: edit log is empty.", file)
        showNotification("Edit log is empty — nothing to download yet.",
                         type = "warning", duration = 4)
        return()
      }
      utils::write.csv(df, file, row.names = FALSE)
    }
  )

  observeEvent(input$fp_corr_log_clear, {
    if (nrow(fp_edit_log()) == 0) return()
    fp_edit_log(data.frame(
      date          = character(0),
      token         = character(0),
      action        = character(0),
      n_frames      = integer(0),
      frame_indices = character(0),
      frame_times_s = character(0),
      frame_pct     = character(0),
      details       = character(0),
      note          = character(0),
      stringsAsFactors = FALSE
    ))
    showNotification("Edit log cleared.", type = "message", duration = 2)
  })

  # ---- Restore a saved edit log (faithful: keeps the original dates, actions,
  # frame indices/times and details). Pairs with re-uploading the corrected f0
  # CSV in F0 Extraction, which restores the actual corrected values; this just
  # brings the action-by-action history back into the Edit log table. ----
  observeEvent(input$fp_corr_log_upload, {
    fi <- input$fp_corr_log_upload; req(fi)
    df <- tryCatch(read_csv_utf8(fi$datapath, stringsAsFactors = FALSE,
                                 colClasses = "character", name = fi$name),
                   error = function(e) {
                     showNotification(conditionMessage(e), type = "error", duration = 10); NULL })
    if (is.null(df)) return()
    if (!nrow(df)) {
      showNotification("That edit-log CSV has no rows.", type = "error", duration = 6); return() }
    note <- attr(df, "encoding_note")
    if (!is.null(note)) showNotification(note, type = "warning", duration = 10)
    if (!all(c("token", "action") %in% names(df))) {
      showNotification("That CSV does not look like an edit log (it needs at least a token and an action column).",
                       type = "error", duration = 9); return() }
    schema <- c("date", "token", "action", "n_frames", "frame_indices",
                "frame_times_s", "frame_pct", "details", "note")
    for (col in schema) if (!(col %in% names(df))) df[[col]] <- NA_character_
    df <- df[, schema, drop = FALSE]
    df$n_frames <- suppressWarnings(as.integer(df$n_frames))
    cur <- fp_edit_log()
    # "Discard token" rows are live state markers, not plain history: the
    # discard state itself comes back from the corrected-f0 CSV
    # (token_dropped), not from the log. Keep an uploaded discard row only
    # when its token is currently discarded and doesn't already have one —
    # anything else would leave phantom or duplicate rows that Undo /
    # Restore cannot reconcile.
    is_disc <- !is.na(df$action) & df$action == "Discard token"
    n_disc_skipped <- 0L
    if (any(is_disc)) {
      have_row <- unique(cur$token[cur$action == "Discard token"])
      cand <- which(is_disc & df$token %in% fp_dropped() &
                      !(df$token %in% have_row))
      cand <- cand[!duplicated(df$token[cand])]
      keep <- !is_disc
      keep[cand] <- TRUE
      n_disc_skipped <- sum(!keep)
      df <- df[keep, , drop = FALSE]
    }
    fp_edit_log(rbind(cur, df))
    showNotification(
      sprintf("Restored %d edit-log row(s).%s%s", nrow(df),
              if (nrow(cur) > 0) sprintf(" Added to %d row(s) already in this session.", nrow(cur)) else "",
              if (n_disc_skipped > 0)
                sprintf(paste(" Skipped %d 'Discard token' row(s) for tokens",
                              "that are not currently discarded (discard",
                              "state comes from the corrected-f0 CSV, not",
                              "the log)."), n_disc_skipped)
              else ""),
      type = "message", duration = 6)
  }, ignoreInit = TRUE)

  # ---- Idle warning. shinyapps.io disconnects a session after a stretch of
  # inactivity, which would lose unsaved edits. A small client-side timer (set
  # up in the main panel) fires this after ~10 idle minutes, resetting on any
  # interaction; remind the user to download their work before that happens. ----
  observeEvent(input$fp_idle_warning, {
    showNotification(
      tags$span(icon("clock"),
        HTML(" <strong>Still working?</strong> The app can disconnect after a stretch of inactivity, which would lose unsaved edits. To keep your progress, use <em>Download all tokens</em> (and, if you want the history, <em>Download edit log</em>) before stepping away.")),
      type = "warning", duration = NULL, id = "fp_idle_warning_note")
  }, ignoreInit = TRUE)

  # First interaction after the idle warning: take the note down again.
  observeEvent(input$fp_idle_resume, {
    removeNotification("fp_idle_warning_note")
  }, ignoreInit = TRUE)

  # ---- Edit handlers ----
  observeEvent(input$fp_corr_halve, {
    apply_edit(function(df, idx) { df$f0[idx] <- df$f0[idx] / 2; df },
               "Halve", "f0 / 2")
  })
  observeEvent(input$fp_corr_double, {
    apply_edit(function(df, idx) { df$f0[idx] <- df$f0[idx] * 2; df },
               "Double", "f0 * 2")
  })
  observeEvent(input$fp_corr_delete, {
    apply_edit(function(df, idx) { df$f0[idx] <- NA_real_; df },
               "Delete", "set to NA")
  })
  observeEvent(input$fp_corr_interp, {
    # Method × window controls how each selected frame is interpolated.
    # The "anchors" are every non-selected, non-NA frame; window=N picks
    # the N nearest anchors per target (window=-1 means "all").
    method <- input$fp_corr_interp_method
    if (is.null(method) || !nzchar(method)) method <- "linear"
    win <- suppressWarnings(as.integer(input$fp_corr_interp_window))
    if (is.na(win)) win <- 2L

    apply_edit(function(df, idx) {
      tt <- df$time; y <- df$f0; n <- length(y)
      valid <- !is.na(y) & !(seq_len(n) %in% idx)
      x_anc_all <- tt[valid]; y_anc_all <- y[valid]
      if (length(x_anc_all) < 2) {
        y[idx] <- NA_real_; df$f0 <- y; return(df)
      }

      # Per-method minimum anchors
      min_anc <- switch(method, spline = 4L, parabola = 3L, 2L)
      # Effective window: -1 means use all
      win_use <- if (win == -1L) length(x_anc_all) else max(win, min_anc)

      x_new <- tt[idx]

      pick_local <- function(target) {
        k <- min(win_use, length(x_anc_all))
        ord <- order(abs(x_anc_all - target))[seq_len(k)]
        ord <- sort(ord)  # keep time-order for stable fits
        list(x = x_anc_all[ord], y = y_anc_all[ord])
      }

      new_vals <- vapply(x_new, function(target) {
        loc <- pick_local(target)
        n_loc <- length(loc$x)
        if (method == "spline" && n_loc >= 4) {
          return(stats::spline(loc$x, loc$y, xout = target, method = "fmm")$y)
        }
        if (method == "parabola" && n_loc >= 3) {
          out <- tryCatch({
            cf <- coef(stats::lm(loc$y ~ loc$x + I(loc$x^2)))
            unname(cf[1] + cf[2] * target + cf[3] * target^2)
          }, error = function(e) NA_real_)
          if (!is.na(out)) return(out)
        }
        # linear: 2-point if exactly 2 anchors, else local linear regression
        if (n_loc == 2) {
          stats::approx(loc$x, loc$y, xout = target, rule = 2)$y
        } else {
          out <- tryCatch({
            cf <- coef(stats::lm(loc$y ~ loc$x))
            unname(cf[1] + cf[2] * target)
          }, error = function(e) NA_real_)
          if (is.na(out)) stats::approx(loc$x, loc$y, xout = target, rule = 2)$y
          else out
        }
      }, numeric(1))

      y[idx] <- new_vals
      df$f0 <- y; df
    }, "Interpolate",
       sprintf("%s, window=%s", method, if (win == -1L) "all" else as.character(win)))
  })
  observeEvent(input$fp_corr_smooth, {
    method <- input$fp_corr_smooth_method
    if (is.null(method) || !nzchar(method)) method <- "median"
    win <- suppressWarnings(as.integer(input$fp_corr_smooth_window))
    if (is.na(win) || win < 3) win <- 3
    half <- (win - 1L) %/% 2L
    agg <- if (method == "mean") mean else stats::median
    apply_edit(function(df, idx) {
      y <- df$f0; n <- length(y)
      new_y <- y
      for (i in idx) {
        lo <- max(1L, i - half); hi <- min(n, i + half)
        vals <- y[lo:hi]
        if (any(!is.na(vals))) new_y[i] <- agg(vals, na.rm = TRUE)
      }
      df$f0 <- new_y; df
    }, "Smooth", sprintf("%s, window=%d", method, win))
  })
  observeEvent(input$fp_corr_manual_apply, {
    v <- suppressWarnings(as.numeric(input$fp_corr_manual_value))
    if (is.na(v) || v <= 0) {
      showNotification("Enter a positive Hz value first.",
                       type = "warning", duration = 4)
      return()
    }
    apply_edit(function(df, idx) { df$f0[idx] <- v; df },
               "Manual", sprintf("set to %.2f Hz", v))
  })
  observeEvent(input$fp_corr_undo, {
    tok <- input$fp_corr_token

    # If the most recent logged action for this token is an active
    # whole-token discard, undo restores the token. A discard pushes
    # nothing onto the contour history, so falling through would pop (and
    # lose) an older snapshot while removing the discard row.
    cur_log <- fp_edit_log()
    tok_rows <- which(cur_log$token == tok)
    if (length(tok_rows) > 0 &&
        cur_log$action[tail(tok_rows, 1)] == "Discard token" &&
        tok %in% fp_dropped()) {
      fp_dropped(setdiff(fp_dropped(), tok))
      fp_edit_log(cur_log[-tail(tok_rows, 1), , drop = FALSE])
      showNotification("Discard undone, token restored.",
                       type = "message", duration = 2)
      return()
    }

    h <- fp_history()
    if (!(tok %in% names(h)) || length(h[[tok]]) == 0) {
      showNotification("Nothing to undo.", type = "warning", duration = 3)
      return()
    }
    stack <- h[[tok]]
    last  <- stack[[length(stack)]]
    stack <- stack[-length(stack)]
    h[[tok]] <- stack
    fp_history(h)

    corr <- fp_corrections()
    corr[[tok]] <- last
    fp_corrections(corr)

    # Remove the most recent edit log row for this token so the log
    # reflects only the finalised edits (rather than accumulating "Undo"
    # entries). If the user undoes everything for a token, the log for
    # that token ends up empty, which is what we want.
    cur_log <- fp_edit_log()
    if (nrow(cur_log) > 0) {
      # Skip "Discard token" rows: they are whole-token markers, not frame
      # edits, so a contour undo must not consume them.
      tok_rows <- which(cur_log$token == tok &
                          cur_log$action != "Discard token")
      if (length(tok_rows) > 0) {
        cur_log <- cur_log[-tail(tok_rows, 1), , drop = FALSE]
        fp_edit_log(cur_log)
      }
    }

    showNotification("Undone.", type = "message", duration = 2)
  })

  # ---- Whole-token discard / restore ----
  # Discard marks the current token as dropped instead of repairing its
  # frames. Non-destructive by design: the contour keeps its values, the
  # downloads carry token_dropped = TRUE, and Restore reverses it (also
  # removing the token's "Discard token" row from the edit log).
  observeEvent(input$fp_corr_discard, {
    tok <- input$fp_corr_token
    if (is.null(tok) || !nzchar(tok) || tok %in% fp_dropped()) return()
    fp_dropped(union(fp_dropped(), tok))
    log_edit(tok, "Discard token", NA_integer_,
             "whole token; values kept, token_dropped = TRUE in downloads")
    ds <- discard_share()
    showNotification(
      sprintf(paste("Discarded %s. %d of %d tokens discarded so far (%.1f%%).",
                    "Restore token brings it back."),
              tok, ds$n, ds$total, ds$pct),
      type = "message", duration = 4)
  })

  observeEvent(input$fp_corr_restore, {
    tok <- input$fp_corr_token
    if (is.null(tok) || !nzchar(tok) || !(tok %in% fp_dropped())) return()
    fp_dropped(setdiff(fp_dropped(), tok))
    remove_discard_rows(tok)
    showNotification(sprintf("Restored %s.", tok),
                     type = "message", duration = 3)
  })

  observeEvent(input$fp_corr_restore_all, {
    dropped <- fp_dropped()
    if (length(dropped) == 0) return()
    fp_dropped(character(0))
    remove_discard_rows(dropped)
    showNotification(
      sprintf("Restored all %d discarded token(s).", length(dropped)),
      type = "message", duration = 4)
  })

  # Flagged tokens present in the extracted data (same key-normalised
  # matching as filtered_tokens) that are not yet discarded — the target
  # set of the bulk action, shared by the button and the modal confirm.
  bulk_discard_targets <- function() {
    df <- fp_f0_data(); flagged <- fp_flagged_tokens()
    if (is.null(df) || is.null(flagged) || length(flagged) == 0) {
      return(character(0))
    }
    all_t <- unique(as.character(df$token))
    strip_ext <- isTRUE(input$fp_corr_strip_ext)
    hit <- all_t[make_corr_key(all_t, strip_ext) %in%
                   make_corr_key(flagged, strip_ext)]
    # Honour the flag-type keep-list, so "Discard all flagged tokens" can be
    # aimed at one artefact class (e.g. octave jumps only).
    ft_keys <- flag_type_keys()
    if (!is.null(ft_keys)) {
      hit <- hit[make_corr_key(hit, strip_ext) %in% ft_keys]
    }
    setdiff(hit, fp_dropped())
  }

  # Share of the corpus currently discarded, as "N (P%)". Tokens are the
  # unit users think in, so the denominator is every extracted token, not
  # the filtered view.
  discard_share <- function() {
    df <- fp_f0_data()
    n_drop <- length(fp_dropped())
    n_all  <- if (is.null(df)) 0L else length(unique(as.character(df$token)))
    list(n = n_drop, total = n_all,
         pct = if (n_all > 0) 100 * n_drop / n_all else 0)
  }

  # ---- Discard-share breakdown (total + by speaker / tone / both) ----
  # The corpus-wide share can look harmless while every discard sits in one
  # speaker or tone; worst case a whole speaker x tone cell is emptied and
  # that tone goes unrepresented for that speaker. The breakdown shows
  # dropped / total per group so this is visible before (confirm modal) and
  # after (Breakdown button) a bulk discard. Groups come from the speaker /
  # tone variables picked under "Filter by speaker or tone": the metadata
  # added in F0 Extraction, the f0 CSV loaded there, or the Inspect-tab CSV
  # (see group_values_of()).
  corr_group_map <- reactive({
    sv <- corr_speaker_values()
    tv <- corr_tone_values()
    if (is.null(sv) && is.null(tv)) return(NULL)
    list(speaker = sv, tone = tv, has_speaker = !is.null(sv), has_tone = !is.null(tv))
  })

  # "(no metadata)" groups tokens with no value for the variable; keep it
  # last so real groups read first. Tones go in sort_tones() order, as in the Keep
  # tones list and the F0 Analysis tabs.
  breakdown_levels <- function(x, tone = FALSE) {
    lv   <- unique(x[x != "(no metadata)"])
    levs <- if (tone) sort_tones(lv) else sort(lv)
    if (any(x == "(no metadata)")) levs <- c(levs, "(no metadata)")
    levs
  }

  # Breakdown of `dropped` (a set of token names) over every extracted
  # token: total line, then a speaker x tone cross-table with marginals
  # (which contains the by-speaker, by-tone, and per-cell views at once),
  # or a single margin table when only one of the two columns is picked.
  discard_breakdown_ui <- function(dropped) {
    df <- fp_f0_data()
    if (is.null(df)) return(NULL)
    toks   <- unique(as.character(df$token))
    n_all  <- length(toks)
    n_drop <- sum(toks %in% dropped)
    total_line <- tags$p(style = "margin-bottom: 6px;",
      sprintf("Total discarded: %d of %d token(s) (%.1f%%).",
              n_drop, n_all, if (n_all > 0) 100 * n_drop / n_all else 0))

    gm <- corr_group_map()
    if (is.null(gm)) {
      return(tagList(total_line,
        tags$p(style = "color: #888; font-size: 0.8rem; font-style: italic;",
          paste("To break this down by speaker and tone, pick their",
                "variables under Filter by speaker or tone. They come from",
                "F0 Extraction or an Inspect-tab CSV."))))
    }

    grp <- function(v) { v <- unname(v[toks]); v[is.na(v) | !nzchar(v)] <- NO_GROUP; v }
    d <- toks %in% dropped

    hd_css   <- "padding: 2px 8px; text-align: left; border-bottom: 1px solid #ddd; font-weight: 600;"
    lab_css  <- "padding: 2px 8px; font-weight: 600;"
    cell_css <- "padding: 2px 8px; white-space: nowrap;"
    # "dropped/total (pct)". Red when the whole group is discarded (the
    # group would vanish from the retained data), amber at half or more.
    cell <- function(mask) {
      nt <- sum(mask); nd <- sum(d & mask)
      if (nt == 0) return(tags$td(style = paste0(cell_css, " color: #ccc;"), "—"))
      pct <- 100 * nd / nt
      bg  <- if (nd == nt) " background: #fde8e8;"
             else if (pct >= 50) " background: #fff8e1;" else ""
      tags$td(style = paste0(cell_css, bg),
              nows(sprintf("%d/%d ", nd, nt),
                   tags$span(style = "color: #888;", sprintf("(%.0f%%)", pct))))
    }

    spk <- if (gm$has_speaker) grp(gm$speaker) else NULL
    tn  <- if (gm$has_tone)    grp(gm$tone)    else NULL

    tbl <- if (gm$has_speaker && gm$has_tone) {
      spk_levs <- breakdown_levels(spk)
      tn_levs  <- breakdown_levels(tn, tone = TRUE)
      tags$table(style = "border-collapse: collapse; font-size: 0.82rem;",
        tags$tr(tags$th(style = hd_css, "Speaker \\ Tone"),
                lapply(tn_levs, function(t) tags$th(style = hd_css, t)),
                tags$th(style = hd_css, "All")),
        lapply(spk_levs, function(s) tags$tr(
          tags$td(style = lab_css, s),
          lapply(tn_levs, function(t) cell(spk == s & tn == t)),
          cell(spk == s))),
        tags$tr(tags$td(style = lab_css, "All"),
                lapply(tn_levs, function(t) cell(tn == t)),
                cell(rep(TRUE, n_all))))
    } else {
      g    <- if (gm$has_speaker) spk else tn
      levs <- breakdown_levels(g, tone = !gm$has_speaker)
      tags$table(style = "border-collapse: collapse; font-size: 0.82rem;",
        tags$tr(tags$th(style = hd_css,
                        if (gm$has_speaker) "Speaker" else "Tone"),
                lapply(levs, function(l) tags$th(style = hd_css, l)),
                tags$th(style = hd_css, "All")),
        tags$tr(tags$td(style = lab_css, "Discarded"),
                lapply(levs, function(l) cell(g == l)),
                cell(rep(TRUE, n_all))))
    }

    tagList(total_line,
      tags$div(style = "max-height: 320px; overflow: auto;", tbl),
      tags$p(style = "color: #666; font-size: 0.78rem; margin-top: 6px;",
        nows("Cells are discarded/total tokens. ",
             tags$span(style = "background: #fde8e8; padding: 0 4px;", "Red"),
             ": the whole group is discarded and would vanish from the ",
             "retained data. ",
             tags$span(style = "background: #fff8e1; padding: 0 4px;", "Amber"),
             ": half or more discarded. Uneven discards bias the retained ",
             "sample — consider Restoring and repairing those groups.")))
  }

  # Current-state breakdown, opened from the Breakdown button next to the
  # Discard / Restore controls.
  observeEvent(input$fp_corr_discard_breakdown, {
    showModal(modalDialog(
      title = "Discarded share",
      discard_breakdown_ui(fp_dropped()),
      footer = modalButton("Close"),
      easyClose = TRUE, size = "l"))
  })

  observeEvent(input$fp_corr_discard_flagged, {
    targets <- bulk_discard_targets()
    if (length(targets) == 0) {
      showNotification(paste("No flagged tokens left to discard (none match",
                             "the extracted tokens, or all are already",
                             "discarded)."),
                       type = "warning", duration = 5)
      return()
    }
    ds   <- discard_share()
    sel  <- input$fp_corr_flag_types
    levs <- fp_flag_type_levels()
    partial <- length(levs) > 0 && !is.null(sel) && !setequal(sel, levs)
    showModal(modalDialog(
      title = "Discard all flagged tokens?",
      tags$p(sprintf("This marks %d flagged token(s) as discarded, %.1f%% of the %d tokens in this dataset.",
                     length(targets),
                     100 * length(targets) / max(ds$total, 1), ds$total)),
      if (ds$n > 0)
        tags$p(style = "color:#666; font-size:0.9rem;",
          nows(sprintf("%d token(s) are already discarded, so %d of %d (%.1f%%) will be discarded in total.",
                       ds$n, ds$n + length(targets), ds$total,
                       100 * (ds$n + length(targets)) / max(ds$total, 1)))),
      if (partial)
        tags$p(style = "color:#8a6d00; font-size:0.9rem;",
          nows(icon("filter"), " Only the ticked flag types are included: ",
               tags$strong(paste(sel, collapse = ", ")), ".")),
      tags$p(style = "color:#666; font-size:0.9rem;",
        nows("Non-destructive: every f0 value is kept, and the downloads carry ",
             tags$code("token_dropped = TRUE"), " for these tokens. You can ",
             "Restore any token afterwards, or all at once.")),
      # Prospective breakdown: the corpus-wide share can hide discards that
      # pile up in one speaker or tone, so show what the discard set would
      # look like per group before it is committed.
      tags$hr(style = "margin: 8px 0;"),
      tags$p(style = "font-weight: 600; margin-bottom: 4px;",
             "After this discard:"),
      discard_breakdown_ui(union(fp_dropped(), targets)),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("fp_corr_discard_flagged_confirm", "Discard all",
                     class = "btn-danger")),
      easyClose = TRUE))
  })

  observeEvent(input$fp_corr_discard_flagged_confirm, {
    removeModal()
    targets <- bulk_discard_targets()   # recompute: state may have moved
    if (length(targets) == 0) return()
    fp_dropped(union(fp_dropped(), targets))
    # One log row per token (so a per-token Restore removes exactly its
    # row), appended in a single rbind to keep big corpora fast.
    fp_edit_log(rbind(fp_edit_log(), data.frame(
      date          = format(Sys.Date(), "%Y-%m-%d"),
      token         = targets,
      action        = "Discard token",
      n_frames      = NA_integer_,
      frame_indices = NA_character_,
      frame_times_s = NA_character_,
      frame_pct     = NA_character_,
      details       = "bulk: flagged by Inspect",
      note          = "",
      stringsAsFactors = FALSE)))
    ds <- discard_share()
    showNotification(
      sprintf(paste("Discarded %d flagged token(s): %d of %d tokens now",
                    "discarded (%.1f%%). Step through them (pick",
                    "“Only discarded” in the edit / discard filter)",
                    "and Restore any worth repairing."),
              length(targets), ds$n, ds$total, ds$pct),
      type = "message", duration = 6)
  })

  # ---- Praat candidate selection (only when current token came from .Pitch) ----
  # Shown only if (a) candidates are available for the current token, and
  # (b) exactly one frame is selected. Lists all alternative candidates
  # with frequency + strength; clicking one sets that frame's f0 to it.
  current_candidates <- reactive({
    if (is.null(fp_pitch_candidates)) return(NULL)
    cands <- fp_pitch_candidates()
    tok <- input$fp_corr_token
    if (is.null(tok) || !(tok %in% names(cands))) return(NULL)
    sel <- selected_indices()
    if (length(sel) != 1L) return(NULL)
    cur <- current_f0(); if (is.null(cur)) return(NULL)
    if (sel < 1 || sel > length(cands[[tok]])) return(NULL)
    cdf <- cands[[tok]][[sel]]
    if (is.null(cdf) || nrow(cdf) == 0) return(NULL)
    # Mark which candidate currently equals the displayed f0 (within rounding)
    current_f0_val <- cur$f0[sel]
    cdf$is_current <- !is.na(current_f0_val) &
      abs(cdf$frequency - current_f0_val) < 0.01
    cdf
  })

  output$fp_corr_candidates_ui <- renderUI({
    # The enclosing fp-edit-group supplies the heading, so this renderer
    # returns only the body. Three states: no .Pitch data anywhere (hint),
    # .Pitch data but no single frame selected (prompt), candidates (list).
    hint <- tags$div(style = "color:#888; font-style: italic; font-size: 0.78rem;",
      "Not available for this data. Upload ", tags$code(".Pitch"),
      " files from Praat alongside your ", tags$code(".wav"),
      " files to pick from Praat's alternative pitch candidates here.")

    cands <- if (is.null(fp_pitch_candidates)) NULL else fp_pitch_candidates()
    if (is.null(cands) || length(cands) == 0) return(hint)

    tok <- input$fp_corr_token
    if (is.null(tok) || !(tok %in% names(cands))) {
      # Other tokens have candidates, this one does not.
      return(tags$div(style = "color:#888; font-style: italic; font-size: 0.78rem;",
        "No Praat candidates for this token (it did not come from a ",
        tags$code(".Pitch"), " file)."))
    }
    cdf <- current_candidates()
    if (is.null(cdf) || nrow(cdf) == 0) {
      return(tags$div(style = "color:#888; font-style: italic; font-size: 0.78rem;",
        "Select exactly one frame on the plot to see its alternative ",
        "candidates, or click a grey numbered dot to apply it directly."))
    }
    # Sort by strength descending
    cdf <- cdf[order(-cdf$strength), , drop = FALSE]
    rows <- lapply(seq_len(nrow(cdf)), function(i) {
      freq <- cdf$frequency[i]
      strength <- cdf$strength[i]
      label_txt <- if (freq == 0) {
        sprintf("unvoiced (s = %.3f)", strength)
      } else {
        sprintf("%.2f Hz  (s = %.3f)", freq, strength)
      }
      mark <- if (isTRUE(cdf$is_current[i])) " ✓" else ""
      tags$button(
        type = "button", class = "btn btn-default btn-sm",
        style = "display:block; width:100%; text-align:left; margin-bottom: 2px;",
        onclick = sprintf(
          "Shiny.setInputValue('fp_corr_pick_candidate', %s, {priority:'event'});",
          freq
        ),
        paste0(label_txt, mark)
      )
    })
    tagList(
      tags$div(style = "color:#666; font-size: 0.78rem; margin-bottom: 4px;",
        nows("Click an alternative to set this frame's f0. ",
             tags$em("s"), " = strength, Praat's confidence in that ",
             "candidate; higher is better. A tick marks the frame's ",
             "current value.")),
      tagList(rows)
    )
  })
  # Rendered inside a conditionalPanel-hosted sidebar, so keep it eager for
  # the same reason as the other sidebar outputs.
  outputOptions(output, "fp_corr_candidates_ui", suspendWhenHidden = FALSE)

  observeEvent(input$fp_corr_pick_candidate, {
    v <- suppressWarnings(as.numeric(input$fp_corr_pick_candidate))
    if (is.na(v)) return()
    # No-op when the pick equals the frame's current value (or both are
    # unvoiced/NA): no edit, no log row, no false "edited" mark.
    idx <- selected_indices(); cur <- current_f0()
    if (length(idx) == 1 && !is.null(cur)) {
      cur_v <- cur$f0[idx]
      if ((v == 0 && is.na(cur_v)) ||
          (v > 0 && is.finite(cur_v) && abs(cur_v - v) < 0.05)) return()
    }
    apply_edit(function(df, idx) {
      # Praat unvoiced is freq = 0 → write NA
      df$f0[idx] <- if (v == 0) NA_real_ else v
      df
    }, "Pick candidate", sprintf("%.2f Hz", v))
  })

  # Click directly on a grey candidate marker in the plot → apply that
  # candidate to its frame, no need to select a frame first.
  # customdata for candidate markers is "cand_<frame_idx>_<freq>"; the regular
  # f0 trace's customdata is a plain integer, so the prefix check cleanly
  # distinguishes them.
  observeEvent(
    suppressWarnings(plotly::event_data("plotly_click",
                                        source = "fp_corr_plot", priority = "event")),
  {
    click <- suppressWarnings(
      plotly::event_data("plotly_click", source = "fp_corr_plot", priority = "event")
    )
    if (is.null(click) || is.null(click$customdata)) return()
    cd <- as.character(click$customdata)
    if (!startsWith(cd, "cand_")) return()
    parts <- strsplit(sub("^cand_", "", cd), "_", fixed = TRUE)[[1]]
    if (length(parts) < 2) return()
    frame_idx <- suppressWarnings(as.integer(parts[1]))
    freq      <- suppressWarnings(as.numeric(parts[2]))
    if (is.na(frame_idx) || is.na(freq)) return()

    tok <- input$fp_corr_token
    cur <- current_f0()
    if (is.null(cur) || frame_idx < 1 || frame_idx > nrow(cur)) return()
    # No-op when the pick equals the frame's current value (or both are
    # unvoiced/NA): no edit, no log row, no false "edited" mark.
    cur_v <- cur$f0[frame_idx]
    if ((freq == 0 && is.na(cur_v)) ||
        (freq > 0 && is.finite(cur_v) && abs(cur_v - freq) < 0.05)) return()
    push_history(tok, cur)
    cur$f0[frame_idx] <- if (freq == 0) NA_real_ else freq
    corr <- fp_corrections()
    corr[[tok]] <- cur
    fp_corrections(corr)
    log_edit(tok, "Pick candidate (plot click)", 1L,
             sprintf("%.2f Hz", freq),
             indices = frame_idx, times = cur$time[frame_idx], n_total = nrow(cur))
    showNotification(
      sprintf("Set frame %d to %.2f Hz (Praat candidate).", frame_idx, freq),
      type = "message", duration = 2
    )
  })

  # ---- Helper: build full (orig + corrected) dataframe ----
  build_corrected_df <- function() {
    orig <- fp_f0_data()
    if (is.null(orig)) return(NULL)
    corr <- fp_corrections()
    out <- orig
    out$f0_corrected <- out$f0
    if (length(corr) > 0) {
      for (tok in names(corr)) {
        mask <- out$token == tok
        out$f0_corrected[mask] <- corr[[tok]]$f0[seq_len(sum(mask))]
      }
    }
    # `edited` flags frames whose corrected value differs from the
    # original. NA in either column counts as edited if the other is not
    # NA (e.g., a sample that was marked NA, or a sample whose original
    # was NA and now has a value).
    out$edited <- mapply(function(a, b) {
      if (is.na(a) && is.na(b)) return(FALSE)
      if (is.na(a) || is.na(b)) return(TRUE)
      abs(a - b) > 1e-6
    }, out$f0, out$f0_corrected)
    # Whole-token discards: rows keep their (corrected) values; downstream
    # analyses filter on this column. Also the resume schema for fp_dropped.
    out$token_dropped <- out$token %in% fp_dropped()
    out
  }

  # Both downloads add the landmark and metadata columns set up in F0
  # Extraction, like its F0 Data Export. Applied here on the way out, never
  # in build_corrected_df(): the fp_corrected_data mirror must stay row-aligned
  # with fp_f0_data, and the metadata join reorders rows.
  decorate_download <- function(d) {
    if (is.function(fp_decorate_download)) fp_decorate_download(d) else d
  }

  # ---- Download: current token only (named after the token) ----
  output$fp_corr_download_current <- downloadHandler(
    filename = function() {
      tok <- input$fp_corr_token
      if (is.null(tok) || !nzchar(tok)) tok <- "current"
      paste0(tok, "_f0.csv")
    },
    content = function(file) {
      out <- build_corrected_df()
      req(out)
      tok <- input$fp_corr_token
      req(tok)
      out <- decorate_download(out)
      sub <- out[out$token == tok, , drop = FALSE]
      fname <- paste0(tok, "_f0.csv")
      write.csv(sub, file, row.names = FALSE)
      showNotification(paste("Saved", fname),
                       type = "message", duration = 4)
    }
  )

  # ---- Download: all tokens in one CSV ----
  output$fp_corr_download_all <- downloadHandler(
    filename = function() "all_correctedf0.csv",
    content = function(file) {
      out <- build_corrected_df()
      req(out)
      out <- decorate_download(out)
      write.csv(out, file, row.names = FALSE)
      showNotification("Saved all_correctedf0.csv",
                       type = "message", duration = 4)
    }
  )

  # Mirror the corrected frame into the shared reactiveVal so the F0
  # Extraction tab's analysis export measures the corrected contours rather
  # than the raw extraction. Same frame as the all_correctedf0.csv download,
  # so the two can never disagree.
  if (!is.null(fp_corrected_data)) {
    observe({ fp_corrected_data(build_corrected_df()) })
  }
}
