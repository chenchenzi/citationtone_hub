###############################################
# Summarise tab — Chao Tone Digit Conversion
###############################################

summarise_ui <- function(input, output, session, dataset, normalised_data, gca_pred_data, gamm_pred_data, curated_data = NULL,
                         curated_norm_data = NULL,
                         start_cols = NULL, data_version = NULL, start_settings = NULL) {

  # classify_contour() and compute_mean_contour() are now package-level
  # functions (R/chao.R), available in the global namespace via global.R.
  # The HTML-highlighted scaled-value formatter below stays here because
  # it's UI-specific.

  # --- UI helper: highlight scaled values within `tol` of a reference set ---
  # `dropped`: index of a sampled turning point whose digit is left out of the
  # numeral (it rounds to the same digit as an endpoint); shown in grey brackets.
  format_scaled_values_html <- function(vals, refs, tol = 0.1, dropped = integer(0),
                                        sep = " \u2192 ") {
    pieces <- vapply(vals, function(v) {
      val_str <- sprintf("%.2f", v)
      if (any(abs(v - refs) < tol, na.rm = TRUE)) {
        paste0('<span style="color: #d9534f; font-weight: bold;" title="within ±',
               tol, ' of reference">', val_str, "</span>")
      } else {
        val_str
      }
    }, character(1))
    for (j in dropped)
      pieces[j] <- paste0('<span style="color: #999;" title="Turning point: same digit as an ',
                          'endpoint, so not in the numeral">(', pieces[j], ')</span>')
    paste(pieces, collapse = sep)
  }

  # --- Speaker column for the LZ step on raw f0: the first name that looks
  # like a speaker ID, or ".none" to treat the data as one speaker ---
  guess_speaker <- function(vars) {
    for (pat in var_patterns$speaker) {
      m <- grep(pat, vars, ignore.case = TRUE, value = TRUE)
      if (length(m) > 0) return(m[1])
    }
    ".none"
  }

  # --- Column defaults ---
  # The Start page's token and f0 columns (start_col(), global.R) are the
  # defaults when the data has them; otherwise the names are guessed as
  # before. Normalised f0 columns keep their priority over the Hz column.
  # Time, tone and speaker defaults are unchanged.
  token_patterns <- c("^token", "^item", "^segment", "^id")
  hz_patterns    <- c("^f0$", "^f0_", "^pitch", "^F0")
  time_patterns  <- c("^time", "^t$", "^timepoint", "^measurement")
  tone_patterns  <- c("^tone", "^category", "^tonecat")
  norm_patterns  <- c("^f0_st$", "^f0_zscore$", "^f0_lz$", "^f0_normalised$", "^f0_norm")
  from_start <- function(key, vars) {
    v <- start_col(start_cols, key)
    if (!is.null(v) && v %in% vars) v else NULL
  }
  default_token <- function(vars) {
    v <- from_start("token", vars)
    if (is.null(v)) guess_var(vars, token_patterns, 1) else v
  }
  default_hz_f0 <- function(vars) {
    v <- from_start("f0", vars)
    if (is.null(v)) guess_var(vars, hz_patterns, 2) else v
  }
  default_norm_f0 <- function(vars) {
    for (pat in norm_patterns) {
      m <- grep(pat, vars, ignore.case = TRUE, value = TRUE)
      if (length(m) > 0) return(m[1])
    }
    v <- from_start("f0", vars)
    if (is.null(v)) guess_var(vars, c("^f0$", "^f0_"), 2) else v
  }

  # The columns of the curated route, which has no pickers: the Start-page
  # token and f0 (else the token used in Curate, else a guess), the tone used
  # in Curate (e.g. `cluster`), and the usual time and speaker guesses.
  curated_cols <- function(d) {
    cv   <- names(d)
    used <- attr(d, "curate_vars")
    tok  <- from_start("token", cv)
    if (is.null(tok)) tok <- if (!is.null(used$token) && used$token %in% cv) used$token
                             else guess_var(cv, token_patterns, 1)
    list(token   = tok,
         f0      = default_hz_f0(cv),
         time    = guess_var(cv, time_patterns, 3),
         tone    = if (!is.null(used$tone) && used$tone %in% cv) used$tone
                   else guess_var(cv, tone_patterns, 4),
         speaker = guess_speaker(cv))   # ".none" (one speaker) if no speaker column
  }

  # A picker keeps the user's own pick while it is still among the choices,
  # until the user picks the default again (column_picker(), global.R). A
  # picker on its default follows a new default (say, another Start-page
  # column).
  pick <- column_picker(input, c("sum_source",
    paste0("sum_raw_", c("token", "f0", "time", "tone", "speaker"), "_var"),
    paste0(rep(c("sum_norm_", "sum_cn_"), each = 4), c("token", "f0", "time", "tone"), "_var")))

  # --- Guide text ---
  output$summarise_guide <- renderUI({
    code_style <- "color: #2c5f4f; background: #dcefe7; padding: 1px 3px; border-radius: 3px;"
    # Digit-scheme diagram in the app's palette: the same colour for digits in
    # both schemes (the dark green of headings), boundaries in the gold the
    # app uses for flags and hints, and everything else muted.
    digit <- function(x) sprintf("<b style='color:#2c5f4f;'>%s</b>", x)
    edge  <- function(x) sprintf("<b style='color:#e0a800;'>%s</b>", x)
    title <- function(x) sprintf("<b style='color:#2c5f4f;'>%s</b>", x)
    # Interval digits are bands: each sits in a light mint box between two
    # boundaries.
    band  <- function(x) sprintf("<span style='background:#e8f5f0; border-radius:3px;'>%s</span>", x)
    code  <- function(x) tags$code(style = code_style, x)
    note_style <- "margin: 4px 0 8px 0; font-size: 0.84rem; color: #777;"
    rec <- tags$span(style = "color: #2c8a63; margin: 0 1px 0 4px;", title = "Recommended", icon("thumbs-up"),
                     .noWS = "inside")
    tagList(
      guide_box("Chao tone numeral guide",
        tags$p(style = "margin-bottom: 8px;", nows(
          tags$strong("One syllable per token."),
          " Each numeral describes one syllable's tone, as in citation tones. ",
          "For words of two or more syllables, each syllable needs a contour of its own. See ",
          tags$em("Working with multisyllabic words?"), " below."
        )),
        tags$p(style = "margin-bottom: 8px;", nows(
          "Chao numerals describe a tone on a 5-level scale (1 = lowest, 5 = highest): Mandarin T1 ", code("55"),
          ", T2 ", code("35"), ", T3 ", code("214"), ", T4 ", code("51"), ". Each is also shown in IPA tone letters, e.g. ",
          code("214"), " = ", tags$span(class = "tone-letters", "\u02e8\u02e9\u02e6"), "."
        )),
        tags$p(style = "margin-bottom: 8px;", nows(
          "Both methods use ", tags$strong("Fraction of Range (FOR)"),
          ": f0 is placed between min and max, the lowest and highest points of the tones\u2019 mean (or model-predicted) contours. ",
          "They differ only in how values become digits:"
        )),
        tags$ul(style = "margin-bottom: 8px; padding-left: 18px;",
          tags$li(
            tags$strong("Reference-line FOR [1, 5]:"),
            tags$div(style = "margin: 4px 0 2px 0; font-family: 'Georgia', serif; font-style: italic; font-size: 0.92rem;",
              HTML("f\u2080\u2032 = (f\u2080 \u2212 f\u2080<sub>min</sub>) / (f\u2080<sub>max</sub> \u2212 f\u2080<sub>min</sub>) \u00d7 4 + 1")
            ),
            nows(" Each value is rounded to the nearest of 5 lines (", code("round()"), ").")
          ),
          tags$li(
            tags$strong("Interval-based FOR (0, 5]:"),
            tags$div(style = "margin: 4px 0 2px 0; font-family: 'Georgia', serif; font-style: italic; font-size: 0.92rem;",
              HTML("f\u2080\u2032 = (f\u2080 \u2212 f\u2080<sub>min</sub>) / (f\u2080<sub>max</sub> \u2212 f\u2080<sub>min</sub>) \u00d7 5")
            ),
            nows(" Each value takes the number of its band, 1 to 5 (", code("ceiling()"), ").")
          )
        ),
        tags$pre(style = "font-size: 0.78rem; line-height: 1.4; color: #6b7d75; background: #fff; border: 1px solid #d6e7df; border-radius: 4px; padding: 8px 10px; margin: 2px 0 8px 0; overflow-x: auto;",
          HTML(paste(c(
            paste0(title("Reference-line, round()"), ": digits are the lines, boundaries half-way"),
            paste0("  line:   ", paste(1:5, collapse = "       ")),
            paste0("  digit:  ", paste(digit(1:5), collapse = paste0("   ", edge("|"), "   "))),
            paste0("             ", paste(edge(c("1.5", "2.5", "3.5", "4.5")), collapse = "     ")),
            "",
            paste0(title("Interval, ceiling()"), ": digits are the bands, boundaries at integers"),
            paste0("  value:  ", paste(c(0, edge(1:4), 5), collapse = "       ")),
            paste0("  digit:  |", paste0(band(paste0("   ", digit(1:5), "   ")), c(rep(edge("|"), 4), "|"), collapse = ""))
          ), collapse = "\n"))),
        tags$p(style = note_style,
          HTML(paste("Values near a boundary (<span style='color:#e0a800; font-weight:bold;'>|</span>) are ambiguous: 2.45 could be 2 or 3.",
                     "Those within the fuzzy boundary threshold (\u00b1<em>t</em>) are in <span style='color:#d9534f; font-weight:bold;'>red</span>;",
                     "see Xu &amp; Zhang (2024)."))
        ),
        tags$p(style = note_style,
          HTML(paste("<strong>Start and end:</strong> 0% and 100% are the two ends of each contour as you extracted it.",
                     "These ends can carry effects of neighbouring consonants and of voicing starting or stopping, and some",
                     "studies leave them out. There is no agreed amount. <em>Start at</em> and <em>End at</em> choose the part of",
                     "each contour to read. The f0 range, turning points and timing are all taken from this part.",
                     "Leaving out too much can cut into the tone itself.",
                     "Set the values before looking at the numerals, and report them."))
        ),
        tags$p(style = note_style,
          HTML(paste("<strong>Turning points:</strong> a dip or peak in the search window (by default between 10% and 90% of the part read) that goes more than the",
                     "<em>turning-point threshold</em> (default 0.5) beyond both endpoints adds a middle digit, e.g. 214 rather than 24,",
                     "if that digit differs from both endpoint digits. A middle digit that repeats an endpoint digit merges into it",
                     "(23, not 223). <em>Dip / peak</em> sizes near the threshold are in <span style='color:#d9534f; font-weight:bold;'>red</span>.",
                     "The window leaves out a margin at each end, so that a bend next to the onset or offset is not taken for a turn.",
                     "A wider margin can miss real turns near the ends. On the sample data, margins from 0% to 10% give the same numerals,",
                     "for all speakers together and for each speaker alone. Wider margins changed one or two tones of single speakers."))
        ),
        tags$p(style = note_style,
          HTML(paste("<strong>Timing:</strong> the digits do not show when a tone moves. For a rise or fall of at least 0.5",
                     "with no turning point, <em>Timing</em> gives the share of the movement done at the middle of the part read,",
                     "halfway between <em>Start at</em> and <em>End at</em> (by default, between the two ends of the contour).",
                     "It is early above 0.75, late below 0.25 and mid in between. For example, <em>late 0.11</em> means that",
                     "only 11% of the rise or fall is done by the middle, so most of it comes in the second half. An even movement",
                     "gives 0.5. A dash means that the tone has a turning point or moves by less than 0.5 Chao units."))
        ),
        tags$p(style = note_style,
          HTML(paste("<strong>Whole contour:</strong> set <em>Reading</em> to it to read each word or phrase as",
                     "one contour, with the level at the onset, at each turn and at the offset, and their times.",
                     "GAMM predictions suit it best, since a cubic GCA has at most two turns.",
                     "For mean contours or a GAMM fit on a time in sequence, the plot numbers the syllables",
                     "and marks where they meet."))
        ),
        tags$strong("Data source:"),
        tags$ul(style = "margin-bottom: 0; padding-left: 18px;",
          tags$li(nows(tags$strong("GCA / GAMM predictions"), rec, tags$strong(":"),
                  " the best choice. The model\u2019s population-level contours allow for differences between speakers and ",
                  "items and for unequal numbers of tokens, which plain averages do not. Check first that its curves follow the ",
                  "observed f0: a quadratic GCA, for example, can miss a dip that a cubic one shows. Available after fitting a model.")),
          tags$li(nows(tags$strong("Normalised f0:"),
                  " mean contours of the uploaded or curated data on the scale chosen in the Normalise tab, ",
                  "each token resampled to 21 points. ",
                  "Semitones or LZ suit Chao numerals; z-scores are linear in Hz.")),
          tags$li(tags$strong("Uploaded or curated f0 in Hz:"),
                  " a quick route without the Normalise tab: f0 is converted to LZ (Zhu 1999) by speaker, then averaged.")
        )
      ),
      sum_multisyl_box()
    )
  })

  # --- Collapsible illustrated guide for multisyllabic words ---
  # The steps to one numeral per syllable, in the style of the GAMM tab's
  # box: Normalise makes <tier>_position (a token ID for each syllable, as
  # w01_1) and <tier>_tone (the word's tone with the syllable's place, as
  # T1T4_1) with <tier>_t01, shown in a small example table.
  sum_multisyl_box <- function() {
    cd <- function(x) sprintf("<code>%s</code>", x)
    step <- function(badge, title, tab, why, here = FALSE)
      tags$div(class = if (here) "msg-step msg-step-here" else "msg-step",
        tags$div(class = "msg-shead",
          tags$span(class = if (here) "msg-badge msg-here" else "msg-badge msg-num", HTML(badge)),
          tags$span(class = "msg-stitle", title),
          if (!is.null(tab)) tags$span(class = "msg-tab", tab)),
        tags$div(class = "msg-swhy", HTML(why)))
    arrow <- tags$div(class = "msg-arrow", HTML("&#10132;"))
    tags$details(class = "msg-route",
      tags$style(HTML("
        details.msg-route{background:#f3f8fc;border:1px solid #cfe2f1;border-radius:8px;padding:7px 14px 11px;margin:12px 0 0;}
        .msg-route>summary{cursor:pointer;font-weight:700;color:#2c5d80;font-size:0.92rem;list-style:none;padding:1px 0;}
        .msg-route>summary::-webkit-details-marker{display:none;}
        .msg-route>summary::before{content:'\\25B8';color:#5b9bd5;display:inline-block;margin-right:8px;transition:transform .15s ease;}
        .msg-route[open]>summary::before{transform:rotate(90deg);}
        .msg-hint{color:#7aa6cc;font-weight:400;font-size:0.78rem;margin-left:6px;}
        .msg-route[open] .msg-hint{display:none;}
        .msg-intro{color:#3f5a72;font-size:0.83rem;line-height:1.5;margin:9px 0 0;}
        .msg-flow{display:flex;align-items:stretch;gap:9px;margin-top:11px;flex-wrap:wrap;}
        .msg-step{flex:1 1 165px;background:#fff;border:1px solid #e1e9f2;border-radius:7px;padding:8px 12px;}
        .msg-step-here{border-color:#78c2ad;box-shadow:0 0 0 2px rgba(120,194,173,0.18);}
        .msg-shead{display:flex;align-items:center;gap:7px;margin-bottom:3px;flex-wrap:wrap;}
        .msg-badge{width:20px;height:20px;border-radius:50%;flex-shrink:0;display:inline-flex;align-items:center;justify-content:center;font-size:0.72rem;font-weight:700;color:#fff;}
        .msg-num{background:#aab9c6;}
        .msg-here{background:#d9534f;font-size:0.5rem;}
        .msg-stitle{font-weight:700;color:#2c5f4f;font-size:0.86rem;}
        .msg-tab{display:inline-block;background:#e8f5f0;color:#2c5f4f;padding:1px 7px;border-radius:10px;font-size:0.66rem;font-weight:600;font-family:'SFMono-Regular',Menlo,Consolas,monospace;white-space:nowrap;}
        .msg-swhy{font-size:0.76rem;color:#5f6b66;line-height:1.4;margin-top:2px;}
        .msg-arrow{display:flex;align-items:center;color:#9fbbd6;font-size:1.3rem;}
        @media (max-width:760px){.msg-arrow{display:none;}}
        .msg-tip{font-size:0.78rem;color:#33536f;background:#eaf3fb;border:1px solid #d3e6f5;border-radius:6px;padding:6px 11px;margin-top:11px;line-height:1.5;}
        .msg-tip .fa,.msg-tip svg{color:#5b9bd5;margin-right:4px;}
        #summarise_guide .msg-route code{padding:1px 2px;}
        .msg-eg{border-collapse:collapse;background:#fff;border:1px solid #e1e9f2;font-size:0.78rem;margin:9px 0 0;}
        .msg-eg th,.msg-eg td{padding:4px 12px;border-bottom:1px solid #eef3f8;text-align:left;color:#3f5a72;vertical-align:middle;}
        .msg-eg th{font-weight:600;color:#2c5d80;background:#f7fafd;font-size:0.74rem;}
        .msg-eg tr:last-child td{border-bottom:none;}
        .msg-eg .msg-menu{font-weight:600;color:#2c5f4f;white-space:nowrap;}
        .msg-eg .msg-add{background:#f1f9f6;}
        .msg-eg .msg-to{color:#9fbbd6;padding:4px 2px;}
        .msg-eg .msg-val{color:#7b8a85;margin-left:6px;white-space:nowrap;}
        .msg-eg td{white-space:nowrap;}
        .msg-eg td.msg-use{white-space:normal;}
        .msg-eg .msg-use{color:#5f6b66;font-style:italic;}
        .msg-egnote{color:#3f5a72;font-size:0.78rem;line-height:1.5;margin:7px 0 0;}
        .msg-intro .msg-tab,.msg-egnote .msg-tab{font-size:0.7rem;vertical-align:1px;}
      ")),
      tags$summary(icon("music"), " Working with multisyllabic words?",
                   tags$span(class = "msg-hint", "(click to expand)")),
      tags$p(class = "msg-intro",
        HTML(paste("A Chao numeral, such as 55 or 214, describes the tone of one syllable. To give each",
                   "syllable of a word its own numeral, each syllable needs a contour of its own. Your",
                   "token and tone columns name the whole word, and they stay as they are. When you",
                   "normalise time by the syllable tier in the")),
        tags$span(class = "msg-tab", "Normalise"),
        HTML(paste("tab, two more columns are added that split them by syllable. For one word,",
                   paste0(cd("w01"), ","), "of tone T1T4:"))),
      tags$table(class = "msg-eg",
        tags$tr(tags$th("Sidebar menu"), tags$th("Each value gets"),
                tags$th("Your column (whole word)"), tags$th(""),
                tags$th(class = "msg-add", "Added in Normalise (per syllable)")),
        tags$tr(tags$td(class = "msg-menu", "Token ID variable"),
                tags$td(class = "msg-use", "one contour"),
                tags$td(HTML(cd("token")), tags$span(class = "msg-val", "w01")),
                tags$td(class = "msg-to", HTML("&#10132;")),
                tags$td(class = "msg-add", HTML(cd("syllable_position")),
                        tags$span(class = "msg-val", "w01_1, w01_2"))),
        tags$tr(tags$td(class = "msg-menu", "Tone variable"),
                tags$td(class = "msg-use", "one numeral, from the mean of its contours"),
                tags$td(HTML(cd("tone")), tags$span(class = "msg-val", "T1T4")),
                tags$td(class = "msg-to", HTML("&#10132;")),
                tags$td(class = "msg-add", HTML(cd("syllable_tone")),
                        tags$span(class = "msg-val", "T1T4_1, T1T4_2")))),
      tags$p(class = "msg-egnote",
        HTML(paste("For one numeral per syllable, pick the added columns in these two menus, in place",
                   "of your own. With", cd("w01"), "as the Token ID, both syllables would form one",
                   "contour. With T1T4 as the Tone, the first and second syllables of every T1T4 word",
                   "would be averaged together into one numeral. With", paste0(cd("syllable_tone"), ","),
                   cd("T1T4_1"), "(every first syllable) and", cd("T1T4_2"), "(every second syllable)",
                   "each get a numeral of their own, such as 55 and 51. Summarise then joins them, so",
                   "the table gives T1T4 as 55-51 and the plot shows its syllables in sequence. The",
                   "number after the tone is the syllable's place in the word, not its",
                   "tone. If your file already gives each syllable its own tone",
                   "(T1, then T4), you can pick that column as the Tone variable instead. Each tone",
                   "then gets one numeral, wherever it sits in the word."))),
      tags$div(class = "msg-flow",
        step("1", "Extract", "F0 Extraction",
             "Add the syllable tier, so every f0 frame knows which syllable it belongs to."),
        arrow,
        step("2", "Normalise time", "Normalise",
             sprintf("Pick the tier in <em>Normalise time by</em>. It adds %s and the two columns above.",
                     cd("syllable_t01"))),
        arrow,
        step("3", "GAMM", "Model: GAMM",
             paste("Optional. For model-based contours, fit one GAMM on", paste0(cd("syllable_t01"), ","),
                   "with", cd("syllable_position"), "as the Token ID variable and", cd("syllable_tone"),
                   "as the Tone category variable.")),
        arrow,
        step("&#9679;", "Summarise", NULL,
             sprintf(paste("You are here. Choose the GAMM predictions, or the normalised f0 with the",
                           "same three columns. Each syllable gets its own Chao numeral, such as 55",
                           "for %s and 51 for %s, and the word tone reads 55-51."),
                     cd("T1T4_1"), cd("T1T4_2")), here = TRUE)),
      tags$div(class = "msg-tip",
        icon("lightbulb"),
        HTML(paste(" To compare whole-word contours, fit a GAMM on", cd("syllable_tbound"), "or",
                   cd("syllable_tseq"), "with your own token and tone columns. A Chao numeral describes",
                   "one syllable, so Summarise reads such a fit with <em>Reading</em> set to Whole contour,",
                   "as levels across each word."))))
  }

  # --- Sidebar UI ---
  output$ui_summarise <- renderUI({
    has_gca <- !is.null(gca_pred_data())
    has_gamm <- !is.null(gamm_pred_data())
    has_data <- !is.null(dataset())
    has_norm <- !is.null(normalised_data())
    has_cur  <- !is.null(curated_data) && !is.null(curated_data())
    has_cn   <- !is.null(curated_norm_data) && !is.null(curated_norm_data())

    # Build source choices dynamically: normalised data first (recommended),
    # then model predictions, then the Hz routes that convert to LZ here.
    src_choices <- c()
    if (has_norm) src_choices <- c(src_choices, "Normalised f0" = "normalised")
    if (has_cn)   src_choices <- c(src_choices, "Curated + normalised f0" = "curated_norm")
    if (has_gca)  src_choices <- c(src_choices, "GCA predictions" = "gca")
    if (has_gamm) src_choices <- c(src_choices, "GAMM predictions" = "gamm")
    if (has_data) src_choices <- c(src_choices, "Uploaded f0 (converted to LZ here)" = "raw_hz")
    if (has_cur)  src_choices <- c(src_choices, "Curated f0 (converted to LZ here)" = "curated")
    if (length(src_choices) == 0) src_choices <- c("No data available" = "none")

    # Default: best available. The user's own pick stays while it is offered.
    default_src <- if (has_gamm) "gamm" else if (has_gca) "gca" else if (has_cn) "curated_norm" else if (has_norm) "normalised" else if (has_data) "raw_hz" else "none"

    # Column info for raw data
    # (guess_var() helper is defined globally in server.R)
    raw_data <- dataset()
    raw_vars <- if (!is.null(raw_data)) names(raw_data) else c("No dataset available")
    raw_types <- if (!is.null(raw_data)) sapply(raw_data, class) else rep("NA", length(raw_vars))
    raw_labels <- paste0(raw_vars, " {", raw_types, "}")

    # Defaults for raw data: the Start-page token and f0 when the data has
    # them, otherwise a guess (see default_token() above). pick() keeps the
    # user's own picks.
    raw_token_default <- pick("sum_raw_token_var", raw_vars, default_token(raw_vars))
    raw_f0_default    <- pick("sum_raw_f0_var", raw_vars, default_hz_f0(raw_vars))
    raw_time_default  <- pick("sum_raw_time_var", raw_vars, guess_var(raw_vars, time_patterns, 3))
    raw_tone_default  <- pick("sum_raw_tone_var", raw_vars, guess_var(raw_vars, tone_patterns, 4))
    raw_speaker_default <- pick("sum_raw_speaker_var", c(".none", raw_vars), guess_speaker(raw_vars))

    # Variable selectors for normalised data (from the Normalise tab, or the
    # curated + normalised data): one set per source, shown by its condition.
    # A z-score column gets a note, as it is linear in Hz.
    norm_panel <- function(source, prefix, d) {
      vars <- if (!is.null(d)) names(d) else c("No dataset available")
      ch   <- setNames(vars, paste0(vars, " {", if (!is.null(d)) sapply(d, class) else "NA", "}"))
      cv   <- attr(d, "curate_vars")   # curated + normalised: the tone used in Curate
      tone_default <- if (!is.null(cv$tone) && cv$tone %in% vars) cv$tone
                      else guess_var(vars, tone_patterns, 4)
      id <- function(x) paste0(prefix, "_", x, "_var")
      conditionalPanel(sprintf("input.sum_source == '%s'", source),
        selectInput(id("token"), "Token ID variable:", choices = ch,
                    selected = pick(id("token"), vars, default_token(vars))),
        selectInput(id("f0"), "f0 variable:", choices = ch,
                    selected = pick(id("f0"), vars, default_norm_f0(vars))),
        uiOutput(paste0(prefix, "_f0_note")),
        conditionalPanel(sprintf("/zscore/i.test(input.%s_f0_var || '')", prefix),
          tags$div(style = sum_note_style, icon("circle-info"),
                   " z-scores are linear in Hz. Chao numerals are usually read on a log scale (semitones or LZ), and the scale can move a digit near a boundary.")),
        selectInput(id("time"), "Time variable:", choices = ch,
                    selected = pick(id("time"), vars, guess_var(vars, c("^time", "^t$", "^timepoint"), 3))),
        uiOutput(paste0(prefix, "_t01_note")),
        selectInput(id("tone"), "Tone variable:", choices = ch,
                    selected = pick(id("tone"), vars, tone_default)),
        uiOutput(paste0(prefix, "_word_note"))
      )
    }
    sum_note_style <- "font-size: 0.75rem; color: #6b5a1e; background: #fff8e1; border-radius: 4px; padding: 5px 8px; margin: -6px 0 10px 0;"
    better_model <- paste("Better still, fit a <strong>GCA</strong> or <strong>GAMM</strong> to it",
                          "and choose its predictions (see the guide).")
    # The panel re-renders when a data source appears: keep the numbers set.
    keep_num <- function(id, default) {
      v <- isolate(input[[id]]); if (is.numeric(v) && length(v) == 1 && !is.na(v)) v else default }

    tagList(
      wellPanel(
        # --- Data source ---
        selectInput("sum_source", "Data source:",
                    choices = src_choices, selected = pick("sum_source", src_choices, default_src)),
        conditionalPanel("input.sum_source == 'raw_hz'",
          tags$div(style = sum_note_style, icon("lightbulb"),
                   HTML(paste(" Converted to LZ by speaker here. Recommended: normalise first",
                              "(<strong>Normalise</strong> tab), then choose <strong>Normalised f0</strong>,",
                              "so Chao numerals and your models share one scale.", better_model)))),
        conditionalPanel("input.sum_source == 'curated'",
          tags$div(style = sum_note_style, icon("lightbulb"),
                   HTML(paste(" Converted to LZ by speaker here. Recommended: normalise the curated data",
                              "(<strong>Normalise</strong> tab, data source <strong>Curated data</strong>),",
                              "then choose <strong>Curated + normalised f0</strong>, so Chao numerals and",
                              "your models share one scale.", better_model))),
          uiOutput("sum_cur_f0_note"),
          uiOutput("sum_cur_stop_note")),
        conditionalPanel("input.sum_source == 'gca' || input.sum_source == 'gamm'",
          uiOutput("sum_fit_note")),

        # --- Variable selectors for raw Hz ---
        conditionalPanel("input.sum_source == 'raw_hz'",
          selectInput("sum_raw_token_var", "Token ID variable:",
                      choices = setNames(raw_vars, raw_labels),
                      selected = raw_token_default),
          selectInput("sum_raw_f0_var", "f0 variable:",
                      choices = setNames(raw_vars, raw_labels),
                      selected = raw_f0_default),
          uiOutput("sum_raw_f0_note"),
          selectInput("sum_raw_time_var", "Time variable:",
                      choices = setNames(raw_vars, raw_labels),
                      selected = raw_time_default),
          uiOutput("sum_raw_t01_note"),
          selectInput("sum_raw_tone_var", "Tone variable:",
                      choices = setNames(raw_vars, raw_labels),
                      selected = raw_tone_default),
          uiOutput("sum_raw_word_note"),
          selectInput("sum_raw_speaker_var", "Speaker variable (f0 is converted to LZ by speaker):",
                      choices = c("(none: one speaker)" = ".none",
                                  setNames(raw_vars, raw_labels)),
                      selected = raw_speaker_default)
        ),

        # --- Variable selectors for normalised / curated + normalised ---
        norm_panel("normalised", "sum_norm", normalised_data()),
        if (has_cn) norm_panel("curated_norm", "sum_cn", curated_norm_data()),
        tags$hr(),

        # --- What to read: a Chao numeral per contour, or a whole contour ---
        selectInput("sum_reading", "Reading:",
                    choices = c("Chao numerals (one syllable each)" = "chao",
                                "Whole contour (levels and times)" = "whole"),
                    selected = if (identical(isolate(input$sum_reading), "whole")) "whole" else "chao"),
        conditionalPanel("input.sum_reading == 'whole'",
          numericInput("sum_max_points", "Most points per contour:",
                       value = keep_num("sum_max_points", 6), min = 3, max = 8, step = 1),
          tags$div(style = "font-size: 0.75rem; color: #888; margin: -8px 0 10px 0;",
                   paste("Points at the onset, at each turn, at the offset, and at both ends of",
                         "each level held, for a word or phrase read as one contour."))),

        # --- The part of each contour to read ---
        tags$label(class = "control-label", "Part of each contour to read:"),
        tags$div(style = "display: flex; gap: 10px;",
          tags$div(style = "flex: 1; min-width: 0;",
            numericInput("sum_start_at", "Start at (%):",
                         value = keep_num("sum_start_at", 0), min = 0, max = 25, step = 5)),
          tags$div(style = "flex: 1; min-width: 0;",
            numericInput("sum_end_at", "End at (%):",
                         value = keep_num("sum_end_at", 100), min = 75, max = 100, step = 5))),
        tags$div(style = "font-size: 0.75rem; color: #888; margin: -8px 0 10px 0;",
                 "0 and 100 are the two ends of each contour as extracted."),
        uiOutput("sum_read_note"),

        # --- Fuzzy boundary threshold ---
        numericInput("sum_boundary_tol", "Fuzzy boundary threshold (\u00b1):",
                     value = keep_num("sum_boundary_tol", 0.1), min = 0, max = 0.5, step = 0.05),

        # --- Turning-point threshold: how far a dip or peak must go for a middle digit ---
        numericInput("sum_turn_threshold", "Turning-point threshold (Chao units):",
                     value = keep_num("sum_turn_threshold", 0.5), min = 0, max = 4, step = 0.1),
        conditionalPanel("input.sum_reading != 'whole'",
          tags$div(style = "font-size: 0.75rem; color: #888; margin: -8px 0 10px 0;",
                   "A dip or peak beyond both endpoints larger than this can add a middle digit (reference-line scale).")),
        conditionalPanel("input.sum_reading == 'whole'",
          tags$div(style = "font-size: 0.75rem; color: #888; margin: -8px 0 10px 0;",
                   paste("A point that lies more than this off the line between its neighbours is read",
                         "(reference-line scale). A move of less than half of it is a level held."))),

        # --- Turning-point search: the margin left out at each end ---
        numericInput("sum_turn_margin", "Turning-point search, margin at each end (%):",
                     value = keep_num("sum_turn_margin", 10), min = 0, max = 20, step = 2.5),
        uiOutput("sum_margin_note"),

        # --- Which method's numeral the shape name describes ---
        conditionalPanel("input.sum_reading != 'whole'",
          selectInput("sum_shape_from", "Shape name based on:",
                      choices = c("Interval numeral" = "interval",
                                  "Reference-line numeral" = "refline"),
                      selected = if (identical(isolate(input$sum_shape_from), "refline")) "refline"
                                 else "interval")),

        # --- Action buttons ---
        uiOutput("sum_run_note"),
        actionButton("sum_button", sum_button_label(isolate(input$sum_reading))),
        div(style = "margin-top: 4px;",
          actionButton("sum_show_code", "Show R code", icon = icon("code"))
        ),
        tags$hr(),

        # --- Download ---
        # The name each download on this page starts with. The table and the
        # plot each have their own button under them.
        h5("Download"),
        textInput("sum_filename", "Filename for this page's downloads (without extension):",
                  value = if (!is.null(input$dataset_name) && nzchar(input$dataset_name))
                            paste0(input$dataset_name, "_summary")
                          else "chao_summary")
      )
    )
  })

  # --- The reading: a Chao numeral per contour ("chao"), or the whole
  # contour as levels with their times ("whole", contour_to_levels()) ---
  sum_whole <- function() identical(input$sum_reading, "whole")
  sum_button_label <- function(reading)
    if (identical(reading, "whole")) "Read Whole Contours" else "Convert to Chao Digits"
  observeEvent(input$sum_reading,
    updateActionButton(session, "sum_button", label = sum_button_label(input$sum_reading)),
    ignoreInit = TRUE)
  # Most points per contour: a whole number from 3 to 8, else NULL
  max_points <- function() {
    m <- input$sum_max_points
    if (is.null(m)) return(6)            # not drawn yet
    if (is.numeric(m) && length(m) == 1 && !is.na(m) && m >= 3 && m <= 8 && m == round(m)) m
  }

  # --- Result storage ---
  sum_result <- reactiveVal(NULL)
  sum_norm_contours <- reactiveVal(NULL)
  sum_params <- reactiveVal(NULL)
  # A new file, or new rows from the Start page (data_version, server.R):
  # clear the old conversion, as it was made from the old rows.
  observeEvent({ input$uploadfile; if (!is.null(data_version)) data_version() }, {
    sum_result(NULL); sum_norm_contours(NULL); sum_params(NULL)
  }, ignoreInit = TRUE, ignoreNULL = FALSE)

  # On a <set>_t01, each part (syllable) starts again at 0. When the tokens
  # hold several parts, as whole words do on a syllable tier, their mean
  # contour would mix the parts into one. So would one token per part with
  # a tone that is the same on every part of each word (T1T4), as each
  # tone's contour would then pool its words' syllables. t01_pooled()
  # (global.R) tells the two apart. A box under the Time menu says so and
  # names the columns for one part at a time, and Run gives no numerals
  # while it shows. Parts that cannot be counted (the set's columns are missing)
  # give no note. NULL, "token" or "tone".
  # compute_mean_contour() rescales each token as GCA does, so on any other
  # time that puts each syllable token on 0-1 (raw time, a token_t01 made
  # per syllable) the word's own tone pools them too: "tone", as GCA's fits
  # are marked (t01_fit_pooled()). Attr "col": the <set>_t01 to name.
  sum_t01_mixed <- function(d, time, token, tone) {
    why <- t01_pooled(d, time, token, tone)
    if (!is.null(why)) return(structure(why, col = time))
    if (identical(t01_fit_pooled(d, time, token, tone), "tone"))
      return(structure("tone", col = fit_t01_col(d, time, token)))
    NULL
  }
  sum_t01_text <- function(d, time, token, tone, why, html = TRUE) {
    if (why == "tone") {
      col <- attr(why, "col"); if (is.null(col)) col <- time
      return(t01_tone_text(d, col, token, tone, "Tone", "contour", html))
    }
    esc <- if (html) htmltools::htmlEscape else identity
    cd  <- if (html) function(x) sprintf("<code>%s</code>", htmltools::htmlEscape(x)) else identity
    set <- sub("_t01$", "", time); u <- set_unit_word(set)
    us  <- esc(set_unit_plural(u)); wd <- set_unit_whole(u); u <- esc(u)
    ic  <- paste0(set, "_i")
    pc  <- paste0(set, "_position"); tc <- paste0(set, "_tone")
    miss <- setdiff(c(pc, tc), names(d))
    head <- sprintf(paste("%s starts again at 0 in each %s, but some tokens hold several %s, so",
                          "their contours would be mixed into one. Pick %s as the Token ID and %s",
                          "as the Tone."),
                    cd(time), u, us, cd(pc), cd(tc))
    tail <- if (!length(miss)) ""
            else if (!ic %in% names(d))
              sprintf(paste(" %s %s each %s%ss number in the %s, %s, which F0 Extraction adds",
                            "with the tier."),
                      paste(vapply(miss, cd, ""), collapse = " and "),
                      if (length(miss) > 1) "need" else "needs", u,
                      if (html) "&rsquo;" else "'", wd, cd(ic))
            else sprintf(" Normalise adds %s when it normalises time by the %s tier%s.",
                         paste(vapply(miss, cd, ""), collapse = " and "), esc(set),
                         if (tc %in% miss) sprintf(", with %s as its Tone category", cd(tone)) else "")
    paste0(head, tail)
  }
  # Whole contour, with a time that starts again at 0 in each part (a
  # <set>_t01): the parts would be laid over each other, as sum_t01_text()
  # says for numerals ("token"), or each tone pools the parts of its words
  # ("tone"). A whole contour needs a time over the whole word.
  sum_t01_whole_text <- function(d, time, token, why, html = TRUE) {
    esc <- if (html) htmltools::htmlEscape else identity
    cd  <- if (html) function(x) sprintf("<code>%s</code>", htmltools::htmlEscape(x)) else identity
    col <- if (why == "tone" && !is.null(attr(why, "col"))) attr(why, "col") else time
    set <- sub("_t01$", "", col); u <- set_unit_word(set)
    us  <- esc(set_unit_plural(u)); wd <- set_unit_whole(u); u <- esc(u)
    tseq <- paste0(set, "_tseq")
    over <- if (tseq %in% names(d)) sprintf("%s, which runs over the whole %s,", cd(tseq), wd)
            else sprintf("a time that runs over the whole %s, such as %s from Normalise,", wd, cd(tseq))
    head <- if (why == "tone")
      sprintf(paste("Each token here is one %s, but the Tone is the same on every %s of a %s, so",
                    "each tone's contour would pool its %s."), u, u, wd, us)
    else sprintf(paste("%s starts again at 0 in each %s, but some tokens hold several %s, so",
                       "their %s would be laid over each other."), cd(time), u, us, us)
    if (why == "tone" && grepl("_(tseq|tbound)$", time))
      return(sprintf("%s For the whole contour, pick a Token ID for each %s, so that its %s form one contour.",
                     head, wd, us))
    sprintf("%s For the whole contour, pick %s as the time, with a Token ID for each %s.",
            head, over, wd)
  }
  # Chao numerals, with whole words as tokens on a time in sequence (a
  # <set>_tseq or <set>_tbound, whose tokens hold two or more parts) and a
  # Tone with one label per word: each numeral would describe a whole word.
  # The words of the box under the Time menu, or NULL. (Word-tone labels
  # with such tokens have the box of sum_word_token_text().)
  sum_seq_word_text <- function(d, time, token, tone, html = TRUE) {
    if (is.null(d) || !is.character(time) || length(time) != 1 || is.na(time) ||
        !grepl("_(tseq|tbound)$", time) || word_tone_labels(d, tone)) return(NULL)
    n <- t01_parts(d, time, token)
    if (!isTRUE(n >= 2L)) return(NULL)
    esc <- if (html) htmltools::htmlEscape else identity
    cd  <- if (html) function(x) sprintf("<code>%s</code>", htmltools::htmlEscape(x)) else identity
    set <- sub("_(tseq|tbound)$", "", time); u <- set_unit_word(set)
    us  <- esc(set_unit_plural(u)); wd <- set_unit_whole(u); u <- esc(u)
    cols <- paste0(set, c("_position", "_t01", "_tone"))
    have <- all(cols %in% names(d))
    fix <- if (have)
      sprintf("For one numeral per %s, pick %s as the Token ID, %s as the time and %s as the Tone.",
              u, cd(cols[1]), cd(cols[2]), cd(cols[3]))
    else sprintf(paste("For one numeral per %s, normalise time by the %s tier in Normalise, with your",
                       "tone column as its Tone category, then pick %s, %s and %s."),
                 u, esc(set), cd(cols[1]), cd(cols[2]), cd(cols[3]))
    sprintf(paste("Some tokens hold a whole %s of up to %d %s on %s, but a Chao numeral describes",
                  "one %s's contour. %s For the shape across the %s, set Reading to Whole contour."),
            wd, n, us, cd(time), u, fix, wd)
  }
  # The warning box under the menus for picks that cannot give one numeral
  # per syllable. While one shows, Run gives no numerals (no toast: the box
  # says why, and a line by the button points to it).
  sum_warn_box <- function(html)
    tags$div(style = paste("font-size: 0.75rem; color: #6b5a1e; background: #fff8e1;",
                           "border-left: 3px solid #e0a800; border-radius: 4px;",
                           "padding: 5px 8px; margin: -6px 0 10px 0;"),
             tags$span(style = "color: #c0392b;", icon("triangle-exclamation")),
             HTML(paste0(" ", html)))
  # Word-tone labels (T1T4_1, T1T4_2; word_tone_labels(), global.R) with
  # tokens that hold more than one syllable: a token's mean contour takes one
  # Tone label, its most frequent, so each numeral would describe a whole word
  # under one syllable's label. The words of the box, with what to pick
  # instead (for Curated data, the token is the Start page's), or NULL.
  sum_word_token_text <- function(d, token, tone, src, html = TRUE, whole = FALSE) {
    if (!word_tone_labels(d, tone) || word_tone_labels(d, tone, token)) return(NULL)
    esc <- if (html) htmltools::htmlEscape else identity
    cd  <- if (html) function(x) sprintf("<code>%s</code>", htmltools::htmlEscape(x)) else identity
    set <- word_tone_set(d, tone); u <- set_unit_word(set)
    us  <- esc(set_unit_plural(u)); u <- esc(u)
    # The whole contour reads one contour per Tone label, and a token's
    # contour takes one label
    if (whole)
      return(sprintf(paste("The Tone labels each %s, but some tokens hold several %s, and a token's",
                           "contour takes one label. For the whole contour, pick a Tone with one label",
                           "per %s."), u, us, set_unit_whole(u)))
    pc  <- cd(paste0(set, "_position")); tc <- cd(paste0(set, "_t01"))
    # The columns to pick, if the data has them; else where they come from
    have <- all(paste0(set, c("_position", "_t01")) %in% names(d))
    fix <- if (!have)
      sprintf(paste("Normalise time by the %s tier in Normalise, then pick %s as the Token ID",
                    "and %s as the time on the %s source."),
              esc(set), pc, tc,
              if (src %in% c("curated", "curated_norm")) "Curated + normalised f0" else "Normalised f0")
    else if (identical(src, "curated"))
      sprintf(paste("Set %s as the token on the Start page, or use Curated + normalised f0",
                    "with %s as the Token ID and %s as the time."), pc, pc, tc)
    else sprintf("Pick %s as the Token ID and %s as the time.", pc, tc)
    sprintf("The Tone labels each %s, but some tokens hold several %s. %s", u, us, fix)
  }
  # The box for Summarise's own means, or NULL: syllables mixed or pooled on
  # a 0-1 axis (sum_t01_mixed(); kind "t01", shown under the Time menu)
  # first, then whole words with word-tone labels (kind "word", under the
  # Tone menu). Curated data has no menus here, so its box says where its
  # columns are set (`src`).
  sum_stop_of <- function(d, time, token, tone, src) {
    if (is.null(d) || is.null(time) || is.null(token) || is.null(tone)) return(NULL)
    whole <- sum_whole()
    cur <- function(txt) if (identical(src, "curated"))
      paste(txt, "Curated data takes its token from the Start page and its Tone from Curate,",
            "so set them there, or use the Curated + normalised f0 source.") else txt
    why <- sum_t01_mixed(d, time, token, tone)
    if (!is.null(why)) {
      txt <- if (whole) sum_t01_whole_text(d, time, token, why)
             else sum_t01_text(d, time, token, tone, why)
      return(list(kind = "t01", html = cur(txt)))
    }
    txt <- if (!whole) sum_seq_word_text(d, time, token, tone)
    if (!is.null(txt)) return(list(kind = "t01", html = cur(txt)))
    txt <- sum_word_token_text(d, token, tone, src, whole = whole)
    if (!is.null(txt)) list(kind = "word", html = txt)
  }
  # The words of the box for a GCA or GAMM fit (`src`), or NULL, in the
  # order Run checks them. A GAMM on a sequential landmark axis spans 0 to n
  # segments, so its offset at 1 would be a segment boundary. A fit marked
  # "pooled" (t01_fit_pooled(), global.R) has a tone that is the same on
  # every syllable of each word, so each tone's curve pools the syllables of
  # its words. With word tones, labels that differ only by spaces (T1T4_1
  # and "T1T4_1 ") are two tones to the fit, so one syllable would have two
  # curves.
  sum_fit_stop_text <- function(p, src, html = TRUE) {
    if (!is.data.frame(p)) return(NULL)
    model <- toupper(src)
    n_seg <- attr(p, "n_segments")
    whole <- sum_whole()
    txt <- if (!whole && identical(src, "gamm") && identical(attr(p, "time_axis"), "sequential") &&
               isTRUE(n_seg > 1) && !isTRUE(attr(p, "word_spans")))
      sprintf(paste("Chao numerals describe one syllable's contour, and this",
                    "GAMM was fit across %d segments in sequence.",
                    "For one numeral per syllable, model each syllable on",
                    "<syllable_tier>_t01, with <syllable_tier>_position as the Token ID",
                    "and <syllable_tier>_tone as the Tone category (see the guide). For the shape",
                    "across each word, set Reading to Whole contour."), n_seg)
    else if (identical(attr(p, "pooled"), "tone") && whole)
      sprintf(paste("Each tone in this %s pools the syllables of its words, each on 0 to 1 of its",
                    "own. For the whole contour, fit it again on <syllable_tier>_tseq or token_t01,",
                    "with a Token ID for each word."), model)
    else if (identical(attr(p, "pooled"), "tone"))
      sprintf(paste("Chao numerals describe one syllable's contour, and each tone in this %s",
                    "pools the syllables of its words. For one numeral per syllable, fit it again",
                    "on <syllable_tier>_t01 with a Tone category that labels each syllable on its",
                    "own, such as <syllable_tier>_tone (see the guide)."), model)
    else if ((isTRUE(attr(p, "word_tones")) || isTRUE(attr(p, "word_spans"))) && "tone" %in% names(p)) {
      # (blank labels aside: their curves are left out)
      tl <- unique(as.character(p$tone)); tt <- trimws(tl)
      twin <- tl[!is.na(tt) & nzchar(tt) & tt %in% tt[duplicated(tt)]]
      if (length(twin))
        sprintf(paste("The %s fit has a curve of its own for each of %s, labels that differ only in",
                      "spaces. Remove the spaces around the labels in the data, then fit again."),
                model, paste(sprintf("\"%s\"", twin), collapse = ", "))
    }
    if (is.null(txt)) NULL else if (html) htmltools::htmlEscape(txt) else txt
  }
  # Run's checks: TRUE (and the last result cleared) when a box would show
  sum_t01_stop <- function(d, time, token, tone, src = NULL) {
    if (is.null(sum_stop_of(d, time, token, tone, src))) return(FALSE)
    sum_result(NULL); sum_norm_contours(NULL); sum_params(NULL)
    TRUE
  }
  sum_fit_stop <- function(p, src) {
    if (is.null(sum_fit_stop_text(p, src, html = FALSE))) return(FALSE)
    sum_result(NULL); sum_norm_contours(NULL); sum_params(NULL)
    TRUE
  }
  # Each source's box, worked out once and read by its boxes and the line
  # by the button. Curated data: its columns as Run reads them
  # (curated_cols()). A fit: the one the Data source menu names.
  sum_pick_stop <- function(d, pre, src)
    sum_stop_of(d, input[[paste0(pre, "_time_var")]], input[[paste0(pre, "_token_var")]],
                input[[paste0(pre, "_tone_var")]], src)
  sum_stop_raw  <- reactive(sum_pick_stop(dataset(), "sum_raw", "raw_hz"))
  sum_stop_norm <- reactive(sum_pick_stop(normalised_data(), "sum_norm", "normalised"))
  sum_stop_cn   <- reactive(if (!is.null(curated_norm_data))
                              sum_pick_stop(curated_norm_data(), "sum_cn", "curated_norm"))
  sum_stop_cur  <- reactive({
    d <- if (!is.null(curated_data)) curated_data()
    if (is.null(d)) return(NULL)
    cc <- curated_cols(d)
    sum_stop_of(d, cc$time, cc$token, cc$tone, "curated")
  })
  sum_stop_fit <- reactive({
    src <- input$sum_source
    p <- if (identical(src, "gca")) gca_pred_data()
         else if (identical(src, "gamm")) gamm_pred_data()
    txt <- if (!is.null(p)) sum_fit_stop_text(p, src)
    if (!is.null(txt)) list(kind = "fit", html = txt)
  })
  sum_box_of <- function(stop, kind = NULL)
    if (!is.null(stop) && (is.null(kind) || identical(stop$kind, kind))) sum_warn_box(stop$html)
  output$sum_raw_t01_note   <- renderUI(sum_box_of(sum_stop_raw(), "t01"))
  output$sum_raw_word_note  <- renderUI(sum_box_of(sum_stop_raw(), "word"))
  output$sum_norm_t01_note  <- renderUI(sum_box_of(sum_stop_norm(), "t01"))
  output$sum_norm_word_note <- renderUI(sum_box_of(sum_stop_norm(), "word"))
  output$sum_cn_t01_note    <- renderUI(sum_box_of(sum_stop_cn(), "t01"))
  output$sum_cn_word_note   <- renderUI(sum_box_of(sum_stop_cn(), "word"))
  output$sum_cur_stop_note  <- renderUI(sum_box_of(sum_stop_cur()))
  output$sum_fit_note       <- renderUI(sum_box_of(sum_stop_fit()))
  # A line by the button while the source in use has a box: Run gives no
  # numerals then, and the box may be far above the button
  output$sum_run_note <- renderUI({
    src  <- input$sum_source
    stop <- if (identical(src, "raw_hz")) sum_stop_raw()
            else if (identical(src, "normalised")) sum_stop_norm()
            else if (identical(src, "curated_norm")) sum_stop_cn()
            else if (identical(src, "curated")) sum_stop_cur()
            else if (identical(src, "gca") || identical(src, "gamm")) sum_stop_fit()
    if (!is.null(stop))
      tags$div(style = "font-size: 0.75rem; color: #c0392b; margin: 0 0 6px 0;",
               icon("triangle-exclamation"),
               if (sum_whole()) " Read gives no levels while the warning above shows."
               else " Convert gives no numerals while the warning above shows.")
  })

  # A note under each f0 picker when it is not the column the Start page
  # screens and still has rows without f0 (screened_f0_note(), global.R).
  output$sum_raw_f0_note <- renderUI(
    screened_f0_note(dataset(), input$sum_raw_f0_var, start_cols))
  output$sum_norm_f0_note <- renderUI(
    screened_f0_note(normalised_data(), input$sum_norm_f0_var, start_cols))
  output$sum_cn_f0_note <- renderUI(
    if (!is.null(curated_norm_data))
      screened_f0_note(curated_norm_data(), input$sum_cn_f0_var, start_cols))
  output$sum_cur_f0_note <- renderUI({
    d <- if (!is.null(curated_data)) curated_data()
    if (is.null(d)) return(NULL)
    screened_f0_note(d, curated_cols(d)$f0, start_cols)
  })

  # The part of each contour to read, as proportions: Start at and End at,
  # within the limits of contour_to_chao(). NULL when a box is empty or holds
  # a value outside them (a typed value can go past a numericInput's limits).
  read_part <- function() {
    v <- list(input$sum_start_at, input$sum_end_at)
    if (is.null(v[[1]])) v[[1]] <- 0      # not drawn yet
    if (is.null(v[[2]])) v[[2]] <- 100
    in_range <- function(x, lo, hi)
      is.numeric(x) && length(x) == 1 && !is.na(x) && x >= lo && x <= hi
    if (in_range(v[[1]], 0, 25) && in_range(v[[2]], 75, 100)) c(v[[1]], v[[2]]) / 100
  }
  read_limits <- "Start at takes a number from 0 to 25, and End at a number from 75 to 100."

  # The turning-point search margin as a proportion: NULL when the box is
  # empty or outside 0 to 20 (a typed value can go past the box's limits).
  turn_margin <- function() {
    m <- input$sum_turn_margin
    if (is.null(m)) return(0.1)          # not drawn yet
    if (is.numeric(m) && length(m) == 1 && !is.na(m) && m >= 0 && m <= 20) m / 100
  }
  margin_limits <- "The turning-point search margin takes a number from 0 to 20."
  output$sum_margin_note <- renderUI({
    m <- turn_margin()
    if (is.null(m))
      tags$div(style = "font-size: 0.75rem; border-radius: 4px; padding: 5px 8px; margin: -6px 0 10px 0; color: #a94442; background: #fdf1f0;",
               icon("triangle-exclamation"), " ", margin_limits)
    else
      tags$div(style = "font-size: 0.75rem; color: #888; margin: -8px 0 10px 0;",
               # contour_to_levels() measures it by the syllables
               if (sum_whole() && !is.null(tm <- sum_seq_time()))
                 paste0("On ", tm, ", the margin at each end is ", pct(m), " of the ", seg_unit_word(tm),
                        " there, at most ", pct(m), " of the part read.")
               else paste0("Turns are searched from ", pct(m), " to ", pct(1 - m), " of the part read."))
  })
  pct <- function(x) paste0(round(100 * x, 2), "%")
  # The source's time in sequence (a <set>_tseq or <set>_tbound, or a GAMM
  # fit on a sequential axis), or NULL. Mean contours and GAMM keep its
  # parts, so the whole contour measures the turn margin and marks the
  # plot by them. GCA puts each token on 0 to 1, so its parts are not known.
  sum_seq_time <- function() {
    src <- input$sum_source
    if (!is.character(src) || length(src) != 1L || src %in% c("none", "gca")) return(NULL)
    if (identical(src, "gamm")) {
      p <- gamm_pred_data()
      tc <- attr(p, "time_col")
      if (!is.data.frame(p) || !identical(attr(p, "time_axis"), "sequential")) return(NULL)
      return(if (is.character(tc) && length(tc) == 1L && !is.na(tc)) tc else "the GAMM's time")
    }
    time <- switch(src,
      raw_hz = input$sum_raw_time_var, normalised = input$sum_norm_time_var,
      curated_norm = input$sum_cn_time_var,
      curated = if (!is.null(curated_data) && !is.null(d <- curated_data())) curated_cols(d)$time,
      NULL)
    if (is.character(time) && length(time) == 1L && !is.na(time) &&
        grepl("_(tseq|tbound)$", time)) time
  }

  # Under the two boxes: the limits when a value is outside them, and a
  # warning when more than 10% is left out at either end.
  output$sum_read_note <- renderUI({
    part <- read_part()
    note <- function(css, ...) tags$div(
      style = paste0("font-size: 0.75rem; border-radius: 4px; padding: 5px 8px; margin: 0 0 10px 0; ", css), ...)
    if (is.null(part))
      return(note("color: #a94442; background: #fdf1f0;", icon("triangle-exclamation"), " ", read_limits,
                  " The middle half of each contour is always read."))
    cut <- c(part[1], 1 - part[2]) > 0.1 + 1e-9
    whole <- identical(input$sum_reading, "whole")
    if (any(cut))
      note("color: #6b5a1e; background: #fff8e1;", icon("triangle-exclamation"),
           paste0(" This leaves out more than 10% at ", if (all(cut)) "both ends" else if (cut[1]) "the start" else "the end",
                  ". It can remove part of the tone itself, such as the start of a fall.",
                  if (whole) " The plot shows the part left out in a lighter line." else " After you convert, check"),
           if (!whole) tags$strong("Compared with the whole contour"),
           if (!whole) " below the results table. It shows which tones get another numeral.")
  })

  # compute_mean_contour() is now in R/chao.R (package-level).

  # The amber notice (edge_f0_line()): tokens whose f0 does not reach 0 or 1
  # on a time column used as it is. Never on the real time column, token_t01
  # or <tier>_t01 made by this version. Only for the mean contours: the model
  # tabs show it for the fitted data, and the table below marks a tone whose
  # fitted rows miss 0 or 1 (the fit's time_coverage).
  output$sum_track_edges <- renderUI({
    src <- input$sum_source
    if (is.null(src)) return(NULL)
    if (src %in% c("normalised", "curated_norm")) {
      d <- if (src == "normalised") normalised_data()
           else if (!is.null(curated_norm_data)) curated_norm_data()
      pre <- if (src == "normalised") "sum_norm" else "sum_cn"
      sel <- function(x) input[[paste0(pre, "_", x, "_var")]]
      edge_f0_line(d, sel("token"), sel("f0"), sel("time"))
    } else if (src == "raw_hz") {
      edge_f0_line(dataset(), input$sum_raw_token_var, input$sum_raw_f0_var,
                   input$sum_raw_time_var)
    } else if (src == "curated" && !is.null(curated_data)) {
      d <- curated_data()
      if (is.null(d)) return(NULL)
      cc <- curated_cols(d)   # columns as the conversion below resolves them
      edge_f0_line(d, cc$token, cc$f0, cc$time)
    } else {
      NULL
    }
  })

  # --- Core conversion ---
  observeEvent(input$sum_button, {
    src <- input$sum_source
    # A failed conversion clears the last result, so the table and plot never
    # show one made with other settings.
    clear_result <- function() {
      sum_result(NULL); sum_norm_contours(NULL); sum_params(NULL)
    }
    # An error here would close the session, and warnings only reach the R
    # console, so show both as notifications, and the message that rows at
    # the same time are averaged as a warning (averaged_ties_toast() in
    # global.R). NULL means stop.
    shown <- function(expr, fail) tryCatch(
      withCallingHandlers(expr, warning = function(w) {
        showNotification(conditionMessage(w), type = "warning", duration = 10)
        invokeRestart("muffleWarning")
      }, message = averaged_ties_toast),
      error = function(e) {
        showNotification(paste0(fail, ": ", conditionMessage(e)),
                         type = "error", duration = 10)
        clear_result()
        NULL
      })

    if (is.null(src) || src == "none") {
      showNotification("No data available. Upload a CSV file first.",
                       type = "warning", duration = 5)
      return()
    }

    part <- read_part()
    if (is.null(part)) {
      showNotification(paste(read_limits, "Nothing was converted."), type = "warning", duration = 8)
      clear_result()
      return()
    }
    margin <- turn_margin()
    if (is.null(margin)) {
      showNotification(paste(margin_limits, "Nothing was converted."), type = "warning", duration = 8)
      clear_result()
      return()
    }
    whole_read <- sum_whole()
    max_pts <- max_points()
    if (whole_read && is.null(max_pts)) {
      showNotification("Most points per contour takes a whole number from 3 to 8. Nothing was read.",
                       type = "warning", duration = 8)
      clear_result()
      return()
    }

    # --- Step 1: Get the per-tone contours -------------------------------
    src_data <- NULL
    raw_token <- raw_f0 <- raw_tone <- NULL
    lz_info <- NULL
    mean_cols <- NULL   # the columns of the mean contours, for the R code
    trim_col <- NULL    # a Tone column of word-tone labels, trimmed below

    # A fit that cannot give one numeral per syllable (sum_fit_stop_text():
    # a GAMM across segments in sequence, a fit that pools the syllables of
    # each word, or twin labels): no numerals, and the last result cleared.
    # The box under the Data source menu says why.
    if (src == "gca") {
      contour_data <- gca_pred_data()
      if (sum_fit_stop(contour_data, src)) return()
    } else if (src == "gamm") {
      contour_data <- gamm_pred_data()
      if (sum_fit_stop(contour_data, src)) return()
    } else if (src %in% c("raw_hz", "curated")) {
      if (src == "raw_hz") {
        src_data <- dataset()
        req(src_data)
        req(input$sum_raw_token_var, input$sum_raw_f0_var,
            input$sum_raw_time_var,  input$sum_raw_tone_var)
        raw_token <- input$sum_raw_token_var
        raw_f0    <- input$sum_raw_f0_var
        raw_tone  <- input$sum_raw_tone_var
        raw_time  <- input$sum_raw_time_var
        raw_spk   <- input$sum_raw_speaker_var
      } else {
        # Curated data is structurally identical to the raw dataset (tone column
        # holds the relabels, excluded tokens dropped). It has no pickers: the
        # Start-page token and f0, and the tone used in Curate (curated_cols()).
        src_data <- curated_data()
        req(src_data)
        cc <- curated_cols(src_data)
        raw_token <- cc$token
        raw_f0    <- cc$f0
        raw_tone  <- cc$tone
        raw_time  <- cc$time
        raw_spk   <- cc$speaker
      }

      if (sum_t01_stop(src_data, raw_time, raw_token, raw_tone, src)) return()
      if (word_tone_labels(src_data, raw_tone)) {
        src_data[[raw_tone]] <- trim_word_labels(src_data[[raw_tone]])
        trim_col <- raw_tone
      }
      # Averaging Hz across speakers mixes higher and lower voices, so first
      # put each speaker's f0 on one scale: LZ (log z-score, Zhu 1999).
      # With no speaker variable, the data are one speaker.
      f0_vals <- suppressWarnings(as.numeric(src_data[[raw_f0]]))
      if (any(f0_vals < 0, na.rm = TRUE)) {
        showNotification(paste("The f0 variable has negative values, so it looks",
                               "normalised already. Choose the f0 variable in Hz,",
                               "or use the Normalised f0 source."),
                         type = "warning", duration = 8)
        clear_result()
        return()
      }
      one_spk <- is.null(raw_spk) || !(raw_spk %in% names(src_data))
      if (one_spk) {
        raw_spk <- ".speaker"
        src_data[[raw_spk]] <- "all"
      }
      lz_data <- tryCatch(
        normalise_f0(src_data, f0 = raw_f0, speaker = raw_spk,
                     tone = raw_tone, method = "lz"),
        error = function(e) {
          showNotification(paste("LZ conversion failed:", conditionMessage(e)),
                           type = "error", duration = 8)
          clear_result()
          NULL
        })
      if (is.null(lz_data)) return()
      lz_info <- list(f0 = raw_f0, token = raw_token, time = raw_time,
                      tone = raw_tone,
                      speaker = if (one_spk) NA_character_ else raw_spk,
                      n_speakers = length(unique(lz_data[[raw_spk]])))
      src_data <- lz_data
      raw_f0 <- "f0_lz"
      contour_data <- shown(compute_mean_contour(
        src_data,
        token = raw_token, f0 = raw_f0,
        time  = raw_time, tone = raw_tone
      ), "Mean contours failed")
      if (is.null(contour_data)) return()
    } else if (src %in% c("normalised", "curated_norm")) {
      src_data <- if (src == "normalised") normalised_data()
                  else if (!is.null(curated_norm_data)) curated_norm_data()
      req(src_data)
      pre <- if (src == "normalised") "sum_norm" else "sum_cn"
      sel <- function(x) input[[paste0(pre, "_", x, "_var")]]
      req(sel("token"), sel("f0"), sel("time"), sel("tone"))
      raw_token <- sel("token")
      raw_f0    <- sel("f0")
      raw_tone  <- sel("tone")
      if (sum_t01_stop(src_data, sel("time"), raw_token, raw_tone, src)) return()
      if (word_tone_labels(src_data, raw_tone)) {
        src_data[[raw_tone]] <- trim_word_labels(src_data[[raw_tone]])
        trim_col <- raw_tone
      }
      mean_cols <- list(token = raw_token, f0 = raw_f0, time = sel("time"), tone = raw_tone)
      contour_data <- shown(compute_mean_contour(
        src_data,
        token = raw_token, f0 = raw_f0,
        time  = sel("time"), tone = raw_tone
      ), "Mean contours failed")
      if (is.null(contour_data)) return()
    } else {
      contour_data <- NULL
    }

    if (is.null(contour_data) || nrow(contour_data) == 0) {
      showNotification("No contour data available. Check variable selections or fit a model first.",
                       type = "warning", duration = 5)
      clear_result()
      return()
    }

    # Whole words as tokens with a label per syllable (attr "word_spans",
    # fit_word_marks(), global.R): each label's curve only where its rows
    # are, beyond which it is extrapolated. For numerals, each label is put
    # on 0 to 1 of its own and read as one syllable (span_labels_t01()). For
    # the whole contour, the syllables of each word tone are joined in order
    # (join_word_spans()), and the curves of any other fit are cut to where
    # each tone's rows are (cut_fit_coverage()).
    fit_src <- src %in% c("gca", "gamm")
    spans <- fit_src && isTRUE(attr(contour_data, "word_spans")) &&
      is.data.frame(attr(contour_data, "time_coverage"))
    cut_fit <- fit_src && whole_read && is.data.frame(attr(contour_data, "time_coverage"))
    if (spans && !whole_read) contour_data <- span_labels_t01(contour_data)
    if (cut_fit) contour_data <- join_word_spans(contour_data)
    left_out <- attr(contour_data, "words_left_out")
    if (length(left_out) && (is.null(contour_data) || nrow(contour_data) == 0)) {
      showNotification(paste("No word tone has a curve for each of its syllables, so nothing was read.",
                             "Read alone, part of a word would be taken for the whole word."),
                       type = "warning", duration = 6)
      clear_result()
      return()
    }
    if (is.null(contour_data) || nrow(contour_data) == 0) {
      showNotification("No contour data available. Check variable selections or fit a model first.",
                       type = "warning", duration = 5)
      clear_result()
      return()
    }

    # Word tones from a fit: a curve whose tone is no word-tone label (a
    # blank label) is left out before the numerals, so that it does not set
    # their range. Summarise's own means leave such a tone out too (blank
    # labels are NA there). The fit's marks are kept.
    # (Twin labels, which differ only by spaces, were refused above.)
    if (src %in% c("gca", "gamm") && isTRUE(attr(contour_data, "word_tones"))) {
      keep <- grepl("_[0-9]+$", trimws(as.character(contour_data$tone)))
      if (!all(keep)) {
        at <- attributes(contour_data)
        contour_data <- contour_data[keep, , drop = FALSE]
        for (a in setdiff(names(at), c("names", "row.names", "class")))
          attr(contour_data, a) <- at[[a]]
      }
    }

    # --- Step 2: Delegate all analytics to the package function -----------
    # contour_to_chao() handles continuous Chao scaling, turning-point
    # detection and the two numeral methods; the range comes back as
    # attributes.
    turn_th <- input$sum_turn_threshold
    if (!is.numeric(turn_th) || length(turn_th) != 1 || is.na(turn_th) || turn_th < 0)
      turn_th <- 0.5
    boundary_tol <- input$sum_boundary_tol
    if (!is.numeric(boundary_tol) || length(boundary_tol) != 1 ||
        is.na(boundary_tol) || boundary_tol < 0) boundary_tol <- 0.1

    # --- The whole contour: levels at the onset, the turns and the offset,
    # with their times (contour_to_levels()), in place of the numerals ---
    if (whole_read) {
      lv <- shown(contour_to_levels(
        contour_data, tone_col = "tone", time_col = "time", f0_col = "f0_predicted",
        threshold = turn_th, max_points = max_pts, start_at = part[1], end_at = part[2],
        turn_margin = margin
      ), "Whole-contour reading failed")
      if (is.null(lv)) return()
      f0_min <- attr(lv, "f0_min"); f0_max <- attr(lv, "f0_max")
      # The contours as read, each on 0 to 1 (a sequential axis per tone,
      # as contour_to_levels() reads it), on both scales, for the plot
      pd <- data.frame(tone = as.character(contour_data$tone),
                       time = as.numeric(contour_data$time),
                       f0_predicted = as.numeric(contour_data$f0_predicted),
                       stringsAsFactors = FALSE)
      pd <- pd[!is.na(pd$tone) & is.finite(pd$time) & is.finite(pd$f0_predicted), , drop = FALSE]
      if (any(pd$time > 1 + 1e-8)) {
        last <- vapply(split(pd$time, pd$tone), max, 0)
        pd$time <- pd$time / pmax(1, ceiling(last - 1e-6))[match(pd$tone, names(last))]
      }
      pd <- pd[pd$tone %in% lv$tone, , drop = FALSE]
      pd$tone <- factor(pd$tone, levels = lv$tone)
      span <- f0_max - f0_min
      pd$chao_ref <- if (span == 0) 3 else (pd$f0_predicted - f0_min) / span * 4 + 1
      pd$chao_int <- if (span == 0) 2.5 else (pd$f0_predicted - f0_min) / span * 5
      sum_norm_contours(pd)
      sum_result(lv)
      sum_params(list(
        reading = "whole", source = src, lz = lz_info, cols = mean_cols, trim_col = trim_col,
        spans = spans, cut_fit = cut_fit, word_fit = fit_src && isTRUE(attr(contour_data, "word_tones")),
        left_out = left_out, overlap = isTRUE(attr(contour_data, "spans_overlap")),
        boundary_tol = boundary_tol,
        turn_threshold = turn_th, turn_margin = margin, max_points = max_pts,
        start_at = part[1], end_at = part[2], f0_min = f0_min, f0_max = f0_max,
        # what the parts of the time are called, for the plot, and the time
        # in sequence, if any
        unit = seg_unit_word(if (fit_src) attr(contour_data, "time_col")
                             else if (!is.null(lz_info)) lz_info$time else mean_cols$time),
        seq_time = sum_seq_time()))
      return()
    }
    shape_from <- if (identical(input$sum_shape_from, "refline")) "refline" else "interval"
    chao <- shown(contour_to_chao(
      contour_data,
      tone_col  = "tone", time_col = "time", f0_col = "f0_predicted",
      threshold = turn_th, shape_from = shape_from,
      start_at = part[1], end_at = part[2], turn_margin = margin
    ), "Chao conversion failed")
    if (is.null(chao)) return()
    # The numerals of the whole contours, to list those that the choice of
    # Start at and End at changes. Its warnings would repeat those above.
    whole <- if (part[1] > 0 || part[2] < 1) suppressWarnings(
      contour_to_chao(contour_data, tone_col = "tone", time_col = "time",
                      f0_col = "f0_predicted", threshold = turn_th, turn_margin = margin))
    # Tones with a numeral from the whole contour, but too little f0 in the part read
    lost <- if (!is.null(whole)) as.data.frame(whole)[!whole$tone %in% chao$tone,
                                                      c("tone", "refline", "interval"), drop = FALSE]
    f0_min <- attr(chao, "f0_min")
    f0_max <- attr(chao, "f0_max")

    # --- Step 3: Build the contour the plot tab consumes ------------------
    if (f0_max == f0_min) {
      contour_data$chao_ref <- 3
      contour_data$chao_int <- 2.5
    } else {
      contour_data$chao_ref <- (contour_data$f0_predicted - f0_min) /
                                 (f0_max - f0_min) * 4 + 1
      contour_data$chao_int <- (contour_data$f0_predicted - f0_min) /
                                 (f0_max - f0_min) * 5
    }
    contour_data$chao_continuous <- contour_data$chao_ref
    sum_norm_contours(contour_data)

    # --- Step 4: Reshape chao result into the wide UI-display format ------

    # A model's time_coverage (fit_gca(), fit_gamm()): per tone, the first and
    # last time of the rows it fits. NULL for mean contours, and for a fit
    # made by an earlier version.
    cov <- if (src %in% c("gca", "gamm")) attr(contour_data, "time_coverage")
    cov_of <- function(tone, col) {
      if (!is.data.frame(cov) || !all(c("tone", col) %in% names(cov))) return(NA_real_)
      v <- cov[[col]][match(as.character(tone), as.character(cov$tone))]
      if (length(v) == 1) as.numeric(v) else NA_real_
    }

    rows <- lapply(seq_len(nrow(chao)), function(i) {
      r            <- chao[i, ]
      sample_times <- r$sample_times[[1]]
      ref_vals     <- r$ref_continuous[[1]]
      int_vals     <- r$int_continuous[[1]]
      n_samples    <- length(sample_times)   # 3 when a turning point is sampled

      # One digit per sampled point; a scale whose numeral is a digit short
      # left out the turning point (same digit as an endpoint).
      ref_digits <- pmax(1L, pmin(5L, round(ref_vals)))
      int_digits <- pmax(1L, pmin(5L, ceiling(int_vals)))
      ref_drop   <- n_samples == 3 && nchar(r$refline)  < 3
      int_drop   <- n_samples == 3 && nchar(r$interval) < 3

      # Turning point: the larger of the dip and the peak, as contour_to_chao()
      # samples it. Near the threshold (within the fuzzy margin), also give
      # the numerals the other side of it would produce.
      kind <- if (r$dip >= r$peak) "dip" else "peak"
      size <- if (kind == "dip") r$dip else r$peak
      near <- size > 0 && abs(size - turn_th) <= boundary_tol
      alt  <- NA_character_
      if (near) {
        # Its warnings were shown for the conversion above.
        a <- suppressWarnings(
          contour_to_chao(contour_data, tone_col = "tone", time_col = "time",
                          f0_col = "f0_predicted",
                          threshold = max(0, if (n_samples == 3) size + 1e-6 else size - 1e-6),
                          start_at = part[1], end_at = part[2], turn_margin = margin))
        a <- a[a$tone == r$tone, , drop = FALSE]
        if (nrow(a) == 1) alt <- paste0(a$refline, " / ", a$interval)
        # Flag only when the other side of the threshold changes the numerals
        near <- !is.na(alt) && alt != paste0(r$refline, " / ", r$interval)
        if (!near) alt <- NA_character_
      }

      # Timing near a cut-off: the value at 50% lies within the fuzzy margin
      # of one that would change the label, or the movement only just
      # reaches the 0.5 needed to time it.
      timing_near <- !is.na(r$timing) &&
        (min(abs(r$progress - c(0.25, 0.75))) * abs(r$move) <= boundary_tol ||
         abs(r$move) - 0.5 <= boundary_tol)

      row <- data.frame(
        tone              = r$tone,
        n_samples         = n_samples,
        ref_drop          = ref_drop,
        int_drop          = int_drop,
        # round() changes digit half-way between the reference lines, so the
        # ambiguous values are those near 1.5, 2.5, 3.5 and 4.5.
        ref_scaled_values = format_scaled_values_html(ref_vals, 1:4 + 0.5, boundary_tol,
                                                      if (ref_drop) 2L else integer(0)),
        refline           = r$refline,
        int_scaled_values = format_scaled_values_html(int_vals, 1:4, boundary_tol,
                                                      if (int_drop) 2L else integer(0)),
        interval          = r$interval,
        ref_letters       = chao_to_letters(r$refline),
        int_letters       = chao_to_letters(r$interval),
        contour_shape     = r$shape,
        turn_kind         = if (size > 0) kind else "none",
        turn_size         = size,
        turn_near         = near,
        turn_alt          = alt,
        move              = r$move,
        progress          = r$progress,
        timing            = r$timing,
        timing_near       = timing_near,
        # Where the tone's contour has f0 on the time axis (F5), and for
        # model predictions where its fitted rows start and end (the fit's
        # time_coverage): the curve beyond them is extrapolated.
        t_first           = r$t_first,
        t_last            = r$t_last,
        fit_first         = cov_of(r$tone, "t_first"),
        fit_last          = cov_of(r$tone, "t_last"),
        stringsAsFactors  = FALSE
      )
      # The numerals of the whole contour; NA when that is what was read
      w <- if (!is.null(whole)) match(r$tone, whole$tone) else NA_integer_
      row$whole_refline  <- if (is.na(w)) NA_character_ else whole$refline[w]
      row$whole_interval <- if (is.na(w)) NA_character_ else whole$interval[w]

      # Wide per-sample columns (always 3 slots; NA for unused ones). The
      # digits are per sampled point, including a turning point left out of
      # a numeral (ref_drop / int_drop).
      max_digits <- 3
      for (j in seq_len(max_digits)) {
        if (j <= n_samples) {
          row[[paste0("t",  j)]] <- sample_times[j]
          row[[paste0("v",  j)]] <- ref_vals[j]
          row[[paste0("r",  j)]] <- ref_digits[j]
          row[[paste0("iv", j)]] <- int_vals[j]
          row[[paste0("ic", j)]] <- int_digits[j]
        } else {
          row[[paste0("t",  j)]] <- NA_real_
          row[[paste0("v",  j)]] <- NA_real_
          row[[paste0("r",  j)]] <- NA_real_
          row[[paste0("iv", j)]] <- NA_real_
          row[[paste0("ic", j)]] <- NA_real_
        }
      }
      row
    })

    res <- do.call(rbind, rows)

    # Word tones: Tone labels that give each syllable's place in its word
    # (T1T4_1, T1T4_2, as Normalise makes them in <set>_tone; word_tone_labels(),
    # global.R). Each syllable keeps its own numeral, and the numerals of a
    # word tone's syllables are joined in order (55-51). Model fits are marked
    # by the GCA and GAMM tabs (attr "word_tones"). The rows go by word tone,
    # then syllable. Each token must hold one syllable: whole words as tokens
    # were refused above (sum_t01_stop()), and the labels trimmed.
    # The syllables of each word tone come from every label in the data (for
    # a fit, attr "word_labels"), so that one with no contour is "?" rather
    # than left out. A tone that is no word tone (a fit's blank label) is
    # left out.
    word_on <- if (src %in% c("gca", "gamm")) isTRUE(attr(contour_data, "word_tones"))
               else word_tone_labels(src_data, raw_tone, raw_token)
    words <- word_parts <- NULL
    if (word_on) {
      labs <- if (src %in% c("gca", "gamm")) {
                wl <- attr(contour_data, "word_labels")
                if (length(wl)) wl else contour_data$tone
              } else src_data[[raw_tone]]
      word_parts <- split_word_tones(c(as.character(contour_data$tone), as.character(labs)))
      words <- join_word_numerals(word_parts, res$tone, res$refline, res$interval)
      res$word_tone <- word_parts$word[match(res$tone, word_parts$tone)]
      res$syllable  <- word_parts$part[match(res$tone, word_parts$tone)]
      res <- res[!is.na(res$word_tone), , drop = FALSE]
      res <- res[order(match(res$word_tone, words$word), res$syllable), , drop = FALSE]
      rownames(res) <- NULL
      # The plot's word tones (sum_word_show()): the user's picks stay while
      # any of them is there; the app's own pick, the first ones, is made
      # again for these word tones. The picks are the server's (sum_word_sel()),
      # since the menu's own input is left as it was when no menu is drawn.
      prev <- sum_word_sel()
      mine <- length(prev) > 0 && !setequal(prev, sum_word_auto())
      kept <- utils::head(intersect(prev, words$word), sum_word_cap)
      if (mine && length(kept)) {
        sum_word_sel(kept); sum_word_auto(NULL)
      } else {
        first <- utils::head(words$word, sum_word_max)
        sum_word_sel(first); sum_word_auto(first)
      }
    }
    sum_result(res)

    sum_params(list(
      reading      = "chao",
      spans        = spans,
      words        = words,
      word_parts   = word_parts,
      word_col     = if (word_on && !src %in% c("gca", "gamm")) raw_tone,
      label_col    = if (word_on) { if (src %in% c("gca", "gamm")) attr(contour_data, "word_col")
                                    else raw_tone },
      fit_labels   = if (word_on && src %in% c("gca", "gamm")) {
                       wl <- as.character(attr(contour_data, "word_labels"))
                       sort_tones(unique(wl[!is.na(wl) & grepl("_[0-9]+$", trimws(wl))]))
                     },
      source       = src,
      lz           = lz_info,
      cols         = mean_cols,
      boundary_tol = boundary_tol,
      turn_threshold = turn_th,
      turn_margin  = margin,
      shape_from   = shape_from,
      start_at     = part[1],
      end_at       = part[2],
      lost         = lost,
      f0_min       = f0_min,
      f0_max       = f0_max
    ))
  })

  # --- The whole contour's table (contour_to_levels()): per tone, its levels
  # on both scales with their values, the time of each, and the points read.
  # Notes for contours that used every point allowed, and for those that do
  # not cover the part read. ---
  sum_whole_summary <- function(lv, params, src_label, lz_note, f0_unit) {
    tol <- params$boundary_tol
    trimmed <- params$start_at > 0 || params$end_at < 1
    part_txt <- paste(pct(params$start_at), "to", pct(params$end_at))
    th <- function(css, ...) tags$th(style = paste(
      "padding: 6px 8px; border-bottom: 2px solid #ddd; text-align: center; font-size: 0.82rem;", css), ...)
    td <- function(css, ...) tags$td(style = paste(
      "padding: 5px 8px; text-align: center; font-size: 0.82rem;", css), ...)
    mono <- "font-family: monospace;"
    big  <- "font-size: 1rem; font-weight: bold; font-family: monospace; white-space: nowrap;"
    edge_i <- which(lv$t_first > params$start_at + 1e-8 | lv$t_last < params$end_at - 1e-8)
    at_txt <- function(x) if (trimmed) pct(x) else sprintf("%.2f", x)
    rows <- lapply(seq_len(nrow(lv)), function(i) {
      differ <- lv$refline[i] != lv$interval[i]
      tags$tr(
        td("font-weight: bold; border-right: 1px solid #ddd;", lv$tone[i],
           if (i %in% edge_i) tags$span(style = "color:#b07d00; margin-left:2px;",
             title = "Its contour does not cover the part read; see the note below the table.",
             "\u2020")),
        td(paste("background-color: #f8fbff; text-align: left;", mono),
           HTML(format_scaled_values_html(lv$ref_continuous[[i]], 1:4 + 0.5, tol, sep = " \u00b7 "))),
        td(paste("background-color: #f8fbff; border-right: 1px solid #ddd;", big,
                 if (differ) "background-color: #e8f0fe;"), lv$refline[i]),
        td(paste("background-color: #fffcf8; text-align: left;", mono),
           HTML(format_scaled_values_html(lv$int_continuous[[i]], 1:4, tol, sep = " \u00b7 "))),
        td(paste("background-color: #fffcf8; border-right: 1px solid #ddd;", big,
                 if (differ) "background-color: #fff3cd;"), lv$interval[i]),
        td("white-space: nowrap;", lv$times[i]),
        td(if (isTRUE(lv$capped[i])) "color: #b07d00; font-weight: bold;" else "",
           title = if (isTRUE(lv$capped[i])) "Every point allowed was used; see the note below the table.",
           lv$n_points[i]))
    })
    capped <- lv$tone[lv$capped %in% TRUE]
    # On a time in sequence, the tones whose parts were not placed: their
    # tokens' f0 spans different numbers of them, equally often, or none has
    # f0 in its first (compute_mean_contour())
    sb <- attr(lv, "segment_bounds")
    unplaced <- if (!is.null(params$seq_time)) lv$tone[!lv$tone %in% names(sb)]
    u <- if (is.null(params$unit)) "syllable" else params$unit
    tagList(
      tags$div(
        style = "background-color: #fff8e1; border-left: 4px solid #ffc107; padding: 10px 14px; margin-bottom: 12px; border-radius: 4px; font-size: 0.88rem;",
        tags$strong("Reading parameters:"),
        tags$ul(style = "margin-bottom: 8px; padding-left: 18px;",
          tags$li(paste0("Source: ", src_label)),
          if (!is.null(lz_note)) tags$li(lz_note),
          tags$li("Reading: whole contour, as levels at the onset, the turns and the offset"),
          if (isTRUE(params$spans)) tags$li(paste(
            "Whole words with a label per syllable. The curves of each word tone's syllables are",
            "joined in order, each where its label's rows are.",
            if (isTRUE(params$overlap)) paste("Where two syllables' rows overlap, as on a time over the",
                                              "whole word, each is cut at the middle of the overlap.")))
          else if (isTRUE(params$cut_fit)) tags$li(paste(
            "Each curve is read where the model's fitted rows are. Past them it is extrapolated.")),
          tags$li(paste0("Part of each contour read: ", part_txt, if (!trimmed) " (all of it)")),
          tags$li(HTML(paste0("f0 range (lowest and highest points of ", if (trimmed) "this part" else "the contours",
                              "): ", round(params$f0_min, 2), " \u2013 ", round(params$f0_max, 2), f0_unit,
                              " &nbsp;(\u0394 = ", round(params$f0_max - params$f0_min, 2), ")"))),
          if (any(lv$tone %in% names(sb)))
            tags$li(paste0("Turn margin at each end: ", pct(params$turn_margin), " of the ", u,
                           " there, at most ", pct(params$turn_margin), " of the part read"))
          else tags$li(paste0("Turns searched from ", pct(params$turn_margin), " to ",
                              pct(1 - params$turn_margin), " of the part read")),
          tags$li(paste0("Threshold: ", params$turn_threshold, " Chao units (reference-line scale). ",
                         "A point that lies more than this off the line between its neighbours is read, ",
                         "and a move of less than half of it is a level held.")),
          tags$li(paste0("Most points per contour: ", params$max_points, ", the onset and offset included"))
        ),
        tags$strong("Whole contours:"),
        tags$p(style = "font-size: 0.8rem; color: #888; margin: 4px 0 6px 0;",
          HTML(paste0("Each level in order, with its time as a percentage of the contour. A level held ",
                      "over a span gives its first and last times. The levels describe the shape across ",
                      "the contour, not each syllable's tone. <span style='color:#d9534f;font-weight:bold;'>",
                      "Red</span>: a value within \u00b1", tol, " of a digit boundary (1.5, 2.5, 3.5, 4.5 ",
                      "on the reference-line scale; 1\u20134 on the interval scale)."))),
        tags$table(
          style = "margin-top: 4px; border-collapse: collapse; font-size: 0.84rem; width: 100%;",
          tags$thead(
            tags$tr(
              th("border-right: 1px solid #ddd;", rowspan = 2, "Tone"),
              th("background-color: #f0f7ff; border-right: 1px solid #ddd;", colspan = 2,
                 HTML("Reference-line FOR [1, 5]<br><span style='font-weight:normal; font-size:0.72rem; color:#888;'>\u00d7 4 + 1, round()</span>")),
              th("background-color: #fff8f0; border-right: 1px solid #ddd;", colspan = 2,
                 HTML("Interval-based FOR (0, 5]<br><span style='font-weight:normal; font-size:0.72rem; color:#888;'>\u00d7 5, ceiling()</span>")),
              th("", rowspan = 2, HTML("Times<br><span style='font-weight:normal; font-size:0.72rem; color:#888;'>% of the contour</span>")),
              th("", rowspan = 2, HTML(paste0("Points<br><span style='font-weight:normal; font-size:0.72rem; color:#888;'>of ",
                                              params$max_points, "</span>")))),
            tags$tr(
              th("font-size: 0.76rem; background-color: #f0f7ff;", "Scaled"),
              th("font-size: 0.76rem; background-color: #f0f7ff; border-right: 1px solid #ddd;", "Levels"),
              th("font-size: 0.76rem; background-color: #fff8f0;", "Scaled"),
              th("font-size: 0.76rem; background-color: #fff8f0; border-right: 1px solid #ddd;", "Levels"))),
          tags$tbody(rows)),
        if (length(capped))
          tags$p(style = "margin: 10px 0 0 0; font-size: 0.8rem; color: #6b5a1e;",
            icon("triangle-exclamation"), sprintf(" %s %s %s more points than the %d allowed, so some were left out. %s",
              if (length(capped) == 1) "Tone" else "Tones", paste(capped, collapse = ", "),
              if (length(capped) == 1) "has" else "have", params$max_points,
              if (params$max_points < 8) "A higher number under Most points per contour reads them."
              else "Most points per contour goes up to 8 here, and contour_to_levels() in R up to 20.")),
        if (length(unplaced)) {
          one <- length(unplaced) == 1
          tags$p(style = "margin: 10px 0 0 0; font-size: 0.8rem; color: #6b5a1e;",
            icon("triangle-exclamation"), sprintf(paste(
              " The %s of %s %s are not placed. Either the tokens' f0 spans different numbers of",
              "%s, equally often, or no token has f0 in its first %s. The plot then numbers no",
              "panel's %s, and %s turn margin is %s of the part read."),
              set_unit_plural(u), if (one) "tone" else "tones", paste(unplaced, collapse = ", "),
              set_unit_plural(u), u, set_unit_plural(u),
              if (one) "its" else "their", pct(params$turn_margin)))
        },
        if (length(params$left_out))
          tags$div(style = "margin-top: 10px; font-size: 0.8rem; color: #6b5a1e;",
            tags$strong("Word tones left out:"),
            tags$ul(style = "margin: 4px 0 0 0; padding-left: 18px;",
              lapply(names(params$left_out), function(w) {
                k <- params$left_out[[w]]
                tags$li(sprintf("%s, with no curve for syllable%s %s", w, if (length(k) > 1) "s" else "",
                                if (length(k) == 1) k
                                else paste(paste(utils::head(k, -1), collapse = ", "), "and", utils::tail(k, 1))))
              })),
            tags$p(style = "margin: 4px 0 0 0;",
              "Read alone, the rest of such a word would be taken for the whole word.")),
        if (length(edge_i))
          tags$div(style = "margin-top: 10px; font-size: 0.8rem; color: #6b5a1e;",
            tags$strong(if (trimmed) paste0("Contours that do not cover the part read, ", part_txt, " (\u2020):")
                        else "Contours that do not reach 0 or 1 (\u2020):"),
            tags$ul(style = "margin: 4px 0 0 0; padding-left: 18px;",
              lapply(edge_i, function(i) tags$li(sprintf("Tone %s runs from %s to %s.", lv$tone[i],
                                                         at_txt(lv$t_first[i]), at_txt(lv$t_last[i]))))),
            tags$p(style = "margin: 4px 0 0 0;", paste(
              "Their first or last level is read at the nearest measured point.",
              if (params$source %in% c("gca", "gamm"))
                "The model's fitted rows for them start or stop there."
              else paste("This happens on a time variable used as it is, such as time_prop. The real",
                         "time variable, or token_t01 from Normalise, runs each token from its first f0",
                         "(0) to its last (1).")))),
        tags$div(style = "margin-top: 10px;",
          downloadButton("sum_download_csv", "Download table (CSV)"))
      )
    )
  }

  # --- Summary box ---
  output$summarise_summary <- renderUI({
    req(sum_result())
    result <- sum_result()
    params <- sum_params()

    src_label <- switch(params$source,
      "raw_hz" = "Uploaded f0 (Hz), converted to LZ",
      "curated" = "Curated f0 (Hz), converted to LZ",
      "normalised" = "Normalised f0",
      "curated_norm" = "Curated + normalised f0",
      "gca" = "GCA predictions",
      "gamm" = "GAMM predictions"
    )
    # Raw and curated f0 are converted to LZ before conversion; normalised f0
    # and model predictions may be in semitones, z-scores or LZ.
    lz <- params$lz
    f0_unit <- if (!is.null(lz)) " LZ" else ""
    lz_note <- if (!is.null(lz)) paste0(
      "f0 (", lz$f0, ") converted to LZ by speaker before conversion: ",
      if (is.na(lz$speaker)) "no speaker variable, so one speaker"
      else paste0(lz$n_speakers, if (lz$n_speakers == 1) " speaker" else " speakers",
                  " (", lz$speaker, ")"))
    if (identical(params$reading, "whole"))
      return(sum_whole_summary(result, params, src_label, lz_note, f0_unit))
    # Shared table styles
    th_style <- "padding: 6px 8px; border-bottom: 2px solid #ddd; text-align: center; font-size: 0.82rem;"
    th_group <- "padding: 6px 8px; border-bottom: 1px solid #ccc; text-align: center; font-size: 0.82rem; font-weight: bold;"
    td_style <- "padding: 5px 8px; text-align: center; font-size: 0.82rem;"
    td_style_mono <- "padding: 5px 8px; text-align: left; font-family: monospace; font-size: 0.82rem;"
    td_style_bold <- "padding: 5px 8px; text-align: center; font-size: 1rem; font-weight: bold; font-family: monospace;"
    td_style_letters <- "padding: 2px 8px; text-align: center; font-size: 1.6rem; line-height: 1;"

    # Word tones (T1T4_1, T1T4_2): the rows go by word tone, then syllable,
    # and the word tones' joined numerals have a table of their own above.
    words <- params$words
    wmode <- is.data.frame(words) && nrow(words) > 0

    # Build side-by-side comparison table with two-row header
    header_row1_cells <- c(
      if (wmode) list(
        tags$th(style = th_style, rowspan = 2, "Word tone"),
        tags$th(style = paste0(th_style, " border-right: 1px solid #ddd;"), rowspan = 2, "Syllable"))
      else list(
        tags$th(style = paste0(th_style, " border-right: 1px solid #ddd;"), rowspan = 2, "Tone")), list(
      tags$th(style = paste0(th_group, " background-color: #f0f7ff; border-right: 1px solid #ddd;"), colspan = 3,
              HTML("Reference-line FOR [1, 5]<br><span style='font-weight:normal; font-size:0.72rem; color:#888;'>\u00d7 4 + 1, round()</span>")),
      tags$th(style = paste0(th_group, " background-color: #fff8f0; border-right: 1px solid #ddd;"), colspan = 3,
              HTML("Interval-based FOR (0, 5]<br><span style='font-weight:normal; font-size:0.72rem; color:#888;'>\u00d7 5, ceiling()</span>"))
    ))
    header_row2_cells <- list(
      tags$th(style = paste0(th_style, " font-size: 0.76rem; background-color: #f0f7ff;"), "Scaled"),
      tags$th(style = paste0(th_style, " font-size: 0.76rem; background-color: #f0f7ff;"),
              HTML("round()")),
      tags$th(style = paste0(th_style, " font-size: 0.76rem; background-color: #f0f7ff; border-right: 1px solid #ddd;"), "Letters"),
      tags$th(style = paste0(th_style, " font-size: 0.76rem; background-color: #fff8f0;"), "Scaled"),
      tags$th(style = paste0(th_style, " font-size: 0.76rem; background-color: #fff8f0;"),
              HTML("ceiling()")),
      tags$th(style = paste0(th_style, " font-size: 0.76rem; background-color: #fff8f0; border-right: 1px solid #ddd;"), "Letters")
    )

    header_row1_cells <- c(header_row1_cells, list(
      tags$th(style = th_style, rowspan = 2,
              HTML(paste0("Shape<br><span style='font-weight:normal; font-size:0.72rem; color:#888;'>",
                          if (params$shape_from == "interval") "from interval" else "from reference-line",
                          "</span>"))),
      tags$th(style = th_style, rowspan = 2,
              HTML(paste0("Dip / peak<br><span style='font-weight:normal; font-size:0.72rem; color:#888;'>sampled above ",
                          params$turn_threshold, "</span>"))),
      tags$th(style = th_style, rowspan = 2,
              HTML("Timing<br><span style='font-weight:normal; font-size:0.72rem; color:#888;'>share done at 50%</span>"))
    ))

    header_row1 <- do.call(tags$tr, header_row1_cells)
    header_row2 <- do.call(tags$tr, header_row2_cells)

    # Tones whose dip or peak is near the turning-point threshold: say what
    # the other side of it gives (reference-line / interval numerals).
    near_i <- which(result$turn_near %in% TRUE)
    turn_note <- if (length(near_i) > 0) {
      th <- params$turn_threshold
      lines <- lapply(near_i, function(i) {
        sz <- result$turn_size[i]
        now <- paste0(result$refline[i], " / ", result$interval[i])
        other <- if (result$n_samples[i] == 3)
          sprintf("with a threshold of %.2f or more it would be %s", ceiling(sz * 100) / 100, result$turn_alt[i])
        else
          sprintf("with a threshold of %.2f or less it would be %s", (ceiling(sz * 100) - 1) / 100, result$turn_alt[i])
        tags$li(sprintf("Tone %s: %s %.2f, so %s here; %s.", result$tone[i], result$turn_kind[i], sz, now, other))
      })
      tags$div(style = "margin-top: 10px; font-size: 0.8rem; color: #6b5a1e;",
        tags$strong(sprintf("Near the turning-point threshold (%s \u00b1 %s):", th, params$boundary_tol)),
        tags$ul(style = "margin: 4px 0 0 0; padding-left: 18px;", lines))
    }

    # Tones whose turning point was sampled but rounds to the same digit as an
    # endpoint on one or both scales, so that numeral keeps two digits.
    drop_i <- which(result$ref_drop | result$int_drop)
    drop_note <- if (length(drop_i) > 0) {
      lines <- lapply(drop_i, function(i) {
        where <- if (result$ref_drop[i] && result$int_drop[i]) "on both scales"
                 else if (result$ref_drop[i]) "on the reference-line scale"
                 else "on the interval scale"
        tags$li(sprintf("Tone %s: %s %.2f, but %s the %s rounds to the same digit as an endpoint, so %s (%s / %s).",
                        result$tone[i], result$turn_kind[i], result$turn_size[i], where, result$turn_kind[i],
                        if (result$ref_drop[i] && result$int_drop[i]) "both numerals keep two digits"
                        else "that numeral keeps two digits",
                        result$refline[i], result$interval[i]))
      })
      tags$div(style = "margin-top: 10px; font-size: 0.8rem; color: #555;",
        tags$strong("Turning points too shallow to show in the digits:"),
        tags$ul(style = "margin: 4px 0 0 0; padding-left: 18px;", lines))
    }

    # Tones whose contour, or whose fitted rows (model predictions), do not
    # reach 0 or 1 on the time axis (F5): a dagger after the tone, and a note
    # below the table. On the real time column, token_t01 and <tier>_t01 the
    # contour runs from the first f0 (0) to the last (1), so this happens only
    # on a time column used as it is.
    # With Start at and End at, only the part that is read counts.
    trimmed <- params$start_at > 0 || params$end_at < 1
    part_txt <- paste(pct(params$start_at), "to", pct(params$end_at))
    miss_at <- function(first, last)
      (!is.na(first) & first > params$start_at + 1e-8) | (!is.na(last) & last < params$end_at - 1e-8)
    miss_contour <- if (all(c("t_first", "t_last") %in% names(result)))
      miss_at(result$t_first, result$t_last) else rep(FALSE, nrow(result))
    miss_fit <- if (all(c("fit_first", "fit_last") %in% names(result)))
      miss_at(result$fit_first, result$fit_last) else rep(FALSE, nrow(result))
    edge_i <- which(miss_contour | miss_fit)
    at_txt <- function(x) if (trimmed) pct(x) else sprintf("%.2f", x)
    edge_note <- if (length(edge_i) > 0) {
      pred <- params$source %in% c("gca", "gamm")
      tags$div(style = "margin-top: 10px; font-size: 0.8rem; color: #6b5a1e;",
        tags$strong(if (trimmed) paste0("Contours that do not cover the part read, ", part_txt, " (\u2020):")
                    else "Contours that do not reach 0 or 1 (\u2020):"),
        tags$ul(style = "margin: 4px 0 0 0; padding-left: 18px;",
          lapply(edge_i, function(i) tags$li(
            if (miss_fit[i])
              sprintf("Tone %s: the rows the model fits run from %s to %s on the time axis.",
                      result$tone[i], at_txt(result$fit_first[i]), at_txt(result$fit_last[i]))
            else
              sprintf("Tone %s runs from %s to %s.", result$tone[i],
                      at_txt(result$t_first[i]), at_txt(result$t_last[i]))))),
        tags$p(style = "margin: 4px 0 0 0;", paste(
          if (pred)
            paste("The model's curve beyond them is extrapolated, and the onset and offset digits",
                  "and Timing are read from that curve.")
          else
            paste("Their onset and offset digits are read at the nearest measured point, and Timing",
                  if (trimmed) "at the middle of the part read." else "at 0.5 of the axis."),
          "This happens on a time variable used as it is, such as time_prop or a 0\u20131",
          "column made by an older version. The real time variable, or token_t01 from Normalise, runs",
          "each token from its first f0 (0) to its last (1).")))
    }

    # What Start at and End at change: a small table of the tones with another
    # numeral than the whole contour gives, by either method.
    whole_note <- if (trimmed) {
      # Where each contour, or the rows a model was fitted to, starts and stops
      starts <- pmax(result$t_first, result$fit_first, na.rm = TRUE)
      stops  <- pmin(result$t_last, result$fit_last, na.rm = TRUE)
      chg <- which(result$whole_refline != result$refline | result$whole_interval != result$interval)
      lost <- params$lost
      n_chg <- length(chg) + nrow(lost)
      n     <- nrow(result) + nrow(lost)
      num <- function(was, now) if (was == now)
          tagList(now, tags$span(style = "color: #999; font-weight: normal; font-family: inherit;", " (same)"))
        else paste(was, "\u2192", now)
      th <- function(...) tags$th(style = "padding: 4px 14px 4px 0; text-align: left; font-weight: 600; border-bottom: 1px solid #ddd;", ...)
      td <- function(...) tags$td(style = "padding: 3px 14px 3px 0; text-align: left;", ...)
      tags$div(style = "margin-top: 14px; font-size: 0.82rem; color: #555;",
        tags$strong("Compared with the whole contour"),
        tags$p(style = "margin: 2px 0 4px 0;",
          if (n_chg == 0)
            paste0("Reading only ", part_txt, " gives every tone the same numerals as the whole contour (0% to 100%).")
          else
            paste0("Reading only ", part_txt, " changes the numerals of ",
                   if (n_chg == n && n > 1) paste("all", n) else paste(n_chg, "of the", n),
                   if (n == 1) " tone." else " tones.")),
        if (n_chg > 0) tags$table(style = "border-collapse: collapse;",
          tags$thead(tags$tr(th("Tone"), th("Reference-line: whole \u2192 ", part_txt),
                             th("Interval: whole \u2192 ", part_txt))),
          tags$tbody(lapply(chg, function(i) tags$tr(
            td(tags$strong(result$tone[i])), td(num(result$whole_refline[i], result$refline[i])),
            td(num(result$whole_interval[i], result$interval[i])))),
            lapply(seq_len(nrow(lost)), function(i) tags$tr(
              td(tags$strong(lost$tone[i])), td(lost$refline[i], "\u2192 none"),
              td(lost$interval[i], "\u2192 none (too little f0 in this part)"))))),
        # On a 0-1 time column used as it is, a contour can start after 0 or stop
        # before 1: the share left out of it is then smaller than the one chosen.
        if (length(late <- setdiff(which((starts > 1e-8 & params$start_at > 0) |
                                         (stops < 1 - 1e-8 & params$end_at < 1)), edge_i)) > 0)
          tags$p(style = "margin: 6px 0 0 0; color: #6b5a1e;",
            icon("triangle-exclamation"), paste0(
              " Less than you chose was left out of these contours, because their f0 starts after 0% or stops before 100%: ",
              paste0("Tone ", result$tone[late], " (", pct(starts[late]), " to ", pct(stops[late]), ")", collapse = ", "),
              ". This happens on a 0\u20131 time variable used as it is, such as time_prop. The real time variable, or token_t01",
              " from Normalise, runs from each token's first f0 to its last.")))
    }

    # Tones that share a numeral by the same method are outlined in mint: that
    # method does not tell them apart. An outline, so that it also shows on a
    # cell in the colour for two methods that disagree.
    # With word tones, the word-tone table compares whole word tones (a
    # joined numeral with a "?" is not compared), and the syllable table
    # compares the same syllable of each word tone: the second syllables of
    # T2T2 and T4T4 with the same numeral sound alike there. `pool`: the rows
    # compared with row i.
    shared_css <- "border: 1.5px solid #5fb39a; background: #dcefe7; border-radius: 6px; padding: 0 5px;"
    outlined <- function(vals, names, i, what = "Tone", plural = "numeral",
                         pool = seq_along(vals), where = "") {
      ok <- !grepl("?", vals, fixed = TRUE)
      twins <- setdiff(intersect(which(ok & vals == vals[i]), pool), i)
      if (!ok[i] || length(twins) == 0) return(vals[i])
      tags$span(class = "chao-shared", style = shared_css,
                title = paste0(what, if (length(twins) > 1) "s", " ",
                               paste(names[twins], collapse = ", "),
                               if (length(twins) == 1) " has" else " have",
                               " the same ", plural, where, " by this method."),
                vals[i])
    }
    numeral <- function(col, i)
      if (wmode) outlined(result[[col]], result$word_tone, i, "Word tone",
                          pool = which(result$syllable == result$syllable[i]),
                          where = paste0(" at syllable ", result$syllable[i]))
      else outlined(result[[col]], result$tone, i)

    # Word tones: the numerals that two or more of them share at the same
    # syllable, by each method. One row per syllable and numeral, with the
    # word tones that have it by each method (fewer than two: none). Syllables
    # of the same tone share a numeral as a rule; where the tones differ,
    # the two may merge at that syllable, as in tone sandhi. The table names
    # the word tones, so that the reader tells the cases apart: the labels
    # do not say each syllable's own tone in a form the app can read.
    syl_shared <- if (wmode) {
      ok <- function(v) !is.na(v) & nzchar(v)
      cand <- unique(rbind(
        data.frame(syllable = result$syllable, numeral = result$refline)[ok(result$refline), ],
        data.frame(syllable = result$syllable, numeral = result$interval)[ok(result$interval), ]))
      who <- function(col, k, n) {
        w <- result$word_tone[result$syllable == k & ok(result[[col]]) & result[[col]] == n]
        if (length(w) >= 2) w else character(0)
      }
      rows <- lapply(seq_len(nrow(cand)), function(j) {
        k <- cand$syllable[j]; n <- cand$numeral[j]
        list(syllable = k, numeral = n, ref = who("refline", k, n), int = who("interval", k, n))
      })
      rows <- Filter(function(r) length(r$ref) || length(r$int), rows)
      if (length(rows)) {
        size <- vapply(rows, function(r) max(length(r$ref), length(r$int)), 0)
        syl  <- vapply(rows, function(r) as.numeric(r$syllable), 0)
        rows[order(syl, -size)]
      }
    }
    twin <- if (wmode)
      c(words$refline[duplicated(words$refline) & !grepl("?", words$refline, fixed = TRUE)],
        words$interval[duplicated(words$interval) & !grepl("?", words$interval, fixed = TRUE)],
        vapply(syl_shared, function(r) r$numeral, ""))
    else c(result$refline[duplicated(result$refline)], result$interval[duplicated(result$interval)])

    shared_table <- if (length(syl_shared)) {
      wth <- function(css, ...) tags$th(style = paste0(th_style, " ", css), ...)
      who_td <- function(w, bg) tags$td(
        style = paste0(td_style, " text-align: left; background-color: ", bg, ";",
                       if (!length(w)) " color: #bbb;"),
        if (length(w)) paste(w, collapse = ", ") else "\u2013")
      tags$div(style = "margin: 6px 0 12px 0;",
        tags$strong("Shared at each syllable:"),
        tags$p(style = "font-size: 0.8rem; color: #888; margin: 2px 0 4px 0;",
          paste("The numerals that two or more word tones share at the same syllable, outlined in",
                "the table below. Syllables of the same tone share a numeral as a rule. Where the",
                "tones differ, they may merge at that syllable, as in tone sandhi.")),
        tags$table(style = "border-collapse: collapse; font-size: 0.84rem;",
          tags$thead(tags$tr(
            wth("", "Syllable"),
            wth("border-right: 1px solid #ddd;", "Numeral"),
            wth("background-color: #f0f7ff; text-align: left;", "Reference-line"),
            wth("background-color: #fff8f0; text-align: left;", "Interval"))),
          tags$tbody(lapply(syl_shared, function(r) tags$tr(
            tags$td(style = td_style, r$syllable),
            tags$td(style = paste0(td_style_bold, " border-right: 1px solid #ddd;"), r$numeral),
            who_td(r$ref, "#f8fbff"),
            who_td(r$int, "#fffcf8"))))))
    }

    # The word tones: their syllables' numerals joined in order
    word_table <- if (wmode) {
      wth <- function(css, ...) tags$th(style = paste0(th_style, " ", css), ...)
      tags$div(style = "margin: 6px 0 12px 0;",
        tags$strong("Word tones:"),
        tags$p(style = "font-size: 0.8rem; color: #888; margin: 2px 0 4px 0;",
          paste0("The numerals of each word tone's syllables, joined in order. The table below gives",
                 " each syllable.",
                 if (any(nzchar(words$missing))) " A ? marks a syllable with too little f0 for a numeral.")),
        tags$table(style = "border-collapse: collapse; font-size: 0.84rem;",
          tags$thead(tags$tr(
            wth("border-right: 1px solid #ddd; text-align: left;", "Word tone"),
            wth("background-color: #f0f7ff;", "Reference-line"),
            wth("background-color: #f0f7ff; border-right: 1px solid #ddd;", "Letters"),
            wth("background-color: #fff8f0;", "Interval"),
            wth("background-color: #fff8f0;", "Letters"))),
          tags$tbody(lapply(seq_len(nrow(words)), function(i) {
            differ <- words$refline[i] != words$interval[i]
            tags$tr(
              tags$td(style = paste0(td_style, " text-align: left; font-weight: bold; border-right: 1px solid #ddd;"),
                      words$word[i]),
              tags$td(style = paste0(td_style_bold, " background-color: #f8fbff; white-space: nowrap; ",
                                     if (differ) "background-color: #e8f0fe;"),
                      outlined(words$refline, words$word, i, "Word tone", "numerals")),
              tags$td(class = "tone-letters", style = paste0(td_style_letters,
                      " background-color: #f8fbff; white-space: nowrap; border-right: 1px solid #ddd; ",
                      if (differ) "background-color: #e8f0fe;"), words$ref_letters[i]),
              tags$td(style = paste0(td_style_bold, " background-color: #fffcf8; white-space: nowrap; ",
                                     if (differ) "background-color: #fff3cd;"),
                      outlined(words$interval, words$word, i, "Word tone", "numerals")),
              tags$td(class = "tone-letters", style = paste0(td_style_letters,
                      " background-color: #fffcf8; white-space: nowrap; ",
                      if (differ) "background-color: #fff3cd;"), words$int_letters[i]))
          }))))
    }

    body_rows <- lapply(seq_len(nrow(result)), function(i) {
      miss <- i %in% edge_i
      # Highlight where the two methods disagree
      any_disagree <- result$refline[i] != result$interval[i]
      hl_ref <- if (any_disagree) "background-color: #e8f0fe;" else ""
      hl_int <- if (any_disagree) "background-color: #fff3cd;" else ""

      dagger <- if (miss) tags$span(style = "color:#b07d00; margin-left:2px;",
                                    title = if (trimmed) "Its contour does not cover the part read; see the note below the table."
                                            else "Its contour does not reach 0 or 1 on the time axis; see the note below the table.",
                                    "\u2020")
      first_cells <- if (wmode) {
        same <- which(result$word_tone == result$word_tone[i])
        c(if (i == same[1]) list(tags$td(
            style = paste0(td_style, " font-weight: bold; border-bottom: 1px solid #eee;"),
            rowspan = length(same), result$word_tone[i])),
          list(tags$td(style = paste0(td_style, " border-right: 1px solid #ddd;"),
                       title = result$tone[i], result$syllable[i], dagger)))
      } else list(
        tags$td(style = paste0(td_style, " font-weight: bold; border-right: 1px solid #ddd;"), result$tone[i],
                dagger))
      cells <- c(first_cells, list(
        tags$td(style = paste0(td_style_mono, " background-color: #f8fbff;"), HTML(result$ref_scaled_values[i])),
        tags$td(style = paste0(td_style_bold, " background-color: #f8fbff; ", hl_ref), numeral("refline", i)),
        tags$td(class = "tone-letters", style = paste0(td_style_letters, " background-color: #f8fbff; border-right: 1px solid #ddd; ", hl_ref), result$ref_letters[i]),
        tags$td(style = paste0(td_style_mono, " background-color: #fffcf8;"), HTML(result$int_scaled_values[i])),
        tags$td(style = paste0(td_style_bold, " background-color: #fffcf8; ", hl_int), numeral("interval", i)),
        tags$td(class = "tone-letters", style = paste0(td_style_letters, " background-color: #fffcf8; border-right: 1px solid #ddd; ", hl_int), result$int_letters[i])
      ))

      turn_txt <- if (result$turn_kind[i] == "none") "none"
                  else sprintf("%s %.2f", result$turn_kind[i], result$turn_size[i])
      turn_css <- if (isTRUE(result$turn_near[i])) " color: #d9534f; font-weight: bold;"
                  else if (result$turn_kind[i] == "none") " color: #999;" else ""
      timing_txt <- if (is.na(result$timing[i])) "\u2013"
                    else sprintf("%s %.2f", result$timing[i], result$progress[i])
      timing_css <- if (isTRUE(result$timing_near[i])) " color: #d9534f; font-weight: bold;"
                    else if (is.na(result$timing[i])) " color: #999;" else ""
      cells <- c(cells, list(
        tags$td(style = td_style, result$contour_shape[i]),
        tags$td(style = paste0(td_style, turn_css), turn_txt),
        tags$td(style = paste0(td_style, timing_css), timing_txt)
      ))

      do.call(tags$tr, cells)
    })

    tagList(
      tags$div(
        style = "background-color: #fff8e1; border-left: 4px solid #ffc107; padding: 10px 14px; margin-bottom: 12px; border-radius: 4px; font-size: 0.88rem;",
        tags$strong("Conversion parameters:"),
        tags$ul(style = "margin-bottom: 8px; padding-left: 18px;",
          tags$li(paste0("Source: ", src_label)),
          if (!is.null(lz_note)) tags$li(lz_note),
          if (wmode) tags$li(paste0(
            "Word tones: the Tone labels", if (!is.null(params$word_col)) paste0(" (", params$word_col, ")"),
            " give each syllable's place in its word, such as ", result$tone[1],
            ", so each syllable is read on its own and the numerals of a word tone's syllables are joined.")),
          tags$li(paste0("Part of each contour read: ", part_txt, if (!trimmed) " (all of it)")),
          tags$li(HTML(paste0("f0 range (lowest and highest points of ", if (trimmed) "this part" else "the contours", "): ", round(params$f0_min, 2), " \u2013 ", round(params$f0_max, 2),
                              f0_unit,
                              " &nbsp;(\u0394 = ", round(params$f0_max - params$f0_min, 2), ")"))),
          tags$li(paste0("Turning points searched from ", pct(params$turn_margin), " to ",
                         pct(1 - params$turn_margin), " of the part read")),
          tags$li(paste0("Turning-point threshold: ", params$turn_threshold,
                         " Chao units (reference-line scale)"))
        ),
        tags$strong("Chao tone numeral comparison:"),
        tags$p(style = "font-size: 0.8rem; color: #888; margin: 4px 0 6px 0;",
          HTML(paste0("<span style='color:#d9534f;font-weight:bold;'>Red</span>: a value within \u00b1",
                      params$boundary_tol, " of a digit boundary (1.5, 2.5, 3.5, 4.5 on the reference-line scale; ",
                      "1\u20134 on the interval scale), a dip or peak within \u00b1", params$boundary_tol,
                      " of the turning-point threshold that would change the numeral, or a timing whose value at 50% is within \u00b1",
                      params$boundary_tol, " of a cut-off."))),
        # A key for the cell colours, only for those in the table
        if (any(result$refline != result$interval)) {
          swatch <- function(col) tags$span(style = paste0(
            "display: inline-block; width: 1.5em; height: 0.95em; vertical-align: -0.1em; border: 1px solid #ddd; background: ", col, ";"))
          tags$p(style = "font-size: 0.8rem; color: #888; margin: 0 0 4px 0;",
                 swatch("#e8f0fe"), swatch("#fff3cd"), " the two methods give this tone different numerals.")
        },
        if (length(twin) > 0)
          tags$p(style = "font-size: 0.8rem; color: #888; margin: 0 0 6px 0;",
                 tags$span(style = paste(shared_css, "font-family: monospace; font-weight: bold; color: #555;"), twin[1]),
                 if (wmode) paste(" outlined: two or more word tones have the same numerals by this method,",
                                  "or in the syllable table, the same numeral at that syllable. The numerals",
                                  "alone do not tell them apart, but for a rise or fall, Timing may.")
                 else paste(" outlined: two or more tones have the same numeral by this method. The numeral alone",
                            "does not tell them apart, but for a rise or fall, Timing may.")),
        word_table,
        shared_table,
        if (wmode) tags$strong("Each syllable:"),
        tags$table(
          style = "margin-top: 4px; border-collapse: collapse; font-size: 0.84rem; width: 100%;",
          tags$thead(header_row1, header_row2),
          tags$tbody(body_rows)
        ),
        whole_note,
        turn_note,
        drop_note,
        edge_note,
        # Under the table and its notes, the table's download
        tags$div(style = "margin-top: 10px;",
          downloadButton("sum_download_csv", "Download table (CSV)"))
      )
    )
  })

  # --- Plots (panels: reference-line and interval) ---
  # The data behind the figure; the figure itself is drawn by plot_chao_panels()
  # (ui/summarise_plot.R) on whichever device is open, the app's or the PNG's.
  sum_plot_data <- reactive({
    req(sum_norm_contours())
    req(sum_result())

    pdat <- sum_norm_contours()
    result <- sum_result()
    params <- sum_params()
    # The whole contour: its levels, drawn by plot_whole_levels()
    if (identical(params$reading, "whole"))
      return(list(whole = TRUE, pdat = pdat, lv = result, read = c(params$start_at, params$end_at),
                  unit = params$unit))

    # Sampled points (onset, any turning point, offset) on both scales.
    # `shown` is FALSE for a turning point left out of that scale's numeral.
    ref_point_rows <- list()
    int_point_rows <- list()
    for (i in seq_len(nrow(result))) {
      for (j in seq_len(result$n_samples[i])) {
        t_col <- paste0("t", j)
        if (t_col %in% names(result) && !is.na(result[[t_col]][i])) {
          # Reference-line points
          ref_point_rows[[length(ref_point_rows) + 1]] <- data.frame(
            time = result[[t_col]][i],
            chao_val = result[[paste0("v", j)]][i],
            chao_digit = as.character(result[[paste0("r", j)]][i]),
            tone = result$tone[i],
            shown = !(j == 2 && result$ref_drop[i]),
            stringsAsFactors = FALSE
          )
          # Interval points
          int_point_rows[[length(int_point_rows) + 1]] <- data.frame(
            time = result[[t_col]][i],
            chao_val = result[[paste0("iv", j)]][i],
            chao_digit = as.character(result[[paste0("ic", j)]][i]),
            tone = result$tone[i],
            shown = !(j == 2 && result$int_drop[i]),
            stringsAsFactors = FALSE
          )
        }
      }
    }
    # Word tones: the plot shows each word tone's syllables in sequence, for
    # the word tones picked above it (at first up to sum_word_max of them)
    words <- params$words
    list(pdat = pdat,
         ref_point_df = do.call(rbind, ref_point_rows),
         int_point_df = do.call(rbind, int_point_rows),
         tol = if (is.null(params$boundary_tol)) 0.1 else params$boundary_tol,
         read = c(params$start_at, params$end_at),
         words = if (is.data.frame(words) && nrow(words) > 0)
           list(parts = if (is.data.frame(params$word_parts)) params$word_parts
                        else split_word_tones(pdat$tone),
                joined = words, show = sum_word_show(), cols = sum_word_cols()))
  })

  # Word tones in the plot: all of them up to sum_word_max, else at first
  # the first sum_word_max, in the tables' order. Many word tones in one
  # panel (16 or more for disyllables of four tones) would hide each other.
  # The tables list them all. An empty pick shows the first ones again.
  # At most sum_word_cap at a time, the number of colours in the plot's
  # palette (.chao_style$tones), so that each word tone shown has a colour
  # of its own; past it the colours come too close to tell apart.
  # sum_word_sel: the word tones picked, set at each Run (the user's picks
  # kept, or the first ones) and then by the menu. sum_word_auto: the first
  # ones the app picked at the last Run, NULL when the picks are the user's,
  # so that a new Run tells them apart.
  sum_word_max <- 8
  sum_word_cap <- length(.chao_style$tones)
  sum_word_sel  <- reactiveVal(NULL)
  sum_word_auto <- reactiveVal(NULL)
  observeEvent(input$sum_plot_words, sum_word_sel(input$sum_plot_words),
               ignoreNULL = FALSE, ignoreInit = TRUE)
  sum_word_show <- function() {
    all <- sum_params()$words$word
    if (sum_by_first()) {
      combos <- sum_word_combos()
      return(intersect(all, combos$tone[combos$first == sum_first_pick()]))
    }
    pick <- utils::head(intersect(sum_word_sel(), all), sum_word_cap)
    if (length(pick)) pick else utils::head(all, sum_word_max)
  }
  # One first tone at a time: with word tones of two or more syllables
  # (tone_combos(), global.R), the plot can show the word tones that start
  # with one first-syllable tone, each in the colour of its last syllable's
  # tone (combo_tone_cols()), the same colour for every first tone and in
  # the other tabs. sum_word_combos(): the split, or NULL. sum_by_first():
  # that view is on. sum_first_pick(): its first tone, the first one until
  # one is picked. sum_word_cols(): the colours of the word tones shown,
  # NULL for the plot's own.
  sum_word_combos <- function() {
    w <- sum_params()$words$word
    if (length(w) < 2) NULL else tone_combos(w)
  }
  # The radio's pick, kept here: a reactiveVal changes only with the radio,
  # so its first value ("pick", as it is drawn) does not draw the menu again
  # and drop picks made meanwhile
  sum_plot_by <- reactiveVal("pick")
  observeEvent(input$sum_plot_by, sum_plot_by(input$sum_plot_by))
  sum_by_first <- function() identical(sum_plot_by(), "first") && !is.null(sum_word_combos())
  sum_first_pick <- function() {
    fl <- attr(sum_word_combos(), "first_levels")
    f  <- input$sum_plot_first
    if (is.null(f) || !f %in% fl) fl[1] else f
  }
  sum_word_cols <- function() {
    if (!sum_by_first()) return(NULL)
    combos <- sum_word_combos(); show <- sum_word_show()
    stats::setNames(unname(combo_tone_cols(attr(combos, "last_levels"))[
      combos$last[match(show, combos$tone)]]), show)
  }
  output$sum_word_pick <- renderUI({
    p <- sum_params()
    req(is.data.frame(p$words), nrow(p$words) > 1)
    all <- p$words$word
    combos <- sum_word_combos()
    first  <- sum_by_first()
    # Kept from the last result where the same word tones are there
    sel <- isolate(sum_word_show())
    tags$div(style = "margin: 10px 0 4px;",
      if (!is.null(combos))
        radioButtons("sum_plot_by", NULL, inline = TRUE,
                     choices = c("Word tones picked here" = "pick", "One first tone at a time" = "first"),
                     selected = if (first) "first" else "pick"),
      if (first) {
        fl <- attr(combos, "first_levels")
        tagList(
          selectInput("sum_plot_first", NULL, choices = stats::setNames(fl, combo_panel_label(fl)),
                      selected = isolate(sum_first_pick()), width = "240px"),
          tags$div(style = "color: #888; font-size: 0.78rem; margin-top: -8px;",
                   sprintf(paste("The word tones that start with this tone, each in the colour of",
                                 "the tone of its %s, the same colour for every first tone. The",
                                 "tables list them all."), combo_last_word(combos))))
      } else tagList(
        selectizeInput("sum_plot_words", "Word tones in the plot", choices = all, selected = sel,
                       multiple = TRUE, width = "100%",
                       options = list(plugins = list("remove_button"), maxItems = sum_word_cap)),
        uiOutput("sum_word_pick_note")))
  })
  # The note under the menu follows the word tones shown, with no redraw of
  # the menu itself
  output$sum_word_pick_note <- renderUI({
    all <- sum_params()$words$word
    req(length(all) > sum_word_max, !sum_by_first())
    first <- identical(sum_word_show(), utils::head(all, sum_word_max))
    tags$div(style = "color: #888; font-size: 0.78rem; margin-top: -8px;",
             sprintf("%s %s The tables list them all.",
                     if (first) sprintf("The plot shows the first %d of the %d word tones.",
                                        sum_word_max, length(all))
                     else sprintf("The plot shows the word tones picked here, of %d in all.",
                                  length(all)),
                     if (length(all) > sum_word_cap)
                       sprintf(paste("Pick up to %d to compare here, so that each has a colour",
                                     "of its own."), sum_word_cap)
                     else "Pick the ones to compare here."))
  })

  # Word tones draw a row of panels per scale, one panel per syllable
  sum_word_mode <- function() {
    p <- sum_params()
    is.data.frame(p$words) && nrow(p$words) > 0
  }

  # Build after grid.newpage() so thematic has resolved the app font first.
  # Chinese tone names need a CJK font (label_family(), global.R).
  draw_sum_plot <- function(base_family = "") {
    d <- sum_plot_data()
    if (isTRUE(d$whole)) {
      fam <- label_family(as.character(d$lv$tone))
      if (!nzchar(fam)) fam <- base_family
      grid::grid.newpage()
      print(plot_whole_levels(d$pdat, d$lv, read = d$read, base_family = fam, unit = d$unit),
            newpage = FALSE)
      return(invisible())
    }
    # Every name the figure draws: the tones with a contour, and in word mode
    # the word tones of the legend and the Word column, one with no contour
    # included
    fam <- label_family(d$pdat$tone, d$words$joined$word)
    if (!nzchar(fam)) fam <- base_family
    grid::grid.newpage()
    grid::grid.draw(plot_chao_panels(d$pdat, d$ref_point_df, d$int_point_df, d$tol,
                                     base_family = fam, read = d$read, words = d$words))
  }

  # The whole contour: a row of panels per four tones
  sum_whole_rows <- function() {
    p <- sum_params()
    if (identical(p$reading, "whole") && is.data.frame(sum_result()))
      ceiling(nrow(sum_result()) / 4)
  }
  output$summarise_plot <- renderPlot({
    draw_sum_plot()
  }, height = function() {
    if (is.null(sum_norm_contours())) 1
    else if (!is.null(r <- sum_whole_rows())) 90 + 250 * r
    else if (sum_word_mode()) 800 else 440
  })

  # Under the plot, its download
  output$sum_plot_download <- renderUI({
    req(sum_norm_contours())
    tags$div(style = "margin: 6px 0 12px;", downloadButton("sum_download_plot", "Download plot"))
  })

  # --- Download handlers ---
  output$sum_download_csv <- downloadHandler(
    filename = function() paste0(input$sum_filename, ".csv"),
    content = function(file) {
      req(sum_result())
      # Export clean columns only
      result <- sum_result()
      # The whole contour: one row per level, with its tone's levels and times
      if (identical(sum_params()$reading, "whole")) {
        p <- sum_params()
        digits <- function(x) as.integer(strsplit(x, " ", fixed = TRUE)[[1]])
        export <- do.call(rbind, lapply(seq_len(nrow(result)), function(i) {
          k <- length(result$ref_continuous[[i]])
          data.frame(Tone = result$tone[i], `Levels, reference line` = result$refline[i],
                     `Levels, interval` = result$interval[i], `Times (%)` = result$times[i],
                     Level = seq_len(k),
                     `Start (%)` = round(100 * result$t_start[[i]], 2),
                     `End (%)` = round(100 * result$t_end[[i]], 2),
                     `Ref Scaled [1,5]` = round(result$ref_continuous[[i]], 3),
                     `Ref Level` = digits(result$refline[i]),
                     `Int Scaled (0,5]` = round(result$int_continuous[[i]], 3),
                     `Int Level` = digits(result$interval[i]),
                     `Points read` = result$n_points[i],
                     `Points left out` = result$capped[i],
                     check.names = FALSE, stringsAsFactors = FALSE)
        }))
        export$Threshold <- p$turn_threshold
        export$`Most points per contour` <- p$max_points
        export$`Turn search margin (%)` <- round(100 * p$turn_margin, 2)
        # Where each tone's parts meet, and so what the margin is a share of
        sb <- attr(result, "segment_bounds")
        b_txt <- vapply(as.character(export$Tone), function(tn) {
          i <- match(tn, names(sb))
          if (is.na(i)) "" else paste(round(100 * sb[[i]], 2), collapse = ", ")
        }, "", USE.NAMES = FALSE)
        u <- if (is.null(p$unit)) "syllable" else p$unit
        export[[paste0("Turn margin of the", " ", u, " at each end")]] <-
          as.character(export$Tone) %in% names(sb)
        export[[paste0(toupper(substr(u, 1, 1)), substring(u, 2), " boundaries (%)")]] <- b_txt
        export$`Read from (%)` <- round(100 * p$start_at, 2)
        export$`Read to (%)` <- round(100 * p$end_at, 2)
        write.csv(export, file, row.names = FALSE)
        showNotification(paste("Data saved as", paste0(input$sum_filename, ".csv")),
                         type = "message", duration = 4)
        return(invisible())
      }
      # Strip HTML from scaled values for CSV export
      clean_ref_scaled <- gsub("<[^>]+>", "", result$ref_scaled_values)
      clean_int_scaled <- gsub("<[^>]+>", "", result$int_scaled_values)
      export <- data.frame(
        Tone = result$tone,
        `Ref Scaled [1,5]` = clean_ref_scaled,
        `Ref Numeral` = result$refline,
        `Ref Letters` = result$ref_letters,
        `Int Scaled (0,5]` = clean_int_scaled,
        `Int Numeral` = result$interval,
        `Int Letters` = result$int_letters,
        check.names = FALSE, stringsAsFactors = FALSE
      )
      # Word tones: each syllable's word tone and place, and the word tone's
      # joined numerals, after the Tone
      words <- sum_params()$words
      if (is.data.frame(words) && nrow(words) > 0 && "word_tone" %in% names(result)) {
        w <- match(result$word_tone, words$word)
        export <- data.frame(export[1], `Word tone` = result$word_tone, Syllable = result$syllable,
                             `Word Ref Numeral` = words$refline[w], `Word Int Numeral` = words$interval[w],
                             export[-1], check.names = FALSE, stringsAsFactors = FALSE)
      }
      export$Shape <- result$contour_shape
      export$`Shape based on` <- if (sum_params()$shape_from == "interval") "Int Numeral" else "Ref Numeral"
      export$`Dip/peak` <- result$turn_kind
      export$`Dip/peak size (Chao units)` <- round(result$turn_size, 3)
      export$`Movement (Chao units)` <- round(result$move, 3)
      export$`Share done at 50%` <- round(result$progress, 3)
      export$Timing <- result$timing
      export$`Turning-point threshold` <- sum_params()$turn_threshold
      export$`Turning-point search margin (%)` <- round(100 * sum_params()$turn_margin, 2)
      export$`Read from (%)` <- round(100 * sum_params()$start_at, 2)
      export$`Read to (%)` <- round(100 * sum_params()$end_at, 2)
      write.csv(export, file, row.names = FALSE)
      showNotification(paste("Data saved as", paste0(input$sum_filename, ".csv")),
                       type = "message", duration = 4)
    }
  )

  output$sum_download_plot <- downloadHandler(
    filename = function() paste0(input$sum_filename, ".png"),
    content = function(file) {
      req(sum_norm_contours())
      # ragg + the bundled Open Sans (as in the app); plain png() otherwise.
      # Word tones: two rows of panels, so taller.
      h <- if (!is.null(r <- sum_whole_rows())) 1.2 + 3.2 * r else if (sum_word_mode()) 9 else 5
      fam <- ""
      if (requireNamespace("ragg", quietly = TRUE) &&
          requireNamespace("systemfonts", quietly = TRUE)) {
        fam <- tryCatch({
          if (!"Open Sans" %in% systemfonts::registry_fonts()$family) {
            systemfonts::register_font("Open Sans",
              plain = "open-sans/regular.ttf", bold = "open-sans/bold.ttf",
              italic = "open-sans/italic.ttf", bolditalic = "open-sans/bolditalic.ttf")
          }
          "Open Sans"
        }, error = function(e) "")
        ragg::agg_png(file, width = 12, height = h, units = "in", res = 300)
      } else {
        png(file, width = 12, height = h, units = "in", res = 300)
      }
      on.exit(grDevices::dev.off(), add = TRUE)
      draw_sum_plot(base_family = fam)
      showNotification(paste("Plot saved as", paste0(input$sum_filename, ".png")),
                       type = "message", duration = 4)
    }
  )

  # --- Show R code toggle ---
  sum_code_visible <- reactiveVal(FALSE)

  observeEvent(input$sum_show_code, {
    sum_code_visible(!sum_code_visible())
  })

  output$summarise_r_code <- renderUI({
    req(sum_code_visible())
    req(sum_params())

    params <- sum_params()
    src    <- params$source

    # dat: the uploaded file, read and prepared as the Start page does
    # (read_data_code(), global.R), so it has the rows the app used.
    ds_name <- if (!is.null(input$dataset_name) && nzchar(input$dataset_name))
                 paste0(input$dataset_name, ".csv")
               else "your_data.csv"
    code_read <- paste0(paste(read_data_code(ds_name, start = if (is.null(start_settings)) NULL
                                                             else start_settings()),
                              collapse = "\n"), "\n\n")

    # Step 0 builds pred, the per-tone contours, from dat. Raw and curated f0:
    # the LZ step. Normalised f0: the mean contours of the chosen column.
    # Model predictions: a pointer to that tab's fit.
    lz <- params$lz
    mc <- params$cols
    dq <- function(x) deparse(x)
    # Word tones from the data's own means: the labels trimmed and a blank one
    # NA first, as the app does (trim_word_labels(), global.R)
    wmode <- is.data.frame(params$words) && nrow(params$words) > 0
    lab_col <- params$label_col
    whole_on <- identical(params$reading, "whole")
    trim_on <- if (whole_on) params$trim_col
               else if (wmode && (!is.null(lz) || !is.null(mc)) && !is.null(lab_col)) lab_col
    code_trim <- if (!is.null(trim_on)) paste0(
      '# Word tones: the Tone labels without spaces around them, and a blank one as NA\n',
      'dat[[', dq(trim_on), ']] <- trimws(as.character(dat[[', dq(trim_on), ']]))\n',
      'dat[[', dq(trim_on), ']][dat[[', dq(trim_on), ']] %in% ""] <- NA\n\n') else ""
    curate_note <- paste0(
      '# Curated data: apply the Curate tab\'s relabels and exclusions to dat here,\n',
      '# or read its "Curated CSV (analysis-ready)" download in place of the file\n',
      '# above (it has them, and the Start-page steps)\n')
    code_lz <- if (!is.null(lz)) {
      spk <- if (is.na(lz$speaker)) ".speaker" else lz$speaker
      paste0(
        if (identical(src, "curated")) curate_note else "",
        '# Step 0: Convert each speaker\'s f0 to LZ (log z-score, Zhu 1999), so that\n',
        '# higher and lower voices are averaged on a common scale, then take the\n',
        '# per-tone mean contours\n',
        code_trim,
        if (is.na(lz$speaker)) 'dat$.speaker <- "all"   # no speaker variable: one speaker\n' else "",
        'dat <- normalise_f0(dat, f0 = ', dq(lz$f0), ', speaker = ', dq(spk), ',\n',
        '                    tone = ', dq(lz$tone), ', method = "lz")\n',
        'pred <- compute_mean_contour(dat, token = ', dq(lz$token), ', f0 = "f0_lz",\n',
        '                             time = ', dq(lz$time), ', tone = ', dq(lz$tone), ')\n',
        '\n')
    } else if (!is.null(mc)) {
      paste0(
        if (identical(src, "curated_norm")) paste0(curate_note,
          '# Step 0: Normalise dat as the Normalise tab does with data source Curated\n',
          '# data (its settings are in that tab), then take the per-tone mean contours\n',
          '# of ', mc$f0, '\n')
        else paste0(
          '# Step 0: Normalise dat as the Normalise tab does (its settings are in that\n',
          '# tab), then take the per-tone mean contours of ', mc$f0, '\n'),
        code_trim,
        'pred <- compute_mean_contour(dat, token = ', dq(mc$token), ', f0 = ', dq(mc$f0), ',\n',
        '                             time = ', dq(mc$time), ', tone = ', dq(mc$tone), ')\n',
        '\n')
    } else {
      fit_fun <- if (identical(src, "gamm")) "gamm" else "gca"
      paste0(
        '# Step 0: pred is the ', toupper(fit_fun), ' tab\'s predicted contours, with columns\n',
        '# time (0-1), f0_predicted and tone. Fit the model to dat as that tab\'s R code\n',
        '# does. For a model fit with shinytone::fit_', fit_fun, '():\n',
        '# pred <- shinytone::predict_', fit_fun, '(fit, n = ',
        if (fit_fun == "gamm") 200 else 100, ')\n\n')
    }

    # A fit's curves cut to where each tone's fitted rows are, with f0 at the
    # two ends interpolated (cut_fit_coverage(), global.R). `rescale`: each
    # curve then put on 0-1 of its own (span_labels_t01()).
    code_cut_rows <- function(rescale) paste0(
      'cov <- attr(pred, "time_coverage")\n',
      'pred <- do.call(rbind, lapply(seq_len(nrow(cov)), function(k) {\n',
      '  td <- pred[as.character(pred$tone) == as.character(cov$tone[k]) &\n',
      '               is.finite(pred$time) & is.finite(pred$f0_predicted), ]\n',
      '  a <- cov$t_first[k]; b <- cov$t_last[k]\n',
      '  if (nrow(td) < 2 || !is.finite(a) || !is.finite(b) || b <= a) return(NULL)\n',
      '  t <- sort(unique(c(a, td$time[td$time > a & td$time < b], b)))\n',
      '  data.frame(tone = as.character(cov$tone[k]), time = ',
      if (rescale) '(t - a) / (b - a)' else 't', ',\n',
      '             f0_predicted = approx(td$time, td$f0_predicted, xout = t, ties = mean)$y)\n',
      '}))\n')
    # Numerals from a fit of whole words with a label per syllable: each
    # label's curve where its rows are, on 0-1 of its own
    code_spans <- if (isTRUE(params$spans) && !whole_on) paste0(
      '# Whole words as tokens with a label per syllable (T1T4_1, T1T4_2). Each\n',
      '# label\'s curve is kept only where its rows are (the fit\'s time_coverage), with\n',
      '# f0 at its two ends interpolated, and put on 0-1 of its own, so that each label\n',
      '# is read as one syllable. Past its rows the curve is extrapolated.\n',
      code_cut_rows(TRUE),
      'pred <- pred[grepl("_[0-9]+$", trimws(pred$tone)), ]\n\n') else ""

    # Start at and End at: cut the contours and put the part left on 0-1, so
    # that the steps below read it as they would a whole contour.
    code_read_part <- if (params$start_at > 0 || params$end_at < 1) paste0(
      '# Keep the part of each contour from ', pct(params$start_at), ' to ', pct(params$end_at),
      ', with the f0 at its two ends\n',
      '# interpolated. Time then runs from 0 to 1 over this part, so the times below\n',
      '# (0, 0.5, 1) are its start, middle and end.\n',
      'start_at <- ', params$start_at, '; end_at <- ', params$end_at, '\n',
      'pred <- do.call(rbind, lapply(unique(pred$tone), function(tone_val) {\n',
      '  td <- pred[pred$tone == tone_val & !is.na(pred$f0_predicted) & !is.na(pred$time), ]\n',
      '  if (nrow(td) < 2) return(NULL)\n',
      '  for (cut in c(start_at, end_at))   # a time that is the cut but for rounding\n',
      '    td$time[abs(td$time - cut) < 1e-8] <- cut\n',
      '  ends  <- c(start_at, end_at)\n',
      '  ends  <- ends[ends >= min(td$time) & ends <= max(td$time)]\n',
      '  inner <- td$time > start_at & td$time < end_at\n',
      '  if (length(ends) + sum(inner) < 2) return(NULL)   # not in this part\n',
      '  data.frame(\n',
      '    tone = tone_val,\n',
      '    time = (c(ends, td$time[inner]) - start_at) / (end_at - start_at),\n',
      '    f0_predicted = c(approx(td$time, td$f0_predicted, xout = ends)$y,\n',
      '                     td$f0_predicted[inner]))\n',
      '}))\n\n')

    # Word tones: the tones with a contour (before any part is cut) and every
    # label in the data, and a last step that joins the numerals of each word
    # tone's syllables, so that a syllable with no contour is "?", as in the app
    fit_src <- src %in% c("gca", "gamm")
    code_word_tones <- if (wmode) paste0(
      if (fit_src) paste0(
        '# Word tones: only the curves of word-tone labels (a blank label has none)\n',
        'pred <- pred[grepl("_[0-9]+$", trimws(as.character(pred$tone))), ]\n'),
      '# The tones with a contour (before any part of them is cut), and every label\n',
      if (fit_src) '# in the data the fit used (as the app reads them), for Step 6\n'
      else '# in the data, for Step 6\n',
      'pred_tones <- unique(as.character(pred$tone))\n',
      if (fit_src && length(params$fit_labels))
        paste0('labels <- unique(c(pred_tones,\n',
               paste0('  ', deparse(params$fit_labels, width.cutoff = 70), collapse = '\n'), '))\n')
      else paste0('labels <- unique(c(pred_tones',
                  if (!is.null(lab_col)) paste0(', as.character(dat[[', dq(lab_col), ']])') else "",
                  '))\n'),
      'labels <- labels[!is.na(labels) & grepl("_[0-9]+$", trimws(labels))]\n\n')
    code_words <- if (wmode) paste0(
      '\n# Step 6: Word tones. Each Tone label is a word tone and the syllable\'s place\n',
      '# in the word (T1T4_2), so join the numerals of each word tone\'s syllables in\n',
      '# order (55-51). A syllable with no numeral, or no contour, is "?".\n',
      '# (each label split without spaces around it, its numerals looked up as it is)\n',
      'word  <- sub("_[0-9]+$", "", trimws(labels))\n',
      'place <- as.integer(sub("^.*_", "", trimws(labels)))\n',
      'word_summary <- do.call(rbind, lapply(shinytone::sort_tones(unique(word)), function(w) {\n',
      '  lab <- labels[word == w][match(seq_len(max(place[word == w])), place[word == w])]\n',
      '  join <- function(x) {\n',
      '    v <- x[match(lab, chao_summary$tone)]\n',
      '    paste(ifelse(is.na(v), "?", v), collapse = "-")\n',
      '  }\n',
      '  data.frame(word_tone = w, refline = join(chao_summary$refline),\n',
      '             interval = join(chao_summary$interval))\n',
      '}))\n',
      'print(word_summary)\n',
      '\n# The numerals that two or more word tones share at the same syllable. Syllables\n',
      '# of the same tone share a numeral as a rule; where the tones differ, they may\n',
      '# merge at that syllable, as in tone sandhi.\n',
      'syl <- data.frame(word_tone = word, syllable = place,\n',
      '                  refline  = chao_summary$refline[match(labels, chao_summary$tone)],\n',
      '                  interval = chao_summary$interval[match(labels, chao_summary$tone)])\n',
      'for (m in c("refline", "interval")) {\n',
      '  d <- syl[!is.na(syl[[m]]), ]\n',
      '  g <- split(d$word_tone, list(d$syllable, d[[m]]), drop = TRUE, lex.order = TRUE)\n',
      '  g <- g[lengths(g) >= 2]\n',
      '  cat("\\nShared at each syllable (", m, "):\\n", sep = "")\n',
      '  if (!length(g)) cat("none\\n")\n',
      '  for (k in names(g))\n',
      '    cat("  syllable ", sub("[.].*$", "", k), ", ", sub("^[^.]*[.]", "", k), ": ",\n',
      '        paste(shinytone::sort_tones(g[[k]]), collapse = ", "), "\\n", sep = "")\n',
      '}\n')
    shape_col <- if (identical(params$shape_from, "refline")) "refline" else "interval"
    code_text <- if (whole_on) {
      # The whole contour: the fit's curves where its rows are (and a word
      # tone's syllables joined), then contour_to_levels()
      code_cut <- if (isTRUE(params$cut_fit)) paste0(
        '# Each curve only where the model\'s fitted rows are (the fit\'s time_coverage),\n',
        '# with f0 at its two ends interpolated. Past them the curve is extrapolated.\n',
        if (isTRUE(params$spans)) paste0(
          '# Whole words with a label per syllable (T1T4_1, T1T4_2). Each syllable\'s curve\n',
          '# is cut to its own rows, then named by its word tone (T1T4), so that the\n',
          '# syllables of each word follow each other on the axis as one contour.\n'),
        'time_axis <- attr(pred, "time_axis")\n',
        if (isTRUE(params$spans)) paste0(
          '# Only word-tone labels. Where two syllables of a word overlap, as on a time over\n',
          '# the whole word, each is cut at the middle of the overlap.\n',
          'cov <- attr(pred, "time_coverage")\n',
          'cov <- cov[grepl("_[0-9]+$", trimws(cov$tone)), ]\n',
          'word  <- sub("_[0-9]+$", "", trimws(cov$tone))\n',
          'place <- as.integer(sub("^.*_", "", trimws(cov$tone)))\n',
          'for (w in unique(word)) {\n',
          '  k <- which(word == w); k <- k[order(place[k])]\n',
          '  for (j in seq_len(length(k) - 1)) {\n',
          '    a <- k[j]; b <- k[j + 1]\n',
          '    if (isTRUE(cov$t_last[a] > cov$t_first[b]))\n',
          '      cov$t_last[a] <- cov$t_first[b] <- (cov$t_last[a] + cov$t_first[b]) / 2\n',
          '  }\n',
          '}\n',
          'attr(pred, "time_coverage") <- cov\n'),
        code_cut_rows(FALSE),
        if (isTRUE(params$spans)) 'pred$tone <- sub("_[0-9]+$", "", trimws(pred$tone))\n',
        if (length(params$left_out)) paste0(
          '# Word tones with no curve for one of their syllables are left out. Read alone,\n',
          '# the rest of such a word would be taken for the whole word.\n',
          'pred <- pred[!pred$tone %in% ',
          paste(deparse(names(params$left_out), width.cutoff = 60), collapse = ""), ', ]\n'),
        if (isTRUE(params$word_fit)) paste0(
          '# Word tones: only the curves of word-tone labels (a blank label has none)\n',
          'pred <- pred[grepl("_[0-9]+$", trimws(as.character(pred$tone))), ]\n'),
        'attr(pred, "time_axis") <- time_axis   # an axis in sequence is read per tone\n\n')
      else if (isTRUE(params$word_fit)) paste0(
        '# Word tones: only the curves of word-tone labels (a blank label has none)\n',
        'pred <- pred[grepl("_[0-9]+$", trimws(as.character(pred$tone))), ]\n\n')
      else ""
      paste0(
        'library(shinytone)\n\n',
        code_read,
        sub("time (0-1), f0_predicted", "time, f0_predicted", code_lz, fixed = TRUE),
        code_cut,
        '# Step 1: Read each contour as one shape, with the level at the onset, at each\n',
        '# turn and at the offset, and their times as a share of the contour. A point is\n',
        '# read when it lies more than `threshold` Chao units off the line between its\n',
        '# neighbours (reference-line scale), and a move of less than half of it is a\n',
        '# level held. See ?contour_to_levels.\n',
        'levels <- contour_to_levels(pred, threshold = ', params$turn_threshold,
        ', max_points = ', params$max_points, ',\n',
        '                            start_at = ', params$start_at, ', end_at = ', params$end_at,
        ', turn_margin = ', params$turn_margin, ')\n',
        'print(levels[, c("tone", "refline", "interval", "times", "n_points")])\n',
        if (!is.null(params$seq_time)) paste0(
          '# Where each tone\'s ', set_unit_plural(params$unit), ' meet, on 0 to 1. The turn margin is a\n',
          '# share of the ', params$unit, ' at each end of the part read, at most `turn_margin` of it.\n',
          'str(attr(levels, "segment_bounds"))\n'))
    } else paste0(
      if (!is.null(lz) || !is.null(mc)) 'library(shinytone)\n' else "",
      'library(ggplot2)\n\n',
      code_read,
      code_lz,
      code_spans,
      code_word_tones,
      code_read_part,
      '# Step 1: Define pitch range\n',
      'f0_min <- min(pred$f0_predicted, na.rm = TRUE)\n',
      'f0_max <- max(pred$f0_predicted, na.rm = TRUE)\n\n',
      '# Step 2: Fraction of Range normalisation\n',
      '# Eq. 3 (reference-line): f0\' = (f0 - f0_min) / (f0_max - f0_min) * 4 + 1\n',
      '# Eq. 1a (interval):      f0\' = (f0 - f0_min) / (f0_max - f0_min) * 5\n',
      'if (f0_max == f0_min) {   # flat contours: mid-scale\n',
      '  pred$chao_ref <- 3; pred$chao_int <- 2.5\n',
      '} else {\n',
      '  pred$chao_ref <- (pred$f0_predicted - f0_min) / (f0_max - f0_min) * 4 + 1\n',
      '  pred$chao_int <- (pred$f0_predicted - f0_min) / (f0_max - f0_min) * 5\n',
      '}\n',
      '\n# Step 3: Per tone, sample the onset, the offset and any turning point, then convert\n',
      '# A turning point is the lowest (dip) or highest (peak) point in the search window,\n',
      '# from `margin` to 1 - `margin` of the time axis, on the reference-line scale,\n',
      '# whichever lies further beyond both endpoints. It is sampled when it lies more\n',
      '# than `threshold` Chao units beyond them.\n',
      'threshold <- ', if (is.null(params$turn_threshold)) 0.5 else params$turn_threshold, '\n',
      'margin <- ', params$turn_margin, '\n',
      'tone_levels <- unique(pred$tone)\n',
      'results <- lapply(tone_levels, function(tone_val) {\n',
      '  td <- pred[pred$tone == tone_val & !is.na(pred$chao_ref) & !is.na(pred$time), ]\n',
      '  td <- td[order(td$time), ]\n',
      '  if (nrow(td) < 2) return(NULL)\n',
      '  fn_ref <- approxfun(td$time, td$chao_ref, rule = 2)\n',
      '  fn_int <- approxfun(td$time, td$chao_int, rule = 2)\n\n',
      '  fine_time <- seq(0, 1, length.out = 200)\n',
      '  fine_ref  <- fn_ref(fine_time)\n',
      '  # the grid points from margin to 1 - margin (starting one step early)\n',
      '  inner <- max(1, ceiling(margin * 199 - 1e-9)):(floor((1 - margin) * 199 + 1e-9) + 1)\n',
      '  i_min <- inner[which.min(fine_ref[inner])]\n',
      '  i_max <- inner[which.max(fine_ref[inner])]\n',
      '  onset <- fine_ref[1]; offset <- fine_ref[200]\n',
      '  dip  <- min(onset, offset) - fine_ref[i_min]   # how far below both endpoints\n',
      '  peak <- fine_ref[i_max] - max(onset, offset)   # how far above both endpoints\n',
      '  use_dip <- dip >= peak                         # sample the larger turn\n',
      '  turn <- if (use_dip) dip else peak\n',
      '  sample_times <- if (turn <= threshold) c(0, 1) else\n',
      '                  if (use_dip) c(0, fine_time[i_min], 1) else c(0, fine_time[i_max], 1)\n\n',
      '  # Timing of a rise or fall of at least 0.5 with no sampled turn: the share\n',
      '  # of the onset-to-offset movement done at the middle of the tone\n',
      '  move <- offset - onset\n',
      '  progress <- if (abs(move) >= 0.5 && length(sample_times) == 2)\n',
      '                (fn_ref(0.5) - onset) / move else NA\n',
      '  timing <- if (is.na(progress)) NA else if (progress > 0.75) "early" else\n',
      '            if (progress < 0.25) "late" else "mid"\n\n',
      '  # Keep a middle digit only if it differs from both endpoint digits;\n',
      '  # one that repeats an endpoint digit merges into it (223 -> 23)\n',
      '  keep_turn <- function(d) {\n',
      '    if (length(d) < 3) return(d)\n',
      '    if (d[2] != d[1] && d[2] != d[3]) d else d[-2]\n',
      '  }\n\n',
      '  # Eq. 3 [1,5]: round to nearest integer\n',
      '  ref_vals <- fn_ref(sample_times)\n',
      '  refline <- paste0(keep_turn(pmax(1, pmin(5, round(ref_vals)))), collapse = "")\n\n',
      '  # Eq. 1a (0,5]: ceiling -> Chao digits 1-5\n',
      '  int_vals <- fn_int(sample_times)\n',
      '  interval <- paste0(keep_turn(pmax(1, pmin(5, ceiling(int_vals)))), collapse = "")\n',
      '\n  data.frame(tone = tone_val,\n',
      '             ref_scaled = paste(round(ref_vals, 2), collapse = " -> "),\n',
      '             refline = refline,\n',
      '             int_scaled = paste(round(int_vals, 2), collapse = " -> "),\n',
      '             interval = interval,\n',
      '             progress = round(progress, 2), timing = timing',
      ')\n',
      '})\n',
      'chao_summary <- do.call(rbind, results)\n\n',
      '# Step 4: IPA tone letters, one per digit (1 = \u02e9 ... 5 = \u02e5)\n',
      'chao_summary$refline_letters <- chartr("12345", "\u02e9\u02e8\u02e7\u02e6\u02e5", chao_summary$refline)\n',
      'chao_summary$interval_letters <- chartr("12345", "\u02e9\u02e8\u02e7\u02e6\u02e5", chao_summary$interval)\n\n',
      '# Step 5: Shape names, from the ', if (shape_col == "interval") 'interval' else 'reference-line', ' numerals\n',
      'chao_summary$shape <- vapply(chao_summary$', shape_col, ', shinytone::classify_contour,\n',
      '                             character(1), USE.NAMES = FALSE)\n',
      'print(chao_summary)\n',
      code_words
    )

    tagList(
      tags$hr(),
      tags$div(
        style = "position: relative;",
        tags$h5(icon("code"), " R Code"),
        tags$pre(
          style = "padding: 15px; border-radius: 5px; overflow-x: auto;",
          tags$code(code_text)
        )
      )
    )
  })

}
