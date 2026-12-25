###############################################
# Model: GAMM tab — Generalised Additive Mixed Model using mgcv
###############################################

gamm_ui <- function(input, output, session, dataset, normalised_data, gamm_pred_data = NULL, curated_data = NULL, cluster_data = NULL,
                    curated_norm_data = NULL,
                    start_cols = NULL, data_version = NULL, start_settings = NULL) {

  # The app tests bind this body to their own reactives, without these three
  # arguments in older tests: then they count as left out (NULL).
  for (nm in c("start_cols", "data_version", "start_settings"))
    if (!exists(nm, inherits = TRUE)) assign(nm, NULL)

  # Parts of the tier per token on a <set>_t01, <set>_tseq or <set>_tbound
  # (t01_parts(), global.R), counted in the data rather than read from the
  # name. 1 for a word, rhyme or vowel tier: a whole-token axis, like
  # token_t01. NA when they cannot be counted (the set's columns are
  # missing), which counts as several.
  gamm_parts <- function(tv, tok, df) {
    if (!is.character(tv) || length(tv) != 1 || !grepl("_(t01|tseq|tbound)$", tv) ||
        identical(tv, "token_t01")) return(NA_integer_)
    t01_parts(df, tv, tok)
  }

  # GAMM is the right tab for multisyllabic words, so the only thing to catch
  # here is picking the wrong landmark column: the within-segment 0-1 axis
  # (_t01) restarts in each part and is not a valid time axis for a
  # whole-word model. The in-sequence _tseq or _tbound, or token_t01, is the
  # one to use for that; _t01 suits syllables modelled one by one, with
  # <set>_position as the token and <set>_tone as the tone (Normalise makes
  # both). A <set>_t01 with one part per token, as on <set>_position, is a
  # whole-token axis and gets the blue note below, unless the Tone is still
  # the word's own label (T1T4; t01_word_tone(), global.R): each tone's
  # smooth would then pool the syllables of its words, so a second warning.
  # Where <set>_position and <set>_tone come from, for the red warning: ""
  # when the data has both; Normalise when the data has <set>_i to make
  # them from; else they need <set>_i, which F0 Extraction adds.
  gamm_parts_from <- function(df, set) {
    if (all(paste0(set, c("_position", "_tone")) %in% names(df))) ""
    else if (paste0(set, "_i") %in% names(df))
      " (Normalise adds both when it normalises time by the tier, with the tone column as its Tone category)"
    else sprintf(paste(" (both need each %s&rsquo;s number in the word, <code>%s_i</code>,",
                       "which F0 Extraction adds with the tier)"), set_unit_word(set), set)
  }
  output$gamm_multisyl_note <- renderUI({
    tv <- input$gamm_time_var
    if (is.null(tv)) return(NULL)
    df  <- tryCatch(active_data(), error = function(e) NULL)
    # Other axes: on a time the fit rescales per token, one syllable per token
    # with the word's own tone still pools the syllables (t01_word_tone_note())
    if (!grepl("_t01$", tv) || identical(tv, "token_t01"))
      return(t01_word_tone_note(df, tv, input$gamm_token_var, input$gamm_tone_var, "smooth",
                                sequential = grepl("_(tseq|tbound)$", tv)))
    box <- function(txt) tags$div(
      style = paste("background-color:#fff8e1; border-left:4px solid #e0a800;",
                    "padding:10px 14px; margin:8px 0; border-radius:4px;",
                    "color:#7a5d00; font-size:0.9rem;"),
      tags$span(style = "color:#c0392b;", icon("triangle-exclamation")),
      HTML(txt))
    if (identical(gamm_parts(tv, input$gamm_token_var, df), 1L))
      return(t01_word_tone_note(df, tv, input$gamm_token_var, input$gamm_tone_var, "smooth"))
    # Each part on 0-1 here, so the word's own tone pools the parts too:
    # the same note as on the other axes, under this one
    tagList(
      box(sprintf(" <code>%s</code> runs from 0 to 1 <em>within</em> each %s, from its first f0 to its last, so it restarts at every boundary and is <strong>not a valid time axis for a whole-word model</strong>. For that, use <code>%s</code> (syllables in sequence), <code>%s</code> (in sequence, gap kept) or <code>token_t01</code> (whole word, syllable ratio kept). It does suit syllables modelled one by one, with <code>%s</code> as the Token ID and <code>%s</code> as the Tone category%s, as for one Chao numeral per syllable in Summarise.",
                     tv, sub("_t01$", "", tv), sub("_t01$", "_tseq", tv), sub("_t01$", "_tbound", tv),
                     sub("_t01$", "_position", tv), sub("_t01$", "_tone", tv),
                     gamm_parts_from(df, sub("_t01$", "", tv)))),
      t01_word_tone_note(df, tv, input$gamm_token_var, input$gamm_tone_var, "smooth"))
  })

  # The amber notice (edge_f0_line(), global.R): tokens whose f0 does not
  # reach 0 or 1 on a time column the fit uses as it is. Never on the real
  # time column, which the fit rescales from each token's first f0 to its
  # last. Not on a <tier>_tseq or <tier>_tbound axis (several parts in
  # sequence per token): fit_gamm() keeps it as it is, on its own 0-to-n scale. Both
  # from Normalise run from the token's first f0 to its last (on _tseq, each
  # syllable's), so edge_f0_line() would find nothing there anyway. One with
  # one part per token runs from 0 to 1, so it is checked like a <tier>_t01.
  # One reactive, shared by the notice and the blue note below.
  gamm_edges <- reactive({
    tv <- input$gamm_time_var
    if (is.null(tv)) return(NULL)
    df <- tryCatch(active_data(), error = function(e) NULL)
    if (grepl("_(tseq|tbound)$", tv) && !identical(gamm_parts(tv, input$gamm_token_var, df), 1L))
      return(NULL)
    edge_f0_line(df, input$gamm_token_var, input$gamm_f0_var, tv)
  })

  # The fit's own check (resolve_time_norm()): a time column that is already
  # proportional ([0, 1] per token) is used as-is by fit_gamm() rather than
  # rescaled again, so say so before the user clicks Fit. *_t01 and
  # time_prop are recognised by name (with every value in [0, 1]), so
  # removing rows does not flip this note. An in-sequence _tseq or _tbound
  # axis is also used as it is, on its own 0-to-n scale (fit_gamm() recognises
  # it by name), and gets its own note: on _tseq one smooth cannot follow an
  # f0 jump at a boundary, on _tbound the gap is kept so it can. The red
  # warning above owns a <set>_t01 with several parts per token. A tier with
  # one part per token falls through to the 0-1 note.
  output$gamm_timenorm_note <- renderUI({
    tv  <- input$gamm_time_var
    tok <- input$gamm_token_var
    if (is.null(tv)) return(NULL)
    df <- tryCatch(active_data(), error = function(e) NULL)
    parts <- gamm_parts(tv, tok, df)
    if (grepl("_tseq$", tv) && !identical(parts, 1L)) {
      return(tags$div(
        style = paste("background-color:#e8f5f0; border-left:4px solid #78c2ad;",
                      "padding:10px 14px; margin:8px 0; border-radius:4px;",
                      "color:#2a7a5a; font-size:0.9rem;"),
        icon("circle-info"),
        HTML(sprintf(paste(
          " <code>%s</code> puts the syllables in sequence. Each runs from its first f0 to its last over",
          "one unit (0&ndash;1, 1&ndash;2, &hellip;), and a gap without f0 between them takes no",
          "room. The fit keeps this scale rather than rescaling each token to 0&ndash;1, so the",
          "syllable boundaries line up across tokens, and the plot marks them. One",
          "syllable&rsquo;s last f0 and the next one&rsquo;s first f0 both sit on the boundary,",
          "so one smooth cannot follow an f0 jump there, and raising <em>k</em> does not help.",
          "To model the whole word, use <code>%s_tbound</code> (in sequence, gap kept) or",
          "<code>token_t01</code>, or model each syllable as its own token on",
          "<code>%s_t01</code>, with <code>%s_position</code> as the Token ID and",
          "<code>%s_tone</code> as the Tone category."),
          tv, sub("_tseq$", "", tv), sub("_tseq$", "", tv), sub("_tseq$", "", tv),
          sub("_tseq$", "", tv)))))
    }
    if (grepl("_tbound$", tv) && !identical(parts, 1L)) {
      return(tags$div(
        style = paste("background-color:#e8f5f0; border-left:4px solid #78c2ad;",
                      "padding:10px 14px; margin:8px 0; border-radius:4px;",
                      "color:#2a7a5a; font-size:0.9rem;"),
        icon("circle-info"),
        HTML(sprintf(paste(
          " <code>%s</code> puts the syllables in sequence, gap kept: 0 is the",
          "word&rsquo;s first f0, the TextGrid boundaries sit at 1, 2, &hellip;, and the last f0 at the",
          "end. The fit keeps this scale rather than rescaling each token to 0&ndash;1, so the",
          "boundaries line up across tokens, and the plot marks them. The gap without f0 at a",
          "boundary is kept, so one smooth can follow an f0 jump across it."), tv))))
    }
    if (is.null(tok)) return(NULL)
    if (is.null(df) || !all(c(tv, tok) %in% names(df))) return(NULL)
    if (grepl("_t01$", tv) && !identical(tv, "token_t01") && !identical(parts, 1L)) return(NULL)
    if (!time_already_normalised(df[[tv]], df[[tok]], name = tv)) return(NULL)
    by_name <- grepl("_t01$", tv) || tv == "time_prop"
    why <- if (by_name) "its name marks a 0&ndash;1 axis, and every value lies in that range"
           else "every value lies in that range and a typical token covers most of it; some tokens may cover less"
    tags$div(
      style = paste("background-color:#e8f5f0; border-left:4px solid #78c2ad;",
                    "padding:10px 14px; margin:8px 0; border-radius:4px;",
                    "color:#2a7a5a; font-size:0.9rem;"),
      icon("circle-info"),
      HTML(sprintf(" <code>%s</code> %s already on 0&ndash;1 (%s). The fit uses it as it is, so 0 and 1 stay where the column puts them%s. To rescale each token from its first f0 to its last instead, call <code>fit_gamm(..., time_normalised = \"no\")</code> in R.",
                 tv, if (by_name) "is" else "looks", why,
                 t01_where(tv, !is.null(gamm_edges())))))
  })

  output$gamm_track_edges <- renderUI(gamm_edges())

  # Where 0 and 1 fall on a column used as it is, for the blue note. Only
  # when the amber notice is not shown: then every token's (or part's) f0
  # reaches 0 and 1. With the notice, the note points to it instead.
  t01_where <- function(tv, edge) {
    if (isTRUE(edge)) return(" (see the notice above)")
    if (identical(tv, "token_t01"))
      return(": on <code>token_t01</code> from Normalise, each token&rsquo;s first and last f0")
    if (grepl("_t01$", tv))
      return(sprintf(": on <code>%s</code> from Normalise, each %s&rsquo;s first and last f0",
                     tv, sub("_t01$", "", tv)))
    if (identical(tv, "time_prop"))
      return(": on <code>time_prop</code>, the first and last frames of the extracted region")
    ""
  }

  # --- Guide text ---
  output$gamm_guide <- renderUI({
    code_style <- "color: #555; background: #e8f5f0; padding: 1px 4px; border-radius: 3px;"

    tagList(
      guide_box("GAMM guide",
        tags$ul(style = "margin-bottom: 8px; padding-left: 18px;",
          tags$li(tags$strong("Token ID:"), " A unique identifier for each token/syllable."),
          tags$li(tags$strong("f0:"), " An f0-related variable. Normalised f0 (e.g. semitone, z-score or log z-score) is recommended for more interpretable results.",
            " Use the ", tags$strong("Normalise"), " tab first, then select ", tags$em("Normalised data"),
            " (or, after Curate, ", tags$em("Curated + normalised data"), ") from the dataset dropdown to access ", tags$code(style = code_style, "f0_st"), ", ", tags$code(style = code_style, "f0_zscore"), " or ", tags$code(style = code_style, "f0_lz"), "."),
          tags$li(tags$strong("Time:"),
            " The time variable that orders f0 samples within each token. Each token is rescaled to [0, 1]",
            " from its first f0 to its last before fitting, so rows without f0 at its edges do not move it.",
            " A column already on 0\u20131 is used as it is: ",
            tags$code(style = code_style, "token_t01"),
            " from the Normalise tab (0 = each token's first f0, 1 = its last), or ",
            tags$code(style = code_style, "time_prop"),
            " from equal-point extraction (0 and 1 = the first and last frames of the extracted region).",
            " A ", tags$code(style = code_style, "<tier>_tseq"), " or ",
            tags$code(style = code_style, "<tier>_tbound"),
            " column is kept on its own 0-to-n scale. On a ", tags$code(style = code_style, "<tier>_tseq"),
            " column, one syllable's last f0 and the next",
            " one's first f0 share a time and keep their order in the data, so keep each token's",
            " rows in time order: the AR1 correction runs along that order."),
          tags$li(tags$strong("Speaker:"), " Grouping variable for by-speaker random effects."),
          tags$li(tags$strong("Item:"), " The word or syllable type that several tokens share, not the token itself. In the sample data, ",
            tags$code(style = code_style, "ipa"), " gives the syllable in IPA without its tone (i, u, ti, ma, p\u02b0a),",
            " so every recording of [ma] is the same item. Syllables can differ in f0 for reasons other than tone.",
            " High vowels such as [i], for example, tend to have a higher f0 than low vowels such as [a].",
            " Grouping variable for by-item random effects (see below)."),
          tags$li(tags$strong("Tone category:"), " Fixed effect factor. Used to model f0 contour differences across tone categories."),
          tags$li(tags$strong("Duration* (optional):"), " Syllable or token duration, one value per token (e.g. ",
            tags$code(style = code_style, "token_f0_dur"), " from the Start page). Included as a smooth covariate ",
            tags$code(style = code_style, "s(duration)"), " if selected, which moves all tones up or down together. Tick ",
            tags$strong("Duration \u00d7 tone"), " to let duration change each tone's contour. It adds ",
            tags$code(style = code_style, "s(duration, by = tone)"), " and ",
            tags$code(style = code_style, "ti(time, duration, by = tone)"),
            ", and each tone's curve is drawn at its own median duration.")
        ),
        tags$strong("How GAMMs work:"),
        tags$p(style = "margin-bottom: 8px;",
          "GAMMs fit non-linear smooth curves to the data, offering more flexibility than polynomials. The model learns the contour shape directly from the data and controls overfitting through penalisation."
        ),
        tags$strong("Smooth type:"),
        tags$ul(style = "margin-bottom: 8px; padding-left: 18px;",
          tags$li(tags$strong("Separate smooths:"), " Fits an independent smooth for each tone: ",
            tags$code(style = code_style, "s(time, by = tone)"),
            ". Each tone gets its own curve."),
          tags$li(tags$strong("Difference smooths:"), " Fits a reference smooth + difference smooths: ",
            tags$code(style = code_style, "s(time) + s(time, by = tone.ord)"),
            ". Tone is converted to an ordered factor internally. The difference smooths directly test whether each non-reference tone differs in shape from the reference (Sóskuthy, 2017).")
        ),
        tags$strong("Random smooths (speaker):"),
        tags$ul(style = "margin-bottom: 8px; padding-left: 18px;",
          tags$li(tags$strong("Speaker:"), " Basic random smooth by speaker ",
            tags$code(style = code_style, "s(time, speaker, bs = \"fs\")"),
            ". Cannot capture speaker-level variation in the tone effect."),
          tags$li(tags$strong("Speaker \u00d7 Tone:"), " Separate smooth per speaker\u2013tone combination ",
            tags$code(style = code_style, "s(time, speaker.tone, bs = \"fs\")"),
            ". Treats tokens from different tones within the same speaker as independent."),
          tags$li(tags$strong("Speaker by Tone:"), " Random smooth by speaker, separately for each tone level ",
            tags$code(style = code_style, "s(time, speaker, by = tone, bs = \"fs\")"),
            ". Behaves similarly to Speaker \u00d7 Tone."),
          tags$li(tags$strong("Speaker + Speaker by Tone:"), " Reference + difference random smooths ",
            tags$code(style = code_style, "s(time, speaker, bs = \"fs\") + s(time, speaker, by = tone.ord, bs = \"fs\")"),
            ". Recommended for difference smooths. Mirrors the fixed-effects structure in the random effects for well-calibrated Type I error (S\u00f3skuthy, 2021).")
        ),
        tags$strong("Random effects (item):"),
        tags$ul(style = "margin-bottom: 8px; padding-left: 18px;",
          tags$li(tags$strong("Random intercept (default):"), " ",
            tags$code(style = code_style, "s(item, bs = \"re\")"),
            ". Each item can have a higher or lower f0 overall. Its contour shape is taken to be",
            " the same as that of other items with the same tone."),
          tags$li(tags$strong("Random smooths:"),
            " the options for speakers, with the item in place of the speaker, such as ",
            tags$code(style = code_style, "s(time, item, bs = \"fs\", m = 1)"),
            " for ", tags$strong("Item", .noWS = "after"), ". Items can then differ in contour shape too. The smooths include the",
            " intercepts, and the model takes longer to fit."),
          tags$li(tags$strong("Which one:"),
            " it depends on how many tones an item occurs with. When each item has one tone, as ",
            tags$code(style = code_style, "char"), " does in the sample data, ", tags$strong("Item"),
            " is enough. A smooth by tone then only lets items vary more in one tone than in another.",
            " When many items occur with two or more tones, as ",
            tags$code(style = code_style, "ipa"), " does, ", tags$strong("Item + Item by Tone"),
            " lets an item's overall f0 and shape differ between its tones. With ", tags$strong("Item"),
            " alone, the tone differences can then look more certain than they are.",
            " A note under the options says when the choice does not suit the items.")
        ),
        tags$strong("Key settings:"),
        tags$ul(style = "margin-bottom: 0; padding-left: 18px;",
          tags$li(tags$strong("Basis dimension k:"), " Controls the maximum wiggliness of the smooth. Higher k allows more complex curves, but k must be less than the number of unique data points per smooth. The actual complexity is determined by the data via penalisation."),
          tags$li(tags$strong("Basis type:"), " tp (thin plate regression spline, general-purpose default), cr (cubic regression spline, faster for large data), cc (cyclic cubic spline, for periodic contours)."),
          tags$li(tags$strong("AR1:"), " Corrects for temporal autocorrelation in the residuals. Fits an initial model, estimates the autocorrelation parameter rho (from the lag-1 correlation ",
            tags$em("within"), " each token), then refits with the correction. ",
            tags$strong("On by default:"), " densely-sampled f0 frames are strongly autocorrelated, so without it the smooth p-values are anticonservative. Uncheck it for a quick exploratory fit (it doubles fitting time, since rho needs an initial fit).",
            tags$br(),
            tags$span(style = "color: #7a5d00;",
              "AR1 assumes ", tags$strong("evenly-spaced frames within each token."),
              " It is robust to the occasional dropped frame, but treat rho with more caution for contours with long voiceless gaps (e.g. a medial voiceless consonant). Use the ",
              tags$strong("Run model diagnostics"), " ACF panel to check the correction worked."))
        ),
        tags$strong(style = "display: block; margin-top: 8px;", "Analyses:"),
        tags$ul(style = "margin-bottom: 0; padding-left: 18px;",
          tags$li(tags$strong("Predicted tone contours:"),
            " the average f0 contour of each tone, with a pointwise 95% confidence interval.",
            " Speaker and item effects are left out, so a curve describes the tone and not one speaker or item.",
            " Whether two bands overlap is not a test. Use the pairwise differences to compare two tones.",
            " For print, the lines can differ in type as well as colour."),
          tags$li(tags$strong("How duration changes each tone:"),
            " with ", tags$strong("Duration \u00d7 tone", .noWS = "after"), ", each tone at the 10th, 50th and 90th",
            " percentile of its own token durations, one panel per tone. The heatmaps below them show",
            " predicted f0 at every duration from the 5th to the 95th percentile."),
          tags$li(tags$strong("Pairwise tone differences:"),
            " one tone's curve minus another's, with a pointwise 95% confidence interval.",
            " Where the interval excludes 0 (red), the two tones differ. Each time point is",
            " tested on its own, so with many pairs some short red stretches come by chance."),
          tags$li(tags$strong("Model comparison:"),
            " fit a model and click ", tags$strong("Add this model", .noWS = "after"), ", then change a setting, fit again and add that model too.",
            " Each one gets a card in the sidebar. Click it to see its terms, or its cross to remove it.",
            " The table compares them by AIC. All of them use the AR1 value of the first model,",
            " because a different value changes AIC on its own. AIC is a guide. It can favour a larger model",
            " when there is no effect, as the note under the table explains.")),
        tags$p(style = "margin-bottom: 0; margin-top: 8px;",
          tags$strong("Beyond the built-in options:"),
          " The controls above cover the smooth and random-smooth structures",
          " most often used for tone contours, but mgcv supports many more,",
          " e.g. one tensor product of time and duration, ",
          tags$code(style = code_style, "te(time_norm, duration)"),
          ", in place of the Duration \u00d7 tone terms, or smooths that vary by a further factor such as prosodic",
          " position. Click ", tags$strong("Show R code"), " to get a runnable",
          " script that reproduces the current fit, then edit its model formula",
          " to fit any structure mgcv accepts."
        )
      ),
      # --- Collapsible illustrated guide for multisyllabic words ---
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
          .msg-step{flex:1 1 185px;background:#fff;border:1px solid #e1e9f2;border-radius:7px;padding:8px 12px;}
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
        ")),
        tags$summary(icon("music"), " Working with multisyllabic words?",
                     tags$span(class = "msg-hint", "(click to expand)")),
        tags$p(class = "msg-intro",
          HTML(paste("Fit a disyllabic (or longer) word as one curve, on the syllables in sequence",
                     "(<code>&lt;tier&gt;_tseq</code>), in sequence with the gap kept",
                     "(<code>&lt;tier&gt;_tbound</code>) or on the whole word (<code>token_t01</code>).",
                     "GAMM handles the extra shape complexity that polynomials and GCA cannot",
                     "summarise with a few interpretable terms."))),
        tags$div(class = "msg-flow",
          tags$div(class = "msg-step",
            tags$div(class = "msg-shead",
              tags$span(class = "msg-badge msg-num", "1"),
              tags$span(class = "msg-stitle", "Extract"),
              tags$span(class = "msg-tab", "F0 Extraction")),
            tags$div(class = "msg-swhy",
              "Add a landmark tier (e.g. syllable) so every f0 frame knows which syllable it belongs to.")),
          tags$div(class = "msg-arrow", HTML("&#10132;")),
          tags$div(class = "msg-step",
            tags$div(class = "msg-shead",
              tags$span(class = "msg-badge msg-num", "2"),
              tags$span(class = "msg-stitle", "Normalise time"),
              tags$span(class = "msg-tab", "Normalise")),
            tags$div(class = "msg-swhy",
              HTML(paste("Time Normalisation options: pick the tier. <code>&lt;tier&gt;_tseq</code>",
                         "puts the syllables in sequence: each runs from its first f0 to its last over one unit.",
                         "<code>&lt;tier&gt;_tbound</code> puts the TextGrid boundaries at 1, 2, ...,",
                         "with the gap kept.")))),
          tags$div(class = "msg-arrow", HTML("&#10132;")),
          tags$div(class = "msg-step msg-step-here",
            tags$div(class = "msg-shead",
              tags$span(class = "msg-badge msg-here", HTML("&#9679;")),
              tags$span(class = "msg-stitle", "GAMM")),
            tags$div(class = "msg-swhy",
              HTML(paste("You are here. Set the <strong>Time</strong> variable to",
                         "<code>&lt;tier&gt;_tseq</code> or <code>&lt;tier&gt;_tbound</code> to line the",
                         "syllables up, or to <code>token_t01</code> to keep the word&rsquo;s own timing."))))
        ),
        tags$div(class = "msg-tip",
          icon("lightbulb"), HTML(" <strong>For this workflow:</strong>"),
          tags$ul(style = "margin:4px 0 0 0; padding-left:18px;",
            tags$li(HTML("<strong>Tone category</strong> = the per-word <strong>tone-sequence label</strong> (e.g. <code>H.L</code>), one per token; not a per-syllable tone.")),
            tags$li(HTML(paste("Raise the <strong>basis dimension k</strong> so the smooth can capture",
                               "every syllable's shape (penalisation keeps the effective complexity in",
                               "check). On <code>&lt;tier&gt;_tseq</code>, one syllable&rsquo;s last f0 and the",
                               "next one&rsquo;s first f0 both sit on the boundary, so no <em>k</em> lets one",
                               "smooth follow an f0 jump there, such as a fall before a voiceless consonant",
                               "and a high start after it. For such words, model the whole word on",
                               "<code>&lt;tier&gt;_tbound</code>, which keeps the gap and still lines the",
                               "boundaries up, or on <code>token_t01</code> (<em>Whole token (0&ndash;1)</em>",
                               "in Normalise), which keeps the gap and the syllable ratio, so the boundary",
                               "falls at a different point in each token. Or model each syllable as its",
                               "own token on <code>&lt;syllable_tier&gt;_t01</code>, with",
                               "<code>&lt;syllable_tier&gt;_position</code> as the Token ID and",
                               "<code>&lt;syllable_tier&gt;_tone</code> as the Tone category."))),
            tags$li(HTML("Use a batch with a <strong>uniform syllable count</strong>, so segment boundaries line up across tokens (e.g. a disyllabic batch, then a trisyllabic batch, as separate runs)."))))
      )
    )
  })

  pick_dataset <- source_picker()   # selects Curated + normalised data once, when it appears

  # --- Helper: get active dataset based on selector ---
  active_data <- reactive({
    has_norm <- !is.null(normalised_data())
    has_cur  <- !is.null(curated_data) && !is.null(curated_data())
    has_clu  <- !is.null(cluster_data) && !is.null(cluster_data())
    has_cn   <- !is.null(curated_norm_data) && !is.null(curated_norm_data())
    sel <- input$gamm_dataset
    if (!is.null(sel) && sel == "clustered" && has_clu) {
      cluster_data()
    } else if (!is.null(sel) && sel == "curated_norm" && has_cn) {
      curated_norm_data()
    } else if (!is.null(sel) && sel == "curated" && has_cur) {
      curated_data()
    } else if (!is.null(sel) && sel == "normalised" && has_norm) {
      normalised_data()
    } else {
      dataset()
    }
  })

  # --- Column defaults (Start page, D8) ---
  # Token: the Start page's token column, when the data has it. f0: a
  # normalised column first (f0_st, f0_zscore, f0_lz and f0_norm*, which
  # var_patterns$f0 ranks first), then the column the Start page screens
  # (f0_corrected, say, rather than the raw f0), then the usual guess. Time
  # and the other roles keep their defaults (time prefers <tier>_tbound).
  gamm_col_default <- function(key, vars) {
    if (!length(vars)) return(NULL)
    if (identical(key, "token")) {
      tok <- start_col(start_cols, "token")
      return(if (!is.null(tok) && tok %in% vars) tok else guess_var(vars, var_patterns$token, 1))
    }
    g   <- guess_var(vars, var_patterns$f0, 2)
    scr <- start_col(start_cols, "f0")
    if (grepl("^f0_(st|zscore|lz)$|^f0_norm", g, ignore.case = TRUE) ||
        is.null(scr) || !scr %in% vars) g else scr
  }
  # The token and f0 menus show the default until the user picks another
  # column, and then keep that pick while the data has it: a change on the
  # Start page, another dataset in the menu or new rows do not override it.
  # A value equal to the default is not a pick, so the value a menu sends
  # when it is drawn does not count, and picking the default again makes the
  # menu follow the Start page once more.
  gamm_user_pick <- new.env()
  gamm_col_selected <- function(key, vars) {
    v <- gamm_user_pick[[key]]
    if (is.character(v) && length(v) == 1 && v %in% vars) v else gamm_col_default(key, vars)
  }
  for (key in c("token", "f0")) local({
    k  <- key
    id <- paste0("gamm_", k, "_var")
    observeEvent(input[[id]], {
      vars <- names(tryCatch(active_data(), error = function(e) NULL))
      v    <- input[[id]]
      gamm_user_pick[[k]] <- if (!length(vars) || identical(v, gamm_col_default(k, vars))) NULL else v
    })
  })
  # A change of column on the Start page reaches a menu still on its default
  # here, without drawing the sidebar again (which would reset the model
  # settings). When the change also changes the rows, the sidebar is drawn
  # again anyway, with the same columns selected.
  if (is.function(start_cols)) {
    observeEvent(start_cols(), {
      vars <- names(tryCatch(active_data(), error = function(e) NULL))
      if (!length(vars)) return()
      for (k in c("token", "f0")) {
        id  <- paste0("gamm_", k, "_var")
        cur <- input[[id]]
        sel <- gamm_col_selected(k, vars)
        if (!is.null(cur) && !is.null(sel) && !identical(cur, sel))
          updateSelectInput(session, id, selected = sel)
      }
    }, ignoreInit = TRUE)
  }

  # A one-line note under the f0 menu when it is not the column the Start
  # page screens and still has rows without f0 (screened_f0_note(), global.R).
  output$gamm_f0_note <- renderUI({
    screened_f0_note(tryCatch(active_data(), error = function(e) NULL),
                     input$gamm_f0_var, start_cols)
  })

  # --- Sidebar controls ---
  output$ui_gamm <- renderUI({
    has_norm <- !is.null(normalised_data())
    has_cur  <- !is.null(curated_data) && !is.null(curated_data())
    has_clu  <- !is.null(cluster_data) && !is.null(cluster_data())
    has_cn   <- !is.null(curated_norm_data) && !is.null(curated_norm_data())

    # Dataset choices
    ds_choices <- c("Uploaded data" = "uploaded")
    if (has_norm) {
      ds_choices <- c(ds_choices, "Normalised data" = "normalised")
    }
    if (has_cur) {
      ds_choices <- c(ds_choices, "Curated data" = "curated")
    }
    if (has_cn) {
      ds_choices <- c(ds_choices, "Curated + normalised data" = "curated_norm")
    }
    if (has_clu) {
      ds_choices <- c(ds_choices, "Clustered data" = "clustered")
    }
    ds_selected <- pick_dataset(input$gamm_dataset, ds_choices,
                                if (has_norm) "normalised" else "uploaded",
                                stamp = if (has_cn) attr(curated_norm_data(), "run"))

    # Get variable names from active dataset
    active <- active_data()
    vars <- if (!is.null(active)) names(active) else c("No dataset available")
    data_types <- if (!is.null(active)) sapply(active, class) else rep("NA", length(vars))
    var_types <- paste0(vars, " {", data_types, "}")

    # Duration choices: "None" + all variables
    dur_choices <- c("None" = "none", setNames(vars, var_types))

    tagList(
      wellPanel(
        selectInput("gamm_dataset", "Select dataset:",
                    choices = ds_choices, selected = ds_selected),
        curated_reminder("gamm_dataset"),
        # Start-page defaults; isolated, so a change there updates the menus
        # (observer above) rather than drawing the sidebar again
        selectInput("gamm_token_var", "Select Token ID variable:",
                    choices = setNames(vars, var_types),
                    selected = isolate(gamm_col_selected("token", vars))),
        selectInput("gamm_f0_var", "Select f0 variable (normalised f0 recommended):",
                    choices = setNames(vars, var_types),
                    selected = isolate(gamm_col_selected("f0", vars))),
        uiOutput("gamm_f0_note"),
        # auto-prefers a <tier>_tbound, then a <tier>_tseq, when some token
        # has several parts of the tier (guess_time_var(), with the data and
        # the token above); Model and GCA prefer <tier>_tseq first
        selectInput("gamm_time_var", "Select Time variable:",
                    choices = setNames(vars, var_types),
                    selected = guess_time_var(vars, 3, d = active,
                                              token = isolate(gamm_col_selected("token", vars)),
                                              prefer = "tbound")),
        selectInput("gamm_speaker_var", "Select Speaker variable:",
                    choices = setNames(vars, var_types),
                    selected = role_var(active, "speaker", vars, var_patterns$speaker, 4)),
        selectInput("gamm_tone_var", "Select Tone category variable:",
                    choices = tone_choices(vars, data_types),
                    selected = role_var(active, "tone", vars, var_patterns$tone, 5)),
        selectInput("gamm_item_var", "Select Item variable (word/syllable type):",
                    choices = setNames(vars, var_types),
                    selected = guess_var(vars, var_patterns$item, 6)),
        selectInput("gamm_dur_var", "Select Duration variable (optional):",
                    choices = dur_choices, selected = "none"),
        # Only with a duration column. The fit reads the box only then too,
        # so a box ticked before "None" was picked again does nothing.
        conditionalPanel("input.gamm_dur_var != 'none'",
          checkboxInput("gamm_dur_by_tone",
                        "Duration \u00d7 tone",
                        value = FALSE),
          tags$p(style = "font-size: 0.8rem; color: #888; margin: -6px 0 8px;",
            "Duration can change each tone's contour.",
            "Adds s(duration, by = tone) and ti(time, duration, by = tone).",
            "Each tone's curve is drawn at its own median duration.")),
        tags$hr(),
        tags$strong("Smooth type:"),
        radioButtons("gamm_smooth_type", NULL,
                     choices = list("Separate smooths by tone" = "separate",
                                    "Reference + difference smooths" = "difference"),
                     selected = "difference"),
        tags$strong("Smooth settings:"),
        numericInput("gamm_k", "Basis dimension k:",
                     value = 10, min = 4, max = 20, step = 1),
        radioButtons("gamm_bs", "Basis type:",
                     choices = list("tp (thin plate)" = "tp",
                                    "cr (cubic regression)" = "cr",
                                    "cc (cyclic cubic)" = "cc"),
                     selected = "tp", inline = TRUE),
        tags$hr(),
        tags$strong("Random intercepts:"),
        checkboxInput("gamm_ri_speaker", "Speaker", value = FALSE),
        checkboxInput("gamm_ri_item", "Item", value = TRUE),
        tags$p(style = "font-size: 0.8rem; color: #888; margin: -6px 0 8px;",
          "Items can differ in overall f0, not in contour shape."),
        tags$strong("Random smooths (speaker):"),
        radioButtons("gamm_rs_type", NULL,
                     choices = list(
                       "None" = "none",
                       "Speaker" = "speaker",
                       "Speaker \u00d7 Tone" = "speaker_tone",
                       "Speaker by Tone" = "speaker_by_tone",
                       "Speaker + Speaker by Tone" = "ref_diff"
                     ),
                     selected = "ref_diff"),
        tags$strong("Random smooths (item):"),
        radioButtons("gamm_rs_item", NULL,
                     choices = list(
                       "None" = "none",
                       "Item" = "item",
                       "Item \u00d7 Tone" = "item_tone",
                       "Item by Tone" = "item_by_tone",
                       "Item + Item by Tone" = "ref_diff"
                     ),
                     selected = "none"),
        tags$p(style = "font-size: 0.8rem; color: #888; margin: -6px 0 8px;",
          "Items can differ in contour shape too. Takes longer to fit."),
        uiOutput("gamm_item_note"),
        uiOutput("gamm_groups_note"),
        tags$hr(),
        tags$strong("Autocorrelation:"),
        checkboxInput("gamm_ar1", "Include AR1 correction", value = TRUE),
        tags$hr(),
        uiOutput("gamm_warning"),
        actionButton("gamm_button", "Fit GAMM"),
        div(style = "margin-top: 4px;",
          actionButton("gamm_show_code", "Show R code", icon = icon("code"))
        ),
        uiOutput("gamm_compare_add_ui"),
        uiOutput("gamm_diagnose_ui"),
        tags$hr(),
        h5("Download"),
        # The name each download on this page starts with. Each plot has its
        # own button under it; the model's is here.
        textInput("gamm_filename", "Filename for this page's downloads (without extension):",
                  value = if (!is.null(input$dataset_name) && nzchar(input$dataset_name))
                            paste0(input$dataset_name, "_gamm")
                          else "gamm_plot"),
        downloadButton("gamm_download_model", "Download Model (.rds)")
      )
    )
  })

  # --- Auto-uncheck Speaker random intercept when any random smooth is enabled ---
  # (bs = "fs" already includes random intercepts, so separate intercept is redundant)
  observeEvent(input$gamm_rs_type, {
    if (!is.null(input$gamm_rs_type) && input$gamm_rs_type != "none") {
      updateCheckboxInput(session, "gamm_ri_speaker", value = FALSE)
    }
  })

  # The same for items: a by-item smooth includes the intercepts. With "None"
  # the default comes back, so the model does not lose its item term.
  gamm_item_smooths <- function() if (is.null(input$gamm_rs_item)) "none" else input$gamm_rs_item
  observeEvent(input$gamm_rs_item, {
    updateCheckboxInput(session, "gamm_ri_item", value = gamm_item_smooths() == "none")
  }, ignoreInit = TRUE)

  # The rows that a fit with these columns uses, or NULL without data or one
  # of the columns: those with f0 (above 0 in a column in Hz) and a value in
  # every column. The rule of fit_gamm().
  gamm_fitted_data <- function(cols, f0) {
    d <- tryCatch(active_data(), error = function(e) NULL)
    if (is.null(d) || !all(c(cols, f0) %in% names(d))) return(NULL)
    x  <- d[[f0]]
    x  <- suppressWarnings(as.numeric(if (is.factor(x)) as.character(x) else x))
    ok <- is.finite(x) & stats::complete.cases(d[unique(cols)])
    if (f0 %in% hz_f0_columns(d[f0])) ok <- ok & x > 0
    d[ok, , drop = FALSE]
  }

  # Under the item options, a note when the choice does not suit the items:
  # smooths by tone when each item has one tone, none by tone when a quarter
  # of the items or more have several, or any random effect for a single item.
  # In between, a few items with a second tone (relabelled in Curate, say) do
  # not call for many more coefficients, and there is no note. Items are
  # counted on the rows the model fits.
  output$gamm_item_note <- renderUI({
    choice <- gamm_item_smooths()
    if (choice == "none" && !isTRUE(input$gamm_ri_item)) return(NULL)
    item <- input$gamm_item_var
    tone <- input$gamm_tone_var
    dur  <- input$gamm_dur_var
    use  <- gamm_re_use()   # with one speaker (or none), no speaker terms
    has_speaker <- use$rs_type != "none" || use$ri_speaker
    req(item, tone, input$gamm_f0_var, input$gamm_time_var)
    d <- gamm_fitted_data(c(input$gamm_time_var, tone, item, if (has_speaker) input$gamm_speaker_var,
                            if (!is.null(dur) && dur != "none") dur), input$gamm_f0_var)
    if (is.null(d) || !nrow(d)) return(NULL)
    tones   <- table(as.character(unique(d[c(item, tone)])[[1]]))   # tones per item
    n_items <- length(tones)
    several <- sum(tones > 1)
    count   <- function(n, with) paste0(
      if (n == n_items) paste("all", n, "items") else paste(n, "of", n_items, "items"),
      if (n == 1) " occurs with " else " occur with ", with)
    # One item: the note under this one says the fit leaves out every item term
    note <- if (n_items < 2) NULL
      else if (!choice %in% c("none", "item") && several == 0) tagList(
        tags$strong("These items do not need a smooth by tone."), " In ", tags$code(item, .noWS = "after"),
        paste0(", ", count(n_items, "only one tone"), ". "), tags$strong("Item"),
        if (choice == "item_tone") " is enough, and gives the same model."
        else paste(" is enough. A smooth by tone only lets items vary more in one tone than in another,",
                   "which is hard to estimate from few items per tone."))
      else if (choice == "item" && several / n_items >= 0.25) tagList(
        tags$strong("Consider Item + Item by Tone."), " In ", tags$code(item, .noWS = "after"),
        paste0(", ", count(several, "two or more tones"),
               ", and an item's f0 and shape can differ between them. With "), tags$strong("Item"),
        " alone, the tone differences can look more certain than they are.")
    if (is.null(note)) return(NULL)
    tags$div(class = "gamm-item-note", role = "status",
      style = paste("background-color: #fff8e1; border-left: 4px solid #e0a800; border-radius: 4px;",
                    "padding: 8px 10px; margin: 0 0 10px; font-size: 0.8rem; line-height: 1.45; color: #5c4a00;"),
      note)
  })

  # The speakers and the items in the rows with f0, a time, a tone (and a
  # duration, when the model has one), each counted where it has a value,
  # or NULL without data or one of the columns
  gamm_groups <- reactive({
    f0   <- input$gamm_f0_var
    cols <- c(input$gamm_time_var, input$gamm_tone_var)
    dur  <- input$gamm_dur_var
    if (!is.null(dur) && dur != "none") cols <- c(cols, dur)
    spk  <- input$gamm_speaker_var
    item <- input$gamm_item_var
    if (is.null(f0) || length(cols) < 2 || is.null(spk) || is.null(item)) return(NULL)
    n <- function(col) {
      d <- gamm_fitted_data(c(cols, col), f0)
      if (!is.null(d)) length(unique(d[[col]]))
    }
    s <- n(spk)
    i <- n(item)
    if (is.null(s) || is.null(i)) return(NULL)
    list(speakers = s, items = i)
  })

  # The random effects as the fit uses them. mgcv stops when a random
  # effect's column has one value ("contrasts not defined for 0 degrees of
  # freedom"), so with one speaker (or none) the fit leaves out every
  # speaker term, Speaker x Tone too, and with one item every item term.
  # The boxes stay as the user set them, and the note under them says what
  # the fit leaves out (out_speaker, out_item: the options, by name).
  gamm_re_use <- function(g = gamm_groups()) {
    spk_ok  <- is.null(g) || g$speakers > 1
    item_ok <- is.null(g) || g$items > 1
    rs      <- if (is.null(input$gamm_rs_type)) "none" else input$gamm_rs_type
    rs_item <- gamm_item_smooths()
    smooths <- c(group = "", group_tone = " \u00d7 Tone", group_by_tone = " by Tone",
                 ref_diff = " + @ by Tone")
    smooth_name <- function(choice, group) {
      x <- smooths[[sub("^(speaker|item)", "group", choice)]]
      paste0(group, gsub("@", group, x, fixed = TRUE), " under Random smooths (",
             tolower(group), ")")
    }
    list(groups = g,
         ri_speaker = isTRUE(input$gamm_ri_speaker) && spk_ok,
         rs_type    = if (spk_ok) rs else "none",
         ri_item    = isTRUE(input$gamm_ri_item) && item_ok,
         rs_item    = if (item_ok) rs_item else "none",
         out_speaker = if (!spk_ok) c(
           if (isTRUE(input$gamm_ri_speaker)) "Speaker under Random intercepts",
           if (rs != "none") smooth_name(rs, "Speaker")),
         out_item = if (!item_ok) c(
           if (isTRUE(input$gamm_ri_item)) "Item under Random intercepts",
           if (rs_item != "none") smooth_name(rs_item, "Item")))
  }

  # "one speaker", "no speakers"
  gamm_one <- function(n, what) if (n == 0) paste0("no ", what, "s") else paste("one", what)

  # Under the random effects, a note when the fit leaves out the terms of a
  # column with one value (gamm_re_use())
  output$gamm_groups_note <- renderUI({
    use <- gamm_re_use()
    g   <- use$groups
    if (is.null(g) || (!length(use$out_speaker) && !length(use$out_item))) return(NULL)
    one <- function(n, what, col, out, tail = NULL) if (length(out)) tags$p(
      style = "margin: 0 0 4px;",
      tags$strong(paste0(if (n == 0) "No " else "One ", what, if (n == 0) "s",
                         ", so no ", what, " random effects.")),
      paste0(" The rows with f0 have ", if (n == 0) "no value" else "one value", " in "),
      tags$code(col, .noWS = "after"),
      paste0(", and a random effect needs two or more. The fit leaves out ", paste(out, collapse = " and "), ".", tail))
    tags$div(class = "gamm-groups-note", role = "status",
      style = paste("background-color: #fff8e1; border-left: 4px solid #e0a800; border-radius: 4px;",
                    "padding: 8px 10px; margin: 0 0 10px; font-size: 0.8rem; line-height: 1.45; color: #5c4a00;"),
      one(g$speakers, "speaker", input$gamm_speaker_var, use$out_speaker,
          if (g$speakers == 1) " The results are for this speaker only."),
      one(g$items, "item", input$gamm_item_var, use$out_item))
  })

  # The rows and coefficients of the model that the sidebar describes, or
  # NULL when they cannot be counted yet. A smooth has k - 1 coefficients, a
  # random smooth k per speaker or item (or per pair with a tone that occurs),
  # and a ti() (k - 1) x 4 (see gamm_duration_terms(), R/gamm.R).
  # Reference and difference smooths by tone come to the same number as
  # separate ones.
  gamm_model_size <- function() {
    k     <- suppressWarnings(as.numeric(input$gamm_k))
    roles <- c(f0 = input$gamm_f0_var, time = input$gamm_time_var, tone = input$gamm_tone_var,
               speaker = input$gamm_speaker_var, item = input$gamm_item_var)
    if (length(k) != 1 || is.na(k) || length(roles) != 5) return(NULL)
    # The terms the fit uses: with one speaker or one item, it leaves theirs
    # out (gamm_re_use())
    use     <- gamm_re_use()
    rs      <- use$rs_type
    rs_item <- use$rs_item
    dur     <- if (!is.null(input$gamm_dur_var) && input$gamm_dur_var != "none") input$gamm_dur_var
    has_speaker <- rs != "none" || use$ri_speaker
    has_item    <- rs_item != "none" || use$ri_item
    d <- gamm_fitted_data(c(roles[c("time", "tone")], if (has_speaker) roles["speaker"],
                            if (has_item) roles["item"], dur), roles[["f0"]])
    if (is.null(d) || !all(roles %in% names(d))) return(NULL)
    n     <- function(role) nrow(unique(d[roles[role]]))
    tones <- n("tone")
    # A smooth, and the same by tone: with difference smooths, the first tone
    # has none of the latter
    and_by_tone <- k * (tones + identical(input$gamm_smooth_type, "separate"))
    random <- function(role, strategy) switch(sub("^(speaker|item)", "group", strategy),
      none       = n(role),   # intercepts
      group      = n(role) * k,
      group_tone = n(c(role, "tone")) * k,
      ref_diff   = n(role) * and_by_tone,
      n(role) * k * tones)
    speakers <- if (has_speaker) random("speaker", rs) else 0
    items    <- if (has_item) random("item", rs_item) else 0
    duration <- if (is.null(dur)) 0 else
      if (isTRUE(input$gamm_dur_by_tone)) tones * (9 + 4 * (k - 1)) else 9
    list(rows = nrow(d), coefs = tones * k + speakers + items + duration)
  }

  # Advice to use the local version, for the online app only
  gamm_online <- function() app_is_online(session$clientData$url_hostname)
  gamm_local_version <- function(...) tags$p(...,
    " ", tags$a(href = local_install_url, target = "_blank", rel = "noopener", "Installation guide"))

  # --- Dynamic warning based on dataset size + model complexity ---
  output$gamm_warning <- renderUI({
    data <- active_data()
    if (is.null(data)) return(NULL)
    n_rows <- nrow(data)
    use_ar1 <- input$gamm_ar1
    dur_var <- input$gamm_dur_var
    dur_by_tone <- !is.null(dur_var) && dur_var != "none" && isTRUE(input$gamm_dur_by_tone)

    if (gamm_online()) {
      size <- gamm_model_size()
      if (!is.null(size) && gamm_needs_local(size$rows, size$coefs, dur_by_tone)) return(tags$div(class = "local-note",
        tags$div(class = "local-note-title", icon("laptop"),
                 " Large model: we recommend the local version"),
        tags$p(sprintf(paste("This model (%s rows, about %s coefficients) may need more memory than the",
                             "online app has (%s). The app would then disconnect, and results you did",
                             "not download would be lost."),
                       format(size$rows, big.mark = ","), format(round(size$coefs), big.mark = ","),
                       online_memory)),
        gamm_local_version("The local version has the same interface and uses your own computer's memory. In R:",
                           tags$br(), tags$code("shinytone::run_app()"), tags$br())))
    }
    # Estimate complexity, from the random smooths the fit uses
    use <- gamm_re_use()
    is_complex_rs <- use$rs_item != "none" ||
      use$rs_type %in% c("speaker_tone", "speaker_by_tone", "ref_diff")
    is_large <- n_rows > 5000
    is_very_large <- n_rows > 20000

    msg <- NULL
    if (is_very_large) {
      msg <- paste0(
        "Very large dataset (", format(n_rows, big.mark = ","), " rows). ",
        "Fitting may take a long time",
        if (dur_by_tone) ", and the duration \u00d7 tone terms make it slower" else "",
        "."
      )
    } else if (is_large && (is_complex_rs || isTRUE(use_ar1) || dur_by_tone)) {
      # The parts of the model that make it slow, as "a, b and c"
      parts <- c(if (is_complex_rs) "complex random effects",
                 if (isTRUE(use_ar1)) "AR1 correction",
                 if (dur_by_tone) "duration \u00d7 tone terms")
      parts <- if (length(parts) > 1)
                 paste(paste(parts[-length(parts)], collapse = ", "), "and", parts[length(parts)])
               else parts
      msg <- paste0(
        "Large dataset (", format(n_rows, big.mark = ","), " rows) with ", parts,
        ". Fitting may take several minutes."
      )
    } else if (is_large) {
      msg <- paste0(
        "Large dataset (", format(n_rows, big.mark = ","), " rows). ",
        "Fitting may take a minute or two."
      )
    }

    if (!is.null(msg)) {
      tags$div(
        style = "background-color: #fff3cd; border: 1px solid #ffc107; padding: 6px 10px; border-radius: 4px; margin-bottom: 8px; font-size: 0.82rem;",
        icon("clock"), " ", msg
      )
    }
  })

  # --- Result storage ---
  gamm_model <- reactiveVal(NULL)
  gamm_fit_obj <- reactiveVal(NULL)   # full shinytone_gamm object (for diagnostics)
  gamm_summary_data <- reactiveVal(NULL)
  gamm_convergence_warning <- reactiveVal(NULL)
  gamm_plot_data <- reactiveVal(NULL)
  gamm_formula_str <- reactiveVal(NULL)
  gamm_rho_val <- reactiveVal(NULL)
  gamm_fitting <- reactiveVal(FALSE)
  gamm_diag_data <- reactiveVal(NULL)  # NULL until the user clicks "Run model diagnostics"
  # The models added to the comparison: a list of `table` (one row per model,
  # from compare_gamm(), with the model's number `id`), the `rho` they share,
  # which is that of Model 1, the `key` of their f0 values, `predictors`, a
  # list with the keys of each model's predictors, `last`, the last number
  # given, and `no`, which tells this comparison from earlier ones. A model
  # keeps its number when others are removed. No models, which are large.
  gamm_comparison <- reactiveVal(NULL)
  gamm_comparison_no <- 0
  # A new file, or new rows from the Start page (data_version: its boxes or
  # columns, discarded tokens, metadata or duration columns), clears the old
  # fit, which was fitted on rows the tab no longer has.
  observeEvent({ input$uploadfile; if (!is.null(data_version)) data_version() }, {
    for (rv in list(gamm_model, gamm_fit_obj, gamm_summary_data, gamm_convergence_warning,
                    gamm_plot_data, gamm_formula_str, gamm_rho_val, gamm_diag_data,
                    gamm_comparison)) rv(NULL)
  }, ignoreInit = TRUE, ignoreNULL = FALSE)

  # The model's terms with the user's column names (.tone_ordT2 ->
  # tone.ordT2, s(.time_norm,.speaker) -> s(time,speaker)). The same one-pass
  # rename as the package's backmap_gamm_terms() (R/gamm.R), which the app
  # cannot call: a column named lexical.tone is put in once and not renamed
  # again. `cols` is the fit's col_names list.
  gamm_user_names <- function(x, cols) {
    tone    <- cols$tone
    speaker <- cols$speaker
    item    <- cols$item
    map <- c(time_norm    = cols$time,
             tone_ord     = if (!is.null(tone)) paste0(tone, ".ord"),
             speaker_tone = if (!is.null(speaker) && !is.null(tone)) paste0(speaker, ".", tone),
             item_tone    = if (!is.null(item) && !is.null(tone)) paste0(item, ".", tone),
             tone         = tone,
             speaker      = speaker,
             item         = item,
             duration     = cols$duration)
    x <- as.character(x)
    ok <- !is.na(x)
    if (!length(map) || !any(ok)) return(x)
    pat <- paste0("(?<=^|[:(, ])\\.(", paste(names(map), collapse = "|"), ")")
    # bam(discrete = TRUE) can name a ti() term with its duration margin
    # first. It is written with time first, as in the Model formula.
    y <- gsub("ti(.duration,.time_norm)", "ti(.time_norm,.duration)", x[ok], fixed = TRUE)
    m <- gregexpr(pat, y, perl = TRUE)
    regmatches(y, m) <- lapply(regmatches(y, m), function(hit)
      unname(map[substring(hit, 2L)]))
    x[ok] <- y
    x
  }

  # --- Core computation ---
  observeEvent(input$gamm_button, {
    req(active_data())
    req(input$gamm_token_var, input$gamm_time_var,
        input$gamm_speaker_var, input$gamm_tone_var,
        input$gamm_f0_var, input$gamm_item_var)

    progress_id <- showNotification(
      tagList(icon("spinner", class = "fa-spin"),
              " Fitting GAMM model and running diagnostics... This may take a while."),
      duration = NULL, closeButton = FALSE, type = "message"
    )
    on.exit(removeNotification(progress_id), add = TRUE)

    gamm_convergence_warning(NULL)
    gamm_rho_val(NULL)
    gamm_diag_data(NULL)   # stale diagnostics belong to the previous fit

    # The random effects as the fit uses them: no speaker terms with one
    # speaker, no item terms with one item (the note under them says so)
    use <- gamm_re_use()
    # Map the radio-button random-smooth strategy onto the package API.
    rs_type    <- use$rs_type
    rs_for_pkg <- if (rs_type %in% c("speaker", "speaker_tone",
                                     "speaker_by_tone", "ref_diff"))
                    rs_type
                  else
                    "none"

    dur_var <- input$gamm_dur_var
    use_dur <- !is.null(dur_var) && dur_var != "none"

    # All preparation, formula construction, fitting (and optional AR1
    # refit) lives in the package function fit_gamm() (R/gamm.R).
    fit <- tryCatch(
      fit_gamm(
        active_data(),
        f0       = input$gamm_f0_var,
        time     = input$gamm_time_var,
        token    = input$gamm_token_var,
        tone     = input$gamm_tone_var,
        speaker  = input$gamm_speaker_var,
        item     = input$gamm_item_var,
        duration = if (use_dur) dur_var else NULL,
        k                        = as.integer(input$gamm_k),
        bs                       = input$gamm_bs,
        smooth_type              = input$gamm_smooth_type,
        random_intercept_speaker = use$ri_speaker,
        random_intercept_item    = use$ri_item,
        random_smooth            = rs_for_pkg,
        use_ar1                  = isTRUE(input$gamm_ar1),
        duration_by_tone         = use_dur && isTRUE(input$gamm_dur_by_tone),
        random_smooth_item       = use$rs_item
      ),
      error = function(e) {
        showNotification(paste("Model fitting error:", e$message),
                         type = "error", duration = 10)
        NULL
      }
    )
    if (is.null(fit)) return()

    model <- fit$model

    if (!is.null(fit$convergence_warning)) {
      gamm_convergence_warning(fit$convergence_warning)
    }
    if (!is.null(fit$rho)) gamm_rho_val(fit$rho)

    gamm_formula_str(fit$formula_str)
    gamm_model(model)
    gamm_fit_obj(fit)

    # --- Extract summary tables ---
    # Name-cleaning back to user's column names is UI-specific so it stays
    # here rather than in the package function.
    model_sum <- summary(model)
    p_table <- as.data.frame(model_sum$p.table)
    p_table <- tibble::rownames_to_column(p_table, var = "Term")
    p_table$Term <- gamm_user_names(p_table$Term, fit$col_names)

    s_table <- as.data.frame(model_sum$s.table)
    s_table <- tibble::rownames_to_column(s_table, var = "Smooth")
    s_table$Smooth <- gamm_user_names(s_table$Smooth, fit$col_names)

    # Above the results, what the note under the random effects said the fit
    # leaves out
    g <- use$groups
    groups_note <- c(
      if (length(use$out_speaker)) paste0(
        "There ", if (g$speakers == 0) "are " else "is ", gamm_one(g$speakers, "speaker"),
        ", so the model has no speaker random effects.",
        if (g$speakers == 1) " The results are for this speaker only."),
      if (length(use$out_item)) paste0(
        "There ", if (g$items == 0) "are " else "is ", gamm_one(g$items, "item"),
        ", so the model has no item random effects."))
    gamm_summary_data(list(p_table = p_table, s_table = s_table,
                           groups_note = if (length(groups_note)) paste(groups_note, collapse = " ")))

    # Population-level per-tone predictions, computed by predict_gamm()
    # which knows the smooth_type / random_smooth / duration setup. An error
    # here shows a notification and leaves no curves; it must not end the
    # session.
    plot_df <- tryCatch(
      predict_gamm(fit, n = 200),
      error = function(e) {
        showNotification(paste("The model was fitted, but its curves could not be predicted:",
                               conditionMessage(e)),
                         type = "error", duration = 10)
        NULL
      }
    )
    # Summarise reads one numeral per syllable: a fit whose tone is the same
    # on every syllable of each word, on an axis that puts each syllable on
    # 0-1, so that each tone's curve pools them, is marked "pooled" and
    # refused there. A Tone that gives each syllable's place in its word
    # (T1T4_1, T1T4_2) is marked "word_tones", with the data's labels:
    # Summarise shows the syllables of each word tone in sequence and joins
    # their numerals (fit_word_marks(), global.R). A sequential axis
    # (<set>_tseq, <set>_tbound) keeps a word's syllables in sequence.
    plot_df <- fit_word_marks(plot_df, active_data(), input$gamm_time_var,
                              input$gamm_token_var, input$gamm_tone_var,
                              sequential = identical(attr(plot_df, "time_axis"), "sequential"))
    # Stored with these marks: the menu above the plot lists word tones by
    # "word_tones" (pred_tone_menu(), global.R)
    gamm_plot_data(plot_df)
    if (!is.null(gamm_pred_data)) gamm_pred_data(plot_df)

    # Diagnostics are NOT run automatically: diagnose_gamm() (k-check,
    # per-token ACF, concurvity) is not free, so running it on every fit would
    # slow the fit down. gamm_diag_data() was reset to NULL at the start of
    # this fit; the user runs diagnostics on demand via the sidebar button.
  })

  # ==========================================================================
  # Model comparison
  # --------------------------------------------------------------------------
  # The user adds the fitted model to a table, changes a setting, fits again
  # and adds that one too. compare_gamm() (R/gamm.R) gives each model's AIC at
  # the AR1 value of the first model in the table, which means a refit when
  # the model's own value differs.
  # ==========================================================================
  # The number of this fit's model in the comparison, or NULL. The same terms
  # with other tone labels, say, are another model.
  gamm_compared_as <- function(fit, cmp) {
    if (is.null(fit) || is.null(cmp) || !identical(fit$data_key, cmp$key)) return(NULL)
    same <- which(cmp$table$formula == fit$formula_str &
                    vapply(cmp$predictors, identical, NA, fit$predictor_keys))
    if (length(same)) cmp$table$id[same[1]]
  }
  gamm_formula_terms <- function(f) strsplit(sub("^.*? ~ ", "", f, perl = TRUE), " + ", fixed = TRUE)[[1]]
  gamm_aic_text <- function(x) formatC(x, format = "f", digits = 1, big.mark = ",")
  # To the digit shown: one model written in two ways has two AICs that differ
  # by rounding error
  gamm_lowest_aic <- function(aic) round(aic - min(aic), 1) == 0

  # One card for each model in the comparison: its AIC, a cross to remove it,
  # and its terms on a click. `now` is the number of the model on the page.
  gamm_model_cards <- function(cmp, now) {
    tab    <- cmp$table
    delta  <- tab$AIC - min(tab$AIC)
    lowest <- gamm_lowest_aic(tab$AIC)
    notes  <- gamm_comparison_notes(cmp)
    lapply(seq_len(nrow(tab)), function(i) {
      id    <- tab$id[i]
      terms <- gamm_formula_terms(tab$formula[i])
      open  <- paste("gamm_compare_open", cmp$no, id, sep = "_")
      tags$div(class = paste("gamm-model-card", if (nrow(tab) > 1 && lowest[i]) "lowest"),
        tags$details(
          # An opened card stays open when the cards are drawn again
          open = if (isTRUE(isolate(input[[open]]))) NA,
          ontoggle = sprintf("Shiny.setInputValue('%s', this.open)", open),
          tags$summary(
            tags$span(class = "name", paste("Model", id)),
            if (identical(id, now)) tags$span(class = "now", "current"),
            tags$div(class = "aic", paste("AIC", gamm_aic_text(tab$AIC[i])),
              if (nrow(tab) > 1) if (lowest[i]) "(lowest)" else sprintf("(+%s)", gamm_aic_text(delta[i])))),
          tags$div(class = "terms",
            tags$div(paste(sub(" ~ .*$", "", tab$formula[i]), "~", terms[1])),
            lapply(terms[-1], function(x) tags$div(paste("+", x))),
            lapply(notes[[i]], function(x) tags$p(style = "margin: 6px 0 0; color: #8a6d00;", x)))),
        tags$button(type = "button", class = "remove", title = "Remove",
          `aria-label` = paste("Remove Model", id),
          onclick = sprintf("Shiny.setInputValue('gamm_compare_remove', %d, {priority: 'event'})", id),
          HTML("&times;")))
    })
  }

  output$gamm_compare_add_ui <- renderUI({
    fit <- gamm_fit_obj()
    cmp <- gamm_comparison()
    now <- gamm_compared_as(fit, cmp)
    # The fit on the page has AR1 and the comparison has none, or the reverse
    other_ar1 <- !is.null(now) && (is.null(fit$rho) || fit$rho == 0) != (cmp$rho == 0)
    button <- actionButton("gamm_compare_add", "Add this model", icon = icon("plus"))
    if (is.null(fit) || !is.null(now)) button <- tagAppendAttributes(button, disabled = NA)
    tagList(
      tags$hr(),
      h5("Model comparison"),
      tags$p(style = "font-size: 0.8rem; color: #555; margin: 4px 0 8px;",
        "Add this model, change a setting, fit again and add that model too.",
        if (is.null(cmp)) tagList("The section ", tags$strong("Model comparison"),
                                  " on the right then compares them by AIC.")
        else tagList(
          "Click a model to see its terms. The section ",
          tags$a(href = "#", style = "color: #2c5f4f; text-decoration: underline;",
                 onclick = paste0("document.getElementById('gamm_compare_ui').scrollIntoView(",
                                  "{behavior: 'smooth', block: 'start'}); return false;"),
                 "Model comparison"),
          " on the right shows how the models differ.")),
      if (!is.null(cmp)) gamm_model_cards(cmp, if (!other_ar1) now),
      button,
      if (is.null(fit) || !is.null(now))
        tags$p(style = "font-size: 0.8rem; color: #6b6b6b; margin-top: 4px;", role = "status",
          if (is.null(fit)) "Fit a model first to compare models."
          else if (other_ar1) sprintf(paste("Model %d has the same terms. The comparison uses one AR1 value for all",
                                            "models, so the AR1 setting makes no difference there."), now)
          else sprintf("The current model is added as Model %d.", now))
    )
  })

  observeEvent(input$gamm_compare_add, {
    fit <- gamm_fit_obj()
    req(fit)
    cmp <- gamm_comparison()
    say <- function(text, type = "message", duration = 6)
      showNotification(text, type = type, duration = duration)
    if (!is.null(cmp)) {
      if (!identical(fit$data_key, cmp$key)) {
        say(paste("This model is fitted to other f0 values, rows or tokens than the models in the",
                  "comparison, so AIC cannot compare them. Clear the comparison to start a new one."),
            "warning", 10)
        return()
      }
      if (!is.null(gamm_compared_as(fit, cmp))) return()   # the sidebar says so
    }
    own   <- if (is.null(fit$rho)) 0 else fit$rho
    rho   <- if (is.null(cmp)) own else cmp$rho
    if (abs(own - rho) >= 1e-10) {
      progress_id <- showNotification(
        tagList(icon("spinner", class = "fa-spin"),
                " Fitting this model again with the AR1 value of Model 1..."),
        duration = NULL, closeButton = FALSE, type = "message")
      on.exit(removeNotification(progress_id), add = TRUE)
      # Give back unused memory first, as for the diagnostics
      gc(FALSE)
    }
    row <- tryCatch(
      withCallingHandlers(compare_gamm(fit, rho = rho), warning = function(w) {
        say(paste("Warning from the fit for the comparison:", conditionMessage(w)), "warning", 10)
        invokeRestart("muffleWarning")
      }),
      error = function(e) {
        say(paste("The model could not be compared:", conditionMessage(e)), "error", 10)
        NULL
      })
    if (is.null(row)) return()
    if (is.null(cmp)) gamm_comparison_no <<- gamm_comparison_no + 1
    id  <- if (is.null(cmp)) 1L else cmp$last + 1L
    tab <- rbind(cmp$table, cbind(id = id, row[c("formula", "df", "AIC")]))
    gamm_comparison(list(table = tab, rho = rho, key = fit$data_key, last = id, no = gamm_comparison_no,
                         predictors = c(cmp$predictors, list(fit$predictor_keys))))
  })

  # The cross on a model's card
  observeEvent(input$gamm_compare_remove, {
    cmp  <- gamm_comparison()
    keep <- !cmp$table$id %in% input$gamm_compare_remove
    if (!any(keep)) return(gamm_comparison(NULL))
    cmp$table      <- cmp$table[keep, , drop = FALSE]
    cmp$predictors <- cmp$predictors[keep]
    gamm_comparison(cmp)
  })

  observeEvent(input$gamm_compare_clear, gamm_comparison(NULL))

  # What a model adds to the first model in the table and leaves out, as two
  # sets of terms. NULL when the f0 column or more than half of the first
  # model's terms differ, as with another k or smooth type: the whole formula
  # then says more.
  gamm_formula_change <- function(formula, first) {
    f0    <- function(f) sub(" ~ .*$", "", f)
    a <- gamm_formula_terms(first)
    b <- gamm_formula_terms(formula)
    # A term is in the formula twice when Speaker and Item are one column
    minus  <- function(x, y) x[!make.unique(x) %in% make.unique(y)]
    change <- list(added = minus(b, a), removed = minus(a, b))
    if (f0(formula) != f0(first) || length(change$removed) > length(a) / 2) NULL else change
  }

  # Columns that both models use and that differ in their values, as a tone
  # column does after tokens were relabelled in Curate
  gamm_values_change <- function(keys, first) {
    both <- intersect(names(keys), names(first))
    both[keys[both] != first[both]]
  }

  # For each model, the columns whose values differ from the first model in
  # the table or from a model above with the same formula
  gamm_comparison_notes <- function(cmp) {
    formula <- cmp$table$formula
    lapply(seq_along(formula), function(i) {
      refs <- if (i > 1) unique(c(1, which(formula[seq_len(i - 1)] == formula[i])))
      unlist(lapply(refs, function(j) {
        cols <- gamm_values_change(cmp$predictors[[i]], cmp$predictors[[j]])
        if (length(cols))
          sprintf("Other values than in Model %d: %s", cmp$table$id[j], paste(cols, collapse = ", "))
      }))
    })
  }

  output$gamm_compare_download <- downloadHandler(
    filename = function() paste0(input$gamm_filename, "_comparison.csv"),
    content = function(file) {
      cmp <- gamm_comparison()
      req(cmp)
      tab <- cmp$table
      write.csv(data.frame(
        model     = paste("Model", tab$id),
        formula   = tab$formula,
        df        = tab$df,
        AIC       = tab$AIC,
        delta_AIC = tab$AIC - min(tab$AIC),
        rho       = cmp$rho,
        note      = vapply(gamm_comparison_notes(cmp), paste, "", collapse = "; ")),
        file, row.names = FALSE)
      showNotification(paste("Table saved as", paste0(input$gamm_filename, "_comparison.csv")),
                       type = "message", duration = 4)
    }
  )

  output$gamm_compare_ui <- renderUI({
    cmp <- gamm_comparison()
    if (is.null(cmp)) return(NULL)
    tab   <- cmp$table
    notes <- gamm_comparison_notes(cmp)
    delta <- tab$AIC - min(tab$AIC)
    lowest <- gamm_lowest_aic(tab$AIC)
    code  <- "font-family: monospace; font-size: 0.8rem; white-space: normal; word-break: break-word;"
    th    <- function(..., align = "right") tags$th(
      style = sprintf("padding: 4px 10px; border-bottom: 2px solid #ddd; text-align: %s;", align), ...)
    td    <- function(..., align = "right") tags$td(
      style = sprintf("padding: 6px 10px; border-bottom: 1px solid #eee; vertical-align: top; text-align: %s;", align), ...)
    number <- gamm_aic_text
    body  <- lapply(seq_len(nrow(tab)), function(i) {
      change <- if (i > 1) gamm_formula_change(tab$formula[i], tab$formula[1])
      other  <- lapply(notes[[i]], function(x)
        tags$div(style = "font-size: 0.8rem; color: #8a6d00;", x))
      what <- if (is.null(change)) tagList(tags$div(style = code, tab$formula[i]), other)
              else tagList(
                tags$div(style = "font-size: 0.8rem; color: #666;", sprintf("Model %d, with these changes:", tab$id[1])),
                lapply(change$removed, function(x) tags$div(style = paste(code, "color: #a94452;"), paste("\u2212", x))),
                lapply(change$added,   function(x) tags$div(style = paste(code, "color: #2f7f69;"), paste("+", x))),
                other)
      tags$tr(style = if (nrow(tab) > 1 && lowest[i]) "background: #f0faf6; font-weight: 600;",
        td(align = "left", tags$span(style = "white-space: nowrap;", paste("Model", tab$id[i]))),
        td(align = "left", what), td(number(tab$df[i])), td(number(tab$AIC[i])), td(number(delta[i])))
    })
    tagList(
      tags$h4(style = "margin-top: 18px;", "Model comparison"),
      tags$div(style = "overflow-x: auto;",
        tags$table(style = "border-collapse: collapse; font-size: 0.86rem; max-width: 900px; width: 100%;",
          tags$thead(tags$tr(th("Model", align = "left"), th("Terms", align = "left"),
                             th("df"), th("AIC"), th("\u0394AIC"))),
          tags$tbody(body))),
      tags$p(style = "font-size: 0.82rem; color: #777; margin: 6px 0 8px; max-width: 800px;",
        paste(c(
          if (nrow(tab) == 1) "Change a setting, fit again and add that model to compare the two.",
          if (cmp$rho == 0)
            paste("Model 1, the first one added, has no AR1 correction, so every model here is compared",
                  "without one. To compare them with it, clear the comparison and start with a model that",
                  "has it.")
          else sprintf(paste("Every model here uses the AR1 value of Model 1, the first one added (rho = %s),",
                             "because a different value changes AIC on its own."), format(round(cmp$rho, 4))),
          "Lower AIC is better (shaded). \u0394AIC is the difference from the lowest, and df is the effective",
          "degrees of freedom."), collapse = " ")),
      tags$p(style = "font-size: 0.82rem; color: #777; margin: 0 0 8px; max-width: 800px;",
        tags$strong("AIC can favour a larger model when there is no effect."),
        " The models have no term for single tokens, so differences between tokens can pass for effects of",
        " their item or duration. With item labels or durations shuffled in the sample data, random smooths",
        " for items (", tags$code("ipa", .noWS = "outside"), ") still won by up to 109 points and Duration \u00d7 tone by up to 266.",
        " The random effects should also follow from the design of the study."),
      tags$div(style = "display: flex; flex-wrap: wrap; gap: 8px;",
        downloadButton("gamm_compare_download", "Download table (CSV)"),
        actionButton("gamm_compare_clear", "Clear comparison", icon = icon("eraser")))
    )
  })

  # ==========================================================================
  # Model diagnostics
  # --------------------------------------------------------------------------
  # Diagnostics are computed on demand when the user clicks the sidebar
  # "Run model diagnostics" button (not automatically, to keep fits fast).
  # Diagnostics mirror
  # mgcv::gam.check(): residual behaviour (Q-Q, residuals vs fitted, histogram,
  # observed vs fitted), the basis-dimension (k) check, and residual
  # autocorrelation (which motivates the AR1 option). The heavy lifting lives
  # in the package function diagnose_gamm() (R/gamm.R); this section only turns
  # its numeric output into tables and ggplots.
  # ==========================================================================

  # --- Sidebar diagnostics section (always shown; the button is disabled
  #     until a model exists, so users can see the control before fitting). ---
  output$gamm_diagnose_ui <- renderUI({
    has_fit <- !is.null(gamm_model())
    tagList(
      tags$hr(),
      h5("Model diagnostics"),
      tags$p(style = "font-size: 0.8rem; color: #555; margin: 4px 0 8px;",
        "Check residual normality, whether the basis dimension ", tags$em("k"),
        " is large enough, and leftover autocorrelation. Run once a model is ",
        "fitted (kept separate from fitting so the fit itself stays fast)."),
      if (has_fit && gamm_online() &&
          gamm_needs_local(nrow(gamm_model()$model), length(stats::coef(gamm_model())),
                           isTRUE(gamm_fit_obj()$duration_by_tone)))
        tags$div(class = "local-note",
          gamm_local_version(tags$strong("Download your plots and model first."),
            sprintf(paste(" The diagnostics need more memory than the fit. For this model they may exceed",
                          "what the online app has (%s), and the app would disconnect."), online_memory),
            " The local version uses your own computer's memory.")),
      if (has_fit) {
        actionButton("gamm_diagnose", "Run model diagnostics", icon = icon("stethoscope"))
      } else {
        tagList(
          tagAppendAttributes(
            actionButton("gamm_diagnose", "Run model diagnostics",
                         icon = icon("stethoscope")),
            disabled = NA
          ),
          tags$p(style = "font-size: 0.8rem; color: #888; margin-top: 4px;",
            "Fit a model first to enable diagnostics.")
        )
      }
    )
  })

  # --- Compute diagnostics on demand ---
  observeEvent(input$gamm_diagnose, {
    req(gamm_fit_obj())
    progress_id <- showNotification(
      tagList(icon("spinner", class = "fa-spin"), " Computing diagnostics... A large model can take a minute or more."),
      duration = NULL, closeButton = FALSE, type = "message"
    )
    on.exit(removeNotification(progress_id), add = TRUE)

    # Give back the memory the fit is done with first: a server allows the app
    # a fixed amount (1 GB on shinyapps.io) and closes it above that.
    gc(FALSE)
    diag <- tryCatch(
      diagnose_gamm(gamm_fit_obj()),
      error = function(e) {
        showNotification(paste("Diagnostics error:", e$message),
                         type = "error", duration = 10)
        NULL
      }
    )
    gamm_diag_data(diag)
  })

  # --- Shared ggplot builders (used by both the on-screen plots and the
  #     downloaded image) ---
  # No complete theme, as in gamm_prediction_plot(): with theme_bw() here,
  # thematic shrank the tick labels until they could not be read.
  gamm_diag_theme <- function()
    theme(plot.title = element_text(size = 14), axis.title = element_text(size = 13),
          axis.text = element_text(size = 11))
  gamm_diag_resid_grobs <- function(diag) {
    rdf <- diag$resid_df
    base_theme <- gamm_diag_theme()
    pt_col <- "#2c6e91"; line_col <- "#c0392b"

    p_qq <- ggplot(rdf, aes(sample = residual)) +
      stat_qq(size = 0.7, alpha = 0.45, colour = pt_col) +
      stat_qq_line(colour = line_col, linewidth = 0.7) +
      labs(title = "Q–Q plot of residuals",
           x = "Theoretical quantiles", y = "Deviance residuals") +
      base_theme
    p_rf <- ggplot(rdf, aes(x = fitted, y = residual)) +
      geom_hline(yintercept = 0, colour = line_col, linewidth = 0.6) +
      geom_point(size = 0.7, alpha = 0.35, colour = pt_col) +
      labs(title = "Residuals vs fitted",
           x = "Fitted values", y = "Deviance residuals") +
      base_theme
    p_hist <- ggplot(rdf, aes(x = residual)) +
      geom_histogram(bins = 40, fill = "#78c2ad", colour = "white",
                     linewidth = 0.2) +
      labs(title = "Histogram of residuals",
           x = "Deviance residuals", y = "Count") +
      base_theme
    p_of <- ggplot(rdf, aes(x = fitted, y = observed)) +
      geom_abline(slope = 1, intercept = 0, colour = line_col, linewidth = 0.6) +
      geom_point(size = 0.7, alpha = 0.35, colour = pt_col) +
      labs(title = "Observed vs fitted",
           x = "Fitted values", y = "Observed values") +
      base_theme
    list(p_qq, p_rf, p_hist, p_of)
  }

  gamm_diag_acf_ggplot <- function(diag) {
    adf <- diag$acf
    ci  <- diag$acf_ci
    title <- if (isTRUE(diag$acf_whitened))
               "ACF of AR1-whitened residuals (per token)"
             else if (isTRUE(diag$acf_grouped))
               "Autocorrelation of residuals (per token)"
             else
               "Autocorrelation of residuals (ACF)"
    p <- ggplot(adf, aes(x = lag, y = acf)) +
      geom_hline(yintercept = 0, colour = "#888", linewidth = 0.5) +
      geom_segment(aes(xend = lag, yend = 0), colour = "#2c6e91", linewidth = 0.8) +
      labs(title = title, x = "Lag", y = "ACF") +
      gamm_diag_theme()
    if (!is.na(ci)) {
      p <- p + geom_hline(yintercept = c(-ci, ci), linetype = "dashed",
                          colour = "#c0392b", linewidth = 0.6)
    }
    p
  }

  # The new page comes first, for the font (gamm_draw_aligned() says why)
  gamm_draw_diag <- function(plots, ...) {
    grid::grid.newpage()
    gridExtra::grid.arrange(grobs = plots, ..., newpage = FALSE)
  }

  # --- Residual panel (2x2 grid) ---
  output$gamm_diag_resid_plot <- renderPlot({
    req(gamm_diag_data())
    gamm_draw_diag(gamm_diag_resid_grobs(gamm_diag_data()), ncol = 2)
  }, width = 800, height = 560)

  # --- Residual ACF ---
  output$gamm_diag_acf_plot <- renderPlot({
    req(gamm_diag_data())
    gamm_diag_acf_ggplot(gamm_diag_data())
  }, width = 800, height = 260)

  # What the k check says, under its table: `kc` is the table and `duration`
  # the name of the duration column. The p-value of mgcv::k.check() comes from
  # random shuffles. On the sample data with k = 10, where a higher k hardly
  # changes the contours, a duration term was flagged in some runs of one
  # model and not in others, and k = 5, which is too low, was mostly missed.
  # So the text asks for a refit with a higher k, and k for duration, which
  # the sidebar does not set, has advice of its own.
  gamm_k_message <- function(kc, duration = NULL) {
    low  <- as.character(kc$Smooth[kc$k_flag %in% "low"])
    args <- strsplit(sub("^[a-z]+[(](.*)[)].*$", "\\1", low), ",", fixed = TRUE)
    dur  <- vapply(args, function(x) any(trimws(x) %in% duration), NA)
    box  <- function(border, fill, ...) tags$div(role = "status",
      style = sprintf(paste("background-color: %s; border: 1px solid %s; padding: 6px 10px; border-radius: 4px;",
                            "margin-top: 8px; font-size: 0.84rem;"), fill, border), ...)
    if (!length(low)) return(box("#b7e4c7", "#eafaf1", icon("check"),
      " No smooth is flagged: none has a k-index below 1 with a p-value below 0.05. The check can miss a k that",
      " is too low. If in doubt, raise k in the sidebar, refit and see whether the contours change."))
    shown <- if (length(low) > 4) low[1:3] else low
    named <- lapply(seq_along(shown), function(i)
      tagList(if (i > 1) if (i == length(low)) " and " else ", ", tags$code(shown[i], .noWS = "outside")))
    box("#ecd48a", "#fff8e1", icon("circle-info"),
      tags$strong(" The check flags k for ", named,
                  if (length(low) > length(shown)) sprintf(" and %d more.", length(low) - length(shown)) else "."),
      " The k-index is below 1 and the p-value is below 0.05. This can happen by chance. The check shuffles the",
      " residuals at random, so another run can give another result.",
      if (any(!dur)) paste(" To test k for time, raise it in the sidebar, refit and compare the contours.",
                           "If they hardly change, k was high enough."),
      if (any(dur)) paste(" The k in the sidebar is for time, and the app has no setting for the k of duration.",
                          "If the edf of a duration term is well below k', its k is most likely high enough.",
                          "Otherwise, raise it in the code from Show R code."))
  }

  # --- Diagnostics main-panel container (tables + plot slots + guide) ---
  output$gamm_diagnostics <- renderUI({
    diag <- gamm_diag_data()
    if (is.null(diag)) {
      msg <- if (is.null(gamm_fit_obj()))
        "Fit a GAMM, then click “Run model diagnostics” in the sidebar to check residuals, the basis dimension k, and leftover autocorrelation."
      else
        "Click “Run model diagnostics” in the sidebar to compute the residual, k, and autocorrelation checks for the current fit."
      return(tags$p(style = "color: #777; font-size: 0.9rem; margin-top: 8px;", msg))
    }

    th_style   <- "padding: 4px 10px; border-bottom: 2px solid #ddd; text-align: center;"
    td_style   <- "padding: 4px 10px; text-align: center;"
    td_left    <- "padding: 4px 10px; text-align: left; font-family: monospace; font-size: 0.82rem;"

    # ---- Basis-dimension (k) check table ----
    kc <- diag$k_check
    k_block <- if (is.null(kc)) {
      tags$p(style = "color: #777; font-size: 0.86rem;",
        "The basis-dimension check could not be computed for this model.")
    } else {
      disp_cols <- intersect(c("k'", "edf", "k-index", "p-value"), names(kc))
      fmt_k <- function(cn, val) {
        if (is.na(val)) return("–")
        if (cn == "k'") return(formatC(round(as.numeric(val)), format = "d"))
        if (cn == "edf") return(formatC(as.numeric(val), format = "f", digits = 2))
        if (cn == "p-value") {
          v <- as.numeric(val)
          return(if (v < 0.0001) formatC(v, format = "e", digits = 2)
                 else formatC(v, format = "f", digits = 4))
        }
        formatC(as.numeric(val), format = "f", digits = 3)
      }
      header <- tags$tr(
        tags$th(style = paste0(th_style, "text-align:left;"), "Smooth"),
        lapply(disp_cols, function(cn) {
          nm <- if (cn == "p-value") "p-value" else cn
          tags$th(style = th_style, nm)
        }),
        tags$th(style = th_style, "flag")
      )
      body <- lapply(seq_len(nrow(kc)), function(i) {
        row  <- kc[i, ]
        flag <- row$k_flag
        row_bg  <- if (identical(flag, "low")) "background-color: #fdecea;" else ""
        txt_col <- if (identical(flag, "na")) "color: #9a9a9a;" else ""
        tags$tr(style = row_bg,
          tags$td(style = paste0(td_left, txt_col), as.character(row$Smooth)),
          lapply(disp_cols, function(cn)
            tags$td(style = paste0(td_style, txt_col), fmt_k(cn, row[[cn]]))),
          tags$td(style = td_style,
            if (identical(flag, "low"))
              tags$span(style = "color: #c0392b; font-weight: 600;",
                        icon("triangle-exclamation"), " k low?")
            else if (identical(flag, "ok"))
              tags$span(style = "color: #2e7d32;", icon("check"))
            else tags$span(style = "color: #bbb;", "–"))
        )
      })
      tagList(
        tags$table(
          style = "margin-top: 6px; border-collapse: collapse; font-size: 0.86rem; width: 100%;",
          tags$thead(header),
          tags$tbody(body)
        ),
        gamm_k_message(kc, gamm_fit_obj()$col_names$duration)
      )
    }

    # ---- Concurvity table (advanced, collapsible) ----
    cc <- diag$concurvity
    conc_block <- if (is.null(cc)) {
      NULL
    } else {
      term_cols <- setdiff(names(cc), "Measure")
      colour_cell <- function(v) {
        vn <- suppressWarnings(as.numeric(v))
        col <- if (is.na(vn)) "" else if (vn >= 0.8) "color:#c0392b; font-weight:600;"
               else if (vn >= 0.5) "color:#c07a00;" else "color:#2e7d32;"
        list(txt = if (is.na(vn)) "–" else formatC(vn, format = "f", digits = 2),
             style = col)
      }
      header <- tags$tr(
        tags$th(style = paste0(th_style, "text-align:left;"), "Measure"),
        lapply(term_cols, function(cn) tags$th(style = th_style, cn))
      )
      body <- lapply(seq_len(nrow(cc)), function(i) {
        row <- cc[i, ]
        tags$tr(
          tags$td(style = td_left, as.character(row$Measure)),
          lapply(term_cols, function(cn) {
            cell <- colour_cell(row[[cn]])
            tags$td(style = paste0(td_style, cell$style), cell$txt)
          })
        )
      })
      tags$details(
        style = "margin-top: 14px; background: #f7f9fb; border: 1px solid #e1e9f2; border-radius: 6px; padding: 6px 12px 10px;",
        tags$summary(style = "cursor: pointer; font-weight: 700; color: #2c5d80;",
                     "Concurvity (advanced)"),
        tags$p(style = "font-size: 0.83rem; color: #555; margin: 8px 0 4px;",
          HTML("Concurvity is the smooth-term analogue of collinearity (0 = independent, 1 = fully confounded). Values near 1 mean a smooth is nearly reproducible from the others, so its individual estimate and p-value are unreliable. High concurvity between the population time smooths and the by-speaker or by-item random smooths is common and usually harmless; treat it as a caution, not a failure.")),
        tags$div(style = "overflow-x: auto;",
          tags$table(
            style = "margin-top: 4px; border-collapse: collapse; font-size: 0.84rem; width: 100%;",
            tags$thead(header),
            tags$tbody(body)))
      )
    }

    # ---- ACF section note (AR1- and grouping-aware) ----
    acf_note <- if (isTRUE(diag$acf_whitened)) {
      tags$div(
        style = "font-size: 0.84rem; color: #555; margin: 2px 0 8px;",
        HTML(sprintf("An AR1 correction was applied (rho = %s). The ACF below is computed on the <strong>AR1-whitened residuals, per token</strong>, so it shows whether the correction worked: if it did, the lag-1 bar should now sit <em>inside</em> the dashed band. Bars still poking well outside it mean autocorrelation remains. Consider a different structure.",
                     formatC(diag$rho, format = "f", digits = 3))))
    } else if (isTRUE(diag$acf_grouped)) {
      tags$div(
        style = "font-size: 0.84rem; color: #555; margin: 2px 0 8px;",
        HTML("Computed <strong>per token</strong>, as <code>itsadug::acf_resid</code> does: autocorrelation within tokens is pooled across tokens, so token boundaries don't distort the low lags. Bars decaying slowly across lags (rather than dropping inside the dashed band after lag 1) indicate temporal autocorrelation; enable <strong>AR1 correction</strong> in the sidebar and refit."))
    } else {
      tags$div(
        style = "font-size: 0.84rem; color: #555; margin: 2px 0 8px;",
        HTML("Bars decaying slowly across lags (rather than dropping inside the dashed band after lag 1) indicate temporal autocorrelation. If you see that, enable <strong>AR1 correction</strong> in the sidebar and refit."))
    }

    tagList(
      tags$hr(),
      tags$h4(icon("stethoscope"), " Model diagnostics"),

      guide_box("How to read these diagnostics",
        tags$ul(style = "margin-bottom: 0; padding-left: 18px;",
          tags$li(tags$strong("Basis dimension (k):"),
            " a k-index below 1 with a small p-value hints that the ", tags$em("k"), " of a smooth is too low,",
            " most of all when its ", tags$em("edf"), " is also close to ", tags$em("k'", .noWS = "after"),
            ". It is not proof. The p-value comes from random shuffles, so the flag can come and go, and the check can",
            " miss a ", tags$em("k"), " that is too low. The better test is to raise ", tags$em("k", .noWS = "after"),
            ", refit and see whether the contours change. Random-effect terms (by-speaker / by-item) are not checked this way."),
          tags$li(tags$strong("Q–Q plot:"),
            " residuals should fall along the red line. Systematic curvature at the tails signals non-normal residuals."),
          tags$li(tags$strong("Residuals vs fitted:"),
            " should be a flat, patternless band around zero. A funnel shape means non-constant variance."),
          tags$li(tags$strong("Histogram:"),
            " should look roughly bell-shaped and centred on zero."),
          tags$li(tags$strong("Observed vs fitted:"),
            " points should hug the red 1:1 line; scatter reflects unexplained variation."),
          tags$li(tags$strong("Residual ACF:"),
            " checks for leftover temporal autocorrelation, computed per token. Without AR1 it motivates turning the correction on; with AR1 it shows the whitened residuals so you can confirm the correction worked.")),
        open = FALSE),

      tags$h5(style = "margin-top: 14px;", "Basis dimension check (k)"),
      k_block,

      tags$h5(style = "margin-top: 16px;", "Residual checks"),
      tags$div(class = "plot-spinner-wrap",
        plotOutput("gamm_diag_resid_plot", height = "560px", width = "800px"),
        tags$div(class = "plot-spinner")
      ),

      tags$h5(style = "margin-top: 16px;", "Residual autocorrelation"),
      acf_note,
      tags$div(class = "plot-spinner-wrap",
        plotOutput("gamm_diag_acf_plot", height = "260px", width = "800px"),
        tags$div(class = "plot-spinner")
      ),
      tags$div(style = "margin: 6px 0 12px;",
        downloadButton("gamm_diag_download", "Download diagnostic plots")),

      conc_block
    )
  })

  # The lab notes that say the repeated-smooths warning can be ignored
  gamm_wieling_url <- "https://www.let.rug.nl/wieling/Statistics/GAM-Intro/lab/#comparing-faith-and-fate"

  # --- Summary box ---
  output$gamm_summary <- renderUI({
    req(gamm_summary_data())
    sum_data <- gamm_summary_data()
    p_table <- sum_data$p_table
    s_table <- sum_data$s_table
    model <- gamm_model()
    warn_msg <- gamm_convergence_warning()
    rho <- gamm_rho_val()

    data <- active_data()
    token_var <- input$gamm_token_var
    speaker_var <- input$gamm_speaker_var
    tone_var <- input$gamm_tone_var
    item_var <- input$gamm_item_var
    formula_display <- gamm_formula_str()

    n_obs <- nrow(model$model)
    n_speakers <- length(unique(data[[speaker_var]]))
    n_tokens <- length(unique(data[[token_var]]))
    n_items <- length(unique(data[[item_var]]))
    n_tones <- length(unique(data[[tone_var]]))

    # Shared table styles
    th_style <- "padding: 4px 10px; border-bottom: 2px solid #ddd; text-align: center;"
    td_style <- "padding: 4px 10px; text-align: center;"
    td_style_left <- "padding: 4px 10px; text-align: left; font-family: monospace; font-size: 0.82rem;"

    # --- Parametric coefficients table ---
    p_col_names <- names(p_table)
    p_header <- tagList(lapply(p_col_names, function(cn) {
      display_name <- cn
      if (cn == "Std. Error") display_name <- "SE"
      if (cn == "z value") display_name <- "z"
      if (cn == "t value") display_name <- "t"
      if (cn == "Pr(>|z|)") display_name <- "p"
      if (cn == "Pr(>|t|)") display_name <- "p"
      tags$th(style = th_style, display_name)
    }))

    p_body <- lapply(seq_len(nrow(p_table)), function(i) {
      row <- p_table[i, ]
      cells <- tagList(
        tags$td(style = td_style_left, as.character(row[["Term"]])),
        lapply(p_col_names[-1], function(cn) {
          val <- as.numeric(row[[cn]])
          tags$td(style = td_style, if (abs(val) < 0.0001 && val != 0) formatC(val, format = "e", digits = 3) else round(val, 4))
        })
      )
      tags$tr(cells)
    })

    # --- Smooth terms table ---
    s_col_names <- names(s_table)
    s_header <- tagList(lapply(s_col_names, function(cn) {
      display_name <- cn
      if (cn == "p-value") display_name <- "p"
      tags$th(style = th_style, display_name)
    }))

    s_body <- lapply(seq_len(nrow(s_table)), function(i) {
      row <- s_table[i, ]
      cells <- tagList(
        tags$td(style = td_style_left, as.character(row[["Smooth"]])),
        lapply(s_col_names[-1], function(cn) {
          val <- as.numeric(row[[cn]])
          tags$td(style = td_style, if (abs(val) < 0.0001 && val != 0) formatC(val, format = "e", digits = 3) else round(val, 4))
        })
      )
      tags$tr(cells)
    })

    # mgcv's warning that time is in several smooths is expected with
    # by-speaker or by-item random smooths, so it gets a grey line, as an expected
    # singular fit does on the GCA tab, and not the yellow box.
    repeated_note <- if (isTRUE(gamm_fit_obj()$repeated_smooths)) tags$p(
      style = "color:#666; font-size:0.85rem; margin:0 0 10px 0;",
      icon("circle-info"),
      " You can ignore the mgcv warning \u201cmodel has repeated 1-d smooths of same variable\u201d.",
      " It only indicates that several smooths in the model are over time, in the fixed effects",
      " and the random effects (",
      tags$a(href = gamm_wieling_url, target = "_blank", rel = "noopener",
             title = "Wieling, M. (2025). Generalized additive modeling (lab notes). University of Groningen.",
             "Wieling, 2025", .noWS = "outside"), ").")

    # What the fit left out for a column with one value (gamm_re_use())
    groups_note <- if (!is.null(sum_data$groups_note)) tags$div(
      style = paste("background-color:#fff8e1; border-left:4px solid #e0a800;",
                    "padding:10px 14px; margin:0 0 12px 0; border-radius:4px;",
                    "color:#7a5d00; font-size:0.9rem;"),
      tags$span(style = "color:#e0a800;", icon("exclamation-triangle")),
      " ", sum_data$groups_note)

    tagList(
      groups_note,
      repeated_note,
      tags$div(
        style = "background-color: #fff8e1; border-left: 4px solid #ffc107; padding: 10px 14px; margin-bottom: 12px; border-radius: 4px; font-size: 0.88rem;",
        tags$strong("Model formula:"),
        tags$pre(style = "background: #fef9e7; padding: 6px 10px; border-radius: 4px; font-size: 0.82rem; margin: 6px 0 10px 0; overflow-x: auto; white-space: pre-wrap; word-break: break-word;",
          formula_display
        ),
        tags$strong("Data summary:"),
        tags$ul(style = "margin-bottom: 8px; padding-left: 18px;",
          tags$li(paste0("Observations: ", n_obs)),
          tags$li(paste0("Speakers: ", n_speakers)),
          tags$li(paste0("Items: ", n_items)),
          tags$li(paste0("Tokens: ", n_tokens)),
          tags$li(paste0("Tone categories: ", n_tones))
        ),
        # AR1 rho display
        if (!is.null(rho)) {
          tags$p(style = "margin-bottom: 8px;",
            tags$strong("AR1 rho: "), round(rho, 4)
          )
        },
        # Convergence/warning messages, one or several
        if (!is.null(warn_msg)) {
          tags$div(
            style = "background-color: #fff3cd; border: 1px solid #ffc107; padding: 6px 10px; border-radius: 4px; margin-bottom: 8px; font-size: 0.84rem;",
            tags$strong(icon("exclamation-triangle"),
                        if (length(warn_msg) > 1) " Warnings: " else " Warning: "),
            if (length(warn_msg) > 1) {
              tags$ul(style = "margin: 4px 0 0; padding-left: 18px;", lapply(warn_msg, tags$li))
            } else warn_msg,
            tags$p(style = "margin-top: 6px; margin-bottom: 0;",
              "Try reducing basis dimension k, removing random smooths, or removing a random intercept."
            )
          )
        },
        tags$strong("Parametric coefficients:"),
        tags$table(
          style = "margin-top: 6px; border-collapse: collapse; font-size: 0.86rem; width: 100%;",
          tags$thead(tags$tr(p_header)),
          tags$tbody(p_body)
        ),
        tags$br(),
        tags$strong("Smooth terms:"),
        tags$table(
          style = "margin-top: 6px; border-collapse: collapse; font-size: 0.86rem; width: 100%;",
          tags$thead(tags$tr(s_header)),
          tags$tbody(s_body)
        )
      )
    )
  })

  # The x axis title of the GAMM plots: on a sequential landmark axis it
  # names the tier and the column.
  gamm_x_label <- function(time_var, seq_axis) {
    if (!seq_axis) return("Normalised time")
    tier <- sub("_(tseq|tbound)$", "", time_var)
    sprintf("Normalised time, %s by %s (%s)", tier, tier, time_var)
  }

  # Short, median and long duration: one blue from light to dark
  gamm_dur_pal <- c("#84b9f3", "#2370cd", "#0e3d7e")

  # The title of a duration axis. contour_duration() names its columns
  # <token or tier>_f0_dur, in the units of the time column. A tone lasts
  # neither 10 s nor under 10 ms, which tells the two units apart. Any other
  # column keeps its name, as it may hold another duration, or its logarithm.
  # A title with a tier takes two lines, to fit one row of panels.
  gamm_dur_label <- function(dur_var, durations) {
    if (!grepl("._f0_dur$", dur_var)) return(dur_var)
    tier <- sub("_f0_dur$", "", dur_var)
    unit <- if (isTRUE(stats::median(durations, na.rm = TRUE) >= 10)) "ms" else "s"
    if (tier == "token") sprintf("f\u2080 contour duration (%s)", unit)
    else sprintf("%s f\u2080 contour\nduration (%s)", tier, unit)
  }

  # The heatmaps' colours, low f0 to high, for the Colours menu. Two of them
  # run between two colours through a near-white middle, from the theme's
  # mint (#78c2ad) to its pink (#f3969a) or to navy. Mint and pink are
  # equally light, and look alike with red-green colour blindness, so the
  # low end of "pink" is a darker, bluer mint. The others change steadily in
  # lightness. "viridis" has the colours of ggplot2's scale_fill_viridis_c().
  gamm_map_pals <- list(
    pink    = c("#237d86", "#78c2ad", "#f8f6f5", "#f9cccb", "#ee7f86"),
    navy    = c("#37977f", "#78c2ad", "#f8f6f5", "#a3bbd8", "#24447c"),
    mint    = c("#e8f5f0", "#a3d7c7", "#78c2ad", "#4fa58d", "#2f7f69"),
    blue    = c("#eef5fd", "#bcd8f8", "#84b9f3", "#4f93e0", "#2f74c8"),
    viridis = c("#440154", "#414487", "#2a788e", "#22a884", "#7ad151", "#fde725")
  )
  gamm_map_choices <- c("Mint to pink" = "pink", "Mint to navy" = "navy", "Mint" = "mint",
                        "Blue" = "blue", "Viridis" = "viridis")
  gamm_map_two <- c("pink", "navy")
  # The contour lines and their numbers are dark. Two of the palettes are too
  # dark for that at one end, so there they are white: on these shares of the
  # colour scale, from 0 (low f0) to 1 (high). A line has one f0, so it lies
  # on one colour. The dashed lines cross all colours, so on these two
  # palettes they get white between the dashes.
  gamm_map_ink   <- "#173a2e"
  gamm_map_white <- list(navy = c(0.85, 1), viridis = c(0, 0.5))
  gamm_map_line_colour <- function(level, limits, pal) {
    white <- gamm_map_white[[pal]]
    at    <- (level - limits[1]) / diff(limits)
    if (is.null(white)) rep(gamm_map_ink, length(at))
    else ifelse(at >= white[1] & at <= white[2], "white", gamm_map_ink)
  }
  gamm_map_pick <- function(x = input$gamm_map_colours)
    if (!is.null(x) && x %in% names(gamm_map_pals)) x else "pink"

  # The f0 values at the two ends of the colours. With two colours, the
  # near-white middle is 0 when the predicted f0 goes both below and above
  # 0, as semitones and z-scores around a speaker's mean do, so the two
  # sides have the same reach. Otherwise the colours span the predicted f0.
  gamm_map_limits <- function(f0, pal) {
    r <- range(f0)
    if (pal %in% gamm_map_two && r[1] < 0 && r[2] > 0) c(-1, 1) * max(abs(r)) else r
  }

  # --- Model plot ---
  # Shared by the panel and the PNG download. Column names come from the fit,
  # so the labels match the plotted model even if the pickers changed since.
  # On a sequential landmark axis (<tier>_tseq or <tier>_tbound) the x axis
  # keeps its 0-to-n scale, with a dashed line at each boundary (1, 2, ...:
  # on _tseq where one segment's f0 ends and the next begins, on _tbound the
  # TextGrid boundary), and each segment named.
  # With `types`, each tone has its own line type as well as its colour, for
  # print and for readers who do not see the colours apart. gamm_line_types
  # starts again after its eighth.
  gamm_line_types <- c("solid", "22", "11", "4212", "72", "421212", "44", "7212")

  # The rows of the key under the plot. ggplot2 puts at most five tones in a
  # row; with long tone names, durations in brackets or line types, five can
  # be wider than the saved plot (8 inches), and the key is cut at its
  # edges. ggplot2 centres the key under the panel, which starts right of
  # the y axis, so the key stays inside the image while it is no wider than
  # the panel, about 7 inches. So the key takes as few more rows as keep it
  # within 7 inches, on the page too. The widths are estimates, in inches,
  # for the app's theme (base size 16), at or a little above those that
  # ragg measures: a column of the key takes 0.5 besides its widest label,
  # 0.28 more with line types; a label 0.095 a character and 0.18 a Chinese,
  # Japanese or Korean one; the title 1.25 times as much, and
  # 0.29 besides. ggplot2 fills a key column by column. NULL: ggplot2's own
  # rows fit.
  gamm_key_rows <- function(labels, title, types) {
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
  # The By-first-tone plot (combo_columns(), global.R): offered while the
  # fit's tone labels are tones of words of two or more syllables
  # (tone_combos()), and not for a duration x tone fit, whose key gives each
  # tone's duration. gamm_first_on(): the plot draws it (the box is ticked).
  # gamm_plot_height(): the plot's height in pixels, the panels in rows of
  # two, or with word tones one row per first tone and one column per
  # syllable.
  gamm_combos <- function(pdat) {
    if (is.null(pdat) || !nrow(pdat)) return(NULL)
    tone_combos(unique(as.character(pdat$tone)),
                word = isTRUE(attr(pdat, "word_tones")) || isTRUE(attr(pdat, "word_spans")))
  }
  # The box's state, kept here: a reactiveVal changes only with the box, so
  # the box's first value (FALSE, as it is drawn) does not draw the menu
  # above the plot again
  gamm_first_val <- reactiveVal(FALSE)
  observeEvent(input$gamm_first_panels, gamm_first_val(isTRUE(input$gamm_first_panels)))
  gamm_first_on <- function(pdat) gamm_first_val() && !is.null(gamm_combos(pdat))
  gamm_plot_height <- function(pdat) {
    if (!gamm_first_on(pdat)) return(600)
    combos <- gamm_combos(pdat)
    n <- length(attr(combos, "first_levels"))
    # A column per syllable, unless the syllables follow each other on the
    # axis ("word_spans")
    if (any(!is.na(combos$place)) && !isTRUE(attr(pdat, "word_spans"))) 200 + 220 * n
    else 200 + 300 * combo_grid(n, 2)[2]
  }

  # `show`: the picks of the menu above the plot (pred_tone_view(),
  # global.R). Empty: every tone. `first`: the By-first-tone plot, with
  # every tone (gamm_combos()).
  gamm_prediction_plot <- function(pdat, fit, types = FALSE, show = NULL, first = FALSE) {
    cn       <- if (!is.null(fit)) fit$col_names else list()
    f0_var   <- if (!is.null(cn$f0))   cn$f0   else input$gamm_f0_var
    tone_var <- if (!is.null(cn$tone)) cn$tone else input$gamm_tone_var
    time_var <- if (!is.null(cn$time)) cn$time else input$gamm_time_var
    seq_axis <- identical(attr(pdat, "time_axis"), "sequential")
    n_seg    <- if (seq_axis) as.integer(attr(pdat, "n_segments")) else 1L
    tier     <- sub("_(tseq|tbound)$", "", time_var)
    # Chinese labels need a CJK font (global.R). thematic sets the family of
    # text layers in renderPlot, so the segment names get it explicitly.
    seg_family <- label_family(pdat$tone, tone_var, tier, time_var, f0_var)

    # Tones in the fit's level order (predict_gamm() lists them so), which puts
    # Chinese tone names in their traditional order; ggplot2 would sort the
    # labels by code point.
    pdat$tone <- factor(pdat$tone, levels = unique(as.character(pdat$tone)))
    # Whole words as tokens with a label per syllable (T1T4_1, T1T4_2):
    # each curve only where its label's rows are (cut_word_spans(),
    # global.R), and a word tone's syllables in one colour, one after the
    # other
    spans <- isTRUE(attr(pdat, "word_spans"))
    pdat  <- cut_word_spans(pdat)
    combos <- if (isTRUE(first)) gamm_combos(pdat)
    if (!is.null(combos))
      return(gamm_first_plot(pdat, combos, types, tone_var, time_var, f0_var, seq_axis, n_seg,
                             tier, seg_family))
    view <- pred_tone_view(levels(pdat$tone), show, isTRUE(attr(pdat, "word_tones")), spans)
    idx  <- match(view$shown, levels(pdat$tone))
    # With duration x tone, the key gives the duration each tone is drawn at,
    # in brackets: "2 (0.280)" (gamm_dur_caption_text() says so)
    at <- attr(pdat, "duration_at")
    if (length(at) && !spans) {
      lv <- levels(pdat$tone)
      levels(pdat$tone) <- ifelse(lv %in% names(at),
                                  paste0(lv, " (", gamm_sig3(at[lv]), ")"), lv)
    }
    # Only the tones picked, each in its own colour and line type, named so
    # that hiding a tone does not move the others (pred_tone_view())
    if (!is.null(view$pos)) {
      shown_lv  <- levels(pdat$tone)[idx]
      pdat      <- pdat[as.integer(pdat$tone) %in% idx, , drop = FALSE]
      pdat$tone <- factor(as.character(pdat$tone), levels = shown_lv)
    }
    # The key: each tone, or with `spans` each word tone, with its syllables'
    # durations ("T1T4 (0.383)", or "(0.180 + 0.204)" when they differ).
    # key_pos: each key's slot in the palette and line types.
    key_pos <- view$pos
    if (spans) {
      wd  <- pred_tone_keys(levels(pdat$tone), TRUE)
      wl  <- unique(wd)
      lab <- wl
      # Each syllable's duration in turn, as combo_end_labels() gives them
      if (length(at)) lab <- vapply(wl, function(w) {
        l <- intersect(levels(pdat$tone)[wd == w], names(at)[is.finite(at)])
        v <- gamm_sig3(at[l[order(suppressWarnings(as.integer(sub("^.*_", "", l))))]])
        if (!length(v)) w
        else paste0(w, " (", if (length(unique(v)) == 1) v[1] else paste(v, collapse = " + "), ")")
      }, "")
      pdat$.key <- factor(pred_tone_keys(as.character(pdat$tone), TRUE), levels = wl, labels = lab)
      if (!is.null(key_pos)) key_pos <- key_pos[!duplicated(pred_tone_keys(view$shown, TRUE))]
    } else pdat$.key <- pdat$tone
    p <- ggplot(pdat, aes(x = time, y = f0_predicted, colour = .key, fill = .key, group = tone))
    if (seq_axis) {
      if (n_seg > 1) {
        p <- p + geom_vline(xintercept = seq_len(n_seg - 1), linetype = "dashed",
                            colour = "grey55", linewidth = 0.6)
      }
      p <- p + do.call(annotate, c(list("text", x = seq_len(n_seg) - 0.5, y = Inf, vjust = 1.6,
                                        label = paste(tier, seq_len(n_seg)), colour = "grey35",
                                        size = 4.2),
                                   if (nzchar(seg_family)) list(family = seg_family)))
    }
    p <- p +
      geom_ribbon(aes(ymin = f0_predicted - 1.96 * se,
                      ymax = f0_predicted + 1.96 * se),
                  alpha = 0.2, colour = NA) +
      (if (types) geom_line(aes(linetype = .key), linewidth = 1.2) else geom_line(linewidth = 1.2)) +
      labs(
        x = gamm_x_label(time_var, seq_axis),
        # Same axis title as the other tabs: f₀ with its scale, not the raw
        # column name (f0_axis_label() in global.R).
        y = paste0("Predicted ", f0_axis_label(f0_var)),
        colour = tone_var,
        fill = tone_var
      )
    if (!is.null(key_pos)) {
      cols <- stats::setNames(pred_tone_colours[key_pos], levels(pdat$.key))
      p <- p + scale_colour_manual(values = cols) + scale_fill_manual(values = cols)
    }
    if (types) {
      # A long key, to show the whole pattern
      p <- p + labs(linetype = tone_var) +
        scale_linetype_manual(values = if (is.null(key_pos))
                                         rep_len(gamm_line_types, nlevels(pdat$.key))
                                       else stats::setNames(gamm_line_types[key_pos],
                                                            levels(pdat$.key))) +
        theme(legend.key.width = grid::unit(2.6, "lines"))
    }
    # The same rows for colour, fill and line type, so the key stays one
    rows <- gamm_key_rows(levels(pdat$.key), tone_var, types)
    if (!is.null(rows)) {
      key <- guide_legend(nrow = rows)
      p <- p + do.call(guides, c(list(colour = key, fill = key), if (types) list(linetype = key)))
    }
    if (seq_axis) {
      p <- p + scale_x_continuous(limits = c(0, n_seg), breaks = seq(0, n_seg, by = 0.5))
    }
    # No complete theme here: the app default, theme_bw(base_size = 16) from
    # server.R, applies through thematic, as on the Visualise tab. With a
    # theme_bw() of its own, thematic shrank the tick labels to about 7 pt
    # (rel() sizes compounded) and dropped the app font.
    q <- p + theme(legend.position = "bottom")
    q + cjk_family_theme(q)
  }

  # The By-first-tone plot: one panel per first-syllable tone (with word
  # tones, one row per first tone and one column per syllable), each curve
  # coloured by its last syllable's tone, the same colour in every panel
  # (combo_tone_cols(), global.R). Every tone shows. Line types, when
  # ticked, follow the colours.
  gamm_first_plot <- function(pdat, combos, types, tone_var, time_var, f0_var, seq_axis, n_seg,
                              tier, seg_family) {
    # With "word_spans" the syllables of each word tone follow each other on
    # the axis (cut_word_spans(), global.R): one panel per first tone, and a
    # word tone's syllables in its colour
    spans <- isTRUE(attr(pdat, "word_spans"))
    word  <- any(!is.na(combos$place)) && !spans
    # Duration x tone: each curve is drawn at its word tone's own median
    # duration, given at the curve's end (gamm_first_ends()), as the plot by
    # tone gives it in the key
    fe    <- gamm_first_ends(pdat, combos)
    ends  <- fe$ends
    pdat  <- combo_columns(pdat, combos, "tone", combo_word_set(pdat))
    ll    <- attr(combos, "last_levels")
    title <- paste0(tone_var, ", ", combo_last_word(combos))
    cols  <- combo_tone_cols(ll)
    p <- ggplot(pdat, aes(x = time, y = f0_predicted, colour = .last, fill = .last, group = tone))
    if (seq_axis) {
      if (n_seg > 1) {
        p <- p + geom_vline(xintercept = seq_len(n_seg - 1), linetype = "dashed",
                            colour = "grey55", linewidth = 0.6)
      }
      # The segment names as a layer of their own data, which the facets
      # repeat in every panel (annotate() fails there with two or more)
      seg <- data.frame(x = seq_len(n_seg) - 0.5, label = paste(tier, seq_len(n_seg)))
      p <- p + do.call(geom_text, c(list(data = seg, mapping = aes(x = x, y = Inf, label = label),
                                         inherit.aes = FALSE, vjust = 1.6, colour = "grey35",
                                         size = 4.2),
                                    if (nzchar(seg_family)) list(family = seg_family)))
    }
    p <- p +
      geom_ribbon(aes(ymin = f0_predicted - 1.96 * se, ymax = f0_predicted + 1.96 * se),
                  alpha = 0.2, colour = NA) +
      (if (types) geom_line(aes(linetype = .last), linewidth = 1.2) else geom_line(linewidth = 1.2)) +
      scale_colour_manual(values = cols) + scale_fill_manual(values = cols) +
      labs(x = gamm_x_label(time_var, seq_axis), y = paste0("Predicted ", f0_axis_label(f0_var)),
           colour = title, fill = title)
    if (types)
      p <- p + labs(linetype = title) +
        scale_linetype_manual(values = stats::setNames(rep_len(gamm_line_types, length(ll)), ll)) +
        theme(legend.key.width = grid::unit(2.6, "lines"))
    rows <- gamm_key_rows(ll, title, types)
    if (!is.null(rows)) {
      key <- guide_legend(nrow = rows)
      p <- p + do.call(guides, c(list(colour = key, fill = key), if (types) list(linetype = key)))
    }
    if (!is.null(ends))
      p <- p + geom_text(data = ends, aes(x = time, y = y, label = label, colour = .last),
                         inherit.aes = FALSE, hjust = -0.15, size = 4, show.legend = FALSE)
    p <- p + (if (word) facet_grid(.first ~ .place)
              else facet_wrap(~ .first, ncol = combo_grid(length(attr(combos, "first_levels")), 2)[1]))
    # Room on the right for the durations
    x_room <- if (!is.null(ends)) expansion(mult = c(0.04, fe$room)) else waiver()
    if (seq_axis)
      p <- p + scale_x_continuous(limits = c(0, n_seg), breaks = seq(0, n_seg, by = 0.5), expand = x_room)
    else if (!is.null(ends)) p <- p + scale_x_continuous(breaks = seq(0, 1, by = 0.25), expand = x_room)
    q <- p + theme(legend.position = "bottom", panel.spacing.x = grid::unit(14, "pt"))
    q + cjk_family_theme(q)
  }

  # The By-first-tone plot's duration labels (combo_end_labels(), global.R)
  # and the room on the right for them (combo_end_room()), from its curves
  # (after cut_word_spans()): NULL without duration x tone.
  gamm_first_ends <- function(pdat, combos) {
    at <- attr(pdat, "duration_at")
    if (!length(at) || is.null(combos)) return(NULL)
    spans <- isTRUE(attr(pdat, "word_spans"))
    word  <- any(!is.na(combos$place)) && !spans
    d     <- combo_columns(pdat, combos, "tone", combo_word_set(pdat))
    ends  <- combo_end_labels(d, at, gamm_sig3, if (word) 0.075 else 0.06, spans)
    if (is.null(ends)) return(NULL)
    n_col <- if (word) nlevels(d$.place) else combo_grid(length(attr(combos, "first_levels")), 2)[1]
    list(ends = ends, room = combo_end_room(ends$label, n_col))
  }

  # The R code of the By-first-tone plot, as gamm_first_plot() draws it, on
  # newdat's predictions: the columns of combo_code_lines() (global.R),
  # then the panels, each curve coloured by its last syllable's tone. With
  # duration x tone (`dur_var`), each curve's duration at its end, moved
  # apart as combo_end_labels() (global.R) moves them. With `spans`, a word
  # tone's syllables follow each other in one panel, with one label at the
  # last one's end.
  gamm_first_code <- function(combos, tone_var, tone_var_pred, set, line_types, seq_axis,
                              tseq_axis, x_lab, f0_var, dur_var = NULL, spans = FALSE,
                              room = 0.17) {
    word  <- any(!is.na(combos$place)) && !spans
    ll    <- attr(combos, "last_levels")
    title <- paste0(tone_var, ", ", combo_last_word(combos))
    q     <- function(x) encodeString(x, quote = '"')
    panel <- if (word) 'paste(ends$first_tone, ends$place)' else 'as.character(ends$first_tone)'
    paste0(
      paste(combo_code_lines(combos, tone_var_pred, "newdat", set), collapse = "\n"), "\n",
      'tone_cols <- ', combo_cols_code(ll), '\n',
      if (!is.null(dur_var)) paste0(
      '# Each curve\'s duration at its end, in its colour. Where curves in a panel\n',
      '# end closer than a label, their labels are moved apart; those that end\n',
      '# all but tied stack in the order of the key.\n',
      'lab_rows <- newdat[is.finite(newdat$fit) & is.finite(newdat$', dur_var, '), ]\n',
      'ends <- do.call(rbind, lapply(split(lab_rows, lab_rows$', tone_var_pred, ', drop = TRUE),\n',
      '                              function(x) x[which.max(x$time_norm), ]))\n',
      'ends$label <- sub("[.]$", "", formatC(signif(ends$', dur_var,
      ', 3), digits = 3, format = "fg", flag = "#"))\n',
      if (spans) paste0(
      '# One label per word tone, at its last syllable\'s end: its syllables\'\n',
      '# durations in turn when they differ\n',
      'ends <- ends[order(ends$place), ]\n',
      'wt   <- paste(ends$first_tone, ends$last_tone)\n',
      'ends$label <- ave(ends$label, wt, FUN = function(v)\n',
      '  if (length(unique(v)) == 1) v[1] else paste(v, collapse = " + "))\n',
      'ends <- ends[!duplicated(wt, fromLast = TRUE), ]\n'),
      'step  <- ', if (word) '0.075' else '0.06',
      ' * diff(range(c(lab_rows$fit - 1.96 * lab_rows$se, lab_rows$fit + 1.96 * lab_rows$se),\n',
      '                          na.rm = TRUE))\n',
      'panel <- ', panel, '\n',
      'for (k in unique(panel)) {\n',
      '  o <- which(panel == k)\n',
      '  o <- o[order(ends$fit[o])]\n',
      '  o <- o[order(cumsum(c(TRUE, diff(ends$fit[o]) >= step / 3)), -as.integer(ends$last_tone[o]))]\n',
      '  y <- sort(ends$fit[o])\n',
      '  for (j in seq_along(y)[-1]) y[j] <- max(y[j], y[j - 1] + step)\n',
      '  ends$fit[o] <- y - (mean(y) - mean(ends$fit[o]))\n',
      '}\n'),
      'ggplot(newdat, aes(x = time_norm, y = fit,\n',
      '                   colour = last_tone, fill = last_tone, group = ', tone_var_pred, ')) +\n',
      if (seq_axis) paste0(
      if (tseq_axis) '  # dashed line where one syllable\'s f0 ends and the next begins (1, 2, ...)\n'
      else '  # dashed line at each TextGrid boundary (1, 2, ...)\n',
      '  geom_vline(xintercept = seq_len(ceiling(max(dat$time_norm, na.rm = TRUE)) - 1),\n',
      '             linetype = "dashed", colour = "grey55") +\n'),
      '  geom_ribbon(aes(ymin = fit - 1.96 * se,\n',
      '                  ymax = fit + 1.96 * se),\n',
      '             alpha = 0.2, colour = NA) +\n',
      if (line_types) paste0(
      '  geom_line(aes(linetype = last_tone), linewidth = 1.2) +\n',
      '  # a line type for each tone of the ', sub(" .*$", "", combo_last_word(combos)),
      ' syllable, for print\n',
      '  scale_linetype_manual(values = c(',
      paste0(q(ll), ' = "', rep_len(gamm_line_types, length(ll)), '"', collapse = ', '), ')) +\n')
      else '  geom_line(linewidth = 1.2) +\n',
      if (!is.null(dur_var)) paste0(
      '  geom_text(data = ends, aes(label = label), hjust = -0.15, size = 4, show.legend = FALSE) +\n',
      '  # room on the right for the durations\n',
      '  scale_x_continuous(expand = expansion(mult = c(0.04, ', room, '))) +\n'),
      '  scale_colour_manual(values = tone_cols) + scale_fill_manual(values = tone_cols) +\n',
      if (word) '  facet_grid(first_tone ~ place) +\n'
      else sprintf('  facet_wrap(~ first_tone, ncol = %d) +\n',
                   combo_grid(length(attr(combos, "first_levels")), 2)[1]),
      '  labs(x = "', x_lab, '",\n',
      '       y = "Predicted ', f0_axis_label(f0_var), '",\n',
      '       colour = ', q(title), ', fill = ', q(title),
      if (line_types) paste0(', linetype = ', q(title)), ') +\n',
      '  theme_bw(base_size = 14) +\n',
      '  theme(legend.position = "bottom"',
      if (line_types) ', legend.key.width = grid::unit(2.6, "lines")', ')\n\n')
  }

  output$gamm_plot <- renderPlot({
    req(gamm_plot_data())
    gamm_prediction_plot(gamm_plot_data(), gamm_fit_obj(), isTRUE(input$gamm_line_by_tone),
                         input$gamm_plot_tones, gamm_first_on(gamm_plot_data()))
  }, width = 800, height = function() gamm_plot_height(gamm_plot_data()))

  output$gamm_plot_title <- renderUI({
    req(gamm_plot_data())
    tags$h4(style = "margin-top: 18px;", "Predicted tone contours")
  })
  # Under the title, above the plot: the tones it shows (all at first;
  # pred_tone_menu(), global.R) and its line types. The picks are kept while
  # the same tones are there.
  # With tones of words of two or more syllables, a box for the
  # By-first-tone plot (gamm_combos()), which shows every tone, so the menu
  # is left out while it is ticked.
  output$gamm_plot_options <- renderUI({
    req(gamm_plot_data())
    combos <- gamm_combos(gamm_plot_data())
    first  <- gamm_first_val() && !is.null(combos)
    tagList(
      if (!first)
        pred_tone_menu("gamm_plot_tones", gamm_plot_data(), isolate(input$gamm_plot_tones)),
      if (!is.null(combos))
        checkboxInput("gamm_first_panels",
                      paste0("By-first-tone plot: ", combo_plot_words(combos)),
                      value = first, width = "100%"),
      checkboxInput("gamm_line_by_tone", "Different line type for each tone (for print)",
                    value = isTRUE(isolate(input$gamm_line_by_tone)), width = "100%"),
      if (!first && length(unique(gamm_plot_data()$tone)) > length(gamm_line_types))
        tags$p(style = "font-size: 0.8rem; color: #6b6b6b; margin-top: -10px;",
               "The line types repeat after the eighth tone, while all the tones are shown."))
  })
  # Under the plot, its download, as each plot on this page has its own
  # download button under it
  output$gamm_plot_download <- renderUI({
    req(gamm_plot_data())
    tags$div(style = "margin: 4px 0 12px;", downloadButton("gamm_download", "Download contour plot"))
  })

  # Three significant digits, trailing zeros kept (0.250, 12.0, 231)
  gamm_sig3 <- function(x)
    sub("[.]$", "", formatC(signif(x, 3), digits = 3, format = "fg", flag = "#"))

  # With duration x tone: each tone's curve is drawn at its median duration
  # (predict_gamm()'s duration_at), which the key gives in brackets, in the
  # column's own units (gamm_prediction_plot()). NULL without.
  gamm_dur_caption_text <- function(pdat, fit) {
    at <- attr(pdat, "duration_at")
    if (is.null(pdat) || !length(at) || is.null(fit)) return(NULL)
    if (gamm_first_on(pdat))
      return(sprintf("Each curve is drawn at its word tone's own median duration (%s), given at its end.",
                     fit$col_names$duration))
    sprintf("Each tone is drawn at its own median duration (%s), in brackets in the key.",
            fit$col_names$duration)
  }

  # Under the plot, the line above
  output$gamm_dur_caption <- renderUI({
    txt <- gamm_dur_caption_text(gamm_plot_data(), gamm_fit_obj())
    if (is.null(txt)) return(NULL)
    tags$p(style = "font-size: 0.82rem; color: #777; margin: 4px 0 12px; max-width: 800px;", txt)
  })

  # A saved plot has no line under it, so the PNG gets that line as a
  # caption, wrapped to the plot's width
  gamm_png_caption <- function(txt, width = 90) {
    if (is.null(txt)) return(NULL)
    labs(caption = paste(strwrap(txt, width), collapse = "\n"))
  }

  # The x axis of a small-panel plot. On a sequential landmark axis: a
  # dashed line at each boundary (1, 2, ...), and the axis kept on 0 to n.
  # On a 0-1 axis: ticks at 0, 0.5 and 1, labelled "0" and "1", not "0.00"
  # and "1.00". With a wider gap between the panels, the last label of one
  # panel does not run into the first of the next.
  gamm_seq_layers <- function(pdat) {
    gap <- list(theme(panel.spacing.x = grid::unit(1.2, "lines")))
    if (!identical(attr(pdat, "time_axis"), "sequential"))
      return(c(list(scale_x_continuous(breaks = c(0, 0.5, 1), labels = c("0", "0.5", "1"))), gap))
    n_seg <- as.integer(attr(pdat, "n_segments"))
    c(if (n_seg > 1) list(geom_vline(xintercept = seq_len(n_seg - 1), linetype = "dashed",
                                     colour = "grey70", linewidth = 0.4)),
      list(scale_x_continuous(limits = c(0, n_seg), breaks = seq(0, n_seg))), gap)
  }

  # --- How duration changes each tone (duration x tone fits only) ---
  # Each tone at the 10th, 50th and 90th percentile of its token durations
  # (predict_gamm_duration(), R/gamm.R), one panel per tone.
  gamm_dur_effect_data <- reactive({
    fit <- gamm_fit_obj()
    if (is.null(fit) || !isTRUE(fit$duration_by_tone)) return(NULL)
    tryCatch(predict_gamm_duration(fit, n = 200), error = function(e) {
      showNotification(paste("The duration curves could not be predicted:", conditionMessage(e)),
                       type = "error", duration = 10)
      NULL
    })
  })

  # Three panels a row, about 230 px each, plus the axes and the legend
  gamm_dur_effect_height <- function(d) 230 * ceiling(length(unique(d$tone)) / 3) + 140

  gamm_dur_effect_plot <- function(d, fit) {
    cn <- fit$col_names
    seq_axis <- identical(attr(d, "time_axis"), "sequential")
    # The panel title gives the tone's three durations, in the column's units
    tones <- unique(as.character(d$tone))
    u     <- d[!duplicated(d[c("tone", "duration_label")]), ]
    strip <- vapply(tones, function(tn)
      sprintf("%s (%s)", tn, paste(gamm_sig3(u$duration[u$tone == tn]), collapse = " / ")), "")
    d$panel <- factor(strip[match(d$tone, tones)], levels = strip)
    p <- ggplot(d, aes(x = time, y = f0_predicted, colour = duration_label, fill = duration_label)) +
      gamm_seq_layers(d) +
      geom_ribbon(aes(ymin = f0_predicted - 1.96 * se, ymax = f0_predicted + 1.96 * se),
                  alpha = 0.12, colour = NA) +
      geom_line(linewidth = 1) +
      facet_wrap(~ panel, ncol = 3) +
      scale_colour_manual(values = stats::setNames(gamm_dur_pal, levels(d$duration_label)),
                          aesthetics = c("colour", "fill"),
                          name = "Duration (10th / 50th / 90th percentile of the tone)") +
      labs(x = gamm_x_label(cn$time, seq_axis),
           y = paste0("Predicted ", f0_axis_label(cn$f0)))
    q <- p + theme(legend.position = "bottom")
    q + cjk_family_theme(q)
  }

  # The same tones as heatmaps: predicted f0 over time and every duration
  # from the 5th to the 95th percentile of the tone's token durations
  # (predict_gamm_surface(), R/gamm.R)
  gamm_dur_map_data <- reactive({
    fit <- gamm_fit_obj()
    if (is.null(fit) || !isTRUE(fit$duration_by_tone)) return(NULL)
    tryCatch(predict_gamm_surface(fit, se = FALSE), error = function(e) {
      showNotification(paste("The heatmaps could not be predicted:", conditionMessage(e)),
                       type = "error", duration = 10)
      NULL
    })
  })

  # The tones of the map data `d` with a range of durations. A tone whose 5th
  # and 95th percentiles are the same duration has nothing to draw on the
  # duration axis, and predict_gamm_surface() gives it that one duration.
  gamm_map_tones <- function(d) {
    n_dur <- tapply(d$duration, factor(d$tone, levels = unique(d$tone)),
                    function(x) length(unique(x)))
    names(n_dur)[n_dur > 1]
  }

  # The contour lines of one tone's map at the f0 values `breaks`, as points
  # in drawing order, and one label per line. The longest line is labelled
  # first. A label goes on the part of its line nearest the middle of the
  # panel's height that is clear of the panel's edges, of the dashed lines at
  # the durations `marks` and the times `bounds`, of the labels already there
  # and of every other line (or another arm of its own). The line is left out
  # under its label (NA), so the number reads as part of it. A line too short
  # for a label, or with no clear part, has none.
  gamm_map_lines <- function(d, breaks, marks, bounds = NULL) {
    ts <- sort(unique(d$time))
    ds <- sort(unique(d$duration))
    z  <- matrix(d$f0_predicted[order(d$duration, d$time)], nrow = length(ts))
    # A tone too flat to cross any of the values has no lines
    breaks <- breaks[breaks > min(z) & breaks < max(z)]
    if (!length(breaks)) return(list())
    cl <- grDevices::contourLines(ts, ds, z, levels = breaks)
    pts <- do.call(rbind, lapply(seq_along(cl), function(i)
      data.frame(time = cl[[i]]$x, duration = cl[[i]]$y, line = i, level = cl[[i]]$level)))
    # Positions as shares of the panel's width and height, and half a label's
    # width and height there
    share <- function(x, from) (x - min(from)) / diff(range(from))
    u  <- share(pts$time, ts)
    v  <- share(pts$duration, ds)
    hu <- 0.07
    hv <- 0.06
    free <- u > hu & u < 1 - hu & v > hv & v < 1 - hv
    for (m in share(marks, ds))  free <- free & abs(v - m) > hv
    for (m in share(bounds, ts)) free <- free & abs(u - m) > hu
    len <- vapply(split(seq_along(u), pts$line), function(i)
      sum(sqrt(diff(u[i])^2 + diff(v[i])^2)), numeric(1))
    labels <- list()
    under  <- logical(nrow(pts))
    for (i in order(-len)) {
      if (len[[i]] <= 0.3) next
      own <- which(pts$line == i & free)
      for (k in own[order(abs(v[own] - 0.5))]) {
        box <- which(abs(u - u[k]) < hu & abs(v - v[k]) < hv)
        # One unbroken stretch of this line, and nothing else
        if (any(pts$line[box] != i) || any(diff(box) != 1)) next
        labels[[length(labels) + 1L]] <-
          data.frame(time = pts$time[k], duration = pts$duration[k], level = pts$level[k],
                     label = format(pts$level[k]))
        under[box] <- TRUE
        free <- free & !(abs(u - u[k]) < 2 * hu & abs(v - v[k]) < 2 * hv)
        break
      }
    }
    pts$duration[under] <- NA
    list(lines = pts[c("time", "duration", "line", "level")], labels = do.call(rbind, labels))
  }

  # `d` from predict_gamm_surface(), `marks` the curves above
  # (predict_gamm_duration()), whose durations are the dashed lines. Every
  # panel is filled from edge to edge, with its own duration axis, and all
  # panels share the colours and the contour values.
  gamm_dur_map_plot <- function(d, marks, fit, pal = "pink") {
    cn       <- fit$col_names
    seq_axis <- identical(attr(d, "time_axis"), "sequential")
    n_seg    <- if (seq_axis) as.integer(attr(d, "n_segments")) else 1L
    tones    <- gamm_map_tones(d)
    d        <- d[d$tone %in% tones, ]
    marks    <- unique(marks[marks$tone %in% tones, c("tone", "duration")])
    breaks   <- pretty(range(d$f0_predicted), 12)
    bounds   <- seq_len(n_seg - 1)
    parts    <- lapply(stats::setNames(tones, tones), function(tn)
      gamm_map_lines(d[d$tone == tn, ], breaks, marks$duration[marks$tone == tn], bounds))
    limits   <- gamm_map_limits(d$f0_predicted, pal)
    stack_up <- function(what) {
      x <- do.call(rbind, lapply(tones, function(tn)
        if (!is.null(parts[[tn]][[what]])) cbind(tone = tn, parts[[tn]][[what]])))
      if (!is.null(x)) x$ink <- gamm_map_line_colour(x$level, limits, pal)
      x
    }
    lines    <- stack_up("lines")
    labels   <- stack_up("labels")
    as_panel <- function(x) {
      if (!is.null(x)) x$tone <- factor(x$tone, levels = tones)
      x
    }
    # Cells a little larger than the grid's steps, so no gaps show between them
    d$width  <- 1.05 * min(diff(sort(unique(d$time))))
    d$height <- 1.05 * stats::ave(d$duration, d$tone,
                                  FUN = function(x) diff(range(x)) / (length(unique(x)) - 1))
    p <- ggplot(as_panel(d), aes(x = time, y = duration)) +
      geom_tile(aes(fill = f0_predicted, width = width, height = height))
    dashes <- !is.null(gamm_map_white[[pal]])   # white between them
    if (n_seg > 1)
      p <- p + (if (dashes) geom_vline(xintercept = bounds, colour = "white", linewidth = 0.4)) +
        geom_vline(xintercept = bounds, linetype = "dashed", colour = "grey30", linewidth = 0.4)
    p <- p +
      (if (dashes) geom_hline(data = as_panel(marks), aes(yintercept = duration),
                              colour = "white", linewidth = 0.5)) +
      geom_hline(data = as_panel(marks), aes(yintercept = duration),
                 linetype = "22", colour = "grey25", linewidth = 0.5)
    if (!is.null(lines))
      p <- p + geom_path(data = as_panel(lines), aes(group = line, colour = ink),
                         linewidth = 0.4, na.rm = TRUE)
    if (!is.null(labels))
      p <- p + geom_text(data = as_panel(labels), aes(label = label, colour = ink), size = 3.6)
    p <- p +
      facet_wrap(~ tone, ncol = 3, scales = "free_y") +
      scale_colour_identity() +
      scale_fill_gradientn(colours = gamm_map_pals[[pal]],
                           limits = limits,
                           name = paste0("Predicted ", f0_axis_label(cn$f0))) +
      # The cells at the two ends reach past the axis: keep them, and let the
      # panel cut them off
      scale_x_continuous(limits = c(0, n_seg), expand = c(0, 0), oob = function(x, range) x,
                         breaks = if (seq_axis) seq(0, n_seg) else c(0, 0.5, 1),
                         labels = if (seq_axis) waiver() else c("0", "0.5", "1")) +
      scale_y_continuous(expand = c(0, 0)) +
      labs(x = gamm_x_label(cn$time, seq_axis), y = gamm_dur_label(cn$duration, d$duration))
    q <- p + theme(legend.position = "bottom",
                   legend.title = element_text(vjust = 1),
                   legend.key.width = grid::unit(2.6, "lines"),
                   legend.key.height = grid::unit(0.8, "lines"),
                   panel.grid = element_blank(),
                   panel.spacing.x = grid::unit(1.2, "lines"))
    q + cjk_family_theme(q)
  }

  # Draw the plot `p` with its columns of panels where those of the plot
  # `other` are, so each tone's heatmap sits right under its curves: every
  # column beside the panels (axes, gaps, margins) takes the wider width of
  # the two. Both plots then have panels of one width. Plots with a different
  # number of columns are left as they are. The new page comes first, as
  # thematic settles the font there: a plot laid out before it can have the
  # font of the last plot drawn.
  gamm_draw_aligned <- function(p, other) {
    grid::grid.newpage()
    a <- ggplot2::ggplotGrob(p)
    b <- ggplot2::ggplotGrob(other)
    if (length(a$widths) == length(b$widths)) {
      fixed <- grid::unitType(a$widths) != "null" & grid::unitType(b$widths) != "null"
      a$widths[fixed] <- grid::unit.pmax(a$widths[fixed], b$widths[fixed])
    }
    grid::grid.draw(a)
  }

  output$gamm_dur_effect_ui <- renderUI({
    d <- gamm_dur_effect_data()
    if (is.null(d)) return(NULL)
    dur_var <- gamm_fit_obj()$col_names$duration
    tagList(
      tags$h4(style = "margin-top: 18px;", "How duration changes each tone"),
      tags$div(class = "plot-spinner-wrap",
        plotOutput("gamm_dur_effect_plot", height = paste0(gamm_dur_effect_height(d), "px"),
                   width = "800px"),
        tags$div(class = "plot-spinner")
      ),
      tags$p(style = "font-size: 0.82rem; color: #777; margin: 4px 0 12px; max-width: 800px;",
        sprintf(paste("Each panel shows one tone at the 10th, 50th and 90th percentile of its",
                      "own token durations (%s). The panel title gives them. Shaded: pointwise",
                      "95%% confidence interval. Random effects are left out."), dur_var)),
      downloadButton("gamm_dur_effect_download", "Download duration plot"),
      gamm_dur_map_ui(gamm_dur_map_data(), gamm_fit_obj()$col_names)
    )
  })

  # The heatmaps' heading, plot and caption. NULL when no tone has a range of
  # durations to draw.
  gamm_dur_map_ui <- function(d, cn) {
    tones <- if (!is.null(d)) gamm_map_tones(d)
    if (!length(tones)) return(NULL)
    flat  <- setdiff(unique(d$tone), tones)
    parts <- identical(attr(d, "time_axis"), "sequential") && attr(d, "n_segments") > 1
    tagList(
      tags$h5(style = "margin-top: 14px;", "Heatmaps over time and duration"),
      selectInput("gamm_map_colours", "Colours:", choices = gamm_map_choices,
                  selected = isolate(gamm_map_pick()), width = "200px"),
      tags$div(class = "plot-spinner-wrap",
        plotOutput("gamm_dur_map_plot", width = "800px",
                   height = paste0(gamm_dur_effect_height(d[d$tone %in% tones, ]), "px")),
        tags$div(class = "plot-spinner")
      ),
      tags$p(style = "font-size: 0.82rem; color: #777; margin: 4px 0 12px; max-width: 800px;",
        paste(c(
          sprintf(paste("The same model at every duration from the 5th to the 95th percentile of each",
                        "tone's token durations (%s). Colour shows predicted f0, on one scale for all",
                        "tones. Each solid line joins points with the same f0, and most carry its value.",
                        "Read up a panel at one time point: where the colour stays the same, duration",
                        "makes little difference. Solid lines that lean, bend or run across show f0",
                        "changing with duration. Horizontal dashed lines mark the three durations of the",
                        "curves above, which also show the confidence intervals."),
                  cn$duration),
          if (parts)
            sprintf("Vertical dashed lines show where one %s ends and the next begins.",
                    sub("_(tseq|tbound)$", "", cn$time)),
          if (length(flat))
            sprintf("Not drawn, as the 5th and 95th percentiles of the durations are the same: %s.",
                    paste(flat, collapse = ", "))), collapse = " ")),
      downloadButton("gamm_dur_map_download", "Download heatmaps")
    )
  }

  # Each figure is drawn by one function, on the page and in its download
  gamm_draw_dur_map <- function() {
    d     <- gamm_dur_map_data()
    marks <- gamm_dur_effect_data()
    req(d, marks, length(gamm_map_tones(d)) > 0)
    gamm_draw_aligned(gamm_dur_map_plot(d, marks, gamm_fit_obj(), gamm_map_pick()),
                      gamm_dur_effect_plot(marks, gamm_fit_obj()))
  }
  gamm_dur_map_height <- function() {
    d <- gamm_dur_map_data()
    if (is.null(d)) 400 else gamm_dur_effect_height(d[d$tone %in% gamm_map_tones(d), ])
  }
  output$gamm_dur_map_plot <- renderPlot(gamm_draw_dur_map(), width = 800,
                                         height = gamm_dur_map_height)

  gamm_draw_dur_effect <- function() {
    d   <- gamm_dur_effect_data()
    map <- gamm_dur_map_data()
    req(d)
    p <- gamm_dur_effect_plot(d, gamm_fit_obj())
    if (is.null(map) || !length(gamm_map_tones(map))) return(print(p))
    gamm_draw_aligned(p, gamm_dur_map_plot(map, d, gamm_fit_obj()))
  }
  gamm_dur_curves_height <- function() {
    d <- gamm_dur_effect_data()
    if (is.null(d)) 400 else gamm_dur_effect_height(d)
  }
  output$gamm_dur_effect_plot <- renderPlot(gamm_draw_dur_effect(), width = 800,
                                            height = gamm_dur_curves_height)

  # A download of the figure at its size on the page (72 pixels to the inch),
  # at 300 dpi, in the font of the tab's other downloads. The device is open
  # before the figure is laid out, so the text is measured on it.
  gamm_figure_download <- function(suffix, draw, height) {
    name <- function() paste0(input$gamm_filename, suffix)
    downloadHandler(filename = name, content = function(file) {
      png_device <- if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else grDevices::png
      png_device(file, width = 800 / 72, height = height() / 72, units = "in", res = 300)
      tryCatch(draw(), finally = grDevices::dev.off())
      showNotification(paste("Plot saved as", name()), type = "message", duration = 4)
    })
  }
  output$gamm_dur_effect_download <-
    gamm_figure_download("_duration.png", gamm_draw_dur_effect, gamm_dur_curves_height)
  output$gamm_dur_map_download <-
    gamm_figure_download("_heatmaps.png", gamm_draw_dur_map, gamm_dur_map_height)
  # The diagnostic plots in one image: the four residual panels and the ACF
  output$gamm_diag_download <- gamm_figure_download("_diagnostics.png", function() {
    diag <- req(gamm_diag_data())
    gamm_draw_diag(c(gamm_diag_resid_grobs(diag), list(gamm_diag_acf_ggplot(diag))),
                   layout_matrix = rbind(c(1, 2), c(3, 4), c(5, 5)), heights = c(280, 280, 260))
  }, function() 820)

  # --- Pairwise tone differences (any fit) ---
  # Later tone minus earlier tone, or each tone against one tone, with a
  # pointwise 95% confidence interval (gamm_tone_differences(), R/gamm.R).
  # The tones are those of the curves, in their order.
  gamm_pair_tones <- reactive({
    pdat <- gamm_plot_data()
    if (is.null(pdat) || is.null(gamm_fit_obj())) return(NULL)
    unique(as.character(pdat$tone))
  })

  gamm_pairs_data <- reactive({
    tones <- gamm_pair_tones()
    if (length(tones) < 2) return(NULL)
    mode    <- input$gamm_pair_mode
    against <- if (!is.null(mode) && mode %in% tones) mode
    tryCatch(gamm_tone_differences(gamm_fit_obj(), against = against, n = 200),
             error = function(e) {
               showNotification(paste("The tone differences could not be computed:",
                                      conditionMessage(e)), type = "error", duration = 10)
               NULL
             })
  })

  # Up to 5 panels a row, about 190 px tall each, plus the axes. Fewer
  # panels than 3 get a narrower plot, so they are not stretched. It is
  # still 640 px wide, so a long axis title fits.
  gamm_pairs_layout <- function(n_pairs) {
    ncol <- max(1L, min(5L, as.integer(n_pairs)))
    nrow <- ceiling(n_pairs / ncol)
    list(ncol = ncol, nrow = nrow, width = min(800, max(640, 200 + 200 * ncol)),
         height = 190 * nrow + 110)
  }

  gamm_pairs_plot <- function(d, fit) {
    cn  <- fit$col_names
    lay <- gamm_pairs_layout(nlevels(d$pair))
    seq_axis <- identical(attr(d, "time_axis"), "sequential")
    # The difference again where the interval excludes 0, NA elsewhere, so
    # each such stretch is its own red line. A stretch of one time point has
    # no line, so it gets a red dot.
    lone   <- d$excludes_zero &
      !ave(d$excludes_zero, d$pair, FUN = function(x) c(FALSE, x[-length(x)])) &
      !ave(d$excludes_zero, d$pair, FUN = function(x) c(x[-1], FALSE))
    d$red  <- ifelse(d$excludes_zero & !lone, d$diff, NA_real_)
    d$lone <- ifelse(lone, d$diff, NA_real_)
    p <- ggplot(d, aes(x = time, y = diff)) +
      gamm_seq_layers(d) +
      geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40", linewidth = 0.5) +
      geom_ribbon(aes(ymin = lower, ymax = upper), fill = "grey55", alpha = 0.3, colour = NA) +
      geom_line(colour = "grey15", linewidth = 0.8) +
      geom_line(aes(y = red), colour = "#c0392b", linewidth = 1.8, na.rm = TRUE) +
      geom_point(aes(y = lone), colour = "#c0392b", size = 2.2, na.rm = TRUE) +
      facet_wrap(~ pair, ncol = lay$ncol) +
      # One row of panels is short, so the y title takes two lines there
      labs(x = gamm_x_label(cn$time, seq_axis),
           y = paste0("Difference in predicted", if (lay$nrow == 1) "\n" else " ",
                      f0_axis_label(cn$f0)))
    p + cjk_family_theme(p)
  }

  output$gamm_pairs_ui <- renderUI({
    tones <- gamm_pair_tones()
    if (length(tones) < 2) return(NULL)
    choices <- c("All pairs" = "__all__",
                 stats::setNames(tones, paste("Each tone against", tones)))
    sel <- isolate(input$gamm_pair_mode)
    if (is.null(sel) || !sel %in% choices) sel <- "__all__"
    tagList(
      tags$h4(style = "margin-top: 18px;", "Pairwise tone differences"),
      selectInput("gamm_pair_mode", "Compare:", choices = choices, selected = sel,
                  width = "320px"),
      tags$div(class = "plot-spinner-wrap",
        plotOutput("gamm_pairs_plot", height = "auto", width = "800px"),
        tags$div(class = "plot-spinner")
      ),
      uiOutput("gamm_pairs_caption"),
      downloadButton("gamm_pairs_download", "Download pairwise plot")
    )
  })

  output$gamm_pairs_caption <- renderUI({
    d <- gamm_pairs_data()
    if (is.null(d)) return(NULL)
    mode  <- input$gamm_pair_mode
    first <- if (!is.null(mode) && mode %in% gamm_pair_tones())
               sprintf("Each tone minus %s.", mode)
             else "Later tone minus earlier tone, in the order of the Tone menu."
    tags$p(style = "font-size: 0.82rem; color: #777; margin: 4px 0 8px; max-width: 800px;",
      paste(c(first,
              "Shaded: pointwise 95% confidence interval. Red: where it excludes 0.",
              "With many pairs, some stretches will be red by chance.",
              if (!is.null(attr(d, "duration_at"))) "Each tone at its own median duration."),
            collapse = " "))
  })

  output$gamm_pairs_plot <- renderPlot({
    d <- gamm_pairs_data()
    req(d)
    gamm_pairs_plot(d, gamm_fit_obj())
  }, width = function() {
    d <- gamm_pairs_data()
    if (is.null(d)) 800 else gamm_pairs_layout(nlevels(d$pair))$width
  }, height = function() {
    d <- gamm_pairs_data()
    if (is.null(d)) 300 else gamm_pairs_layout(nlevels(d$pair))$height
  })

  output$gamm_pairs_download <- downloadHandler(
    filename = function() paste0(input$gamm_filename, "_pairwise.png"),
    content = function(file) {
      d <- gamm_pairs_data()
      req(d)
      lay <- gamm_pairs_layout(nlevels(d$pair))
      dur <- if (!is.null(attr(d, "duration_at"))) "Each tone at its own median duration."
      cap <- gamm_png_caption(dur)
      ggsave(file, plot = gamm_pairs_plot(d, gamm_fit_obj()) + cap,
             width = lay$width / 100, height = (lay$height + if (!is.null(cap)) 25 else 0) / 100,
             dpi = 300)
      showNotification(paste("Plot saved as", paste0(input$gamm_filename, "_pairwise.png")),
                       type = "message", duration = 4)
    }
  )

  # --- Download handler (plot image) ---
  output$gamm_download <- downloadHandler(
    filename = function() {
      paste0(input$gamm_filename, ".png")
    },
    content = function(file) {
      req(gamm_plot_data())
      p   <- gamm_prediction_plot(gamm_plot_data(), gamm_fit_obj(), isTRUE(input$gamm_line_by_tone),
                                  input$gamm_plot_tones, gamm_first_on(gamm_plot_data()))
      cap <- gamm_png_caption(gamm_dur_caption_text(gamm_plot_data(), gamm_fit_obj()))
      # Each line of the caption makes the image a little taller
      extra <- if (is.null(cap)) 0 else 0.25 * length(strsplit(cap$caption, "\n")[[1]])
      ggsave(file, plot = p + cap, width = 8,
             height = gamm_plot_height(gamm_plot_data()) / 100 + extra, dpi = 300)
      showNotification(paste("Plot saved as", paste0(input$gamm_filename, ".png")),
                       type = "message", duration = 4)
    }
  )

  # --- Download handler (model .rds) ---
  output$gamm_download_model <- downloadHandler(
    filename = function() {
      paste0(input$gamm_filename, "_model.rds")
    },
    content = function(file) {
      req(gamm_model())
      fname <- paste0(input$gamm_filename, "_model.rds")
      saveRDS(gamm_model(), file)
      showNotification(paste("Model saved as", fname), type = "message", duration = 4)
    }
  )

  # --- Show R code toggle ---
  gamm_code_visible <- reactiveVal(FALSE)

  observeEvent(input$gamm_show_code, {
    gamm_code_visible(!gamm_code_visible())
  })

  output$gamm_r_code <- renderUI({
    req(gamm_code_visible())
    req(input$gamm_token_var, input$gamm_f0_var, input$gamm_time_var,
        input$gamm_speaker_var, input$gamm_tone_var, input$gamm_item_var)

    token_var   <- input$gamm_token_var
    f0_var      <- input$gamm_f0_var
    time_var    <- input$gamm_time_var
    speaker_var <- input$gamm_speaker_var
    tone_var    <- input$gamm_tone_var
    item_var    <- input$gamm_item_var
    k_val       <- as.integer(input$gamm_k)
    bs_type     <- input$gamm_bs
    # The random effects as the fit uses them (gamm_re_use()): no speaker
    # terms with one speaker, no item terms with one item
    use         <- gamm_re_use()
    ri_speaker  <- use$ri_speaker
    ri_item     <- use$ri_item
    rs_item     <- use$rs_item
    has_item    <- rs_item != "none" || isTRUE(ri_item)
    rs_type     <- use$rs_type
    use_ar1     <- input$gamm_ar1
    smooth_type <- input$gamm_smooth_type
    dur_var     <- input$gamm_dur_var
    use_dur     <- !is.null(dur_var) && dur_var != "none"
    dur_by_tone <- use_dur && isTRUE(input$gamm_dur_by_tone)
    line_types  <- isTRUE(input$gamm_line_by_tone)
    # The tones picked in the menu above the plot, if a fit is there, its
    # Tone category is the one in the menu now (the code below reads the
    # menus) and its tones are still in that column of the data (another data
    # set, or a relabel in Curate, can change them): the code draws only
    # those, in the colours (and line types) the app gives them
    # (pred_tone_view(), global.R)
    pd_now      <- gamm_plot_data()
    fit_tone    <- gamm_fit_obj()$col_names$tone
    data_tones  <- tryCatch(unique(as.character(active_data()[[tone_var]])),
                            error = function(e) NULL)
    tone_view   <- if (!is.null(pd_now) && identical(fit_tone, tone_var) &&
                       all(unique(as.character(pd_now$tone)) %in% data_tones))
                     pred_tone_view(unique(as.character(pd_now$tone)), input$gamm_plot_tones,
                                    isTRUE(attr(pd_now, "word_tones")),
                                    isTRUE(attr(pd_now, "word_spans")))
    # Whole words as tokens with a label per syllable: each curve only where
    # its label's rows are, and a word tone's syllables in one colour, as
    # the app draws them (cut_word_spans(), global.R)
    spans       <- !is.null(tone_view) && isTRUE(attr(pd_now, "word_spans"))
    cut_spans   <- spans && is.data.frame(attr(pd_now, "time_coverage"))
    # The By-first-tone plot, as the app draws it (gamm_first_on()): every
    # tone, so no picks
    first_combos <- if (!is.null(tone_view) && gamm_first_on(pd_now)) gamm_combos(pd_now)
    filtered    <- !is.null(tone_view$pos) && is.null(first_combos)
    q_named     <- function(v) paste0('c(', paste0('"', tone_view$shown, '" = "', v, '"',
                                                   collapse = ', '), ')')
    # With spans, the colours and line types are named by word tone
    if (spans) {
      shown_words <- pred_tone_keys(tone_view$shown, TRUE)
      q_named <- function(v) {
        k <- !duplicated(shown_words)
        paste0('c(', paste0('"', shown_words[k], '" = "', v[k], '"', collapse = ', '), ')')
      }
    }
    # The columns in the model besides time: rows without one of them are not
    # fitted
    model_cols  <- c(f0_var, tone_var,
      if (isTRUE(ri_speaker) || rs_type != "none") speaker_var,
      if (has_item) item_var,
      if (use_dur) dur_var)

    # Build formula string for display
    if (smooth_type == "separate") {
      smooth_term <- paste0('s(time_norm, by = ', tone_var, ', k = ', k_val, ', bs = "', bs_type, '")')
      formula_display <- paste0(f0_var, ' ~ ', tone_var, ' + ', smooth_term)
    } else {
      ref_smooth <- paste0('s(time_norm, k = ', k_val, ', bs = "', bs_type, '")')
      diff_smooth <- paste0('s(time_norm, by = ', tone_var, '.ord, k = ', k_val, ', bs = "', bs_type, '")')
      formula_display <- paste0(f0_var, ' ~ ', tone_var, '.ord + ', ref_smooth, ' + ', diff_smooth)
    }
    if (use_dur) {
      # The duration terms as fit_gamm() builds them (gamm_duration_terms()
      # in R/gamm.R, which the app cannot call). With duration x tone: the
      # duration smooths by tone and ti(time, duration) by tone, plus the
      # reference terms for difference smooths. A ti() term has the time
      # smooth's basis and k for time, and a cubic regression spline with
      # k = 5 for duration.
      dur_terms <- if (!dur_by_tone) {
        paste0('s(', dur_var, ')')
      } else {
        tone_by <- if (smooth_type == "separate") tone_var else paste0(tone_var, '.ord')
        ti_args <- paste0('k = c(', k_val, ', 5), bs = c("', bs_type, '", "cr")')
        c(if (smooth_type != "separate") paste0('s(', dur_var, ')'),
          paste0('s(', dur_var, ', by = ', tone_by, ')'),
          if (smooth_type != "separate") paste0('ti(time_norm, ', dur_var, ', ', ti_args, ')'),
          paste0('ti(time_norm, ', dur_var, ', by = ', tone_by, ', ', ti_args, ')'))
      }
      formula_display <- paste0(formula_display, ' + ', paste(dur_terms, collapse = ' + '))
    }
    tone_code_var <- if (smooth_type == "separate") tone_var else paste0(tone_var, ".ord")
    # "Speaker by Tone" and "Item by Tone" smooths go by the plain tone factor
    # with either smooth type, as in fit_gamm(). Only the options with a
    # reference smooth use the ordered factor of difference smooths. With
    # difference smooths, the code then makes both factors.
    plain_tone_too <- smooth_type != "separate" &&
      (rs_type == "speaker_by_tone" || rs_item == "item_by_tone")
    # The terms of gamm_random_smooths() in R/gamm.R, which the app cannot call
    smooth_terms <- function(strategy, group) {
      fs <- function(g, by = NULL)
        paste0('s(time_norm, ', g, if (!is.null(by)) paste0(', by = ', by),
               ', bs = "fs", m = 1, k = ', k_val, ')')
      switch(sub("^(speaker|item)", "group", strategy),
        group         = fs(group),
        group_tone    = fs(paste0(group, '.', tone_var)),
        group_by_tone = fs(group, tone_var),
        ref_diff      = c(fs(group), fs(group, tone_code_var)))
    }
    random_parts <- c(
      if (rs_type != "none") smooth_terms(rs_type, speaker_var)
      else if (isTRUE(ri_speaker)) paste0('s(', speaker_var, ', bs = "re")'),
      if (rs_item != "none") smooth_terms(rs_item, item_var)
      else if (isTRUE(ri_item)) paste0('s(', item_var, ', bs = "re")'))
    if (length(random_parts) > 0) {
      formula_display <- paste0(formula_display, ' + ', paste(random_parts, collapse = ' + '))
    }

    # The random effects to leave out of the curves, as gamm_exclude_terms()
    # in R/gamm.R does. The code finds them in the model by the speaker or item
    # in them, so it still does when the user changes the item or speaker terms
    # in the formula. predict() leaves a term out only by its full name, and a
    # smooth by tone has one term per tone.
    re_groups <- c(
      if (rs_type != "none" || isTRUE(ri_speaker)) speaker_var,
      if (rs_type == "speaker_tone") paste0(speaker_var, '.', tone_var),
      if (has_item) item_var,
      if (rs_item == "item_tone") paste0(item_var, '.', tone_var))
    re_code <- if (length(re_groups)) paste0(
      '# Random effects to leave out of the curves: every smooth with\n',
      '# ', paste(re_groups, collapse = ' or '), ' in it\n',
      're_terms <- unlist(lapply(model$smooth, function(s) {\n',
      '  if (any(s$term %in% c(', paste0('"', re_groups, '"', collapse = ', '), '))) s$label\n',
      '}))\n') else ""
    # The curves leave out s(duration), drawn at the mean duration. With
    # duration x tone they keep the duration terms, each tone at its own
    # median duration.
    dur_label   <- if (use_dur && !dur_by_tone) paste0('"s(', dur_var, ')"')
    exclude_str <- if (!length(re_groups)) {
      if (is.null(dur_label)) 'NULL' else dur_label
    } else if (is.null(dur_label)) 're_terms' else paste0('c(re_terms, ', dur_label, ')')

    # Use the actual uploaded filename if known so the snippet visually
    # matches the dataset; users may need to adjust the path on disk.
    ds_name <- if (!is.null(input$dataset_name) && nzchar(input$dataset_name))
                 paste0(input$dataset_name, ".csv")
               else "your_data.csv"

    # The code reads the uploaded file. When this tab used other data, a note
    # at the top says so, and how to get that data. A source counts only when
    # its data exists, as in active_data().
    src      <- input$gamm_dataset
    src_data <- switch(if (is.null(src)) "" else src,
                       normalised = normalised_data, curated = curated_data,
                       curated_norm = curated_norm_data, clustered = cluster_data)
    if (is.null(src_data) || is.null(src_data())) src <- "uploaded"
    src_note <- switch(src,
      normalised = c(
        "# Note: this tab used the Normalised data, not the uploaded file read below.",
        "# After the lines that read and prepare that file, add the Normalise tab's",
        "# steps with that tab's settings: shinytone::normalise_f0(), and",
        norm_time_lines(time_var, token_var, tryCatch(dataset(), error = function(e) NULL),
                        tone_var)),
      curated = c(
        "# Note: this tab used the Curated data, not the uploaded file read below.",
        "# Read the Curate tab's \"Curated CSV (analysis-ready)\" download in place of",
        "# that file, and leave out the Start-page steps below: the download has them."),
      curated_norm = c(
        "# Note: this tab used the Curated + normalised data, not the uploaded file",
        "# read below. Read the Curate tab's \"Curated CSV (analysis-ready)\" download",
        "# in place of that file, and leave out the Start-page steps below: the",
        "# download has them. Then add the Normalise tab's steps with that tab's",
        "# settings: shinytone::normalise_f0(), and",
        norm_time_lines(time_var, token_var,
                        if (!is.null(curated_data)) tryCatch(curated_data(), error = function(e) NULL),
                        tone_var)),
      clustered = c(
        "# Note: this tab used the Clustered data, not the uploaded file read below.",
        "# Read the Cluster tab's \"Download clustered CSV\" file in place of that",
        "# file, and leave out the Start-page steps below: the download has them."))
    src_note <- if (length(src_note)) paste0(paste(src_note, collapse = "\n"), "\n\n") else ""

    # Mirror fit_gamm()'s auto-detection so the snippet reproduces the app's
    # fit: an already-normalised [0, 1] time column is used as-is, anything
    # else is rescaled per token from its first f0 to its last. The name goes
    # in too, as in resolve_time_norm(), so a token_t01 or time_prop column
    # keeps its decision after rows without f0 are removed.
    df_now  <- tryCatch(active_data(), error = function(e) NULL)
    prenorm <- !is.null(df_now) && all(c(time_var, token_var) %in% names(df_now)) &&
      time_already_normalised(df_now[[time_var]], df_now[[token_var]], name = time_var)
    # A sequential landmark axis (<tier>_tseq or <tier>_tbound) is kept on
    # its own scale, as fit_gamm() does; predictions then span its observed
    # range.
    seq_axis <- grepl("_(tseq|tbound)$", time_var)
    tseq_axis <- grepl("_tseq$", time_var)
    norm_block <- if (seq_axis && !tseq_axis) {
      paste0(
      '# ', time_var, ' puts the syllables in sequence, gap kept: 0 is the first\n',
      '# f0, and the TextGrid boundaries are at 1, 2, and so on. Use it as it is,\n',
      '# so the boundaries stay at whole numbers.\n',
      'dat$time_norm <- dat$', time_var, '\n\n')
    } else if (seq_axis) {
      paste0(
      '# ', time_var, ' puts the syllables in sequence: syllable i runs from its\n',
      '# first f0 to its last over [i - 1, i]. Use it as it is, so the boundaries\n',
      '# stay at whole numbers.\n',
      'dat$time_norm <- dat$', time_var, '\n\n')
    } else if (prenorm) {
      paste0(
      '# ', time_var, ' is already on [0, 1]: use it as it is\n',
      '# (no per-token rescale: 0 and 1 stay where the column puts them)\n',
      'dat$time_norm <- pmin(pmax(dat$', time_var, ', 0), 1)\n\n')
    } else {
      # resolve_time_norm(f0 =)'s rescale: from each token's first f0 to its
      # last, over the rows with a time and f0 (0 Hz is NA after
      # zero_hz_to_na()), so rows without f0 at the token's edges do not
      # move it, with the rows removed or kept. Rows before the first f0 or
      # after the last get NA, and a token whose f0 is all at one time point
      # gets 0.5 there.
      paste0(
      '# Normalise time to [0, 1] within each token, from its first f0 to its\n',
      '# last, as the app does. Rows before the first f0 or after the last get\n',
      '# NA. A token whose f0 is all at one time point sits at 0.5 there.\n',
      'rescale01 <- function(t, has_f0) {\n',
      '  ok <- has_f0 & is.finite(t)\n',
      '  if (!any(ok)) return(rep(NA_real_, length(t)))\n',
      '  t_min <- min(t[ok])\n',
      '  t_max <- max(t[ok])\n',
      '  if (t_max == t_min) return(ifelse(t == t_min, 0.5, NA_real_))\n',
      '  p <- (t - t_min) / (t_max - t_min)\n',
      '  p[p < 0 | p > 1] <- NA\n',
      '  p\n',
      '}\n',
      'dat <- dat %>%\n',
      '  group_by(', token_var, ') %>%\n',
      '  mutate(time_norm = rescale01(', time_var, ', is.finite(', f0_var, '))) %>%\n',
      '  ungroup()\n\n')
    }

    # Keep the rows the model fits, as fit_gamm() does: bam() leaves out rows
    # that lack a model variable, such as rows without f0 at a token's edges.
    # Time is normalised above, from each token's first f0 to its last; rows
    # outside are NA and drop out with the other rows the model leaves out.
    # The rows go before the factors are made, so the factor
    # levels, the AR1 start marker and the prediction grid (its time range and
    # its reference levels) all come from the rows the model uses.
    fit_vars <- unique(append(model_cols, "time_norm", after = 1))

    code_text <- paste0(
      'library(dplyr)\n',
      'library(mgcv)\n',
      'library(ggplot2)\n\n',
      # The Start-page steps (discarded tokens, metadata, durations, rows
      # without f0) come first, so the code fits the rows the app fits.
      src_note,
      paste(read_data_code(ds_name, start = if (is.null(start_settings)) NULL else start_settings()),
            collapse = "\n"), '\n\n',
      norm_block,
      '# Keep the rows the model fits (bam() leaves out rows without f0)\n',
      'dat <- dat[complete.cases(dat[, c(', paste0('"', fit_vars, '"', collapse = ', '), ')]), ]\n\n',
      '# Ensure factor variables\n',
      'dat$', speaker_var, ' <- as.factor(dat$', speaker_var, ')\n',
      'dat$', item_var, ' <- as.factor(dat$', item_var, ')\n'
    )

    tone_now <- if (!is.null(df_now)) df_now[[tone_var]]
    if (smooth_type == "separate") {
      code_text <- paste0(code_text,
        tone_factor_code(tone_var, tone_now), '\n')
    } else {
      code_text <- paste0(code_text,
        tone_factor_code(tone_var, tone_now, ordered = TRUE,
                         to = paste0(tone_var, '.ord')), '\n',
        'contrasts(dat$', tone_var, '.ord) <- "contr.treatment"\n',
        if (plain_tone_too) paste0(
          '# The ', paste(c(if (rs_type == "speaker_by_tone") 'Speaker by Tone',
                            if (rs_item == "item_by_tone") 'Item by Tone'), collapse = ' and '),
          ' smooths go by the plain tone factor\n',
          tone_factor_code(tone_var, tone_now), '\n'))
    }
    if (rs_type == "speaker_tone") {
      code_text <- paste0(code_text,
        'dat$', speaker_var, '.', tone_var, ' <- interaction(dat$', speaker_var, ', dat$', tone_var, ', drop = TRUE)\n')
    }
    if (rs_item == "item_tone") {
      code_text <- paste0(code_text,
        'dat$', item_var, '.', tone_var, ' <- interaction(dat$', item_var, ', dat$', tone_var, ', drop = TRUE)\n')
    }
    code_text <- paste0(code_text, '\n')

    # bam() warns in R too, where fit_gamm() is not there to set the message
    # apart. It does so when two of the smooths, fixed or random, are over
    # time with the same `by` tone factor (or both without one), unless the
    # model has a ti().
    by_factors <- function(strategy) switch(sub("^(speaker|item)", "group", strategy),
      group = , group_tone = "", group_by_tone = tone_var, ref_diff = c("", tone_code_var))
    repeated_smooths <- !dur_by_tone &&
      anyDuplicated(c(if (smooth_type == "separate") tone_var else c("", tone_code_var),
                      by_factors(rs_type), by_factors(rs_item))) > 0
    if (repeated_smooths) code_text <- paste0(code_text,
      '# You can ignore the warning "model has repeated 1-d smooths of same\n',
      '# variable". It only indicates that several smooths in the model are over\n',
      '# time, in the fixed effects and the random effects (Wieling, 2025,\n',
      '# ', gamm_wieling_url, ').\n')
    # The terms of a column with one value, left out as in the app
    one_value <- function(n, what, col) paste0(paste(strwrap(paste0(
      "The rows with f0 have ", if (n == 0) "no value" else "one value", " in ", col,
      ", so the model has no ", what, " random effects, as in the app."), width = 76,
      prefix = "# "), collapse = "\n"), "\n")
    groups_left_out <- paste0(
      if (length(use$out_speaker)) one_value(use$groups$speakers, "speaker", speaker_var),
      if (length(use$out_item)) one_value(use$groups$items, "item", item_var))
    if (use_ar1) {
      code_text <- paste0(code_text,
        '# Create AR1 start event column: the first row of each token\n',
        if (tseq_axis) paste0(
        '# Rows at the same time (one syllable\'s last f0 and the next one\'s first)\n',
        '# keep their order in the file, as in the app: give each token\'s rows in\n',
        '# time order.\n'),
        'dat <- dat %>%\n',
        '  arrange(', token_var, ', time_norm) %>%\n',
        '  group_by(', token_var, ') %>%\n',
        '  mutate(start_event = row_number() == 1) %>%\n',
        '  ungroup()\n\n',
        groups_left_out,
        '# Fit initial model (to estimate rho)\n',
        'model_init <- bam(\n',
        '  ', formula_display, ',\n',
        '  data = dat,\n',
        '  discrete = TRUE\n',
        ')\n\n',
        '# Estimate AR1 rho from the lag-1 autocorrelation within tokens\n',
        'r    <- resid(model_init) - mean(resid(model_init))\n',
        'same <- which(dat$', token_var, '[-1] == dat$', token_var, '[-nrow(dat)])\n',
        'rho  <- sum(r[-1][same] * r[-length(r)][same]) / sum(r^2)\n',
        'cat("Estimated rho:", round(rho, 4), "\\n")\n\n',
        '# Refit with AR1 correction\n',
        'model <- bam(\n',
        '  ', formula_display, ',\n',
        '  data = dat,\n',
        '  rho = rho,\n',
        '  AR.start = dat$start_event,\n',
        '  discrete = TRUE\n',
        ')\n\n'
      )
    } else {
      code_text <- paste0(code_text,
        groups_left_out,
        '# Fit GAMM\n',
        'model <- bam(\n',
        '  ', formula_display, ',\n',
        '  data = dat,\n',
        '  discrete = TRUE\n',
        ')\n\n'
      )
    }

    # Prediction code — use appropriate tone variable
    tone_var_pred <- if (smooth_type == "separate") tone_var else paste0(tone_var, ".ord")
    # The plot's key: the tone, or with spans the word tone
    key_col <- if (spans) 'word_tone' else tone_var_pred
    # The x axis title of the plots, as in the app
    x_lab <- gamm_x_label(time_var, seq_axis)

    code_text <- paste0(code_text,
      '# View results\n',
      'summary(model)\n\n',
      '# To compare this model with another by AIC, as the app does, fit both to the\n',
      '# same rows', if (use_ar1) ' with the same rho', ' and run AIC(model, other_model). Lower is better, but\n',
      '# a larger model can win by 100 points or more when there is no effect\n',
      '# (see ?shinytone::compare_gamm).\n\n')

    # Diagnostics block — mirrors the app's "Run model diagnostics" panel so the
    # exported script reproduces it. Points at the standard packages.
    acf_line <- if (use_ar1) {
      paste0('acf_resid(model)   # AR1 fit: uses the stored AR.start/rho to\n',
             '                   # show the whitened residuals (did AR1 work?)\n')
    } else {
      paste0('acf_resid(model, split_pred = list(dat$', token_var, '))  # per-token ACF\n')
    }
    code_text <- paste0(code_text,
      '# --- Model diagnostics ---\n',
      '# Base mgcv checks: residual plots (Q-Q, residuals vs linear predictor,\n',
      '# histogram, response vs fitted) and basis-dimension (k) adequacy.\n',
      'par(mfrow = c(2, 2))\n',
      'gam.check(model)\n',
      'k.check(model)                 # k-index < 1 with small p-value => raise k, refit, compare the curves\n',
      '# Smooth-term collinearity (0 = independent, 1 = confounded). It stops with\n',
      '# "singular matrix" when a speaker or an item never occurs with a tone that\n',
      '# its smooths go by. The app still shows the table then\n',
      '# (shinytone::diagnose_gamm()). try() lets the rest of the code run.\n',
      'try(concurvity(model, full = TRUE))\n\n',
      '# Residual autocorrelation, respecting token boundaries (the app\'s ACF panel).\n',
      '# itsadug::acf_resid is the standard tool in phonetics GAMM workflows:\n',
      '#   install.packages("itsadug")\n',
      'library(itsadug)\n',
      acf_line,
      '\n# gratia gives ggplot-based equivalents if you prefer:\n',
      '#   gratia::appraise(model); gratia::draw(model)\n\n')

    code_text <- paste0(code_text,
      if (seq_axis) paste0(
      '# Predict population-level smooth curves over the span the model fits.\n',
      '# dat holds only the rows the model fits, so the time range and the\n',
      '# levels below come from them.\n')
      else paste0(
      '# Predict population-level smooth curves on the 0-1 axis, as the app does.\n',
      '# dat holds only the rows the model fits, so the levels below come from them.\n'),
      'tone_levels <- levels(dat$', tone_var_pred, ')\n',
      'newdat <- expand.grid(\n',
      if (seq_axis)
        '  time_norm = seq(min(dat$time_norm, na.rm = TRUE), max(dat$time_norm, na.rm = TRUE), length.out = 200),\n'
      else
        '  time_norm = seq(0, 1, length.out = 200),\n',
      '  ', tone_var_pred, ' = tone_levels\n',
      ')\n',
      'newdat$', speaker_var, ' <- levels(dat$', speaker_var, ')[1]\n',
      'newdat$', item_var, ' <- levels(dat$', item_var, ')[1]\n'
    )
    if (rs_type == "speaker_tone") {
      # predict() needs every model variable; the term itself is excluded.
      code_text <- paste0(code_text,
        'newdat$', speaker_var, '.', tone_var, ' <- levels(dat$', speaker_var, '.', tone_var, ')[1]\n')
    }
    if (rs_item == "item_tone") {
      code_text <- paste0(code_text,
        'newdat$', item_var, '.', tone_var, ' <- levels(dat$', item_var, '.', tone_var, ')[1]\n')
    }
    if (plain_tone_too) {
      # The Speaker by Tone and Item by Tone smooths read the plain tone
      # factor, as predict_gamm() gives it.
      code_text <- paste0(code_text,
        'newdat$', tone_var, ' <- factor(as.character(newdat$', tone_var, '.ord), levels = levels(dat$',
        tone_var, '))\n')
    }

    if (dur_by_tone) {
      # As predict_gamm() does it, one duration per token and tone (the mean
      # over its rows), then each tone's median over its tokens
      code_text <- paste0(code_text,
        '\n# Each tone at its own median duration, as the app draws it. One value\n',
        '# per token and tone (the mean over its rows; a whole word with a label per\n',
        '# syllable has one per label), then the median over the tone\'s tokens.\n',
        'tok_key  <- interaction(dat$', token_var, ', dat$', tone_var, ', drop = TRUE, sep = "\\r")\n',
        'tok_dur  <- tapply(dat$', dur_var, ', tok_key, mean)\n',
        'tok_tone <- tapply(as.character(dat$', tone_var, '), tok_key, function(x) x[1])\n',
        'dur_at   <- tapply(tok_dur, factor(tok_tone, levels = tone_levels), median)\n',
        'dur_at\n',
        'newdat$', dur_var, ' <- as.numeric(dur_at[as.character(newdat$', tone_var_pred, ')])\n')
    } else if (use_dur) {
      code_text <- paste0(code_text,
        'newdat$', dur_var, ' <- mean(dat$', dur_var, ', na.rm = TRUE)\n')
    }

    code_text <- paste0(code_text,
      if (nzchar(re_code)) '\n', re_code,
      '\npreds <- predict(model, newdata = newdat,\n',
      '                 exclude = ', exclude_str, ',\n',
      '                 se.fit = TRUE)\n',
      'newdat$fit <- preds$fit\n',
      'newdat$se <- preds$se.fit\n\n',
      if (cut_spans) paste0(
      '# Each token is a whole word and each syllable has its own label, so a\n',
      '# label\'s rows fill only its syllable\'s stretch of the axis. Each curve\n',
      '# is kept from its label\'s first time to its last, to a grid step.\n',
      't_first   <- tapply(dat$time_norm, dat$', tone_var_pred, ', min)\n',
      't_last    <- tapply(dat$time_norm, dat$', tone_var_pred, ', max)\n',
      'grid_step <- diff(sort(unique(newdat$time_norm)))[1]\n',
      'lab       <- as.character(newdat$', tone_var_pred, ')\n',
      'newdat_all <- newdat   # the sections after the plot use the whole grid\n',
      'newdat    <- newdat[newdat$time_norm >= t_first[lab] - grid_step &\n',
      '                    newdat$time_norm <= t_last[lab] + grid_step, ]\n\n'),
      if (spans && is.null(first_combos)) paste0(
      '# A word tone\'s syllables in one colour, one after the other\n',
      'newdat$word_tone <- factor(sub("_[0-9]+$", "", as.character(newdat$', tone_var_pred, ')),\n',
      '                           levels = unique(sub("_[0-9]+$", "", tone_levels)))\n'),
      '# Plot predicted smooth curves with 95% CI\n',
      if (!is.null(first_combos)) gamm_first_code(first_combos, tone_var, tone_var_pred,
                                                  combo_word_set(pd_now), line_types, seq_axis,
                                                  tseq_axis, x_lab, f0_var,
                                                  if (dur_by_tone) dur_var, spans,
                                                  {
                                                    fe <- gamm_first_ends(cut_word_spans(pd_now),
                                                                          first_combos)
                                                    if (is.null(fe)) 0.17 else fe$room
                                                  })
      else paste0(
      if (filtered) paste0(
      '# Only the tones picked in the app ("Tones in the plot"), in the colours\n',
      '# the app gives them\n',
      'tones_shown <- c(', paste0('"', tone_view$shown, '"', collapse = ', '), ')\n',
      'tone_cols <- ', q_named(pred_tone_colours[tone_view$pos]), '\n',
      'ggplot(newdat[newdat$', tone_var_pred, ' %in% tones_shown, ], aes(x = time_norm, y = fit,\n')
      else 'ggplot(newdat, aes(x = time_norm, y = fit,\n',
      '                   colour = ', key_col, ', fill = ', key_col,
      if (spans) paste0(', group = ', tone_var_pred), ')) +\n',
      if (seq_axis) paste0(
      if (tseq_axis) '  # dashed line where one syllable\'s f0 ends and the next begins (1, 2, ...)\n'
      else '  # dashed line at each TextGrid boundary (1, 2, ...)\n',
      '  geom_vline(xintercept = seq_len(ceiling(max(dat$time_norm, na.rm = TRUE)) - 1),\n',
      '             linetype = "dashed", colour = "grey55") +\n'),
      '  geom_ribbon(aes(ymin = fit - 1.96 * se,\n',
      '                  ymax = fit + 1.96 * se),\n',
      '             alpha = 0.2, colour = NA) +\n',
      if (line_types && filtered) paste0(
      '  geom_line(aes(linetype = ', key_col, '), linewidth = 1.2) +\n',
      '  # a line type for each tone, for print\n',
      '  scale_linetype_manual(values = ', q_named(gamm_line_types[tone_view$pos]), ') +\n')
      else if (line_types) paste0(
      '  geom_line(aes(linetype = ', key_col, '), linewidth = 1.2) +\n',
      '  # a line type for each tone, for print (they repeat after the eighth)\n',
      '  scale_linetype_manual(values = rep_len(c(', paste0('"', gamm_line_types, '"', collapse = ', '), '),\n',
      '                                         length(tone_levels))) +\n')
      else '  geom_line(linewidth = 1.2) +\n',
      if (filtered) '  scale_colour_manual(values = tone_cols) + scale_fill_manual(values = tone_cols) +\n',
      '  labs(x = "', x_lab, '",\n',
      '       y = "Predicted ', f0_axis_label(f0_var), '",\n',
      '       colour = "', tone_var, '", fill = "', tone_var, '"',
      if (line_types) paste0(', linetype = "', tone_var, '"'), ') +\n',
      '  theme_bw(base_size = 14) +\n',
      '  theme(legend.position = "bottom"',
      if (line_types) ', legend.key.width = grid::unit(2.6, "lines")', ')\n\n'),
      # The differences and duration sections use the whole grid, as the app
      # does
      if (cut_spans) '# The whole grid again, for the sections below\nnewdat <- newdat_all\n\n')

    # The small-panel plots below get a dashed line at each boundary of a
    # sequential axis too, as in the app
    seq_vline <- if (seq_axis) paste0(
      '  geom_vline(xintercept = seq_len(ceiling(max(dat$time_norm, na.rm = TRUE)) - 1),\n',
      '             linetype = "dashed", colour = "grey70") +\n') else ''

    # How duration changes each tone: the curves again, each tone at the
    # 10th, 50th and 90th percentile of its token durations
    # (predict_gamm_duration() in R/gamm.R). quantile() at 0.5 is the median.
    if (dur_by_tone) {
      code_text <- paste0(code_text,
        '# --- How duration changes each tone ---\n',
        '# Each tone at the 10th, 50th and 90th percentile of its token durations\n',
        'probs <- c(short = 0.1, median = 0.5, long = 0.9)\n',
        'dur_curves <- do.call(rbind, lapply(names(probs), function(lab) {\n',
        '  q  <- tapply(tok_dur, factor(tok_tone, levels = tone_levels), quantile,\n',
        '               probs = probs[[lab]], names = FALSE)\n',
        '  nd <- newdat\n',
        '  nd$', dur_var, ' <- as.numeric(q[as.character(nd$', tone_var_pred, ')])\n',
        '  p  <- predict(model, newdata = nd, exclude = ', exclude_str, ', se.fit = TRUE)\n',
        '  nd$fit <- p$fit\n',
        '  nd$se  <- p$se.fit\n',
        '  nd$duration_label <- lab\n',
        '  nd\n',
        '}))\n',
        'dur_curves$duration_label <- factor(dur_curves$duration_label, levels = names(probs))\n\n',
        'ggplot(dur_curves, aes(x = time_norm, y = fit,\n',
        '                       colour = duration_label, fill = duration_label)) +\n',
        seq_vline,
        '  geom_ribbon(aes(ymin = fit - 1.96 * se, ymax = fit + 1.96 * se),\n',
        '              alpha = 0.12, colour = NA) +\n',
        '  geom_line(linewidth = 1) +\n',
        '  facet_wrap(~ ', tone_var_pred, ', ncol = 3) +\n',
        '  scale_colour_manual(values = c("', paste(gamm_dur_pal, collapse = '", "'), '"),\n',
        '                      aesthetics = c("colour", "fill")) +\n',
        '  labs(x = "', x_lab, '",\n',
        '       y = "Predicted ', f0_axis_label(f0_var), '",\n',
        '       colour = "Duration", fill = "Duration") +\n',
        '  theme_bw(base_size = 14) +\n',
        '  theme(legend.position = "bottom")\n\n')
      # The heatmaps, on the grid of predict_gamm_surface() in R/gamm.R, with
      # white lines on the dark end of the colours where the app has them
      map_pal   <- gamm_map_pick()
      map_white <- gamm_map_white[[map_pal]]
      white_top <- !is.null(map_white) && map_white[1] > 0
      code_text <- paste0(code_text,
        '# Heatmaps of predicted f0 over time and duration, from the 5th to the 95th\n',
        '# percentile of each tone\'s token durations. Solid lines join points with the\n',
        '# same f0. Horizontal dashed lines mark the three durations above.\n',
        '# itsadug::fvisgam() draws one tone in the same way, with rm.ranef = TRUE.\n',
        'surface <- do.call(rbind, lapply(tone_levels, function(tn) {\n',
        '  q <- quantile(tok_dur[tok_tone == tn], c(0.05, 0.95), names = FALSE)\n',
        '  if (isTRUE(all.equal(q[1], q[2]))) return(NULL)  # one duration: nothing to draw\n',
        '  durs <- seq(q[1], q[2], length.out = 50)\n',
        '  grid <- expand.grid(time_norm = seq(min(newdat$time_norm), max(newdat$time_norm),\n',
        '                                      length.out = 100), duration = durs)\n',
        '  nd <- newdat[rep(which(newdat$', tone_var_pred, ' == tn)[1], nrow(grid)), ]\n',
        '  nd$time_norm <- grid$time_norm\n',
        '  nd$', dur_var, ' <- grid$duration\n',
        '  nd$fit <- as.numeric(predict(model, newdata = nd, exclude = ', exclude_str, '))\n',
        '  nd$.step <- diff(durs)[1]\n',
        '  nd\n',
        '}))\n',
        'time_step <- diff(range(newdat$time_norm)) / 99\n',
        'dur_lines <- unique(dur_curves[c("', tone_var_pred, '", "', dur_var, '")])\n',
        'dur_lines <- dur_lines[dur_lines$', tone_var_pred, ' %in% surface$', tone_var_pred, ', ]\n',
        'f0_limits <- range(surface$fit)\n',
        if (map_pal %in% gamm_map_two) paste0(
        '# The near-white middle is 0 when f0 goes both below and above it\n',
        'if (f0_limits[1] < 0 && f0_limits[2] > 0) f0_limits <- c(-1, 1) * max(abs(f0_limits))\n'),
        if (!is.null(map_white)) paste0(
        '# The colours are dark ', if (white_top) 'above' else 'below', ' this f0, so the solid lines are white there\n',
        'white_at <- f0_limits[1] + ', if (white_top) map_white[1] else map_white[2], ' * diff(f0_limits)\n'),
        '\n',
        'ggplot(surface, aes(x = time_norm, y = ', dur_var, ')) +\n',
        '  geom_tile(aes(fill = fit, height = 1.05 * .step), width = 1.05 * time_step) +\n',
        if (is.null(map_white)) paste0(
        '  geom_contour(aes(z = fit), breaks = pretty(range(surface$fit), 12),\n',
        '               colour = "', gamm_map_ink, '", linewidth = 0.4) +\n')
        else paste0(
        '  geom_contour(aes(z = fit, colour = after_stat(level) ', if (white_top) '>=' else '<=', ' white_at),\n',
        '               breaks = pretty(range(surface$fit), 12), linewidth = 0.4, show.legend = FALSE) +\n',
        '  scale_colour_manual(values = c("FALSE" = "', gamm_map_ink, '", "TRUE" = "white")) +\n',
        '  geom_hline(data = dur_lines, aes(yintercept = ', dur_var, '), colour = "white") +\n'),
        '  geom_hline(data = dur_lines, aes(yintercept = ', dur_var, '), linetype = "22",\n',
        '             colour = "grey25") +\n',
        seq_vline,
        '  facet_wrap(~ ', tone_var_pred, ', ncol = 3, scales = "free_y") +\n',
        '  scale_fill_gradientn(colours = c("',
        paste(gamm_map_pals[[map_pal]], collapse = '", "'), '"),\n',
        '                       limits = f0_limits) +\n',
        '  scale_x_continuous(expand = c(0, 0)) +\n',
        '  scale_y_continuous(expand = c(0, 0)) +\n',
        '  labs(x = "', x_lab, '", y = "', gsub("\n", "\\n", gamm_dur_label(dur_var, dataset()[[dur_var]]), fixed = TRUE), '",\n',
        '       fill = "Predicted ', f0_axis_label(f0_var), '") +\n',
        '  theme_bw(base_size = 14) +\n',
        '  theme(legend.position = "bottom", panel.grid = element_blank())\n\n')
    }

    # Pairwise tone differences from the linear predictor matrix, as
    # gamm_tone_differences() in R/gamm.R computes them, with mgcv alone.
    # The pairs follow the Compare menu: all pairs, or each tone against one.
    pair_mode <- input$gamm_pair_mode
    against   <- if (!is.null(pair_mode) && pair_mode %in% gamm_pair_tones()) pair_mode
    pairs_code <- if (is.null(against)) paste0(
      '# Each later tone minus each earlier tone, in the order of tone_levels. The\n',
      '# differences of the curves above come from the model\'s linear predictor\n',
      '# matrix, with a pointwise 95% confidence interval. itsadug::plot_diff() draws\n',
      '# one pair the same way, with rm.ranef = TRUE.\n',
      'Xp    <- predict(model, newdata = newdat, type = "lpmatrix", exclude = ', exclude_str, ')\n',
      'pairs <- combn(tone_levels, 2, simplify = FALSE)\n',
      '# Or each tone against the first one:\n',
      '# pairs <- lapply(tone_levels[-1], function(b) c(tone_levels[1], b))\n')
    else paste0(
      '# Each tone minus ', against, '. The differences of the curves above come from\n',
      '# the model\'s linear predictor matrix, with a pointwise 95% confidence\n',
      '# interval. itsadug::plot_diff() draws one pair the same way, with\n',
      '# rm.ranef = TRUE.\n',
      'Xp    <- predict(model, newdata = newdat, type = "lpmatrix", exclude = ', exclude_str, ')\n',
      'against <- ', encodeString(against, quote = '"'), '\n',
      'pairs <- lapply(setdiff(tone_levels, against), function(b) c(against, b))\n',
      '# Or every pair, each later tone minus each earlier one:\n',
      '# pairs <- combn(tone_levels, 2, simplify = FALSE)\n')
    code_text <- paste0(code_text,
      '# --- Pairwise tone differences ---\n',
      pairs_code,
      'diffs <- do.call(rbind, lapply(pairs, function(p) {\n',
      '  a <- newdat$', tone_var_pred, ' == p[1]\n',
      '  b <- newdat$', tone_var_pred, ' == p[2]\n',
      '  D <- Xp[b, , drop = FALSE] - Xp[a, , drop = FALSE]\n',
      '  data.frame(pair = paste(p[2], "-", p[1]), time_norm = newdat$time_norm[a],\n',
      '             diff = drop(D %*% coef(model)),\n',
      '             se   = sqrt(rowSums((D %*% model$Vp) * D)))\n',
      '}))\n',
      'diffs$pair  <- factor(diffs$pair, levels = unique(diffs$pair))\n',
      'diffs$lower <- diffs$diff - 1.96 * diffs$se\n',
      'diffs$upper <- diffs$diff + 1.96 * diffs$se\n',
      '# The stretches where the interval excludes 0, drawn in red. A stretch of\n',
      '# one time point has no line, so it gets a red dot.\n',
      'excl <- diffs$lower > 0 | diffs$upper < 0\n',
      'lone <- ave(excl, diffs$pair,\n',
      '            FUN = function(x) x & !c(FALSE, x[-length(x)]) & !c(x[-1], FALSE))\n',
      'diffs$red <- ifelse(excl & !lone, diffs$diff, NA)\n\n',
      'ggplot(diffs, aes(x = time_norm, y = diff)) +\n',
      seq_vline,
      '  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40") +\n',
      '  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "grey55", alpha = 0.3) +\n',
      '  geom_line() +\n',
      '  geom_line(aes(y = red), colour = "red", linewidth = 1.5, na.rm = TRUE) +\n',
      '  geom_point(data = diffs[lone, ], colour = "red", size = 2) +\n',
      '  facet_wrap(~ pair) +\n',
      '  labs(x = "', x_lab, '",\n',
      '       y = "Difference in predicted ', f0_axis_label(f0_var), '") +\n',
      '  theme_bw(base_size = 14)\n\n',
      '# --- Load a saved model (.rds) ---\n',
      '# model <- readRDS("', input$gamm_filename, '_model.rds")\n',
      '# summary(model)\n',
      if (nzchar(re_code)) '# Run the lines that make re_terms (above) on this model first.\n',
      '# predict(model, newdata = newdat, exclude = ', exclude_str, ', se.fit = TRUE)'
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
