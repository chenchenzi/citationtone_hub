###############################################
# Model: GCA tab — Growth Curve Analysis using lme4
###############################################

gca_ui <- function(input, output, session, dataset, normalised_data, gca_pred_data = NULL, curated_data = NULL, cluster_data = NULL,
                   curated_norm_data = NULL,
                   start_cols = NULL, data_version = NULL, start_settings = NULL) {

  # The app tests bind this body to their own reactives, without these three
  # arguments in older tests: then they count as left out (NULL).
  for (nm in c("start_cols", "data_version", "start_settings"))
    if (!exists(nm, inherits = TRUE)) assign(nm, NULL)

  # A landmark axis with several parts per token: a <set>_tseq or
  # <set>_tbound (the parts in sequence), or a <set>_t01 that restarts at 0 in each part. The parts are counted in the data
  # (t01_parts(), global.R), not read from the name: a tier with one part per
  # token (a word, rhyme or vowel tier) is a whole-token axis, like
  # token_t01. Parts that cannot be counted (the set's columns are missing)
  # count as several.
  gca_multi_axis <- function(tv, tok, df) {
    is.character(tv) && length(tv) == 1 && grepl("_(t01|tseq|tbound)$", tv) &&
      !identical(tv, "token_t01") && !identical(t01_parts(df, tv, tok), 1L)
  }

  # On a landmark (multisyllabic) time axis, GCA's interpretable low-order terms
  # stop meaning much, so just nudge to GAMM. Which of _t01, _tseq and
  # _tbound to use is handled on the GAMM tab, where it actually matters.
  # One token per syllable on a <set>_t01, but the Tone still the word's own
  # label (T1T4): each tone's curve would pool the syllables of its words
  # (t01_word_tone_note(), global.R).
  output$gca_multisyl_note <- renderUI({
    tv <- input$gca_time_var
    if (is.null(tv)) return(NULL)
    df <- tryCatch(active_data(), error = function(e) NULL)
    # One part per token (or a plain time): GCA rescales each token to 0-1, so
    # the word's own tone pools its syllables (t01_word_tone_note())
    if (!grepl("_(tseq|tbound|t01)$", tv) || !gca_multi_axis(tv, input$gca_token_var, df))
      return(t01_word_tone_note(df, tv, input$gca_token_var, input$gca_tone_var, "curve"))
    # Whole words as tokens: on a <set>_t01 each syllable still runs from 0
    # to 1, so the word's own tone pools them too, and the fit is refused in
    # Summarise; the note says so under the nudge
    tagList(
      tags$div(
        style = paste("background-color:#fff8e1; border-left:4px solid #e0a800;",
                      "padding:10px 14px; margin:8px 0; border-radius:4px;",
                      "color:#7a5d00; font-size:0.9rem;"),
        tags$span(style = "color:#e0a800;", icon("wand-magic-sparkles")),
        " Are you modelling a multisyllabic time axis? Polynomial/GCA coefficients here summarise single-syllable shapes; for multisyllabic words, consider GAMM for these contours."),
      t01_word_tone_note(df, tv, input$gca_token_var, input$gca_tone_var, "curve"))
  })

  # The amber notice (edge_f0_line(), global.R): tokens whose f0 does not
  # reach 0 or 1 on a time column the fit uses as it is. Never on the real
  # time column, which the fit rescales from each token's first f0 to its
  # last. One reactive, shared by the notice and the blue note below.
  gca_edges <- reactive({
    edge_f0_line(tryCatch(active_data(), error = function(e) NULL),
                 input$gca_token_var, input$gca_f0_var, input$gca_time_var)
  })

  # The fit's own check (resolve_time_norm()): a time column that is already
  # proportional ([0, 1] per token) is used as-is by fit_gca() rather than
  # rescaled again, so say so before the user clicks Fit. *_t01 and
  # time_prop are recognised by name (with every value in [0, 1]), so
  # removing rows does not flip this note. A <set>_t01, <set>_tseq or
  # <set>_tbound with several parts per token gets the nudge above instead.
  output$gca_timenorm_note <- renderUI({
    tv  <- input$gca_time_var
    tok <- input$gca_token_var
    if (is.null(tv) || is.null(tok)) return(NULL)
    df <- tryCatch(active_data(), error = function(e) NULL)
    if (is.null(df) || !all(c(tv, tok) %in% names(df))) return(NULL)
    if (gca_multi_axis(tv, tok, df)) return(NULL)
    if (!time_already_normalised(df[[tv]], df[[tok]], name = tv)) return(NULL)
    by_name <- grepl("_t01$", tv) || tv == "time_prop"
    why <- if (by_name) "its name marks a 0&ndash;1 axis, and every value lies in that range"
           else "every value lies in that range and a typical token covers most of it; some tokens may cover less"
    tags$div(
      style = paste("background-color:#e8f5f0; border-left:4px solid #78c2ad;",
                    "padding:10px 14px; margin:8px 0; border-radius:4px;",
                    "color:#2a7a5a; font-size:0.9rem;"),
      icon("circle-info"),
      HTML(sprintf(" <code>%s</code> %s already on 0&ndash;1 (%s). The fit uses it as it is, so 0 and 1 stay where the column puts them%s. To rescale each token from its first f0 to its last instead, call <code>fit_gca(..., time_normalised = \"no\")</code> in R.",
                 tv, if (by_name) "is" else "looks", why,
                 t01_where(tv, !is.null(gca_edges())))))
  })

  output$gca_track_edges <- renderUI(gca_edges())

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
  output$gca_guide <- renderUI({
    code_style <- "color: #555; background: #e8f5f0; padding: 1px 4px; border-radius: 3px;"

    tagList(
      guide_box("Growth Curve Analysis guide",
        tags$ul(style = "margin-bottom: 8px; padding-left: 18px;",
          tags$li(tags$strong("Token ID:"), " A unique identifier for each token/syllable."),
          tags$li(tags$strong("f0:"), " An f0-related variable. Normalised f0 (e.g. semitone, z-score or log z-score) is recommended for more interpretable and comparable coefficients across speakers.",
            " Use the ", tags$strong("Normalise"), " tab first, then select ", tags$em("Normalised data"),
            " (or, after Curate, ", tags$em("Curated + normalised data"), ") from the dataset dropdown to access ", tags$code(style = code_style, "f0_st"), ", ", tags$code(style = code_style, "f0_zscore"), " or ", tags$code(style = code_style, "f0_lz"), "."),
          tags$li(tags$strong("Time:"),
            " The time variable that orders f0 samples within each token. Each token is rescaled to [0, 1]",
            " from its first f0 to its last before fitting, so rows without f0 at its edges do not move it.",
            " A column already on 0\u20131 is used as it is: ",
            tags$code(style = code_style, "token_t01"),
            " from the Normalise tab (0 = each token's first f0, 1 = its last), or ",
            tags$code(style = code_style, "time_prop"),
            " from equal-point extraction (0 and 1 = the first and last frames of the extracted region)."),
          tags$li(tags$strong("Speaker:"), " Grouping variable for by-speaker random effects."),
          tags$li(tags$strong("Item:"), " The word or syllable type that several tokens share, not the token itself.",
            " In the sample data, ", tags$code(style = code_style, "char"), " gives the character, which carries one tone,",
            " and ", tags$code(style = code_style, "ipa"), " the syllable in IPA without its tone, which occurs with several tones.",
            " Grouping variable for by-item random effects."),
          tags$li(tags$strong("Tone category:"), " Fixed effect factor interacted with time polynomial terms.")
        ),
        tags$strong("How GCA works:"),
        tags$p(style = "margin-bottom: 8px;",
          "GCA fits a single multilevel model across all data using orthogonal polynomials (",
          tags$code(style = code_style, "poly()"),
          ") as time terms. Unlike per-token polynomial fitting, GCA accounts for the hierarchical structure of the data (observations nested within tokens, tokens nested within speakers) through random effects."
        ),
        tags$strong("Fixed effects formula:"),
        tags$p(style = "margin-bottom: 8px; font-family: monospace; font-size: 0.82rem;",
          "f0 ~ (ot1 + ot2 + ...) * tone"
        ),
        tags$strong("Orthogonal polynomial terms"),
        " (the number depends on the chosen degree):",
        tags$ul(style = "margin-bottom: 8px; padding-left: 18px;",
          tags$li(tags$strong("ot1"), " (linear) captures the overall rising or falling slope."),
          tags$li(tags$strong("ot2"), " (quadratic) captures the curvature of the contour."),
          tags$li(tags$strong("ot3"), " (cubic) captures the asymmetry of curvature.")
        ),
        tags$p(style = "margin-bottom: 8px;",
          "Each term is scaled to a standard deviation of 1, so its coefficient is the change",
          " in f0 per standard deviation of the term. The scaling speeds up the fit and leaves",
          " the curves and tests unchanged."
        ),
        tags$strong("Random effects:"),
        tags$p(style = "margin-bottom: 8px;",
          "By default each speaker gets their own intercept and polynomial slopes,",
          " and each item its own intercept. ",
          tags$strong("Speaker \u00d7 tone"), " (on by default) adds ",
          tags$code(style = code_style, "(1 + ot1 + ot2 | speaker:tone)"),
          ", so each speaker also gets their own height and shape for each tone.",
          " Without it, differences in tone shape are tested against how much single",
          " f0 samples vary, not against how much speakers differ, and the p-values",
          " look stronger than they are. It needs 3 or more speakers. With fewer,",
          " the fit leaves it out and says so above the results.",
          " With f0 already centred on each speaker (",
          tags$code(style = code_style, "f0_st"), ", z-scores), Speaker \u00d7 tone absorbs",
          " the variation in speaker intercepts. Their variance can then be estimated at or",
          " near 0, and lme4 may call the fit singular. This is expected, and the fixed",
          " effects can still be read. When that is the only problem, a grey note above the",
          " results says so."
        ),
        tags$p(style = "margin-bottom: 8px;",
          tags$strong("Item \u00d7 tone"), " (off by default) adds ",
          tags$code(style = code_style, "(1 + ot1 + ot2 | item:tone)"),
          ", so each item gets its own height and shape in each tone. Use it when an item",
          " occurs with more than one tone, such as a syllable like ", tags$em("ma"),
          " said with different tones. Without it, an item has the same effect in all its",
          " tones, so the tone differences can look more certain than they are. When each",
          " item has one tone, such as a Chinese character, use Item under Random slopes",
          " instead. If the fit leaves Item \u00d7 tone out, a note says why."
        ),
        tags$p(style = "margin-bottom: 8px;",
          tags$strong("Contrast coding:"), " Treatment (Dummy) Coding is used here."
        ),
        tags$p(style = "margin-bottom: 0;",
          tags$strong("Beyond the built-in options:"),
          " The checkboxes cover the common random-effect structures",
          " (intercepts and polynomial slopes by speaker, by item, by speaker",
          " and tone, and by item and tone). Speaker \u00d7 tone is a lighter version of by-speaker tone slopes, ",
          tags$code(style = code_style, "(1 + (ot1 + ot2) * tone | speaker)"),
          ", with far fewer parameters (6 in place of 171 for 6 tones at degree 2).",
          " lme4 supports many more structures, e.g. uncorrelated terms via ",
          tags$code(style = code_style, "||"), ".",
          " Click ", tags$strong("Show R code"), " to get a runnable script that",
          " reproduces the current fit, then edit its model formula to fit any",
          " structure lme4 accepts. Other contrast codings can be set there in",
          " the same way."
        )
      )
    )
  })

  pick_dataset <- source_picker()   # selects Curated + normalised data once, when it appears

  # --- Column defaults (Start page, D8) ---
  # Token: the Start page's token column. f0: a normalised column first (the
  # f0_st, f0_zscore, f0_lz and f0_norm* columns that var_patterns$f0 ranks
  # first), then the column the Start page screens (f0_corrected, say, not
  # the raw f0), then the usual guess. Time and the other roles: as before.
  gca_token_default <- function(vars) {
    tok <- start_col(start_cols, "token")
    if (!is.null(tok) && tok %in% vars) tok else guess_var(vars, var_patterns$token, 1)
  }
  gca_f0_default <- function(vars) {
    g   <- guess_var(vars, var_patterns$f0, 2)
    scr <- start_col(start_cols, "f0")
    if (grepl("^f0_(st|zscore|lz)$|^f0_norm", g, ignore.case = TRUE) ||
        is.null(scr) || !scr %in% vars) g else scr
  }
  # A column picker keeps the user's own pick while the data still has it,
  # until the user picks the default again (column_picker(), global.R). A
  # picker on its default follows the new default, so a change of column on
  # the Start page reaches it.
  gca_pick <- column_picker(input, c("gca_token_var", "gca_f0_var", "gca_time_var",
                                     "gca_speaker_var", "gca_tone_var", "gca_item_var"))

  # --- Helper: get active dataset based on selector ---
  active_data <- reactive({
    has_norm <- !is.null(normalised_data())
    has_cur  <- !is.null(curated_data) && !is.null(curated_data())
    has_clu  <- !is.null(cluster_data) && !is.null(cluster_data())
    has_cn   <- !is.null(curated_norm_data) && !is.null(curated_norm_data())
    sel <- input$gca_dataset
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

  # --- Sidebar controls ---
  output$ui_gca <- renderUI({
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
    ds_selected <- pick_dataset(input$gca_dataset, ds_choices,
                                if (has_norm) "normalised" else "uploaded",
                                stamp = if (has_cn) attr(curated_norm_data(), "run"))

    # Get variable names from active dataset
    active <- active_data()
    vars <- if (!is.null(active)) names(active) else c("No dataset available")
    data_types <- if (!is.null(active)) sapply(active, class) else rep("NA", length(vars))
    var_types <- paste0(vars, " {", data_types, "}")
    # The time default reads the data with this token: a <tier>_tseq only
    # when some token has several parts of the tier (guess_time_var()).
    tok_sel <- gca_pick("gca_token_var", vars, gca_token_default(vars))

    tagList(
      wellPanel(
        selectInput("gca_dataset", "Select dataset:",
                    choices = ds_choices, selected = ds_selected),
        curated_reminder("gca_dataset"),
        selectInput("gca_token_var", "Select Token ID variable:",
                    choices = setNames(vars, var_types),
                    selected = tok_sel),
        selectInput("gca_f0_var", "Select f0 variable (normalised f0 recommended):",
                    choices = setNames(vars, var_types),
                    selected = gca_pick("gca_f0_var", vars, gca_f0_default(vars))),
        uiOutput("gca_f0_note"),
        selectInput("gca_time_var", "Select Time variable:",  # auto-prefers <tier>_tseq
                    choices = setNames(vars, var_types),
                    selected = gca_pick("gca_time_var", vars,
                                        guess_time_var(vars, 3, d = active, token = tok_sel))),
        selectInput("gca_speaker_var", "Select Speaker variable:",
                    choices = setNames(vars, var_types),
                    selected = gca_pick("gca_speaker_var", vars,
                                        role_var(active, "speaker", vars, var_patterns$speaker, 4))),
        selectInput("gca_tone_var", "Select Tone category variable:",
                    choices = tone_choices(vars, data_types),
                    selected = gca_pick("gca_tone_var", vars,
                                        role_var(active, "tone", vars, var_patterns$tone, 5))),
        selectInput("gca_item_var", "Select Item variable (word/syllable type):",
                    choices = setNames(vars, var_types),
                    selected = gca_pick("gca_item_var", vars, guess_var(vars, var_patterns$item, 6))),
        tags$hr(),
        radioButtons("gca_degree", "Polynomial degree:",
                     choices = list("1 (linear)" = 1,
                                    "2 (quadratic)" = 2,
                                    "3 (cubic)" = 3),
                     selected = 2, inline = TRUE),
        tags$hr(),
        tags$strong("Random intercepts:"),
        checkboxInput("gca_ri_speaker", "Speaker", value = TRUE),
        checkboxInput("gca_ri_item", "Item", value = TRUE),
        tags$strong("Random slopes:"),
        checkboxInput("gca_rs_speaker", "Speaker", value = TRUE),
        checkboxInput("gca_rs_item", "Item", value = FALSE),
        checkboxInput("gca_rs_speaker_tone", "Speaker \u00d7 tone", value = TRUE),
        tags$p(style = "font-size: 0.78rem; color: #777; margin: -4px 0 0 0;",
               "Each speaker's own height and shape for each tone. Needs 3 or more speakers."),
        checkboxInput("gca_rs_item_tone", "Item \u00d7 tone", value = FALSE),
        tags$p(style = "font-size: 0.78rem; color: #777; margin: -4px 0 6px 0;",
               "Each item's own height and shape for each tone, for items that occur with more than one tone."),
        uiOutput("gca_item_note"),
        uiOutput("gca_groups_note"),
        tags$hr(),
        actionButton("gca_button", "Fit GCA Model"),
        div(style = "margin-top: 4px;",
          actionButton("gca_show_pairwise", "Pairwise Tone Comparisons",
                       icon = icon("scale-balanced"))
        ),
        div(style = "margin-top: 4px;",
          actionButton("gca_show_code", "Show R code", icon = icon("code"))
        ),
        tags$hr(),
        tags$strong("Plot options:"),
        checkboxInput("gca_overlay",
                      "Overlay observed per-tone means",
                      value = TRUE),
        tags$p(style = "font-size: 0.78rem; color: #777; margin: -4px 0 0 0;",
               "Semi-transparent points show the observed mean contour per tone, so you can see how well the fitted curves track the data. Turn off if the overlay makes a busy plot hard to read."),
        tags$hr(),
        h5("Download"),
        textInput("gca_filename", "Enter filename (without extension):",
                  value = if (!is.null(input$dataset_name) && nzchar(input$dataset_name))
                            paste0(input$dataset_name, "_gca")
                          else "gca_plot"),
        downloadButton("gca_download", "Download Plot")
      )
    )
  })

  # A note under the f0 picker when the chosen column is not the one the
  # Start page screens and still has rows without f0.
  output$gca_f0_note <- renderUI({
    screened_f0_note(tryCatch(active_data(), error = function(e) NULL),
                     input$gca_f0_var, start_cols)
  })

  # A note under Item x tone, as under the GAMM tab's item smooths
  # (gamm_item_note), from the items and tones of the rows with f0. Ticked,
  # in the order of fit_gca()'s checks: while each tone has one item, the
  # fit leaves it out. While each item has one tone, Item x tone is the
  # same grouping as Item, so it is the same as by-item slopes: next to
  # them the fit leaves it out; next to the by-item intercept only, the fit
  # leaves it out and by-item slopes give each item its shape; with no
  # by-item box it stays, as by-item slopes. Not ticked while a quarter or
  # more of the items occur with two or more tones, and some tone has two
  # or more items.
  output$gca_item_note <- renderUI({
    item <- input$gca_item_var
    tone <- input$gca_tone_var
    f0   <- input$gca_f0_var
    req(item, tone, f0)
    df <- tryCatch(active_data(), error = function(e) NULL)
    if (is.null(df) || !all(c(item, tone, f0) %in% names(df))) return(NULL)
    x <- df[[f0]]
    if (is.factor(x)) x <- as.character(x)
    x  <- suppressWarnings(as.numeric(x))
    ok <- is.finite(x) & !is.na(df[[item]]) & !is.na(df[[tone]])
    if (f0 %in% hz_f0_columns(df[f0])) ok <- ok & x > 0   # 0 Hz is no f0
    if (!any(ok)) return(NULL)
    pairs <- unique(data.frame(i = as.character(df[[item]][ok]),
                               t = as.character(df[[tone]][ok])))
    tones    <- table(pairs$i)              # tones per item
    n_items  <- length(tones)
    # One item: the note under this one says the fit leaves out every item term
    if (n_items < 2 && !is.null(gca_groups())) return(NULL)
    several  <- sum(tones > 1)
    words_ok <- any(table(pairs$t) >= 2)    # some tone has two or more items
    by_item  <- isTRUE(input$gca_ri_item) || isTRUE(input$gca_rs_item)
    count <- function(n, with) paste0(
      if (n == n_items) paste("all", n, "items") else paste(n, "of", n_items, "items"),
      if (n == 1) " occurs with " else " occur with ", with)
    # Ticked: in the order of fit_gca()'s checks
    note <- if (isTRUE(input$gca_rs_item_tone)) {
      no_need <- function(...) tagList(
        tags$strong("These items do not need Item \u00d7 tone."), " In ",
        tags$code(item, .noWS = "after"),
        paste0(", ", count(n_items, "only one tone"),
               ", so Item \u00d7 tone is the same grouping as Item."), ...)
      if (!words_ok) tagList(
        tags$strong("Item \u00d7 tone cannot be used here."), " In ",
        tags$code(item, .noWS = "after"),
        paste0(", each tone has only one item, so item and tone pairs are the same groups ",
               "as tones. The fit leaves it out."))
      else if (several == 0 && isTRUE(input$gca_rs_item))
        no_need(" Item under Random slopes already gives each item its own height and",
                " shape, so the fit leaves it out.")
      else if (several == 0 && by_item)
        no_need(" The fit leaves it out. Item under Random slopes gives each item its own shape.")
      else if (several == 0)
        no_need(" Item under Random slopes gives the same model.")
    } else if (n_items > 1 && words_ok && several / n_items >= 0.25) {
      tagList(
        tags$strong("Consider Item \u00d7 tone."), " In ", tags$code(item, .noWS = "after"),
        paste0(", ", count(several, "two or more tones"), ". Without Item \u00d7 tone, ",
               "an item has the same effect in all its tones, and the tone differences ",
               "can look more certain than they are."))
    }
    if (is.null(note)) return(NULL)
    tags$div(class = "gca-item-note", role = "status",
      style = paste("background-color: #fff8e1; border-left: 4px solid #e0a800; border-radius: 4px;",
                    "padding: 8px 10px; margin: 0 0 10px; font-size: 0.8rem; line-height: 1.45; color: #5c4a00;"),
      note)
  })

  # The speakers and the items in the rows with a time on fit_gca()'s axis,
  # f0 (above 0 in a column in Hz) and a tone, as in gca_terms_check(), each
  # counted where it has a value. NULL when the data cannot be read this way
  # (the fit then says what is wrong).
  gca_groups <- reactive({
    df   <- tryCatch(active_data(), error = function(e) NULL)
    cols <- c(f0 = input$gca_f0_var, time = input$gca_time_var, token = input$gca_token_var,
              tone = input$gca_tone_var, speaker = input$gca_speaker_var,
              item = input$gca_item_var)
    if (is.null(df) || length(cols) < 6 || !all(cols %in% names(df))) return(NULL)
    tn <- tryCatch(resolve_time_norm(df, cols[["time"]], cols[["token"]], quiet = TRUE,
                                     f0 = cols[["f0"]])$time_norm,
                   error = function(e) NULL)
    if (is.null(tn)) return(NULL)
    x <- df[[cols[["f0"]]]]
    if (is.factor(x)) x <- as.character(x)
    x  <- suppressWarnings(as.numeric(x))
    ok <- is.finite(tn) & is.finite(x) & !is.na(df[[cols[["tone"]]]])
    if (cols[["f0"]] %in% hz_f0_columns(df[cols[["f0"]]])) ok <- ok & x > 0   # 0 Hz is no f0
    n <- function(col) length(unique(df[[col]][ok & !is.na(df[[col]])]))
    list(speakers = n(cols[["speaker"]]), items = n(cols[["item"]]))
  })

  # The random-effect boxes as the fit uses them. lme4 stops when a random
  # effect's column has one value ("grouping factors must have > 1 sampled
  # level"), so with one speaker (or none) the fit leaves out every speaker
  # term, and with one item every item term. The boxes stay as the user
  # ticked them, and the note under them says what the fit leaves out
  # (out_speaker, out_item: the boxes, by name). `fallback`: no term is
  # left, so fit_gca() gives the model (1 | item). `none`: not even that,
  # with one item, so there is nothing to fit. Speaker x tone counts as
  # nothing there with fewer than 3 speakers, as fit_gca() then leaves it
  # out (`st_few`).
  gca_re_use <- function(g = gca_groups()) {
    spk_ok  <- is.null(g) || g$speakers > 1
    item_ok <- is.null(g) || g$items > 1
    st_ok   <- is.null(g) || g$speakers >= 3
    asked <- c(ri_speaker = isTRUE(input$gca_ri_speaker), rs_speaker = isTRUE(input$gca_rs_speaker),
               st = isTRUE(input$gca_rs_speaker_tone), ri_item = isTRUE(input$gca_ri_item),
               rs_item = isTRUE(input$gca_rs_item), it = isTRUE(input$gca_rs_item_tone))
    keep  <- asked & rep(c(spk_ok, item_ok), each = 3)
    boxes <- c("Speaker under Random intercepts", "Speaker under Random slopes",
               "Speaker \u00d7 tone", "Item under Random intercepts",
               "Item under Random slopes", "Item \u00d7 tone")
    out  <- asked & !keep
    fits <- keep; fits[["st"]] <- keep[["st"]] && st_ok
    c(as.list(keep),
      list(groups = g, out_speaker = boxes[1:3][out[1:3]], out_item = boxes[4:6][out[4:6]],
           fallback = !any(keep) && any(out) && item_ok, none = !any(fits) && !item_ok,
           st_few = keep[["st"]] && !st_ok && !any(fits) && !item_ok))
  }

  # "one speaker", "no speakers"
  gca_one <- function(n, what) if (n == 0) paste0("no ", what, "s") else paste("one", what)

  # Under the random effects, a note when the fit leaves out the terms of a
  # column with one value (gca_re_use()), or has no random effect to fit
  output$gca_groups_note <- renderUI({
    use <- gca_re_use()
    g   <- use$groups
    if (is.null(g)) return(NULL)
    one <- function(n, what, col, boxes, tail = NULL) if (length(boxes)) tags$p(
      style = "margin: 0 0 4px;",
      tags$strong(paste0(if (n == 0) "No " else "One ", what, if (n == 0) "s",
                         ", so no ", what, " random effects.")),
      paste0(" The rows with f0 have ", if (n == 0) "no value" else "one value", " in "),
      tags$code(col, .noWS = "after"),
      paste0(", and a random effect needs two or more. The fit leaves out ", gca_and(boxes), ".", tail))
    note <- tagList(
      one(g$speakers, "speaker", input$gca_speaker_var, use$out_speaker,
          if (g$speakers == 1 && !use$none) " The results are for this speaker only."),
      one(g$items, "item", input$gca_item_var, use$out_item),
      if (use$fallback) tags$p(style = "margin: 0 0 4px;",
        "With these left out, the model gets ",
        tags$code(paste0("(1 | ", input$gca_item_var, ")"), .noWS = "after"),
        ", as when no box is ticked."),
      if (use$none) tags$p(style = "margin: 0 0 4px;",
        tags$strong("No random effect is left to fit."),
        # One piece of text, so that no space comes before the comma
        HTML(paste0(" A GCA needs one", if (!length(use$out_item)) {
          iv <- htmltools::htmlEscape(input$gca_item_var)
          sprintf(", and <code>(1 | %s)</code> cannot stand in, as <code>%s</code> has fewer than two values",
                  iv, iv)
        }, ". ")),
        if (isTRUE(use$st_few)) "Speaker \u00d7 tone needs 3 or more speakers. ",
        if (g$speakers > 1) "Tick Speaker under Random intercepts or Random slopes."
        else "The Model: Polynomials tab fits each token's curve on its own, with no random effects."))
    if (!length(use$out_speaker) && !length(use$out_item) && !use$none) return(NULL)
    tags$div(class = "gca-groups-note", role = "status",
      style = paste("background-color: #fff8e1; border-left: 4px solid #e0a800; border-radius: 4px;",
                    "padding: 8px 10px; margin: 0 0 10px; font-size: 0.8rem; line-height: 1.45; color: #5c4a00;"),
      note)
  })

  # --- Result storage ---
  gca_model <- reactiveVal(NULL)
  gca_fixef_table <- reactiveVal(NULL)
  gca_convergence_warning <- reactiveVal(NULL)
  gca_plot_data <- reactiveVal(NULL)
  gca_obs_data <- reactiveVal(NULL)   # observed per-tone mean contour, for the overlay
  gca_formula_str <- reactiveVal(NULL)
  gca_tone_estimates <- reactiveVal(NULL)
  gca_pairwise <- reactiveVal(NULL)
  # The fit's speaker x tone decision (fit_gca(): speaker_tone, and the note
  # when it was left out), with the data and sidebar settings it was made
  # with, so the summary and the R code follow the fit, not only the checkbox.
  gca_speaker_tone <- reactiveVal(NULL)
  # The same for item x tone (fit_gca(): item_tone and its note), with calm
  # = TRUE when it was left out only because it would repeat the by-item
  # slopes, which the summary shows as a grey line, not an amber note.
  gca_item_tone <- reactiveVal(NULL)
  # What else the summary and the pairwise tables need from the fit: its
  # counts (fit_gca(): counts, on the rows it fits), the singular-fit note,
  # its degree and the user's columns it was fitted with.
  gca_fit_info <- reactiveVal(NULL)
  # A new file, or new rows from the Start page (data_version): clear the old fit
  observeEvent({ input$uploadfile; if (!is.null(data_version)) data_version() }, {
    for (rv in list(gca_model, gca_fixef_table, gca_convergence_warning, gca_plot_data,
                    gca_obs_data, gca_formula_str, gca_tone_estimates, gca_pairwise,
                    gca_speaker_tone, gca_item_tone, gca_fit_info)) rv(NULL)
  }, ignoreInit = TRUE, ignoreNULL = FALSE)
  gca_pairwise_visible <- reactiveVal(FALSE)

  observeEvent(input$gca_show_pairwise, {
    if (is.null(gca_model())) {
      showNotification(
        "Fit the GCA model first, then click Pairwise Tone Comparisons.",
        type = "warning", duration = 4
      )
      return()
    }
    gca_pairwise_visible(!gca_pairwise_visible())
    # Made the first time they are shown after a fit, not with every fit:
    # below 3000 rows emmeans uses Kenward-Roger df, which can take minutes.
    if (gca_pairwise_visible() && is.null(gca_pairwise())) {
      info <- gca_fit_info()
      gca_pairwise(gca_pairwise_tables(gca_model(), info$degree, info$cols))
    }
  })

  # The fit's own names (fit_gca(): .tone, .speaker, .item, .f0) shown as the
  # user's columns, in the tables and messages this tab shows. A name counts
  # at the start of the text and after ":", "(", a space or a comma. So
  # ot1:.toneT2 reads ot1:toneT2, the contrast emmeans writes .tone1 - .tone2
  # for tones that look like numbers reads tone1 - tone2, and lme4's
  # "(problems: .item)" names the item column. One pass, with each column
  # name put in as it is, so regex characters, a backslash or a dot in it
  # stay. The model and the R code keep their own names.
  gca_user_names <- function(x, cols) {
    x <- as.character(x)
    m <- gregexpr("(?<=^|[:( ,])\\.(tone|speaker|item|f0)", x, perl = TRUE)
    regmatches(x, m) <- lapply(regmatches(x, m), function(hit)
      vapply(hit, function(h) if (h %in% names(cols)) cols[[h]] else h, "", USE.NAMES = FALSE))
    x
  }

  # What decides whether fit_gca() keeps the speaker x tone and item x tone
  # terms: the data
  # `df` itself, its columns, the degree and the random-effect boxes. A fit
  # made with the same ones tells the R code what it did. The data is in so
  # that new rows under the same settings (a Curate re-run, say) do not
  # reuse an old decision; identical() on the same data object is a
  # pointer check, so this costs nothing while the data stays.
  gca_st_key <- function(df) {
    list(df, input$gca_dataset, input$gca_f0_var, input$gca_time_var, input$gca_token_var,
         input$gca_tone_var, input$gca_speaker_var, input$gca_item_var,
         as.integer(input$gca_degree),
         isTRUE(input$gca_ri_speaker), isTRUE(input$gca_ri_item),
         isTRUE(input$gca_rs_speaker), isTRUE(input$gca_rs_item),
         isTRUE(input$gca_rs_speaker_tone), isTRUE(input$gca_rs_item_tone))
  }

  # fit_gca()'s checks for the speaker x tone and item x tone terms
  # (R/gca.R), for the R code before a fit and for the reason in its comment.
  # Each term is checked on the rows the model fits with the terms still in
  # (a time on fit_gca()'s axis, f0, a tone, and a speaker and an item where
  # the model has a term for them), and the checks run again when one is
  # left out. A term left out is then tried again on the rows of the final
  # model with it added, and comes back if every term passes there; its
  # reason is taken on those rows when it still fails there, and is
  # "other" when it passes there (adding it narrows the rows so that the
  # other term fails). All as in fit_gca(). Speaker x tone needs 3 or more speakers, and more rows than
  # its random effects (degree + 1 for each speaker and tone pair). Item x
  # tone is left out with no items, when each tone has one item, when each
  # item has one tone and a by-item term is in (by-item slopes: it repeats
  # them; the intercept only: its intercept repeats that one), and with too
  # few rows. `st` and `it` say whether each was asked for. Returns st and
  # it (in or not), and st_why ("speakers", "rows", "other") and it_why
  # ("items", "words", "repeat", "intercept", "rows", "other"), "" when
  # nothing was left out.
  # When the data cannot be read this way, both reasons are NA and the
  # terms stay as asked (the fit will then say what is wrong).
  gca_terms_check <- function(df, f0, time, token, tone, speaker, item, degree,
                              ri_speaker, rs_speaker, ri_item, rs_item, st, it) {
    out <- list(st = isTRUE(st), it = isTRUE(it), st_why = "", it_why = "")
    unread <- utils::modifyList(out, list(st_why = NA_character_, it_why = NA_character_))
    if (is.null(df) || !all(c(f0, time, token, tone, speaker, item) %in% names(df)))
      return(unread)
    tn <- tryCatch(resolve_time_norm(df, time, token, quiet = TRUE, f0 = f0)$time_norm,
                   error = function(e) NULL)
    if (is.null(tn)) return(unread)
    x <- df[[f0]]
    if (is.factor(x)) x <- as.character(x)
    x    <- suppressWarnings(as.numeric(x))
    base <- is.finite(tn) & is.finite(x) & !is.na(df[[tone]])
    if (f0 %in% hz_f0_columns(df[f0])) base <- base & x > 0   # 0 Hz is no f0
    by_item <- isTRUE(ri_item) || isTRUE(rs_item)
    n_re    <- degree + 1                     # random effects per pair
    rows_of <- function(st, it) {
      uses_speaker <- isTRUE(ri_speaker) || isTRUE(rs_speaker) || st
      ok <- base
      if (uses_speaker) ok <- ok & !is.na(df[[speaker]])
      if (by_item || it || !uses_speaker) ok <- ok & !is.na(df[[item]])
      ok
    }
    st_why <- function(ok) {
      spk <- df[[speaker]][ok]
      if (length(unique(spk)) < 3) "speakers"
      else if (sum(ok) <= nrow(unique(data.frame(spk, df[[tone]][ok]))) * n_re) "rows"
    }
    it_why <- function(ok) {
      pairs   <- unique(data.frame(i = df[[item]][ok], t = df[[tone]][ok]))
      n_items <- length(unique(pairs$i))
      if (n_items == 0) "items"
      else if (all(table(pairs$t) < 2)) "words"
      else if (nrow(pairs) == n_items && isTRUE(rs_item)) "repeat"
      else if (nrow(pairs) == n_items && isTRUE(ri_item)) "intercept"
      else if (sum(ok) <= nrow(pairs) * n_re) "rows"
    }
    first_fail <- function(st, it) {
      ok <- rows_of(st, it)
      if (st && !is.null(w <- st_why(ok))) return(list(term = "st", why = w))
      if (it && !is.null(w <- it_why(ok))) return(list(term = "it", why = w))
      NULL
    }
    keep <- c(st = out$st, it = out$it)
    why  <- list()
    while (!is.null(f <- first_fail(keep[["st"]], keep[["it"]]))) {
      keep[[f$term]] <- FALSE
      why[[f$term]]  <- f$why
    }
    for (t in names(why)) {
      with_t <- replace(keep, t, TRUE)
      if (is.null(first_fail(with_t[["st"]], with_t[["it"]]))) {
        keep <- with_t
        why[[t]] <- NULL
      }
    }
    for (t in names(why)) {
      with_t <- replace(keep, t, TRUE)
      ok <- rows_of(with_t[["st"]], with_t[["it"]])
      w  <- if (t == "st") st_why(ok) else it_why(ok)
      why[[t]] <- if (is.null(w)) "other" else w   # out for the other's sake
    }
    list(st = keep[["st"]], it = keep[["it"]],
         st_why = if (is.null(why$st)) "" else why$st,
         it_why = if (is.null(why$it)) "" else why$it)
  }

  # "a", "a and b", "a, b and c"
  gca_and <- function(x) {
    if (length(x) < 2) return(x)
    paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
  }

  # lme4 reports a singular fit only as a console message. Say so above the
  # results, and name what has no variation, in the user's columns. With f0
  # already centred on each speaker (f0_st, z-scores), speaker:tone takes up
  # the by-speaker intercepts, so their variance goes to 0, or near 0 with
  # the intercepts an exact combination of the speaker slopes (a correlation
  # of -1 or 1 with one of them, say). When that is the only singularity
  # and the speaker slopes are not linearly dependent on their own, it is
  # expected and the fixed effects can be read, so the note is a grey line
  # (calm = TRUE). Otherwise it is amber. With the intercepts at 0, the model
  # without them, (0 + ot1 + ot2 | speaker), has the same optimum, so the
  # line says it gives practically the same estimates. Near 0 that model is
  # a different one, and its refit can stay singular (1 of 25 subsets of 3
  # to 6 speakers of sample_f0), so the line says only how to fit it. The
  # boxes cannot drop the intercept alone, as the slopes box brings its own.
  # A list(text, calm), or NULL when the fit is not singular.
  gca_singular_note <- function(model, cols) {
    if (!isTRUE(tryCatch(lme4::isSingular(model), error = function(e) FALSE))) return(NULL)
    vc <- lme4::VarCorr(model)
    # How many dimensions each term's random effects lack: the eigenvalues
    # of its relative covariance under 1e-8, the square of the tolerance on
    # the diagonals of the factor that isSingular() uses. Not the number of
    # zero diagonals: once the intercept's diagonal is 0, a slope's can be
    # too while the slopes still vary freely.
    n0 <- vapply(lme4::getME(model, "Tlist"), gca_lacking, 0)
    gca_singular_text(lapply(vc, attr, "stddev"), lapply(vc, attr, "correlation"),
                      stats::sigma(model), n0, cols)
  }
  gca_lacking <- function(m)
    sum(eigen(tcrossprod(m), symmetric = TRUE, only.values = TRUE)$values < 1e-8)
  # The note from the fit's numbers: per term (named by its grouping, as
  # .speaker:.tone), the SDs and correlations of VarCorr(), the residual SD,
  # and the dimensions it lacks (n0). A function of numbers only, so tests
  # can give it each case.
  gca_singular_text <- function(sds, cors, sig, n0, cols) {
    zero <- character(0)
    for (g in names(sds)) {
      for (nm in names(sds[[g]])[sds[[g]] < 1e-4 * sig])
        zero <- c(zero, paste(gca_user_names(g, cols),
                              if (nm == "(Intercept)") "intercepts" else paste(nm, "slopes")))
    }
    sing <- names(n0)[n0 > 0]
    dep  <- " random effects are linearly dependent, so one is perfectly predicted by the others."
    what <- if (length(zero)) {
      paste0("The model finds no variation in the ", gca_and(zero), ".")
    } else if (length(sing)) {
      paste0("Some of the ", gca_and(gca_user_names(sing, cols)), dep)
    } else {
      paste0("Some", dep)
    }
    spk        <- cols[[".speaker"]]
    st_in      <- ".speaker:.tone" %in% names(sds)
    spk_zero   <- paste(spk, "intercepts")
    spk_icept  <- spk_zero %in% zero && st_in
    sd_s       <- sds[[".speaker"]]
    spk_slopes <- setdiff(names(sd_s), "(Intercept)")
    # The speaker slopes on their own: one with no variation (slope_zero;
    # its correlations are then NaN), the pairs perfectly correlated, and
    # whether they are linearly dependent (r_dep: the smallest eigenvalue of
    # their correlation matrix near 0; with two slopes, a correlation near
    # -1 or 1)
    slope_zero <- any(paste(spk, spk_slopes, "slopes") %in% zero)
    slopes_r1  <- character(0)
    r_dep      <- FALSE
    if (length(spk_slopes) > 1) {
      r_s <- cors[[".speaker"]][spk_slopes, spk_slopes, drop = FALSE]
      if (anyNA(r_s)) {
        slope_zero <- TRUE
      } else {
        pair <- which(upper.tri(r_s) & abs(r_s) > 0.999, arr.ind = TRUE)
        slopes_r1 <- spk_slopes[sort(unique(c(pair)))]
        r_dep <- min(eigen(r_s, symmetric = TRUE, only.values = TRUE)$values) < 1e-3
      }
    }
    # One dimension lacking in the speaker term, and none elsewhere, with
    # the slopes independent: then the intercept is at 0, or an exact
    # combination of the slopes. Expected when the intercepts are at 0, or
    # near 0 (an SD under a tenth of the residual SD).
    sd_i <- if ("(Intercept)" %in% names(sd_s)) sd_s[["(Intercept)"]] else NA_real_
    if (st_in && identical(sing, ".speaker") && n0[[".speaker"]] == 1 && !slope_zero && !r_dep &&
        isTRUE(sd_i < 0.1 * sig) && (identical(zero, spk_zero) || !length(zero))) {
      near <- character(0)
      if (length(spk_slopes)) {
        r <- cors[[".speaker"]]["(Intercept)", spk_slopes]
        near <- spk_slopes[!is.na(r) & abs(r) > 0.999]
      }
      state <- if (length(zero)) "are estimated at 0"
        else if (length(near)) paste0("are estimated near 0 and are perfectly correlated with",
                                      " the ", gca_and(near), " slopes")
        else paste0("are estimated near 0 and are linearly dependent on the ", spk, " slopes")
      sl <- paste(spk_slopes, collapse = " + ")
      tail <- if (length(zero)) {
        paste0(if (length(spk_slopes))
                 paste0("Replacing (1 + ", sl, " | ", spk, ") with (0 + ", sl, " | ", spk,
                        ") in Show R code")
               else "Unticking Random intercepts \u203a Speaker",
               " gives practically the same estimates.")
      } else {
        paste0("The fixed effects can still be read. To fit without those intercepts, ",
               "replace (1 + ", sl, " | ", spk, ") with (0 + ", sl, " | ", spk,
               ") in Show R code.")
      }
      return(list(calm = TRUE, text = paste0(
        "The fit is singular because the ", spk, " intercepts ", state, ". This is expected",
        " when f0 is centred on each speaker (f0_st, z-scores), as Speaker \u00d7 tone",
        " absorbs the variation in speaker intercepts. ", tail)))
    }
    advice <- if (spk_icept) {
      how <- if (length(spk_slopes)) {
        paste0("use (0 + ", paste(spk_slopes, collapse = " + "), " | ", spk,
               ") in the formula from Show R code.")
      } else {
        "untick Random intercepts \u203a Speaker."
      }
      slopes_txt <- if (length(slopes_r1)) {
        paste0(" The ", spk, " ", gca_and(slopes_r1), " slopes are also perfectly correlated,",
               " so the fit may stay singular without the intercepts.")
      } else if (r_dep) {
        paste0(" The ", spk, " slopes are also linearly dependent, so the fit may stay",
               " singular without the intercepts.")
      }
      rest <- length(setdiff(sing, ".speaker")) || length(setdiff(zero, spk_zero)) ||
        isTRUE(n0[".speaker"] > 1)
      paste0(" The ", spk, " intercepts at 0 are expected when f0 is centred on each",
             " speaker (f0_st, z-scores), as Speaker \u00d7 tone absorbs the variation in",
             " speaker intercepts. To leave them out, ", how, slopes_txt,
             if (is.null(slopes_txt) && rest)
               " The remaining random effects may call for a simpler structure.")
    } else {
      paste0(" The fixed effects can still be read, but a simpler structure for these",
             " random effects may fit the data equally well.")
    }
    list(calm = FALSE, text = paste0("The fit is singular. ", what, advice))
  }

  # Pairwise tone comparisons (intercept-level + per polynomial slope).
  # emmeans names the levels .tone1, .tone2 when they look like numbers;
  # the contrasts then read tone1 - tone2, as in the fixed-effects table.
  gca_pairwise_tables <- function(model, degree, user_cols) {
    progress_id <- showNotification(
      tagList(icon("spinner", class = "fa-spin"),
              " Comparing tones... This may take a while."),
      duration = NULL, closeButton = FALSE, type = "message"
    )
    on.exit(removeNotification(progress_id), add = TRUE)
    ot_names <- paste0("ot", seq_len(degree))
    pw_frame <- function(pw) {
      df <- as.data.frame(pw)
      if ("contrast" %in% names(df)) df$contrast <- gca_user_names(df$contrast, user_cols)
      df
    }
    pw_tables <- list()
    pw_tables$Intercept <- tryCatch({
      at_list <- setNames(as.list(rep(0, degree)), ot_names)
      emm <- emmeans::emmeans(model, ~ .tone, at = at_list)
      pw_frame(pairs(emm, adjust = "tukey"))
    }, error = function(e) NULL)
    for (otn in ot_names) {
      pw_tables[[otn]] <- tryCatch({
        emt <- emmeans::emtrends(model, ~ .tone, var = otn)
        pw_frame(pairs(emt, adjust = "tukey"))
      }, error = function(e) NULL)
    }
    pw_tables
  }

  # --- Core computation ---
  observeEvent(input$gca_button, {
    req(active_data())
    req(input$gca_token_var, input$gca_time_var,
        input$gca_speaker_var, input$gca_tone_var,
        input$gca_f0_var)

    # The boxes as the fit uses them: no speaker terms with one speaker, no
    # item terms with one item (the note under the boxes says so)
    use <- gca_re_use()
    if (use$none) {
      showNotification(paste("No random effect is left to fit, and a GCA needs one.",
                             "See the note under the random effects."),
                       type = "error", duration = 10)
      return()
    }

    # Progress notification. GCA can be slow on large datasets, and Speaker
    # x tone or Item x tone can make the fit several times slower.
    slow <- c(if (use$st) "Speaker \u00d7 tone",
              if (use$it) "Item \u00d7 tone")
    progress_id <- showNotification(
      tagList(icon("spinner", class = "fa-spin"),
              " Fitting GCA model... This may take a while",
              if (length(slow)) paste0(" (longer with ", paste(slow, collapse = " and "), ")"),
              "."),
      duration = NULL, closeButton = FALSE, type = "message"
    )
    on.exit(removeNotification(progress_id), add = TRUE)

    # Reset convergence warning before refit.
    gca_convergence_warning(NULL)

    # All model preparation, formula construction, and fitting lives in the
    # package function fit_gca() (R/gca.R). The Shiny observer only owns
    # the UI-coupled bits: notifications, the display formula, name-cleaning
    # for the fixed-effects table, per-tone estimates, and pairwise tests.
    user_cols <- c(.tone = input$gca_tone_var, .speaker = input$gca_speaker_var,
                   .item = input$gca_item_var, .f0 = input$gca_f0_var)
    df <- active_data()
    fit <- tryCatch(
      fit_gca(
        df,
        f0      = input$gca_f0_var,
        time    = input$gca_time_var,
        token   = input$gca_token_var,
        tone    = input$gca_tone_var,
        speaker = input$gca_speaker_var,
        item    = input$gca_item_var,
        degree                    = as.integer(input$gca_degree),
        random_intercept_speaker  = use$ri_speaker,
        random_intercept_item     = use$ri_item,
        random_slope_speaker      = use$rs_speaker,
        random_slope_item         = use$rs_item,
        random_slope_speaker_tone = use$st,
        random_slope_item_tone    = use$it
      ),
      error = function(e) {
        showNotification(paste("Model fitting error:", gca_user_names(e$message, user_cols)),
                         type = "error", duration = 10)
        NULL
      }
    )
    if (is.null(fit)) return()

    model    <- fit$model
    degree   <- fit$degree
    ot_names <- paste0("ot", seq_len(degree))

    if (!is.null(fit$convergence_warning)) {
      gca_convergence_warning(gca_user_names(fit$convergence_warning, user_cols))
    }
    gca_model(model)
    gca_formula_str(fit$formula_str)
    gca_speaker_tone(list(key = gca_st_key(df), on = isTRUE(fit$speaker_tone),
                          note = fit$speaker_tone_note))
    # Left out only because each item has one tone, next to by-item slopes
    # (fit_gca()'s reason "the by-item slopes already give each item its own
    # height and shape"): nothing is lost, so the note is calm. Next to a
    # by-item intercept only, the by-item shapes are lost, so it is amber.
    gca_item_tone(list(key = gca_st_key(df), on = isTRUE(fit$item_tone),
                       note = fit$item_tone_note,
                       calm = !is.null(fit$item_tone_note) &&
                         grepl("by-item slopes already give each item", fit$item_tone_note, fixed = TRUE)))
    # Above the results, what the note under the boxes said the fit leaves out
    g <- use$groups
    groups_note <- c(
      if (length(use$out_speaker)) paste0(
        "There ", if (g$speakers == 0) "are " else "is ", gca_one(g$speakers, "speaker"),
        ", so the model has no speaker random effects.",
        if (g$speakers == 1) " The results are for this speaker only."),
      if (length(use$out_item)) paste0(
        "There ", if (g$items == 0) "are " else "is ", gca_one(g$items, "item"),
        ", so the model has no item random effects."))
    gca_fit_info(list(counts = fit$counts, degree = degree, cols = user_cols,
                      singular_note = gca_singular_note(model, user_cols),
                      groups_note = if (length(groups_note)) paste(groups_note, collapse = " ")))

    # Fixed-effects table with the internal .tone renamed back to the user's
    # tone column, in main effects and interactions (gca_user_names()).
    fe_summary <- as.data.frame(summary(model)$coefficients)
    fe_summary <- tibble::rownames_to_column(fe_summary, var = "Term")
    fe_summary$Term <- gca_user_names(fe_summary$Term, user_cols)
    gca_fixef_table(fe_summary)

    # Per-tone polynomial coefficients (intercept + ot terms for each tone).
    fe <- lme4::fixef(model)
    tone_levels <- levels(model@frame$.tone)
    tone_est <- data.frame(Tone = tone_levels, stringsAsFactors = FALSE)
    for (tone in tone_levels) {
      intercept_val  <- fe["(Intercept)"]
      tone_coef_name <- paste0(".tone", tone)
      if (tone_coef_name %in% names(fe)) {
        intercept_val <- intercept_val + fe[tone_coef_name]
      }
      tone_est[tone_est$Tone == tone, "Intercept"] <- intercept_val
      for (k in seq_len(degree)) {
        ot_name <- paste0("ot", k)
        ot_val  <- fe[ot_name]
        n1 <- paste0("ot", k, ":.tone", tone)
        n2 <- paste0(".tone", tone, ":ot", k)
        if      (n1 %in% names(fe)) ot_val <- ot_val + fe[n1]
        else if (n2 %in% names(fe)) ot_val <- ot_val + fe[n2]
        tone_est[tone_est$Tone == tone, ot_name] <- ot_val
      }
    }
    gca_tone_estimates(tone_est)

    # Population-level predictions for the plot, computed via the package
    # helper that knows about the cached poly() coefs.
    plot_df <- predict_gca(fit, n = 100)
    # Summarise reads one numeral per syllable: a fit whose tone is the same
    # on every syllable of each word, on an axis that puts each syllable on
    # 0-1 (GCA rescales each token on any time but a 0-1 one), so that each
    # tone's curve pools them, is marked "pooled" and refused there. A Tone
    # that gives each syllable's place in its word (T1T4_1, T1T4_2) is marked
    # "word_tones", with the data's labels: Summarise shows the syllables of
    # each word tone in sequence and joins their numerals (fit_word_marks(),
    # global.R).
    plot_df <- fit_word_marks(plot_df, active_data(), input$gca_time_var,
                              input$gca_token_var, input$gca_tone_var)
    # Stored with these marks: the menu above the plot lists word tones by
    # "word_tones" (pred_tone_menu(), global.R)
    gca_plot_data(plot_df)
    if (!is.null(gca_pred_data)) gca_pred_data(plot_df)

    # Observed per-tone mean contour on the same normalised-time / f0 scale,
    # for the optional overlay. Same columns and dataset as the fit, so its
    # tone / time / f0_predicted schema lines up with predict_gca()'s output.
    obs_df <- tryCatch(
      compute_mean_contour(df,
                           token = input$gca_token_var,
                           f0    = input$gca_f0_var,
                           time  = input$gca_time_var,
                           tone  = input$gca_tone_var),
      error = function(e) NULL)
    gca_obs_data(obs_df)

    # Pairwise tone comparisons: now if they are open, else when first shown.
    gca_pairwise(if (isTRUE(gca_pairwise_visible()))
                   gca_pairwise_tables(model, degree, user_cols))
  })

  # --- Summary box ---
  output$gca_summary <- renderUI({
    req(gca_fixef_table())
    fe_table <- gca_fixef_table()
    model <- gca_model()
    warn_msg <- gca_convergence_warning()

    tone_var <- input$gca_tone_var
    formula_display <- gca_formula_str()
    info <- gca_fit_info()

    # Counted on the rows the model fits (fit_gca(): counts), so a speaker
    # with no f0 does not count, as in the speaker x tone note.
    counts <- info$counts
    if (is.null(counts)) counts <- c(speakers = NA, items = NA, tokens = NA, tones = NA)
    n_obs <- nrow(model@frame)
    n_speakers <- counts[["speakers"]]
    n_tokens <- counts[["tokens"]]
    n_items <- counts[["items"]]
    n_tones <- counts[["tones"]]

    # Build fixed effects HTML table
    th_style <- "padding: 4px 10px; border-bottom: 2px solid #ddd; text-align: center;"
    td_style <- "padding: 4px 10px; text-align: center;"
    td_style_left <- "padding: 4px 10px; text-align: left; font-family: monospace; font-size: 0.82rem;"

    col_names <- names(fe_table)
    header_cells <- tagList(
      lapply(col_names, function(cn) {
        display_name <- cn
        if (cn == "Std. Error") display_name <- "SE"
        if (cn == "t value") display_name <- "t"
        tags$th(style = th_style, display_name)
      })
    )

    body_rows <- lapply(seq_len(nrow(fe_table)), function(i) {
      row <- fe_table[i, ]
      cells <- tagList(
        tags$td(style = td_style_left, as.character(row[["Term"]])),
        lapply(col_names[-1], function(cn) {
          tags$td(style = td_style, round(as.numeric(row[[cn]]), 4))
        })
      )
      tags$tr(cells)
    })

    # fit_gca() left speaker x tone or item x tone out (fewer than 3
    # speakers, one item per tone, or too few rows; item x tone that would
    # only repeat the by-item slopes gets a grey line), or the fit is singular
    # in a way that is not expected: say so
    # first, since the p-values below are then too strong, or the model has
    # a random effect the data does not support.
    amber_note <- function(note) {
      if (is.null(note)) return(NULL)
      tags$div(
        style = paste("background-color:#fff8e1; border-left:4px solid #e0a800;",
                      "padding:10px 14px; margin:0 0 12px 0; border-radius:4px;",
                      "color:#7a5d00; font-size:0.9rem;"),
        tags$span(style = "color:#e0a800;", icon("exclamation-triangle")),
        " ", note)
    }

    # A singular fit that is expected (gca_singular_note(): calm) gets a grey
    # line, not an amber note
    sing <- info$singular_note
    grey_note <- function(note) tags$p(
      style = "color:#666; font-size:0.85rem; margin:0 0 10px 0;",
      icon("circle-info"), " ", note)

    it_note <- gca_item_tone()
    tagList(
      amber_note(info$groups_note),
      amber_note(gca_speaker_tone()$note),
      if (!is.null(it_note$note)) {
        if (isTRUE(it_note$calm)) grey_note(it_note$note) else amber_note(it_note$note)
      },
      if (!is.null(sing)) {
        if (isTRUE(sing$calm)) grey_note(sing$text) else amber_note(sing$text)
      },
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
        if (!is.null(warn_msg)) {
          tags$div(
            style = "background-color: #fff3cd; border: 1px solid #ffc107; padding: 6px 10px; border-radius: 4px; margin-bottom: 8px; font-size: 0.84rem;",
            tags$strong(icon("exclamation-triangle"), " Convergence warning: "),
            warn_msg,
            tags$p(style = "margin-top: 6px; margin-bottom: 0;",
              "Try simplifying the random effects structure: remove random slopes, reduce polynomial degree, or remove a grouping variable."
            )
          )
        },
        tags$strong("Fixed effects:"),
        tags$table(
          style = "margin-top: 6px; border-collapse: collapse; font-size: 0.86rem; width: 100%;",
          tags$thead(tags$tr(header_cells)),
          tags$tbody(body_rows)
        ),
        # Per-tone estimates table
        if (!is.null(gca_tone_estimates())) {
          tone_est <- gca_tone_estimates()
          te_col_names <- names(tone_est)
          # Rename first column to user's tone variable name
          te_col_names[1] <- tone_var

          te_header_cells <- tagList(
            lapply(te_col_names, function(cn) {
              tags$th(style = th_style, cn)
            })
          )
          te_body_rows <- lapply(seq_len(nrow(tone_est)), function(i) {
            row <- tone_est[i, ]
            cells <- tagList(
              tags$td(style = td_style_left, as.character(row[[1]])),
              lapply(seq_along(te_col_names)[-1], function(j) {
                tags$td(style = td_style, round(as.numeric(row[[j]]), 4))
              })
            )
            tags$tr(cells)
          })
          tagList(
            tags$br(),
            tags$strong("Estimated polynomial terms by tone:"),
            tags$table(
              style = "margin-top: 6px; border-collapse: collapse; font-size: 0.86rem; width: 100%;",
              tags$thead(tags$tr(te_header_cells)),
              tags$tbody(te_body_rows)
            )
          )
        },
        # Pairwise tone comparisons (emmeans), shown when toggled on
        if (isTRUE(gca_pairwise_visible()) && !is.null(gca_pairwise())) {
          pw <- gca_pairwise()
          term_label <- function(nm) {
            if (nm == "Intercept") "Intercept (mean level)"
            else if (nm == "ot1") "ot1 (linear slope)"
            else if (nm == "ot2") "ot2 (quadratic curvature)"
            else if (nm == "ot3") "ot3 (cubic asymmetry)"
            else nm
          }
          render_pw_table <- function(df) {
            if (is.null(df) || nrow(df) == 0) {
              return(tags$p(style = "color: #999; font-style: italic;", "Not estimable for this model."))
            }
            cn <- names(df)
            tags$table(
              style = "margin-top: 6px; border-collapse: collapse; font-size: 0.86rem; width: 100%;",
              tags$thead(tags$tr(lapply(cn, function(x) tags$th(style = th_style, x)))),
              tags$tbody(lapply(seq_len(nrow(df)), function(i) {
                tags$tr(
                  tags$td(style = td_style_left, as.character(df[i, 1])),
                  lapply(cn[-1], function(x) {
                    v <- df[i, x]
                    if (is.numeric(v)) tags$td(style = td_style, signif(v, 4))
                    else tags$td(style = td_style, as.character(v))
                  })
                )
              }))
            )
          }
          tagList(
            tags$br(),
            tags$strong("Pairwise tone comparisons (Tukey-adjusted):"),
            tags$p(style = "color: #777; font-size: 0.82rem; margin: 4px 0 0 0;",
                   "All pairwise tone contrasts on each polynomial term, computed via emmeans / emtrends."),
            lapply(names(pw), function(nm) {
              tagList(
                tags$div(style = "margin-top: 10px;",
                  tags$em(term_label(nm))
                ),
                render_pw_table(pw[[nm]])
              )
            })
          )
        }
      )
    )
  })

  # --- Shared plot builder (used by both the on-screen plot and the download) ---
  # Fitted per-tone curves, with an optional semi-transparent overlay of the
  # observed per-tone mean contour so you can judge how well the polynomial
  # captures the data — the standard GCA "fit over data" check (Mirman 2014).
  # The overlay points inherit the ggplot() aes (time / f0_predicted / tone),
  # which is why predict_gca() and compute_mean_contour() share that schema.
  # `show`: the picks of the menu above the plot (pred_tone_view(),
  # global.R). Empty: every tone. `first`: the By-first-tone plot
  # (gca_combos()), with every tone. `types`: each tone with a line type of
  # its own as well as its colour (pred_line_types, global.R), as on the
  # GAMM tab.
  gca_build_plot <- function(pdat, obs, tone_var, f0_var, overlay, show = NULL, first = FALSE,
                             types = FALSE) {
    show_overlay <- isTRUE(overlay) && !is.null(obs) && nrow(obs) > 0
    # Format the f0 axis title the same way the Visualise tab does
    # (f0_axis_label(): "f₀ (Hz)" / "f₀ (st)" / "normalised f₀"). With the
    # overlay the axis carries both observed points and the fitted line, so it
    # reads the plain quantity; without it, only the fitted curve is shown, so
    # "Predicted …" is accurate.
    y_lab <- if (show_overlay) f0_axis_label(f0_var)
             else paste0("Predicted ", f0_axis_label(f0_var))
    # Tones in the fit's level order (predict_gca() lists them so), which puts
    # Chinese tone names in their traditional order; ggplot2 would sort the
    # labels by code point.
    tone_lv <- unique(c(as.character(pdat$tone), if (show_overlay) as.character(obs$tone)))
    # Whole words as tokens with a label per syllable (T1T4_1, T1T4_2):
    # each curve only where its label's rows are (cut_word_spans(),
    # global.R), and a word tone's syllables in one colour, one after the
    # other
    spans   <- isTRUE(attr(pdat, "word_spans"))
    pdat    <- cut_word_spans(pdat)
    combos  <- if (isTRUE(first)) gca_combos(pdat)
    if (!is.null(combos))
      return(gca_first_plot(pdat, if (show_overlay) obs, combos, tone_var, y_lab, types))
    # Only the tones picked, each in a colour of its own, named so that
    # hiding a tone does not recolour the others (pred_tone_view()). The
    # fit's tones decide, as in the menu (pred_tone_menu()): a tone with
    # observed means but no curve comes after them, and goes with a pick.
    view <- pred_tone_view(unique(as.character(pdat$tone)), show,
                           isTRUE(attr(pdat, "word_tones")), spans)
    if (!is.null(view$pos)) {
      pdat <- pdat[as.character(pdat$tone) %in% view$shown, , drop = FALSE]
      if (show_overlay) obs <- obs[as.character(obs$tone) %in% view$shown, , drop = FALSE]
      tone_lv <- view$shown
    }
    pdat$tone <- factor(pdat$tone, levels = tone_lv)
    if (show_overlay) obs$tone <- factor(obs$tone, levels = tone_lv)
    # The key: each tone, or with `spans` each word tone
    key_of <- function(x) if (spans) factor(pred_tone_keys(as.character(x), TRUE),
                                            levels = unique(pred_tone_keys(tone_lv, TRUE)))
                          else x
    pdat$.key <- key_of(pdat$tone)
    if (show_overlay) obs$.key <- key_of(obs$tone)
    p <- ggplot(pdat, aes(x = time, y = f0_predicted, colour = .key, group = tone))
    keep <- if (spans) !duplicated(pred_tone_keys(tone_lv, TRUE)) else rep(TRUE, length(tone_lv))
    if (!is.null(view$pos)) {
      p <- p + scale_colour_manual(values = stats::setNames(pred_tone_colours[view$pos[keep]],
                                                            levels(pdat$.key)))
    }
    if (show_overlay) {
      p <- p + geom_point(data = obs, alpha = 0.4, size = 1.5,
                          show.legend = FALSE)
    }
    q <- p +
      (if (types) geom_line(aes(linetype = .key), linewidth = 1.2) else geom_line(linewidth = 1.2)) +
      labs(
        x = "Normalised time",
        y = y_lab,
        colour = tone_var,
        caption = if (show_overlay)
                    "Points: observed per-tone means \u00b7 Line: GCA model fit"
                  else NULL
      ) +
      # No complete theme here: the app default, theme_bw(base_size = 16) from
      # server.R, applies through thematic, as on the Visualise tab. With a
      # theme_bw() of its own, thematic shrank the tick labels to about 7 pt
      # (rel() sizes compounded) and dropped the app font.
      theme(legend.position = "bottom")
    if (types) {
      # Each tone keeps the line type of its slot, as it keeps its colour,
      # with a long key to show the whole pattern. Every level of the key
      # stays (drop = FALSE): the colours also count a tone with observed
      # means and no curve, and the two keys merge only with the same tones.
      q <- q + labs(linetype = tone_var) +
        scale_linetype_manual(values = if (is.null(view$pos))
                                         rep_len(pred_line_types, nlevels(pdat$.key))
                                       else stats::setNames(pred_line_types[view$pos[keep]],
                                                            levels(pdat$.key)),
                              drop = FALSE) +
        theme(legend.key.width = grid::unit(2.6, "lines"))
      # The same rows for colour and line type, so the key stays one
      rows <- pred_key_rows(levels(pdat$.key), tone_var, TRUE)
      if (!is.null(rows)) {
        key <- guide_legend(nrow = rows)
        q <- q + guides(colour = key, linetype = key)
      }
    }
    # Chinese labels need a CJK font in the PNG (cjk_family_theme(), global.R)
    q + cjk_family_theme(q)
  }

  # The By-first-tone plot (combo_columns(), global.R): offered while the
  # fit's tone labels are tones of words of two or more syllables
  # (tone_combos()). gca_first_on(): the plot draws it (the box is ticked).
  # gca_plot_height(): the plot's height in pixels, the panels in rows of
  # two, or with word tones one row per first tone and one column per
  # syllable.
  gca_combos <- function(pdat) {
    if (is.null(pdat) || !nrow(pdat)) return(NULL)
    tone_combos(unique(as.character(pdat$tone)),
                word = isTRUE(attr(pdat, "word_tones")) || isTRUE(attr(pdat, "word_spans")))
  }
  # The box's state, kept here: a reactiveVal changes only with the box, so
  # the box's first value (FALSE, as it is drawn) does not draw the menu
  # above the plot again
  gca_first_val <- reactiveVal(FALSE)
  observeEvent(input$gca_first_panels, gca_first_val(isTRUE(input$gca_first_panels)))
  gca_first_on <- function(pdat) gca_first_val() && !is.null(gca_combos(pdat))
  gca_plot_height <- function(pdat) {
    if (!gca_first_on(pdat)) return(500)
    combos <- gca_combos(pdat)
    n <- length(attr(combos, "first_levels"))
    # A column per syllable, unless the syllables follow each other on the
    # axis ("word_spans")
    if (any(!is.na(combos$place)) && !isTRUE(attr(pdat, "word_spans"))) 150 + 210 * n
    else 150 + 280 * combo_grid(n, 2)[2]
  }
  # The By-first-tone plot: one panel per first-syllable tone (with word
  # tones, one row per first tone and one column per syllable), each curve
  # and its observed means coloured by its last syllable's tone, the same
  # colour in every panel (combo_tone_cols(), global.R). Every tone with a
  # curve shows; observed means of a tone with no curve are left out.
  gca_first_plot <- function(pdat, obs, combos, tone_var, y_lab, types = FALSE) {
    # With "word_spans" a word tone's syllables follow each other on the
    # axis: one panel per first tone
    word  <- any(!is.na(combos$place)) && !isTRUE(attr(pdat, "word_spans"))
    set   <- combo_word_set(pdat)
    title <- paste0(tone_var, ", ", combo_last_word(combos))
    pdat  <- combo_columns(pdat, combos, "tone", set)
    p <- ggplot(pdat, aes(x = time, y = f0_predicted, colour = .last, group = tone)) +
      scale_colour_manual(values = combo_tone_cols(attr(combos, "last_levels")))
    if (!is.null(obs)) {
      obs <- combo_columns(obs, combos, "tone", set)
      obs <- obs[!is.na(obs$.first), , drop = FALSE]
      p <- p + geom_point(data = obs, alpha = 0.4, size = 1.5, show.legend = FALSE)
    }
    q <- p +
      (if (types) geom_line(aes(linetype = .last), linewidth = 1.2) else geom_line(linewidth = 1.2)) +
      (if (word) facet_grid(.first ~ .place)
       else facet_wrap(~ .first, ncol = combo_grid(length(attr(combos, "first_levels")), 2)[1])) +
      labs(x = "Normalised time", y = y_lab, colour = title,
           caption = if (!is.null(obs)) "Points: observed per-tone means \u00b7 Line: GCA model fit") +
      theme(legend.position = "bottom", panel.spacing.x = grid::unit(14, "pt"))
    if (types) {
      # A line type for each last tone, as for its colour
      ll <- attr(combos, "last_levels")
      q  <- q + labs(linetype = title) +
        scale_linetype_manual(values = stats::setNames(rep_len(pred_line_types, length(ll)), ll)) +
        theme(legend.key.width = grid::unit(2.6, "lines"))
      rows <- pred_key_rows(ll, title, TRUE)
      if (!is.null(rows)) {
        key <- guide_legend(nrow = rows)
        q <- q + guides(colour = key, linetype = key)
      }
    }
    q + cjk_family_theme(q)
  }

  # --- Model plot ---
  output$gca_plot <- renderPlot({
    req(gca_plot_data())
    gca_build_plot(gca_plot_data(), gca_obs_data(),
                   input$gca_tone_var, input$gca_f0_var,
                   isTRUE(input$gca_overlay), input$gca_plot_tones,
                   gca_first_on(gca_plot_data()), isTRUE(input$gca_line_by_tone))
  }, width = 800, height = function() gca_plot_height(gca_plot_data()))

  # Above the plot: the tones it shows, all at first (pred_tone_menu(),
  # global.R). The picks are kept while the same tones are there. With
  # tones of words of two or more syllables, a box for the By-first-tone
  # plot (gca_combos()), which shows every tone, so the menu is left out
  # while it is ticked. Then the box for a line type for each tone, as on
  # the GAMM tab, which stays ticked with a new fit.
  output$gca_plot_tones_ui <- renderUI({
    req(gca_plot_data())
    combos <- gca_combos(gca_plot_data())
    first  <- gca_first_val() && !is.null(combos)
    tagList(
      if (!first)
        pred_tone_menu("gca_plot_tones", gca_plot_data(), isolate(input$gca_plot_tones)),
      if (!is.null(combos))
        checkboxInput("gca_first_panels", paste0("By-first-tone plot: ", combo_plot_words(combos)),
                      value = first, width = "100%"),
      checkboxInput("gca_line_by_tone", "Different line type for each tone (for print)",
                    value = isTRUE(isolate(input$gca_line_by_tone)), width = "100%"),
      if (!first && length(unique(pred_tone_keys(gca_plot_data()$tone,
                                                 isTRUE(attr(gca_plot_data(), "word_spans"))))) >
                      length(pred_line_types))
        tags$p(style = "font-size: 0.8rem; color: #6b6b6b; margin-top: -10px;",
               "The line types repeat after the eighth tone, while all the tones are shown."))
  })

  # --- Download handler (plot image) ---
  output$gca_download <- downloadHandler(
    filename = function() {
      paste0(input$gca_filename, ".png")
    },
    content = function(file) {
      req(gca_plot_data())
      p <- gca_build_plot(gca_plot_data(), gca_obs_data(),
                          input$gca_tone_var, input$gca_f0_var,
                          isTRUE(input$gca_overlay), input$gca_plot_tones,
                          gca_first_on(gca_plot_data()), isTRUE(input$gca_line_by_tone))
      ggsave(file, plot = p, width = 8, height = gca_plot_height(gca_plot_data()) / 100, dpi = 300)
      showNotification(paste("Plot saved as", paste0(input$gca_filename, ".png")),
                       type = "message", duration = 4)
    }
  )

  # --- Show R code toggle ---
  gca_code_visible <- reactiveVal(FALSE)

  observeEvent(input$gca_show_code, {
    gca_code_visible(!gca_code_visible())
  })

  output$gca_r_code <- renderUI({
    req(gca_code_visible())
    req(input$gca_token_var, input$gca_f0_var, input$gca_time_var,
        input$gca_speaker_var, input$gca_tone_var, input$gca_degree)

    token_var   <- input$gca_token_var
    f0_var      <- input$gca_f0_var
    time_var    <- input$gca_time_var
    speaker_var <- input$gca_speaker_var
    tone_var    <- input$gca_tone_var
    degree      <- as.integer(input$gca_degree)
    item_var    <- input$gca_item_var
    # The boxes as the fit uses them (gca_re_use()): no speaker terms with
    # one speaker, no item terms with one item
    use         <- gca_re_use()
    ri_speaker  <- use$ri_speaker
    ri_item     <- use$ri_item
    rs_speaker  <- use$rs_speaker
    rs_item     <- use$rs_item
    df_now      <- tryCatch(active_data(), error = function(e) NULL)

    ot_names <- paste0("ot", 1:degree)
    ot_terms <- paste(ot_names, collapse = " + ")

    # Speaker x tone and item x tone as the fitted model has them: fit_gca()
    # leaves speaker x tone out when the rows the model fits have fewer than
    # 3 speakers, and item x tone when there are no items, each tone has one
    # item, or each item has one tone next to a by-item term, and either
    # with too few rows for its random effects. A fit made on this data with the settings now
    # in the sidebar says what it did; before one, or after a change, the
    # same checks on the data decide. The checks also give the reason for
    # the comment in the code ("" when they cannot tell). They are skipped
    # when the fit kept every term asked for.
    st_asked  <- use$st
    it_asked  <- use$it
    key_now   <- gca_st_key(df_now)
    st_fit    <- gca_speaker_tone()
    it_fit    <- gca_item_tone()
    st_fitted <- st_asked && !is.null(st_fit) && identical(st_fit$key, key_now)
    it_fitted <- it_asked && !is.null(it_fit) && identical(it_fit$key, key_now)
    chk <- if ((st_asked && !(st_fitted && isTRUE(st_fit$on))) ||
               (it_asked && !(it_fitted && isTRUE(it_fit$on)))) {
      gca_terms_check(df_now, f0_var, time_var, token_var, tone_var, speaker_var, item_var,
                      degree, ri_speaker, rs_speaker, ri_item, rs_item, st_asked, it_asked)
    } else {
      list(st = st_asked, it = it_asked, st_why = "", it_why = "")
    }
    st_in <- st_asked && (if (st_fitted) isTRUE(st_fit$on) else chk$st)
    it_in <- it_asked && (if (it_fitted) isTRUE(it_fit$on) else chk$it)
    left_out <- function(term, why) paste0(paste(strwrap(
      paste0(term, " is left out, as in the app.", why), width = 76, prefix = "# "),
      collapse = "\n"), "\n")
    st_term  <- paste0("(1 + ", ot_terms, " | ", speaker_var, ":", tone_var, ")")
    it_term  <- paste0("(1 + ", ot_terms, " | ", item_var, ":", tone_var, ")")
    st_left_out <- if (st_asked && !st_in) {
      left_out(st_term, switch(if (is.na(chk$st_why)) "" else chk$st_why,
        speakers = " It needs 3 or more speakers.",
        rows     = paste0(" It needs more f0 samples than its random effects, ",
                          degree + 1, " for each speaker and tone pair."),
        other    = paste0(" With it in, the model would fit only the rows with a speaker,",
                          " and ", it_term, " could not be used on those rows."),
        ""))
    }
    it_left_out <- if (it_asked && !it_in) {
      left_out(it_term, switch(if (is.na(chk$it_why)) "" else chk$it_why,
        items    = " The rows the model fits have no items.",
        words    = paste0(" Each tone has only one item, so item and tone pairs are the",
                          " same groups as tones."),
        "repeat" = paste0(" Each item has only one tone, so the term is the same as (1 + ",
                          ot_terms, " | ", item_var, ") below."),
        intercept = paste0(" Each item has only one tone, so the intercept of the term would",
                           " repeat (1 | ", item_var, "). For each item's own shape, use (1 + ",
                           ot_terms, " | ", item_var, ") in place of (1 | ", item_var, ")."),
        rows     = paste0(" It needs more f0 samples than its random effects, ",
                          degree + 1, " for each item and tone pair."),
        other    = paste0(" With it in, the model would fit only the rows with an item,",
                          " and ", st_term, " could not be used on those rows."),
        ""))
    }
    # The terms of a column with one value, left out as in the app
    comment <- function(x) paste0(paste(strwrap(x, width = 76, prefix = "# "), collapse = "\n"), "\n")
    one_value <- function(n, what, col) comment(paste0(
      "The rows with f0 have ", if (n == 0) "no value" else "one value", " in ", col,
      ", so the model has no ", what, " random effects, as in the app."))
    groups_left_out <- paste0(
      if (length(use$out_speaker)) one_value(use$groups$speakers, "speaker", speaker_var),
      if (length(use$out_item)) one_value(use$groups$items, "item", item_var),
      if (use$none) comment(paste0("No random effect is left to fit, and a GCA needs one, so the app ",
                                   "does not run this fit. The model below falls back to (1 | ",
                                   item_var, "), which cannot be fitted, as ", item_var,
                                   " has fewer than two values.")))

    # Build random effects string
    random_parts <- c()
    if (rs_speaker) {
      random_parts <- c(random_parts, paste0("(1 + ", ot_terms, " | ", speaker_var, ")"))
    } else if (ri_speaker) {
      random_parts <- c(random_parts, paste0("(1 | ", speaker_var, ")"))
    }
    if (st_in) random_parts <- c(random_parts, st_term)
    if (rs_item) {
      random_parts <- c(random_parts, paste0("(1 + ", ot_terms, " | ", item_var, ")"))
    } else if (ri_item) {
      random_parts <- c(random_parts, paste0("(1 | ", item_var, ")"))
    }
    if (it_in) random_parts <- c(random_parts, it_term)
    if (length(random_parts) == 0) {
      random_parts <- paste0("(1 | ", item_var, ")")
    }

    formula_display <- paste0(f0_var, " ~ (", ot_terms, ") * ", tone_var,
                              " + ", paste(random_parts, collapse = " + "))

    # Use the actual uploaded filename if known so the snippet visually
    # matches the dataset; users may need to adjust the path on disk.
    ds_name <- if (!is.null(input$dataset_name) && nzchar(input$dataset_name))
                 paste0(input$dataset_name, ".csv")
               else "your_data.csv"

    # The code reads the uploaded file. When this tab used other data, a note
    # at the top says so, and how to get that data. A source counts only when
    # its data exists, as in active_data().
    src      <- input$gca_dataset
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

    # Mirror fit_gca()'s auto-detection so the snippet reproduces the app's
    # fit: an already-normalised [0, 1] time column is used as-is, anything
    # else is rescaled per token from its first f0 to its last. The name goes
    # in too, as in resolve_time_norm(), so a token_t01 or time_prop column
    # keeps its decision after rows without f0 are removed.
    prenorm <- !is.null(df_now) && all(c(time_var, token_var) %in% names(df_now)) &&
      time_already_normalised(df_now[[time_var]], df_now[[token_var]], name = time_var)
    # The rescale is resolve_time_norm(f0 =)'s: from each token's first f0 to
    # its last, over the rows with a time and f0 (0 Hz is NA after
    # zero_hz_to_na()), so rows without f0 at the token's edges do not move
    # it, with the rows removed or kept. Rows before the first f0 or after
    # the last get NA, and a token whose f0 is all at one time point gets
    # 0.5 there.
    norm_block <- if (prenorm) {
      paste0(
      '# ', time_var, ' is already on [0, 1]: use it as it is\n',
      '# (no per-token rescale: 0 and 1 stay where the column puts them)\n',
      'dat$time_norm <- pmin(pmax(dat$', time_var, ', 0), 1)\n\n')
    } else {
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

    # The rows fit_gca() keeps before poly() (Part A5): a finite time and f0,
    # a tone, and a speaker and item only where the model has a term for
    # them (speaker x tone counts for speaker, item x tone for item; with no
    # random effect chosen, the model gets (1 | item)). poly() then builds
    # its basis on the rows lmer() fits, so rows without f0 do not shift it
    # and NA time never reaches it.
    uses_speaker <- rs_speaker || ri_speaker || st_in
    uses_item    <- rs_item || ri_item || it_in || !uses_speaker
    keep_conds <- unique(c("is.finite(time_norm)",
                           paste0("is.finite(", f0_var, ")"),
                           paste0("!is.na(", tone_var, ")"),
                           if (uses_speaker) paste0("!is.na(", speaker_var, ")"),
                           if (uses_item) paste0("!is.na(", item_var, ")")))
    needs <- c("a time", "an f0", "a tone", if (uses_speaker) "a speaker",
               if (uses_item) "an item")
    keep_note <- paste0(
      'Keep the rows the model fits: those with ',
      paste(utils::head(needs, -1), collapse = ', '), ' and ', utils::tail(needs, 1), '. ',
      'poly() below builds its basis on these rows, as the app does, so rows ',
      'without f0 do not shift it.')
    keep_block <- paste0(
      paste(strwrap(keep_note, width = 76, prefix = '# '), collapse = '\n'), '\n',
      'dat <- dat %>%\n',
      '  filter(', paste(keep_conds, collapse = ', '), ')\n\n')

    code_text <- paste0(
      'library(dplyr)\n',
      'library(lme4)\n\n',
      src_note,
      paste(read_data_code(ds_name, start = if (is.null(start_settings)) NULL else start_settings()),
            collapse = "\n"), '\n\n',
      norm_block,
      keep_block,
      '# Orthogonal polynomial time terms, each scaled to SD 1 as in the app.\n',
      '# The scaling makes lmer() converge much faster and leaves the curves and\n',
      '# tests as they would be without it. Each ot coefficient, its SE and the\n',
      '# SD of its random slope are in f0 per SD of that term.\n',
      'poly_matrix <- poly(dat$time_norm, ', degree, ') * sqrt(nrow(dat) - 1)\n',
      paste0(sapply(1:degree, function(k) {
        paste0('dat$ot', k, ' <- poly_matrix[, ', k, ']')
      }), collapse = "\n"), '\n\n',
      '# Ensure factor variables\n',
      tone_factor_code(tone_var, df_now[[tone_var]]), '\n',
      'dat$', speaker_var, ' <- as.factor(dat$', speaker_var, ')\n',
      'dat$', item_var, ' <- as.factor(dat$', item_var, ')\n\n',
      '# Fit GCA model\n',
      groups_left_out,
      st_left_out,
      it_left_out,
      'model <- lmer(\n',
      '  ', formula_display, ',\n',
      '  data = dat,\n',
      '  REML = TRUE\n',
      ')\n\n',
      '# View results\n',
      'summary(model)\n',
      'coef(summary(model))  # Fixed effects table'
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
