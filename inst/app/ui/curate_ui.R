###############################################
# Curate tab: re-label tone-category variants (e.g. colloquial / literary
# 文白异读) and mark tokens for exclusion. Annotation-level curation, distinct
# from f0 correction (the f0 is assumed clean; the category label is revised).
#
# Discovery is a single interactive plot: pick one tone, optionally facet by
# speaker or item, and box-/lasso-select the variant cluster. Tokens the
# Inspect tab flagged (if it has been run) are drawn in amber so visual and
# flag-based discovery happen together; the current selection is drawn in red.
# The selection is then relabelled / excluded from the left panel, with an
# optional free-text reason recorded in the log and the data (curate_note).
#
# Curation never overwrites the original tone; it adds tone_relabelled,
# excluded and curate_note, logs every action (in the style of the F0
# Correction edit log), and publishes an analysis-ready dataset (tone =
# relabelled, excluded rows dropped) to the shared curated_data reactiveVal.
###############################################

curate_ui <- function(input, output, session, dataset_in, normalised_data = NULL,
                      curated_data, inspect_result = NULL, cluster_data = NULL,
                      curated_norm_data = NULL,
                      start_cols = NULL, data_version = NULL, start_settings = NULL) {

  # ---- curation state ----
  rv_relabel   <- reactiveVal(stats::setNames(character(0), character(0)))
  rv_exclude   <- reactiveVal(character(0))
  rv_note      <- reactiveVal(stats::setNames(character(0), character(0)))  # token -> reason
  rv_selection <- reactiveVal(character(0))
  rv_log <- reactiveVal(data.frame(
    date = character(0), token = character(0), speaker = character(0),
    tone = character(0), action = character(0), to = character(0),
    note = character(0), stringsAsFactors = FALSE))

  # Data source for Curate. By default prefer the clustered dataset (so the
  # natural flow Cluster -> Curate lets you verify/refine the candidate tones),
  # then the normalised dataset (a superset of the upload), then the raw upload.
  # The sidebar selector (curate_source) overrides this preference.
  .cd <- reactive(if (!is.null(cluster_data)) cluster_data() else NULL)
  .nd <- reactive(if (!is.null(normalised_data)) normalised_data() else NULL)
  active_source <- reactive({
    src <- input$curate_source
    if (identical(src, "clustered")  && !is.null(.cd())) "clustered"
    else if (identical(src, "normalised") && !is.null(.nd())) "normalised"
    else if (identical(src, "uploaded")) "uploaded"
    else if (!is.null(.cd())) "clustered"
    else if (!is.null(.nd())) "normalised"
    else "uploaded"
  })
  dataset <- reactive({
    switch(active_source(),
           clustered  = .cd(),
           normalised = .nd(),
           dataset_in())
  })
  using_normalised <- reactive(active_source() == "normalised")

  # Debounced: on first paint the four variable selectors send their values in a
  # quick burst, each invalidating cvar(). Without debouncing, the plot region
  # (and its amber Inspect note) re-renders several times in a row, which read as
  # a yellow flash on entry. A short debounce coalesces the burst into one render.
  cvar <- debounce(reactive({
    req(dataset())
    list(token = input$curate_token_var, tone = input$curate_tone_var,
         speaker = input$curate_speaker_var, f0 = input$curate_f0_var)
  }), 120)

  lex_col <- reactive({
    d <- dataset(); if (is.null(d)) return(NULL)
    hit <- grep("^char$|^word|^item|^syll|^vowel|^ipa", names(d), ignore.case = TRUE, value = TRUE)
    if (length(hit)) hit[1] else NULL
  })

  # All tokens the Inspect tab flagged (any check: extreme max/min, unusual
  # level for the speaker × tone, or frame-level jumps). Drives the amber
  # highlight, the "Flagged" quick-select, and the status chip, so the
  # exclude machinery doubles as a whole-token disposal path for tokens
  # Inspect caught. (Previously only "level too high / low" flags were
  # used, which missed jump- and extreme-value-flagged tokens.)
  flagged_tokens <- reactive({
    ir <- if (!is.null(inspect_result)) inspect_result() else NULL
    if (is.null(ir)) return(character(0))
    v <- cvar()
    st <- start_col(start_cols, "token")
    tokcol <- if (v$token %in% names(ir)) v$token
              else if (!is.null(st) && st %in% names(ir)) st
              else guess_var(names(ir), var_patterns$token, 1)
    keep <- if ("flagged_token" %in% names(ir)) ir$flagged_token %in% TRUE else rep(FALSE, nrow(ir))
    unique(as.character(ir[[tokcol]][keep]))
  })

  log_curate <- function(action, tokens, to = NA_character_, note = "") {
    if (length(tokens) == 0) return(invisible())
    d <- dataset(); v <- isolate(cvar()); key <- as.character(d[[v$token]])
    look <- function(col) vapply(tokens, function(tk) {
      i <- match(tk, key); if (is.na(i)) NA_character_ else as.character(d[[col]][i]) }, character(1))
    rv_log(rbind(rv_log(), data.frame(
      date = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), token = as.character(tokens),
      speaker = look(v$speaker), tone = look(v$tone), action = action,
      to = ifelse(is.na(to), "", to), note = ifelse(is.na(note), "", note),
      stringsAsFactors = FALSE)))
  }

  # ---- guide ----
  output$curate_guide <- renderUI({
    guide_box("Curate guide",
      tags$p(style = "margin: 4px 0 8px 0;", HTML(
        "Re-label tokens whose tone category needs revising, or mark tokens to exclude.",
        "Use this for genuine <strong>linguistic variation</strong>: tone splits or mergers, variant",
        "readings (colloquial vs. literary, \u6587\u767d\u5f02\u8bfb), sandhi or sociolinguistic variants, or",
        "mis-elicited tokens. Pitch-tracking errors are best <em>repaired</em> in",
        "<strong>Inspect</strong> and <strong>F0 Correction</strong>, but a token that is beyond",
        "repair can be excluded here (whole-token drop).",
        "The key here is to identify contours whose shape or normalised height diverges markedly",
        "from the rest of the same tone category.")),
      tags$ul(style = "margin-bottom: 0; padding-left: 18px;",
        tags$li("Pick one tone (or ", tags$strong("All tones"),
          " to compare every category at once), optionally facet by speaker or item, and ",
          tags$strong("box-/lasso-select"), " the variant cluster on the plot. Tokens the ",
          tags$strong("Inspect"), " tab flagged appear in ",
          tags$span(style = "color:#c9920a; font-weight:600;", "amber"),
          "; your current selection is ", tags$span(style = "color:#d9534f; font-weight:600;", "red"), "."),
        tags$li("In the left panel, relabel the selection to a ", tags$em("new"),
          " label to split a category (e.g. ", tags$code("T4-literary"), "), or to an ",
          tags$em("existing"), " label to merge categories; optionally add a reason (e.g. ",
          tags$em("literary form"), "). Or exclude the selection. You act on a ",
          tags$em("subset"), ", not the whole dataset."),
        tags$li("The original tone is never overwritten; every action is logged. Downstream ",
          "tabs gain a ", tags$strong("Curated data"), " source (tone = your relabels, excluded ",
          "tokens dropped; original kept as ", tags$code("<tone>_original"), ")."),
        tags$li("Then normalise again: in ", tags$strong("Normalise"), ", choose ",
          tags$strong("Curated data"), " as the source. Speaker means (and SDs) are recomputed ",
          "on the kept tokens and your new labels, giving ", tags$strong("Curated + normalised data"),
          " for Visualise, Model, GCA, GAMM and Summarise.")
      )
    )
  })

  # ---- recommended-prerequisites mini illustration ----
  # Normalise + Inspect both make divergent tokens easier to find, so nudge the
  # user to run them first. Each step shows a tick once done; the whole box
  # collapses by default once both are complete (still available, just tidy).
  output$curate_prep <- renderUI({
    norm_done <- !is.null(.nd())
    insp_done <- !is.null(if (!is.null(inspect_result)) inspect_result() else NULL)
    renorm_done <- !is.null(curated_norm_data) && !is.null(curated_norm_data())
    clustered <- {
      d <- dataset()
      identical(active_source(), "clustered") || (!is.null(d) && "cluster" %in% names(d))
    }

    step <- function(n, title, tab, why, done, here = FALSE) {
      badge <- if (here) tags$span(class = "cp-badge cp-cur", HTML("&#9679;"))
               else if (done) tags$span(class = "cp-badge cp-done", HTML("&#10003;"))
               else tags$span(class = "cp-badge cp-todo", as.character(n))
      tags$div(class = if (here) "cp-step cp-here" else "cp-step",
        tags$div(class = "cp-head", badge, tags$span(class = "cp-title", title),
                 if (!is.null(tab)) tags$span(class = "cp-tab", tab)),
        tags$div(class = "cp-why", why))
    }
    arrow <- tags$div(class = "cp-arrow", HTML("&#10132;"))
    chip <- function(ic, txt) tags$span(class = "cr-chip", icon(ic), " ", txt)
    taskstrip <- function(lab_ic, lab, chips, tag_txt, tag_cls) {
      items <- list(tags$span(class = "cr-task-lab", icon(lab_ic), " ", lab))
      for (ch in chips) items <- c(items, list(tags$span(class = "cr-task-ar", HTML("&#10132;")), ch))
      items <- c(items, list(tags$span(class = paste("cr-tag", tag_cls), tag_txt)))
      tags$div(class = "cr-task", items)
    }
    routebox <- function(sum_ic, sum_txt, intro, flow, task, note = NULL) {
      tags$details(class = "curate-route",
        tags$summary(icon(sum_ic), " ", sum_txt, tags$span(class = "cr-hint", "(click to expand)")),
        tags$p(class = "cr-intro", intro),
        tags$div(class = "curate-route-flow", flow),
        note,
        task)
    }

    box_known <- routebox("list-check",
      "You already have tone categories: Normalise and Inspect first",
      "Refine known tone labels. Running Normalise and Inspect first makes divergent tokens easy to spot.",
      tagList(
        step(1, "Normalise", "Normalise tab", "Put speakers on one scale so contour height is comparable.", norm_done),
        arrow,
        step(2, "Inspect", "Inspect tab", "Flag outliers and artefacts as ready-made candidates to review.", insp_done),
        arrow,
        step(3, "Curate", NULL, "You are here. Select tokens, then relabel or exclude.", FALSE, here = TRUE),
        arrow,
        step(4, "Normalise again", "Normalise tab", "Data source: Curated data, so speaker means use the kept tokens and new labels.", renorm_done)),
      taskstrip("layer-group", "Variant readings / forms",
        list(chip("eye", "View one tone"), chip("draw-polygon", "Select the variant"), chip("tag", "Relabel new")),
        "split", "s"))

    box_explore <- routebox("diagram-project",
      "You came from Cluster and are exploring tone categories",
      "Compare the candidate clusters and merge any that variation has over-split.",
      tagList(
        step(1, "Normalise", "Normalise tab", "Put speakers on one scale so shapes are comparable.", norm_done),
        arrow,
        step(2, "Cluster", "Cluster tab", "Group contour shapes and publish candidate tone labels.", clustered),
        arrow,
        step(3, "Curate", NULL, "You are here. Verify the clusters, then merge or exclude.", FALSE, here = TRUE),
        arrow,
        step(4, "Normalise again", "Normalise tab", "Data source: Curated data, so speaker means use the kept tokens and merged labels.", renorm_done)),
      taskstrip("object-group", "Over-split clusters",
        list(chip("table-cells", "All-tones view"), chip("tag", "Relabel to an existing tone")),
        "merge", "m"),
      note = tags$div(class = "cr-note",
        icon("circle-info"),
        HTML(" To load what Cluster produced, set <strong>Data source</strong> to <strong>Clustered data</strong> in the sidebar. The <strong>Tone category variable</strong> is then filled from your cluster labels automatically.")))

    tagList(
      tags$style(HTML("
        details.curate-route { background:#f3f8fc; border:1px solid #cfe2f1; border-radius:8px;
          padding:7px 14px 11px 14px; margin:0 0 11px 0; }
        .curate-route > summary { cursor:pointer; font-weight:700; color:#2c5d80;
          font-size:0.92rem; list-style:none; padding:1px 0; }
        .curate-route > summary::-webkit-details-marker { display:none; }
        .curate-route > summary::before { content:'\\25B8'; color:#5b9bd5;
          display:inline-block; margin-right:8px; transition:transform .15s ease; }
        .curate-route[open] > summary::before { transform:rotate(90deg); }
        .curate-route .cr-hint { color:#7aa6cc; font-weight:400; font-size:0.78rem; margin-left:6px; }
        .curate-route[open] .cr-hint { display:none; }
        .cr-intro { color:#3f5a72; font-size:0.83rem; line-height:1.5; margin:9px 0 0; }
        .cr-note { font-size:0.78rem; color:#33536f; background:#eaf3fb; border:1px solid #d3e6f5;
          border-radius:6px; padding:6px 11px; margin-top:11px; line-height:1.5; }
        .cr-note .fa, .cr-note svg { color:#5b9bd5; margin-right:3px; }
        .curate-route-flow { display:flex; align-items:stretch; gap:9px; margin-top:11px; flex-wrap:wrap; }
        .cp-step { flex:1 1 185px; background:#fff; border:1px solid #e1e9f2; border-radius:7px; padding:8px 12px; }
        .cp-step.cp-here { border-color:#78c2ad; box-shadow:0 0 0 2px rgba(120,194,173,0.18); }
        .cp-head { display:flex; align-items:center; gap:7px; margin-bottom:3px; flex-wrap:wrap; }
        .cp-badge { width:20px; height:20px; border-radius:50%; flex-shrink:0;
          display:inline-flex; align-items:center; justify-content:center;
          font-size:0.72rem; font-weight:700; color:#fff; }
        .cp-badge.cp-todo { background:#aab9c6; }
        .cp-badge.cp-done { background:#46a37e; }
        .cp-badge.cp-cur  { background:#d9534f; font-size:0.5rem; }
        .cp-title { font-weight:700; color:#2c5f4f; font-size:0.86rem; }
        .cp-tab { display:inline-block; background:#e8f5f0; color:#2c5f4f;
          padding:1px 7px; border-radius:10px; font-size:0.66rem; font-weight:600;
          font-family:'SFMono-Regular',Menlo,Consolas,monospace; white-space:nowrap; }
        .cp-why { font-size:0.76rem; color:#5f6b66; line-height:1.4; margin-top:2px; }
        .cp-arrow { display:flex; align-items:center; color:#9fbbd6; font-size:1.3rem; }
        @media (max-width:760px){ .cp-arrow{ display:none; } }
        .cr-task { display:flex; align-items:center; gap:8px; flex-wrap:wrap; margin-top:12px;
          background:#fff; border:1px solid #d6e6f2; border-radius:8px; padding:9px 13px; }
        .cr-task-lab { font-size:0.8rem; color:#2c5d80; font-weight:700; white-space:nowrap; }
        .cr-task-ar { color:#aaa; font-size:0.9rem; }
        .cr-chip { display:inline-flex; align-items:center; gap:5px; background:#e8f5f0;
          border:1.5px solid #78c2ad; color:#2a7a5a; border-radius:6px; padding:3px 8px;
          font-size:0.74rem; white-space:nowrap; }
        .cr-tag { font-size:0.66rem; border-radius:5px; padding:1px 6px; border:1px solid; }
        .cr-tag.m { background:#eef6f2; border-color:#bcdfd2; color:#2a7a5a; }
        .cr-tag.s { background:#fff3f4; border-color:#f3c7ca; color:#a85a5d; }
      ")),
      if (clustered) tagList(box_explore, box_known) else tagList(box_known, box_explore)
    )
  })

  # ---- column pickers ----
  # The token picker defaults to the Start page's token column, and the f0
  # picker to a normalised f0 column when there is one, otherwise to the
  # Start page's f0 column (D8). The other pickers keep their own guesses.
  # A picker shows its default until the user picks another column. That
  # pick then stays while it is still a column of the data, even when the
  # Start page's columns or the data change. A value that differs from the
  # default this tab last put in the picker is the user's own pick.
  cur_pickers <- c("curate_token_var", "curate_tone_var", "curate_speaker_var",
                   "curate_f0_var", "curate_item_var")
  picks <- new.env(parent = emptyenv())
  picks$offered <- list()
  picks$user    <- list()
  pick_col <- function(id, choices, default) {
    picks$offered[id] <- list(default)
    u <- picks$user[[id]]
    if (!is.null(u) && u %in% choices) u else default
  }
  for (id in cur_pickers) local({
    i <- id
    observeEvent(input[[i]], {
      v <- input[[i]]
      picks$user[i] <- list(if (identical(v, picks$offered[[i]])) NULL else v)
    })
  })
  # Another data source sets the tone picker afresh: the clustered data's
  # tone column is `cluster`. (Before the sidebar is drawn again.)
  picks$source <- NULL
  observe({
    src <- active_source()
    if (!is.null(picks$source) && !identical(src, picks$source))
      picks$user["curate_tone_var"] <- list(NULL)
    picks$source <- src
  }, priority = 10)

  # The default of each picker for data `d` (NULL before an upload).
  cur_defaults <- function(d) {
    vars <- if (!is.null(d)) names(d) else "No dataset available"
    tok  <- start_col(start_cols, "token")
    scr  <- start_col(start_cols, "f0")
    norm <- unlist(lapply(c("^f0_st$", "^f0_zscore$", "^f0_lz$", "^f0_norm"), grep,
                          x = vars, ignore.case = TRUE, value = TRUE))
    item <- lex_col()
    list(
      curate_token_var = if (!is.null(tok) && tok %in% vars) tok
                         else guess_var(vars, var_patterns$token, 1),
      curate_tone_var = if (identical(active_source(), "clustered") && "cluster" %in% vars)
                          "cluster" else guess_var(vars, var_patterns$tone, 5),
      curate_speaker_var = guess_var(vars, var_patterns$speaker, 4),
      curate_f0_var = if (length(norm)) norm[1]
                      else if (!is.null(scr) && scr %in% vars) scr
                      else guess_var(vars, var_patterns$f0, 2),
      curate_item_var = if (is.null(item)) "__none__" else item)
  }

  # The columns' names and types. The sidebar is drawn again only when these
  # change (or the data source), not when only the rows change (a box on the
  # Start page), so a change of rows keeps every setting. A reactiveVal
  # signals only a real change.
  cur_cols <- reactiveVal(NULL)
  observe({
    d <- dataset()
    cur_cols(if (is.null(d)) NULL else list(vars = names(d), types = sapply(d, class)))
  }, priority = 1)

  # When the Start page's token or f0 column changes, a picker the user has
  # not set follows it.
  if (is.function(start_cols)) {
    observeEvent(start_cols(), {
      d <- dataset()
      if (is.null(d)) return()
      def <- cur_defaults(d)
      for (id in c("curate_token_var", "curate_f0_var")) {
        cur <- input[[id]]
        u   <- picks$user[[id]]
        if (is.null(cur) || (!is.null(u) && u %in% names(d))) next
        picks$offered[id] <- list(def[[id]])
        if (!identical(cur, def[[id]])) updateSelectInput(session, id, selected = def[[id]])
      }
    }, ignoreInit = TRUE)
  }

  # Under the f0 picker: a note when the column is not the one the Start
  # page screens and still has rows without f0.
  output$curate_f0_note <- renderUI({
    screened_f0_note(dataset(), input$curate_f0_var, start_cols)
  })

  # ---- sidebar: setup + curate actions ----
  output$ui_curate <- renderUI({
    cols <- cur_cols()
    vars <- if (!is.null(cols)) cols$vars else c("No dataset available")
    data_types <- if (!is.null(cols)) cols$types else rep("NA", length(vars))
    var_types <- paste0(vars, " {", data_types, "}")
    def <- isolate(cur_defaults(dataset()))
    sel <- function(id, choices = vars) pick_col(id, choices, def[[id]])
    tone_default <- sel("curate_tone_var")
    tone_choices <- isolate({
      d <- dataset()
      if (!is.null(d) && tone_default %in% names(d))
        sort_tones(d[[tone_default]]) else NULL
    })
    src_choices <- c("Uploaded data" = "uploaded")
    if (!is.null(.nd())) src_choices <- c(src_choices, "Normalised data" = "normalised")
    if (!is.null(.cd())) src_choices <- c(src_choices, "Clustered data" = "clustered")
    sel_src <- active_source()
    if (!sel_src %in% src_choices) sel_src <- unname(src_choices[1])  # always valid
    tagList(
      wellPanel(
        h5("Dataset",
           tags$small(style = "color: #777; margin-left: 6px; font-weight: 400;", input$dataset_name)),
        if (length(src_choices) > 1)
          selectInput("curate_source", "Data source:", choices = src_choices,
                      selected = sel_src),
        if (identical(active_source(), "clustered"))
          tags$div(style = "font-size: 0.75rem; color: #2a7a5a; margin: -4px 0 8px 0;",
                   icon("circle-nodes"), " Verifying clustered data (tone variable set to ",
                   tags$code("cluster"), ")."),
        if (identical(active_source(), "normalised"))
          tags$div(style = "font-size: 0.75rem; color: #2a7a5a; margin: -4px 0 8px 0;",
                   icon("wave-square"), " Using your normalised dataset."),
        selectInput("curate_token_var", "Token ID variable:",
                    choices = stats::setNames(vars, var_types),
                    selected = sel("curate_token_var")),
        selectInput("curate_tone_var", "Tone category variable:",
                    choices = stats::setNames(vars, var_types),
                    selected = tone_default),
        selectInput("curate_speaker_var", "Speaker variable:",
                    choices = stats::setNames(vars, var_types),
                    selected = sel("curate_speaker_var")),
        selectInput("curate_f0_var", "f0 variable:",
                    choices = stats::setNames(vars, var_types),
                    selected = sel("curate_f0_var")),
        tags$div(style = "font-size: 0.72rem; color: #999; margin: -8px 0 10px 0;",
                 paste("Defaults to your normalised f0 (e.g. semitones, z-score or log z-score)",
                       "when available, otherwise to the f0 variable the Start page screens.")),
        uiOutput("curate_f0_note"),
        selectInput("curate_item_var", "Item / word variable (for facetting):",
                    choices = c("(none)" = "__none__", stats::setNames(vars, var_types)),
                    selected = sel("curate_item_var", c("__none__", vars))),
        tags$hr(),
        h5("Curate the selection"),
        uiOutput("curate_sel_count"),
        tags$div(style = "color:#888; font-size:0.78rem; margin:-2px 0 8px 0; line-height:1.45;",
                 "Relabel and exclude are independent: you can relabel a token and keep it, or exclude it (with or without relabelling)."),
        selectizeInput("curate_new_label", "Relabel to:", choices = tone_choices,
                       options = list(create = TRUE,
                                      placeholder = "existing tone or new label")),
        textInput("curate_note", "Reason / note (optional):", value = "",
                  placeholder = "e.g. literary form, sandhi form"),
        actionButton("curate_relabel_apply", "Relabel selected", icon = icon("tag"),
                     class = "btn-primary"),
        div(style = "margin-top: 6px;",
            actionButton("curate_exclude_apply", "Exclude selected", icon = icon("ban"))),
        tags$div(style = "color: #888; font-size: 0.75rem; margin-top: 3px;",
                 "Excluded tokens are dropped from the ", tags$strong("Curated data"),
                 " used in Model / Summarise (the original upload is untouched)."),
        div(style = "margin-top: 6px;",
            actionButton("curate_clear_apply", "Clear curation on selected",
                         icon = icon("rotate-left"))),
        div(style = "margin-top: 6px;",
            actionButton("curate_exclude_relabelled", "Exclude all relabelled",
                         icon = icon("ban"))),
        tags$div(style = "color: #888; font-size: 0.75rem; margin-top: 3px;",
                 "Shortcut: also exclude every token you have relabelled (e.g. to drop a separated variant from the analysis)."),
        tags$hr(),
        actionButton("curate_reset", "Reset all curation", class = "btn-outline-secondary"),
        tags$hr(),
        h5("Save & resume"),
        downloadButton("curate_dl_curated", "Curated CSV (analysis-ready)"),
        div(style = "margin-top: 4px;",
            downloadButton("curate_dl_annot", "Annotated CSV (all rows)")),
        tags$div(style = "color: #888; font-size: 0.72rem; margin-top: 4px;",
                 "Download the ", tags$strong("Annotated CSV"),
                 " to save your curation, then re-upload it below to continue later. ",
                 "All rows means the rows the Start page kept, excluded tokens included."),
        tags$div(style = "margin-top: 10px;",
          fileInput("curate_resume_file", "Resume from a saved Annotated CSV:",
                    accept = c(".csv", "text/csv"), width = "100%")),
        tags$div(style = "color: #888; font-size: 0.72rem; margin-top: -6px;",
                 "Load the same dataset first; matching tokens get their relabels, exclusions and notes back.")
      )
    )
  })

  # populate the relabel dropdown with existing tones (stable sidebar target,
  # re-fires once the tone variable resolves)
  observe({
    d <- dataset(); req(d); v <- cvar(); req(v$tone %in% names(d))
    updateSelectizeInput(session, "curate_new_label",
                         choices = sort_tones(d[[v$tone]]),
                         selected = character(0), server = FALSE)
  })

  output$curate_sel_count <- renderUI({
    n <- length(rv_selection())
    if (n == 0) tags$div(style = "color: #888; font-size: 0.82rem; margin-bottom: 6px;",
                         "No tokens selected yet (select on the plot).")
    else tags$div(style = "font-size: 0.85rem; margin-bottom: 6px; color: #2a7a5a;",
                  tags$strong(sprintf("Acting on %d selected token(s).", n)))
  })

  # ---- main panel: find -> select (plot) -> log ----
  # When no dataset is loaded the discovery area is empty; the "upload to begin"
  # prompt is shown by curate_empty_msg, placed below the resume illustration.
  output$curate_discovery <- renderUI({
    d <- dataset()
    if (is.null(d)) return(NULL)
    v <- cvar(); req(v$tone %in% names(d))
    # Tone order as in the other tabs (sort_tones()): yinping before yangping,
    # T2 before T10, and integer codes in numeric order, also once a relabel
    # has made the column text.
    tones <- sort_tones(d[[v$tone]])
    speakers <- if (v$speaker %in% names(d)) sort(unique(as.character(d[[v$speaker]]))) else character(0)
    facet_choices <- c("None" = "__none__",
                       "Speaker" = "__speaker__",
                       "Item / word" = "__item__")
    has_inspect <- length(flagged_tokens()) > 0

    tagList(
      tags$h4("Identify and select tokens to curate"),
      tags$div(style = "display: flex; gap: 10px; align-items: flex-end; flex-wrap: wrap; margin-bottom: 4px;",
        selectInput("curate_view_tone", "Tone:",
                    choices = c("All tones (compare)" = "__all__", stats::setNames(tones, tones)),
                    selected = tones[1], width = "155px"),
        selectInput("curate_view_speaker", "Speaker:",
                    choices = c("All speakers" = "__all__", stats::setNames(speakers, speakers)),
                    selected = "__all__", width = "150px"),
        selectInput("curate_facet_by", "Facet by:",
                    choices = facet_choices, selected = "__none__", width = "160px")
      ),
      # In the all-tones view each panel is already one tone, so a further
      # speaker/item facet would be a grid-of-grids. Rather than spell that out,
      # lock "Facet by" to (none) and grey it out whenever All tones is picked,
      # and re-enable it for a single-tone view.
      tags$script(HTML("
        (function(){
          function syncFacetLock(){
            var t = document.getElementById('curate_view_tone');
            var f = document.getElementById('curate_facet_by');
            if(!t || !f || !f.selectize) return;
            var tv = t.selectize ? t.selectize.getValue() : t.value;
            if(tv === '__all__'){
              if(f.selectize.getValue() !== '__none__') f.selectize.setValue('__none__', false);
              f.selectize.disable();
            } else {
              f.selectize.enable();
            }
          }
          if(!window.__curateFacetLock){
            window.__curateFacetLock = true;
            $(document).on('shiny:inputchanged', function(e){
              if(e.name === 'curate_view_tone') setTimeout(syncFacetLock, 0);
            });
          }
          setTimeout(syncFacetLock, 250);
        })();
      ")),
      tags$div(style = "display: flex; gap: 6px; align-items: center; flex-wrap: wrap; margin-bottom: 4px;",
        tags$span(style = "font-size: 0.95rem; font-weight: 700; color: #444;", "Select (current view):"),
        if (has_inspect)
          actionButton("curate_sel_flagged", "Flagged", class = "btn-sm", icon = icon("flag")),
        actionButton("curate_sel_all", "All", class = "btn-sm"),
        actionButton("curate_invert", "Invert", class = "btn-sm"),
        actionButton("curate_clear_selection", "Clear", class = "btn-sm btn-outline-secondary",
                     icon = icon("xmark"))
      ),
      uiOutput("curate_status_box"),
      if (has_inspect)
        tags$div(style = "background:#fff8e1; border-left:4px solid #e0a800; padding:7px 12px; border-radius:5px; font-size:0.8rem; color:#8a6d00; margin-bottom:8px; line-height:1.55;",
          tags$span(style = "color:#e0a800; margin-right:5px;", icon("lightbulb")),
          HTML(paste(
            "<strong>Amber</strong> marks tokens that <strong>Inspect</strong> flagged on any of its checks:",
            "an extreme maximum / minimum for the speaker, an unusual overall level for the same speaker and",
            "tone (<em>&ldquo;level too high / low&rdquo;</em>), or frame-level jump artefacts. Level flags",
            "are natural variant candidates; jump and extreme-value flags more often mean pitch-tracking",
            "errors, which you can repair in <strong>F0 Correction</strong>. When a token is beyond",
            "repair, select it here (the <strong>Flagged</strong> button grabs all flagged tokens in view)",
            "and exclude it. Flags are heuristic, so review them: a flagged token may have an atypical yet",
            "valid contour, and flags can miss patterns too."))),
      tags$p(style = "color: #888; font-size: 0.8rem; margin: 2px 0 6px 0;",
        "Drag a ", tags$strong("box"), " (or pick the ", tags$strong("lasso"),
        " in the plot toolbar) around a cluster, or ", tags$strong("click"),
        " a single line to toggle it (click it again to deselect); selections accumulate, then relabel or exclude on the left."),
      uiOutput("curate_plot_holder")
    )
  })

  # resolve the facet column from the "Facet by" selector + item-variable selector
  facet_col <- reactive({
    fct <- input$curate_facet_by; v <- cvar()
    if (identical(fct, "__speaker__")) v$speaker
    else if (identical(fct, "__item__")) {
      iv <- input$curate_item_var
      if (!is.null(iv) && iv != "__none__") iv else NULL
    } else NULL
  })

  output$curate_plot_holder <- renderUI({
    d <- dataset(); req(d); v <- cvar()
    h <- 520
    if (identical(input$curate_view_tone, "__all__")) {
      n <- length(unique(as.character(d[[v$tone]])))   # one panel per tone
      h <- max(440, ceiling(n / 3) * 250)
    } else {
      fc <- facet_col()
      if (!is.null(fc) && fc %in% names(d)) {
        keep <- as.character(d[[v$tone]]) == input$curate_view_tone
        spk <- input$curate_view_speaker
        if (!is.null(spk) && spk != "__all__" && v$speaker %in% names(d))
          keep <- keep & as.character(d[[v$speaker]]) == spk
        n <- length(unique(as.character(d[[fc]][keep])))
        h <- max(420, ceiling(n / 3) * 240)
      }
    }
    plotly::plotlyOutput("curate_plot", height = paste0(h, "px"))
  })

  output$curate_plot <- plotly::renderPlotly({
    d <- dataset(); req(d, input$curate_view_tone)
    v <- cvar(); req(all(c(v$tone, v$token, v$f0) %in% names(d)))
    all_tones <- identical(input$curate_view_tone, "__all__")
    sub <- if (all_tones) d
           else d[as.character(d[[v$tone]]) == input$curate_view_tone, , drop = FALSE]
    spk <- input$curate_view_speaker
    if (!is.null(spk) && spk != "__all__" && v$speaker %in% names(sub))
      sub <- sub[as.character(sub[[v$speaker]]) == spk, , drop = FALSE]
    req(nrow(sub) > 0)

    time_guess <- grep("^time|^t$|^timepoint|^measurement|^index", names(d), ignore.case = TRUE, value = TRUE)
    if (length(time_guess) == 0) {
      sub$.x <- stats::ave(seq_len(nrow(sub)), as.character(sub[[v$token]]), FUN = seq_along)
      xlab <- "sample index"
    } else { sub$.x <- sub[[time_guess[1]]]; xlab <- time_guess[1] }

    sub$.tok <- as.character(sub[[v$token]])
    # One line per voiced run, so a token's line breaks at the gaps that
    # voiced_run marks (where the Start page removed rows without f0, or the
    # time steps show a gap) instead of joining the samples on either side.
    # paste(), not interaction(), so a run that is NA stays a group of its own.
    # Selection, click and hover stay keyed by customdata (the token), never
    # by curveNumber: the traces can shift when a token's line splits.
    sub$.grp <- if ("voiced_run" %in% names(sub)) paste(sub$.tok, sub$voiced_run, sep = "\r")
                else sub$.tok
    flagged <- flagged_tokens(); selected <- rv_selection()
    sub$.status <- ifelse(sub$.tok %in% selected, "selected",
                   ifelse(sub$.tok %in% flagged, "flagged (Inspect)", "other"))
    sub$.status <- factor(sub$.status, levels = c("other", "flagged (Inspect)", "selected"))
    pal <- c("other" = "grey72", "flagged (Inspect)" = "#e0a800", "selected" = "#d9534f")

    # "All tones" panels in the order of the Tone menu (sort_tones()), not
    # the locale order facet_wrap() would give text labels.
    if (all_tones && tone_needs_levels(sub[[v$tone]]))
      sub[[v$tone]] <- factor(sub[[v$tone]], levels = sort_tones(sub[[v$tone]]))

    p <- ggplot2::ggplot(sub, ggplot2::aes(x = .data$.x, y = .data[[v$f0]],
                                           group = .data$.grp, customdata = .data$.tok,
                                           colour = .data$.status)) +
      ggplot2::geom_line(alpha = 0.7) +
      ggplot2::geom_point(size = 0.7, alpha = 0.45) +
      ggplot2::scale_colour_manual(values = pal, drop = FALSE, name = NULL) +
      ggplot2::labs(x = xlab, y = f0_axis_label(v$f0))

    faceted <- FALSE
    if (all_tones) {
      # one panel per tone so every cluster is visible at once; box/lasso-select
      # works in any panel exactly as for a single tone.
      p <- p + ggplot2::facet_wrap(ggplot2::vars(.data[[v$tone]]), scales = "free_y", ncol = 3)
      faceted <- TRUE
    } else {
      fc <- facet_col()
      if (!is.null(fc) && fc %in% names(sub)) {
        p <- p + ggplot2::facet_wrap(ggplot2::vars(.data[[fc]]), scales = "free_y", ncol = 3)
        faceted <- TRUE
      }
    }

    gg <- plotly::ggplotly(p, tooltip = "customdata")
    # A horizontal legend at the top sits exactly where facet-strip labels are
    # drawn, hiding the first row of panel headings. When faceted, drop the
    # legend below the plot so the strip row stays readable; keep it top-left
    # for the single (unfaceted) view where there is no strip to collide with.
    if (faceted) {
      gg <- plotly::layout(gg, dragmode = "select",
                           margin = list(b = 90),
                           legend = list(orientation = "h", x = 0.5, y = -0.12,
                                         xanchor = "center", yanchor = "top"))
    } else {
      gg <- plotly::layout(gg, dragmode = "select",
                           legend = list(orientation = "h", x = 0, y = 1.02,
                                         xanchor = "left", yanchor = "bottom"))
    }
    gg <- plotly::config(gg, displayModeBar = TRUE,
                         modeBarButtonsToAdd = list("select2d", "lasso2d"))
    gg$x$source <- "curate_plot"
    gg
  })

  observeEvent(plotly::event_data("plotly_selected", source = "curate_plot"), {
    ev <- plotly::event_data("plotly_selected", source = "curate_plot")
    if (is.null(ev) || is.null(ev$customdata)) return()
    rv_selection(union(rv_selection(), unique(as.character(ev$customdata))))
  }, ignoreNULL = TRUE)

  observeEvent(plotly::event_data("plotly_click", source = "curate_plot"), {
    ev <- plotly::event_data("plotly_click", source = "curate_plot")
    if (is.null(ev) || is.null(ev$customdata)) return()
    tk <- as.character(ev$customdata)[1]; cur <- rv_selection()
    rv_selection(if (tk %in% cur) setdiff(cur, tk) else union(cur, tk))
  }, ignoreNULL = TRUE)

  # tokens in the current view (tone + optional speaker filter)
  view_tokens <- reactive({
    d <- dataset(); req(d, input$curate_view_tone); v <- cvar()
    keep <- if (identical(input$curate_view_tone, "__all__")) rep(TRUE, nrow(d))
            else as.character(d[[v$tone]]) == input$curate_view_tone
    spk <- input$curate_view_speaker
    if (!is.null(spk) && spk != "__all__" && v$speaker %in% names(d))
      keep <- keep & as.character(d[[v$speaker]]) == spk
    unique(as.character(d[[v$token]][keep]))
  })

  # Select Inspect-flagged tokens (any check) within the current view
  observeEvent(input$curate_sel_flagged, {
    vt <- view_tokens(); add <- intersect(flagged_tokens(), vt)
    if (length(add) == 0) {
      showNotification("No Inspect-flagged tokens in this view.", type = "warning", duration = 4); return() }
    rv_selection(union(rv_selection(), add))
  })
  # Select all tokens in the current view
  observeEvent(input$curate_sel_all, { rv_selection(union(rv_selection(), view_tokens())) })
  # Invert selection within the current view (selections elsewhere kept)
  observeEvent(input$curate_invert, {
    vt <- view_tokens(); cur <- rv_selection()
    rv_selection(union(setdiff(cur, vt), setdiff(vt, cur)))
  })
  observeEvent(input$curate_clear_selection, { rv_selection(character(0)) })

  # combined status box: two compact chips — how many tokens are
  # Inspect-flagged (any check) in the current view, and the current selection
  # (replaces the two separate summary lines, which felt crowded stacked
  # around the amber note).
  output$curate_status_box <- renderUI({
    sel <- rv_selection()
    has_flags <- length(flagged_tokens()) > 0
    chips <- list()

    if (has_flags) {
      vt <- view_tokens(); fl <- intersect(flagged_tokens(), vt)
      spk <- input$curate_view_speaker
      tone_lab <- if (identical(input$curate_view_tone, "__all__")) "all tones"
                  else sprintf("tone %s", input$curate_view_tone)
      where <- if (!is.null(spk) && spk != "__all__")
                 sprintf("%s &middot; %s", tone_lab, spk)
               else sprintf("%s &middot; all speakers", tone_lab)
      chips[[length(chips) + 1]] <- tags$div(
        style = "flex:0 0 auto; min-width:150px; border:1px solid #f0e3b8; background:#fffaf0; border-left:4px solid #e0a800; border-radius:6px; padding:5px 12px;",
        tags$div(style = "font-size:0.68rem; text-transform:uppercase; letter-spacing:0.04em; color:#a07c00;",
                 HTML("&#9873; Flagged in view")),
        tags$div(style = "font-size:1.05rem; color:#8a6d00; line-height:1.3;",
                 HTML(sprintf("<strong>%d</strong> <span style='color:#bda653;'>of %d</span>",
                              length(fl), length(vt)))),
        tags$div(style = "font-size:0.7rem; color:#bda653;", HTML(where)))
    }

    sel_preview <- ""
    if (length(sel) > 0) {
      sel_preview <- paste(utils::head(sel, 8), collapse = ", ")
      if (length(sel) > 8) sel_preview <- paste0(sel_preview, ", \u2026")
    }
    sel_border <- if (length(sel) > 0) "#d9534f" else "#cfcfcf"
    sel_bg     <- if (length(sel) > 0) "#fdf3f2" else "#f7f7f7"
    chips[[length(chips) + 1]] <- tags$div(
      style = sprintf("flex:1 1 240px; min-width:200px; border:1px solid #eee; background:%s; border-left:4px solid %s; border-radius:6px; padding:5px 12px; overflow:hidden;",
                      sel_bg, sel_border),
      tags$div(style = "font-size:0.68rem; text-transform:uppercase; letter-spacing:0.04em; color:#b3433f;",
               HTML("&#9679; Selected")),
      tags$div(style = "font-size:1.05rem; color:#c0392b; line-height:1.3;",
               if (length(sel) > 0) HTML(sprintf("<strong>%d</strong> token(s)", length(sel)))
               else tags$span(style = "color:#999; font-weight:400; font-size:0.85rem;",
                              "none yet (select on the plot)")),
      if (length(sel) > 0)
        tags$div(style = "font-size:0.72rem; color:#999; white-space:nowrap; overflow:hidden; text-overflow:ellipsis;",
                 sel_preview))

    tags$div(style = "display:flex; gap:10px; flex-wrap:wrap; align-items:stretch; margin:4px 0 8px 0;",
             chips)
  })

  # ---- apply actions (on the current selection) ----
  observeEvent(input$curate_relabel_apply, {
    toks <- rv_selection(); lab <- input$curate_new_label; reason <- input$curate_note %||% ""
    if (length(toks) == 0) { showNotification("Select one or more tokens first.", type = "warning", duration = 4); return() }
    if (is.null(lab) || !nzchar(lab)) { showNotification("Choose or type a label to relabel to.", type = "warning", duration = 4); return() }
    rel <- rv_relabel(); rel[toks] <- lab; rv_relabel(rel)
    if (nzchar(reason)) { nt <- rv_note(); nt[toks] <- reason; rv_note(nt) }
    log_curate("relabel", toks, to = lab, note = reason)
    showNotification(sprintf("Relabelled %d token(s) to \"%s\". They stay in the Curated data unless you also exclude them.", length(toks), lab),
                     type = "message", duration = 5)
  })
  observeEvent(input$curate_exclude_apply, {
    toks <- rv_selection(); reason <- input$curate_note %||% ""
    if (length(toks) == 0) { showNotification("Select one or more tokens first.", type = "warning", duration = 4); return() }
    rv_exclude(union(rv_exclude(), toks))
    if (nzchar(reason)) { nt <- rv_note(); nt[toks] <- reason; rv_note(nt) }
    log_curate("exclude", toks, note = reason)
    showNotification(sprintf("Excluded %d token(s) from the Curated data (the original upload is untouched).", length(toks)),
                     type = "message", duration = 5)
  })
  observeEvent(input$curate_clear_apply, {
    toks <- rv_selection(); if (length(toks) == 0) return()
    rel <- rv_relabel(); rel <- rel[setdiff(names(rel), toks)]; rv_relabel(rel)
    nt <- rv_note(); nt <- nt[setdiff(names(nt), toks)]; rv_note(nt)
    rv_exclude(setdiff(rv_exclude(), toks)); log_curate("clear", toks)
    showNotification(sprintf("Cleared curation on %d token(s).", length(toks)), type = "message", duration = 3)
  })
  observeEvent(input$curate_exclude_relabelled, {
    toks <- names(rv_relabel())
    if (length(toks) == 0) {
      showNotification("No relabelled tokens to exclude yet.", type = "warning", duration = 4); return() }
    rv_exclude(union(rv_exclude(), toks))
    log_curate("exclude (all relabelled)", toks)
    showNotification(sprintf("Excluded all %d relabelled token(s).", length(toks)),
                     type = "message", duration = 3)
  })
  reset_curation <- function() {
    rv_relabel(stats::setNames(character(0), character(0)))
    rv_exclude(character(0)); rv_note(stats::setNames(character(0), character(0)))
    rv_selection(character(0)); rv_log(rv_log()[0, , drop = FALSE])
  }
  observeEvent(input$curate_reset, {
    reset_curation()
    showNotification("All curation reset.", type = "message", duration = 3)
  })
  # A new upload starts a new curation: relabels and exclusions are keyed by
  # token, so carrying them over would re-apply them to a re-uploaded file
  # (e.g. a curated CSV) and overwrite its <tone>_original column.
  # A change of rows on the Start page (data_version) keeps them: the tokens
  # are the same, so the relabels and exclusions still apply.
  observeEvent(input$uploadfile, reset_curation(), ignoreInit = TRUE)

  # ---- publish analysis-ready curated data (keeps curate_note) ----
  observe({
    d <- dataset(); rel <- rv_relabel(); exc <- rv_exclude()
    if (is.null(d) || (length(rel) == 0 && length(exc) == 0)) { curated_data(NULL); return() }
    v <- isolate(cvar()); req(v$token %in% names(d), v$tone %in% names(d))
    full <- apply_relabels(d, token = v$token, tone = v$tone,
                           relabel = rel, exclude = exc, note = rv_note())
    ar <- full[!full$excluded, , drop = FALSE]
    ar[[paste0(v$tone, "_original")]] <- ar[[v$tone]]
    ar[[v$tone]] <- ar$tone_relabelled
    ar$tone_relabelled <- NULL; ar$excluded <- NULL
    # The variables used here, so Normalise can weight by the curated tone
    # labels (e.g. `cluster`) when it normalises this data again.
    attr(ar, "curate_vars") <- list(token = v$token, tone = v$tone, speaker = v$speaker)
    curated_data(ar)
  })

  # ---- per-token curation state ----------------------------------------
  # Relabel and exclude are independent: a token can be relabelled to "4" AND
  # marked excluded. So the log shows one row per curated token with both a
  # "relabelled to" value and an "excluded" boolean, and a combined action.
  # The date is the most recent action for that token (from rv_log).
  curation_state_df <- reactive({
    d <- dataset(); rel <- rv_relabel(); exc <- rv_exclude(); nt <- rv_note()
    toks <- unique(c(names(rel), exc, names(nt)))
    empty <- data.frame(date = character(0), token = character(0), speaker = character(0),
                        `original tone` = character(0), action = character(0),
                        `relabelled to` = character(0), excluded = logical(0),
                        note = character(0), check.names = FALSE, stringsAsFactors = FALSE)
    if (is.null(d) || length(toks) == 0) return(empty)
    v <- cvar(); req(v$token %in% names(d))
    key <- as.character(d[[v$token]])
    look <- function(col, tk) {
      if (!(col %in% names(d))) return(NA_character_)
      i <- match(tk, key); if (is.na(i)) NA_character_ else as.character(d[[col]][i]) }
    lg <- rv_log()
    date_of <- function(tk) {
      if (nrow(lg) == 0) return("")
      r <- which(lg$token == tk); if (length(r)) lg$date[max(r)] else "" }
    relabelled <- toks %in% names(rel)
    excluded   <- toks %in% exc
    act <- ifelse(relabelled & excluded, "relabel + exclude",
            ifelse(relabelled, "relabel", ifelse(excluded, "exclude", "note")))
    out <- data.frame(
      date          = vapply(toks, date_of, character(1)),
      token         = toks,
      speaker       = vapply(toks, function(tk) look(v$speaker, tk), character(1)),
      `original tone` = vapply(toks, function(tk) look(v$tone, tk), character(1)),
      action        = act,
      `relabelled to` = ifelse(relabelled, unname(rel[toks]), ""),
      excluded      = excluded,
      note          = ifelse(toks %in% names(nt), unname(nt[toks]), ""),
      check.names = FALSE, stringsAsFactors = FALSE)
    out[order(out$date, decreasing = TRUE), , drop = FALSE]
  })

  # ---- curation log (yellow summary right under the heading) ----
  output$curate_log_block <- renderUI({
    tagList(
      tags$h4(style = "margin-top: 18px;", "Curation log"),
      uiOutput("curate_summary"),
      tags$div(style = "display: flex; align-items: center; gap: 12px; margin-bottom: 6px;",
        downloadButton("curate_log_download", "Download curation log (CSV)", icon = icon("download")),
        tags$span(style = "color: #888; font-size: 0.8rem; font-style: italic;",
                  "One row per token you have relabelled or excluded (the two are independent). Use Reset all curation to clear.")),
      DT::dataTableOutput("curate_log_table")
    )
  })

  output$curate_summary <- renderUI({
    d <- dataset(); if (is.null(d)) return(NULL)
    rel <- rv_relabel(); exc <- rv_exclude(); v <- cvar()
    req(isTRUE(v$token %in% names(d)))   # menus not drawn yet on first visit
    n_tok <- length(unique(as.character(d[[v$token]])))
    tags$div(style = "background-color: #fff8e1; border-left: 4px solid #ffc107; padding: 8px 14px; margin-bottom: 10px; border-radius: 4px; font-size: 0.88rem;",
      tags$strong("Curation so far: "),
      sprintf("%d token(s) relabelled, %d excluded, of %d total.",
              length(rel), length(exc), n_tok))
  })

  output$curate_log_table <- DT::renderDataTable({
    df_show <- curation_state_df()
    DT::datatable(df_show, rownames = FALSE,
      options = list(pageLength = 10, dom = "tip", scrollX = TRUE,
                     language = list(emptyTable = "No curation yet."),
                     columnDefs = list(list(className = "dt-center", targets = c(0, 4, 6)))))
  })

  output$curate_log_download <- downloadHandler(
    filename = function() sprintf("curation_log_%s.csv", format(Sys.time(), "%Y%m%d_%H%M%S")),
    content = function(file) {
      df <- curation_state_df()
      if (nrow(df) == 0) { writeLines("# Shinytone: no curation yet.", file)
        showNotification("No curation yet.", type = "warning", duration = 4); return() }
      utils::write.csv(df, file, row.names = FALSE)
    }
  )

  # ---- dataset downloads ----
  output$curate_dl_annot <- downloadHandler(
    filename = function() paste0(input$dataset_name %||% "data", "_annotated.csv"),
    content = function(file) {
      d <- dataset(); req(d); v <- cvar()
      utils::write.csv(apply_relabels(d, token = v$token, tone = v$tone,
                                      relabel = rv_relabel(), exclude = rv_exclude(),
                                      note = rv_note()),
                       file, row.names = FALSE)
    }
  )
  output$curate_dl_curated <- downloadHandler(
    filename = function() paste0(input$dataset_name %||% "data", "_curated.csv"),
    content = function(file) {
      cd <- curated_data(); if (is.null(cd)) { d <- dataset(); req(d); cd <- d }
      utils::write.csv(cd, file, row.names = FALSE)
    }
  )

  # ---- resume: restore curation state from a previously-saved Annotated CSV ----
  # The Annotated CSV carries the original tone plus tone_relabelled / excluded /
  # curate_note, so it is a complete save file. We re-derive rv_relabel /
  # rv_exclude / rv_note (token-level), rebuild the log, and let the publish
  # observe() above regenerate curated_data(). Robust to long-format rows,
  # numeric-vs-character tone, partial columns, and token mismatches.
  observeEvent(input$curate_resume_file, {
    fi <- input$curate_resume_file; req(fi)
    d <- dataset()
    if (is.null(d)) {
      showNotification("Load a dataset in the Start tab first, then resume.",
                       type = "error", duration = 6); return() }
    v <- cvar()
    if (!(v$token %in% names(d)) || !(v$tone %in% names(d))) {
      showNotification("Set the Token and Tone variables first, then resume.",
                       type = "error", duration = 6); return() }

    # Read the same way the dataset was read in Start (so token strings match).
    df <- tryCatch(read_csv_utf8(fi$datapath, stringsAsFactors = FALSE, name = fi$name),
                   error = function(e) {
                     showNotification(conditionMessage(e), type = "error", duration = 10); NULL })
    if (is.null(df)) return()
    if (!nrow(df)) {
      showNotification("That CSV has no rows.", type = "error", duration = 6); return() }
    note <- attr(df, "encoding_note")
    if (!is.null(note)) showNotification(note, type = "warning", duration = 10)

    # Reject the *Curated* CSV (tone already overwritten; original moved aside).
    if (paste0(v$tone, "_original") %in% names(df)) {
      showNotification(sprintf("That looks like the Curated CSV (it has %s_original). Upload the Annotated CSV instead.", v$tone),
                       type = "error", duration = 10); return() }

    tcol <- if (v$token %in% names(df)) v$token else guess_var(names(df), var_patterns$token, 1)
    if (is.null(tcol) || !(tcol %in% names(df))) {
      showNotification("No token column found in that CSV - cannot resume.",
                       type = "error", duration = 8); return() }

    has_rel  <- "tone_relabelled" %in% names(df)
    has_exc  <- "excluded"        %in% names(df)
    has_note <- "curate_note"     %in% names(df)
    if (!has_rel && !has_exc && !has_note) {
      showNotification("This CSV has no curation columns (tone_relabelled / excluded / curate_note) - nothing to resume.",
                       type = "error", duration = 10); return() }

    skipped <- character(0)
    df[[tcol]] <- trimws(as.character(df[[tcol]]))
    dd <- df[!duplicated(df[[tcol]]), , drop = FALSE]   # one annotation per token

    cur_key <- trimws(as.character(d[[v$token]]))
    in_data <- dd[[tcol]] %in% cur_key
    n_up <- nrow(dd); n_match <- sum(in_data)
    if (n_match == 0) {
      showNotification(sprintf("None of the %d tokens in that CSV match the current dataset. Did you load the same dataset and pick the same Token variable?", n_up),
                       type = "error", duration = 12); return() }
    dd <- dd[in_data, , drop = FALSE]; tok <- dd[[tcol]]

    # relabel: tone_relabelled differs from the ORIGINAL tone (compare as character)
    rel <- stats::setNames(character(0), character(0))
    if (has_rel) {
      newlab <- trimws(as.character(dd$tone_relabelled))
      orig <- if (v$tone %in% names(dd)) trimws(as.character(dd[[v$tone]])) else {
        skipped <- c(skipped, "no original tone column, so every tone_relabelled was treated as a relabel")
        rep(NA_character_, length(newlab)) }
      is_rel <- !is.na(newlab) & nzchar(newlab) & (is.na(orig) | newlab != orig)
      rel <- stats::setNames(newlab[is_rel], tok[is_rel])
    } else skipped <- c(skipped, "no tone_relabelled column (relabels skipped)")

    # exclude: truthy excluded
    exc <- character(0)
    if (has_exc) {
      ex <- dd$excluded
      ex_lgl <- if (is.logical(ex)) ex else as.logical(trimws(as.character(ex)))
      exc <- tok[ex_lgl %in% TRUE]
    } else skipped <- c(skipped, "no excluded column (exclusions skipped)")

    # notes: non-empty, non-"NA"
    nt <- stats::setNames(character(0), character(0))
    if (has_note) {
      raw <- trimws(as.character(dd$curate_note))
      keep <- !is.na(raw) & nzchar(raw) & raw != "NA"
      nt <- stats::setNames(raw[keep], tok[keep])
    } else skipped <- c(skipped, "no curate_note column (notes skipped)")

    # set all three in one flush so the publish observe regenerates once
    rv_relabel(rel); rv_exclude(exc); rv_note(nt)

    # rebuild a synthetic log (the CSV has no per-action history / timestamps)
    rv_log(rv_log()[0, , drop = FALSE])
    if (length(rel))
      log_curate("relabel (restored)", names(rel), to = unname(rel),
                 note = ifelse(names(rel) %in% names(nt), nt[names(rel)], ""))
    only_exc <- setdiff(exc, names(rel))
    if (length(only_exc))
      log_curate("exclude (restored)", only_exc,
                 note = ifelse(only_exc %in% names(nt), nt[only_exc], ""))

    msg <- sprintf("Restored %d relabel(s), %d exclusion(s), %d note(s); %d of %d tokens matched.",
                   length(rel), length(exc), length(nt), n_match, n_up)
    if (length(skipped)) msg <- paste0(msg, " Note: ", paste(skipped, collapse = "; "), ".")
    showNotification(msg, type = if (length(skipped)) "warning" else "message", duration = 10)
  }, ignoreInit = TRUE)

  # ---- "continue across sessions" illustration (main panel, collapsed) ----
  output$curate_resume_help <- renderUI({
    tagList(
      tags$style(HTML("
        details.curate-resume { background:#f3f8fc; border:1px solid #cfe2f1; border-radius:8px;
          padding:7px 14px 10px 14px; margin:0 0 12px 0; }
        .curate-resume > summary { cursor:pointer; font-weight:700; color:#2c5d80;
          font-size:0.9rem; list-style:none; padding:1px 0; }
        .curate-resume > summary::-webkit-details-marker { display:none; }
        .curate-resume > summary::before { content:'\\25B8'; color:#5b9bd5;
          display:inline-block; margin-right:8px; transition:transform .15s ease; }
        .curate-resume[open] > summary::before { transform:rotate(90deg); }
        .curate-resume .cr-hint { color:#7aa6cc; font-weight:400; font-size:0.8rem; margin-left:4px; }
        .curate-resume[open] .cr-hint { display:none; }
        .curate-resume p { color:#3f5a72; font-size:0.84rem; margin:10px 0 0 0; }
        .cr-flow { display:flex; align-items:stretch; gap:10px; margin-top:12px; flex-wrap:wrap; }
        .cr-card { flex:1 1 240px; background:#fff; border:1px solid #d6e6f2; border-radius:8px; padding:10px 14px; }
        .cr-card-title { color:#2c5d80; font-weight:700; font-size:0.88rem;
          display:flex; align-items:center; gap:7px; margin-bottom:6px; }
        .cr-steps { list-style:none; padding-left:0; margin:0; counter-reset:cstep; }
        .cr-steps > li { counter-increment:cstep; position:relative; padding-left:28px;
          margin-bottom:8px; font-size:0.82rem; color:#4a5b67; line-height:1.45; }
        .cr-steps > li::before { content:counter(cstep); position:absolute; left:0; top:0;
          width:20px; height:20px; background:#5b9bd5; color:#fff; border-radius:50%;
          text-align:center; font-size:0.72rem; font-weight:700; line-height:20px; }
        .cr-arrow { display:flex; flex-direction:column; align-items:center; justify-content:center;
          min-width:120px; padding:6px 0; }
        .cr-arrow-svg { font-size:1.7rem; color:#5b9bd5; line-height:1; margin-bottom:6px; }
        .cr-file { background:#eef5fb; border:1px solid #9cc4e4; border-radius:6px; padding:3px 9px;
          font-size:0.74rem; color:#22506e; font-family:'SFMono-Regular',Menlo,Consolas,monospace; white-space:nowrap; }
        .cr-file-note { font-size:0.7rem; color:#8aa0b2; margin-top:5px; text-align:center; max-width:150px; }
        .cr-chip { display:inline-block; background:#e6f0f8; color:#22506e; padding:1px 8px;
          border-radius:10px; font-size:0.72rem; font-weight:600;
          font-family:'SFMono-Regular',Menlo,Consolas,monospace; white-space:nowrap; }
        .cr-btn { display:inline-block; background:#fff; border:1px solid #c2d4e2; color:#22506e;
          padding:1px 7px; border-radius:4px; font-size:0.74rem; font-weight:600; white-space:nowrap; }
        @media (max-width:760px){ .cr-arrow{ min-width:auto; flex-direction:row; gap:10px; } .cr-arrow-svg{ margin:0; } }
      ")),
      tags$details(class = "curate-resume",
        tags$summary(icon("rotate"), " Curating a big dataset? Continue across sessions ",
                     tags$span(class = "cr-hint", "(click to expand)")),
        tags$p(tags$strong("Curation lives in this browser session only."),
          " Before you close the app, download the ",
          tags$span(class = "cr-btn", icon("download"), " Annotated CSV (all rows)"),
          " from the sidebar. That file is your save file: re-upload it under ",
          tags$span(class = "cr-chip", "Save & resume"),
          " next time and your relabels, exclusions and notes come back. It holds every row ",
          "the Start page kept (so not the rows without f0 it removed), with the excluded ",
          "tokens marked rather than left out."),
        tags$div(class = "cr-flow",
          tags$div(class = "cr-card",
            tags$div(class = "cr-card-title", icon("pen-to-square"), " Session 1: curate + save"),
            tags$ol(class = "cr-steps",
              tags$li("In the ", tags$span(class = "cr-chip", "Curate"),
                      " tab, relabel tone categories and mark tokens to exclude."),
              tags$li("Click ", tags$span(class = "cr-btn", icon("download"), " Annotated CSV (all rows)"),
                      " and keep the ", tags$code("<data>_annotated.csv"), " file somewhere safe."),
              tags$li("Close the app whenever."))),
          tags$div(class = "cr-arrow",
            tags$div(class = "cr-arrow-svg", HTML("&#10142;")),
            tags$div(class = "cr-file", icon("file-csv"), " annotated.csv"),
            tags$div(class = "cr-file-note", HTML("carries <code>tone_relabelled</code> + <code>excluded</code> + <code>curate_note</code>"))),
          tags$div(class = "cr-card",
            tags$div(class = "cr-card-title", icon("play"), " Session 2: resume"),
            tags$ol(class = "cr-steps",
              tags$li("In the ", tags$span(class = "cr-chip", "Start"),
                      " tab, re-load the ", tags$strong("same dataset"), " you curated."),
              tags$li("Under the ", tags$span(class = "cr-chip", "Save & resume"),
                      " section, upload the ", tags$code("_annotated.csv"), " file you saved."),
              tags$li("A message confirms what was restored and your curation log comes back, so you keep going where you left off.")))))
    )
  })

  # "Upload to begin" prompt, shown below the resume illustration when there is
  # no dataset yet (the discovery area itself stays empty until data loads).
  output$curate_empty_msg <- renderUI({
    if (!is.null(dataset())) return(NULL)
    tags$div(style = "color: #888; font-style: italic; margin: 10px 0;",
             "Upload a dataset in the Start tab to begin curating.")
  })
}
