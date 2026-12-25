visualise_ui <- function(input, output, session, dataset, normalised_data, curated_norm_data = NULL,
                         start_cols = NULL, data_version = NULL, start_settings = NULL) {

  # Tone colour palette: a 12-colour qualitative set matched to the app's minty
  # theme. It leads with the brand pine-green (#3B8A6E) and coral accent
  # (#E07A5F) so a typical small tone inventory reads as on-brand, then fans
  # across the hue wheel at a coordinated medium saturation (greens never
  # adjacent). Every colour is saturated enough to read as points and thin lines
  # on the white plot background, replacing brewer "Set3", whose pastel colours
  # (e.g. the near-white #FFFFB3 yellow) vanished on white. Up to 12 tones
  # shown, each gets one of these; past 12, vis_colour_plan() below gives
  # shades or a gradient.
  vis_tone_palette <- c("#3B8A6E", "#E07A5F", "#4F86B3", "#E0A458",
                        "#8E6CA8", "#2FA89B", "#CB5E84", "#B5654A",
                        "#7E9B3E", "#5566A0", "#A88B2D", "#6E7177")

  # --- By-first-tone plot ---
  # Tones of words of two or more syllables (tone_combos(), global.R): the
  # labels of the Tone variable split into the tones before the last
  # syllable (one panel each) and the last syllable's tone (its colour, the
  # same in every panel). NULL when they do not split, and the radio then
  # leaves the choice out. Normalise's word-tone labels (T1T4_1) split by
  # their word tone.
  # Whether the Tone variable holds Normalise's word tones
  # (word_tone_labels(), global.R): worked out once per Tone variable and
  # data, for the split, the menu, the warning and the R code.
  vis_word_now <- reactive({
    d <- vis_dataset(); tv <- input$tone_var
    !is.null(d) && !is.null(tv) && tv %in% names(d) && word_tone_labels(d, tv)
  })
  vis_combo_now <- reactive({
    d <- vis_dataset(); tv <- input$tone_var
    if (is.null(d) || is.null(tv) || !tv %in% names(d)) return(NULL)
    # Numbers never split (tone_combos()), and a column of very many values,
    # such as an id, holds no word tones: skip the scan of its values
    x <- d[[tv]]
    if (is.numeric(x) || length(unique(x)) > 5000) return(NULL)
    tone_combos(x, word = vis_word_now())
  })

  # --- Tones in the plot ---
  # A menu of the Tone variable's labels (tone_pick_menu(), global.R). Empty,
  # as at first: every tone, as before. With picks, only those, as many as
  # wanted, in every layout. With Normalise's word tones (T1T4_1), it lists
  # the word tones, and a pick shows each of its syllables. Up to the 12
  # colours of vis_tone_palette, in the labels shown (syllables, blank
  # labels too), each has a colour of its own: while all the tones fit the
  # palette, the colour of its place among all, so hiding a tone does not
  # recolour the rest; with more, the tones shown take the palette in
  # order. Past 12, vis_colour_plan() below colours them.
  vis_tone_cap <- length(vis_tone_palette)
  # The labels of a tone column `x` in the plot's order: a factor's levels
  # that occur, else sort_tones(), as the plot's factor has them. NULL, and
  # no menu, for numbers that are not whole (a continuous column picked as
  # Tone) or more than 500 labels, which would weigh down the page. The
  # count comes first, so that a column of many values is not sorted.
  vis_levels_of <- function(x) {
    if (is.null(x)) return(NULL)
    if (is.numeric(x) && any(is.finite(x) & x != round(x))) return(NULL)
    u <- unique(x)
    if (sum(!is.na(u)) > 500) return(NULL)
    as.character(if (is.factor(x)) levels(x)[levels(x) %in% as.character(u)] else sort_tones(u))
  }
  vis_tone_levels <- function(d, tv) {
    if (is.null(d) || is.null(tv) || !tv %in% names(d)) return(NULL)
    vis_levels_of(d[[tv]])
  }
  # Those of the Tone variable, once per Tone variable and data
  vis_tone_levels_now <- reactive(vis_tone_levels(vis_dataset(), input$tone_var))
  # Whether the Tone variable holds tone labels that Compare by, which
  # draws a panel per tone, can take: neither numbers that look continuous
  # (more than 12 values, as the box above the plot says) nor more than
  # 500 labels, too many for a panel each.
  vis_tone_is_cat <- reactive({
    lv <- vis_tone_levels_now()
    !is.null(lv) && !(is.numeric(vis_dataset()[[input$tone_var]]) && sum(!is.na(lv)) > 12)
  })
  # The menu's choices: the labels other than blank ones, which name no tone
  # (a TextGrid's empty interval). NULL while no menu is drawn: as for
  # tone_pick_menu(), fewer than two choices. Worked out once per Tone
  # variable and data, for the menu, the plot and the warning.
  vis_tone_choices_now <- reactive({
    lv <- vis_tone_levels_now()
    if (is.null(lv)) return(NULL)
    lv <- lv[nzchar(trimws(lv))]
    if (length(unique(pred_tone_keys(lv, vis_word_now()))) < 2) NULL else lv
  })
  # What the plot shows (pred_tone_view(), global.R): `shown`, the labels
  # kept, and `pos`, each one's colour in vis_tone_palette, or NULL for no
  # pick (every tone). Picks count only while the menu is drawn, so a pick
  # left from another Tone variable cannot hide rows unseen. No cap. The
  # colours are those of the plot without picks: the place of each tone
  # among the labels its rows keep (after the alignment, blank labels too),
  # while those fit the palette. Past 12 labels shown, `pos` is not read.
  vis_tone_view <- reactive({
    lv <- vis_tone_choices_now()
    if (is.null(lv)) return(list(shown = NULL, pos = NULL))
    v <- pred_tone_view(lv, input$vis_tones, vis_word_now(), cap = Inf)
    if (is.null(v$pos)) return(v)
    va <- vis_aligned()
    x  <- vis_dataset()[[input$tone_var]]
    drawn <- vis_levels_of(if (!is.null(va) && !is.null(va$x)) x[is.finite(va$x)] else x)
    v$pos <- if (length(drawn) <= vis_tone_cap) match(v$shown, drawn) else seq_along(v$shown)
    v
  })
  # The colours of the tones picked, by name. A tone picked with no rows
  # left on the axis has no place, and no colour.
  vis_view_cols <- function(view) {
    ok <- !is.na(view$pos)
    stats::setNames(vis_tone_palette[view$pos[ok]], view$shown[ok])
  }
  # The number of tones the plot shows, the picks or else every value
  vis_n_tones <- function(d, tv) {
    v <- vis_tone_view()
    if (!is.null(v$pos)) length(v$shown) else length(unique(d[[tv]]))
  }

  # --- More tones than colours ---
  # How the plot colours its tones (`kind`). Up to 12 labels shown (blank
  # ones and NA too, as before), one colour each: "palette" (no picks) or
  # "picked" (vis_view_cols()). Past 12, it colours keys: with Normalise's
  # word tones, each word tone, whose syllables share its colour; else each
  # label. Blank labels have no key and are drawn light grey. Keys that fit
  # the palette take it in their order ("keys"). Word tones that split
  # (vis_combo_now()) take a shade of their last syllable's colour, dark
  # to light by the tones before it ("shades", combo_shade_cols(),
  # global.R), while there are at most 6 such first tones. Other keys take
  # a gradient in their order ("gradient", tone_gradient_cols()). "one",
  # one colour as before, for a number column (it looks continuous) and
  # past 40 keys, where the legend would crowd the plot. `cols`: the
  # colours, named by key; `n`: the labels shown; `n_keys`; `word`: keys
  # are word tones; `picked`.
  # Before those, word tones whose rows each have a place in the word
  # (vis_syl_info()) colour each syllable by its own tone, darker in the
  # first syllable ("syllables"), so that a syllable's colour says what is
  # drawn there. Shades with every first tone at every last tone lay their
  # legend out as a table (`grid`, its columns): a column per last tone, a
  # row per first tone.
  # With picks: while the plot of every tone gives each key a colour of its
  # own ("keys", "syllables"), the keys picked keep it. Else up to 12
  # labels picked take the palette ("picked"), and more are coloured as
  # above, the codes of a number column as labels.
  vis_key_cap <- 40
  # --- Each syllable in its own tone's colour ---
  # Word tones that split (vis_combo_now()) and whose rows drawn each have
  # a place in the word: Normalise's word tones, the place in the label
  # (T1T4_2), or word tones aligned by a set whose parts are the words'
  # syllables, the place in <set>_i. Each row's key names its
  # syllable's tone and place ("T4, syllable 2", combo_syllable_tone() and
  # syllable_tone_cols(), global.R). NULL where a labelled row drawn has no
  # such place, or past the colours of combo_tone_colours. `of`: the key of
  # each label, or with `by` (the <set>_i column) of each "label place";
  # `pairs`, the labels and places drawn; `cols`, the colours of their
  # keys; `unit`, the part's name; `n_place`, the syllables of a word.
  # The parts must be the words' syllables: not a set named for a larger
  # unit (a word, a phrase), each token one word tone, and some token with
  # a part at each of its syllables. So a word tier, whose parts are words,
  # or Normalise's labels of one, is not read as syllables.
  vis_syl_info <- reactive({
    combos <- vis_combo_now(); d <- vis_dataset(); tv <- input$tone_var
    if (is.null(combos) || is.null(d)) return(NULL)
    lab <- as.character(d[[tv]])
    va  <- vis_aligned()
    tok <- if (!is.null(va)) va$tok else vis_join_col(d)
    if (is.null(tok) || !tok %in% names(d)) return(NULL)
    k   <- match(lab, combos$tone)
    if (any(!is.na(combos$place))) {
      by <- NULL; pl <- combos$place[k]
      set <- if (grepl(".+_tone$", tv)) sub("_tone$", "", tv) else "syllable"
    } else {
      if (is.null(va) || !va$ic %in% names(d) || !is.numeric(d[[va$ic]])) return(NULL)
      by <- va$ic; pl <- d[[by]]; set <- va$set
    }
    if (tolower(set) %in% c("word", "words", "phrase", "utterance", "foot", "sentence", "ip", "ap"))
      return(NULL)
    unit <- set_unit_word(set)
    ok <- !is.na(k) & (if (!is.null(va) && !is.null(va$x)) is.finite(va$x) else TRUE)
    n  <- attr(combos, "n_syl")
    if (!any(ok) || anyNA(pl[ok]) || any(pl[ok] < 1 | pl[ok] > n | pl[ok] != round(pl[ok])))
      return(NULL)
    tk <- as.character(d[[tok]][ok])
    if (any(tapply(combos$word[k[ok]], tk, function(x) length(unique(x))) > 1) ||
        max(tapply(pl[ok], tk, function(x) length(unique(x)))) < n)
      return(NULL)
    pr  <- unique(data.frame(lab = lab[ok], pl = as.integer(pl[ok]), stringsAsFactors = FALSE))
    own <- combo_syllable_tone(combos, pr$lab, pr$pl)
    tones <- sort_tones(unique(own))
    if (anyNA(own) || length(tones) > length(combo_tone_colours)) return(NULL)
    key  <- syllable_tone_key(own, pr$pl, unit)
    cols <- syllable_tone_cols(tones, n, unit)
    list(by = by, unit = unit, n_place = n, pairs = pr,
         of = stats::setNames(key, if (is.null(by)) pr$lab else paste(pr$lab, pr$pl)),
         cols = cols[names(cols) %in% key])
  })
  # The keys of the labels `shown`
  vis_syl_keys <- function(si, shown) unique(unname(si$of[si$pairs$lab %in% shown]))
  vis_plan_for <- function(lv, n, numeric, word) {
    if (n <= vis_tone_cap) return(list(kind = "palette", n = n))
    out <- list(kind = "one", n = n, word = FALSE, n_keys = n)
    if (numeric || is.null(lv)) return(out)
    lv   <- lv[!is.na(lv) & nzchar(trimws(lv))]
    keys <- pred_tone_keys(lv, word)
    labs <- lv[!duplicated(keys)]; keys <- unique(keys)
    out$word <- word; out$n_keys <- length(keys)
    if (!length(keys)) return(out)
    si <- vis_syl_info()
    if (!is.null(si))
      return(c(out[setdiff(names(out), "kind")],
               list(kind = "syllables", cols = si$cols, unit = si$unit, n_place = si$n_place)))
    if (length(keys) > vis_key_cap) return(out)
    combos <- vis_combo_now()
    cols <- NULL
    if (length(keys) <= vis_tone_cap) {
      cols <- stats::setNames(vis_tone_palette[seq_along(keys)], keys); out$kind <- "keys"
    }
    if (is.null(cols) && !is.null(combos)) {
      cols <- combo_shade_cols(combos, keys, labs)
      if (!is.null(cols)) {
        out$kind <- "shades"; out$last_word <- combo_last_word(combos)
        out$first_word <- if (identical(attr(combos, "n_syl"), 2L)) "first syllable" else "syllables before"
        # A table: every first tone at every last tone, the keys in that order
        fl <- attr(combos, "first_levels"); ll <- attr(combos, "last_levels")
        m  <- match(labs, combos$tone)
        f  <- match(combos$first[m], fl); l <- match(combos$last[m], ll)
        # (no wider than about 600 px, 7 px a character)
        if (length(keys) == length(fl) * length(ll) && length(ll) <= 6 &&
            length(ll) * (7 * max(nchar(keys, type = "width")) + 40) <= 600 &&
            identical(order(f, l), seq_along(keys)) && !anyDuplicated(paste(f, l)))
          out$grid <- length(ll)
      }
    }
    if (is.null(cols)) { cols <- tone_gradient_cols(keys); out$kind <- "gradient" }
    out$cols <- cols
    out
  }
  vis_colour_plan <- reactive({
    d <- vis_dataset(); tv <- input$tone_var
    if (is.null(d) || is.null(tv) || !tv %in% names(d)) return(list(kind = "one", n = 0L))
    word <- vis_word_now()
    all  <- vis_plan_for(vis_tone_levels_now(), length(unique(d[[tv]])), is.numeric(d[[tv]]), word)
    v <- vis_tone_view()
    # With no picks, the rows with no key: NA, and with word tones blanks too
    # (the picks leave them out)
    if (is.null(v$pos)) {
      x <- d[[tv]]
      all$has_na <- anyNA(x) || ((word || identical(all$kind, "syllables")) &&
                                 any(!nzchar(trimws(as.character(x)))))
      return(c(all, list(picked = FALSE)))
    }
    if (identical(all$kind, "keys")) {
      all$cols   <- all$cols[names(all$cols) %in% pred_tone_keys(v$shown, word)]
      all$n      <- length(v$shown); all$n_keys <- length(all$cols)
      return(c(all, list(picked = TRUE)))
    }
    if (identical(all$kind, "syllables")) {
      all$cols   <- all$cols[names(all$cols) %in% vis_syl_keys(vis_syl_info(), v$shown)]
      all$n      <- length(v$shown); all$n_keys <- length(unique(pred_tone_keys(v$shown, word)))
      return(c(all, list(picked = TRUE)))
    }
    n <- length(v$shown)
    if (n <= vis_tone_cap) return(list(kind = "picked", n = n, picked = TRUE))
    c(vis_plan_for(v$shown, n, FALSE, word), list(picked = TRUE))
  })
  # The plan's own colours (not the palette's 12 in order, nor the picks')
  vis_plan_keyed <- function(plan) plan$kind %in% c("keys", "syllables", "shades", "gradient")
  # Rows with no key (a blank label, NA): a light grey that no colour of
  # the plan comes near
  vis_no_key_col <- "grey80"
  # Its legend: the keys drawn opaque, in columns of at most 15 keys, and
  # of no more entries than the plot's height holds (about 17 pt an entry
  # at 300 dpi, as Save Plot draws it). Rows with no key add an "NA" entry
  # (`has_na`).
  # The title's lines past the first (vis_legend_title()) take an entry's
  # room each.
  vis_plan_ncol <- function(plan) {
    if (!is.null(plan$grid)) return(as.integer(plan$grid))
    more <- switch(plan$kind, syllables = 1, shades = 2, 0)
    fit <- max(4, floor((0.72 * plot_height() - 40) / 17) - more)
    as.integer(max(ceiling(length(plan$cols) / 15),
                   ceiling((length(plan$cols) + isTRUE(plan$has_na)) / fit)))
  }

  # The legend's title, in the plot and its R code: with the plan's keys
  # (`keyed`), what they name (word tones, each syllable's tone), and for
  # shades how they are made
  vis_legend_title <- function(plan, combos, cmp, keyed) {
    tv <- input$tone_var
    if (!is.null(cmp)) return(cmp)
    if (!is.null(combos)) return(paste0(tv, ", ", combo_last_word(combos)))
    if (!keyed) return(tv)
    switch(plan$kind,
      syllables = paste0(tv, ",\ntone of each ", plan$unit),
      shades    = paste0(if (isTRUE(plan$word)) paste0(tv, ", word tone") else tv,
                         "\ncolour by ", plan$last_word, "\nshade by ", plan$first_word),
      if (isTRUE(plan$word)) paste0(tv, ", word tone") else tv)
  }

  # --- Compare by ---
  # A column that colours the contours within each tone's panel, such as a
  # type, condition or speaker: one of 2 to 8 values (one colour each, the
  # Okabe-Ito colours of combo_tone_colours, global.R), other than the X, Y
  # and Tone variables. The values keep their colours whatever the tones
  # picked. A blank cell is no value: like NA, it is drawn grey, in the
  # plot and in its R code, whose factor() leaves it out of the levels.
  vis_compare_cap     <- 8
  vis_compare_palette <- combo_tone_colours[seq_len(vis_compare_cap)]
  vis_compare_ok <- reactive({
    d <- vis_dataset()
    if (is.null(d)) return(character(0))
    ok <- vapply(d, function(x) is.atomic(x) && {
      u <- unique(x[!is.na(x)])
      n <- if (is.character(u) || is.factor(u)) sum(nzchar(trimws(as.character(u)))) else length(u)
      n >= 2 && n <= vis_compare_cap
    }, logical(1))
    names(d)[ok]
  })
  vis_compare_col <- reactive({
    v <- input$vis_compare_by
    if (is.null(v) || !nzchar(v) || identical(v, "__none__") || is.null(vis_dataset()) ||
        !v %in% vis_compare_ok() || v %in% c(input$x_var, input$y_var, input$tone_var) ||
        !vis_tone_is_cat()) NULL
    else v
  })
  # Its values in colour order: a factor's levels that occur, else
  # sort_tones() (natural order)
  vis_compare_levels <- function(x) {
    lv <- as.character(if (is.factor(x)) levels(x)[levels(x) %in% as.character(x)] else sort_tones(x))
    lv[nzchar(trimws(lv))]
  }

  # The layout drawn: the Graph options pick, except that the By-first-tone
  # plot needs labels that split (else all in one), and Compare by, which
  # takes the colours, needs a panel per tone (By-Tone, unless By-Speaker
  # by-Tone is picked), as the radio then offers.
  vis_facet_mode <- reactive({
    m <- input$plot_facet
    if (is.null(m) || !m %in% c("none", "tone", "speaker_tone", "first_tone")) m <- "none"
    if (!is.null(vis_compare_col())) { if (!m %in% c("tone", "speaker_tone")) m <- "tone" }
    else if (identical(m, "first_tone") && !vis_first_ok()) m <- "none"
    m
  })
  # The By-first-tone plot is offered for labels that split, while their
  # first tones (its panels) are at most vis_key_cap, not for a column such
  # as an id, whose values may split too
  vis_first_ok <- reactive({
    cb <- vis_combo_now()
    !is.null(cb) && length(attr(cb, "first_levels")) <= vis_key_cap
  })
  # The number of panels of the By-first-tone plot: the first tones of the
  # tones shown, and with no picks an "NA" panel for rows with no tone (NA
  # or blank), which the plot keeps, so that the size counts it too
  vis_n_first <- function(combos) {
    v <- vis_tone_view()
    if (!is.null(v$pos)) return(max(1L, length(unique(combos$first[combos$tone %in% v$shown]))))
    x <- vis_dataset()[[input$tone_var]]
    max(1L, length(attr(combos, "first_levels")) + anyNA(match(as.character(x), combos$tone)))
  }

  # The Start-page arguments are NULL when a caller leaves them out. A test may
  # bind this body to its own reactives without them, so look them up. This
  # tab keeps no results, so it has no use for data_version: the plot and the
  # R code follow dataset() as it is.
  start_cols     <- get0("start_cols", ifnotfound = NULL)
  start_settings <- get0("start_settings", ifnotfound = NULL)

  # --- Lines when aligned by landmark ---
  # The token whose frames a line joins: the Start page's token column when
  # the data have it (D8), otherwise the first token-like column.
  vis_join_col <- function(d) {
    st <- start_col(start_cols, "token")
    if (!is.null(st) && st %in% names(d)) st else vis_token_col(names(d))
  }
  # The column that says which rows have f0 when aligned by landmark: the
  # Start page's f0 when the data have it (the Y variable may be intensity),
  # otherwise the Y variable.
  vis_span_f0 <- function(d) {
    scr <- start_col(start_cols, "f0")
    if (!is.null(scr) && scr %in% names(d)) scr else input$y_var
  }
  # The words for a landmark set's parts in labels and comments: the set's
  # own name when it names a unit ("syllable", "syllables"), else "tier1
  # part" and "tier1 parts".
  vis_unit <- function(set, plural = FALSE) {
    units <- c("syllable", "word", "rhyme", "rime", "vowel", "nucleus", "mora", "foot",
               "phrase", "segment", "phone", "onset", "coda", "tone", "interval")
    if (tolower(set) %in% units) paste0(set, if (plural) "s") else paste(set, if (plural) "parts" else "part")
  }
  # The axis title of the aligned plot, the same in the R code. `layout` is
  # the layout drawn: "sequential" (<set>_tseq), "boundary" (<set>_tbound)
  # or "overlay" (<set>_t01).
  vis_align_lab <- function(set, layout, dash = "\u2013") {
    if (identical(layout, "sequential")) sprintf("%s in sequence, first to last f0 in each", vis_unit(set, TRUE))
    else if (identical(layout, "boundary"))
      sprintf("%s in sequence, gap kept at the TextGrid boundaries", vis_unit(set, TRUE))
    else sprintf("time within each %s, first to last f0 (0%s1)", vis_unit(set), dash)
  }
  # The radio's labels for tier `set`: each layout with the column it
  # matches, e.g. "In sequence (syllable_tseq)". The values stay the same
  # for every tier, so a change of tier keeps the layout picked. A tier
  # without its <set>_i column (`has_i` FALSE) has no <set>_tseq or
  # <set>_tbound, so it offers Overlaid only.
  vis_layout_choices <- function(set, has_i = TRUE) {
    if (!isTRUE(has_i))
      return(list(names = sprintf("Overlaid (%s_t01)", set), values = "overlay"))
    list(names  = c(sprintf("In sequence (%s_tseq)", set),
                    sprintf("In sequence, gap kept (%s_tbound)", set),
                    sprintf("Overlaid (%s_t01)", set)),
         values = c("sequential", "boundary", "overlay"))
  }
  # Whether tier `set` has its <set>_i column in the columns `vars`, so the
  # layouts in sequence can be drawn (TRUE for a name that is not a tier).
  vis_set_has_i <- function(set, vars) {
    s <- landmark_sets(vars)[[set]]
    is.null(s) || isTRUE(s$has_i)
  }
  # The grey hint under the radio, in the words of tier `set` ("syllable",
  # "syllables"). Without <set>_i it describes Overlaid only, and says why.
  vis_align_hint <- function(set, has_i = TRUE) {
    one  <- htmltools::htmlEscape(vis_unit(set))
    many <- htmltools::htmlEscape(vis_unit(set, TRUE))
    style <- "color:#888; font-size:0.76rem; margin-top:-6px;"
    if (!isTRUE(has_i))
      return(tags$div(style = style, nows(
        tags$em("Overlaid"), ": every ", one, " on one 0\u20131 axis. ", tags$em("In sequence"),
        " needs a ", htmltools::htmlEscape(paste0(set, "_i")), " column.")))
    tags$div(style = style, nows(
      tags$em("In sequence"), ": ", one, " 1 at 0 to 1, ", one, " 2 at 1 to 2, and so on, each ",
      "from its first f0 to its last. ", tags$em("In sequence, gap kept"), ": the TextGrid ",
      "boundaries sit at 1, 2, ..., so the gap between ", many, " keeps its room. ",
      tags$em("Overlaid"), ": every ", one, " on one 0\u20131 axis."))
  }
  # The layout to draw, and its column: the two layouts in sequence need the
  # set's <set>_i column, and without it the plot falls back to overlaid.
  vis_layout <- function(layout, ic, vars) {
    if (is.null(layout) || !layout %in% c("sequential", "boundary", "overlay")) layout <- "sequential"
    if (layout != "overlay" && !ic %in% vars) layout <- "overlay"
    layout
  }
  vis_layout_col <- function(set, layout)
    paste0(set, switch(layout, sequential = "_tseq", boundary = "_tbound", "_t01"))
  # Whether the plot (and its R code) makes tone a factor in sort_tones()
  # order: when it colours by tone (`coloured`, vis_tone_coloured()), or
  # facets by tone (layout `facet`, vis_facet_mode()) with tone on neither
  # axis.
  vis_tone_coloured <- function(plan, combos, cmp)
    plan$kind %in% c("palette", "picked") || (vis_plan_keyed(plan) && is.null(combos) && is.null(cmp))
  vis_factor_tone <- function(input, coloured, facet = input$plot_facet) {
    coloured ||
      (isTRUE(facet %in% c("tone", "speaker_tone")) &&
         !input$tone_var %in% c(input$x_var, input$y_var))
  }
  # The columns a line is grouped by: the token, then the part (`part`, when
  # given and in the data), then voiced_run when the data have it, so a line
  # breaks at the gaps voiced_run marks.
  vis_grp_cols <- function(vars, tok, part = NULL) {
    c(tok, if (!is.null(part) && part %in% vars) part,
      if ("voiced_run" %in% vars) "voiced_run")
  }
  # The groups themselves, the same values as the R code's grp column:
  # paste() with its default space, not interaction(), so a run that is NA
  # stays a group of its own.
  vis_line_groups <- function(d, tok, part = NULL) {
    cols <- vis_grp_cols(names(d), tok, part)
    if (length(cols) == 1) as.character(d[[tok]])
    else do.call(paste, unname(lapply(cols, function(cl) d[[cl]])))
  }

  # --- Column defaults (Start page, D8) ---
  # Y: a normalised column first (the f0_st, f0_zscore, f0_lz and f0_norm*
  # columns that var_patterns$f0 ranks first), then the column the Start page
  # screens (f0_corrected, say, not the raw f0), then the usual guess. X and
  # the other roles: as before.
  vis_f0_default <- function(vars) {
    g   <- guess_var(vars, var_patterns$f0, 2)
    scr <- start_col(start_cols, "f0")
    if (grepl("^f0_(st|zscore|lz)$|^f0_norm", g, ignore.case = TRUE) ||
        is.null(scr) || !scr %in% vars) g else scr
  }
  # The user's own picks in the variable menus: a value a menu sends that
  # differs from the default it was drawn with. A re-render keeps a pick while
  # the data still has the column and the data source is the same. A menu
  # still on its default follows the new default, so a change of column on
  # the Start page reaches it.
  vis_picked <- list()
  vis_shown  <- list()
  vis_src    <- NULL
  for (vis_id in c("x_var", "y_var", "tone_var", "speaker_var")) local({
    i <- vis_id
    observeEvent(input[[i]], {
      v <- input[[i]]
      vis_picked[[i]] <<- if (!identical(v, vis_shown[[i]])) v
    })
  })
  vis_pick <- function(id, vars, default) {
    vis_shown[[id]] <<- default
    v <- vis_picked[[id]]
    if (is.character(v) && length(v) == 1 && v %in% vars) v else default
  }

  # Active dataset for the Visualise tab (uploaded or normalised)
  vis_dataset <- reactive({
    if (!is.null(input$vis_data_source) && input$vis_data_source == "normalised" && !is.null(normalised_data())) {
      normalised_data()
    } else if (identical(input$vis_data_source, "curated_norm") &&
               !is.null(curated_norm_data) && !is.null(curated_norm_data())) {
      curated_norm_data()
    } else {
      dataset()
    }
  })

  # ---- Landmark alignment, shared by the plot, its note and the R code ----
  # Each part of a landmark set (one <set>_start / <set>_end interval in a
  # token) runs from its first f0 (0) to its last f0 (1) on the X (time)
  # variable. This is the call Normalise makes for <set>_t01 and
  # <set>_tseq and <set>_tbound, so the plot and those columns cannot drift
  # apart. "sequential" puts part i at [i - 1, i] (<set>_tseq), so
  # multi-syllable words line up syllable by syllable; "boundary" puts the
  # TextGrid boundaries at 1, 2, ... with the gap kept (<set>_tbound);
  # "overlay" puts every part on one 0-1 axis (<set>_t01). Rows before a
  # part's first f0 or after its last (on <set>_tbound, the token's), rows
  # outside the tier and parts with f0 at fewer than two times are NA, and
  # are left out. NULL when the plot is not aligned. `x` is the aligned
  # axis, one value per row of vis_dataset() (NULL with an `error`).
  # `clock_msg` is the package's message that <set>_tbound is NA in tokens
  # whose time is on another clock than the boundaries; it matters only in
  # the gap-kept layout, and the other messages stay out of the console.
  vis_aligned <- reactive({
    d        <- vis_dataset()
    align_by <- input$vis_align_by
    if (is.null(d) || is.null(align_by) || !nzchar(align_by) || align_by == "__none__" ||
        !all(c(paste0(align_by, "_start"), paste0(align_by, "_end")) %in% names(d)))
      return(NULL)
    tok_col <- vis_join_col(d)
    if (is.null(tok_col)) return(NULL)
    ic     <- paste0(align_by, "_i")
    layout <- vis_layout(input$vis_align_layout, ic, names(d))
    clock_msg <- character(0)
    al <- tryCatch(withCallingHandlers(
      normalise_time_landmarks(d, time = input$x_var, set = align_by,
                               f0 = vis_span_f0(d), token = tok_col),
      message = function(m) {
        if (grepl("_tbound is NA in", conditionMessage(m), fixed = TRUE))
          clock_msg <<- trimws(conditionMessage(m))
        invokeRestart("muffleMessage")
      }),
      error = function(e) conditionMessage(e))
    ok <- is.data.frame(al)
    list(set = align_by, tok = tok_col, ic = ic, layout = layout,
         x = if (ok) al[[vis_layout_col(align_by, layout)]],
         error = if (!ok) al,
         clock_msg = if (layout == "boundary") clock_msg else character(0))
  })
  # The number of parts on an axis in sequence: the largest <set>_i among the
  # rows that are drawn, so no boundary line or part name falls on an
  # empty stretch (e.g. a word on another clock left out of the gap-kept
  # layout). NA when nothing is drawn or <set>_i is not a number.
  vis_n_parts <- function(d, ic, keep) {
    n <- suppressWarnings(max(as.integer(d[[ic]][keep]), na.rm = TRUE))
    if (is.finite(n)) n else NA_integer_
  }

  # Variable guide box on the right panel
  output$visualise_guide <- renderUI({
    tagList(
      guide_box("Plotting guide",
        tags$ul(style = "margin-bottom: 0; padding-left: 18px;",
          tags$li(tags$strong("Data source:"), " Use the uploaded (raw) dataset, the normalised dataset (available after using the Normalise tab), or the curated + normalised dataset (after normalising the curated data)."),
          tags$li(tags$strong("X (time):"), " A time-related or index variable, e.g., normalised time points within a syllable."),
          tags$li(tags$strong("Y (f0):"), " An f0-related variable, e.g., raw Hz or normalised (semitone, z-score, log z-score). It starts on a normalised f0 variable if there is one, otherwise on the f0 variable the Start page screens."),
          tags$li(tags$strong("Tone category:"), " The variable labelling tone types (e.g., T1, T2, T3, T4)."),
          tags$li(tags$strong("Speaker* (optional):"), " A speaker ID variable, used for faceting."),
          tags$li(tags$strong("Align by TextGrid tier (optional):"),
            HTML(paste(
              " Appears when the data have TextGrid tier columns (e.g.",
              "<code>syllable_start</code> / <code>syllable_end</code>, added by F0 Extraction",
              "when you choose TextGrid tiers). Pick a tier, and the X axis is rebuilt from it.",
              "<em>In sequence</em> puts syllable 1 at 0 to 1, syllable 2 at 1 to 2, and so on,",
              "each from its first f0 to its last. <em>In sequence, gap kept</em> puts the",
              "TextGrid boundaries at 1, 2, ..., with the token&rsquo;s first f0 at 0 and its",
              "last f0 at the end. <em>Overlaid</em> puts every syllable on one 0&ndash;1 axis,",
              "each from its first f0 to its last. Rows with f0 are read from the Start",
              "page&rsquo;s f0 variable.",
              "When Normalise uses the same f0 variable, these axes equal",
              "<code>&lt;tier&gt;_tseq</code>, <code>&lt;tier&gt;_tbound</code> and",
              "<code>&lt;tier&gt;_t01</code>."))),
          tags$li(tags$strong("Tones in the plot (optional):"),
                  " Pick tones to show only those. With none picked, every tone is shown. With",
                  " Normalise's word tones, it lists each word tone and shows all its syllables.",
                  " Up to 12 tones each get a colour of their own. Past 12, where the plot knows",
                  " each row's syllable, each syllable takes its own tone's colour, darker in the",
                  " first syllable. Other word tones take a shade of their second syllable's",
                  " colour, and other tones a colour along a gradient."),
          tags$li(tags$strong("Compare by (optional):"),
                  " A column of 2 to 8 values, such as a type or condition. Each tone gets a panel",
                  " of its own, with the contours coloured by that column.")
        )
      )
    )
  })

  # The layout radio between tiers: whether it offers all three layouts
  # now (FALSE while it offers Overlaid only, for a tier without
  # <tier>_i), and the layout picked while it did, for the next tier with
  # <tier>_i. Drawing the radio sets both again.
  vis_radio_full  <- TRUE
  vis_layout_kept <- NULL

  # The tier picked in Align by, while `sets` (the data's tiers) has it,
  # else the raw X axis
  vis_set_kept <- function(sets) {
    v <- isolate(input$vis_align_by)
    if (is.character(v) && length(v) == 1 && v %in% sets) v else "__none__"
  }
  # The clicks on "Visualise f0 Contours". The first draws the plot, and
  # each one draws it again. It stays drawn when the side panel is drawn
  # again, whose new button counts from 0 and is no click (the same for
  # Show R code below).
  vis_clicks <- reactiveVal(0L)
  observeEvent(input$plot_button, if (isTRUE(input$plot_button > 0))
    vis_clicks(isolate(vis_clicks()) + 1L))
  vis_plotted <- function() vis_clicks() > 0L

  # Each drawing of the side panel below. The menus drawn inside it (Tones
  # in the plot, Compare by, the layout radio) read it, so that they are
  # drawn again with it, from the picks made since: else the browser would
  # put back their last drawing, from before those picks, and send that.
  vis_panel_n <- reactiveVal(0L)

  # Render the UI for selecting X, Y, tone category, and speaker variables
  output$ui_visualise <- renderUI({
    vis_panel_n(isolate(vis_panel_n()) + 1L)
    # Build dataset choices: always have uploaded, conditionally add normalised
    has_norm <- !is.null(normalised_data())
    data_choices <- c("Uploaded data" = "uploaded")
    if (has_norm) {
      data_choices <- c(data_choices, "Normalised data" = "normalised")
    }
    if (!is.null(curated_norm_data) && !is.null(curated_norm_data())) {
      data_choices <- c(data_choices, "Curated + normalised data" = "curated_norm")
    }
    ds_selected <- if (!is.null(input$vis_data_source) && input$vis_data_source %in% data_choices) {
      input$vis_data_source
    } else {
      "uploaded"
    }

    active_data <- vis_dataset()
    vars <- if (!is.null(active_data)) names(active_data) else c("No dataset available")
    data_types <- if (!is.null(active_data)) sapply(active_data, class) else rep("NA", length(vars))
    var_types <- paste0(vars, " {", data_types, "}")
    lm_sets <- landmark_sets(vars)   # landmark columns (X_start/X_end) for alignment
    # Another data source starts the menus on their defaults again.
    if (!identical(vis_src, ds_selected)) { vis_picked <<- list(); vis_src <<- ds_selected }

    tagList(
      wellPanel(
        selectInput("vis_data_source", "Select dataset:",
                    choices = data_choices, selected = ds_selected),
        selectInput("x_var", "Select X (time) variable:",
                    choices = setNames(vars, var_types),
                    selected = vis_pick("x_var", vars, guess_var(vars, var_patterns$time, 1)),
                    multiple = FALSE),
        selectInput("y_var", "Select Y (f0) variable:",
                    choices = setNames(vars, var_types),
                    selected = vis_pick("y_var", vars, vis_f0_default(vars)), multiple = FALSE),
        uiOutput("vis_f0_note"),
        tags$hr(),
        selectInput("tone_var", "Select Tone category variable:",
                    choices = tone_choices(vars, data_types),
                    selected = vis_pick("tone_var", vars,
                                        role_var(active_data, "tone", vars, var_patterns$tone, 3)),
                    multiple = FALSE),
        selectInput("speaker_var", "Select Speaker variable:",
                    choices = setNames(vars, var_types),
                    selected = vis_pick("speaker_var", vars,
                                        role_var(active_data, "speaker", vars, var_patterns$speaker, 4)),
                    multiple = FALSE),
        tags$hr(),
        if (length(lm_sets) > 0 && !is.null(vis_join_col(active_data))) tagList(
          h5("Align by TextGrid tier ",
             tags$span(style = "font-weight:400; color:#888; font-size:0.8rem;", "(optional)")),
          # The tier picked, kept when the panel is drawn again (another
          # data source, a Normalise run) while the data still have it
          selectInput("vis_align_by", NULL,
                      choices = c("(raw X axis)" = "__none__",
                                  stats::setNames(names(lm_sets), names(lm_sets))),
                      selected = vis_set_kept(names(lm_sets))),
          # Hidden until a tier is picked, so the labels start with the first
          # tier's columns (Overlaid only when it has no <tier>_i), or the
          # tier kept; the observer below renames them for the tier picked.
          # The layout picked is kept while the tier offers it.
          conditionalPanel(
            "input.vis_align_by && input.vis_align_by != '__none__'",
            local({
              set  <- vis_set_kept(names(lm_sets))
              if (identical(set, "__none__")) set <- names(lm_sets)[1]
              full <- isTRUE(lm_sets[[set]]$has_i)
              ch   <- vis_layout_choices(set, full)
              lay  <- isolate(input$vis_align_layout)
              # As the observer below does: a radio of Overlaid only keeps
              # the layout picked before, and a full radio takes it back
              if (vis_radio_full && !full) vis_layout_kept <<- lay
              if (!vis_radio_full && full && !is.null(vis_layout_kept)) lay <- vis_layout_kept
              if (is.null(lay) || !lay %in% ch$values) lay <- if (full) "sequential" else "overlay"
              vis_radio_full <<- full
              radioButtons("vis_align_layout", NULL, choiceNames = ch$names,
                           choiceValues = ch$values, selected = lay)
            }),
            uiOutput("vis_align_hint")
          )
        ) else if (length(lm_sets) > 0) tagList(
          h5("Align by TextGrid tier ",
             tags$span(style = "font-weight:400; color:#888; font-size:0.8rem;", "(optional)")),
          tags$div(style = "color:#999; font-size:0.78rem; font-style:italic;",
            paste("No token variable, so contours cannot be aligned by a TextGrid tier: each part runs",
                  "from its first f0 to its last within a token."))
        ) else tagList(
          h5("Align by TextGrid tier ",
             tags$span(style = "font-weight:400; color:#888; font-size:0.8rem;", "(optional)")),
          tags$div(style = "color:#999; font-size:0.78rem; font-style:italic;",
            paste("No TextGrid tier columns in this dataset. Add them in F0 Extraction",
                  "(choose TextGrid tiers) to align by a tier."))
        ),
        tags$hr(),
        h5("Graph options"),
        uiOutput("vis_tones_ui"),
        uiOutput("vis_compare_ui"),
        uiOutput("vis_facet_ui"),
        actionButton("plot_button", "Visualise f0 Contours"),
        downloadButton("save_plot_button", "Save Plot", icon = icon("download")),
        tags$hr(),
        actionButton("show_code_button", "Show R code", icon = icon("code"))
      )
    )
  })


  # The layout radio names the chosen tier's columns ("In sequence
  # (word_tseq)"). Only the labels change: the values stay the same and the
  # layout picked stays picked, so the plot and the R code are as before.
  # A tier without <tier>_i offers Overlaid only; a tier with it offers all
  # three again, with the layout picked before (else In sequence).
  observeEvent(input$vis_align_by, {
    set <- input$vis_align_by
    if (!nzchar(set) || identical(set, "__none__")) return()
    full <- vis_set_has_i(set, names(vis_dataset()))
    if (vis_radio_full) vis_layout_kept <<- input$vis_align_layout
    ch  <- vis_layout_choices(set, full)
    sel <- if (full) vis_layout_kept else "overlay"
    if (is.null(sel) || !sel %in% ch$values) sel <- "sequential"
    vis_radio_full <<- full
    updateRadioButtons(session, "vis_align_layout", choiceNames = ch$names,
                       choiceValues = ch$values, selected = sel)
  })
  # The hint under the radio, in the words of the tier picked (the first
  # tier while none is, as the radio is drawn).
  output$vis_align_hint <- renderUI({
    d <- vis_dataset(); req(d)
    sets <- names(landmark_sets(names(d)))
    set  <- input$vis_align_by
    if (is.null(set) || !set %in% sets) set <- sets[1]
    req(!is.na(set))
    vis_align_hint(set, vis_set_has_i(set, names(d)))
  })

  # The Graph options radio, with the By-first-tone plot while the Tone
  # variable's labels split into at most 40 first tones (vis_first_ok()),
  # and a hint under it. It
  # follows the Tone variable, and keeps the layout picked while it is
  # still offered.
  # With Compare by, which takes the colours, it offers the layouts with a
  # panel per tone only (vis_facet_mode()).
  output$vis_facet_ui <- renderUI({
    vis_panel_n()
    combos <- vis_combo_now()
    cmp    <- vis_compare_col()
    ch <- if (!is.null(cmp)) c("By-Tone plot" = "tone", "By-Speaker by-Tone plot" = "speaker_tone")
          else c("All in one plot" = "none", "By-Tone plot" = "tone",
                 "By-Speaker by-Tone plot" = "speaker_tone")
    if (vis_first_ok() && is.null(cmp)) ch <- c(ch, "By-first-tone plot" = "first_tone")
    sel <- isolate(input$plot_facet)
    if (is.null(sel) || !sel %in% ch) sel <- if (is.null(cmp)) "none" else "tone"
    hint <- "color:#888; font-size:0.76rem; margin:-6px 0 10px;"
    tagList(
      radioButtons("plot_facet", NULL, choices = ch, selected = sel),
      # nows(): no space before the punctuation after a tag
      if (!is.null(cmp))
        tags$div(style = hint, nows("Compare by colours the contours by ",
                                    tags$code(cmp),
                                    ", so each tone has a panel of its own."))
      else if (vis_first_ok())
        tags$div(style = hint, nows(tags$em("By-first-tone plot"), ": ",
                                    htmltools::htmlEscape(combo_plot_words(combos)), "."))
    )
  })

  # Tones in the plot, above the layouts: the picks are kept while the
  # same tones are there (another Tone variable, another data source)
  output$vis_tones_ui <- renderUI({
    vis_panel_n()
    lv <- vis_tone_choices_now()
    if (is.null(lv)) return(NULL)
    tone_pick_menu("vis_tones", lv, vis_word_now(), kept = isolate(input$vis_tones),
                   cap = Inf, style = "margin-bottom: 6px;")
  })

  # Compare by: "(none)", then the columns it can take, with their types as
  # in the variable menus. The pick is kept while the column can still be
  # picked.
  output$vis_compare_ui <- renderUI({
    vis_panel_n()
    d <- vis_dataset(); req(d)
    cand <- setdiff(vis_compare_ok(), c(input$x_var, input$y_var, input$tone_var))
    head <- tags$span("Compare by ",
                      tags$span(style = "font-weight:400; color:#888; font-size:0.8rem;", "(optional)"))
    hint <- "color:#888; font-size:0.76rem; margin:-6px 0 10px;"
    if (!length(cand))
      return(tags$div(style = "margin-bottom: 10px;", tags$label(head),
                      tags$div(style = hint, "No other column has 2 to 8 values.")))
    # The pick is kept for a Tone variable of labels again
    if (!vis_tone_is_cat()) {
      tv <- input$tone_var
      why <- if (is.numeric(d[[tv]])) "Compare by needs a Tone category variable of tone labels."
             else tagList("Compare by draws a panel per tone, and ", tags$code(tv), " has ",
                          length(unique(d[[tv]])), " values, too many for a panel each.")
      return(tags$div(style = "margin-bottom: 10px;", tags$label(head), tags$div(style = hint, why)))
    }
    sel <- isolate(input$vis_compare_by)
    if (is.null(sel) || !sel %in% cand) sel <- "__none__"
    types <- vapply(d[cand], function(x) class(x)[1], "")
    tagList(
      selectInput("vis_compare_by", head,
                  choices = c("(none)" = "__none__", stats::setNames(cand, paste0(cand, " {", types, "}"))),
                  selected = sel),
      tags$div(style = hint,
               "One panel per tone, with the contours coloured by the column picked. It lists the",
               "columns with 2 to 8 values, one colour each."))
  })

  # A note under the Y menu when the chosen column is not the one the Start
  # page screens and still has rows without f0.
  output$vis_f0_note <- renderUI(screened_f0_note(vis_dataset(), input$y_var, start_cols))

  # Shared reactive to build the plot
  current_plot <- reactive({
    req(vis_plotted())
    req(!is.null(vis_dataset()))
    req(input$x_var, input$y_var, input$tone_var, input$speaker_var)

    plot_data <- vis_dataset()
    # The tones picked in Tones in the plot (pos NULL: every tone), and the
    # Compare by column (NULL: none)
    view <- vis_tone_view()
    cmp  <- vis_compare_col()

    # Colour by Tone only when it has a manageable number of distinct values. A
    # high-cardinality column (e.g. a continuous variable mis-selected as Tone,
    # which happens with freshly-extracted f0 data that has no tone labels yet)
    # would explode scale_color_brewer's discrete legend. Compute this on the
    # raw column BEFORE any factor coercion, and only coerce when we will really
    # colour by it: coercing otherwise would also wreck the axis when the same
    # column is mapped to y (e.g. Tone and Y both default to "f0"). With
    # picks, the tones shown count. Past 12, vis_colour_plan() colours keys
    # (word tones or labels) in shades or along a gradient, or none.
    plan           <- vis_colour_plan()
    colour_by_tone <- plan$kind != "one"
    one_col        <- "#3b8a6e"
    # By-first-tone plot: one panel per first-syllable tone, coloured by the
    # last syllable's tone (vis_combo_now()), so as many tones as split
    # take colours. Without a split (another Tone variable), all in one.
    # Compare by colours by its column, in a panel per tone.
    facet_mode <- vis_facet_mode()
    combos <- if (identical(facet_mode, "first_tone")) vis_combo_now()
    # The plan's keys colour the plot unless Compare by or the By-first-tone
    # plot does. Word tones as keys: a column of them (.key).
    keyed  <- vis_plan_keyed(plan) && is.null(combos) && is.null(cmp)
    by_syl <- keyed && identical(plan$kind, "syllables")
    by_key <- keyed && isTRUE(plan$word) && !by_syl
    coloured_tone <- vis_tone_coloured(plan, combos, cmp)
    if (!is.null(combos) || !is.null(cmp)) colour_by_tone <- TRUE
    col_var <- if (!is.null(cmp)) cmp else if (!is.null(combos)) ".last"
               else if (by_syl) ".syl" else if (by_key) ".key" else input$tone_var
    # The Compare by values, from every row, so a value keeps its colour
    # whatever the tones picked
    cmp_lv <- if (!is.null(cmp)) vis_compare_levels(plot_data[[cmp]])

    # The colour scale needs a discrete tone column, so factor it (text
    # labels, or integer codes 1..5) in the order of sort_tones(), as the
    # other tabs and the model fits have it: Chinese tone names in their
    # traditional order, then natural order (T2 before T10, 35 before 214).
    # ggplot2 alone would sort text by locale. Facets by tone get the same
    # order, also with too many tones to colour by, unless tone is on an
    # axis. A factor column keeps its own levels. The R code below makes the
    # same factor (tone_factor_code()).
    if (vis_factor_tone(input, coloured_tone, facet_mode)) {
      tone_col <- plot_data[[input$tone_var]]
      if (!is.factor(tone_col)) {
        plot_data[[input$tone_var]] <- factor(tone_col, levels = sort_tones(tone_col))
      }
    }

    # ---- Optional landmark alignment ----------------------------------------
    # vis_aligned() (above) makes the axis; rows where it is NA are left out.
    va      <- vis_aligned()
    aligned <- !is.null(va)
    x_aes <- input$x_var; x_lab <- input$x_var
    seq_layout <- FALSE; max_i <- NA_integer_
    if (aligned) {
      align_by <- va$set; tok_col <- va$tok; ic <- va$ic; layout <- va$layout
      # Both layouts in sequence: dashed boundaries at 1, 2, ..., names at the middles
      seq_layout <- layout != "overlay"
      validate(need(is.null(va$error), paste("Cannot align by", align_by, "-", va$error)))
      plot_data$.aligned_x <- va$x
      plot_data <- plot_data[is.finite(plot_data$.aligned_x), , drop = FALSE]
      # Every token on another clock left out: say why here. With some
      # tokens still drawn, vis_align_warning says it above the plot.
      validate(need(nrow(plot_data) > 0 || !length(va$clock_msg), va$clock_msg))
      x_aes <- ".aligned_x"
      x_lab <- vis_align_lab(align_by, layout)
      # Grouping for the connecting line: by token and part in every layout.
      # Overlaid, so a line does not wrap from the end of one part back to 0.
      # In sequence, part 1's last f0 and part 2's first f0 both sit at 1,
      # so a line across parts would only add a vertical join there, and only
      # with the rows without f0 kept (with them removed, voiced_run breaks
      # the line at a gap). With the gap kept, a line across parts would
      # bridge the gap. Grouped by part, the plot is the same either way.
      # With a voiced_run column, by voiced run too, so the line breaks at a
      # gap. vis_line_groups() builds the same groups as the R code below.
      plot_data$.grp <- vis_line_groups(plot_data, tok_col, part = ic)
    }
    # Only the tones picked. After the alignment, which reads each token as
    # a whole (its first and last f0), so the axis is the same as with
    # every tone; the parts on the axis are those of the rows kept.
    if (!is.null(view$pos)) {
      plot_data <- plot_data[as.character(plot_data[[input$tone_var]]) %in% view$shown, , drop = FALSE]
      validate(need(nrow(plot_data) > 0, "The tones picked have no rows to draw on this axis."))
    }
    if (seq_layout) max_i <- vis_n_parts(plot_data, ic, TRUE)
    # The panel and the colour of each row's tone ("T1 + ...", "T4"), in
    # the order of sort_tones(); a row with no tone has neither
    if (!is.null(combos)) plot_data <- combo_columns(plot_data, combos, input$tone_var)
    # Compare by: its values as a factor, in colour order
    if (!is.null(cmp)) plot_data[[cmp]] <- factor(as.character(plot_data[[cmp]]), levels = cmp_lv)
    # Each row's word tone, in the plan's order; a blank label has none
    if (by_key)
      plot_data$.key <- factor(pred_tone_keys(as.character(plot_data[[input$tone_var]]), TRUE),
                               levels = names(plan$cols))
    # Each row's syllable tone and place ("T4, syllable 2"), in the plan's
    # order; a blank label has none
    if (by_syl) {
      si  <- vis_syl_info()
      lab <- as.character(plot_data[[input$tone_var]])
      plot_data$.syl <- factor(unname(si$of[if (is.null(si$by)) lab else paste(lab, plot_data[[si$by]])]),
                               levels = names(plan$cols))
    }

    # Use aes() + .data[[var]] (the modern replacement for aes_string(),
    # which was deprecated in ggplot2 3.0). colour_by_tone / one_col were
    # computed above (before any factor coercion of the tone column).
    p <- if (colour_by_tone)
      ggplot(plot_data, aes(x = .data[[x_aes]], y = .data[[input$y_var]],
                            color = .data[[col_var]]))
    else
      ggplot(plot_data, aes(x = .data[[x_aes]], y = .data[[input$y_var]]))

    # Dashed part boundaries when the parts are in sequence (in both such
    # layouts the boundaries sit at 1, 2, ...).
    if (seq_layout && is.finite(max_i) && max_i > 1) {
      p <- p + geom_vline(xintercept = seq_len(max_i - 1), linetype = "dashed",
                          colour = "grey75", linewidth = 0.4)
    }
    # When aligned, connect each token's frames into a contour line.
    if (aligned && ".grp" %in% names(plot_data)) {
      p <- p + (if (colour_by_tone)
                  geom_line(aes(group = .data[[".grp"]]), alpha = 0.45, linewidth = 0.4)
                else
                  geom_line(aes(group = .data[[".grp"]]), colour = one_col,
                            alpha = 0.4, linewidth = 0.4))
    }
    p <- p + (if (colour_by_tone) geom_point(alpha = 0.75)
              else geom_point(colour = one_col, alpha = 0.6))
    # The colours by name, so that each tone (or value) keeps its own when
    # others are left out (vis_tone_view())
    if (!is.null(cmp))
      p <- p + scale_color_manual(values = stats::setNames(vis_compare_palette[seq_along(cmp_lv)], cmp_lv))
    else if (!is.null(combos))
      p <- p + scale_color_manual(values = combo_tone_cols(attr(combos, "last_levels")),
                                  na.value = vis_no_key_col)
    else if (keyed)
      p <- p + scale_color_manual(values = plan$cols, na.value = vis_no_key_col) +
        guides(color = guide_legend(ncol = vis_plan_ncol(plan), byrow = !is.null(plan$grid),
                                    override.aes = list(alpha = 1)))
    else if (colour_by_tone)
      p <- p + scale_color_manual(values = if (is.null(view$pos)) vis_tone_palette
                                           else vis_view_cols(view))
    p <- p + labs(
      x = x_lab, y = f0_axis_label(input$y_var),
      color = if (colour_by_tone) vis_legend_title(plan, combos, cmp, keyed))
    # In sequence: each part's name at its middle ("syllable 1"); the
    # dashed lines mark the boundaries at 1, 2, ...
    if (seq_layout && is.finite(max_i)) {
      p <- p + scale_x_continuous(breaks = seq(0.5, max_i - 0.5, by = 1),
                                  labels = paste(vis_unit(align_by), seq_len(max_i)),
                                  minor_breaks = NULL)
    }

    if (facet_mode == "tone") {
      p <- p + facet_wrap(reformulate(input$tone_var))
    } else if (facet_mode == "speaker_tone") {
      p <- p + facet_grid(get(input$speaker_var) ~ get(input$tone_var))
    } else if (facet_mode == "first_tone") {
      p <- p + facet_wrap(~ .first, ncol = combo_grid(vis_n_first(combos))[1])
    }
    # Room between facets, so the last x label of one panel does not run
    # into the first of the next (wider digits in CJK fonts made 0.30.0).
    if (facet_mode %in% c("tone", "speaker_tone", "first_tone"))
      p <- p + theme(panel.spacing.x = grid::unit(14, "pt"))

    # Chinese labels need a CJK font in the PNG (cjk_family_theme(), global.R)
    p + cjk_family_theme(p)
  })

  # Dynamic plot dimensions (shared by display and download)
  # With picks in Tones in the plot, the tones shown (vis_n_tones(),
  # vis_n_first()) set the number of panels.
  plot_height <- reactive({
    facet_mode <- vis_facet_mode()
    combos <- if (identical(facet_mode, "first_tone")) vis_combo_now()
    if (!is.null(vis_dataset()) && facet_mode == "speaker_tone") {
      # The speakers of the tones shown
      d <- vis_dataset(); v <- vis_tone_view()
      if (!is.null(v$pos)) d <- d[as.character(d[[input$tone_var]]) %in% v$shown, , drop = FALSE]
      300 + 100 * length(unique(d[[input$speaker_var]]))
    } else if (!is.null(combos)) {
      200 + 350 * combo_grid(vis_n_first(combos))[2]
    } else {
      600
    }
  })

  # A legend of two or more columns (vis_plan_ncol()) widens the plot by
  # each column after the first, about as wide as its longest key (7 px a
  # character, wide ones two), so that the panel keeps its room
  vis_legend_extra <- function(facet_mode) {
    plan <- vis_colour_plan()
    if (!vis_plan_keyed(plan) || !is.null(vis_compare_col()) || identical(facet_mode, "first_tone"))
      return(0)
    (vis_plan_ncol(plan) - 1L) * (7 * max(nchar(names(plan$cols), type = "width")) + 40)
  }
  plot_width <- reactive({
    facet_mode <- vis_facet_mode()
    combos <- if (identical(facet_mode, "first_tone")) vis_combo_now()
    if (!is.null(vis_dataset()) && facet_mode %in% c("tone", "speaker_tone")) {
      n_tones <- vis_n_tones(vis_dataset(), input$tone_var)
      max(400 + 100 * n_tones, 600) + vis_legend_extra(facet_mode)
    } else if (!is.null(combos)) {
      max(800, 260 + 300 * combo_grid(vis_n_first(combos))[1])
    } else {
      800 + vis_legend_extra(facet_mode)
    }
  })

  # Render the plot in the UI
  output$ggplot_output <- renderPlot({
    current_plot()
  }, height = function() { plot_height() },
     width = function() { plot_width() })

  # Above the plot when the tones shown are more than its 12 colours
  # (vis_colour_plan()). In shades or a gradient, all in one panel: some
  # tones look alike, so it points to the plots with panels (By-first-tone
  # for word tones that split) and to Tones in the plot. In one colour: a
  # number column is most likely a continuous column picked as Tone, as
  # with freshly extracted f0 data that has no tone labels yet; past 40
  # keys, the same pointers.
  output$vis_tone_warning <- renderUI({
    req(vis_plotted(), input$tone_var)
    d <- vis_dataset(); req(d)
    tv <- input$tone_var
    if (!tv %in% names(d)) return(NULL)
    plan <- vis_colour_plan()
    # Up to 12, a colour each; Compare by and the By-first-tone plot colour
    # by their own columns
    if (plan$kind %in% c("palette", "picked", "keys") || !is.null(vis_compare_col())) return(NULL)
    # Each syllable in its own tone's colour: past the 12 colours only
    if (identical(plan$kind, "syllables") && plan$n <= vis_tone_cap) return(NULL)
    facet  <- vis_facet_mode()
    combos <- vis_combo_now()
    if (!is.null(combos) && identical(facet, "first_tone")) return(NULL)
    # Syllables, shades and a gradient: with a panel per tone, no two tones
    # share one
    if (plan$kind %in% c("syllables", "shades", "gradient") && !identical(facet, "none")) return(NULL)
    code <- sprintf("<code>%s</code>", htmltools::htmlEscape(tv))
    menu <- if (vis_word_now()) "Word tones in the plot" else "Tones in the plot"
    # The menu, unless the column looks continuous and nothing is picked
    has_menu <- !is.null(vis_tone_choices_now()) && (!is.numeric(d[[tv]]) || isTRUE(plan$picked))
    # What the plot shows: the tones picked, or the column's values (with
    # word tones, how many word tones they make)
    what <- if (isTRUE(plan$picked))
      sprintf("The <strong>%d</strong> %s picked %s", plan$n_keys,
              if (isTRUE(plan$word)) "word tones" else "tones",
              if (isTRUE(plan$word)) sprintf("have <strong>%d</strong> values,", plan$n) else "are")
    else if (isTRUE(plan$word))
      sprintf("%s has <strong>%d</strong> values in %d word tones,", code, plan$n, plan$n_keys)
    else sprintf("%s has <strong>%d</strong> values,", code, plan$n)
    # The layouts that help: the By-first-tone plot while offered, the
    # By-Tone plot while its panels are not too many (vis_tone_is_cat())
    lay <- c(if (vis_first_ok()) "<strong>By-first-tone</strong>",
             if (vis_tone_is_cat()) "<strong>By-Tone</strong>")
    panels <- if (length(lay)) paste0("the ", paste(lay, collapse = " or "), " plot")
    use <- c(if (length(lay)) sprintf("use %s under Graph options", panels),
             if (has_menu) sprintf("pick fewer tones in <strong>%s</strong>", menu))
    easier <- if (length(use)) sprintf(" For an easier read, %s.", paste(use, collapse = ", or ")) else ""
    msg <- switch(plan$kind,
      syllables = paste0(what, sprintf(" more than the 12 colours of this plot, so each %s takes the colour of its own tone, darker in %s.",
                                       plan$unit, if (identical(plan$n_place, 2L)) paste("the first", plan$unit)
                                                  else paste("earlier", set_unit_plural(plan$unit))),
                         sub(" For an easier read,", " To tell the word tones apart,", easier, fixed = TRUE)),
      shades = paste0(what, sprintf(" more than the 12 colours of this plot, so each word tone takes a shade of its %s's colour.",
                                    plan$last_word), easier),
      gradient = paste0(what, sprintf(" more than the 12 colours of this plot, so the colours follow a gradient and %s next to each other look alike.",
                                      if (isTRUE(plan$word)) "word tones" else "tones"), easier),
      # One colour: a number column (its own count of values), or more keys
      # than a legend holds
      if (is.numeric(d[[tv]]) && !isTRUE(plan$picked))
        sprintf(paste(" The <strong>Tone category</strong> variable %s has <strong>%d</strong> values,",
                      "more than the 12 colours of this plot, so the contours are in one colour.",
                      "It looks like a continuous variable rather than tone categories.",
                      "Pick a categorical tone variable to colour by tone."), code,
                length(unique(d[[tv]])))
      # (the layouts named only while none is drawn)
      else paste0(what, " too many to tell apart in colour, so the contours are in one colour.",
                  if (identical(facet, "none")) easier
                  else if (has_menu) sprintf(" For an easier read, pick fewer tones in <strong>%s</strong>.", menu)))
    tags$div(
      style = paste("background-color: #fff8e1; border-left: 4px solid #e0a800;",
                    "padding: 10px 14px; margin-bottom: 10px; border-radius: 4px;",
                    "color: #7a5d00; font-size: 0.88rem;"),
      icon("triangle-exclamation"),
      HTML(paste0(" ", trimws(msg)))
    )
  })

  # Above the plot when the gap-kept layout leaves out tokens whose time is on
  # another clock than the TextGrid boundaries while other tokens are still
  # drawn. (With none left, the plot itself says why.)
  output$vis_align_warning <- renderUI({
    req(vis_plotted())
    va <- vis_aligned()
    if (is.null(va) || !length(va$clock_msg) || !any(is.finite(va$x))) return(NULL)
    # The count, from the package's message ("... is NA in 3 token(s): ...")
    n_off <- suppressWarnings(as.integer(sub("^.*_tbound is NA in ([0-9]+) token.*$", "\\1",
                                             va$clock_msg)))
    one   <- identical(n_off, 1L)
    tags$div(
      style = paste("background-color: #fff8e1; border-left: 4px solid #e0a800;",
                    "padding: 10px 14px; margin-bottom: 10px; border-radius: 4px;",
                    "color: #7a5d00; font-size: 0.88rem;"),
      icon("triangle-exclamation"), " ",
      tags$strong(if (is.na(n_off)) "Some tokens are not drawn."
                  else sprintf("%s %s not drawn.", count_label(n_off, "token"),
                               n_verb(n_off, "is", "are"))),
      " ", va$clock_msg,
      sprintf(" In sequence (%s_tseq) and Overlaid (%s_t01) draw %s.", va$set, va$set,
              if (one) "it" else "them")
    )
  })

  # Download handler for saving the plot
  output$save_plot_button <- downloadHandler(
    filename = function() {
      paste0("f0_plot_", Sys.Date(), ".png")
    },
    content = function(file) {
      fname <- paste0("f0_plot_", Sys.Date(), ".png")
      ggsave(file, plot = current_plot(),
             width = plot_width() / 100, height = plot_height() / 100,
             dpi = 300, bg = "white")
      showNotification(paste("Plot saved as", fname), type = "message", duration = 4)
    }
  )

  # Toggle visibility of R code block
  code_visible <- reactiveVal(FALSE)

  # A click shows or hides it; the 0 of a button drawn again does neither
  observeEvent(input$show_code_button, {
    if (isTRUE(input$show_code_button > 0)) code_visible(!code_visible())
  })

  output$r_code_output <- renderUI({
    req(code_visible())
    req(input$x_var, input$y_var, input$tone_var, input$speaker_var)

    # Friendly nudge when no plot has been generated yet
    if (!vis_plotted()) {
      return(tags$div(
        style = "background-color: #fff8e1; border-left: 4px solid #e0a800; padding: 12px 14px; margin-top: 12px; border-radius: 4px; color: #555;",
        icon("circle-info"),
        " Click ", tags$strong("Visualise f0 Contours"),
        " first to generate the plot, then the corresponding R code will appear here."
      ))
    }

    # Build the R code string dynamically.
    # Use the actual uploaded filename if known so the snippet visually
    # matches the dataset the plot was drawn from; users may still need
    # to adjust the path to where the file lives on their machine.
    ds_name <- if (!is.null(input$dataset_name) && nzchar(input$dataset_name))
                 paste0(input$dataset_name, ".csv")
               else "your_data.csv"

    # The read, then the Start-page steps dataset() ran (read_data_code(),
    # global.R), so the code starts from the same rows as the plot.
    code_lines <- c(
      "library(tidyverse)",
      "",
      read_data_code(ds_name, start = if (is.null(start_settings)) NULL else start_settings()),
      ""
    )

    # Colour by tone only when it has few enough levels (mirrors the plot),
    # and make tone a factor when the plot does: the colour scale needs one,
    # also for integer tone codes, and facets by tone use its order.
    # With picks in Tones in the plot, the tones shown count, as in the plot.
    view       <- vis_tone_view()
    cmp        <- vis_compare_col()
    facet_mode <- vis_facet_mode()
    # Past 12 tones, the plan's colours (vis_colour_plan()), as in the plot
    plan <- vis_colour_plan()
    cbt  <- is.null(vis_dataset()) || plan$kind != "one"
    # By-first-tone plot: panels and colours from columns made below, as in
    # the plot (current_plot())
    combos <- if (identical(facet_mode, "first_tone") && !is.null(vis_dataset()))
      vis_combo_now()
    keyed  <- !is.null(vis_dataset()) && vis_plan_keyed(plan) && is.null(combos) && is.null(cmp)
    by_syl <- keyed && identical(plan$kind, "syllables")
    by_key <- keyed && isTRUE(plan$word) && !by_syl
    if (!is.null(combos) || !is.null(cmp)) cbt <- TRUE
    tone_now <- if (!is.null(vis_dataset())) vis_dataset()[[input$tone_var]]
    if (is.null(vis_dataset()) || vis_factor_tone(input, vis_tone_coloured(plan, combos, cmp), facet_mode)) {
      code_lines <- c(code_lines,
        "# Convert tone category to factor",
        tone_factor_code(input$tone_var, tone_now),
        ""
      )
    }

    # Landmark alignment, mirroring the displayed plot: the same
    # normalise_time_landmarks() call, on dat.
    align_by <- input$vis_align_by
    tok_code <- if (!is.null(vis_dataset())) vis_join_col(vis_dataset()) else NULL
    aligned  <- !is.null(align_by) && nzchar(align_by) && align_by != "__none__" &&
                !is.null(vis_dataset()) && !is.null(tok_code) &&
                all(c(paste0(align_by, "_start"), paste0(align_by, "_end")) %in% names(vis_dataset()))
    x_code <- input$x_var; x_lab_code <- input$x_var
    seqL <- FALSE; n_seg <- NA_integer_
    # The code's own columns, aligned_x and grp, under a name no column of
    # the data has (aligned_x2, ...), so that a column of the user's, such
    # as a grp picked in Compare by, is not overwritten
    free_name <- function(base) {
      taken <- names(vis_dataset()); nm <- base; k <- 1L
      while (nm %in% taken) { k <- k + 1L; nm <- paste0(base, k) }
      nm
    }
    ax_col <- free_name("aligned_x"); grp_col <- free_name("grp")
    key_col <- free_name("word_tone"); syl_col <- free_name("own_tone")
    col_code <- if (!is.null(cmp)) cmp else if (!is.null(combos)) "last_tone"
                else if (by_syl) syl_col else if (by_key) key_col else input$tone_var
    if (aligned) {
      ic <- paste0(align_by, "_i")
      layout <- vis_layout(input$vis_align_layout, ic, names(vis_dataset()))
      seqL  <- layout != "overlay"
      span_f0 <- vis_span_f0(vis_dataset())
      q <- function(x) encodeString(x, quote = '"')
      code_lines <- c(code_lines,
        if (layout == "boundary") c(
          sprintf("# The %s in sequence, gap kept: 0 at the token's first f0, the TextGrid",
                  vis_unit(align_by, TRUE)),
          "# boundaries at 1, 2, ... and the token's last f0 at the end",
          sprintf("# (rows with f0 in column %s). Rows before the first f0 or after the last", q(span_f0)),
          "# are NA and left out.")
        else c(
          if (layout == "sequential") c(
            sprintf("# The %s in sequence: %s 1 at 0 to 1, %s 2 at 1 to 2, and so on,",
                    vis_unit(align_by, TRUE), vis_unit(align_by), vis_unit(align_by)),
            "# each from its first f0 to its last")
          else
            sprintf("# Time within each %s: 0 at its first f0 and 1 at its last f0", vis_unit(align_by)),
          sprintf("# (rows with f0 in column %s). Rows before the first f0 or after the last", q(span_f0)),
          sprintf("# are NA and left out, and so are %s with f0 at fewer than two times.",
                  vis_unit(align_by, TRUE))),
        sprintf("al <- shinytone::normalise_time_landmarks(dat, time = %s, set = %s,",
                q(input$x_var), q(align_by)),
        sprintf("                                          f0 = %s, token = %s)",
                q(span_f0), q(tok_code)),
        sprintf("dat$%s <- al[[%s]]", ax_col, q(vis_layout_col(align_by, layout))),
        sprintf("dat <- dat[is.finite(dat$%s), ]", ax_col))
      # The plot's line groups (vis_line_groups()): voiced_run only when the
      # plot data have it, and so does dat, which repeats the Start page's
      # removal (or reads a file that already has the column).
      grp_cols <- vis_grp_cols(names(vis_dataset()), tok_code, part = ic)
      per <- c(if (ic %in% grp_cols) paste(align_by, "part"),
               if ("voiced_run" %in% grp_cols) "voiced run")
      code_lines <- c(code_lines,
        if (length(per))
          paste0("# One line per token, ", paste(per, collapse = " and "),
                 if ("voiced_run" %in% grp_cols) ",\n# so a line breaks where voiced_run marks a gap"),
        if (length(grp_cols) == 1) paste0("dat$", grp_col, " <- dat$", tok_code)
        else paste0("dat$", grp_col, " <- paste(", paste0("dat$", grp_cols, collapse = ", "), ")"))
      code_lines <- c(code_lines, "")
      x_code     <- ax_col
      x_lab_code <- vis_align_lab(align_by, layout, dash = "-")
      # The parts drawn, as in the plot (vis_n_parts()): those of the rows
      # kept, also by the tones picked
      if (seqL) {
        va    <- vis_aligned()
        keep  <- if (is.null(va$x)) TRUE else is.finite(va$x)
        if (!is.null(view$pos))
          keep <- keep & as.character(vis_dataset()[[input$tone_var]]) %in% view$shown
        n_seg <- vis_n_parts(vis_dataset(), ic, keep)
      }
    }

    # The tones picked, after the alignment, as in the plot. Six labels to a
    # line, so that a long list reads down the page.
    if (!is.null(view$pos)) {
      e <- encodeString(view$shown, quote = '"')
      rows <- vapply(split(e, ceiling(seq_along(e) / 6)), paste, "", collapse = ", ")
      pre  <- sprintf("dat <- dat[dat$%s %%in%% c(", input$tone_var)
      code_lines <- c(code_lines,
        sprintf("# Only the %s picked in %s",
                if (vis_word_now()) "word tones" else "tones",
                if (vis_word_now()) "Word tones in the plot"
                else "Tones in the plot"),
        paste0(pre, paste(rows, collapse = paste0(",\n", strrep(" ", nchar(pre)))), "), ]"),
        "")
    }
    if (!is.null(combos))
      code_lines <- c(code_lines, combo_code_lines(combos, input$tone_var), "")
    # Compare by: its values as a factor, in the plot's colour order, from
    # every row
    cmp_lv <- if (!is.null(cmp)) vis_compare_levels(vis_dataset()[[cmp]])
    if (!is.null(cmp))
      code_lines <- c(code_lines,
        sprintf("# Compare by %s: one colour per value, in a panel per tone", cmp),
        sprintf("dat$%s <- factor(dat$%s, levels = %s)", cmp, cmp, code_vector(cmp_lv)),
        "")
    # Past 12 tones: the plan's colours by name, and with word tones a
    # column of them, as in the plot
    if (keyed) {
      what <- if (isTRUE(plan$word)) "word tone" else "tone"
      code_lines <- c(code_lines,
        switch(plan$kind,
          keys     = if (isTRUE(plan$word)) "# One colour per word tone, the same for each of its syllables"
                     else "# One colour per tone, by name (a blank label is drawn grey)",
          syllables = c(sprintf("# More than 12 tones: each %s in the colour of its own tone,", plan$unit),
                        sprintf("# darker in the first %s (a blank label is drawn grey)", plan$unit)),
          shades   = c(sprintf("# More than 12 tones: each word tone in a shade of its %s's colour,",
                               plan$last_word),
                       "# dark to light by the tone before it"),
          gradient = sprintf("# More than 12 tones: one colour per %s along a gradient, in tone order", what)),
        named_cols_code("tone_cols", plan$cols),
        if (by_key)
          sprintf('dat$%s <- factor(sub("_[0-9]+$", "", dat$%s), levels = names(tone_cols))',
                  key_col, input$tone_var),
        if (by_syl) {
          si <- vis_syl_info()
          c(sprintf("# Each %s's tone and place, by %s", plan$unit,
                    if (is.null(si$by)) "label" else paste("label and", si$by)),
            named_cols_code("own_of", si$of),
            sprintf("dat$%s <- factor(unname(own_of[%s]), levels = names(tone_cols))", syl_col,
                    if (is.null(si$by)) sprintf("as.character(dat$%s)", input$tone_var)
                    else sprintf("paste(dat$%s, dat$%s)", input$tone_var, si$by)))
        },
        "")
    }
    code_lines <- c(code_lines, "# Create the plot")
    if (cbt) {
      code_lines <- c(code_lines,
        paste0('p <- ggplot(dat, aes(x = ', x_code, ', y = ', input$y_var, ', color = ', col_code, ')) +'))
    } else {
      code_lines <- c(code_lines,
        paste0("# Tone variable '", input$tone_var, "' has too many values to colour by; using one colour."),
        paste0('p <- ggplot(dat, aes(x = ', x_code, ', y = ', input$y_var, ')) +'))
    }
    if (seqL && is.finite(n_seg) && n_seg > 1) {
      code_lines <- c(code_lines,
        paste0('  geom_vline(xintercept = 1:', n_seg - 1, ', linetype = "dashed", colour = "grey75") +'))
    }
    if (aligned && !is.null(tok_code)) {
      code_lines <- c(code_lines,
        if (cbt) sprintf('  geom_line(aes(group = %s), alpha = 0.45, linewidth = 0.4) +', grp_col)
        else     sprintf('  geom_line(aes(group = %s), colour = "#3b8a6e", alpha = 0.4, linewidth = 0.4) +',
                         grp_col))
    }
    code_lines <- c(code_lines,
      if (cbt) "  geom_point(alpha = 0.75) +"
      else     '  geom_point(colour = "#3b8a6e", alpha = 0.6) +')
    # Named colours, so that each tone or value keeps its own (as in the plot)
    named_cols <- function(lv, cols)
      paste0("c(", paste0(encodeString(lv, quote = '"'), " = \"", cols, "\"", collapse = ", "), ")")
    if (!is.null(cmp)) code_lines <- c(code_lines,
      paste0('  scale_color_manual(values = ',
             named_cols(cmp_lv, vis_compare_palette[seq_along(cmp_lv)]), ') +'))
    else if (!is.null(combos)) code_lines <- c(code_lines,
      paste0('  scale_color_manual(values = ', combo_cols_code(attr(combos, "last_levels")),
             ', na.value = "', vis_no_key_col, '") +'))
    else if (keyed) code_lines <- c(code_lines,
      sprintf('  scale_color_manual(values = tone_cols, na.value = "%s") +', vis_no_key_col),
      sprintf('  guides(color = guide_legend(ncol = %d, %soverride.aes = list(alpha = 1))) +',
              vis_plan_ncol(plan), if (!is.null(plan$grid)) "byrow = TRUE, " else ""))
    else if (cbt && !is.null(view$pos)) code_lines <- c(code_lines,
      paste0('  scale_color_manual(values = ',
             named_cols(names(vis_view_cols(view)), vis_view_cols(view)), ') +'))
    else if (cbt) code_lines <- c(code_lines,
      paste0('  scale_color_manual(values = c(',
             paste0('"', vis_tone_palette, '"', collapse = ", "), ')) +'))
    col_title <- vis_legend_title(plan, combos, cmp, keyed)
    code_lines <- c(code_lines,
      if (cbt) paste0('  labs(x = "', x_lab_code, '", y = "', f0_axis_label(input$y_var), '", color = ',
                      encodeString(col_title, quote = '"'), ')')
      else     paste0('  labs(x = "', x_lab_code, '", y = "', f0_axis_label(input$y_var), '")'))
    if (seqL && is.finite(n_seg)) {
      code_lines <- c(code_lines,
        paste0('p <- p + scale_x_continuous(breaks = seq(0.5, ', n_seg - 0.5, ', by = 1),'),
        paste0('                            labels = paste(', q(vis_unit(align_by)), ', 1:', n_seg, '))'))
    }

    if (facet_mode == "tone") {
      code_lines <- c(code_lines,
        "",
        "# Add faceting by tone",
        paste0('p <- p + facet_wrap(~ ', input$tone_var, ')')
      )
    } else if (facet_mode == "speaker_tone") {
      code_lines <- c(code_lines,
        "",
        "# Add faceting by speaker and tone",
        paste0('p <- p + facet_grid(', input$speaker_var, ' ~ ', input$tone_var, ')')
      )
    } else if (!is.null(combos)) {
      code_lines <- c(code_lines,
        "",
        sprintf("# One panel per %s",
                if (identical(attr(combos, "n_syl"), 2L)) "tone of the first syllable"
                else "tones of the syllables before the last"),
        sprintf("p <- p + facet_wrap(~ first_tone, ncol = %d)", combo_grid(vis_n_first(combos))[1])
      )
    }

    code_lines <- c(code_lines,
      "",
      "p",
      "",
      "# If you would like to save it as a PNG",
      paste0('ggsave("my_plot.png", plot = p, width = ', plot_width() / 100, ', height = ', plot_height() / 100, ', dpi = 300)')
    )

    code_text <- paste(code_lines, collapse = "\n")

    tagList(
      tags$p(style = "text-align: center; color: #999; font-style: italic; margin-top: 8px;",
             icon("arrow-down"), " Scroll down to see the R code"),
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
