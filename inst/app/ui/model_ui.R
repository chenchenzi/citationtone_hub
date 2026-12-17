###############################################
# Model: Polynomials tab — Legendre polynomial fitting per token
###############################################

# -----------------------------------------------------------------------------
# model_next_code_text(): the code under "Next steps (optional)" in Show R
# code, for steps 1 to 4 of the "Next steps with the coefficients" box. It
# runs after the tab's own code, from its `results` and `dat`, and the app
# runs none of it. A plain function of the tab's picks and of `d`, the fit's
# table (one row per token), so tests can call it without a session. The
# rules read the rows of `d` with every value the models use:
# * Speakers. (1 | speaker) with 2 or more. (1 | speaker:tone) with 3 or
#   more, the threshold of GCA's speaker-by-tone term: without it, a test of
#   speaker groups is far too liberal and the tone tests too.
# * Item. The tone tests need a random intercept for the word, an item in a
#   tone. With items nested in tones (each word carries one tone) that is
#   (1 | item). With items that occur in more than one tone (a syllable
#   read in every tone) it is (1 | item:tone): a syllable's own effect,
#   which (1 | item) takes, cancels out of the tone contrasts. A term is
#   left out when it cannot be told apart from tone (one item or one word
#   per tone) or there is one item.
# * A term whose every level is one token would be the token itself (lmer
#   stops: as many levels as tokens), so it is left out. With no random
#   term left, lm().
# * Step 4 (LDA) leaves out one speaker and one word at a time, so its
#   accuracy is for speakers and words it has not seen. One speaker: one
#   word at a time. No item, or a tone with a single word (leaving out the
#   word would leave out the tone): one speaker at a time. Neither: one
#   token at a time. A training set with fewer than two tones cannot train
#   an LDA: it guesses its one tone, and a token left unlabelled counts as
#   wrong.
# * Fewer than two tones: no steps 3 and 4.
# `time_prenorm`: the time column is used as it is (already on 0 to 1), which
# changes what 0 and 1 are on step 2's time axis.
# -----------------------------------------------------------------------------
model_next_code_text <- function(d, token, f0, time, speaker, tone, item = NULL,
                                 degree = 2, time_prenorm = FALSE) {
  degree <- as.integer(degree)
  cn <- paste0("c", 0:degree)
  q  <- function(x) encodeString(x, quote = '"')
  # A column name as R code: in backticks unless it is syntactic
  b  <- function(x) if (identical(make.names(x), x)) x else paste0("`", x, "`")
  L  <- function(...) paste0(..., "\n")
  # A comment, wrapped at 76 characters. nb() keeps a span on one line.
  nb <- function(x) gsub(" ", "\u00a0", x, fixed = TRUE)
  cm <- function(...) paste0(gsub("\u00a0", " ", strwrap(paste0(...), width = 74, prefix = "# "),
                                  fixed = TRUE), "\n", collapse = "")
  num_word <- c("One", "Two", "Three", "Four")[degree + 1]

  # The rows the models use: a value in every column they read
  keep <- rep(TRUE, nrow(d))
  for (v in intersect(c(speaker, tone, item, cn), names(d))) {
    x <- d[[v]]
    keep <- keep & (if (is.numeric(x)) is.finite(x) else !is.na(x) & nzchar(trimws(as.character(x))))
  }
  d <- d[keep, , drop = FALSE]
  # One row per token, also when `d` is the data (one row per f0 sample),
  # so the counts of tokens below hold
  if (token %in% names(d)) d <- d[!duplicated(d[[token]]), , drop = FALSE]
  n_spk   <- length(unique(d[[speaker]]))
  n_tones <- length(unique(d[[tone]]))
  # Whether a level of these columns has 2 or more tokens. If none has, the
  # term would be the token itself.
  multi <- function(...) any(table(do.call(paste, c(list(...), sep = "\r"))) >= 2)
  sp_term <- n_spk >= 2 && multi(d[[speaker]])
  st_term <- n_spk >= 3 && multi(d[[speaker]], d[[tone]])
  has_item <- !is.null(item) && item %in% names(d)
  it_term <- wt_term <- lda_item <- FALSE
  if (has_item) {
    it <- unique(data.frame(i = as.character(d[[item]]), t = as.character(d[[tone]])))
    n_items  <- length(unique(it$i))
    nested   <- !anyDuplicated(it$i)     # each item carries one tone
    per_tone <- table(it$t)              # words (items in a tone) per tone
    words_ok <- any(per_tone >= 2)       # else word and tone are the same
    # (1 | item), the word when items are nested in tones. Items that cross
    # tones get it whatever the words per tone: it is the syllable.
    it_term  <- n_items >= 2 && (!nested || words_ok) && multi(d[[item]])
    # (1 | item:tone), the word when items cross tones
    wt_term  <- !nested && words_ok && multi(d[[item]], d[[tone]])
    lda_item <- n_items >= 2 && all(per_tone >= 2)
  }
  tv <- b(tone); sv <- b(speaker); iv <- if (has_item) b(item)

  tone_line <- if (tone_needs_levels(d[[tone]]))
    L("results$", tv, " <- factor(results$", tv, ", levels = shinytone::sort_tones(results$", tv, "))")
  else L("results$", tv, " <- as.factor(results$", tv, ")")
  head <- paste0(
    L("# ==== Next steps with the coefficients (optional) ===="),
    L("# Run this after the code above. It starts from `results` (one row per"),
    L("# token) and `dat`. The app runs none of these steps."),
    L(""),
    L("library(ggplot2)"),
    L("# Tone as categories, not numbers, in the app's order"),
    tone_line, L(""))

  # ---- Step 1 ----
  step1 <- if (has_item) paste0(
    L("# ---- Step 1. Check each word's mean coefficients ----"),
    L("# A word that sits among another tone's words may be read with that tone,"),
    L("# or labelled wrongly. Look at its tokens in Curate, faceted by item."),
    L("item_means <- results %>%"),
    L("  group_by(", iv, ", ", tv, ") %>%"),
    L("  summarise(across(c(c0, c1), ~ mean(.x, na.rm = TRUE)), .groups = \"drop\")"),
    L("ggplot(item_means, aes(x = c1, y = c0, colour = ", tv, ", label = ", iv, ")) +"),
    L("  geom_text(size = 5, key_glyph = \"point\") +             # each word at its mean"),
    L("  labs(x = \"c1 (slope)\", y = \"c0 (mean level)\") +"),
    L("  theme_bw(base_size = 16)"), L(""))
  else paste0(
    L("# ---- Step 1. Check each word's mean coefficients ----"),
    L("# Step 1 needs an Item column. Choose it in the sidebar and fit again."), L(""))

  # ---- Step 2 ----
  # What 0 and 1 are on the time axis: each token's first and last f0 (the
  # fit's rescale, and token_t01 or a <tier>_t01 from Normalise), or the
  # column's own 0 and 1 when it is used as it is.
  if (!isTRUE(time_prenorm) || grepl("_t01$", time)) {
    x_note <- "x from -1 (first f0) to 1 (last f0)"
    x_lab  <- "Normalised time (0 = first f0, 1 = last f0)"
  } else if (identical(time, "time_prop")) {
    x_note <- "x from -1 to 1, the first and last frames of the extracted region"
    x_lab  <- "Normalised time (0 and 1 = first and last frames of the region)"
  } else {
    x_note <- paste0("x from -1 to 1, ", time, " from 0 to 1")
    x_lab  <- paste0(time, " (0 to 1, used as it is)")
  }
  terms <- c("c0", "c1 * x", "c2 * (3 * x^2 - 1) / 2", "c3 * (5 * x^3 - 3 * x) / 2")[seq_len(degree + 1)]
  step2 <- paste0(
    L("# ---- Step 2. See the shapes ----"),
    L("# Solid lines are each tone's mean contour, rebuilt from its mean"),
    L("# coefficients. Dashed lines are the observed mean contours, as in"),
    L("# Summarise. Where they part, the degree misses part of that tone's shape."),
    if (degree == 3) L("# Degree 3 is the highest here; Model: GAMM can follow more complex shapes."),
    L("means <- results %>%"),
    L("  group_by(", tv, ") %>%"),
    L("  summarise(across(c(", paste(cn, collapse = ", "), "), ~ mean(.x, na.rm = TRUE)))"),
    cm("Each tone's curve at 21 points, ", x_note),
    L("rebuilt <- merge(means, data.frame(x = seq(-1, 1, length.out = 21))) %>%"),
    L("  mutate(time = (x + 1) / 2,                     # back to 0-1"),
    L("         f0   = ", paste(terms, collapse = " + "), ")"),
    L("observed <- shinytone::compute_mean_contour(dat, token = ", q(token), ", f0 = ", q(f0), ","),
    L("                                            time = ", q(time), ", tone = ", q(tone), ")"),
    if (tone != "tone") L("names(observed)[names(observed) == \"tone\"] <- ", q(tone)),
    L("observed$", tv, " <- factor(observed$", tv, ", levels = levels(results$", tv, "))"),
    L("ggplot(rebuilt, aes(x = time, y = f0, colour = ", tv, ")) +"),
    L("  geom_line(data = observed, aes(y = f0_predicted), linetype = \"dashed\") +"),
    L("  geom_line(linewidth = 1.2) +"),
    L("  labs(x = ", q(x_lab), ", y = ", q(f0), ") +"),
    L("  theme_bw(base_size = 16)"), L(""))

  if (n_tones < 2)
    return(paste0(head, step1, step2, L("# Steps 3 and 4 need at least two tones.")))

  # ---- Step 3 ----
  s_t <- paste0("(1 | ", sv, ")")
  st_t <- paste0("(1 | ", sv, ":", tv, ")")
  i_t <- paste0("(1 | ", iv, ")")
  w_t <- paste0("(1 | ", iv, ":", tv, ")")
  use <- c(sp_term, st_term, it_term, wt_term)
  re  <- c(s_t, st_t, i_t, w_t)[use]
  re_label <- c("for speaker", "for speaker by tone", "for item", "for item by tone")[use]
  mixed   <- length(re) > 0
  rhs     <- paste(c(tv, re), collapse = " + ")
  fit_fun <- if (mixed) "lmer" else "lm"
  df_args <- if (mixed) "lmer.df = \"satterthwaite\", lmerTest.limit = Inf" else NULL
  and_list <- function(x) if (length(x) < 2) x else
    paste0(paste(x[-length(x)], collapse = ", "), " and ", x[length(x)])
  # A term left out because each of its levels is one token
  once <- function(lead, term)
    cm(lead, ", so ", nb(term), " would be the token itself. The models leave it out.")
  spk_note <- if (n_spk == 1)
    cm("There is one speaker, so the models have no speaker terms, and the tests are for ",
       "this speaker only.")
  else if (!sp_term) once("Each speaker has one token here", s_t)
  else if (n_spk == 2)
    cm("With two speakers the models leave ", nb(st_t), " out, so the tests are for these ",
       "two speakers only.")
  else if (!st_term) once("Each speaker says each tone once here", st_t)
  item_note <- if (!has_item)
    cm("No Item column is chosen, so the models have no ", nb("(1 | item)"), ". Choose one ",
       "in the sidebar and fit again. Without it, the standard errors can be much too small.")
  else if (n_items < 2)
    cm("Every token here is the same item, so the models leave ", nb(i_t), " out, and the ",
       "tests compare tones on this item only.")
  else if (nested && !words_ok)
    cm("Each tone has one item here, so item and tone cannot be told apart. The models ",
       "leave ", nb(i_t), " out, and the tests compare these items, not tones in general.")
  else if (nested && !it_term) once("Each item occurs once here", i_t)
  else if (nested)
    cm("Keep ", nb(i_t), ". Without it, the standard errors can be much too small.")
  else if (!words_ok)
    cm("Items occur in more than one tone, but each tone has one word (one item in that ",
       "tone), so word and tone cannot be told apart. The models leave ", nb(w_t), " out, ",
       "and the tests compare these words, not tones in general.")
  else if (!wt_term) once("Each word (an item in a tone) occurs once here", w_t)
  else
    cm("Items occur in more than one tone, so a word is an item in a tone, and ", nb(w_t),
       " is the word. Keep it. Without it, the standard errors can be much too small. ",
       nb(i_t), " takes what an item shares across its tones, which cancels out of the ",
       "tone contrasts.")
  # A model formula in a comment, broken before a term that would run past
  # 76 characters
  fwrap <- function(x) {
    parts <- strsplit(x, " + ", fixed = TRUE)[[1]]
    out <- paste0("#   ", parts[1])
    for (p in parts[-1]) {
      n <- length(out)
      if (nchar(out[n]) + nchar(p) + 5 > 76)
        out <- c(out[-n], paste0(out[n], " +"), paste0("#     ", p))
      else out[n] <- paste0(out[n], " + ", p)
    }
    paste0(out, "\n", collapse = "")
  }
  step3 <- paste0(
    L("# ---- Step 3. Compare tones with one ", if (mixed) "mixed " else "",
      "model per coefficient ----"),
    if (mixed) cm("Tone is the fixed effect, with random intercepts ", and_list(re_label),
                  " (Xu & Zhang, 2024).",
                  if (st_term) paste0(" The speaker by tone term lets each speaker say ",
                                      "each tone a little differently.")),
    spk_note,
    item_note,
    if (!mixed) cm("With no random term left, these are plain linear models."),
    if (mixed) paste0(
      cm("lmerTest loads lme4 and gives the Satterthwaite degrees of freedom used below. ",
         "emmeans does the tests."),
      if (sp_term)
        cm("If a model reports a singular fit, a random term is estimated as 0. For c0 ",
           "that is expected for speaker when f0 is relative to each speaker's mean."),
      L("library(lmerTest)"))
    else cm("Needs emmeans."),
    L("library(emmeans)"),
    paste0(L("m_", cn, " <- ", fit_fun, "(", cn, " ~ ", rhs, ", data = results)"), collapse = ""),
    L("models <- list(", paste0(cn, " = m_", cn, collapse = ", "), ")"),
    L("# Do the tones differ? One F test per coefficient"),
    if (mixed) L("tests <- lapply(models, joint_tests,\n                ", df_args, ")")
    else L("tests <- lapply(models, joint_tests)"),
    L("tests"),
    L("# ", num_word, " coefficients give ", tolower(num_word), " tests. Adjust for that (Holm)."),
    L("p.adjust(sapply(tests, function(x) x$p.value[x$`model term` == ", q(tone), "]),"),
    L("         method = \"holm\")"),
    cm("Which tones differ? Mean of each coefficient by tone, and every pair of tones ",
       "(Tukey-adjusted).", if (mixed) " Check that the output names the Satterthwaite method."),
    if (mixed) L("lapply(models, emmeans, pairwise ~ ", tv, ",\n       ", df_args, ")")
    else L("lapply(models, emmeans, pairwise ~ ", tv, ")"),
    if (st_term) paste0(
      L("# To compare dialects or speaker groups, use this model:"),
      fwrap(paste0("c1 ~ ", tv, " * group + ", paste(re, collapse = " + "))),
      cm("Without ", nb(st_t), " the group test is far too liberal. With few speakers per ",
         "group, treat it with caution.")),
    L(""))

  # ---- Step 4 ----
  by <- if (n_spk >= 2 && lda_item) "speaker_word" else if (n_spk >= 2) "speaker"
        else if (lda_item) "word" else "token"
  feats <- paste(cn, collapse = " + ")
  why <- switch(by,
    speaker_word = paste0("It is trained without one speaker and one word, then labels that ",
                          "speaker's tokens of that word, for every speaker and word in turn. ",
                          "So the accuracy is for speakers and words it has not seen."),
    speaker = if (!has_item)
                paste0("No Item column is chosen, so it leaves out one speaker at a time, ",
                       "and the accuracy is for words the model has seen.")
              else paste0("A tone has only one word here, and leaving out that word would ",
                          "leave out the tone. So it leaves out one speaker at a time, and ",
                          "the accuracy is for these words."),
    word = paste0("There is one speaker, so it leaves out one word at a time. The ",
                  "accuracy is for words it has not seen, from this speaker."),
    token = paste0("With one speaker and ", if (has_item) "a tone with only one word"
                   else "no Item column", ", it leaves out one token at a time. The ",
                   "accuracy is for this speaker and these words."))
  loop_fit <- function(indent)
    paste0(L(indent, "train <- droplevels(d[", if (by == "speaker_word") "d$" else "!test",
             if (by == "speaker_word") paste0(sv, " != s & d$", iv, " != w") else "", ", ])"),
           L(indent, "if (nlevels(train$", tv, ") < 2) {   # LDA needs two tones to learn"),
           L(indent, "  pred[test] <- levels(train$", tv, ")[1]   # its one tone, or none"),
           L(indent, "  next"),
           L(indent, "}"),
           L(indent, "fit   <- MASS::lda(", tv, " ~ ", feats, ", data = train)"),
           L(indent, "pred[test] <- as.character(predict(fit, d[test, ])$class)"))
  lda_code <- switch(by,
    speaker_word = paste0(
      L("for (s in unique(d$", sv, ")) {"),
      L("  for (w in unique(d$", iv, ")) {"),
      L("    test <- d$", sv, " == s & d$", iv, " == w"),
      L("    if (!any(test)) next"),
      loop_fit("    "),
      L("  }"),
      L("}")),
    speaker = paste0(
      L("for (s in unique(d$", sv, ")) {"),
      L("  test <- d$", sv, " == s"),
      loop_fit("  "),
      L("}")),
    word = paste0(
      L("for (w in unique(d$", iv, ")) {"),
      L("  test <- d$", iv, " == w"),
      loop_fit("  "),
      L("}")),
    token = L("pred <- MASS::lda(", tv, " ~ ", feats, ", data = d, CV = TRUE)$class"))
  step4 <- paste0(
    L("# ---- Step 4. Classify the tones from their coefficients ----"),
    cm("Linear discriminant analysis (LDA) labels each token's tone from its ",
       "coefficients. ", why, " It is the accuracy of this one classifier, not a ",
       "measure of how far apart the tones are. MASS comes with R."),
    L("d <- na.omit(results[, c(",
      paste(q(c(if (by %in% c("speaker_word", "speaker")) speaker, tone,
                if (by %in% c("speaker_word", "word")) item, cn)), collapse = ", "), ")])"),
    L("d$", tv, " <- droplevels(d$", tv, ")"),
    if (by != "token") paste0(
      cm("Filled in below. A tone missing from a training set is dropped from it, ",
         "so that set's model never predicts it. A set left with one tone predicts that ",
         "tone. A token whose set is empty stays unlabelled (NA) and counts as wrong."),
      L("pred <- factor(rep(NA, nrow(d)), levels = levels(d$", tv, "))")),
    lda_code,
    if (by == "token" && any(table(d[[tone]]) == 1))
      cm("A tone with one token cannot be learned once that token is left out. Its ",
         "label is then NA, and counts as wrong."),
    L("acc    <- mean(!is.na(pred) & pred == d$", tv, ")  # share labelled correctly"),
    L("chance <- max(table(d$", tv, ")) / nrow(d)         # always guessing the commonest tone"),
    L("c(accuracy = acc, chance = chance)"),
    L("conf <- table(labelled = d$", tv, ", predicted = pred, useNA = \"ifany\")"),
    L("conf"),
    L("ggplot(as.data.frame(conf), aes(x = predicted, y = labelled, fill = Freq)) +"),
    L("  geom_tile(colour = \"white\") +"),
    L("  geom_text(aes(label = Freq), size = 5) +"),
    L("  scale_y_discrete(limits = rev) +"),
    L("  scale_fill_gradient(low = \"white\", high = \"#78c2ad\", guide = \"none\") +"),
    L("  labs(x = \"Predicted tone\", y = \"Labelled tone\","),
    L("       title = sprintf(\"Correct %.0f%%, chance %.0f%%\","),
    L("                       100 * acc, 100 * chance)) +"),
    "  theme_bw(base_size = 16)")

  paste0(head, step1, step2, step3, step4)
}

model_ui <- function(input, output, session, dataset, normalised_data, curated_data = NULL, cluster_data = NULL,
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
  model_multi_axis <- function(tv, tok, df) {
    is.character(tv) && length(tv) == 1 && grepl("_(t01|tseq|tbound)$", tv) &&
      !identical(tv, "token_t01") && !identical(t01_parts(df, tv, tok), 1L)
  }

  # On a landmark (multisyllabic) time axis, per-token Legendre coefficients stop
  # being interpretable, so just nudge to GAMM. Which of _t01, _tseq and
  # _tbound to use is handled on the GAMM tab, where it actually matters.
  output$model_multisyl_note <- renderUI({
    tv <- input$model_time_var
    if (is.null(tv) || !grepl("_(tseq|tbound|t01)$", tv)) return(NULL)
    if (!model_multi_axis(tv, input$model_token_var,
                          tryCatch(active_data(), error = function(e) NULL))) return(NULL)
    tags$div(
      style = paste("background-color:#fff8e1; border-left:4px solid #e0a800;",
                    "padding:10px 14px; margin:8px 0; border-radius:4px;",
                    "color:#7a5d00; font-size:0.9rem;"),
      tags$span(style = "color:#e0a800;", icon("wand-magic-sparkles")),
      " Are you modelling a multisyllabic time axis? Polynomial/GCA coefficients here summarise single-syllable shapes; for multisyllabic words, consider GAMM for these contours.")
  })

  # The amber notice (edge_f0_line(), global.R): tokens whose f0 does not
  # reach 0 or 1 on a time column the fit uses as it is. Never on the real
  # time column, which the fit rescales from each token's first f0 to its
  # last. One reactive, shared by the notice and the blue note below.
  model_edges <- reactive({
    edge_f0_line(tryCatch(active_data(), error = function(e) NULL),
                 input$model_token_var, input$model_f0_var, input$model_time_var)
  })

  # The fit's own check (resolve_time_norm()): a time column that is already
  # proportional ([0, 1] per token) is mapped onto the Legendre domain with the
  # fixed 2t - 1 transform instead of a per-token rescale, so say so before the
  # user clicks Fit. *_t01 and time_prop are recognised by name (with every
  # value in [0, 1]), so removing rows does not flip this note. A <set>_t01,
  # <set>_tseq or <set>_tbound with several parts per token gets the nudge
  # above instead.
  output$model_timenorm_note <- renderUI({
    tv  <- input$model_time_var
    tok <- input$model_token_var
    if (is.null(tv) || is.null(tok)) return(NULL)
    df <- tryCatch(active_data(), error = function(e) NULL)
    if (is.null(df) || !all(c(tv, tok) %in% names(df))) return(NULL)
    if (model_multi_axis(tv, tok, df)) return(NULL)
    if (!time_already_normalised(df[[tv]], df[[tok]], name = tv)) return(NULL)
    by_name <- grepl("_t01$", tv) || tv == "time_prop"
    why <- if (by_name) "its name marks a 0&ndash;1 axis, and every value lies in that range"
           else "every value lies in that range and a typical token covers most of it; some tokens may cover less"
    tags$div(
      style = paste("background-color:#e8f5f0; border-left:4px solid #78c2ad;",
                    "padding:10px 14px; margin:8px 0; border-radius:4px;",
                    "color:#2a7a5a; font-size:0.9rem;"),
      icon("circle-info"),
      HTML(sprintf(" <code>%s</code> %s already on 0&ndash;1 (%s). The fit maps it onto the Legendre domain with the fixed transform 2&thinsp;t&nbsp;&minus;&nbsp;1, so 0 and 1 stay where the column puts them%s. To rescale each token from its first f0 to its last instead, call <code>fit_polynomial(..., time_normalised = \"no\")</code> in R.",
                 tv, if (by_name) "is" else "looks", why,
                 t01_where(tv, !is.null(model_edges())))))
  })

  output$model_track_edges <- renderUI(model_edges())

  # The Normalise step in the exported code's data-source note. The time
  # columns there need the f0 (Hz) and token columns that tab used, since
  # each token, or each part of a tier, runs from its first f0 to its last.
  # A time column the data had before Normalise gets the general line.
  norm_time_lines <- function(time_var, token_var, before = NULL) {
    q <- function(x) encodeString(x, quote = '"')
    made <- !time_var %in% names(before)
    if (made && identical(time_var, "token_t01")) {
      c("# token_t01, made with the time, token and f0 (Hz) columns that tab used:",
        sprintf('#   dat <- shinytone::normalise_time_token(dat, "<time>", %s,', q(token_var)),
        '#                                          f0 = "<f0 (Hz)>")')
    } else if (made && grepl("_(t01|tseq|tbound)$", time_var)) {
      c(sprintf("# %s, made with the time, token and f0 (Hz) columns that tab used:", time_var),
        sprintf('#   dat <- shinytone::normalise_time_landmarks(dat, "<time>", %s,',
                q(sub("_(t01|tseq|tbound)$", "", time_var))),
        sprintf('#                                              f0 = "<f0 (Hz)>", token = %s)',
                q(token_var)))
    } else {
      c("# if it made a time column, normalise_time_token() or normalise_time_landmarks()",
        "# with the f0 (Hz) and token columns that tab used (f0 =, token =).")
    }
  }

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
  output$model_guide <- renderUI({
    code_style <- "color: #555; background: #e8f5f0; padding: 1px 4px; border-radius: 3px;"

    tagList(
      guide_box("Polynomial modelling guide",
        tags$ul(style = "margin-bottom: 8px; padding-left: 18px;",
          tags$li(tags$strong("Token ID:"), " A unique identifier for each token/syllable. One polynomial fit per token."),
          tags$li(tags$strong("f0:"), " An f0-related variable. Normalised f0 (e.g. semitone, z-score or log z-score) is recommended for more interpretable and comparable coefficients across speakers.",
            " Use the ", tags$strong("Normalise"), " tab first, then select ", tags$em("Normalised data"),
            " (or, after Curate, ", tags$em("Curated + normalised data"), ") from the dataset dropdown to access ", tags$code(style = code_style, "f0_st"), ", ", tags$code(style = code_style, "f0_zscore"), " or ", tags$code(style = code_style, "f0_lz"), "."),
          tags$li(tags$strong("Time:"),
            " The time variable that orders f0 samples within each token. Each token is mapped onto ",
            tags$strong("[\u22121, 1]"),
            " from its first f0 to its last before fitting (the Legendre basis below is defined on that range),",
            " so rows without f0 at its edges do not move it.",
            " A column already on 0\u20131 is used as it is, with the fixed transform 2t \u2212 1: ",
            tags$code(style = code_style, "token_t01"),
            " from the Normalise tab (0 = each token's first f0, 1 = its last), or ",
            tags$code(style = code_style, "time_prop"),
            " from equal-point extraction (0 and 1 = the first and last frames of the extracted region)."),
          tags$li(tags$strong("Speaker / Tone category / Item:"), " Kept in the output, one value per token.",
            " Item (the word or syllable type) is optional. The mixed models in the next steps should include it.")
        ),
        tags$strong("Legendre polynomial basis on [-1, 1]:"),
        tags$ul(style = "margin-bottom: 8px; padding-left: 18px;",
          tags$li(tags$code(style = code_style, "P\u2080(t) = 1")),
          tags$li(tags$code(style = code_style, "P\u2081(t) = t")),
          tags$li(tags$code(style = code_style, "P\u2082(t) = (3t\u00b2 \u2212 1) / 2")),
          tags$li(tags$code(style = code_style, "P\u2083(t) = (5t\u00b3 \u2212 3t) / 2"))
        ),
        tags$strong("Coefficient interpretations"),
        " (the number of coefficients depends on the chosen degree):",
        tags$ul(style = "margin-bottom: 0; padding-left: 18px;",
          tags$li(tags$strong("c0"), " captures the mean f0 level of the contour."),
          tags$li(tags$strong("c1"), " captures the overall rising or falling slope."),
          tags$li(tags$strong("c2"), " captures the curvature: positive = concave up (valley), negative = concave down (arch)."),
          tags$li(tags$strong("c3"), " captures the asymmetry of curvature.")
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
  model_token_default <- function(vars) {
    tok <- start_col(start_cols, "token")
    if (!is.null(tok) && tok %in% vars) tok else guess_var(vars, var_patterns$token, 1)
  }
  model_f0_default <- function(vars) {
    g   <- guess_var(vars, var_patterns$f0, 2)
    scr <- start_col(start_cols, "f0")
    if (grepl("^f0_(st|zscore|lz)$|^f0_norm", g, ignore.case = TRUE) ||
        is.null(scr) || !scr %in% vars) g else scr
  }
  # A column picker keeps the user's own pick while the data still has it,
  # until the user picks the default again (column_picker(), global.R). A
  # picker on its default follows the new default, so a change of column on
  # the Start page reaches it.
  model_pick <- column_picker(input, c("model_token_var", "model_f0_var", "model_time_var",
                                       "model_speaker_var", "model_tone_var", "model_item_var"))

  # The Item menu's default: the first column named like an item (word,
  # syllable, char; var_patterns$item), with no fallback column, so data
  # without one starts on "(none)". Landmark and time columns
  # (syllable_start, syllable_t01, ...) are no item.
  model_item_guess <- function(vars) {
    start_role_col(vars[!grepl("_(start|end|i|t01|tseq|tbound|dur|duration)$", vars)], "item")
  }
  # The Item pick, or NULL: "(none)", a column the tab already uses as
  # token, speaker or tone, or one the data does not have. The only reader
  # of input$model_item_var. Not in any req(), so a fit without it works.
  model_item <- function() {
    it <- input$model_item_var
    if (is.null(it) || identical(it, "__none__") ||
        it %in% c(input$model_token_var, input$model_speaker_var, input$model_tone_var)) return(NULL)
    df <- tryCatch(active_data(), error = function(e) NULL)
    if (!is.null(df) && !it %in% names(df)) return(NULL)
    it
  }

  # --- Helper: get active dataset based on selector ---
  active_data <- reactive({
    has_norm <- !is.null(normalised_data())
    has_cur  <- !is.null(curated_data) && !is.null(curated_data())
    has_clu  <- !is.null(cluster_data) && !is.null(cluster_data())
    has_cn   <- !is.null(curated_norm_data) && !is.null(curated_norm_data())
    sel <- input$model_dataset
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
  output$ui_model <- renderUI({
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
    # Keep the user's choice (see source_picker() in global.R)
    ds_selected <- pick_dataset(input$model_dataset, ds_choices,
                                if (has_norm) "normalised" else "uploaded",
                                stamp = if (has_cn) attr(curated_norm_data(), "run"))

    # Get variable names from the active dataset
    active <- active_data()
    vars <- if (!is.null(active)) names(active) else c("No dataset available")
    data_types <- if (!is.null(active)) sapply(active, class) else rep("NA", length(vars))
    var_types <- paste0(vars, " {", data_types, "}")
    # The time default reads the data with this token: a <tier>_tseq only
    # when some token has several parts of the tier (guess_time_var()).
    tok_sel <- model_pick("model_token_var", vars, model_token_default(vars))

    tagList(
      wellPanel(
        selectInput("model_dataset", "Select dataset:",
                    choices = ds_choices, selected = ds_selected),
        curated_reminder("model_dataset"),
        selectInput("model_token_var", "Select Token ID variable:",
                    choices = setNames(vars, var_types),
                    selected = tok_sel),
        selectInput("model_f0_var", "Select f0 variable (normalised f0 recommended):",
                    choices = setNames(vars, var_types),
                    selected = model_pick("model_f0_var", vars, model_f0_default(vars))),
        uiOutput("model_f0_note"),
        selectInput("model_time_var", "Select Time variable:",  # auto-prefers <tier>_tseq
                    choices = setNames(vars, var_types),
                    selected = model_pick("model_time_var", vars,
                                          guess_time_var(vars, 3, d = active, token = tok_sel))),
        selectInput("model_speaker_var", "Select Speaker variable:",
                    choices = setNames(vars, var_types),
                    selected = model_pick("model_speaker_var", vars,
                                          role_var(active, "speaker", vars, var_patterns$speaker, 4))),
        selectInput("model_tone_var", "Select Tone category variable:",
                    choices = tone_choices(vars, data_types),
                    selected = model_pick("model_tone_var", vars,
                                          role_var(active, "tone", vars, var_patterns$tone, 5))),
        selectInput("model_item_var", "Select Item variable (word/syllable type, optional):",
                    choices = c("(none)" = "__none__", setNames(vars, var_types)),
                    selected = model_pick("model_item_var", c("__none__", vars),
                                          model_item_guess(vars) %||% "__none__")),
        tags$hr(),
        radioButtons("model_degree", "Polynomial degree:",
                     choices = list("1 (linear)" = 1,
                                    "2 (quadratic)" = 2,
                                    "3 (cubic)" = 3),
                     selected = 2, inline = TRUE),
        actionButton("model_button", "Fit Polynomials"),
        div(style = "margin-top: 4px;",
          actionButton("model_show_code", "Show R code", icon = icon("code"))
        ),
        tags$hr(),
        h5("Download"),
        textInput("model_filename", "Enter filename (without extension):",
                  value = if (!is.null(input$dataset_name) && nzchar(input$dataset_name))
                            paste0(input$dataset_name, "_polynomials")
                          else "polynomial_coefficients"),
        downloadButton("model_download", "Download Coefficients")
      )
    )
  })

  # A note under the f0 picker when the chosen column is not the one the
  # Start page screens and still has rows without f0.
  output$model_f0_note <- renderUI({
    screened_f0_note(tryCatch(active_data(), error = function(e) NULL),
                     input$model_f0_var, start_cols)
  })

  # --- Result storage ---
  model_result <- reactiveVal(NULL)
  # The item column the last fit carried (NULL: none), for the "Fit again"
  # note and the hover text
  model_fit_item <- reactiveVal(NULL)
  # Whether there is a fit. A reactiveVal only tells its readers when the
  # value changes, so a refit does not redraw the Next steps box and reopen
  # it after the user folded it.
  model_has_fit <- reactiveVal(FALSE)
  observe(model_has_fit(!is.null(model_result())))
  # A new file, or new rows from the Start page (data_version): clear the old fit
  observeEvent({ input$uploadfile; if (!is.null(data_version)) data_version() },
               model_result(NULL), ignoreInit = TRUE, ignoreNULL = FALSE)

  # --- Core computation ---
  # All Legendre fitting lives in fit_polynomial() (R/polynomial.R), which
  # is unit-tested in tests/testthat/test-polynomial.R.
  observeEvent(input$model_button, {
    req(active_data())
    req(input$model_token_var, input$model_time_var,
        input$model_speaker_var, input$model_tone_var,
        input$model_f0_var)

    # An error here would end the session, so show it instead.
    item <- model_item()
    result <- tryCatch(
      fit_polynomial(
        active_data(),
        f0      = input$model_f0_var,
        token   = input$model_token_var,
        time    = input$model_time_var,
        speaker = input$model_speaker_var,
        tone    = input$model_tone_var,
        item    = item,
        degree  = as.integer(input$model_degree)
      ),
      error = function(e) {
        showNotification(paste("Model fitting error:", e$message),
                         type = "error", duration = 10)
        NULL
      }
    )
    if (is.null(result)) return()

    model_fit_item(item)
    model_result(result)
  })

  # --- Summary box ---
  output$model_summary <- renderUI({
    req(model_result())
    result   <- model_result()
    tone_var <- input$model_tone_var

    # Infer degree from result columns
    coef_cols <- grep("^c\\d+$", names(result), value = TRUE)

    n_tokens  <- nrow(result)
    n_valid   <- sum(!is.na(result[["c0"]]))
    n_invalid <- n_tokens - n_valid

    # Per-tone summary table: n + mean of each coefficient
    tone_summary <- result %>%
      group_by(.data[[tone_var]]) %>%
      summarise(
        n = n(),
        across(all_of(coef_cols), ~ round(mean(.x, na.rm = TRUE), 3)),
        .groups = "drop"
      )
    # Tones in the order of the plot and the other tabs (sort_tones()), not
    # the order group_by() gives text labels (T10 before T2).
    tone_summary <- tone_summary[order(match(as.character(tone_summary[[tone_var]]),
                                             sort_tones(result[[tone_var]]))), , drop = FALSE]

    # Build HTML table
    th_style <- "padding: 4px 10px; border-bottom: 2px solid #ddd; text-align: center;"
    td_style <- "padding: 4px 10px; text-align: center;"
    td_style_left <- "padding: 4px 10px; text-align: left;"

    header_cells <- tagList(
      tags$th(style = th_style, "Tone"),
      tags$th(style = th_style, "n"),
      lapply(coef_cols, function(cn) tags$th(style = th_style, paste0("mean ", cn)))
    )

    body_rows <- lapply(seq_len(nrow(tone_summary)), function(i) {
      row <- tone_summary[i, ]
      cells <- tagList(
        tags$td(style = td_style_left, tags$strong(as.character(row[[tone_var]]))),
        tags$td(style = td_style, row$n),
        lapply(coef_cols, function(cn) tags$td(style = td_style, row[[cn]]))
      )
      tags$tr(cells)
    })

    tagList(
      tags$div(
        style = "background-color: #fff8e1; border-left: 4px solid #ffc107; padding: 10px 14px; margin-bottom: 12px; border-radius: 4px; font-size: 0.88rem;",
        tags$strong("Fit summary:"),
        tags$ul(style = "margin-bottom: 8px; padding-left: 18px;",
          tags$li(paste0("Tokens fitted: ", n_valid, " / ", n_tokens)),
          if (n_invalid > 0)
            tags$li(paste0("Tokens skipped (insufficient data): ", n_invalid))
        ),
        tags$strong("Coefficient means by tone category:"),
        tags$table(
          style = "margin-top: 6px; border-collapse: collapse; font-size: 0.86rem; width: 100%;",
          tags$thead(tags$tr(header_cells)),
          tags$tbody(body_rows)
        )
      )
    )
  })

  # --- DT table ---
  output$model_data <- DT::renderDataTable({
    req(model_result())
    result <- model_result()

    # Infer coefficient columns from actual result
    coef_cols <- grep("^c\\d+$", names(result), value = TRUE)

    DT::datatable(
      result,
      rownames = FALSE,
      filter = "top",
      options = list(
        pageLength = 25,
        autoWidth = TRUE,
        columnDefs = list(
          list(className = "dt-center", targets = "_all")
        )
      )
    ) %>%
      DT::formatRound(coef_cols, 4)
  })

  # --- Coefficient-space scatter plot (plotly) ---
  # Only meaningful for degree >= 2, since with degree=1 there's only c0/c1.
  # Wrapping controls + plotlyOutput in a single uiOutput ensures the plot
  # DOM is fully removed when degree drops to 1 (plotly does not auto-clear).
  output$model_plot_block <- renderUI({
    req(model_result())
    coef_cols <- grep("^c\\d+$", names(model_result()), value = TRUE)
    if (length(coef_cols) < 2) return(NULL)  # need at least c0, c1

    # At degree=1 we only have c0/c1 → 2D only, no Z dropdown.
    # At degree>=2 we expose the full X/Y/Z choice.
    can_3d <- length(coef_cols) >= 3
    default_y <- if (can_3d) "c2" else "c1"
    default_x <- if (can_3d) "c1" else "c0"
    z_choices <- c("(none)" = "", setNames(coef_cols, coef_cols))

    tagList(
      tags$div(
        style = "margin: 10px 0 6px 0; padding: 8px 12px; background: #f5fbf8; border-left: 3px solid #78c2ad; border-radius: 4px;",
        tags$strong("Coefficient-space scatter."),
        tags$span(style = "color: #777; font-size: 0.85rem;",
                  "Each point is one token, coloured by tone. Use the camera icon on the plot toolbar to download a high-resolution PNG."),
        fluidRow(
          column(4, selectInput("model_plot_x", "X axis", choices = coef_cols, selected = default_x)),
          column(4, selectInput("model_plot_y", "Y axis", choices = coef_cols, selected = default_y)),
          if (can_3d) {
            column(4, selectInput("model_plot_z", "Z axis", choices = z_choices, selected = ""))
          }
        )
      ),
      plotly::plotlyOutput("model_plot", height = "500px")
    )
  })

  output$model_plot <- plotly::renderPlotly({
    req(model_result())
    res <- model_result()
    coef_cols <- grep("^c\\d+$", names(res), value = TRUE)
    if (length(coef_cols) < 2) return(NULL)  # nothing to scatter

    x_var <- if (!is.null(input$model_plot_x) && input$model_plot_x %in% coef_cols) input$model_plot_x else coef_cols[min(2, length(coef_cols))]
    y_var <- if (!is.null(input$model_plot_y) && input$model_plot_y %in% coef_cols) input$model_plot_y else coef_cols[1]
    z_var <- input$model_plot_z
    if (is.null(z_var) || !nzchar(z_var) || !(z_var %in% coef_cols)) z_var <- NA_character_

    tone_var    <- input$model_tone_var
    token_var   <- input$model_token_var
    speaker_var <- input$model_speaker_var

    plot_df <- res[!is.na(res[[x_var]]) & !is.na(res[[y_var]]), , drop = FALSE]
    if (!is.na(z_var)) plot_df <- plot_df[!is.na(plot_df[[z_var]]), , drop = FALSE]
    if (nrow(plot_df) == 0) return(NULL)

    # Legend in the order of the other tabs (sort_tones()); a factor keeps
    # its levels. The R code below does the same (tone_aes there).
    plot_df$.tone    <- if (is.factor(plot_df[[tone_var]])) plot_df[[tone_var]]
                        else factor(plot_df[[tone_var]], levels = sort_tones(plot_df[[tone_var]]))
    plot_df$.token   <- as.character(plot_df[[token_var]])
    plot_df$.speaker <- as.character(plot_df[[speaker_var]])
    # The item the fit carried, as "<column>: <value>", so a point far from
    # its tone shows which word it is
    item_var <- model_fit_item()
    item_line <- if (!is.null(item_var) && item_var %in% names(plot_df))
                   paste0(item_var, ": ", as.character(plot_df[[item_var]]), "<br>") else ""

    hover_text <- paste0(
      "<b>", plot_df$.token, "</b><br>",
      tone_var, ": ", as.character(plot_df$.tone), "<br>",
      speaker_var, ": ", plot_df$.speaker, "<br>",
      item_line,
      x_var, ": ", signif(plot_df[[x_var]], 4), "<br>",
      y_var, ": ", signif(plot_df[[y_var]], 4),
      if (!is.na(z_var)) paste0("<br>", z_var, ": ", signif(plot_df[[z_var]], 4)) else ""
    )

    apply_config <- function(p) {
      plotly::config(
        p,
        displaylogo = FALSE,
        toImageButtonOptions = list(
          format = "png",
          filename = "polynomial_scatter",
          width = 1600, height = 1000, scale = 2
        )
      )
    }

    if (is.na(z_var)) {
      plotly::plot_ly(
        data = plot_df,
        x = ~.data[[x_var]], y = ~.data[[y_var]],
        color = ~.tone,
        text = hover_text, hoverinfo = "text",
        type = "scatter", mode = "markers",
        marker = list(size = 8, opacity = 0.75, line = list(width = 0.5, color = "#444"))
      ) |>
        plotly::layout(
          xaxis = list(title = x_var, zeroline = TRUE),
          yaxis = list(title = y_var, zeroline = TRUE),
          legend = list(title = list(text = tone_var))
        ) |>
        apply_config()
    } else {
      plotly::plot_ly(
        data = plot_df,
        x = ~.data[[x_var]], y = ~.data[[y_var]], z = ~.data[[z_var]],
        color = ~.tone,
        text = hover_text, hoverinfo = "text",
        type = "scatter3d", mode = "markers",
        marker = list(size = 4, opacity = 0.8, line = list(width = 0.3, color = "#444"))
      ) |>
        plotly::layout(
          scene = list(
            xaxis = list(title = x_var),
            yaxis = list(title = y_var),
            zaxis = list(title = z_var)
          ),
          legend = list(title = list(text = tone_var))
        ) |>
        apply_config()
    }
  })

  # --- Next steps with the coefficients ---
  # Ways to use the table, after a fit, between the scatter and the table.
  # The box reads no input, so changing a menu never redraws it (and reopens
  # it after the user folded it); the amber notes, which do follow the
  # menus, are an output of their own inside it. The code for steps 1 to 4
  # is in output$model_next_code (Show R code). The app fits no model here.
  output$model_next <- renderUI({
    req(model_has_fit())
    code_style <- "color: #555; background: #e8f5f0; padding: 1px 4px; border-radius: 3px;"
    # nows(): no stray space before the punctuation after a link. Its text
    # goes in as HTML, hence &amp;.
    li <- function(...) tags$li(style = "margin-bottom: 5px;", nows(...))
    guide_box("Next steps with the coefficients",
      uiOutput("model_next_notes"),
      tags$p(style = "margin-bottom: 8px;",
        nows("Each row of the table holds one token's coefficients. Download it from the ",
             "sidebar, or analyse it further as outlined below. Code for steps 1 to 4 is in ",
             actionLink("model_next_show_code", "Show R code",
                        style = "color: #2c5f4f; font-weight: 600; white-space: nowrap;"),
             ". The app does not run it.")),
      tags$ol(style = "margin-bottom: 8px; padding-left: 22px;",
        li(tags$strong("Screen the tokens."), " A token far from the others of its tone may ",
           "reflect a tracking error, a labelling error or a word read with another tone. ",
           "Hover to identify it, check it in ", tab_link("Inspect"), ", and relabel or ",
           "exclude it in ", tab_link("Curate"), ". Step 1 plots each word's mean c0 against ",
           "its mean c1. A word among another tone's words may have been read with that tone ",
           "or mislabelled."),
        li(tags$strong("Assess the fit."), " Step 2 rebuilds each tone's mean contour from ",
           "its mean coefficients and overlays the observed mean contour. Where the two ",
           "diverge, the chosen degree misses part of that tone's shape."),
        li(tags$strong("Test tone differences."), " Fit one linear mixed model per ",
           "coefficient (Xu &amp; Zhang, 2024), with tone as the fixed effect. The random ",
           "intercepts are for speaker, speaker \u00d7 tone and item, and also for ",
           "item \u00d7 tone when items occur in more than one tone. Without the item term, ",
           "the standard errors ",
           "were 2 to 4 times too small on the sample data. Step 3 tests tone on each ",
           "coefficient (Holm-adjusted) and compares pairs of tones (Tukey-adjusted). ",
           tab_link("Model: GCA"), " instead fits one model to all the f0 samples."),
        li(tags$strong("Classify tones."), " Step 4 trains a linear discriminant analysis to ",
           "predict each token's tone from its coefficients. Where the data allow, it holds ",
           "out one speaker and one word at a time, so the accuracy is for speakers and words ",
           "it has not seen. Compare it with chance, the share of the most common tone. The ",
           "confusion table shows which tones are confused."),
        li(tags$strong("Explore unlabelled categories."), " ", tab_link("Cluster"),
           " groups tokens by their contours without tone labels, and gives several ",
           "estimates of the number of groups.")
      ),
      guide_box("Caveats", open = FALSE,
        tags$ul(style = "margin-bottom: 0; padding-left: 18px;",
          li("Compare coefficients only across analyses with the same f0 scale, time axis ",
             "and degree, and report all three. A change of degree can also change the ",
             "lower coefficients."),
          # True for every time setting: the fit maps each token's time onto
          # [-1, 1], by its first and last f0 or from a column already on 0
          # to 1 (the guide's Time item says where the ends are).
          li("Time is normalised within each token (see Time in the guide above). The ",
             "coefficients therefore carry no information about duration. A short and a long ",
             "rise of the same shape and f0 range get the same c1. ", tab_link("Model: GAMM"),
             " can include duration, and its Duration \u00d7 tone option lets duration change ",
             "each tone's contour."),
          li("The Legendre basis is orthogonal, but the coefficients of real contours are ",
             "often correlated across tokens, so the tests on separate coefficients are not ",
             "independent. One difference between tones can show in several coefficients."),
          li("Coefficients from tokens with few f0 samples are less reliable, yet these ",
             "tokens carry full weight in the models.")
        )
      )
    )
  })

  # The amber notes at the top of the box, in the style of
  # model_multisyl_note. They follow the menus, so they are drawn apart
  # from the box.
  output$model_next_notes <- renderUI({
    req(model_has_fit())
    amber <- function(...) tags$div(
      style = paste("background-color:#fff8e1; border-left:4px solid #e0a800;",
                    "padding:8px 12px; margin:0 0 10px 0; border-radius:4px;",
                    "color:#7a5d00; font-size:0.86rem;"), ...)
    df   <- tryCatch(active_data(), error = function(e) NULL)
    item <- model_item()
    tone <- input$model_tone_var
    f0   <- input$model_f0_var
    # Only when the data has a column that looks like an item: otherwise
    # the note could not be acted on.
    cand <- setdiff(model_item_guess(names(df)),
                    c(input$model_token_var, input$model_speaker_var, tone))
    tagList(
      if (is.null(item) && length(cand))
        amber("No Item column is selected. Step 1 requires one, and steps 3 and 4 should ",
              "use one. Select it in the sidebar and fit again."),
      if (!is.null(item) && !identical(item, model_fit_item()))
        amber(nows("Fit again to add ", tags$code(item), " to the table.")),
      if (isTRUE(tone %in% c("cluster", "cluster_id")))
        amber("These tone labels come from Cluster, which derived them from the same ",
              "contours, so tests and classification will appear strong by construction. ",
              "Use independently assigned labels for steps 3 and 4."),
      if (!is.null(df) && isTRUE(f0 %in% names(df)) && f0 %in% hz_f0_columns(df[f0]))
        amber("f0 is in Hz, so the coefficients reflect each speaker's pitch level as well ",
              "as tone. Use a speaker-normalised scale such as f0_st for steps 3 and 4.")
    )
  })

  # Show R code from the box: show the code (never hide it) and scroll to
  # the Next steps block once it is drawn
  observeEvent(input$model_next_show_code, {
    model_code_visible(TRUE)
    session$onFlushed(function() session$sendCustomMessage("scroll_to_id", "model_next_code"),
                      once = TRUE)
  })

  # --- Download handler ---
  output$model_download <- downloadHandler(
    filename = function() {
      paste0(input$model_filename, ".csv")
    },
    content = function(file) {
      req(model_result())
      fname <- paste0(input$model_filename, ".csv")
      write.csv(model_result(), file, row.names = FALSE)
      showNotification(paste("Coefficients saved as", fname), type = "message", duration = 4)
    }
  )

  # --- Show R code toggle ---
  model_code_visible <- reactiveVal(FALSE)

  observeEvent(input$model_show_code, {
    model_code_visible(!model_code_visible())
  })

  # Whether the fit uses the time column as it is (already on 0 to 1), as
  # fit_polynomial()'s auto-detection decides (resolve_time_norm()). The
  # name goes in too, so a token_t01 or time_prop column keeps its decision
  # after rows without f0 are removed.
  model_prenorm <- function(time_var, token_var) {
    df_now <- tryCatch(active_data(), error = function(e) NULL)
    !is.null(df_now) && all(c(time_var, token_var) %in% names(df_now)) &&
      time_already_normalised(df_now[[time_var]], df_now[[token_var]], name = time_var)
  }

  output$model_r_code <- renderUI({
    req(model_code_visible())
    req(input$model_token_var, input$model_f0_var, input$model_time_var,
        input$model_speaker_var, input$model_tone_var, input$model_degree)

    token_var   <- input$model_token_var
    f0_var      <- input$model_f0_var
    time_var    <- input$model_time_var
    speaker_var <- input$model_speaker_var
    tone_var    <- input$model_tone_var
    item_var    <- model_item()
    degree      <- as.integer(input$model_degree)

    coef_names <- paste0("c", 0:degree)
    coef_str   <- paste0('"', coef_names, '"', collapse = ", ")

    # Scatter axes for the plotting section: mirror the app's current picks
    # (falling back to the plot block's own defaults) so the snippet
    # reproduces the scatter the user is looking at — including the Z axis,
    # which switches the app plot (and hence the snippet) to 3-D plotly.
    plot_x <- if (!is.null(input$model_plot_x) &&
                  input$model_plot_x %in% coef_names) input$model_plot_x
              else if (degree >= 2) "c1" else "c0"
    plot_y <- if (!is.null(input$model_plot_y) &&
                  input$model_plot_y %in% coef_names) input$model_plot_y
              else if (degree >= 2) "c2" else "c1"
    plot_z <- if (!is.null(input$model_plot_z) && nzchar(input$model_plot_z) &&
                  input$model_plot_z %in% coef_names) input$model_plot_z
              else NA_character_
    coef_gloss <- c(c0 = "mean level", c1 = "slope",
                    c2 = "curvature", c3 = "asymmetry")
    axis_lab <- function(v) paste0(v, " (", coef_gloss[[v]], ")")
    # The scatter's legend order (sort_tones()). factor() alone sorts text
    # by locale, so the code spells out the levels when that order differs.
    res_now  <- model_result()
    tone_aes <- if (!is.null(res_now) && tone_var %in% names(res_now) &&
                    tone_needs_levels(res_now[[tone_var]]))
                  paste0('factor(', tone_var, ', levels = shinytone::sort_tones(', tone_var, '))')
                else paste0('factor(', tone_var, ')')

    plot_section <- if (is.na(plot_z)) {
      paste0(
        '# Coefficient-space scatter, as in this tab: each point is one token,\n',
        '# coloured by tone\n',
        'library(ggplot2)\n',
        'ggplot(results, aes(x = ', plot_x, ', y = ', plot_y, ',\n',
        '                    colour = ', tone_aes, ')) +\n',
        '  geom_point(alpha = 0.8, size = 2) +\n',
        '  labs(x = "', axis_lab(plot_x), '",\n',
        '       y = "', axis_lab(plot_y), '",\n',
        '       colour = "', tone_var, '") +\n',
        '  theme_minimal()'
      )
    } else {
      paste0(
        '# Coefficient-space scatter (3-D), as in this tab: each point is one\n',
        '# token, coloured by tone; drag to rotate\n',
        'library(plotly)\n',
        'plot_ly(results,\n',
        '        x = ~', plot_x, ', y = ~', plot_y, ', z = ~', plot_z, ',\n',
        '        color = ~', tone_aes, ',\n',
        '        type = "scatter3d", mode = "markers",\n',
        '        marker = list(size = 4, opacity = 0.8)) |>\n',
        '  layout(scene = list(\n',
        '    xaxis = list(title = "', axis_lab(plot_x), '"),\n',
        '    yaxis = list(title = "', axis_lab(plot_y), '"),\n',
        '    zaxis = list(title = "', axis_lab(plot_z), '")))'
      )
    }

    # Use the actual uploaded filename if known so the snippet visually
    # matches the dataset; users may need to adjust the path on disk.
    ds_name <- if (!is.null(input$dataset_name) && nzchar(input$dataset_name))
                 paste0(input$dataset_name, ".csv")
               else "your_data.csv"

    # The code reads the uploaded file. When this tab used other data, a note
    # at the top says so, and how to get that data. A source counts only when
    # its data exists, as in active_data().
    src      <- input$model_dataset
    src_data <- switch(if (is.null(src)) "" else src,
                       normalised = normalised_data, curated = curated_data,
                       curated_norm = curated_norm_data, clustered = cluster_data)
    if (is.null(src_data) || is.null(src_data())) src <- "uploaded"
    src_note <- switch(src,
      normalised = c(
        "# Note: this tab used the Normalised data, not the uploaded file read below.",
        "# After the lines that read and prepare that file, add the Normalise tab's",
        "# steps with that tab's settings: shinytone::normalise_f0(), and",
        norm_time_lines(time_var, token_var, tryCatch(dataset(), error = function(e) NULL))),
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
                        if (!is.null(curated_data)) tryCatch(curated_data(), error = function(e) NULL))),
      clustered = c(
        "# Note: this tab used the Clustered data, not the uploaded file read below.",
        "# Read the Cluster tab's \"Download clustered CSV\" file in place of that",
        "# file, and leave out the Start-page steps below: the download has them."))
    src_note <- if (length(src_note)) paste0(paste(src_note, collapse = "\n"), "\n\n") else ""

    # Mirror fit_polynomial()'s auto-detection so the snippet reproduces the
    # app's fit: an already-normalised [0, 1] time column gets the fixed
    # 2t - 1 map, anything else a per-token rescale from the token's first
    # f0 to its last. The name goes in too, as in resolve_time_norm(), so a
    # token_t01 or time_prop column keeps its decision after rows without f0
    # are removed.
    prenorm <- model_prenorm(time_var, token_var)
    # The rescale runs from the token's first f0 to its last, as
    # resolve_time_norm(f0 =) does: ok is the rows with a time and f0 (0 Hz
    # is NA after zero_hz_to_na()), so rows without f0 at the token's edges
    # do not move it, with the rows removed or kept.
    t_norm_lines <- if (prenorm) {
      paste0(
      '  # ', time_var, ' is already on [0, 1]: map it onto the Legendre domain\n',
      '  # with 2t - 1 (no per-token rescale: 0 and 1 stay where the column puts them)\n',
      '  t_norm <- 2 * t_raw - 1\n')
    } else {
      paste0(
      '  # Map time onto [-1, 1], from the token\'s first f0 to its last\n',
      '  t_min  <- min(t_raw[ok])\n',
      '  t_max  <- max(t_raw[ok])\n',
      '  t_norm <- 2 * (t_raw - t_min) / (t_max - t_min) - 1\n')
    }

    # Speaker, tone and item per token as fit_polynomial() reads them
    # (pick_token_values(), R/polynomial.R): the most frequent non-empty value
    # among the token's rows with f0, a tie going to the value that comes
    # first in time. first() would take the first row, which can be a row
    # without f0 or another label from a TextGrid tier. One line per column,
    # so the same column picked twice is read once. Without an item the code
    # is as it was before the Item menu.
    meta_cols  <- unique(c(speaker_var, tone_var, item_var))
    meta_lines <- paste0('    ', meta_cols, ' = pick_value(', meta_cols, ', ', time_var,
                         ', is.finite(', f0_var, ')),\n', collapse = '')

    code_text <- paste0(
      'library(dplyr)\n\n',
      src_note,
      paste(read_data_code(ds_name, start = if (is.null(start_settings)) NULL else start_settings()),
            collapse = "\n"), '\n\n',
      '# Legendre polynomial basis on [-1, 1]\n',
      'legendre_basis <- function(t, degree) {\n',
      '  B <- matrix(NA_real_, nrow = length(t), ncol = degree + 1)\n',
      '  B[, 1] <- 1                              # P0\n',
      '  if (degree >= 1) B[, 2] <- t             # P1\n',
      '  if (degree >= 2) B[, 3] <- (3*t^2 - 1) / 2  # P2\n',
      '  if (degree >= 3) B[, 4] <- (5*t^3 - 3*t) / 2  # P3\n',
      '  colnames(B) <- paste0("c", 0:degree)\n',
      '  B\n',
      '}\n\n',
      '# Fit one token. Its samples are the rows with f0 and time: rows without\n',
      '# f0 are skipped, as the app does.\n',
      'fit_token <- function(df, degree) {\n',
      '  coefs <- setNames(rep(NA_real_, degree + 1), paste0("c", 0:degree))\n',
      '  t_raw <- df$', time_var, '\n',
      '  y     <- df$', f0_var, '\n',
      '  ok    <- is.finite(t_raw) & is.finite(y)\n',
      '  if (!any(ok)) return(coefs)\n',
      '  # All samples at one time point: keep their mean as c0\n',
      '  if (min(t_raw[ok]) == max(t_raw[ok])) {\n',
      '    coefs["c0"] <- mean(y[ok])\n',
      '    return(coefs)\n',
      '  }\n',
      '  if (sum(ok) < degree + 1) return(coefs)\n',
      t_norm_lines,
      '  B   <- legendre_basis(t_norm[ok], degree)\n',
      '  fit <- lm.fit(B, y[ok])\n',
      '  setNames(fit$coefficients, paste0("c", 0:degree))\n',
      '}\n\n',
      '# Fit per token and combine results\n',
      'results <- dat %>%\n',
      '  arrange(', token_var, ', ', time_var, ') %>%\n',
      '  group_by(', token_var, ') %>%\n',
      '  group_modify(~ {\n',
      '    coefs <- fit_token(.x, degree = ', degree, ')\n',
      '    as.data.frame(as.list(coefs))\n',
      '  }) %>%\n',
      '  ungroup()\n\n',
      if (is.null(item_var)) '# Speaker and tone per token, as the app reads them: the most frequent\n'
      else '# Speaker, tone and item per token, as the app reads them: the most frequent\n',
      '# non-empty value among the token\'s rows with f0 (all its rows if it has\n',
      '# none). A tie goes to the value that comes first in time.\n',
      'pick_value <- function(x, time, has_f0) {\n',
      '  if (!any(has_f0)) has_f0 <- rep(TRUE, length(x))\n',
      '  empty <- is.na(x) | trimws(as.character(x)) == ""\n',
      '  keep  <- has_f0 & !empty\n',
      '  if (!any(keep)) keep <- has_f0   # every value is empty: keep it empty\n',
      '  x    <- x[keep]\n',
      '  time <- time[keep]\n',
      '  key  <- paste(is.na(x), x)       # counts NA apart from the text "NA"\n',
      '  n    <- as.vector(table(key)[key])\n',
      '  x[order(-n, time, as.character(x), method = "radix")[1]]\n',
      '}\n\n',
      'meta <- dat %>%\n',
      '  group_by(', token_var, ') %>%\n',
      '  summarise(\n',
      meta_lines,
      '    .groups = "drop"\n',
      '  )\n\n',
      'results <- results %>%\n',
      '  left_join(meta, by = "', token_var, '") %>%\n',
      '  select(', token_var, ', ', speaker_var, ', ', tone_var, ', ',
      if (!is.null(item_var)) paste0(item_var, ', '), paste(coef_names, collapse = ", "), ')\n\n',
      'head(results)\n\n',
      plot_section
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

  # --- Show R code: Next steps (optional) ---
  # The code for steps 1 to 4 of the Next steps box, in a block of its own
  # after the fitting code, from the same picks. The rules it follows read
  # the fit's table, or the data's rows when the table lacks a column picked
  # since the fit (model_next_code_text(), top of this file).
  output$model_next_code <- renderUI({
    req(model_code_visible(), model_result())
    req(input$model_token_var, input$model_f0_var, input$model_time_var,
        input$model_speaker_var, input$model_tone_var, input$model_degree)
    res  <- model_result()
    item <- model_item()
    src  <- if (all(c(input$model_speaker_var, input$model_tone_var, item) %in% names(res))) res
            else tryCatch(active_data(), error = function(e) NULL)
    req(src)
    code_text <- model_next_code_text(
      src, token = input$model_token_var, f0 = input$model_f0_var,
      time = input$model_time_var, speaker = input$model_speaker_var,
      tone = input$model_tone_var, item = item, degree = input$model_degree,
      time_prenorm = model_prenorm(input$model_time_var, input$model_token_var))
    tags$div(
      style = "position: relative;",
      tags$h5(icon("code"), " Next steps (optional)"),
      tags$p(style = "color: #777; font-size: 0.85rem; margin-bottom: 6px;",
             "Code for steps 1 to 4 of the Next steps box. Run it after the code above. ",
             "The app runs none of it."),
      tags$pre(
        style = "padding: 15px; border-radius: 5px; overflow-x: auto;",
        tags$code(code_text)
      )
    )
  })

}
