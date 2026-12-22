# =============================================================================
# Growth Curve Analysis (GCA) fitting.
#
# Thin convenience wrapper around lme4::lmer() that prepares the data the way
# citation-tone GCA typically wants:
#   * time normalised to [0, 1] within each token, from its first f0 to its
#     last
#   * orthogonal polynomials of the requested degree on normalised time
#   * fixed effects: (ot1 + ... + otK) * tone
#   * conventional random effects on speaker and item, on each speaker's
#     tones (speaker:tone, Mirman's Subject:Condition) when there are at
#     least 3 speakers, and on request on each item's tones (item:tone), for
#     items that occur with more than one tone
#
# For non-standard model structures, use lme4::lmer() directly.
#
# The [0, 1] step honours an already-normalised time column (see
# resolve_time_norm() in time_norm.R): a column that is already proportional
# is used as-is instead of being stretched again per token.
# =============================================================================

#' Fit a Growth Curve Analysis (GCA) model to f0 contours
#'
#' @description
#' Fits a Growth Curve Analysis model to f0 contours: a linear mixed-effects
#' regression of f0 on orthogonal polynomial terms of time, interacted with
#' tone, with conventional by-speaker, by-speaker-and-tone and by-item
#' random effects, and on request by-item-and-tone ones. GCA is a
#' standard analysis framework for time-varying dynamic speech data
#' (Mirman 2014; Xu & Zhang 2024) and is the recommended approach when
#' you want statistical inference about per-tone shape parameters such as
#' intercept, slope, and curvature.
#'
#' This is a convenience wrapper around [lme4::lmer()] that prepares the
#' data the way the citation-tone use case typically wants. For
#' non-standard model structures (custom contrasts, additional fixed
#' effects, alternative random-effects structures), call [lme4::lmer()]
#' directly.
#'
#' @details
#' ## What the function does internally
#'
#' 1. Within each token, normalise the time axis to `[0, 1]`, from its first
#'    f0 (0) to its last f0 (1). If the time
#'    column is *already* normalised (e.g. `token_t01` from
#'    [normalise_time_token()]), it is detected with
#'    [time_already_normalised()] and used as-is, so tokens whose samples do
#'    not span the full unit interval are not stretched a second time;
#'    override with `time_normalised`. A `<tier>_tseq` (syllables in
#'    sequence) or `<tier>_tbound` (in sequence, gap kept) is rescaled per
#'    token too: a token whose first or last
#'    syllable has no values on the axis (on a `<tier>_tseq`, f0 at fewer
#'    than two times; on a `<tier>_tbound`, no f0) is stretched, and its
#'    other syllables fill 0 to 1.
#' 2. Keep the rows the model fits: a finite normalised time, f0 (a
#'    finite value, above 0 in a column in Hz that [hz_f0_columns()]
#'    finds) and a tone, and a speaker and item where the model has a term
#'    for them. With fewer than 3 speakers in these rows, or no more rows
#'    than the speaker-by-tone term has random effects, leave that term out
#'    (see `random_slope_speaker_tone`). Leave the item-by-tone term out
#'    when the rows have no items, when it cannot be told apart from tone,
#'    when it would repeat by-item slopes or the by-item intercept, or when
#'    the rows are too few for it (see `random_slope_item_tone`). Build
#'    orthogonal polynomial terms
#'    `ot1`, `ot2`, ..., `otK` on the normalised time of these rows using
#'    [stats::poly()], caching the basis coefficients so that
#'    [predict_gca()] can reuse them. Each term is scaled to a standard
#'    deviation of 1 (see "Scale of the time terms" below). Rows without f0
#'    inside a token then
#'    leave the coefficients unchanged, and rows with no time (a landmark
#'    axis outside its tier, or outside a segment's first-to-last f0) are
#'    left out.
#' 3. Construct an `lmer` formula of the form
#'    `f0 ~ (ot1 + ... + otK) * tone + (random effects)` using the
#'    options below to decide which random effects to include.
#' 4. Fit the model with REML, capturing any convergence warning so the
#'    caller can decide whether to act on it, and record whether the fit is
#'    singular ([lme4::isSingular()]).
#' 5. Return everything bundled as an S3 object of class
#'    `"shinytone_gca"`, so downstream helpers ([predict_gca()],
#'    `summary()`, etc.) have what they need.
#'
#' ## Choosing the polynomial degree
#'
#' * `degree = 1`: linear (intercept + slope). Sufficient for purely
#'   rising or falling contours.
#' * `degree = 2` (default): linear + quadratic. Captures
#'   rising/falling/dipping/peaking shapes. The usual choice.
#' * `degree = 3`: adds a cubic term for sigmoid or S-shaped contours.
#'   Useful for languages with more elaborate contour shapes.
#'
#' Higher degrees increase model complexity and the risk of
#' over-fitting; they also slow the fit and can degrade convergence.
#'
#' ## Scale of the time terms
#'
#' [stats::poly()] returns columns of unit length, so on N rows each term
#' has a standard deviation of about \eqn{1/\sqrt{N}}{1/sqrt(N)} (0.005 on
#' 38,000 rows). Random slopes on such small values make [lme4::lmer()]
#' converge slowly. `fit_gca()` therefore multiplies every term by
#' \eqn{\sqrt{N - 1}}{sqrt(N - 1)} (`ot_scale` in the result), which gives
#' each a standard deviation of 1. This is a linear rescaling. The fitted
#' curves, t values and tests are unchanged, up to optimiser tolerance. The
#' `ot` coefficients, their standard errors and the SDs of the random `ot`
#' slopes change units. A coefficient on `otk` is the change in f0 per
#' standard deviation of that term. Versions up to 1.0.0 did not rescale,
#' so their `ot` coefficients are `ot_scale` times larger. lme4's check for
#' a singular fit depends on the scale of the slopes, so a fit can now be
#' reported as singular where it was not before, or the reverse.
#'
#' ## Choosing the random-effects structure
#'
#' The defaults follow conventional GCA practice for citation-tone work
#' (Mirman 2014): by-speaker random intercepts and slopes on the
#' polynomial terms, the same for each speaker and tone pairing
#' (`speaker:tone`), plus a by-item random intercept. The speaker-by-tone
#' term lets each speaker produce each tone with their own height and
#' shape. Without it, differences in tone shape are tested against how
#' much single f0 samples vary, not against how much speakers differ, and
#' their standard errors come out too small. On [sample_f0] they were 2 to
#' 5 times smaller for `ot1` and `ot2`. Add by-item slopes if items vary
#' systematically in shape, or drop random slopes when convergence is
#' difficult.
#'
#' An item can carry one tone (a character, `char` in [sample_f0]) or
#' occur with several (a syllable read in more than one tone, `ipa`). In
#' the second case a word is an item in a tone, and the by-item terms give
#' an item the same effect in all its tones. `random_slope_item_tone =
#' TRUE` adds `(1 + ot1 + ... + otK | item:tone)`, so that each word also
#' gets its own height and shape. With by-item slopes too, the model
#' separates what an item shares across its tones, in height and shape,
#' from how it differs in each tone. With only the by-item intercept, an
#' item shares just its height across its tones. On [sample_f0] (`f0_st`,
#' the default model with `ipa` as the item), the standard errors of the
#' tone differences were about 4 times smaller without the term for
#' height, and about 2 times smaller for shape. With one tone per item,
#' `item:tone` is the same grouping as `item`, so the term is the same as
#' by-item slopes. Use `random_slope_item = TRUE` for such items.
#'
#' With f0 already centred on each speaker (`f0_st`, z-scores or log
#' z-scores from [normalise_f0()]), the speaker-by-tone intercepts take up
#' what the by-speaker intercepts would explain, so the by-speaker
#' intercept variance can come out at or near 0 and the fit singular
#' (`singular` in the result). This is expected, and the fixed effects can
#' still be read. With the variance at 0, leaving that intercept out gives
#' the same fit. To do so while keeping the by-speaker slopes, fit
#' `(0 + ot1 + ... + otK | speaker)` with [lme4::lmer()] directly.
#'
#' @param data A long-format data frame with one row per f0 sample.
#' @param f0,time,token,tone,speaker,item Column names for f0, time
#'   within token, token ID, tone category, speaker ID, and item or
#'   word. Tone levels follow a factor's own levels, or else
#'   [sort_tones()]: traditional Chinese tone names in their traditional
#'   order, then the other labels in natural order (`T2` before `T10`,
#'   `35` before `214`, whether the codes are numbers or text). The first
#'   level is the reference.
#' @param degree Polynomial degree, one of `1`, `2`, or `3`. Default
#'   `2`.
#' @param random_intercept_speaker,random_intercept_item Logical;
#'   include a by-speaker or by-item random intercept. Default `TRUE`.
#' @param random_slope_speaker,random_slope_item Logical; include
#'   by-speaker or by-item random slopes on the orthogonal-polynomial
#'   terms (`ot1` ... `otK`). Default `TRUE` for speaker, `FALSE` for
#'   item.
#' @param random_slope_speaker_tone Logical; include a random intercept and
#'   random slopes on `ot1` ... `otK` for each speaker and tone pairing,
#'   `(1 + ot1 + ... + otK | speaker:tone)`, Mirman's (2014)
#'   Subject:Condition term. Default `TRUE`, because tone is the effect
#'   being tested and each speaker produces each tone a little differently.
#'   Without this term, differences in tone shape are tested against how
#'   much single f0 samples vary, and their p-values look stronger than
#'   they are. The term needs at least 3 speakers in the rows the model
#'   fits. With 1 speaker it is the same grouping as tone, and with 2 the
#'   fit is singular. It also needs more rows than its random effects
#'   (`degree + 1` for each speaker and tone pair), or [lme4::lmer()]
#'   stops. When either is not met it is left out with a message, and
#'   `speaker_tone_note` says why.
#' @param random_slope_item_tone Logical; include a random intercept and
#'   random slopes on `ot1` ... `otK` for each item and tone pairing,
#'   `(1 + ot1 + ... + otK | item:tone)`. Default `FALSE`. For items that
#'   occur with more than one tone (see "Choosing the random-effects
#'   structure"). It is left out with a message, and `item_tone_note` says
#'   why, when the rows have no items, when each tone has only one item
#'   (item and tone pairs would be the same groups as tones), when each
#'   item has only one tone and a by-item term is in the model, or when
#'   the rows are no more than its random effects (`degree + 1` for each
#'   item and tone pair). With one tone per item the term is the same as
#'   by-item slopes. Next to them it would repeat them. Next to the by-item
#'   intercept alone, its intercept would repeat that one, so it is left
#'   out, and `random_slope_item = TRUE` gives each item its own shape.
#'   With no by-item term it stays, and gives the same model as
#'   `random_slope_item = TRUE`. Either this term or the speaker-by-tone
#'   term is also left out when adding it would narrow the rows the model
#'   fits (to those with an item, or with a speaker) so that the other
#'   could not be used.
#' @param time_normalised One of `"auto"` (default: detect an
#'   already-normalised `[0, 1]` time column and use it as-is), `"no"`
#'   (always rescale to `[0, 1]` within each token), or `"yes"` (declare
#'   the column already normalised). See [resolve_time_norm()].
#'
#' @return An S3 object of class `"shinytone_gca"`, a list with:
#' * `model`: the fitted [lme4::lmerMod-class] object.
#' * `formula_str`: user-readable formula string (with original column
#'   names).
#' * `poly_coefs`: coefs from [stats::poly()] needed by [predict_gca()].
#' * `ot_scale`: the factor, \eqn{\sqrt{N - 1}}{sqrt(N - 1)}, that the
#'   [stats::poly()] terms were multiplied by, also needed by
#'   [predict_gca()].
#' * `degree`: polynomial degree.
#' * `col_names`: original column names (for back-mapping in summary
#'   tables).
#' * `time_prenormalised`: logical; was the time column used as-is
#'   because it was already normalised to `[0, 1]`?
#' * `time_coverage`: per tone, the first and last normalised time over the
#'   rows the model fits, as a data frame with `tone`, `t_first` and
#'   `t_last`. On a rescaled axis every tone runs from 0 to 1. On a time
#'   column used as it is, such as `time_prop` with no f0 at an end point, a
#'   tone can stop short of 0 or 1, and [predict_gca()] then extrapolates
#'   its curve to the ends.
#' * `convergence_warning`: `NULL` or the captured warning message.
#' * `singular`: logical; is the fit singular ([lme4::isSingular()])? Some
#'   random effect then has a variance of 0, or is linearly dependent on the
#'   others in its term, as with a correlation of -1 or 1.
#' * `speaker_tone`: logical; does the model have the speaker-by-tone term?
#'   `FALSE` when `random_slope_speaker_tone = FALSE`, or when the rows the
#'   model fits have fewer than 3 speakers or too few rows for its random
#'   effects.
#' * `speaker_tone_note`: `NULL`, or the sentence saying why the
#'   speaker-by-tone term was left out (also shown as a message).
#' * `item_tone`: logical; does the model have the item-by-tone term?
#'   `FALSE` when `random_slope_item_tone = FALSE`, or when it was left out.
#' * `item_tone_note`: `NULL`, or the sentences saying why the item-by-tone
#'   term was left out (also shown as a message).
#' * `counts`: the number of observations, speakers, items, tokens and
#'   tones in the rows the model fits, as a named integer vector.
#'
#' @seealso
#' * [predict_gca()] for prediction on a time grid.
#' * [fit_polynomial()] for a per-token (non-mixed-effects) alternative.
#' * [fit_gamm()] for the GAMM-based alternative when smooth (non-polynomial)
#'   tone shapes are preferred.
#'
#' @references
#' Mirman, D. (2014). \emph{Growth Curve Analysis and Visualization Using
#' R}. Chapman and Hall/CRC.
#'
#' Bates, D., Mächler, M., Bolker, B., & Walker, S. (2015). Fitting
#' linear mixed-effects models using lme4. \emph{Journal of Statistical
#' Software}, 67(1), 1–48. \doi{10.18637/jss.v067.i01}
#'
#' Xu, C., & Zhang, C. (2024). A cross-linguistic review of citation
#' tone production studies: Methodology and recommendations.
#' \emph{The Journal of the Acoustical Society of America}, 156(4),
#' 2538–2565. \doi{10.1121/10.0032356}
#'
#' @examples
#' \dontrun{
#' data(sample_f0)
#' normed <- normalise_f0(sample_f0,
#'                        f0      = "f0_Hz",
#'                        speaker = "speaker",
#'                        tone    = "tone")
#' gca <- fit_gca(normed,
#'                f0      = "f0_st",
#'                time    = "time",
#'                token   = "token",
#'                tone    = "tone",
#'                speaker = "speaker",
#'                item    = "char",
#'                degree  = 2,
#'                random_slope_speaker      = FALSE,
#'                random_slope_item         = FALSE,
#'                random_slope_speaker_tone = TRUE)   # the default
#' gca$formula_str
#' # f0_st ~ (ot1 + ot2) * tone + (1 | speaker) +
#' #   (1 + ot1 + ot2 | speaker:tone) + (1 | char)
#' predict_gca(gca, n = 100)
#' }
#' @export
#' @importFrom dplyr group_by mutate ungroup
#' @importFrom rlang .data
#' @importFrom stats poly as.formula
fit_gca <- function(data,
                    f0      = "f0",
                    time    = "time",
                    token   = "token",
                    tone    = "tone",
                    speaker = "speaker",
                    item    = "item",
                    degree                    = 2,
                    random_intercept_speaker  = TRUE,
                    random_intercept_item     = TRUE,
                    random_slope_speaker      = TRUE,
                    random_slope_item         = FALSE,
                    random_slope_speaker_tone = TRUE,
                    random_slope_item_tone    = FALSE,
                    time_normalised           = c("auto", "no", "yes")) {

  time_normalised <- match.arg(time_normalised)
  if (!degree %in% 1:3) {
    stop("`degree` must be 1, 2, or 3.", call. = FALSE)
  }
  required <- c(f0, time, token, tone, speaker, item)
  missing_cols <- setdiff(required, names(data))
  if (length(missing_cols) > 0) {
    stop("Column(s) not found in data: ",
         paste(missing_cols, collapse = ", "), call. = FALSE)
  }
  if (!requireNamespace("lme4", quietly = TRUE)) {
    stop("lme4 is required to fit GCA models. Install with install.packages('lme4').",
         call. = FALSE)
  }

  # --- Data prep: time normalisation to [0, 1] -------------------------------
  # Per-token rescale from the token's first f0 (0) to its last (1), unless
  # the column is already normalised (detected, or declared via
  # time_normalised); then it is used as it is.
  ts  <- resolve_time_norm(data, time, token, time_normalised, f0 = f0)
  dat <- data
  dat$.time_norm <- ts$time_norm

  # Keep the rows the model fits. The axis above runs from each token's first
  # f0 to its last, so rows without f0 do not move it. poly() below builds
  # its basis on the rows it is given: rows lmer() leaves out would shift the
  # basis, and so the coefficients, and NA time (rows before a token's first
  # f0 or after its last, or a landmark axis outside its tier) would stop
  # poly(). lmer() leaves out a row with no f0, no time or no tone, and
  # a row with no speaker or item only when the model has a term for that
  # column (the random effects below; with none chosen, the model gets
  # (1 | item)). A missing value in a column the model does not use keeps
  # the row, as before.
  base_rows <- is.finite(dat$.time_norm) &
    is.finite(suppressWarnings(as.numeric(dat[[f0]]))) &
    f0_rows(dat, f0) &                 # 0 in a column in Hz is no f0
    !is.na(dat[[tone]])
  by_item <- random_slope_item || random_intercept_item
  model_rows <- function(speaker_tone, item_tone) {
    uses_speaker <- random_slope_speaker || random_intercept_speaker || speaker_tone
    uses_item    <- by_item || item_tone || !uses_speaker
    rows <- base_rows
    if (uses_speaker) rows <- rows & !is.na(dat[[speaker]])
    if (uses_item)    rows <- rows & !is.na(dat[[item]])
    rows
  }

  # Speaker x tone needs 3 or more speakers in the rows it would fit. With 1
  # speaker, speaker:tone has the same levels as tone, so it soaks up the
  # tone effect it should test (lmerTest then gives a denominator df near
  # 0, with no warning); with 2 the fit is singular. lme4 also stops when
  # the rows are no more than the term's random effects (degree + 1 for
  # each speaker and tone pair), which sparse data can reach where the
  # model without the term still fits. Leave it out and say so, rather
  # than fail: the rest of the model is still worth fitting.
  st_why <- function(rows) {
    spk     <- dat[[speaker]][rows]
    n_spk   <- length(unique(spk))
    n_pairs <- nrow(unique(data.frame(spk, dat[[tone]][rows])))
    if (n_spk < 3) {
      paste0("the rows the model fits have ",
             if (n_spk == 0) "no speakers" else
               paste0("only ", n_spk, if (n_spk == 1) " speaker" else " speakers"),
             ", and it needs at least 3")
    } else if (sum(rows) <= n_pairs * (degree + 1)) {
      paste0("the rows the model fits have only ", sum(rows), " f0 samples, and ",
             "it needs more than ", n_pairs * (degree + 1), " (", degree + 1,
             " for each of the ", n_pairs, " speaker and tone pairs)")
    }
  }
  # Item x tone is for items that occur with more than one tone (a syllable
  # read in several tones): a word is then an item in a tone. The checks
  # run in this order. With no items it has nothing to group. With one
  # item per tone it is the same grouping as tone, and it soaks up the tone
  # effect, as speaker:tone does with 1 speaker. With one tone per item it
  # is the same grouping as item, so it is (1 + ot | item): next to by-item
  # slopes it repeats them, and next to a by-item intercept only, its
  # intercept repeats that one (the two variances cannot be told apart).
  # With no by-item term it stays, as by-item slopes. The row limit is the
  # one above. Each gives the reason and what follows from it.
  it_why <- function(rows) {
    pairs   <- unique(data.frame(i = dat[[item]][rows], t = dat[[tone]][rows]))
    n_items <- length(unique(pairs$i))
    n_pairs <- nrow(pairs)
    one_tone <- paste0("each item has only one tone in the rows the model fits, so ",
                       "item and tone pairs are the same groups as items")
    if (n_items == 0) {
      "the rows the model fits have no items."
    } else if (all(table(pairs$t) < 2)) {
      paste0("each tone has only one item in the rows the model fits, so item and ",
             "tone pairs are the same groups as tones. The tone differences are then ",
             "those of these items, not of tones in general.")
    } else if (n_pairs == n_items && random_slope_item) {
      paste0(one_tone, ". The by-item slopes already give each item its own ",
             "height and shape.")
    } else if (n_pairs == n_items && random_intercept_item) {
      paste0(one_tone, ". The intercept of Item \u00d7 tone would repeat the by-item ",
             "intercept. By-item slopes give each item its own shape.")
    } else if (sum(rows) <= n_pairs * (degree + 1)) {
      # With one tone per item (no by-item term here), there is no
      # difference between an item's tones to lose, but each item's shape
      paste0("the rows the model fits have only ", sum(rows), " f0 samples, and it ",
             "needs more than ", n_pairs * (degree + 1), " (", degree + 1, " for each ",
             "of the ", n_pairs, " item and tone pairs). ",
             if (n_pairs == n_items) "Each item's own shape is then not modelled"
             else "How an item differs between its tones is then not modelled",
             ", so p-values can look stronger than they are.")
    }
  }
  # Each term is checked on the rows the model fits with the terms still in.
  # Leaving one out can change those rows (a row with no speaker or item
  # stays once no term uses that column), so the checks run again until
  # neither leaves anything out. A term left out is then tried again on the
  # rows of the final model with it added, and comes back if every term
  # passes there. Its note is taken on those rows when it still fails
  # there. When it passes there, it is out because adding it narrows the
  # rows (to those with an item, or a speaker) so that the other term
  # fails, and the note says so. The app's Show R code makes the same
  # checks (gca_terms_check(), gca_ui.R).
  first_fail <- function(st, it) {
    rows <- model_rows(st, it)
    if (st && !is.null(w <- st_why(rows))) return(list(term = "st", why = w))
    if (it && !is.null(w <- it_why(rows))) return(list(term = "it", why = w))
    NULL
  }
  keep <- c(st = isTRUE(random_slope_speaker_tone), it = isTRUE(random_slope_item_tone))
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
    rows <- model_rows(with_t[["st"]], with_t[["it"]])
    w <- if (t == "st") st_why(rows) else it_why(rows)
    if (is.null(w)) w <- if (t == "st") {
      paste0("with it in, the model would fit only the rows with a speaker, and ",
             "Item \u00d7 tone could not be used on those rows")
    } else {
      paste0("with it in, the model would fit only the rows with an item, and ",
             "Speaker \u00d7 tone could not be used on those rows.")
    }
    why[[t]] <- w
  }
  speaker_tone <- keep[["st"]]
  item_tone    <- keep[["it"]]
  speaker_tone_note <- if (!is.null(why$st)) paste0(
    "Speaker \u00d7 tone was left out because ", why$st, ". Differences in ",
    "tone shape are then tested against how much single f0 samples vary, ",
    "so p-values will look stronger than they are.")
  item_tone_note <- if (!is.null(why$it))
    paste0("Item \u00d7 tone was left out because ", why$it)
  if (!is.null(speaker_tone_note)) message(speaker_tone_note)
  if (!is.null(item_tone_note)) message(item_tone_note)
  fit_rows <- model_rows(speaker_tone, item_tone)
  if (!all(fit_rows)) dat <- dat[fit_rows, , drop = FALSE]
  if (length(unique(dat$.time_norm)) <= degree) {
    stop("Too few rows to fit: a degree ", degree, " curve needs at least ",
         degree + 1, " distinct time points among the rows with f0, time, ",
         "tone, and the speaker and item the model uses.", call. = FALSE)
  }

  # Orthogonal polynomials; cache coefs so predict_gca() can reuse the basis.
  # poly() gives columns of unit length, so each has an SD of about
  # 1 / sqrt(N): random slopes on values that small make lmer() take many
  # times longer (181 s in place of about 25 s on sample_f0, f0_st, with
  # speaker x tone).
  # Scaled to SD 1, the model is the same up to optimiser tolerance; only the
  # ot coefficients change units.
  poly_matrix <- stats::poly(dat$.time_norm, degree)
  poly_coefs  <- attr(poly_matrix, "coefs")
  ot_scale    <- sqrt(nrow(dat) - 1)
  ot_names    <- paste0("ot", seq_len(degree))
  for (i in seq_len(degree)) dat[[ot_names[i]]] <- poly_matrix[, i] * ot_scale

  # Internal short names for formula building. Original columns are retained
  # so users can still locate them after the fit.
  dat$.f0      <- dat[[f0]]
  dat$.tone    <- tone_factor(dat[[tone]])   # Chinese tone names in order
  dat$.speaker <- as.factor(dat[[speaker]])
  dat$.item    <- as.factor(dat[[item]])
  time_coverage <- tone_time_coverage(dat$.time_norm, dat$.tone)

  # --- Formula construction --------------------------------------------------
  ot_terms   <- paste(ot_names, collapse = " + ")
  fixed_part <- paste0(".f0 ~ (", ot_terms, ") * .tone")

  random_parts <- character(0)
  if (random_slope_speaker) {
    random_parts <- c(random_parts,
                      paste0("(1 + ", ot_terms, " | .speaker)"))
  } else if (random_intercept_speaker) {
    random_parts <- c(random_parts, "(1 | .speaker)")
  }
  if (speaker_tone) {
    random_parts <- c(random_parts,
                      paste0("(1 + ", ot_terms, " | .speaker:.tone)"))
  }
  if (random_slope_item) {
    random_parts <- c(random_parts,
                      paste0("(1 + ", ot_terms, " | .item)"))
  } else if (random_intercept_item) {
    random_parts <- c(random_parts, "(1 | .item)")
  }
  if (item_tone) {
    random_parts <- c(random_parts,
                      paste0("(1 + ", ot_terms, " | .item:.tone)"))
  }
  if (length(random_parts) == 0) random_parts <- "(1 | .item)"

  formula_str <- paste0(fixed_part, " + ", paste(random_parts, collapse = " + "))

  # Display formula with original column names (for the Shiny summary box,
  # for citation("shinytone"), or for reporting in papers).
  display_random <- character(0)
  if (random_slope_speaker) {
    display_random <- c(display_random,
                        paste0("(1 + ", ot_terms, " | ", speaker, ")"))
  } else if (random_intercept_speaker) {
    display_random <- c(display_random, paste0("(1 | ", speaker, ")"))
  }
  if (speaker_tone) {
    display_random <- c(display_random,
                        paste0("(1 + ", ot_terms, " | ", speaker, ":", tone, ")"))
  }
  if (random_slope_item) {
    display_random <- c(display_random,
                        paste0("(1 + ", ot_terms, " | ", item, ")"))
  } else if (random_intercept_item) {
    display_random <- c(display_random, paste0("(1 | ", item, ")"))
  }
  if (item_tone) {
    display_random <- c(display_random,
                        paste0("(1 + ", ot_terms, " | ", item, ":", tone, ")"))
  }
  if (length(display_random) == 0) display_random <- paste0("(1 | ", item, ")")
  display_formula <- paste0(f0, " ~ (", ot_terms, ") * ", tone,
                            " + ", paste(display_random, collapse = " + "))

  # --- Fit with warning capture ---------------------------------------------
  warn_msg <- NULL
  model <- withCallingHandlers(
    lme4::lmer(stats::as.formula(formula_str), data = dat, REML = TRUE),
    warning = function(w) {
      warn_msg <<- conditionMessage(w)
      invokeRestart("muffleWarning")
    }
  )

  # The groups in the rows the model fits, for a summary that matches the
  # fit (a speaker with no f0 does not count). NA is not a group.
  n_groups <- function(x) length(unique(x[!is.na(x)]))
  counts <- c(observations = nrow(dat), speakers = n_groups(dat[[speaker]]),
              items = n_groups(dat[[item]]), tokens = n_groups(dat[[token]]),
              tones = n_groups(dat$.tone))

  structure(
    list(
      model               = model,
      formula_str         = display_formula,
      poly_coefs          = poly_coefs,
      ot_scale            = ot_scale,
      degree              = degree,
      col_names           = list(f0 = f0, time = time, token = token,
                                 tone = tone, speaker = speaker, item = item),
      time_prenormalised  = ts$prenormalised,
      time_coverage       = time_coverage,
      convergence_warning = warn_msg,
      singular            = lme4::isSingular(model),
      speaker_tone        = speaker_tone,
      speaker_tone_note   = speaker_tone_note,
      item_tone           = item_tone,
      item_tone_note      = item_tone_note,
      counts              = counts
    ),
    class = "shinytone_gca"
  )
}


#' Predict population-level f0 contours from a GCA fit
#'
#' @description
#' Generates population-average per-tone f0 curves from a fitted
#' [fit_gca()] model. Useful for plotting predicted contours, comparing
#' tones at a glance, or feeding into downstream Chao numeral
#' summarisation via [contour_to_chao()].
#'
#' @details
#' Internally:
#'
#' 1. Build a `(time, tone)` grid with `n` evenly-spaced points across
#'    `[0, 1]` for every tone level the model knows about.
#' 2. Re-compute the orthogonal polynomial basis on that grid using the
#'    cached coefficients and scale from [fit_gca()] (this ensures the
#'    basis matches what the model was fit with, not a fresh one).
#' 3. Call [stats::predict()] on the lme4 model with `re.form = NA`, so
#'    only fixed effects contribute (random effects are integrated out
#'    to the population mean).
#'
#' Note that the returned predictions are on the scale of the f0 column
#' used to fit the model (typically semitones, if you passed
#' `f0 = "f0_st"` from [normalise_f0()]).
#'
#' @param gca_obj An object of class `"shinytone_gca"` returned by
#'   [fit_gca()].
#' @param n Number of time points across `[0, 1]`. Default `100`.
#'
#' @return A data frame with columns `time`, `f0_predicted`, `tone`. The
#'   attribute `time_coverage` is the fit's `time_coverage`: where each
#'   tone's fitted rows start and end on the time axis, so a curve that is
#'   extrapolated to 0 or 1 can be spotted (`NULL` for a fit made by an
#'   earlier version).
#'
#' @seealso [fit_gca()] for the model fit. [contour_to_chao()] for
#'   converting the predicted contours to Chao numerals.
#'
#' @references
#' Mirman, D. (2014). \emph{Growth Curve Analysis and Visualization Using
#' R}. Chapman and Hall/CRC.
#'
#' Xu, C., & Zhang, C. (2024). A cross-linguistic review of citation
#' tone production studies: Methodology and recommendations.
#' \emph{The Journal of the Acoustical Society of America}, 156(4),
#' 2538–2565. \doi{10.1121/10.0032356}
#'
#' @export
predict_gca <- function(gca_obj, n = 100) {
  if (!inherits(gca_obj, "shinytone_gca")) {
    stop("`gca_obj` must be a shinytone_gca object from fit_gca().",
         call. = FALSE)
  }
  model      <- gca_obj$model
  degree     <- gca_obj$degree
  poly_coefs <- gca_obj$poly_coefs

  dat <- model@frame
  tone_levels <- levels(dat$.tone)

  time_seq <- seq(0, 1, length.out = n)
  newdata  <- expand.grid(.time_norm = time_seq, .tone = tone_levels,
                          stringsAsFactors = FALSE)
  newdata$.tone <- factor(newdata$.tone, levels = tone_levels)

  # The scale fit_gca() gave the terms (1 for a fit made before it did)
  ot_scale  <- if (is.null(gca_obj$ot_scale)) 1 else gca_obj$ot_scale
  poly_pred <- stats::poly(newdata$.time_norm, degree, coefs = poly_coefs)
  for (k in seq_len(degree)) {
    newdata[[paste0("ot", k)]] <- poly_pred[, k] * ot_scale
  }

  # lme4 needs the grouping factors present even with re.form = NA;
  # the values are ignored once REs are dropped.
  newdata$.speaker <- dat$.speaker[1]
  newdata$.item    <- dat$.item[1]

  newdata$f0_predicted <- stats::predict(model, newdata = newdata,
                                          re.form = NA,
                                          allow.new.levels = TRUE)

  out <- data.frame(
    time         = newdata$.time_norm,
    f0_predicted = newdata$f0_predicted,
    tone         = as.character(newdata$.tone),
    stringsAsFactors = FALSE
  )
  attr(out, "time_coverage") <- gca_obj$time_coverage
  out
}
