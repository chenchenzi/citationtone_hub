# =============================================================================
# Growth Curve Analysis (GCA) fitting.
#
# Thin convenience wrapper around lme4::lmer() that prepares the data the way
# citation-tone GCA typically wants:
#   * time normalised to [0, 1] within each token, from its first f0 to its
#     last
#   * orthogonal polynomials of the requested degree on normalised time
#   * fixed effects: (ot1 + ... + otK) * tone
#   * conventional random effects on speaker and item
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
#' tone, with conventional by-speaker and by-item random effects. GCA is a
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
#'    for them. Build orthogonal polynomial terms
#'    `ot1`, `ot2`, ..., `otK` on the normalised time of these rows using
#'    [stats::poly()], caching the basis coefficients so that
#'    [predict_gca()] can reuse them. Rows without f0 inside a token then
#'    leave the coefficients unchanged, and rows with no time (a landmark
#'    axis outside its tier, or outside a segment's first-to-last f0) are
#'    left out.
#' 3. Construct an `lmer` formula of the form
#'    `f0 ~ (ot1 + ... + otK) * tone + (random effects)` using the
#'    options below to decide which random effects to include.
#' 4. Fit the model with REML, capturing any convergence warning so the
#'    caller can decide whether to act on it.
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
#' ## Choosing the random-effects structure
#'
#' The defaults follow conventional GCA practice for citation-tone work:
#' by-speaker random intercepts and slopes on the polynomial terms,
#' plus a by-item random intercept. Add by-item slopes if items vary
#' systematically in shape, or drop random slopes when convergence is
#' difficult.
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
#'                random_slope_speaker = FALSE,
#'                random_slope_item    = FALSE)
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
  uses_speaker <- random_slope_speaker || random_intercept_speaker
  uses_item    <- random_slope_item || random_intercept_item || !uses_speaker
  fit_rows <- is.finite(dat$.time_norm) &
    is.finite(suppressWarnings(as.numeric(dat[[f0]]))) &
    f0_rows(dat, f0) &                 # 0 in a column in Hz is no f0
    !is.na(dat[[tone]])
  if (uses_speaker) fit_rows <- fit_rows & !is.na(dat[[speaker]])
  if (uses_item)    fit_rows <- fit_rows & !is.na(dat[[item]])
  if (!all(fit_rows)) dat <- dat[fit_rows, , drop = FALSE]
  if (length(unique(dat$.time_norm)) <= degree) {
    stop("Too few rows to fit: a degree ", degree, " curve needs at least ",
         degree + 1, " distinct time points among the rows with f0, time, ",
         "tone, and the speaker and item the model uses.", call. = FALSE)
  }

  # Orthogonal polynomials; cache coefs so predict_gca() can reuse the basis.
  poly_matrix <- stats::poly(dat$.time_norm, degree)
  poly_coefs  <- attr(poly_matrix, "coefs")
  ot_names    <- paste0("ot", seq_len(degree))
  for (i in seq_len(degree)) dat[[ot_names[i]]] <- poly_matrix[, i]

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
  if (random_slope_item) {
    random_parts <- c(random_parts,
                      paste0("(1 + ", ot_terms, " | .item)"))
  } else if (random_intercept_item) {
    random_parts <- c(random_parts, "(1 | .item)")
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
  if (random_slope_item) {
    display_random <- c(display_random,
                        paste0("(1 + ", ot_terms, " | ", item, ")"))
  } else if (random_intercept_item) {
    display_random <- c(display_random, paste0("(1 | ", item, ")"))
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

  structure(
    list(
      model               = model,
      formula_str         = display_formula,
      poly_coefs          = poly_coefs,
      degree              = degree,
      col_names           = list(f0 = f0, time = time, token = token,
                                 tone = tone, speaker = speaker, item = item),
      time_prenormalised  = ts$prenormalised,
      time_coverage       = time_coverage,
      convergence_warning = warn_msg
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
#'    cached coefficients from [fit_gca()] (this ensures the basis
#'    matches what the model was fit with, not a fresh one).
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

  poly_pred <- stats::poly(newdata$.time_norm, degree, coefs = poly_coefs)
  for (k in seq_len(degree)) {
    newdata[[paste0("ot", k)]] <- poly_pred[, k]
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
