# =============================================================================
# Generalised Additive Mixed Model (GAMM) fitting for f0 contours.
#
# Thin convenience wrapper around mgcv::bam() that prepares the data the way
# citation-tone GAMM analysis typically wants:
#   * time normalised to [0, 1] within each token, from its first f0 to its
#     last (a sequential landmark axis, <tier>_tseq or <tier>_tbound, keeps
#     its own 0-to-n-segments scale)
#   * tone-by-time smooths (separate or reference-plus-difference)
#   * optional speaker random smooths (Soskuthy 2021 strategies)
#   * optional AR1 autocorrelation correction
#
# For non-standard model structures, use mgcv::bam() / mgcv::gam() directly.
# =============================================================================

#' Fit a Generalised Additive Mixed Model (GAMM) to f0 contours
#'
#' @description
#' Fits a Generalised Additive Mixed Model with smooth (non-polynomial)
#' tone-by-time interactions. GAMMs are an increasingly common
#' alternative to GCA for dynamic speech analysis because they capture
#' arbitrary smooth contour shapes without requiring the user to
#' choose a polynomial degree (Wood 2017; Sóskuthy 2021;
#' Xu & Zhang 2024).
#'
#' This is a convenience wrapper around [mgcv::bam()] that prepares the
#' data, builds a smooth-based formula with optional difference smooths
#' and speaker random smooths, fits the model, and optionally refits
#' with an AR1 correlation. For non-standard model structures, call
#' [mgcv::bam()] or [mgcv::gam()] directly.
#'
#' @details
#' ## What the function does internally
#'
#' 1. Normalise time to `[0, 1]` per token, from its first f0 (0) to its
#'    last f0 (1), so rows without f0 at a token's edges do not move it (see
#'    [resolve_time_norm()]). If the time column is *already* normalised
#'    (e.g. `token_t01` from [normalise_time_token()]), it is detected with
#'    [time_already_normalised()] and used as it is; override with
#'    `time_normalised`. A sequential landmark axis (`<tier>_tseq` or
#'    `<tier>_tbound` from [normalise_time_landmarks()], where segment `i`
#'    runs from `i - 1` to `i`) is recognised by name and also used as it
#'    is, on its own `0`-to-`n` scale, so the segment boundaries stay at
#'    whole numbers. A per-token rescale would put them at 1/n, 2/n, ...,
#'    and would stretch a token whose first or last segment has no f0.
#' 2. Coerce `tone`, `speaker`, `item`, and (for difference smooths) an
#'    ordered `tone_ord` to factors with treatment contrasts.
#' 3. Build the formula based on `smooth_type` and `random_smooth`.
#' 4. Fit with [mgcv::bam()] using `discrete = TRUE` for speed on large
#'    datasets, capturing warnings.
#' 5. If `use_ar1 = TRUE`, estimate `rho` from the lag-1 autocorrelation
#'    of the residuals computed *within* tokens (pooling only genuine
#'    within-token neighbours, not across token boundaries), then refit
#'    with that `rho` plus per-token `AR.start` to correct for
#'    within-token correlation. `AR.start` marks each token's first row
#'    that is fitted, so rows without f0 at its start do not hide it.
#'    Inside a token the AR1 series does not restart at a gap: [mgcv::bam()]
#'    leaves out the rows without f0, so the samples on either side of a
#'    gap count as neighbours, whether or not those rows are kept.
#'
#' Rows are put in order of token and normalised time. Rows at the same
#' time keep their order in `data`, so give the rows of each token in time
#' order: the AR1 correction runs along that order.
#'
#' ## On `<tier>_tseq`, an f0 jump at each boundary
#'
#' On a `<tier>_tseq` from [normalise_time_landmarks()], a stretch without
#' f0 between two syllables takes no room: syllable 1's last f0 and
#' syllable 2's first f0 are both at 1. A falling syllable followed by a
#' high level one jumps in f0 there, with no time to make the jump. One
#' smooth per tone cannot follow such a jump, and raising `k` does not
#' help: the curve runs through the middle of the jump and misses both
#' syllables near the boundary. To model the whole word, use
#' `<tier>_tbound`: it keeps the stretch without f0 at each boundary, so
#' the two sides of a jump are a gap apart and one smooth can follow it,
#' and the boundaries still sit at whole numbers. `token_t01` from
#' [normalise_time_token()] keeps the stretch too (and the syllables'
#' duration ratio), but the boundary falls at a different point in each
#' token. Or model each syllable on its own, with one token per syllable on
#' `<tier>_t01` and a label for its tone pattern and place.
#'
#' ## Choosing `smooth_type`
#'
#' * `"separate"` (default) fits one smooth per tone with `s(time,
#'   by = tone)`. Each tone curve is estimated independently.
#' * `"difference"` fits a reference smooth plus difference smooths via
#'   an ordered factor. Lets you test whether each non-reference tone
#'   significantly differs from the reference at any point along the
#'   time axis.
#'
#' ## Random smooth strategies
#'
#' Following Sóskuthy (2021), several patterns are supported via
#' `random_smooth`:
#'
#' * `"speaker"`: single by-speaker factor smooth `s(time, speaker,
#'   bs = "fs", m = 1)`. Fastest, basic random-curve modelling.
#' * `"speaker_tone"`: interaction factor smooth `s(time, speaker.tone,
#'   bs = "fs", m = 1)` letting each speaker-tone combination have its
#'   own random curve.
#' * `"speaker_by_tone"`: by-speaker factor smooths separately per tone.
#' * `"ref_diff"`: reference by-speaker smooth plus tone-difference
#'   random smooths, matched to `smooth_type = "difference"`.
#' * `"none"`: no by-speaker random smooth. Speakers get a random intercept
#'   if `random_intercept_speaker` is `TRUE`.
#'
#' Refer to Sóskuthy (2021) for guidance on choosing between these.
#'
#' ## Items
#'
#' An item is the word or syllable type that several tokens share. By
#' default items get a random intercept, `s(item, bs = "re")`: an item can
#' have a higher or lower f0 overall, and its contour shape is that of the
#' other items with the same tone. `random_smooth_item` has the options of
#' `random_smooth`, for items: `"item"`, `"item_tone"`, `"item_by_tone"` and
#' `"ref_diff"`. Items can then differ in contour shape too. The smooths
#' include the intercepts, so `s(item, bs = "re")` is left out.
#'
#' The choice depends on how many tones an item occurs with. When each item
#' has one tone (a Chinese character, say), `"item"` is enough, as an item's
#' smooth covers its one tone, and a message says so. `"item_tone"` is then
#' the same model. `"item_by_tone"` and `"ref_diff"` only let items vary more
#' in one tone than in another, which is hard to estimate from few items per
#' tone. When many items occur with two or more tones (a syllable without
#' its tone, say),
#' `"ref_diff"` lets an item's overall f0 and its shape differ between its
#' tones. With `"item"` alone, such differences count as part of the tones,
#' and the tone differences can look more certain than they are.
#'
#' ## Duration
#'
#' With a `duration` column, the model adds `s(duration)`. Duration then
#' moves every tone's curve up or down by the same amount, and
#' [predict_gamm()] leaves that term out. With `duration_by_tone = TRUE`,
#' duration can also change each tone's contour. The duration terms are
#' then
#'
#' * for `smooth_type = "difference"`, `s(duration)`,
#'   `s(duration, by = tone.ord)`, `ti(time, duration)` and
#'   `ti(time, duration, by = tone.ord)`;
#' * for `smooth_type = "separate"`, `s(duration, by = tone)` and
#'   `ti(time, duration, by = tone)`.
#'
#' Each `ti()` term has `k = c(k, 5)` and `bs = c(bs, "cr")`. That is the
#' time smooth's own basis and `k` for time, and a cubic regression spline
#' with 5 basis functions for duration. [predict_gamm()] then draws each tone at
#' its own median token duration, with the duration terms kept. Give one
#' duration per token, such as `token_f0_dur` from [contour_duration()]. A
#' column that varies within a token counts as its mean over the token's
#' rows. A token with two or more tones, such as a whole word with a tone
#' label per syllable, gives one value for each tone: its mean over that
#' tone's rows.
#'
#' @param data A long-format data frame with one row per f0 sample.
#' @param f0,time,token,tone,speaker,item Column names. Tone levels follow
#'   a factor's own levels, or else [sort_tones()]: traditional Chinese tone
#'   names in their traditional order, then the other labels in natural
#'   order (`T2` before `T10`, `35` before `214`, whether the codes are
#'   numbers or text). The first level is the reference.
#' @param duration Optional column name with a duration covariate,
#'   normally one value per token. Use `NULL` to omit the duration smooth.
#' @param k Basis dimension for the time smooth. Default `10`.
#' @param bs Spline basis type passed to [mgcv::s()]. Default `"tp"`
#'   (thin-plate regression spline).
#' @param smooth_type Either `"separate"` (one smooth per tone via
#'   `s(time, by = tone)`) or `"difference"` (reference smooth plus
#'   difference smooths via an ordered factor).
#' @param random_intercept_speaker,random_intercept_item Logical;
#'   include the corresponding `s(..., bs = "re")` random intercept.
#' @param random_smooth One of `"none"`, `"speaker"`, `"speaker_tone"`,
#'   `"speaker_by_tone"`, or `"ref_diff"`. See Details.
#' @param use_ar1 Logical. If `TRUE`, fit once, estimate `rho` from the
#'   residuals' lag-1 autocorrelation, then refit with that `rho`.
#' @param time_normalised One of `"auto"` (default: detect an
#'   already-normalised `[0, 1]` time column, or a `<tier>_tseq` or
#'   `<tier>_tbound` column, and use it as-is), `"no"` (always rescale to
#'   `[0, 1]` within each
#'   token), `"yes"` (declare the column already normalised to `[0, 1]`),
#'   or `"sequential"` (declare a sequential landmark axis running from 0
#'   to the number of segments, whatever its name). See
#'   [resolve_time_norm()].
#' @param duration_by_tone Logical. If `TRUE`, duration can change each
#'   tone's contour. The model then adds duration smooths by tone and
#'   `ti(time, duration)` interactions by tone (see Duration in Details).
#'   Needs a `duration` column. Default `FALSE`, which gives `s(duration)`
#'   alone.
#' @param random_smooth_item One of `"none"` (default), `"item"`,
#'   `"item_tone"`, `"item_by_tone"`, or `"ref_diff"`: by-item random smooths
#'   in place of the item intercept. See Items in Details.
#'
#' @return An S3 object of class `"shinytone_gamm"`, a list with:
#' * `model`: the fitted [mgcv::bam()] object.
#' * `formula_str`: user-readable formula string.
#' * `rho`: `NULL` or the AR1 rho value.
#' * `convergence_warning`: `NULL`, or the warnings \pkg{mgcv} gave while
#'   fitting, each once, as a character vector. The warning in
#'   `repeated_smooths` is not among them.
#' * `repeated_smooths`: `TRUE` when \pkg{mgcv} warned that the "model has
#'   repeated 1-d smooths of same variable". You can ignore this warning. It
#'   only indicates that several smooths in the model are over time, in the
#'   fixed effects and the random effects (Wieling 2025).
#' * `smooth_type`, `random_smooth`, `random_smooth_item`: passed through
#'   (needed by [predict_gamm()]).
#' * `col_names`: original column names, for back-mapping.
#' * `time_prenormalised`: logical; was the time column used as-is
#'   because it was already normalised (to `[0, 1]`, or as a sequential
#'   landmark axis)?
#' * `time_axis`: `"unit"` for a `[0, 1]` axis, or `"sequential"` for a
#'   landmark axis kept on its `0`-to-`n` scale.
#' * `time_range`: the range of the time axis over the rows the model
#'   fits (rows with f0), which [predict_gamm()] predicts across;
#'   `c(0, 1)` on a unit axis.
#' * `n_segments`: segments on a sequential axis, counted over the rows
#'   the model fits (`1` on a unit axis).
#' * `time_coverage`: per tone, the first and last time on the axis over
#'   the rows the model fits, as a data frame with `tone`, `t_first` and
#'   `t_last`. On a rescaled axis every tone runs from 0 to 1. On a time
#'   column used as it is, such as `time_prop` with no f0 at an end point, a
#'   tone can stop short of 0 or 1, and [predict_gamm()] then extrapolates
#'   its curve to the ends.
#' * `duration_by_tone`: `TRUE` when the model has the duration terms by
#'   tone (`FALSE` without a duration column).
#' * `duration_median`: with a duration column, the median token duration
#'   of each tone (one value per token and tone, over the rows the model
#'   fits), as a numeric vector named by tone, in tone level order; else
#'   `NULL`.
#' * `data_key`: a hash of the f0 values of each token the model is fitted
#'   to, which [compare_gamm()] checks. `predictor_keys` has one for each
#'   predictor in the model, named by its column.
#'
#' @seealso
#' * [predict_gamm()] for per-tone prediction on a time grid.
#' * [compare_gamm()] to compare models by AIC.
#' * [fit_gca()] for the polynomial-based mixed-effects alternative.
#'
#' @references
#' Sóskuthy, M. (2021). Evaluating generalised additive mixed modelling
#' strategies for dynamic speech analysis. \emph{Journal of Phonetics},
#' 84, 101017. \doi{10.1016/j.wocn.2020.101017}
#'
#' Wieling, M. (2025). \emph{Generalized additive modeling} (lab notes).
#' University of Groningen.
#' \url{https://www.let.rug.nl/wieling/Statistics/GAM-Intro/lab/}
#'
#' Wood, S. N. (2017). \emph{Generalized Additive Models: An Introduction
#' with R} (2nd ed.). Chapman and Hall/CRC.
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
#' gamm <- fit_gamm(normed,
#'                  f0          = "f0_st",
#'                  time        = "time",
#'                  token       = "token",
#'                  tone        = "tone",
#'                  speaker     = "speaker",
#'                  item        = "char",
#'                  k           = 10,
#'                  smooth_type = "separate",
#'                  random_smooth = "speaker",
#'                  use_ar1     = TRUE)
#' predict_gamm(gamm, n = 200)
#' }
#' @export
#' @importFrom dplyr group_by mutate ungroup arrange n
#' @importFrom rlang .data
#' @importFrom stats as.formula resid acf contrasts<- predict
fit_gamm <- function(data,
                     f0       = "f0",
                     time     = "time",
                     token    = "token",
                     tone     = "tone",
                     speaker  = "speaker",
                     item     = "item",
                     duration = NULL,
                     k                        = 10,
                     bs                       = "tp",
                     smooth_type              = c("separate", "difference"),
                     random_intercept_speaker = TRUE,
                     random_intercept_item    = TRUE,
                     random_smooth            = c("none", "speaker",
                                                  "speaker_tone",
                                                  "speaker_by_tone",
                                                  "ref_diff"),
                     use_ar1                  = FALSE,
                     time_normalised          = c("auto", "no", "yes",
                                                  "sequential"),
                     duration_by_tone         = FALSE,
                     random_smooth_item       = c("none", "item",
                                                  "item_tone",
                                                  "item_by_tone",
                                                  "ref_diff")) {

  smooth_type     <- match.arg(smooth_type)
  random_smooth   <- match.arg(random_smooth)
  random_smooth_item <- match.arg(random_smooth_item)
  time_normalised <- match.arg(time_normalised)
  if (!is.logical(duration_by_tone) || length(duration_by_tone) != 1 ||
      is.na(duration_by_tone)) {
    stop("`duration_by_tone` must be TRUE or FALSE.", call. = FALSE)
  }
  if (duration_by_tone && is.null(duration)) {
    stop("duration_by_tone = TRUE needs a duration column. Pass one with ",
         "duration = \"<column>\".", call. = FALSE)
  }

  required <- c(f0, time, token, tone, speaker, item)
  if (!is.null(duration)) required <- c(required, duration)
  missing_cols <- setdiff(required, names(data))
  if (length(missing_cols) > 0) {
    stop("Column(s) not found in data: ",
         paste(missing_cols, collapse = ", "), call. = FALSE)
  }
  if (!requireNamespace("mgcv", quietly = TRUE)) {
    stop("mgcv is required to fit GAMM models. Install with install.packages('mgcv').",
         call. = FALSE)
  }

  # --- Data prep -----------------------------------------------------------
  # Time to [0, 1]: a per-token rescale from the first f0 (0) to the last
  # (1), unless the column is already normalised (detected, or declared via
  # time_normalised); then it is used as it is (see resolve_time_norm() in
  # time_norm.R). A sequential landmark axis (<tier>_tseq or
  # <tier>_tbound: segment i runs from i - 1 to i) is used as it is on its
  # own scale, so the segment boundaries stay at whole numbers.
  sequential <- time_normalised == "sequential" ||
    (time_normalised == "auto" && grepl("_(tseq|tbound)$", time))
  if (sequential) {
    tv  <- as_time_numeric(data[[time]], time)
    fin <- tv[is.finite(tv)]
    if (length(fin) == 0 || min(fin) < -1e-8) {
      stop("'", time, "' is used as a sequential landmark axis, which runs ",
           "from 0 upward, but it has negative or no finite values. Pass ",
           "time_normalised = \"no\" to rescale per token instead.",
           call. = FALSE)
    }
    # Counted over all rows here; recounted below over the rows bam() fits.
    n_segments <- max(1L, as.integer(ceiling(max(fin) - 1e-8)))
    ts <- list(time_norm = tv, prenormalised = TRUE)
    time_axis  <- "sequential"
    time_range <- range(fin)
  } else {
    ts <- resolve_time_norm(data, time, token, time_normalised, f0 = f0)
    time_axis  <- "unit"
    time_range <- c(0, 1)
    n_segments <- 1L
  }
  dat <- data
  dat$.time_norm <- ts$time_norm

  dat$.f0      <- dat[[f0]]
  # 0 in a column in Hz is no f0, as on the time axis: bam() leaves it out.
  dat$.f0[!f0_rows(data, f0)] <- NA
  dat$.tone    <- tone_factor(dat[[tone]])   # Chinese tone names in order
  dat$.speaker <- as.factor(dat[[speaker]])
  dat$.item    <- as.factor(dat[[item]])
  dat$.token   <- as.factor(dat[[token]])
  if (!is.null(duration)) dat$.duration <- as.numeric(dat[[duration]])

  # Token, then time. Rows at the same time (one syllable's last f0 and the
  # next one's first on a <tier>_tseq) keep their input order, so the AR1
  # series does not depend on how the sort breaks ties.
  dat <- as.data.frame(dat[order(dat$.token, dat$.time_norm, seq_len(nrow(dat))), ])

  if (smooth_type == "difference") {
    dat$.tone_ord <- ordered(dat$.tone, levels = levels(dat$.tone))
    stats::contrasts(dat$.tone_ord) <- "contr.treatment"
  }
  if (random_smooth == "speaker_tone") {
    dat$.speaker_tone <- interaction(dat$.speaker, dat$.tone, drop = TRUE)
  }
  if (random_smooth_item == "item_tone") {
    dat$.item_tone <- interaction(dat$.item, dat$.tone, drop = TRUE)
  }

  # --- Formula construction ------------------------------------------------
  if (smooth_type == "separate") {
    smooth_term <- sprintf('s(.time_norm, by = .tone, k = %d, bs = "%s")', k, bs)
    fixed_part  <- paste0(".f0 ~ .tone + ", smooth_term)
  } else {
    ref_smooth  <- sprintf('s(.time_norm, k = %d, bs = "%s")', k, bs)
    diff_smooth <- sprintf('s(.time_norm, by = .tone_ord, k = %d, bs = "%s")', k, bs)
    fixed_part  <- paste0(".f0 ~ .tone_ord + ", ref_smooth, " + ", diff_smooth)
  }
  dur_term <- if (is.null(duration)) "" else
    paste0(" + ", paste(gamm_duration_terms(
      smooth_type, duration_by_tone, time = ".time_norm", duration = ".duration",
      tone = if (smooth_type == "difference") ".tone_ord" else ".tone", k = k, bs = bs),
      collapse = " + "))

  # Speaker terms, then item terms. Random smooths include the intercepts.
  smooths <- function(strategy, group) gamm_random_smooths(
    strategy, smooth_type, time = ".time_norm", group = group,
    group_tone = paste0(group, "_tone"), tone = ".tone", tone_ord = ".tone_ord", k = k)
  random_parts <- c(
    if (random_smooth != "none") smooths(random_smooth, ".speaker")
    else if (random_intercept_speaker) 's(.speaker, bs = "re")',
    if (random_smooth_item != "none") smooths(random_smooth_item, ".item")
    else if (random_intercept_item) 's(.item, bs = "re")')
  formula_str  <- paste(c(paste0(fixed_part, dur_term), random_parts), collapse = " + ")

  # Start-event marker for AR1, on each token's first row that bam() fits.
  # bam() leaves out rows that lack a model variable, such as rows without
  # f0 at the edges of a padded track. A marker on such a row is lost with
  # it, and the AR1 correction then runs on from one token into the next.
  fitted_row <- stats::complete.cases(
    dat[intersect(all.vars(stats::as.formula(formula_str)), names(dat))])
  first_fit  <- which(fitted_row)
  first_fit  <- first_fit[!duplicated(dat$.token[first_fit])]
  dat$.start_event <- seq_len(nrow(dat)) %in% first_fit

  if (!random_smooth_item %in% c("none", "item") &&
      !gamm_items_cross(dat$.item[fitted_row], dat$.tone[fitted_row])) {
    message("Each item in '", item, "' occurs with only one tone, so ",
            "random_smooth_item = \"item\" is enough.")
  }

  # A sequential axis is predicted across the span bam() fits, so rows
  # without f0 at the edges do not stretch the prediction grid past the data.
  # On a <tier>_tseq or <tier>_tbound from normalise_time_landmarks() that
  # span is 0 to n.
  # Its segments are counted over the same rows, so a segment with no f0 at
  # all does not count.
  if (sequential) {
    fit_t <- dat$.time_norm[fitted_row & is.finite(dat$.time_norm)]
    if (length(fit_t) > 0) {
      time_range <- range(fit_t)
      n_segments <- max(1L, as.integer(ceiling(max(fit_t) - 1e-8)))
    }
    if (time_normalised == "auto") {
      message("Time column '", time, "' is a sequential landmark axis; ",
              "using it as-is (0 to ", n_segments, ") so segment boundaries ",
              "stay at whole numbers. Pass time_normalised = \"no\" to force ",
              "per-token rescaling.")
    }
  }

  display_formula <- build_gamm_display_formula(
    smooth_type, random_smooth,
    f0, time, tone, speaker, item, duration,
    k, bs, random_intercept_speaker, random_intercept_item,
    duration_by_tone = duration_by_tone,
    random_smooth_item = random_smooth_item
  )

  # --- Fit -----------------------------------------------------------------
  # Every warning of the fit and of the AR1 refit is kept, so a later one
  # does not hide an earlier one.
  warn_msgs <- character(0)
  keep_warning <- function(w) {
    warn_msgs <<- c(warn_msgs, conditionMessage(w))
    invokeRestart("muffleWarning")
  }
  model <- withCallingHandlers(
    mgcv::bam(stats::as.formula(formula_str), data = dat, discrete = TRUE),
    warning = keep_warning
  )

  rho_val <- NULL
  if (use_ar1) {
    # Estimate rho from the lag-1 autocorrelation *within* tokens, not across
    # the flat concatenation: a plain acf() would count every token boundary as
    # an adjacent pair and bias rho. grouped_acf() pools only genuine
    # within-token neighbours (the same series bam's AR.start whitens).
    init_res <- stats::resid(model)
    init_tok <- as.character(dat$.token)
    if (!is.null(model$na.action)) {
      init_tok <- init_tok[-as.integer(model$na.action)]
    }
    rho_val <- if (length(init_tok) == length(init_res) && !anyNA(init_res)) {
      grouped_acf(init_res, init_tok, max_lag = 1)$acf[2]
    } else {
      stats::acf(init_res, plot = FALSE, na.action = stats::na.pass)$acf[2]
    }
    model <- withCallingHandlers(
      mgcv::bam(stats::as.formula(formula_str), data = dat,
                rho = rho_val, AR.start = dat$.start_event, discrete = TRUE),
      warning = keep_warning
    )
  }

  # Not a problem with the fit: time is in several smooths, fixed and random,
  # as designed (Wieling 2025). Told apart from the others.
  repeated  <- grepl("repeated 1-d smooths of same variable", warn_msgs, fixed = TRUE)
  warn_msgs <- unique(warn_msgs[!repeated])

  structure(
    list(
      model               = model,
      formula_str         = display_formula,
      rho                 = rho_val,
      convergence_warning = if (length(warn_msgs)) warn_msgs,
      repeated_smooths    = any(repeated),
      smooth_type         = smooth_type,
      random_smooth       = random_smooth,
      random_smooth_item  = random_smooth_item,
      col_names           = list(f0 = f0, time = time, token = token,
                                 tone = tone, speaker = speaker, item = item,
                                 duration = duration),
      time_prenormalised  = ts$prenormalised,
      time_axis           = time_axis,
      time_range          = time_range,
      n_segments          = n_segments,
      time_coverage       = tone_time_coverage(dat$.time_norm[fitted_row],
                                               dat$.tone[fitted_row]),
      duration_by_tone    = duration_by_tone,
      duration_median     = if (!is.null(duration))
                              gamm_tone_durations(dat[fitted_row, , drop = FALSE]),
      data_key            = gamm_data_key(dat[fitted_row, , drop = FALSE]),
      predictor_keys      = gamm_predictor_keys(dat[fitted_row, , drop = FALSE],
                                                all.vars(stats::as.formula(formula_str)),
                                                list(time = time, tone = tone, speaker = speaker,
                                                     item = item, duration = duration)),
      data_for_predict    = dat
    ),
    class = "shinytone_gamm"
  )
}


# The random smooths over time for one grouping factor, speaker or item, as
# formula terms with the names given: `group`, `group_tone` (the factor of
# the two together), `tone`, and `tone_ord` (the ordered factor of difference
# smooths). `strategy` is a value of fit_gamm()'s random_smooth or
# random_smooth_item other than "none". Internal helper for fit_gamm() and
# build_gamm_display_formula(); the GAMM tab's R code builds the same terms.
gamm_random_smooths <- function(strategy, smooth_type, time, group, group_tone,
                                tone, tone_ord, k) {
  fs <- function(g, by = NULL)
    sprintf('s(%s, %s, %sbs = "fs", m = 1, k = %d)', time, g,
            if (is.null(by)) "" else paste0("by = ", by, ", "), k)
  switch(sub("^(speaker|item)", "group", strategy),
    group         = fs(group),
    group_tone    = fs(group_tone),
    # by the plain tone factor with either smooth type
    group_by_tone = fs(group, tone),
    ref_diff      = c(fs(group), fs(group, if (smooth_type == "difference") tone_ord else tone)))
}


# TRUE when an item occurs with two or more tones, so that by-item smooths by
# tone have something to tell apart. An item with one tone has its whole
# contour in the plain by-item smooth. `item` and `tone` are those of the rows
# the model fits. Internal helper for fit_gamm().
gamm_items_cross <- function(item, tone) {
  pairs <- unique(data.frame(item = as.character(item), tone = as.character(tone)))
  anyDuplicated(pairs$item) > 0
}


# What AIC needs to be the same in two models: the f0 series of the tokens,
# which are also the AR1 series. The names of the tokens and their order do
# not matter. With `value`, a predictor, the key is of that predictor's values
# along each f0 series. `dat` holds the rows the model fits, sorted by token
# and time. Internal helper for fit_gamm() and compare_gamm().
gamm_data_key <- function(dat, value = NULL) {
  if (!is.null(value) && !is.numeric(value)) value <- enc2utf8(as.character(value))
  if (is.numeric(value)) value <- as.numeric(value)
  f0   <- as.numeric(dat$.f0)
  rows <- split(seq_along(f0), as.character(dat$.token))
  rlang::hash(sort(vapply(rows, function(i) rlang::hash(list(f0[i], value[i])), character(1),
                          USE.NAMES = FALSE), method = "radix"))
}


# A key for each predictor in the model, named by the user's columns. Two
# fits with one formula can still be two models, as after tokens got another
# tone label in Curate. Internal helper for fit_gamm().
gamm_predictor_keys <- function(dat, model_vars, col_names) {
  internal <- c(time = ".time_norm", tone = ".tone", speaker = ".speaker",
                item = ".item", duration = ".duration")
  used <- c(time = TRUE, tone = TRUE,
            speaker  = any(c(".speaker", ".speaker_tone") %in% model_vars),
            item     = any(c(".item", ".item_tone") %in% model_vars),
            duration = ".duration" %in% model_vars)
  roles <- names(internal)[used]
  stats::setNames(vapply(roles, function(r) gamm_data_key(dat, dat[[internal[[r]]]]), character(1)),
                  unlist(col_names[roles]))
}


# The duration terms of the model formula, with the names given: `time`,
# `duration`, and `tone` (the factor the smooths go by: the ordered factor
# for difference smooths, the plain one for separate smooths). Without
# `by_tone`, s(duration) alone. With it, duration smooths by tone and
# ti(time, duration) by tone, with the reference terms for difference
# smooths. A ti() term has the time smooth's own basis and k for time, and
# a cubic regression spline with 5 basis functions for duration (ti()
# itself defaults to "cr" for both). Internal helper for fit_gamm() and
# build_gamm_display_formula(); the GAMM tab's R code builds the same terms.
gamm_duration_terms <- function(smooth_type, by_tone, time, duration, tone, k, bs) {
  if (!isTRUE(by_tone)) return(sprintf("s(%s)", duration))
  ti_args <- sprintf('k = c(%d, 5), bs = c("%s", "cr")', as.integer(k), bs)
  if (smooth_type == "difference") {
    c(sprintf("s(%s)", duration),
      sprintf("s(%s, by = %s)", duration, tone),
      sprintf("ti(%s, %s, %s)", time, duration, ti_args),
      sprintf("ti(%s, %s, by = %s, %s)", time, duration, tone, ti_args))
  } else {
    c(sprintf("s(%s, by = %s)", duration, tone),
      sprintf("ti(%s, %s, by = %s, %s)", time, duration, tone, ti_args))
  }
}


# The rows bam() fits: those with every model variable. A tone, speaker or
# item that only other rows carry has no smooth or effect in the model.
# Internal helper for predict_gamm() and the functions built on it.
gamm_fit_rows <- function(gamm_obj) {
  dat      <- gamm_obj$data_for_predict
  fit_vars <- intersect(all.vars(stats::formula(gamm_obj$model)), names(dat))
  dat[stats::complete.cases(dat[fit_vars]), , drop = FALSE]
}


# One duration per token and tone, over the rows `dat` (the rows the model
# fits, from gamm_fit_rows()): the mean of .duration over the token's rows
# of that tone, which is its one value for a per-token column. A token of
# one tone has one row; a whole word as a token, with a tone label per
# syllable (T1T4_1, T1T4_2), has one per label, so that each label has
# durations. A data frame with `token`, `tone` (a factor in the fit's tone
# level order) and `duration`, in token order. Internal helper.
gamm_token_durations <- function(dat) {
  tok   <- droplevels(as.factor(dat$.token))
  tonef <- droplevels(as.factor(dat$.tone))
  code  <- (as.integer(tok) - 1L) * nlevels(tonef) + as.integer(tonef)
  key   <- factor(code, levels = sort(unique(code)))
  dur   <- tapply(dat$.duration, key, mean)
  first <- match(levels(key), as.character(key))
  data.frame(token    = as.character(tok)[first],
             tone     = factor(as.character(tonef)[first], levels = levels(tonef)),
             duration = as.numeric(dur),
             stringsAsFactors = FALSE)
}


# Per tone, the `prob` quantile of its tokens' durations (one value per
# token, gamm_token_durations()), as a numeric vector named by tone in tone
# level order. prob = 0.5 is the median, from stats::median(), as the
# GAMM tab's R code computes it. Internal helper.
gamm_tone_durations <- function(dat, prob = 0.5) {
  td <- gamm_token_durations(dat)
  q  <- if (isTRUE(all.equal(prob, 0.5))) function(x) stats::median(x)
        else function(x) stats::quantile(x, prob, names = FALSE)
  vapply(split(td$duration, td$tone), q, numeric(1))
}


# The terms predict() leaves out for a population-level curve: the random
# effects, and s(.duration) on a fit without duration by tone (its curves
# are drawn at the mean duration, with that term left out). A fit with
# duration by tone keeps its duration terms. Internal helper for
# predict_gamm() and the functions built on it.
gamm_exclude_terms <- function(gamm_obj) {
  labels <- vapply(gamm_obj$model$smooth, function(s) s$label, character(1))
  left_out <- c("s(.speaker)", "s(.item)",
                "s(.time_norm,.speaker)", "s(.time_norm,.speaker_tone)",
                "s(.time_norm,.item)", "s(.time_norm,.item_tone)",
                if (!is.null(gamm_obj$col_names$duration) && !isTRUE(gamm_obj$duration_by_tone))
                  "s(.duration)")
  # A smooth by tone has one term per tone, such as
  # s(.time_norm,.speaker):.tone_ordT2. predict() leaves a term out only by
  # its full name, so each of them is named.
  labels[sub(":.*$", "", labels) %in% left_out]
}


# The new data for one tone's curve: `time` along the time axis, the
# reference speaker and item (the first level of each among the fitted rows
# `dat`; their terms are left out by gamm_exclude_terms()), and `duration`
# (one value, or one per time point) when the model has a duration term.
# Internal helper for predict_gamm() and the functions built on it.
gamm_newdata <- function(gamm_obj, tone, time, duration = NULL,
                         dat = gamm_fit_rows(gamm_obj)) {
  fit_levels     <- function(x) levels(droplevels(x))
  tone_levels    <- fit_levels(dat$.tone)
  speaker_levels <- fit_levels(dat$.speaker)
  item_levels    <- fit_levels(dat$.item)
  n  <- length(time)
  nd <- data.frame(
    .time_norm = time,
    .speaker   = factor(rep(speaker_levels[1], n), levels = speaker_levels),
    .item      = factor(rep(item_levels[1],    n), levels = item_levels),
    stringsAsFactors = FALSE
  )
  if (gamm_obj$smooth_type == "separate") {
    nd$.tone <- factor(rep(tone, n), levels = tone_levels)
  } else {
    nd$.tone_ord <- ordered(rep(tone, n), levels = tone_levels)
    stats::contrasts(nd$.tone_ord) <- "contr.treatment"
    if (gamm_obj$random_smooth == "speaker_by_tone" ||
        identical(gamm_obj$random_smooth_item, "item_by_tone")) {
      nd$.tone <- factor(rep(tone, n), levels = tone_levels)
    }
  }
  if (gamm_obj$random_smooth == "speaker_tone") {
    # Any level of the fit will do, as the term is left out. The reference
    # speaker's own level for this tone may not exist: a speaker can have no
    # tokens of a tone.
    speaker_tones    <- fit_levels(dat$.speaker_tone)
    nd$.speaker_tone <- factor(rep(speaker_tones[1], n), levels = speaker_tones)
  }
  if (identical(gamm_obj$random_smooth_item, "item_tone")) {
    item_tones    <- fit_levels(dat$.item_tone)
    nd$.item_tone <- factor(rep(item_tones[1], n), levels = item_tones)
  }
  if (!is.null(gamm_obj$col_names$duration)) {
    nd$.duration <- rep(as.numeric(duration), length.out = n)
  }
  nd
}


# Build the user-readable display formula. Internal helper used by fit_gamm().
build_gamm_display_formula <- function(smooth_type, random_smooth,
                                       f0, time, tone, speaker, item, duration,
                                       k, bs,
                                       random_intercept_speaker,
                                       random_intercept_item,
                                       duration_by_tone = FALSE,
                                       random_smooth_item = "none") {
  tone_display <- if (smooth_type == "difference") paste0(tone, ".ord") else tone

  if (smooth_type == "separate") {
    fixed <- sprintf('%s ~ %s + s(%s, by = %s, k = %d, bs = "%s")',
                     f0, tone, time, tone, k, bs)
  } else {
    fixed <- sprintf('%s ~ %s.ord + s(%s, k = %d, bs = "%s") + s(%s, by = %s.ord, k = %d, bs = "%s")',
                     f0, tone, time, k, bs, time, tone, k, bs)
  }
  if (!is.null(duration)) {
    fixed <- paste0(fixed, " + ", paste(gamm_duration_terms(
      smooth_type, duration_by_tone, time = time, duration = duration,
      tone = tone_display, k = k, bs = bs), collapse = " + "))
  }

  smooths <- function(strategy, group) gamm_random_smooths(
    strategy, smooth_type, time = time, group = group,
    group_tone = paste0(group, ".", tone), tone = tone, tone_ord = tone_display, k = k)
  randoms <- c(
    if (random_smooth != "none") smooths(random_smooth, speaker)
    else if (random_intercept_speaker) sprintf('s(%s, bs = "re")', speaker),
    if (random_smooth_item != "none") smooths(random_smooth_item, item)
    else if (random_intercept_item) sprintf('s(%s, bs = "re")', item))
  if (length(randoms) > 0) {
    fixed <- paste0(fixed, " + ", paste(randoms, collapse = " + "))
  }
  fixed
}


#' Predict population-level f0 smooth curves from a GAMM fit
#'
#' @description
#' Generates per-tone population-average smooth curves from a fitted
#' [fit_gamm()] model. Useful for plotting predicted contours with
#' confidence bands, comparing tones at a glance, or feeding into
#' downstream Chao numeral summarisation via [contour_to_chao()].
#'
#' @details
#' Internally:
#'
#' 1. Build a per-tone time grid with `n` evenly-spaced points across
#'    `[0, 1]`, or, for a fit on a sequential landmark axis
#'    (`<tier>_tseq` or `<tier>_tbound`), across the part of that axis the
#'    model was fitted to (rows with f0), so the curves keep the segment
#'    boundaries at whole numbers and are not extrapolated into stretches no
#'    token was measured in. On a `<tier>_tseq` or `<tier>_tbound` from
#'    [normalise_time_landmarks()] that part is normally `0` to `n`: it is
#'    less only when no token has f0 in its first or last segment (on a
#'    `<tier>_tseq`, f0 at two times). On a `[0, 1]` axis the grid always runs
#'    from 0 to 1, so a tone whose fitted rows stop short of 0 or 1 (on a
#'    time column used as it is) is extrapolated there; the `time_coverage`
#'    attribute shows where each tone's rows start and end.
#' 2. Set random-effect columns (speaker, item, and any random-smooth
#'    grouping factors) to the first level of their respective factors;
#'    these reference values are placeholders that don't affect the
#'    prediction once the corresponding terms are excluded.
#' 3. Identify the random-effect terms that need to be excluded so the
#'    prediction reflects only the population-average fixed smooths. A
#'    by-speaker smooth by tone has one term per tone, and each is excluded.
#' 4. Call [stats::predict()] on the mgcv model with `exclude =
#'    <random terms>` and `se.fit = TRUE` to also return standard
#'    errors.
#'
#' With a duration column, the curves of a fit without `duration_by_tone`
#' are drawn at the mean duration, with `s(duration)` left out too. A fit
#' with `duration_by_tone = TRUE` draws each tone at its own median token
#' duration (the fit's `duration_median`) and keeps the duration terms, so
#' each curve shows that tone's contour at a typical duration for it.
#'
#' Predictions are on the scale of the f0 column used to fit the model
#' (typically semitones if you passed `f0 = "f0_st"` from
#' [normalise_f0()]).
#'
#' @param gamm_obj An object of class `"shinytone_gamm"` from
#'   [fit_gamm()].
#' @param n Number of time points across the time axis. Default `200`.
#'
#' @return A data frame with columns `time`, `f0_predicted`, `se`,
#'   `tone`, carrying the fit's `time_axis` (`"unit"` or `"sequential"`),
#'   `n_segments` and `time_coverage` (where each tone's fitted rows start
#'   and end on the time axis; `NULL` for a fit made by an earlier version)
#'   as attributes of the same names. A fit with `duration_by_tone = TRUE`
#'   also gives `duration_at`: the duration each tone is drawn at, a
#'   numeric vector named by tone.
#'
#' @seealso [fit_gamm()] for the model fit. [contour_to_chao()] for
#'   converting the predicted contours to Chao numerals.
#'   [gamm_tone_differences()] for the differences between the curves, and
#'   [predict_gamm_duration()] and [predict_gamm_surface()] for each tone at
#'   several durations.
#'
#' @references
#' Sóskuthy, M. (2021). Evaluating generalised additive mixed modelling
#' strategies for dynamic speech analysis. \emph{Journal of Phonetics},
#' 84, 101017. \doi{10.1016/j.wocn.2020.101017}
#'
#' Xu, C., & Zhang, C. (2024). A cross-linguistic review of citation
#' tone production studies: Methodology and recommendations.
#' \emph{The Journal of the Acoustical Society of America}, 156(4),
#' 2538–2565. \doi{10.1121/10.0032356}
#'
#' @export
predict_gamm <- function(gamm_obj, n = 200) {
  if (!inherits(gamm_obj, "shinytone_gamm")) {
    stop("`gamm_obj` must be a shinytone_gamm object from fit_gamm().",
         call. = FALSE)
  }
  model <- gamm_obj$model

  # The tones, the reference speaker and item, and the durations come from
  # the rows bam() fits, as the time range does. A tone, speaker or item
  # that only rows without f0 carry has no smooth or effect in the model, so
  # it is not predicted and is not the reference.
  dat           <- gamm_fit_rows(gamm_obj)
  tone_levels   <- levels(droplevels(dat$.tone))
  time_seq      <- gamm_time_grid(gamm_obj, n)
  dur_at        <- gamm_curve_durations(gamm_obj, dat)
  # Random-effect terms to exclude from prediction (population-average).
  exclude_terms <- gamm_exclude_terms(gamm_obj)

  plot_rows <- vector("list", length(tone_levels))
  for (i in seq_along(tone_levels)) {
    tone_i <- tone_levels[i]
    nd <- gamm_newdata(gamm_obj, tone_i, time_seq,
                       duration = if (!is.null(dur_at)) dur_at[[tone_i]], dat = dat)
    preds <- stats::predict(model, newdata = nd, type = "response",
                            exclude = exclude_terms, se.fit = TRUE)
    plot_rows[[i]] <- data.frame(
      time         = time_seq,
      f0_predicted = preds$fit,
      se           = preds$se.fit,
      tone         = tone_i,
      stringsAsFactors = FALSE
    )
  }

  out <- gamm_axis_attrs(do.call(rbind, plot_rows), gamm_obj)
  attr(out, "time_coverage") <- gamm_obj$time_coverage
  if (isTRUE(gamm_obj$duration_by_tone)) attr(out, "duration_at") <- dur_at
  out
}


# The time grid of the curves: n points across [0, 1], or across the part
# of a sequential axis the model fits (the fit's time_range). Fits saved
# before time_range existed were always on [0, 1]. Internal helper for
# predict_gamm() and the functions built on it.
gamm_time_grid <- function(gamm_obj, n = 200) {
  time_range <- if (is.null(gamm_obj$time_range)) c(0, 1) else gamm_obj$time_range
  seq(time_range[1], time_range[2], length.out = n)
}


# The duration each tone's curve is drawn at, as a numeric vector named by
# tone in tone level order, over the fitted rows `dat`: with duration by
# tone, each tone's own median token duration (the fit's duration_median,
# or worked out again for a fit that lacks it); else the mean duration over
# the rows, the same for every tone, whose term is left out anyway. NULL
# without a duration column. Internal helper for predict_gamm() and the
# functions built on it.
gamm_curve_durations <- function(gamm_obj, dat = gamm_fit_rows(gamm_obj)) {
  if (is.null(gamm_obj$col_names$duration)) return(NULL)
  tone_levels <- levels(droplevels(dat$.tone))
  if (isTRUE(gamm_obj$duration_by_tone)) {
    at <- gamm_obj$duration_median
    if (is.null(at) || !all(tone_levels %in% names(at))) at <- gamm_tone_durations(dat)
    return(at[tone_levels])
  }
  stats::setNames(rep(mean(dat$.duration, na.rm = TRUE), length(tone_levels)), tone_levels)
}


# The time axis attributes predict_gamm() gives its curves, for the curves
# of the functions built on it. Internal helper.
gamm_axis_attrs <- function(out, gamm_obj) {
  attr(out, "time_axis")  <- if (is.null(gamm_obj$time_axis)) "unit" else gamm_obj$time_axis
  attr(out, "n_segments") <- if (is.null(gamm_obj$n_segments)) 1L else gamm_obj$n_segments
  out
}


#' Predict each tone's contour at a short, a median and a long duration
#'
#' @description
#' For a [fit_gamm()] fit with `duration_by_tone = TRUE`, predicts each
#' tone's population-level contour at several durations of its own: by
#' default the 10th, 50th and 90th percentile of the tone's token durations.
#' The curves show how duration changes each tone's contour.
#'
#' @details
#' The durations are those of the tone's tokens, one value per token (its
#' mean over the tone's rows the model fits), so a tone is drawn only at durations
#' its own tokens have. The curve at the 50th percentile is the one
#' [predict_gamm()] draws. Random effects are left out, and the duration
#' terms are kept, as in [predict_gamm()].
#'
#' @param gamm_obj An object of class `"shinytone_gamm"` from [fit_gamm()],
#'   fitted with a `duration` column and `duration_by_tone = TRUE`.
#' @param probs Percentiles of each tone's token durations, as
#'   probabilities. Default `c(0.1, 0.5, 0.9)`.
#' @param n Number of time points across the time axis. Default `200`.
#' @param labels A label for each of `probs`. `NULL` (default) gives
#'   `"short"`, `"median"` and `"long"` for three probabilities in
#'   increasing order with 0.5 in the middle, and the percentile (`"25%"`)
#'   otherwise.
#'
#' @return A data frame with columns `tone`, `duration_label` (a factor
#'   with `labels` as levels, in the order of `probs`), `prob`, `duration`
#'   (the tone's duration at `prob`, in the duration column's units),
#'   `time`, `f0_predicted` and `se`. Tones come in the fit's tone level
#'   order. Like [predict_gamm()], it carries the fit's `time_axis` and
#'   `n_segments` as attributes.
#'
#' @seealso [fit_gamm()], [predict_gamm()], [predict_gamm_surface()] for
#'   a grid of time and duration, [gamm_tone_differences()].
#'
#' @examples
#' \dontrun{
#' fit <- fit_gamm(dat, f0 = "f0_st", time = "time", token = "token",
#'                 tone = "tone", speaker = "speaker", item = "item",
#'                 duration = "token_f0_dur", duration_by_tone = TRUE)
#' curves <- predict_gamm_duration(fit)
#' library(ggplot2)
#' ggplot(curves, aes(time, f0_predicted, colour = duration_label)) +
#'   geom_line() +
#'   facet_wrap(~ tone)
#' }
#' @export
predict_gamm_duration <- function(gamm_obj, probs = c(0.1, 0.5, 0.9), n = 200,
                                  labels = NULL) {
  gamm_check_duration_by_tone(gamm_obj, "predict_gamm_duration")
  if (!is.numeric(probs) || !length(probs) || anyNA(probs) ||
      any(probs < 0 | probs > 1)) {
    stop("`probs` must be probabilities between 0 and 1.", call. = FALSE)
  }
  if (is.null(labels)) {
    # Words only for three sorted percentiles with the median in the middle,
    # so "median" is always the 50th percentile
    words  <- length(probs) == 3 && !is.unsorted(probs, strictly = TRUE) &&
              isTRUE(all.equal(probs[2], 0.5))
    labels <- if (words) c("short", "median", "long")
              else paste0(signif(100 * probs, 3), "%")
  }
  labels <- as.character(labels)
  if (length(labels) != length(probs) || anyDuplicated(labels)) {
    stop("`labels` must give one label per probability in `probs`, each its own.",
         call. = FALSE)
  }

  model       <- gamm_obj$model
  dat         <- gamm_fit_rows(gamm_obj)
  tone_levels <- levels(droplevels(dat$.tone))
  time_seq    <- gamm_time_grid(gamm_obj, n)
  exclude     <- gamm_exclude_terms(gamm_obj)
  # One named vector per probability: the tone's duration there
  dur_at      <- lapply(probs, function(p) gamm_tone_durations(dat, p))

  rows <- list()
  for (tone_i in tone_levels) for (j in seq_along(probs)) {
    d  <- dur_at[[j]][[tone_i]]
    nd <- gamm_newdata(gamm_obj, tone_i, time_seq, duration = d, dat = dat)
    preds <- stats::predict(model, newdata = nd, type = "response",
                            exclude = exclude, se.fit = TRUE)
    rows[[length(rows) + 1L]] <- data.frame(
      tone           = tone_i,
      duration_label = labels[j],
      prob           = probs[j],
      duration       = d,
      time           = time_seq,
      f0_predicted   = as.numeric(preds$fit),
      se             = as.numeric(preds$se.fit),
      stringsAsFactors = FALSE
    )
  }
  out <- do.call(rbind, rows)
  out$duration_label <- factor(out$duration_label, levels = labels)
  rownames(out) <- NULL
  gamm_axis_attrs(out, gamm_obj)
}


# Stop unless `gamm_obj` is a fit_gamm() fit whose duration terms vary by
# tone; `fn` names the function in the message. Internal helper.
gamm_check_duration_by_tone <- function(gamm_obj, fn) {
  if (!inherits(gamm_obj, "shinytone_gamm")) {
    stop("`gamm_obj` must be a shinytone_gamm object from fit_gamm().",
         call. = FALSE)
  }
  if (!isTRUE(gamm_obj$duration_by_tone)) {
    stop(fn, "() needs a fit with duration_by_tone = TRUE. ",
         "Without it, duration moves every tone's curve up or down by the same ",
         "amount and does not change its shape.", call. = FALSE)
  }
  invisible(TRUE)
}


#' Predict each tone's f0 over a grid of time and duration
#'
#' @description
#' For a [fit_gamm()] fit with `duration_by_tone = TRUE`, predicts each
#' tone's population-level f0 at every combination of time and duration on a
#' grid. Drawn as a heatmap with contour lines, the grid shows how duration
#' changes the tone across all its durations, not only at the few that
#' [predict_gamm_duration()] takes.
#'
#' @details
#' Each tone has its own durations: evenly spaced from the 5th to the 95th
#' percentile of its token durations by default, so the grid leaves out the
#' shortest and longest tokens, where the model has little data. A token has
#' one duration, its mean over the rows the model fits. A tone whose two
#' percentiles are the same duration is predicted at that one duration only.
#' Random effects are left out, as in [predict_gamm()], and at the same
#' duration the values are those of [predict_gamm_duration()]. A heatmap does
#' not show uncertainty, so read it with those curves and their confidence
#' intervals.
#'
#' `itsadug::fvisgam()` draws the same kind of plot for one tone at a time,
#' with `rm.ranef = TRUE`.
#'
#' @param gamm_obj An object of class `"shinytone_gamm"` from [fit_gamm()],
#'   fitted with a `duration` column and `duration_by_tone = TRUE`.
#' @param range The lowest and highest percentile of each tone's token
#'   durations, as probabilities. Default `c(0.05, 0.95)`.
#' @param n_time,n_duration Number of points along time and along duration.
#'   Defaults `100` and `50`.
#' @param se Logical. If `TRUE` (default), also return standard errors.
#'   `FALSE` is faster.
#'
#' @return A data frame with one row per tone, duration and time point, and
#'   columns `tone`, `duration` (in the duration column's units), `time`,
#'   `f0_predicted` and, with `se = TRUE`, `se`. Tones come in the fit's
#'   tone level order. Like [predict_gamm()], it carries the fit's
#'   `time_axis` and `n_segments` as attributes.
#'
#' @seealso [predict_gamm_duration()] for curves at a few durations, with
#'   confidence intervals. [fit_gamm()], [predict_gamm()].
#'
#' @examples
#' \dontrun{
#' fit <- fit_gamm(dat, f0 = "f0_st", time = "time", token = "token",
#'                 tone = "tone", speaker = "speaker", item = "item",
#'                 duration = "token_f0_dur", duration_by_tone = TRUE)
#' surface <- predict_gamm_surface(fit)
#' library(ggplot2)
#' ggplot(surface[surface$tone == "1", ], aes(time, duration)) +
#'   geom_raster(aes(fill = f0_predicted)) +
#'   geom_contour(aes(z = f0_predicted), colour = "black")
#' }
#' @export
predict_gamm_surface <- function(gamm_obj, range = c(0.05, 0.95), n_time = 100,
                                 n_duration = 50, se = TRUE) {
  gamm_check_duration_by_tone(gamm_obj, "predict_gamm_surface")
  if (!is.numeric(range) || length(range) != 2 || anyNA(range) ||
      range[1] < 0 || range[2] > 1 || range[1] >= range[2]) {
    stop("`range` must be two probabilities between 0 and 1, the lower one first.",
         call. = FALSE)
  }
  if (!is.numeric(n_time) || !is.numeric(n_duration) ||
      length(n_time) != 1 || length(n_duration) != 1 ||
      !isTRUE(n_time >= 2) || !isTRUE(n_duration >= 2)) {
    stop("`n_time` and `n_duration` must each be a number of 2 or more.", call. = FALSE)
  }

  model       <- gamm_obj$model
  dat         <- gamm_fit_rows(gamm_obj)
  tone_levels <- levels(droplevels(dat$.tone))
  time_seq    <- gamm_time_grid(gamm_obj, n_time)
  exclude     <- gamm_exclude_terms(gamm_obj)
  lowest      <- gamm_tone_durations(dat, range[1])
  highest     <- gamm_tone_durations(dat, range[2])

  rows <- lapply(tone_levels, function(tone_i) {
    # Equal but for rounding error counts as one duration
    ends    <- c(lowest[[tone_i]], highest[[tone_i]])
    dur_seq <- if (isTRUE(all.equal(ends[1], ends[2]))) ends[1]
               else seq(ends[1], ends[2], length.out = n_duration)
    grid    <- expand.grid(time = time_seq, duration = dur_seq)
    nd      <- gamm_newdata(gamm_obj, tone_i, grid$time, duration = grid$duration, dat = dat)
    preds   <- stats::predict(model, newdata = nd, type = "response",
                              exclude = exclude, se.fit = isTRUE(se))
    out <- data.frame(
      tone         = tone_i,
      duration     = grid$duration,
      time         = grid$time,
      f0_predicted = as.numeric(if (isTRUE(se)) preds$fit else preds),
      stringsAsFactors = FALSE
    )
    if (isTRUE(se)) out$se <- as.numeric(preds$se.fit)
    out
  })
  gamm_axis_attrs(do.call(rbind, rows), gamm_obj)
}


#' Pairwise differences between the predicted tone contours of a GAMM
#'
#' @description
#' For each pair of tones, the difference between their population-level
#' contours from a [fit_gamm()] fit, along the time axis, with a pointwise
#' 95% confidence interval. Where the interval excludes 0, the two tones
#' differ there.
#'
#' @details
#' The difference of tones A and B at each time point is \eqn{(X_B - X_A)
#' \beta}, where \eqn{X_A} and \eqn{X_B} are the rows of the model's linear
#' predictor matrix for the two curves of [predict_gamm()] and \eqn{\beta}
#' the coefficients. Its standard error is the square root of the diagonal
#' of \eqn{(X_B - X_A) V_p (X_B - X_A)^T}, with \eqn{V_p} the model's
#' Bayesian covariance matrix (`model$Vp`). This is what
#' `itsadug::get_difference()` and `itsadug::plot_diff()` compute, with
#' `rm.ranef = TRUE`. The settings are those of [predict_gamm()]: random
#' effects are left out, and with `duration_by_tone = TRUE` each tone is at
#' its own median token duration, so a difference includes the effect of
#' their typical durations. The differences are therefore those of the
#' curves [predict_gamm()] draws.
#'
#' The interval is pointwise. Each time point is tested on its own, so over
#' many time points and pairs, some stretches will exclude 0 by chance.
#'
#' @param gamm_obj An object of class `"shinytone_gamm"` from [fit_gamm()].
#' @param pairs The pairs of tones, each as `c(A, B)` for B minus A: a list
#'   of such vectors, one such vector, or a two-column matrix or data frame
#'   with A in the first column. `NULL` (default) gives every pair, with A
#'   before B in the fit's tone level order.
#' @param against One tone, or `NULL` (default). With a tone, each other
#'   tone minus that tone. Give `pairs` or `against`, not both.
#' @param n Number of time points across the time axis. Default `200`.
#'
#' @return A data frame with columns `pair` (a factor that names the pair
#'   as B, a minus sign (U+2212) and A, with its levels in the order of
#'   the pairs), `tone_a`, `tone_b`, `time`,
#'   `diff` (B minus A, on the scale of the f0 column), `se`, `lower` and
#'   `upper` (`diff` minus and plus 1.96 `se`) and `excludes_zero` (`TRUE`
#'   where the interval excludes 0). It carries the fit's `time_axis` and
#'   `n_segments` as attributes, and with `duration_by_tone = TRUE` also
#'   `duration_at`, the duration each tone is at.
#'
#' @seealso [fit_gamm()], [predict_gamm()], [predict_gamm_duration()].
#'
#' @examples
#' \dontrun{
#' fit <- fit_gamm(dat, f0 = "f0_st", time = "time", token = "token",
#'                 tone = "tone", speaker = "speaker", item = "item",
#'                 smooth_type = "difference", random_smooth = "ref_diff")
#' d <- gamm_tone_differences(fit)                 # every pair
#' d <- gamm_tone_differences(fit, against = "T1") # each tone minus T1
#' library(ggplot2)
#' ggplot(d, aes(time, diff)) +
#'   geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.25) +
#'   geom_line() +
#'   geom_hline(yintercept = 0, linetype = "dashed") +
#'   facet_wrap(~ pair)
#' }
#' @export
gamm_tone_differences <- function(gamm_obj, pairs = NULL, against = NULL, n = 200) {
  if (!inherits(gamm_obj, "shinytone_gamm")) {
    stop("`gamm_obj` must be a shinytone_gamm object from fit_gamm().",
         call. = FALSE)
  }
  if (!is.null(pairs) && !is.null(against)) {
    stop("Give `pairs` or `against`, not both.", call. = FALSE)
  }
  model       <- gamm_obj$model
  dat         <- gamm_fit_rows(gamm_obj)
  tone_levels <- levels(droplevels(dat$.tone))
  if (length(tone_levels) < 2) {
    stop("The model has one tone, so there is no pair to compare.", call. = FALSE)
  }
  tone_list <- paste(tone_levels, collapse = ", ")

  if (!is.null(against)) {
    against <- as.character(against)
    if (length(against) != 1 || !against %in% tone_levels) {
      stop("`against` must be one of the model's tones: ", tone_list, ".", call. = FALSE)
    }
    pairs <- lapply(setdiff(tone_levels, against), function(b) c(against, b))
  } else if (is.null(pairs)) {
    pairs <- utils::combn(tone_levels, 2, simplify = FALSE)
  } else {
    if (is.data.frame(pairs) || is.matrix(pairs)) {
      pm <- as.matrix(pairs)
      if (ncol(pm) != 2) stop("`pairs` as a table needs two columns.", call. = FALSE)
      pairs <- lapply(seq_len(nrow(pm)), function(i) as.character(pm[i, ]))
    } else if (is.atomic(pairs)) {
      pairs <- list(pairs)
    }
    pairs <- lapply(pairs, as.character)
    ok <- vapply(pairs, function(p) length(p) == 2 && all(p %in% tone_levels) &&
                   p[1] != p[2], logical(1))
    if (!length(pairs) || !all(ok)) {
      stop("Each pair must be two different tones of the model, c(A, B) for ",
           "B minus A. The tones are ", tone_list, ".", call. = FALSE)
    }
  }

  # The curves of predict_gamm(): the same grid, durations and terms left out
  time_seq <- gamm_time_grid(gamm_obj, n)
  dur_at   <- gamm_curve_durations(gamm_obj, dat)
  exclude  <- gamm_exclude_terms(gamm_obj)
  used     <- unique(unlist(pairs))
  X <- lapply(stats::setNames(used, used), function(tone_i) {
    nd <- gamm_newdata(gamm_obj, tone_i, time_seq,
                       duration = if (!is.null(dur_at)) dur_at[[tone_i]], dat = dat)
    stats::predict(model, newdata = nd, type = "lpmatrix", exclude = exclude)
  })
  beta <- stats::coef(model)
  Vp   <- model$Vp

  rows <- lapply(pairs, function(p) {
    D  <- X[[p[2]]] - X[[p[1]]]
    # Only the columns where the two curves differ add to the variance
    nz <- which(colSums(D != 0) > 0)
    se <- if (length(nz)) {
      Dn <- D[, nz, drop = FALSE]
      sqrt(pmax(rowSums((Dn %*% Vp[nz, nz, drop = FALSE]) * Dn), 0))
    } else rep(0, nrow(D))
    data.frame(pair   = paste(p[2], "\u2212", p[1]),
               tone_a = p[1],
               tone_b = p[2],
               time   = time_seq,
               diff   = as.numeric(D %*% beta),
               se     = as.numeric(se),
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  out$pair  <- factor(out$pair, levels = unique(out$pair))
  out$lower <- out$diff - 1.96 * out$se
  out$upper <- out$diff + 1.96 * out$se
  out$excludes_zero <- out$lower > 0 | out$upper < 0
  rownames(out) <- NULL
  out <- gamm_axis_attrs(out, gamm_obj)
  if (isTRUE(gamm_obj$duration_by_tone)) attr(out, "duration_at") <- dur_at
  out
}


# Per-token residual autocorrelation, the way dynamic-speech GAMM workflows
# want it (cf. itsadug::acf_resid). Plain stats::acf() on the fitted residuals
# would treat the whole dataset as one series and let every token boundary
# contaminate the low lags, badly so for short tokens. Instead we split the
# residuals by token and pool the within-token lag products, so only genuinely
# adjacent frames contribute. When the model was fit with an AR1 correction we
# first whiten the residuals (e_i - rho * e_{i-1}), so the plot shows whether
# the AR1 term actually removed the autocorrelation. The whitening restarts
# where bam() restarted it: at each TRUE in `starts` (the model's AR.start,
# one per residual) and at the first residual. Without `starts` it restarts at
# each token. Internal helper for diagnose_gamm().
grouped_acf <- function(res, tok, rho = NULL, max_lag = 40, starts = NULL) {
  whiten <- function(e) {
    if (length(e) < 2) e else c(e[1], e[-1] - rho * e[-length(e)])
  }
  whitened <- !is.null(rho) && is.finite(rho)
  if (whitened && !is.null(starts)) {
    # Runs between starts are contiguous, so unlist() keeps the row order.
    run <- cumsum((starts %in% TRUE) | seq_along(res) == 1L)
    res <- unlist(lapply(split(res, run), whiten), use.names = FALSE)
  }
  groups <- split(res, tok)
  if (whitened && is.null(starts)) groups <- lapply(groups, whiten)
  res2 <- unlist(groups, use.names = FALSE)
  gm   <- mean(res2)
  den  <- sum((res2 - gm)^2)
  lens <- vapply(groups, length, integer(1))
  max_lag <- max(1L, min(as.integer(max_lag), max(lens) - 1L))

  acf_vals <- numeric(max_lag + 1L)
  acf_vals[1] <- 1  # lag 0
  for (L in seq_len(max_lag)) {
    num <- 0
    for (e in groups) {
      n <- length(e)
      if (n > L) num <- num + sum((e[seq_len(n - L)] - gm) * (e[(1 + L):n] - gm))
    }
    acf_vals[L + 1L] <- if (den > 0) num / den else NA_real_
  }
  data.frame(lag = 0:max_lag, acf = acf_vals)
}


# Back-map the internal dotted term names (.time_norm, .tone_ord, .speaker, ...)
# used inside the fitted model onto the user's original column names, so
# diagnostic tables read in the same vocabulary as the rest of the app.
# One pass: each internal name is found once and swapped for its column
# name, and the column names put in are not searched again. So a column
# named lexical.tone or spk.item stays as it is. A compound name
# (.tone_ord, .item_tone) is tried before its prefix (.tone, .item),
# and a name counts only where a term starts it: at the start, or after
# "(", ",", ":" or a space. Internal helper for diagnose_gamm(); the GAMM
# tab has the same rename for its summary tables.
backmap_gamm_terms <- function(x, col_names) {
  tone    <- col_names$tone
  speaker <- col_names$speaker
  item    <- col_names$item
  map <- c(time_norm    = col_names$time,
           tone_ord     = if (!is.null(tone)) paste0(tone, ".ord"),
           speaker_tone = if (!is.null(speaker) && !is.null(tone)) paste0(speaker, ".", tone),
           item_tone    = if (!is.null(item) && !is.null(tone)) paste0(item, ".", tone),
           tone         = tone,
           speaker      = speaker,
           item         = item,
           duration     = col_names$duration)
  x <- as.character(x)
  ok <- !is.na(x)
  if (!length(map) || !any(ok)) return(x)
  pat <- paste0("(?<=^|[:(, ])\\.(", paste(names(map), collapse = "|"), ")")
  # bam(discrete = TRUE) can name a ti() term with its duration margin
  # first. It is written with time first, as in the model formula.
  y <- gsub("ti(.duration,.time_norm)", "ti(.time_norm,.duration)", x[ok], fixed = TRUE)
  m <- gregexpr(pat, y, perl = TRUE)
  regmatches(y, m) <- lapply(regmatches(y, m), function(hit)
    unname(map[substring(hit, 2L)]))
  x[ok] <- y
  x
}


# The model matrix X of a fit, reduced to its upper triangular R (p x p, from
# X = QR), without ever holding X: 36,000 rows by 1,134 coefficients take
# 330 MB, and each step of a QR copies them. The rows are taken speaker by
# speaker. In a speaker's rows the columns of every other speaker's smooth
# are 0 and are left out, so each block gives a small R. Columns that only
# one block uses (a speaker's own smooths) are then finished with that block,
# and only the columns that blocks share are put together.
gamm_model_r <- function(model, max_rows = 5000) {
  mf   <- model$model
  n    <- nrow(mf)
  p    <- length(stats::coef(model))
  by   <- if (!is.null(mf$.speaker)) mf$.speaker else mf$.speaker_tone
  by   <- if (is.null(by)) rep(1L, n) else as.integer(by)
  part <- stats::ave(seq_len(n), by, FUN = function(i) ceiling(seq_along(i) / max_rows))
  blocks <- lapply(split(seq_len(n), list(by, part), drop = TRUE), function(rows) {
    X    <- stats::predict(model, newdata = mf[rows, , drop = FALSE],
                           type = "lpmatrix", newdata.guaranteed = TRUE)
    used <- which(colSums(X != 0) > 0)
    list(R = qr_upper(X[, used, drop = FALSE]), used = used)
  })
  once   <- tabulate(unlist(lapply(blocks, `[[`, "used")), p) == 1
  R      <- matrix(0, p, p)   # rows in any order until the last line
  filled <- 0
  shared <- matrix(0, 0, sum(!once))
  for (b in blocks) {
    own  <- once[b$used]
    r    <- qr_upper(cbind(b$R[, own, drop = FALSE], b$R[, !own, drop = FALSE]))
    top  <- min(sum(own), nrow(r))
    R[filled + seq_len(top), c(b$used[own], b$used[!own])] <- r[seq_len(top), ]
    filled <- filled + top
    rest <- matrix(0, nrow(r) - top, ncol(shared))
    rest[, match(b$used[!own], which(!once))] <-
      r[top + seq_len(nrow(rest)), sum(own) + seq_len(sum(!own)), drop = FALSE]
    shared <- rbind(shared, rest)
  }
  shared <- qr_upper(shared)
  R[filled + seq_len(nrow(shared)), !once] <- shared
  qr_upper(R)
}

# R of the QR decomposition, with the columns kept in their order
qr_upper <- function(x)
  if (nrow(x) && ncol(x)) qr.R(qr(x, tol = 0, LAPACK = FALSE)) else matrix(0, 0, ncol(x))

# The table of mgcv::concurvity(model, full = TRUE), from gamm_model_r().
# mgcv works on the whole model matrix, which took 2.3 GB for a fit with
# duration x tone on 36,000 rows. That shut the app down on a server with
# 1 GB. Each smooth's columns are split into the part that all other columns
# of the model reproduce (`shared`) and the rest (`own`). The columns before
# the smooth are triangular in R already, so only those from the smooth on
# need another QR.
#
# Columns that others reproduce are left out of each QR (`tol`), because a QR
# gives such a column a direction of its own that comes from rounding. With
# by-speaker and by-item smooths there are many. mgcv keeps them (tol = 0),
# so its values depend there on the order of the rows. A by-item smooth by
# tone also has columns that are all 0, for an item that never occurs with a
# tone. mgcv::concurvity() stops at those ("singular matrix").
gamm_concurvity <- function(model, tol = 1e-7) {
  R     <- gamm_model_r(model)
  p     <- ncol(R)
  size  <- colSums(R^2)
  q     <- qr(R, tol = tol, LAPACK = FALSE)
  kept  <- q$pivot[seq_len(q$rank)]   # in order: each is new to those before it
  R     <- qr.R(q)[seq_len(q$rank), order(q$pivot), drop = FALSE]
  first <- vapply(model$smooth, function(s) s$first.para, numeric(1))
  last  <- vapply(model$smooth, function(s) s$last.para, numeric(1))
  label <- vapply(model$smooth, function(s) s$label, character(1))
  if (min(first) > 1) {   # mgcv's "para" is the first column, the intercept
    first <- c(1, first)
    last  <- c(1, last)
    label <- c("para", label)
  }
  out <- vapply(seq_along(first), function(i) {
    cols   <- first[i]:last[i]
    after  <- seq_len(p - last[i]) + last[i]
    # The first `n` rows are what the columns before the smooth span
    n      <- sum(kept < first[i])
    below  <- R[n + seq_len(nrow(R) - n), , drop = FALSE]
    after  <- after[colSums(below[, after, drop = FALSE]^2) > tol^2 * size[after]]
    q      <- qr(below[, after, drop = FALSE], tol = tol, LAPACK = FALSE)
    rest   <- qr.qty(q, below[, cols, drop = FALSE])
    is_own <- seq_len(nrow(rest)) > q$rank
    shared <- rbind(R[seq_len(n), cols, drop = FALSE], rest[!is_own, , drop = FALSE])
    own    <- rest[is_own, , drop = FALSE]
    beta   <- stats::coef(model)[cols]
    # The largest share over all curves the smooth can draw, so over its
    # columns without the redundant ones
    total  <- qr(rbind(shared, own), tol = tol, LAPACK = FALSE)
    basis  <- seq_len(total$rank)
    c(worst    = svd(forwardsolve(t(qr.R(total)[basis, basis, drop = FALSE]),
                                  t(shared[, total$pivot[basis], drop = FALSE])))$d[1]^2,
      observed = sum((shared %*% beta)^2) / (sum((shared %*% beta)^2) + sum((own %*% beta)^2)),
      estimate = sum(shared^2) / (sum(shared^2) + sum(own^2)))
  }, numeric(3))
  colnames(out) <- label
  out
}

#' Diagnose a fitted GAMM
#'
#' @description
#' Extracts the standard model-checking diagnostics for a fitted
#' [fit_gamm()] object, packaged as plain numeric tables and data frames
#' so a caller (e.g. the Shiny app) can render them however it likes.
#' Mirrors what [mgcv::gam.check()] reports, but returns the pieces as
#' data rather than drawing base-graphics plots.
#'
#' @details
#' The returned diagnostics answer the three questions that decide
#' whether a GAMM fit can be trusted:
#'
#' * **Are the residuals well-behaved?** `resid_df` holds the deviance
#'   residuals, fitted values, and observed response, enough to draw a
#'   Q-Q plot, a residuals-vs-fitted plot, a residual histogram, and an
#'   observed-vs-fitted plot.
#' * **Is the basis dimension `k` large enough?** `k_check` is
#'   [mgcv::k.check()]'s table (k', edf, k-index, p-value) with the term
#'   names mapped back to the user's columns. A `k_flag` column marks the
#'   spline smooths where a low k-index together with a small p-value
#'   suggests that `k` may be too low. The p-value comes from random
#'   shuffles, so the flag can differ between runs, and the check can miss a
#'   `k` that is too low. The better test is to refit with a larger `k` and
#'   see whether the curves change. Random-effect terms (by-speaker /
#'   by-item) are flagged `"na"` because the k-index is not a meaningful
#'   check for them.
#' * **Is there leftover temporal autocorrelation?** `acf` is the lag /
#'   autocorrelation of the residuals with the white-noise band in
#'   `acf_ci`. Autocorrelation decaying slowly across lags is the signal
#'   that an AR1 correction (`use_ar1 = TRUE` in [fit_gamm()]) is worth
#'   turning on.
#'
#' `concurvity` is the table of [mgcv::concurvity()] with `full = TRUE` (0-1,
#' higher means more confounding between smooths), when it can be computed.
#' It is worked out speaker by speaker, which takes far less memory on a
#' large fit. Where smooths overlap completely, as a fixed smooth and the
#' by-speaker ones do, \pkg{mgcv}'s values depend on the order of the rows.
#' These do not, and can differ from them: by up to 0.04 for the default
#' random smooths on three speakers of the sample data, and by more in small
#' data sets, with separate smooths or with duration terms. When a speaker or
#' an item never occurs with a tone that its smooths go by, \pkg{mgcv} stops,
#' and this table is still given.
#'
#' The ACF is computed **per token** (the residuals are split by token and
#' the within-token lag products are pooled, in the spirit of
#' [itsadug::acf_resid()]) so that token boundaries do not contaminate the
#' low lags, which matters because f0 tokens are short. When the fit used
#' an AR1 correction the residuals are first whitened
#' (`e_i - rho * e_{i-1}`). The whitening restarts at each `AR.start` in
#' the model, as [mgcv::bam()] does, and [fit_gamm()] puts one on each
#' token's first fitted row. So the ACF then shows whether the AR1 term
#' actually removed the autocorrelation rather than the pre-correction
#' picture. `acf_grouped` / `acf_whitened` record
#' which path was taken (a plain concatenated ACF is used only as a
#' fallback if residuals cannot be aligned to tokens).
#'
#' @param gamm_obj An object of class `"shinytone_gamm"` from
#'   [fit_gamm()].
#'
#' @return An S3 object of class `"shinytone_gamm_diag"`, a list with:
#' * `resid_df`: data frame with `residual` (deviance), `fitted`, and
#'   `observed`.
#' * `k_check`: data frame version of [mgcv::k.check()] with a `Smooth`
#'   column and a `k_flag` column (`"ok"`, `"low"`, or `"na"`), or `NULL`
#'   if it could not be computed.
#' * `concurvity`: data frame of the [mgcv::concurvity()] measures, or
#'   `NULL`.
#' * `acf`: data frame with `lag` and `acf` (per token; AR1-whitened when
#'   the fit used an AR1 correction).
#' * `acf_ci`: half-width of the white-noise confidence band.
#' * `acf_grouped`, `acf_whitened`: logicals recording whether the ACF was
#'   computed per token and whether it was AR1-whitened.
#' * `n`: number of residuals.
#' * `rho`, `use_ar1`: AR1 information carried over from the fit.
#' * `family`: the model's error family.
#'
#' @seealso [fit_gamm()] for the model fit, [mgcv::gam.check()] and
#'   [mgcv::k.check()] for the underlying diagnostics.
#'
#' @references
#' Wood, S. N. (2017). \emph{Generalized Additive Models: An Introduction
#' with R} (2nd ed.). Chapman and Hall/CRC.
#'
#' @examples
#' \dontrun{
#' data(sample_f0)
#' normed <- normalise_f0(sample_f0, f0 = "f0_Hz",
#'                        speaker = "speaker", tone = "tone")
#' gamm <- fit_gamm(normed, f0 = "f0_st", time = "time", token = "token",
#'                  tone = "tone", speaker = "speaker", item = "char")
#' diag <- diagnose_gamm(gamm)
#' head(diag$k_check)
#' }
#' @export
#' @importFrom stats residuals fitted acf
diagnose_gamm <- function(gamm_obj) {
  if (!inherits(gamm_obj, "shinytone_gamm")) {
    stop("`gamm_obj` must be a shinytone_gamm object from fit_gamm().",
         call. = FALSE)
  }
  if (!requireNamespace("mgcv", quietly = TRUE)) {
    stop("mgcv is required for GAMM diagnostics. Install with install.packages('mgcv').",
         call. = FALSE)
  }

  model     <- gamm_obj$model
  col_names <- gamm_obj$col_names

  # --- Residuals / fitted (the four gam.check panels) ----------------------
  res_dev  <- as.numeric(stats::residuals(model, type = "deviance"))
  res_resp <- as.numeric(stats::residuals(model, type = "response"))
  fit_vals <- as.numeric(stats::fitted(model))
  observed <- fit_vals + res_resp
  resid_df <- data.frame(
    residual = res_dev,
    fitted   = fit_vals,
    observed = observed,
    stringsAsFactors = FALSE
  )

  # --- Basis-dimension (k) check -------------------------------------------
  # k.check re-simulates, so guard it; some model structures can trip it up.
  k_check <- tryCatch({
    kc <- mgcv::k.check(model)
    if (is.null(kc) || nrow(kc) == 0) {
      NULL
    } else {
      orig  <- rownames(kc)
      kidx  <- suppressWarnings(as.numeric(kc[, "k-index"]))
      pval  <- suppressWarnings(as.numeric(kc[, "p-value"]))
      # A term is a spline smooth (where the k-index diagnostic is meaningful)
      # when it is a smooth of the time axis or duration and NOT a grouped
      # factor smooth "s(x,group)" random effect (those carry a comma). A
      # ti(time, duration) interaction carries a comma too, but is a spline.
      is_spline <- (!grepl(",", orig, fixed = TRUE) | startsWith(orig, "ti(")) &
                   grepl("\\.time_norm|\\.duration", orig)
      k_flag <- ifelse(
        !is_spline, "na",
        ifelse(!is.na(kidx) & kidx < 1 & !is.na(pval) & pval < 0.05,
               "low", "ok"))
      df <- data.frame(Smooth = backmap_gamm_terms(orig, col_names),
                       stringsAsFactors = FALSE)
      df <- cbind(df, as.data.frame(kc, check.names = FALSE))
      df$k_flag <- k_flag
      rownames(df) <- NULL
      df
    }
  }, error = function(e) NULL)

  # --- Concurvity (confounding between smooths) ----------------------------
  concurvity <- tryCatch({
    cc <- gamm_concurvity(model)
    df <- data.frame(Measure = rownames(cc),
                     as.data.frame(cc, check.names = FALSE),
                     check.names = FALSE, stringsAsFactors = FALSE)
    names(df)[-1] <- backmap_gamm_terms(names(df)[-1], col_names)
    rownames(df) <- NULL
    df
  }, error = function(e) NULL)

  # --- Residual autocorrelation --------------------------------------------
  # Prefer a per-token ACF (see grouped_acf) so token boundaries do not
  # contaminate the lags, and whiten by the AR1 rho when one was used so the
  # panel can actually show whether the correction worked. Fall back to a plain
  # ACF only if the residuals cannot be aligned to their tokens.
  n_resid <- length(res_dev)
  dat     <- gamm_obj$data_for_predict
  tok     <- if (!is.null(dat) && ".token" %in% names(dat))
               as.character(dat$.token) else NULL
  if (!is.null(tok) && !is.null(model$na.action)) {
    tok <- tok[-as.integer(model$na.action)]
  }
  whiten_rho <- if (!is.null(gamm_obj$rho) && is.finite(gamm_obj$rho))
                  gamm_obj$rho else NULL
  # Whiten along the same series bam() did: it restarts at each AR start in
  # the model frame, which fit_gamm() puts on each token's first fitted row.
  ar_start <- if (!is.null(whiten_rho)) model$model[["(AR.start)"]]
  if (length(ar_start) != n_resid) ar_start <- NULL

  if (!is.null(tok) && length(tok) == n_resid && !anyNA(res_dev)) {
    acf_df       <- grouped_acf(res_dev, tok, rho = whiten_rho,
                                starts = ar_start)
    acf_grouped  <- TRUE
    acf_whitened <- !is.null(whiten_rho)
  } else {
    acf_obj      <- stats::acf(res_dev, plot = FALSE, na.action = stats::na.pass)
    acf_df       <- data.frame(lag = as.numeric(acf_obj$lag),
                               acf = as.numeric(acf_obj$acf))
    acf_grouped  <- FALSE
    acf_whitened <- FALSE
  }
  acf_ci <- if (n_resid > 0) 1.96 / sqrt(n_resid) else NA_real_

  structure(
    list(
      resid_df     = resid_df,
      k_check      = k_check,
      concurvity   = concurvity,
      acf          = acf_df,
      acf_ci       = acf_ci,
      acf_grouped  = acf_grouped,
      acf_whitened = acf_whitened,
      n            = n_resid,
      rho          = gamm_obj$rho,
      use_ar1      = !is.null(gamm_obj$rho),
      family       = tryCatch(model$family$family, error = function(e) NA_character_),
      col_names    = col_names
    ),
    class = "shinytone_gamm_diag"
  )
}


#' Compare GAMM fits by AIC
#'
#' @description
#' Puts the AIC of two or more [fit_gamm()] models side by side, all with
#' the same AR1 value. It can help to judge, for instance, whether the data
#' support by-item smooths, or terms that let duration change each tone's
#' contour. Read the result with the caution in Details.
#'
#' @details
#' AIC values can be compared only when the models are fitted to the same f0
#' values in the same rows and tokens, so anything else is an error.
#'
#' The AR1 value (`rho`) has to be the same too. [fit_gamm()] estimates it
#' for each model from that model's residuals, and a small difference in
#' `rho` can change AIC more than a term in the model does. Here every model
#' is taken at one `rho`, by default that of the first. A model fitted with
#' another value is fitted again with this one, which takes about as long as
#' a fit without an AR1 correction.
#'
#' AIC is that of [mgcv::bam()]: the likelihood includes the AR1 part, and
#' the degrees of freedom are the effective ones, corrected for the
#' uncertainty in the smoothing parameters (Wood et al. 2016). There are no
#' p-values. A test of two models with different fixed effects needs fits by
#' maximum likelihood, which `bam(discrete = TRUE)` does not give.
#'
#' ## Reading the difference
#'
#' A lower AIC is better, but here AIC can favour the larger model when there
#' is no effect. The models have no term for single tokens, so differences
#' between tokens can pass for effects of their item or their duration.
#'
#' This was checked on [sample_f0], with the models of the example below. The
#' item labels (`ipa`) were shuffled among the tokens of each speaker and
#' tone, six times, so that no effect of item was left. By-item smooths still
#' had the lower AIC, by 5 to 109 points. With the durations of the f0
#' contours shuffled in the same way, `duration_by_tone = TRUE` had the lower
#' AIC by 92 to 266 points. With the real labels and durations, the
#' differences were 7,287 and 738. The same check on your own data shows how
#' large a difference has to be.
#'
#' A lower AIC for by-item smooths does not have to come from contour shape.
#' The smooths by tone also let an item's overall f0 differ between tones.
#'
#' AIC is a guide. The random effects should also follow from the design of
#' the study.
#'
#' @param ... Two or more objects of class `"shinytone_gamm"` from
#'   [fit_gamm()], or one list of them. Names, if given, label the rows. One
#'   object gives its AIC at `rho`.
#' @param rho The AR1 value for all models, between -1 and 1, where 0 is no
#'   AR1 correction. The default, `NULL`, takes the first model's (0 when it
#'   has none).
#'
#' @return A data frame with one row per model, in the order given, and the
#'   columns
#' * `model`: the name given, or `Model 1`, `Model 2`, and so on.
#' * `formula`: the model formula with the user's column names.
#' * `df`: effective degrees of freedom, as AIC counts them.
#' * `AIC`: the AIC at the shared `rho`.
#' * `delta_AIC`: the difference from the lowest AIC, which has 0.
#'
#' The shared `rho` is in its `rho` attribute.
#'
#' @seealso [fit_gamm()] for the fits, [diagnose_gamm()] to check each.
#'
#' @references
#' Wood, S. N., Pya, N., & Säfken, B. (2016). Smoothing parameter and model
#' selection for general smooth models. \emph{Journal of the American
#' Statistical Association}, 111(516), 1548–1563.
#' \doi{10.1080/01621459.2016.1180986}
#'
#' @examples
#' \dontrun{
#' data(sample_f0)
#' normed <- normalise_f0(sample_f0, f0 = "f0_Hz",
#'                        speaker = "speaker", tone = "tone")
#' fit <- function(...) fit_gamm(normed, f0 = "f0_st", time = "time",
#'                               token = "token", tone = "tone",
#'                               speaker = "speaker", item = "ipa",
#'                               smooth_type = "difference",
#'                               random_smooth = "ref_diff",
#'                               use_ar1 = TRUE, ...)
#' compare_gamm("item intercept" = fit(),
#'              "item smooths"   = fit(random_smooth_item = "ref_diff"))
#' }
#' @export
compare_gamm <- function(..., rho = NULL) {
  fits <- list(...)
  is_fit <- function(x) inherits(x, "shinytone_gamm")
  if (length(fits) == 1 && !is_fit(fits[[1]]) && is.list(fits[[1]])) fits <- fits[[1]]
  if (!length(fits) || !all(vapply(fits, is_fit, logical(1)))) {
    stop("Pass shinytone_gamm objects from fit_gamm().", call. = FALSE)
  }
  labels <- names(fits)
  if (is.null(labels)) labels <- rep("", length(fits))
  blank  <- is.na(labels) | !nzchar(labels)
  labels[blank] <- paste("Model", seq_along(fits))[blank]

  own_rho <- function(fit) if (is.null(fit$rho)) 0 else as.numeric(fit$rho)
  if (is.null(rho)) rho <- own_rho(fits[[1]])
  if (!is.numeric(rho) || length(rho) != 1 || !is.finite(rho) || abs(rho) >= 1) {
    stop("`rho` must be one number between -1 and 1.", call. = FALSE)
  }

  # A fit saved before fit_gamm() kept the key has it worked out here
  keys  <- vapply(fits, function(fit)
    if (is.null(fit$data_key)) gamm_data_key(gamm_fit_rows(fit)) else fit$data_key,
    character(1))
  other <- labels[keys != keys[[1]]]
  if (length(other)) {
    stop("AIC can compare only models fitted to the same f0 values in the same rows and tokens. ",
         "Not the same as in ", labels[1], ": ", paste(other, collapse = ", "), ".",
         call. = FALSE)
  }

  # One refitted model in memory at a time
  rows <- lapply(fits, function(fit) {
    model <- if (abs(own_rho(fit) - rho) < 1e-10) fit$model else gamm_refit(fit, rho)
    data.frame(formula = fit$formula_str,
               df      = attr(stats::logLik(model), "df"),
               AIC     = stats::AIC(model),
               stringsAsFactors = FALSE)
  })
  out <- cbind(model = labels, do.call(rbind, rows))
  out$delta_AIC <- out$AIC - min(out$AIC)
  rownames(out) <- NULL
  attr(out, "rho") <- rho
  out
}


# The model of a fit_gamm() object again, with another AR1 value. The
# warning about repeated smooths is expected (see fit_gamm()) and dropped;
# any other is passed on. Internal helper for compare_gamm().
gamm_refit <- function(fit, rho) {
  dat <- fit$data_for_predict
  fo  <- stats::formula(fit$model)
  environment(fo) <- environment()   # where bam() looks up AR.start
  withCallingHandlers(
    mgcv::bam(fo, data = dat, rho = rho,
              AR.start = dat$.start_event, discrete = TRUE),
    warning = function(w) {
      if (grepl("repeated 1-d smooths of same variable", conditionMessage(w), fixed = TRUE))
        invokeRestart("muffleWarning")
    })
}
