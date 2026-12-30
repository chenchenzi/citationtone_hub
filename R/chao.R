# =============================================================================
# Chao tone numeral summarisation.
#
# Four exported functions:
#   * compute_mean_contour()  long-format f0 -> per-tone mean contour
#   * classify_contour()      Chao digit string -> shape name
#   * chao_to_letters()       Chao digit string -> IPA tone letters
#   * contour_to_chao()       per-tone contour -> Chao numerals (all 3 methods)
# =============================================================================


#' Compute the per-tone mean f0 contour from long-format data
#'
#' @description
#' Aggregates a long-format f0 dataset into a per-tone mean contour
#' suitable for plotting, comparison, or Chao numeral summarisation
#' via [contour_to_chao()]. The function is used internally by the
#' Summarise tab of the Shiny app when the user chooses the raw or
#' normalised dataset as the input.
#'
#' @details
#' Internally:
#'
#' 1. Within each token, rescale the time axis to `[0, 1]`, from the
#'    token's first f0 (0) to its last f0 (1), so tokens of different
#'    durations can be averaged on one grid and rows without f0 at a token's
#'    edges do not move it. A time column that is *already* normalised is
#'    detected with [time_already_normalised()] and used as it is (override
#'    with `time_normalised`), matching what [fit_gca()] and [fit_gamm()] do.
#'    A `<tier>_tseq` (syllables in sequence) or `<tier>_tbound` (in
#'    sequence, gap kept) is rescaled per token too, so with the same
#'    number of syllables the boundaries sit at 1/n, 2/n
#'    and so on. A token whose first or last syllable has no values on the
#'    axis is stretched: its other syllables fill 0 to 1. On a
#'    `<tier>_tseq` that is a syllable with f0 at fewer than two times; on a
#'    `<tier>_tbound`, one with no f0.
#' 2. Resample every token, by linear interpolation, at the same
#'    `n_points` equally spaced time points, so each token counts once at
#'    every point however many f0 samples it has. Rows without f0 are
#'    skipped: missing values, and 0 in a column in Hz (one that
#'    [hz_f0_columns()] finds). A token is left out at points beyond its
#'    first or last f0 value rather than extrapolated (on a rescaled axis
#'    every token reaches 0 and 1, so this applies to a column used as it
#'    is, such as `time_prop`); a point within a tenth of a grid step of
#'    that value takes it, so rounded times do not drop a measured end
#'    point. On a `<tier>_tseq` (syllables in sequence), one syllable's
#'    last f0 and the
#'    next one's first f0 share a time (on a `<tier>_tbound`, only rows
#'    exactly on a boundary can). The two are never averaged: at that
#'    time, and just after it, the next syllable's f0 is used, and just
#'    before it the earlier syllable's. The syllable is read from
#'    `<tier>_i` (or, on a `<tier>_tseq`, `<tier>_t01`), so the row order
#'    does not matter; without either column, give each token's rows in
#'    time order. Other rows of a
#'    token at the same time, such as two recordings that share a token
#'    name, are averaged, with a message. Tokens with f0 at fewer than two
#'    time points are dropped, with a message. Rows with no token ID (`NA`),
#'    as outside the tier on `<tier>_position`, are left out. A message
#'    gives the number of those that have both f0 and a time.
#' 3. At each time point, take the mean of `f0` across the tokens of each
#'    tone. A token's tone is the most frequent non-empty value of `tone`
#'    on its rows with f0 (a tie goes to the value that comes first in
#'    time), so a tone column that changes within a token, such as one read
#'    from a TextGrid tier, gives one tone per token whatever the row order.
#' 4. Return the long-format mean contour with columns `tone`, `time`,
#'    `f0_predicted` (the column name `f0_predicted` matches the
#'    convention used by [predict_gca()] and [predict_gamm()] so the
#'    same downstream tools can consume either model predictions or
#'    raw mean contours). Tones are in the order of the levels of a factor
#'    `tone` column. Otherwise they are in the order [sort_tones()] gives,
#'    as in [fit_gca()] and [fit_gamm()]: traditional Chinese tone names
#'    first, in their traditional order, then the other labels in natural
#'    order (`T2` before `T10`, `35` before `214`).
#'
#' @param data A long-format data frame with one row per f0 sample.
#' @param token,f0,time,tone Column names.
#' @param n_points Number of equally spaced time points across `[0, 1]`
#'   at which every token is resampled. Default 21, one point every 5%, as
#'   in [resample_f0_equal()] and [cluster_features()]. Measured points
#'   that fall on this grid, such as 11 or 21 equally spaced points per
#'   token, keep their values on `time_prop`, or on a time column rescaled
#'   here when each token's first and last points have f0. When a token's
#'   first or last point has no f0, the rescale from its first f0 to its
#'   last stretches it by at least `(N - 1) / (N - 2)` (see
#'   [screen_f0_rows()]), whether or not that row is removed, so its points
#'   fall between the grid points and are interpolated. For denser data,
#'   raise `n_points`.
#' @param time_normalised One of `"auto"` (default: detect an
#'   already-normalised `[0, 1]` time column and use it as-is), `"no"`
#'   (always rescale to `[0, 1]` within each token), or `"yes"` (declare
#'   the column already normalised). See [resolve_time_norm()].
#' @param n_bins Deprecated; use `n_points`. Samples used to be assigned
#'   to `n_bins` time bins; a value given here is used as `n_points`, with
#'   a warning.
#'
#' @return A data frame with columns `tone`, `time`, `f0_predicted`,
#'   one row per (tone, time point). On a `<tier>_tseq` or `<tier>_tbound`,
#'   attribute `segment_bounds` is a named list with one numeric vector per
#'   tone. It gives where the tone's syllables meet on the 0-1 axis, and is
#'   empty for a tone of one syllable. A token's f0 spans the syllables
#'   from its first f0 to its last, and the token puts their boundaries on
#'   its own 0-1 axis. The tone takes their mean over its tokens whose f0
#'   starts in their first syllable, with the most common number of
#'   syllables among them. A tone has no entry when two or more such numbers
#'   are equally common, or when no token's f0 starts in its first syllable
#'   and some token spans more than one. A tone whose tokens are single
#'   syllables, such as the second syllables of words, has an empty entry.
#'   [contour_to_levels()] uses the boundaries for its turn margin, and
#'   reads a tone with no entry as one segment.
#'
#' @seealso [contour_to_chao()] for converting mean contours to Chao
#'   numerals. [predict_gca()] and [predict_gamm()] for model-based
#'   alternatives that produce the same column structure.
#'
#' @references
#' Xu, C., & Zhang, C. (2024). A cross-linguistic review of citation
#' tone production studies: Methodology and recommendations.
#' \emph{The Journal of the Acoustical Society of America}, 156(4),
#' 2538–2565. \doi{10.1121/10.0032356}
#'
#' @examples
#' data(sample_f0)
#' mc <- compute_mean_contour(sample_f0,
#'                            token = "token", f0 = "f0_Hz",
#'                            time  = "time",  tone = "tone")
#' head(mc)
#'
#' @export
#' @importFrom dplyr group_by mutate ungroup summarise arrange n
#' @importFrom rlang .data
compute_mean_contour <- function(data,
                                 token = "token",
                                 f0    = "f0",
                                 time  = "time",
                                 tone  = "tone",
                                 n_points = 21L,
                                 time_normalised = c("auto", "no", "yes"),
                                 n_bins = NULL) {
  time_normalised <- match.arg(time_normalised)
  required <- c(token, f0, time, tone)
  missing_cols <- setdiff(required, names(data))
  if (length(missing_cols) > 0) {
    stop("Column(s) not found in data: ",
         paste(missing_cols, collapse = ", "), call. = FALSE)
  }

  if (!is.null(n_bins)) {
    warning("`n_bins` is deprecated: use `n_points`. Tokens are now ",
            "resampled at equally spaced time points rather than binned.",
            call. = FALSE)
    if (missing(n_points)) n_points <- n_bins
  }

  # Same time handling as the model fits (see resolve_time_norm), so the
  # observed mean contours share the fitted models' time axis: a per-token
  # rescale from the first f0 to the last, unless the column is already
  # normalised to [0, 1].
  tn  <- resolve_time_norm(data, time, token, time_normalised, f0 = f0)$time_norm
  y   <- suppressWarnings(as.numeric(data[[f0]]))
  # Values are read by the axes' rule (0 Hz is no f0 in a column in Hz), so
  # a 0 inside a token is skipped rather than averaged as a pitch of 0.
  y[!f0_rows(data, f0)] <- NA_real_
  key <- token_group_key(data[[token]])
  seg <- stack_segments(data, time, token)
  # Rows with no token ID (NA), as outside the tier on <tier>_position, are
  # no token: left out, and not counted as a dropped token. Those with f0
  # and time are named in a message.
  no_id <- is.na(data[[token]])
  ok  <- is.finite(tn) & is.finite(y)
  if (any(ok & no_id)) {
    message("Left out ", sum(ok & no_id), " row(s) with f0 but no token ID.")
  }
  ok  <- ok & !no_id
  by_token <- split(which(ok), key[ok])
  usable   <- vapply(by_token, function(i) length(unique(tn[i])) >= 2, logical(1))
  n_drop   <- length(unique(key[!no_id])) - sum(usable)
  if (n_drop > 0) {
    message("Dropped ", n_drop, " token(s) with f0 at fewer than two time points.")
  }
  by_token <- by_token[usable]
  if (length(by_token) == 0) {
    stop("No token has f0 at two or more time points to average.", call. = FALSE)
  }
  use <- unlist(by_token, use.names = FALSE)
  note_averaged_ties(key[use], tn[use], y[use], seg[use], label = data[[token]][use])

  if (is.null(n_points)) n_points <- 21L
  n_points <- suppressWarnings(as.integer(n_points))
  if (length(n_points) != 1 || is.na(n_points) || n_points < 2) {
    stop("`n_points` must be a single number of at least 2.", call. = FALSE)
  }
  # Resample every token at the same time points, so each counts once at
  # every point however many f0 samples it has. Nothing is extrapolated past
  # a token's first or last f0 value, but a grid point within a tenth of a
  # step of it takes that value, so times rounded to the millisecond (or
  # floating-point error) do not drop a measured end point. Two syllables'
  # rows at the same time are never averaged (interp_no_blend() in
  # time_norm.R): on <tier>_tseq (or <tier>_tbound), with the syllables in
  # sequence, the next syllable's first f0 holds the boundary, read by
  # segment number, whatever the row order.
  grid <- seq(0, 1, length.out = n_points)
  tol  <- 0.1 / (n_points - 1)
  vals <- vapply(by_token, function(i) {
    v <- interp_no_blend(tn[i], y[i], xout = grid, rule = 2, seg = seg[i])
    v[grid < min(tn[i]) - tol | grid > max(tn[i]) + tol] <- NA
    v
  }, numeric(n_points))
  vals <- matrix(vals, nrow = n_points)   # time points x tokens
  # Each token's tone: the most frequent non-empty value on its rows with
  # f0, ties to the first in time, then in C-locale order. The rule of
  # fit_polynomial(), cluster_features() and the Inspect checks
  # (pick_token_values() in polynomial.R), so a tone column read from a
  # TextGrid tier, which can change within a token, gives the same tone
  # whatever the row order and whether or not rows without f0 are present.
  # pick_token_values() returns token k (by token_group_key()) in row k.
  tone_by_key <- pick_token_values(data, tone, token, use = is.finite(y),
                                   time = tn)[[tone]]
  tok_tone <- as.character(tone_by_key)[as.integer(names(by_token))]

  # Mean across each tone's tokens at every time point; points no token
  # covers are dropped. Tones in the order of a factor's levels; otherwise
  # in sort_tones() order, as the model fits (tone_factor()) and the app's
  # legends have them: traditional Chinese tone names first, then the rest
  # in natural order, so integer codes 1..12 and the same codes read as
  # text are both in the order 1, 2, ..., 12.
  tone_lv <- unique(tok_tone)
  tone_lv <- if (is.factor(data[[tone]]))
               union(intersect(levels(data[[tone]]), tone_lv), tone_lv)
             else sort_tones(tone_lv)
  out <- do.call(rbind, lapply(tone_lv, function(tv) {
    data.frame(tone = tv, time = grid,
               f0_predicted = rowMeans(vals[, tok_tone == tv, drop = FALSE],
                                       na.rm = TRUE),
               stringsAsFactors = FALSE)
  }))
  out <- out[is.finite(out$f0_predicted), , drop = FALSE]
  rownames(out) <- NULL
  # On a <tier>_tseq or <tier>_tbound: where each tone's syllables meet on
  # its 0-1 axis, for contour_to_levels()
  if (!is.null(seg)) {
    tv <- suppressWarnings(as_time_numeric(data[[time]], time))
    attr(out, "segment_bounds") <-
      mean_segment_bounds(tv, by_token, tok_tone, unique(out$tone))
  }
  out
}

# mean_segment_bounds(): for compute_mean_contour() on a <tier>_tseq or
# <tier>_tbound, where each tone's segments meet on the 0-1 axis of its mean
# contour. `tv` is the time column, `by_token` the rows of each token used
# and `tok_tone` its tone. Segments meet at whole numbers, so a token whose
# f0 runs from time lo to hi spans the segments from floor(lo) to
# ceiling(hi), with boundaries at the whole numbers between, which it puts
# on its own 0-1 axis, from its first f0 to its last. Only tokens whose f0
# starts in the first segment count, so that the segments are numbered from
# the word's first (a token with no f0 in it is stretched over the rest). A
# tone takes their mean over those tokens with their most common number of
# segments; with two such numbers, equally common, it is left out. A tone
# of one segment has none, and so has one whose tokens are all single
# segments, wherever they are (the second syllables of words, as tokens).
# With no token in the first segment and some over more than one, the tone
# is left out.
mean_segment_bounds <- function(tv, by_token, tok_tone, tones) {
  span <- vapply(by_token, function(i) {
    t <- tv[i]; t <- t[is.finite(t)]
    if (length(t)) c(min(t), max(t)) else c(NA_real_, NA_real_)
  }, numeric(2))
  first <- floor(span[1, ] + 1e-6)
  n_tok <- ceiling(span[2, ] - 1e-6) - first
  out <- list()
  for (tn in tones) {
    k <- which(!is.na(tok_tone) & tok_tone == tn & is.finite(n_tok) & n_tok >= 1 &
                 span[2, ] > span[1, ])
    if (!length(k)) next
    if (all(n_tok[k] == 1)) { out[[tn]] <- numeric(0); next }
    k <- k[first[k] == 0]
    if (!length(k)) next
    tab <- table(n_tok[k])
    top <- as.numeric(names(tab)[tab == max(tab)])
    if (length(top) != 1L) next
    k <- k[n_tok[k] == top]
    if (top == 1) { out[[tn]] <- numeric(0); next }
    pos <- vapply(k, function(j)
      pmin(pmax((first[j] + seq_len(top - 1) - span[1, j]) / (span[2, j] - span[1, j]), 0), 1),
      numeric(top - 1))
    out[[tn]] <- rowMeans(matrix(pos, nrow = top - 1))
  }
  out
}


#' Classify a Chao tone numeral string as a shape
#'
#' @description
#' Returns a short human-readable shape name (e.g., `"level"`,
#' `"rising"`, `"falling"`, `"dipping"`, `"peaking"`, or one of the
#' finer-grained `"low level"` / `"mid level"` / `"high level"` labels
#' for repeated-digit strings). Used by [contour_to_chao()] to add a
#' `shape` column to its output, but also exposed as a standalone
#' utility for classifying numerals from external sources.
#'
#' @details
#' Classification rules:
#'
#' * All digits identical: one of `"low level"`, `"mid-low level"`,
#'   `"mid level"`, `"mid-high level"`, `"high level"` according to
#'   the digit value.
#' * Three or more digits with an interior minimum below both
#'   endpoints: `"dipping"`.
#' * Three or more digits with an interior maximum above both
#'   endpoints: `"peaking"`.
#' * Otherwise, `"rising"` if the last digit is higher than the first,
#'   `"falling"` if lower, `"level"` if equal.
#'
#' @param chao_str A character string of Chao digits, e.g. `"55"`,
#'   `"214"`, `"35"`.
#'
#' @return A character string naming the shape.
#'
#' @seealso [contour_to_chao()] which calls this internally to populate
#'   the `shape` column.
#'
#' @references
#' Chao, Y. R. (1930). A system of tone-letters. \emph{Le Maître
#' Phonétique}, 30, 24–27.
#'
#' Xu, C., & Zhang, C. (2024). A cross-linguistic review of citation
#' tone production studies: Methodology and recommendations.
#' \emph{The Journal of the Acoustical Society of America}, 156(4),
#' 2538–2565. \doi{10.1121/10.0032356}
#'
#' @examples
#' classify_contour("55")    # "high level"
#' classify_contour("214")   # "dipping"
#' classify_contour("35")    # "rising"
#' classify_contour("51")    # "falling"
#'
#' @export
classify_contour <- function(chao_str) {
  digits <- as.integer(strsplit(as.character(chao_str), "")[[1]])
  n <- length(digits)
  if (n < 2) return("level")

  first <- digits[1]
  last  <- digits[n]

  if (all(digits == digits[1])) {
    level_names <- c("1" = "low level", "2" = "mid-low level",
                     "3" = "mid level", "4" = "mid-high level",
                     "5" = "high level")
    return(unname(level_names[as.character(digits[1])]))
  }

  if (n >= 3) {
    interior <- digits[2:(n - 1)]
    if (min(interior) < first && min(interior) < last) return("dipping")
    if (max(interior) > first && max(interior) > last) return("peaking")
  }

  if (last > first) return("rising")
  if (last < first) return("falling")
  "level"
}


#' Write Chao tone numerals as IPA tone letters
#'
#' @description
#' Converts Chao tone numerals to the IPA tone letters that Chao (1930)
#' designed them for, one letter per digit: 1 = ˩ (extra low),
#' 2 = ˨, 3 = ˧, 4 = ˦, 5 = ˥ (extra high). For example
#' `"35"` becomes ˧˥ and `"214"` becomes ˨˩˦.
#'
#' @details
#' Each digit becomes one letter, so a level tone keeps both of its digits:
#' `"55"` becomes ˥˥. Some descriptions write a level tone with a
#' single letter; `substr(x, 1, 1)` gives that form.
#'
#' Fonts with tone-letter support (Charis SIL, Doulos SIL, Gentium) join a
#' sequence of letters into a single contour line; other fonts show the
#' letters as separate bars. The characters are the same either way.
#'
#' @param x A character (or integer) vector of Chao numerals, e.g.
#'   `c("55", "35", "214", "51")`, such as the `refline` or `interval`
#'   column of [contour_to_chao()].
#'
#' @return A character vector the same length as `x`. Elements that are
#'   `NA`, or that contain anything other than the digits 1 to 5, become
#'   `NA` (the latter with a warning).
#'
#' @seealso [contour_to_chao()], whose numeral columns this converts, and
#'   [classify_contour()] for a shape name.
#'
#' @references
#' Chao, Y. R. (1930). A system of tone-letters. \emph{Le Maître
#' Phonétique}, 30, 24–27.
#'
#' @examples
#' chao_to_letters(c("55", "35", "214", "51"))
#'
#' @export
chao_to_letters <- function(x) {
  x <- as.character(x)
  bad <- !is.na(x) & !grepl("^[1-5]+$", x)
  if (any(bad)) {
    warning("Not a Chao numeral (digits 1 to 5 only): ",
            paste(unique(x[bad]), collapse = ", "), call. = FALSE)
    x[bad] <- NA_character_
  }
  chartr("12345", "\u02e9\u02e8\u02e7\u02e6\u02e5", x)
}


#' Convert per-tone contours to Chao tone numerals
#'
#' @description
#' Summarises per-tone contours as Chao tone numerals (Chao 1930): 5-level
#' digit strings like `"55"`, `"35"`, or `"214"` that describe each
#' contour by its endpoints and any interior turning point. Two
#' conversion methods are computed in one pass so the user can compare
#' them (Xu & Zhang 2024).
#'
#' @details
#' ## The two conversion methods
#'
#' Both use Fraction of Range (FOR) normalisation, which maps f0 onto a
#' bounded scale between `f0_min` and `f0_max`, the lowest and highest
#' points of `contour_data`. With mean contours from
#' [compute_mean_contour()], each of these points is itself an average
#' over tokens, not a single f0 measurement. The two methods differ in
#' how scaled values are mapped to Chao digits.
#'
#' * **Reference-line FOR on `[1, 5]`**:
#'   `f0' = (f0 - f0_min) / (f0_max - f0_min) * 4 + 1`, then rounded.
#'   Five reference lines at integer values; each sampled point snaps
#'   to the nearest integer.
#' * **Interval-based FOR on `(0, 5]`**:
#'   `f0' = (f0 - f0_min) / (f0_max - f0_min) * 5`, then ceilinged.
#'   Five equal-width intervals; each sampled point is assigned to its
#'   interval via `ceiling()`.
#'
#' ## Input scale
#'
#' Both methods are linear in the units of the input, so the input
#' sets the pitch scale of the numerals. Semitones and LZ from
#' [normalise_f0()] give a log-frequency scale, on which equal steps are
#' equal pitch ratios, as pitch is heard; Hz and z-scores give a scale
#' linear in Hz. Negative values, as in speaker-normalised f0, need no
#' special handling.
#'
#' f0 in Hz from several speakers should be normalised by speaker first,
#' for example to LZ, the log z-score of Zhu (1999): averaging Hz mixes
#' higher and lower voices, which shifts the mean contours. The app's Chao
#' tab converts raw f0 to LZ by speaker automatically.
#'
#' ## Turning-point detection
#'
#' For each tone, the function samples the contour either at its two
#' endpoints or at the two endpoints plus one interior turning point. The
#' turning point is the lowest point in the search window (by default from
#' 10% to 90% of the part read; see below) if
#' it lies below both endpoints (a *dip*), or the highest point if it lies
#' above both (a *peak*), whichever goes further, and it is sampled when it
#' goes more than `threshold` Chao units beyond the nearer endpoint.
#'
#' The search window leaves out `turn_margin` at each end of the part read,
#' by default 0.1 (10%), so that a bend right next to the onset or offset
#' does not become a middle digit. It can be set from 0 to 0.2. A wider
#' margin can miss real turns near the ends. On the sample data (LZ mean
#' contours), margins from 0 to 0.1 gave the same numerals, for all speakers
#' together and for each of the 13 speakers alone. All speakers together
#' gave the same numerals up to 0.2. For single speakers, wider margins
#' changed one tone (from 0.125) or two (at 0.2) of the 78, because a peak at
#' 85% to 90% fell outside the search. The limits of the window are rounded
#' to a grid of 200 points, so they can differ from the margin by up to one
#' grid step (1/199).
#'
#' Each scale then keeps the middle digit only if it differs from both
#' endpoint digits. A middle digit that repeats an endpoint digit merges
#' into it, since the turn is too shallow to show at five levels: `23`, not
#' `223` (which would read as a late rise). The turning point lies beyond
#' both endpoints, so its digit can only match an endpoint digit or go past
#' it. The two scales round differently, so a tone can get two digits on one
#' and three on the other.
#'
#' The default `threshold = 0.5` (half a Chao unit on the `[1, 5]`
#' scale) is a conservative choice. Lower thresholds sample more turning
#' points and so give more 3-digit numerals, useful for tonally rich
#' languages (a sampled turn too shallow to show is still left out). Any
#' value from 4
#' (the height of the scale) up means no turning point is sampled. The
#' `dip` and `peak` columns report how far each tone's turning point goes,
#' so a tone close to the threshold, whose digit count depends on it, can
#' be spotted.
#'
#' ## The part of the contour that is read
#'
#' By default the onset and offset digits are read at 0 and 1 on the time
#' axis, the two ends of each contour as extracted. These ends can carry
#' effects of neighbouring consonants and of voicing starting or stopping, so
#' some studies leave them out. There is no agreed amount.
#' `start_at` and `end_at` set where reading starts and stops: with 0.05 and
#' 0.95, the first and last 5% of each contour are left out. The f0 range,
#' the turning point (between 10% and 90% by default) and the timing (at 50%) are then
#' all taken from the part between them, as if it were the whole contour. A
#' value at `start_at` or `end_at` that falls between two time points is
#' interpolated.
#'
#' At most a quarter can be left out at each end, so the middle half is
#' always read. Leaving out too much can remove part of the tone
#' itself, such as the start of a fall. Choose the two values before looking
#' at the numerals, use the same ones for all tones, and report them.
#' Speaker normalisation and model fitting come before this step, so they
#' still use all of the f0.
#'
#' ## Timing of rises and falls
#'
#' The numerals give pitch levels, not when a contour moves: an early and a
#' late rise between the same levels get the same digits. So for a rise or
#' a fall the function also reports how much of the movement is done at the
#' middle of the contour. `move` is the change from onset to offset, and
#' `progress` is the share of it covered halfway between `start_at` and
#' `end_at`. By default this is 0.5 on the time axis, which on the axes of
#' [compute_mean_contour()], [normalise_time_token()] and
#' [normalise_time_landmarks()] is halfway between the first and last f0:
#' 0.5 for a movement spread evenly over the contour, 0 for a contour that
#' stays level until 50% and then moves, and 1 for one that has finished
#' moving by 50%.
#' `timing` names it, with cut-offs midway between these: `"early"` above
#' 0.75, `"late"` below 0.25 and `"mid"` in between. A contour that stays
#' level and then moves in a straight line is late once the level part lasts
#' more than a third of it. One that dips slightly before it rises is late
#' too, so check `dip`.
#'
#' Both are `NA` for a movement of less than half a Chao unit, too small to
#' time, and for a tone with a sampled turning point, which is not a simple
#' rise or fall. They describe the contour on normalised time, so they give
#' proportional, not absolute, timing, and tokens that differ in timing
#' average towards `"mid"`.
#'
#' ## Time axis
#'
#' Time must run from 0 at the onset to 1 at the offset, as in the output
#' of [compute_mean_contour()] and [predict_gca()]. Both put each token on
#' one 0-1 axis, from its first f0 to its last, so a token that spans
#' several syllables gets one numeral for the whole word. For one numeral
#' per syllable, make each syllable its own token, labelled by the word's
#' tone pattern and the syllable's place, on the within-syllable time
#' `<tier>_t01` from [normalise_time_landmarks()], which runs from each
#' syllable's first f0 to its last. Time outside `[0, 1]` is an error, and
#' so are [predict_gamm()] contours across several segments of a sequential
#' axis.
#' A contour that starts more than a quarter of the way into the part that is
#' read (after 0.25 by default), or ends before its last quarter (before 0.75
#' by default), gives a warning. An end digit that it does not reach is read
#' at its nearest measured point, but its turning point and timing at fixed
#' points of the part read. A contour misses 0 or 1 only on a
#' time column used as it is (see [resolve_time_norm()]): `time_prop` with
#' no f0 at an end point, a 0-1 column made by an older version, or a subset
#' taken after a column was made. It is held flat from its first or last
#' point, so its onset, offset and timing are extrapolated; `t_first` and
#' `t_last` show where it starts and stops.
#' Rows with no tone, time or f0 are left out. So is a tone with f0 at fewer
#' than two time points, with a warning, and it does not set the range.
#'
#' @param contour_data Per-tone contour data, typically from
#'   [compute_mean_contour()], [predict_gca()], or [predict_gamm()].
#'   Must contain `tone`, `time`, and `f0_predicted` columns (or rename
#'   via the `tone_col`, `time_col`, `f0_col` arguments).
#' @param tone_col,time_col,f0_col Column names within `contour_data`.
#' @param threshold Chao-units threshold for turning-point detection.
#'   Default `0.5`. See Details.
#' @param raw_data,raw_token,raw_f0,raw_tone Deprecated and ignored, with
#'   a warning. They supplied token-level data for a third, "robust"
#'   method, which has been removed: its range, one SD beyond the mean
#'   token extremes, squeezed averaged contours towards the middle digits
#'   and moved more with pitch-tracking errors than the range of the
#'   contours themselves.
#' @param shape_from Which numeral the `shape` name describes: `"interval"`
#'   (the default) or `"refline"`. The two can differ, so a tone can be
#'   `"rising"` by one and `"dipping"` by the other.
#' @param turn_margin The share of the part read (the whole contour unless
#'   `start_at` or `end_at` is set) left out of the turning-point search at
#'   each end, from 0 to 0.2. Default 0.1, a search from 10% to 90% of it.
#'   See Details.
#' @param start_at,end_at Where on the 0-1 time axis to start and stop
#'   reading each contour. The defaults, 0 and 1, read all of it. `start_at`
#'   can be 0 to 0.25 and `end_at` 0.75 to 1. See Details.
#'
#' @return A data frame with one row per tone, containing:
#' * `tone`: tone label. The rows are in the order of the levels of a
#'   factor tone column, or else in the order the tones first appear in
#'   `contour_data`, which for [compute_mean_contour()], [predict_gca()]
#'   and [predict_gamm()] is the order of [sort_tones()] (or of a factor's
#'   levels).
#' * `n_digits`, `n_digits_int`: number of digits (`2` or `3`) in the
#'   reference-line and interval-based numerals.
#' * `refline`: reference-line method numeral, e.g. `"55"`.
#' * `interval`: interval-based numeral, e.g. `"45"`.
#' * `shape`: shape name from [classify_contour()] applied to the numeral
#'   chosen in `shape_from`.
#' * `dip`, `peak`: how far the lowest (highest) point between `turn_margin`
#'   and `1 - turn_margin` of the part read lies below (above) both endpoints, in Chao units
#'   on the reference-line scale; zero or negative when the contour has no
#'   dip (peak). The larger of the two is sampled as a turning point when
#'   it exceeds `threshold`; it adds a middle digit where that digit shows
#'   the turn (see Details).
#' * `move`: the change from onset to offset, in Chao units on the
#'   reference-line scale (positive for a rise, negative for a fall).
#' * `progress`, `timing`: the share of `move` done halfway between
#'   `start_at` and `end_at` (0.5 by default), and its name, `"early"` (above 0.75), `"mid"` or `"late"` (below
#'   0.25). `NA` for a movement under half a unit or a sampled turning
#'   point (see Details).
#' * `t_first`, `t_last`: the first and last time at which the tone's
#'   contour has f0. When `t_first` is above 0 or `t_last` is below 1, the
#'   contour misses that end of the axis. Its onset or offset digit is then
#'   read from the nearest measured point, held flat, and so are `move`,
#'   `progress` and `timing`. With `start_at` and `end_at`, this applies when
#'   `t_first` is above `start_at` or `t_last` is below `end_at`.
#' * `sample_times`, `ref_continuous`, `int_continuous`: list columns of
#'   the per-sample numeric values underlying the digit strings, useful
#'   for plotting or further analysis. When a turning point is sampled
#'   these have three values even if a numeral keeps only two digits. The
#'   times are on the time axis of `contour_data`, so the first is
#'   `start_at` and the last `end_at`.
#'
#' Seven attributes are attached to the returned data frame: `f0_min` and
#' `f0_max`, the lowest and highest points of the contours between
#' `start_at` and `end_at`, which set the range, `threshold`, `shape_from`,
#' `start_at`, `end_at` and `turn_margin`.
#'
#' @seealso
#' * [compute_mean_contour()] for one common upstream step.
#' * [classify_contour()] for the shape classification helper.
#' * [predict_gca()] and [predict_gamm()] for model-based contour
#'   sources.
#'
#' @references
#' Chao, Y. R. (1930). A system of tone-letters. \emph{Le Maître
#' Phonétique}, 30, 24–27.
#'
#' Zhu, X. (1999). \emph{Shanghai Tonetics}. LINCOM Europa.
#'
#' Xu, C., & Zhang, C. (2024). A cross-linguistic review of citation
#' tone production studies: Methodology and recommendations.
#' \emph{The Journal of the Acoustical Society of America}, 156(4),
#' 2538–2565. \doi{10.1121/10.0032356}
#'
#' @examples
#' data(sample_f0)
#' # Normalise by speaker first (here LZ), so that higher and lower voices
#' # are averaged on a common scale.
#' lz <- normalise_f0(sample_f0, f0 = "f0_Hz", speaker = "speaker",
#'                    tone = "tone", method = "lz")
#' mc <- compute_mean_contour(lz, token = "token", f0 = "f0_lz",
#'                            time = "time", tone = "tone")
#' chao <- contour_to_chao(mc)
#' chao[, c("tone", "refline", "interval", "shape")]
#'
#' # Leave out the first and last 5% of each contour
#' chao_mid <- contour_to_chao(mc, start_at = 0.05, end_at = 0.95)
#' chao_mid[, c("tone", "refline", "interval", "shape")]
#'
#' # Semitones also give numerals on a log-frequency scale, but keep each
#' # speaker's own pitch range.
#' st <- normalise_f0(sample_f0, f0 = "f0_Hz", speaker = "speaker",
#'                    tone = "tone", method = "semitone")
#' mc_st <- compute_mean_contour(st, token = "token", f0 = "f0_st",
#'                               time = "time", tone = "tone")
#' chao_st <- contour_to_chao(mc_st)
#' chao_st[, c("tone", "refline", "interval", "shape")]
#'
#' @export
#' @importFrom dplyr filter group_by summarise
#' @importFrom rlang .data
#' @importFrom stats approxfun sd
contour_to_chao <- function(contour_data,
                            tone_col  = "tone",
                            time_col  = "time",
                            f0_col    = "f0_predicted",
                            threshold = 0.5,
                            raw_data  = NULL,
                            raw_token = "token",
                            raw_f0    = "f0",
                            raw_tone  = "tone",
                            shape_from = c("interval", "refline"),
                            start_at  = 0,
                            end_at    = 1,
                            turn_margin = 0.1) {

  shape_from <- match.arg(shape_from)
  required <- c(tone_col, time_col, f0_col)
  missing_cols <- setdiff(required, names(contour_data))
  if (length(missing_cols) > 0) {
    stop("Column(s) not found in contour_data: ",
         paste(missing_cols, collapse = ", "), call. = FALSE)
  }
  if (!is.numeric(threshold) || length(threshold) != 1 || is.na(threshold) ||
      threshold < 0) {
    stop("`threshold` must be a single number, 0 or more.", call. = FALSE)
  }
  one_in <- function(x, lo, hi)
    is.numeric(x) && length(x) == 1 && !is.na(x) && x >= lo && x <= hi
  if (!one_in(start_at, 0, 0.25) || !one_in(end_at, 0.75, 1)) {
    stop("`start_at` must be a single number from 0 to 0.25, and `end_at` one ",
         "from 0.75 to 1.", call. = FALSE)
  }
  if (!one_in(turn_margin, 0, 0.2)) {
    stop("`turn_margin` must be a single number from 0 to 0.2.", call. = FALSE)
  }
  # The grid points of the turning-point search: from turn_margin to
  # 1 - turn_margin, starting one grid step early (20:180 for 0.1, as before)
  search <- max(1, ceiling(turn_margin * 199 - 1e-9)):(floor((1 - turn_margin) * 199 + 1e-9) + 1)
  if (!is.null(raw_data) || !missing(raw_token) || !missing(raw_f0) ||
      !missing(raw_tone)) {
    warning("`raw_data`, `raw_token`, `raw_f0` and `raw_tone` are deprecated ",
            "and ignored: the robust method that used them has been removed.",
            call. = FALSE)
  }

  # Normalise input column names internally. A factor time column is read
  # by its labels, not its level codes.
  cd <- data.frame(
    tone         = as.character(contour_data[[tone_col]]),
    time         = as_time_numeric(contour_data[[time_col]], time_col),
    f0_predicted = as.numeric(contour_data[[f0_col]]),
    stringsAsFactors = FALSE
  )

  # --- Time axis -----------------------------------------------------------
  # Rows with no tone, time or f0 lie on no contour, so they set neither the
  # f0 range nor the time range. Time must then run from 0 at the onset to 1
  # at the offset, since the numerals are read at fixed points of that axis.
  # Tones in the order of a factor's levels, else as they first appear
  # (compute_mean_contour() and the predictions come in sort_tones() order).
  tone_levels <- unique(cd$tone[!is.na(cd$tone)])   # before rows are dropped
  if (is.factor(contour_data[[tone_col]]))
    tone_levels <- union(intersect(levels(contour_data[[tone_col]]), tone_levels),
                         tone_levels)
  cd <- cd[!is.na(cd$tone) & !is.na(cd$time) & is.finite(cd$f0_predicted), ,
           drop = FALSE]
  if (nrow(cd) == 0) {
    stop("No contour has f0 at a known time.", call. = FALSE)
  }
  if (any(cd$time < -1e-8 | cd$time > 1 + 1e-8)) {   # also -Inf and Inf
    rng   <- as.character(signif(range(cd$time), 8))
    n_seg <- attr(contour_data, "n_segments")
    if (identical(attr(contour_data, "time_axis"), "sequential") &&
        isTRUE(n_seg > 1)) {
      stop("These contours run across ", n_seg, " segments of a sequential ",
           "time axis (", rng[1], " to ", rng[2], "), but Chao numerals ",
           "describe one syllable's contour on a 0-1 axis. For one numeral per ",
           "syllable, model each syllable as its own token on its ",
           "within-syllable time (<tier>_t01), labelled by tone pattern and ",
           "place.", call. = FALSE)
    }
    stop("Column '", time_col, "' must hold normalised time, from 0 at the ",
         "onset to 1 at the offset, but it runs from ", rng[1], " to ", rng[2],
         ". Rescale it to [0, 1] within each token first, as ",
         "compute_mean_contour() does.", call. = FALSE)
  }

  # --- The part to read ------------------------------------------------------
  # Where each contour starts and stops, before anything is left out. Then keep
  # what lies from start_at to end_at, with the values there interpolated, and
  # put it on a 0-1 axis of its own, so that all below reads it as a whole
  # contour. A contour that starts later or stops earlier gets no value there.
  all_t <- cd[c("tone", "time")]
  whole <- start_at == 0 && end_at == 1
  if (!whole) {
    # A time that is start_at or end_at but for rounding is that time
    for (cut in c(start_at, end_at)) cd$time[abs(cd$time - cut) < 1e-8] <- cut
    cd <- do.call(rbind, lapply(split(cd, cd$tone), function(td) {
      if (length(unique(td$time)) < 2) return(td[0, , drop = FALSE])
      ends <- c(start_at, end_at)
      ends <- ends[ends >= min(td$time) & ends <= max(td$time)]
      add  <- stats::approx(td$time, td$f0_predicted, xout = ends, ties = mean)$y
      rbind(td[td$time > start_at & td$time < end_at, , drop = FALSE],
            data.frame(tone = rep(td$tone[1], length(ends)), time = ends,
                       f0_predicted = add, stringsAsFactors = FALSE))
    }))
    cd$time <- (cd$time - start_at) / (end_at - start_at)
  }

  # A tone with f0 at fewer than two time points gets no numeral, so it sets
  # no part of the range either.
  n_times <- vapply(split(cd$time, cd$tone), function(t) length(unique(t)), integer(1))
  few     <- tone_levels[!tone_levels %in% names(n_times)[n_times >= 2]]
  cd      <- cd[!cd$tone %in% few, , drop = FALSE]
  if (nrow(cd) == 0) {
    stop("No tone has f0 at two or more time points",
         if (!whole) paste0(" from ", start_at, " to ", end_at), ".", call. = FALSE)
  }

  # --- Reference-line + interval continuous scales ------------------------
  f0_min <- min(cd$f0_predicted, na.rm = TRUE)
  f0_max <- max(cd$f0_predicted, na.rm = TRUE)
  if (f0_max == f0_min) {
    cd$chao_ref <- 3      # [1, 5] midpoint
    cd$chao_int <- 2.5    # (0, 5] midpoint
  } else {
    cd$chao_ref <- (cd$f0_predicted - f0_min) / (f0_max - f0_min) * 4 + 1
    cd$chao_int <- (cd$f0_predicted - f0_min) / (f0_max - f0_min) * 5
  }

  # --- Per-tone numeral extraction ----------------------------------------
  rows  <- vector("list", length(tone_levels))
  short <- character(0)

  for (i in seq_along(tone_levels)) {
    tv <- tone_levels[i]
    if (tv %in% few) next
    td <- cd[cd$tone == tv, ]
    td <- td[order(td$time), ]
    # A contour that stops well short of either end is read where it starts
    # and stops (rule = 2), but its turning point and timing at fixed points.
    t_end  <- range(all_t$time[all_t$tone == tv])
    t_read <- td$time[c(1, nrow(td))]
    if (t_read[1] > 0.25 || t_read[2] < 0.75) {
      short <- c(short, paste0(tv, " (", signif(t_end[1], 3), " to ",
                               signif(t_end[2], 3), ")"))
    }

    interp_ref <- stats::approxfun(td$time, td$chao_ref, rule = 2)
    interp_int <- stats::approxfun(td$time, td$chao_int, rule = 2)

    onset_ref  <- interp_ref(0)
    offset_ref <- interp_ref(1)

    fine_time <- seq(0, 1, length.out = 200)
    fine_ref  <- interp_ref(fine_time)
    interior_min_idx <- search[which.min(fine_ref[search])]
    interior_max_idx <- search[which.max(fine_ref[search])]
    interior_min <- fine_ref[interior_min_idx]
    interior_max <- fine_ref[interior_max_idx]

    # How far the turning point lies beyond BOTH endpoints (Chao units).
    dip  <- min(onset_ref, offset_ref) - interior_min
    peak <- interior_max - max(onset_ref, offset_ref)
    # Sample the larger of the two turns when it exceeds the threshold, so a
    # lower threshold never swaps one turn for another (only adds one).
    use_dip <- dip >= peak
    turn    <- if (use_dip) dip else peak
    sample_times <- if (turn <= threshold) c(0, 1)
                    else if (use_dip) c(0, fine_time[interior_min_idx], 1)
                    else c(0, fine_time[interior_max_idx], 1)

    # Timing of a rise or fall: the share of the onset-to-offset movement
    # done at the middle of the contour (0.5 for an even movement). Not for
    # a movement under half a unit, too small to time, or a sampled turn.
    move     <- offset_ref - onset_ref
    progress <- if (abs(move) >= 0.5 && length(sample_times) == 2)
                  (interp_ref(0.5) - onset_ref) / move else NA_real_
    timing   <- if (is.na(progress)) NA_character_
                else if (progress > 0.75) "early"
                else if (progress < 0.25) "late"
                else "mid"
    ref_vals <- interp_ref(sample_times)
    int_vals <- interp_int(sample_times)
    ref_dig  <- pmax(1L, pmin(5L, round(ref_vals)))
    int_dig  <- pmax(1L, pmin(5L, ceiling(int_vals)))

    # Each scale keeps the middle digit only if it differs from both endpoint
    # digits; one that repeats an endpoint digit merges into it (223 -> 23,
    # 222 -> 22). The turn lies beyond both endpoints, so its digit can only
    # match an endpoint digit or go past it: "differs" means "lower than both"
    # for a dip and "higher than both" for a peak.
    if (length(sample_times) == 3) {
      shows <- function(d) d[2] != d[1] && d[2] != d[3]
      if (!shows(ref_dig)) ref_dig <- ref_dig[-2]
      if (!shows(int_dig)) int_dig <- int_dig[-2]
    }
    refline_str  <- paste0(ref_dig, collapse = "")
    interval_str <- paste0(int_dig, collapse = "")

    rows[[i]] <- data.frame(
      tone     = tv,
      n_digits = length(ref_dig),
      n_digits_int = length(int_dig),
      refline  = refline_str,
      interval = interval_str,
      shape    = classify_contour(if (shape_from == "interval") interval_str
                                  else refline_str),
      dip      = dip,
      peak     = peak,
      move     = move,
      progress = progress,
      timing   = timing,
      t_first  = t_end[1],
      t_last   = t_end[2],
      stringsAsFactors = FALSE
    )
    # List columns with the per-sample numeric values (for downstream plots).
    rows[[i]]$sample_times    <- I(list(if (whole) sample_times else
      start_at + sample_times * (end_at - start_at)))
    rows[[i]]$ref_continuous  <- I(list(ref_vals))
    rows[[i]]$int_continuous  <- I(list(int_vals))
  }

  if (length(few) > 0) {
    warning("Left out tone(s) with f0 at fewer than two time points",
            if (!whole) paste0(" from ", start_at, " to ", end_at), ": ",
            paste(few, collapse = ", "), ".", call. = FALSE)
  }
  if (length(short) > 0) {
    warning("Some contours stop short of ",
            if (whole) "the 0-1 time axis" else
              paste0("the part to read, ", start_at, " to ", end_at), ": ",
            paste(short, collapse = ", "), ". An end digit that a contour does ",
            "not reach is read at its nearest measured point, but the turning ",
            "point and timing are read at fixed points of the ",
            if (whole) "axis" else "part read", ". Check that time runs from 0 ",
            "at each token's first f0 to 1 at its last, as compute_mean_contour() ",
            "gives on the time column and normalise_time_token() gives in ",
            "token_t01.", call. = FALSE)
  }
  out <- do.call(rbind, rows[!vapply(rows, is.null, logical(1))])
  if (is.null(out)) {
    stop("No tone has f0 at two or more time points.", call. = FALSE)
  }
  rownames(out) <- NULL

  # Attach summary stats as attributes so callers (e.g. the Shiny UI)
  # can display them without recomputing.
  attr(out, "f0_min") <- f0_min
  attr(out, "f0_max") <- f0_max
  attr(out, "threshold") <- threshold
  attr(out, "shape_from") <- shape_from
  attr(out, "start_at") <- start_at
  attr(out, "end_at") <- end_at
  attr(out, "turn_margin") <- turn_margin
  out
}
