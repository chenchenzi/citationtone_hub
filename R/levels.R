# Whole-contour levels: the f0 shape of a word or phrase read as one contour.
#
#   * contour_to_levels()   per-tone contour -> levels at the onset, the
#                           turns and the offset, with their times

#' Read a whole contour as levels with their times
#'
#' Reads each tone's contour as one shape, as for a word or phrase whose
#' tones are not split by syllable. It gives the level at the onset, at
#' each turn and at the offset, on the same Chao scales as
#' [contour_to_chao()], with the time of each. A Chao numeral describes one
#' syllable's tone, so [contour_to_chao()] reads at most three points; this
#' reading has no such limit, up to `max_points`.
#'
#' The points are found by simplifying the contour on the reference-line
#' scale `[1, 5]`. The reading starts from the onset and the offset. It then
#' adds the point that lies farthest above or below the line between the
#' points kept on either side of it, while that point lies more than
#' `threshold` Chao units off the line. Turns are searched from
#' `turn_margin` to `1 - turn_margin` of the part read, as in
#' [contour_to_chao()]. For a word whose syllables are known, the margin
#' is a share of its first and last syllables instead (see `turn_margin`).
#' A point where the contour only bends, falling (or
#' rising) on both sides, is no turn and is left out. The points kept are
#' the turns, where the contour changes direction, and the ends of levels
#' held. A turn is read at the highest or lowest point of the contour
#' between its neighbours. Neighbouring points whose values lie less than
#' half of `threshold` apart are one level held over a span, read at the
#' mean of their values. At a turn, a level held is kept only where one
#' point there would leave the contour more than `threshold` off the lines
#' to its neighbours. With more than `max_points` points, points are left
#' out one at a time, until `max_points` or fewer remain. The search keeps
#' the readings that can keep the most levels, and returns the one with
#' the most levels that lies closest to the contour.
#' Each level then takes a digit on both scales, `round()` on the
#' reference-line scale `[1, 5]` and `ceiling()` on the interval scale
#' `(0, 5]`.
#'
#' The levels describe the f0 shape across the contour, not the tone of each
#' syllable. f0 often drifts down over a word, so a late high can read
#' lower than an early one. GAMM predictions suit this reading best. A GCA
#' curve has few turns (a cubic has at most two), and mean f0 keeps the
#' effect of consonants on f0, which can read as a turn.
#'
#' @param contour_data A data frame with one contour per tone, such as the
#'   output of [compute_mean_contour()], [predict_gca()] or [predict_gamm()].
#'   Time runs from 0 at the onset to 1 at the offset. A sequential axis,
#'   such as a GAMM fit on `<tier>_tseq` or `<tier>_tbound` (attribute
#'   `time_axis` `"sequential"`, or a time column of that name), runs from 0
#'   to the number of segments. Each tone is then read from 0 to its own
#'   number of segments, the whole number at or above its last time, so a
#'   word of two syllables and one of three are both read on 0 to 1. A fit's
#'   curves run over the whole axis, so each tone's curve is first cut to
#'   where its fitted rows are, from the `time_coverage` attribute of
#'   [predict_gamm()] and [predict_gca()]. The extrapolated part is left out.
#'   On such an axis the syllables meet at whole numbers. Mean contours from
#'   [compute_mean_contour()] on a `<tier>_tseq` or `<tier>_tbound` run from
#'   0 to 1, and their `segment_bounds` attribute says where the syllables
#'   meet.
#' @param tone_col,time_col,f0_col Names of the tone, time and f0 columns.
#' @param threshold How far, in Chao units on the reference-line scale, a
#'   point must lie off the line between its neighbours to be read. Points
#'   less than half of it apart are one level held. The default is 0.5, the
#'   turning-point threshold of [contour_to_chao()].
#' @param max_points The most points read per contour, with the onset and
#'   the offset, as a whole number from 2 to 20. The default is 6.
#' @param start_at,end_at The part of each contour to read, as in
#'   [contour_to_chao()]: `start_at` from 0 to 0.25 and `end_at` from 0.75
#'   to 1. The range, the points and the times are all taken from this part.
#'   The times returned are on the 0-1 axis of the whole contour.
#' @param turn_margin The margin at each end of the part read where no turn
#'   is searched, from 0 to 0.2, as a share of the part read, as in
#'   [contour_to_chao()]. For a contour of several segments whose
#'   boundaries are known, such as a word of several syllables (see
#'   `contour_data`), it is a share of the segment where the part read
#'   starts and of the one where it ends instead, at most `turn_margin` of
#'   the part read. For a word read whole with the default 0.1, no turn is
#'   searched in the first 10% of its first syllable or the last 10% of its
#'   last.
#'
#' @return A data frame with one row per tone:
#'   * `tone`.
#'   * `refline`, `interval`: the levels' digits on the reference-line and
#'     interval scales, in order, separated by spaces (`"5 2 4"`). The
#'     spaces keep them apart from Chao numerals.
#'   * `times`: the time of each level, as a percentage of the contour,
#'     separated by commas. A level held over a span gives its first and
#'     last times, joined by a dash.
#'   * `n_levels`, `n_points`: the number of levels and of points read.
#'   * `capped`: `TRUE` when the contour has more points than `max_points`,
#'     so some were left out. A higher `max_points`, up to 20, reads more
#'     of them.
#'   * `t_first`, `t_last`: where the tone's contour has f0, on the 0-1 axis.
#'   * List columns, one value per level: `t_start` and `t_end` (on the 0-1
#'     axis of the whole contour), `ref_continuous` and `int_continuous`
#'     (each level's value on the two scales). And one value per point:
#'     `point_times` and `point_ref`.
#'
#' Attributes `f0_min` and `f0_max` give the range of the part read, and
#' `threshold`, `max_points`, `start_at`, `end_at` and `turn_margin` the
#' settings. Attribute `segment_bounds`, for contours whose segments are
#' known, is a named list with one numeric vector per tone. It gives where
#' the tone's segments meet on the 0-1 axis of the whole contour, and is
#' empty for a tone of one segment.
#'
#' @seealso [contour_to_chao()] for one Chao numeral per syllable, and its
#'   references for the two scales.

#'
#' @examples
#' # Two made-up words of three syllables, H L H and L H L
#' t <- seq(0, 1, length.out = 31)
#' step <- function(levels) levels[pmin(3, floor(t * 3) + 1)]
#' contours <- data.frame(
#'   tone = rep(c("HLH", "LHL"), each = 31),
#'   time = rep(t, 2),
#'   f0_predicted = c(step(c(220, 150, 210)), step(c(150, 220, 150))))
#' lv <- contour_to_levels(contours)
#' lv[, c("tone", "refline", "interval", "times")]
#'
#' @export
contour_to_levels <- function(contour_data,
                              tone_col    = "tone",
                              time_col    = "time",
                              f0_col      = "f0_predicted",
                              threshold   = 0.5,
                              max_points  = 6,
                              start_at    = 0,
                              end_at      = 1,
                              turn_margin = 0.1) {
  required <- c(tone_col, time_col, f0_col)
  missing_cols <- setdiff(required, names(contour_data))
  if (length(missing_cols) > 0) {
    stop("Column(s) not found in contour_data: ",
         paste(missing_cols, collapse = ", "), call. = FALSE)
  }
  one_in <- function(x, lo, hi)
    is.numeric(x) && length(x) == 1 && !is.na(x) && x >= lo && x <= hi
  if (!one_in(threshold, 0, Inf)) {
    stop("`threshold` must be a single number, 0 or more.", call. = FALSE)
  }
  if (!one_in(max_points, 2, 20) || max_points != round(max_points)) {
    stop("`max_points` must be a whole number from 2 to 20.", call. = FALSE)
  }
  if (!one_in(start_at, 0, 0.25) || !one_in(end_at, 0.75, 1)) {
    stop("`start_at` must be a single number from 0 to 0.25, and `end_at` one ",
         "from 0.75 to 1.", call. = FALSE)
  }
  if (!one_in(turn_margin, 0, 0.2)) {
    stop("`turn_margin` must be a single number from 0 to 0.2.", call. = FALSE)
  }

  cd <- data.frame(
    tone = as.character(contour_data[[tone_col]]),
    time = as_time_numeric(contour_data[[time_col]], time_col),
    f0   = as.numeric(contour_data[[f0_col]]),
    stringsAsFactors = FALSE
  )
  # Tones in the order of a factor's levels, else as they first appear
  tone_levels <- unique(cd$tone[!is.na(cd$tone)])
  if (is.factor(contour_data[[tone_col]]))
    tone_levels <- union(intersect(levels(contour_data[[tone_col]]), tone_levels),
                         tone_levels)
  cd <- cd[!is.na(cd$tone) & is.finite(cd$time) & is.finite(cd$f0), , drop = FALSE]
  if (nrow(cd) == 0) stop("No contour has f0 at a known time.", call. = FALSE)

  # --- Time axis: 0 to 1, or a sequential axis read per tone -----------------
  sequential <- identical(attr(contour_data, "time_axis"), "sequential") ||
    grepl("_(tseq|tbound)$", time_col)
  if (any(cd$time < -1e-8)) {
    stop("Column '", time_col, "' must hold normalised time, from 0 at the ",
         "onset, but it starts at ", signif(min(cd$time), 8), ".", call. = FALSE)
  }
  if (any(cd$time > 1 + 1e-8) && !sequential) {
    stop("Column '", time_col, "' must hold normalised time, from 0 at the ",
         "onset to 1 at the offset, or a sequential axis of segments, but it ",
         "runs to ", signif(max(cd$time), 8), ". Rescale it to [0, 1] within ",
         "each token first, as compute_mean_contour() does.", call. = FALSE)
  }
  if (sequential) {
    # A fit's curves run over the whole axis: each tone's curve is cut to
    # where its fitted rows are (its time_coverage), with f0 at the two ends
    # interpolated, since past them it is extrapolated
    cov <- attr(contour_data, "time_coverage")
    if (is.data.frame(cov) && all(c("tone", "t_first", "t_last") %in% names(cov))) {
      cv_tone <- as.character(cov$tone)
      cd <- do.call(rbind, lapply(split(cd, factor(cd$tone, levels = unique(cd$tone))), function(td) {
        k <- match(td$tone[1], cv_tone)
        a <- suppressWarnings(as.numeric(cov$t_first[k]))
        b <- suppressWarnings(as.numeric(cov$t_last[k]))
        if (is.na(k) || !is.finite(a) || !is.finite(b) || length(unique(td$time)) < 2) return(td)
        a <- max(a, min(td$time)); b <- min(b, max(td$time))
        if (b <= a) return(td)
        t <- sort(unique(c(a, td$time[td$time > a & td$time < b], b)))
        data.frame(tone = rep(td$tone[1], length(t)), time = t,
                   f0 = stats::approx(td$time, td$f0, xout = t, ties = mean)$y,
                   stringsAsFactors = FALSE)
      }))
      rownames(cd) <- NULL
    }
    # Each tone's segments end at the whole number at or above its last time
    last  <- vapply(split(cd$time, cd$tone), max, 0)
    n_seg <- pmax(1, ceiling(last - 1e-6))
    cd$time <- cd$time / as.numeric(n_seg[match(cd$tone, names(last))])
  }
  all_t <- cd[c("tone", "time")]

  # --- Where each tone's segments meet, on its 0-1 axis ----------------------
  # From the segment_bounds attribute (compute_mean_contour() on a
  # <tier>_tseq or <tier>_tbound), else on a sequential axis at each whole
  # number. A tone with none known is read as one segment. (Looked up by
  # match(), since [[""]] finds no element named "", a blank tone.)
  by_name <- function(l, nm) { i <- match(nm, names(l)); if (is.na(i)) NULL else l[[i]] }
  bounds <- list()
  sb <- attr(contour_data, "segment_bounds")
  if (is.list(sb) && length(sb) && !is.null(names(sb))) {
    for (tv in intersect(names(sb), tone_levels)) {
      b <- suppressWarnings(as.numeric(by_name(sb, tv)))
      bounds[[tv]] <- sort(unique(b[is.finite(b) & b > 0 & b < 1]))
    }
  } else if (sequential) {
    for (i in seq_along(last)) bounds[[names(last)[i]]] <- seq_len(n_seg[i] - 1) / n_seg[i]
  }

  # --- The part to read, put on a 0-1 axis of its own (as contour_to_chao) ---
  whole <- start_at == 0 && end_at == 1
  if (!whole) {
    for (cut in c(start_at, end_at)) cd$time[abs(cd$time - cut) < 1e-8] <- cut
    cd <- do.call(rbind, lapply(split(cd, cd$tone), function(td) {
      if (length(unique(td$time)) < 2) return(td[0, , drop = FALSE])
      ends <- c(start_at, end_at)
      ends <- ends[ends >= min(td$time) & ends <= max(td$time)]
      add  <- stats::approx(td$time, td$f0, xout = ends, ties = mean)$y
      rbind(td[td$time > start_at & td$time < end_at, , drop = FALSE],
            data.frame(tone = rep(td$tone[1], length(ends)), time = ends,
                       f0 = add, stringsAsFactors = FALSE))
    }))
    cd$time <- (cd$time - start_at) / (end_at - start_at)
  }
  n_times <- vapply(split(cd$time, cd$tone), function(t) length(unique(t)), integer(1))
  few <- tone_levels[!tone_levels %in% names(n_times)[n_times >= 2]]
  cd  <- cd[!cd$tone %in% few, , drop = FALSE]
  if (nrow(cd) == 0) {
    stop("No tone has f0 at two or more time points",
         if (!whole) paste0(" from ", start_at, " to ", end_at), ".", call. = FALSE)
  }

  # --- The two Chao scales, on the range of the part read --------------------
  f0_min <- min(cd$f0); f0_max <- max(cd$f0)
  if (f0_max == f0_min) {
    cd$ref <- 3; cd$int <- 2.5
  } else {
    cd$ref <- (cd$f0 - f0_min) / (f0_max - f0_min) * 4 + 1
    cd$int <- (cd$f0 - f0_min) / (f0_max - f0_min) * 5
  }

  to_axis <- function(s) start_at + s * (end_at - start_at)
  pc <- function(a, b) {
    a <- round(100 * a); b <- round(100 * b)
    ifelse(a == b, as.character(a), paste0(a, "\u2013", b))
  }
  fine <- seq(0, 1, length.out = 401)
  rows <- list(); short <- character(0)
  for (tv in tone_levels) {
    if (tv %in% few) next
    # Turns are searched from turn_margin to 1 - turn_margin of the part
    # read. For a contour of several segments, the margin at each end is
    # turn_margin of the segment where the part read starts or ends, at
    # most turn_margin of the part. (A boundary within 1e-8 of an end, as
    # a mean of k/n can be, is on it.)
    B <- c(0, by_name(bounds, tv), 1)
    seg_len <- function(at) { j <- findInterval(at, B, all.inside = TRUE); B[j + 1] - B[j] }
    part <- end_at - start_at
    m0 <- turn_margin * min(1, seg_len(start_at + 1e-8) / part)
    m1 <- turn_margin * min(1, seg_len(end_at - 1e-8) / part)
    inner <- fine >= m0 - 1e-9 & fine <= 1 - m1 + 1e-9
    td <- cd[cd$tone == tv, , drop = FALSE]
    td <- td[order(td$time), , drop = FALSE]
    t_end <- range(all_t$time[all_t$tone == tv])
    if (td$time[1] > 0.25 || td$time[nrow(td)] < 0.75)
      short <- c(short, paste0(tv, " (", signif(t_end[1], 3), " to ", signif(t_end[2], 3), ")"))
    f_ref <- stats::approxfun(td$time, td$ref, rule = 2, ties = mean)
    f_int <- stats::approxfun(td$time, td$int, rule = 2, ties = mean)
    fr <- f_ref(fine)

    # The point farthest off the line between the points kept on either side,
    # among the grid points `cand`
    farthest <- function(keep, cand) {
      best <- 0; at <- NA_integer_
      for (k in seq_len(length(keep) - 1)) {
        i <- keep[k]; j <- keep[k + 1]
        if (j - i < 2) next
        m <- (i + 1):(j - 1)
        m <- m[cand[m]]
        if (!length(m)) next
        line <- fr[i] + (fr[j] - fr[i]) * (fine[m] - fine[i]) / (fine[j] - fine[i])
        d <- abs(fr[m] - line)
        if (max(d) > best) { best <- max(d); at <- m[which.max(d)] }
      }
      list(at = at, off = best)
    }
    # Points added, from `keep`, while one lies more than the threshold off
    # the line between the points kept on either side of it
    simplify <- function(cand, most, keep = c(1L, length(fine))) {
      repeat {
        if (length(keep) >= most) break
        nxt <- farthest(keep, cand)
        if (is.na(nxt$at) || nxt$off <= threshold) break
        keep <- sort(c(keep, nxt$at))
      }
      keep
    }
    # A bend: the contour moves the same way on both sides of the point, so
    # it is no turn and no end of a level held. A move of less than half the
    # threshold is level, and a point with a level on both sides lies inside
    # one held, so it goes too.
    flat <- threshold / 2
    moves <- function(keep) {
      s <- diff(fr[keep])
      ifelse(abs(s) < flat, 0, sign(s))
    }
    unbend <- function(keep) {
      repeat {
        n <- length(keep)
        if (n < 3) return(keep)
        s <- moves(keep)
        # (both sides level: a point inside a level held, where only its two
        # ends count)
        bend <- which(s[-1] == s[-(n - 1)])
        if (!length(bend)) return(keep)
        keep <- keep[-(bend[1] + 1)]
      }
    }
    # How far the contour lies off the line from point i to point j, at
    # most, over the grid points where turns are searched
    off_line <- function(i, j) {
      if (j - i < 2) return(0)
      m <- (i + 1L):(j - 1L)
      m <- m[inner[m]]
      if (!length(m)) return(0)
      max(abs(fr[m] - (fr[i] + (fr[j] - fr[i]) * (fine[m] - fine[i]) / (fine[j] - fine[i]))))
    }
    # A turn: a point, or the two ends of a level, with the contour rising
    # into it and falling out of it (a peak) or the reverse (a dip). It is
    # read at the highest or lowest point of the contour between its
    # neighbours, which need not be a point farthest off the line. Two ends
    # become that one point, unless the contour would then lie more than the
    # threshold off the lines to the neighbours: a level held, which then
    # reaches its highest or lowest point.
    to_extreme <- function(keep) {
      n <- length(keep)
      if (n < 3) return(keep)
      s <- moves(keep)
      grp <- cumsum(c(1L, s != 0))
      out <- keep; drop <- logical(n)
      # Left to right, each turn searched between the point placed before it
      # and the next one, so that two turns cannot cross
      prev <- keep[1]
      for (g in unique(grp)) {
        idx <- which(grp == g); f <- idx[1]; l <- idx[length(idx)]
        lo <- prev; hi <- if (l < n) keep[l + 1L] else NA_integer_
        prev <- out[l]
        if (f == 1L || l == n || s[f - 1L] == s[l] || hi - lo < 2L) next
        m <- (lo + 1L):(hi - 1L)
        m <- m[inner[m]]
        if (!length(m)) next
        x <- if (s[f - 1L] < 0) m[which.min(fr[m])] else m[which.max(fr[m])]
        if (f == l) {
          out[f] <- x
        } else if (max(off_line(lo, x), off_line(x, hi)) <= threshold) {
          out[f] <- x; drop[idx[-1]] <- TRUE
        } else if (x < keep[f]) {
          out[f] <- x
        } else if (x > keep[l]) {
          out[l] <- x
        }
        prev <- if (drop[l]) out[f] else out[l]
      }
      sort(unique(out[!drop]))
    }
    # Bends left out and turns read at their extremes, until neither changes
    stabilize <- function(keep) {
      for (step in 1:50) {
        nxt <- to_extreme(unbend(keep))
        if (identical(nxt, keep)) break
        keep <- nxt
      }
      keep
    }
    # Turns moved to their highest or lowest points can leave a stretch of
    # the contour off the new lines (the other end of a level held): the
    # points are found again from those kept, until they stay the same
    keep <- stabilize(simplify(inner, 40L))
    for (step in 1:20) {
      nxt <- stabilize(simplify(inner, 40L, keep))
      if (identical(nxt, keep)) break
      keep <- nxt
    }
    # Past max_points: points are left out one at a time. At each step the
    # readings one point shorter are ranked by the levels they can keep
    # within max_points, then by whether they fit, then by how far the
    # contour lies off the line through their points, and the first 8 go on
    # (a beam search). Of the readings that fit, the one with the most
    # levels, then the one closest to the contour, is kept.
    capped <- length(keep) > max_points
    if (capped) {
      n_lv <- function(k) sum(moves(k) != 0) + 1L
      off_all <- function(k) max(abs(fr - stats::approx(fine[k], fr[k], xout = fine)$y))
      states <- list(keep)
      while (any(lengths(states) > max_points)) {
        nxt <- list()
        for (st in states) {
          if (length(st) <= max_points) { nxt[[length(nxt) + 1L]] <- st; next }
          for (i in 2:(length(st) - 1L)) nxt[[length(nxt) + 1L]] <- stabilize(st[-i])
        }
        nxt <- unique(nxt)
        sc <- vapply(nxt, function(k)
          c(min(n_lv(k), max_points), length(k) <= max_points, off_all(k)), numeric(3))
        states <- nxt[utils::head(order(-sc[1, ], -sc[2, ], sc[3, ]), 8L)]
      }
      sc <- vapply(states, function(k) c(n_lv(k), off_all(k)), numeric(2))
      keep <- states[[order(-sc[1, ], sc[2, ])[1]]]
    }
    pt <- fine[keep]; pr <- fr[keep]; pi <- f_int(pt)

    # Neighbouring points less than half the threshold apart: one level held,
    # read at the mean of its ends
    g <- cumsum(c(1L, moves(keep) != 0))
    lv_ref <- vapply(split(pr, g), mean, 0)
    lv_int <- vapply(split(pi, g), mean, 0)
    lv_t0  <- to_axis(vapply(split(pt, g), min, 0))
    lv_t1  <- to_axis(vapply(split(pt, g), max, 0))
    ref_dig <- pmax(1L, pmin(5L, as.integer(round(lv_ref))))
    int_dig <- pmax(1L, pmin(5L, as.integer(ceiling(lv_int))))

    row <- data.frame(
      tone     = tv,
      refline  = paste(ref_dig, collapse = " "),
      interval = paste(int_dig, collapse = " "),
      times    = paste(pc(lv_t0, lv_t1), collapse = ", "),
      n_levels = length(lv_ref),
      n_points = length(pt),
      capped   = capped,
      t_first  = t_end[1],
      t_last   = t_end[2],
      stringsAsFactors = FALSE
    )
    row$t_start        <- I(list(unname(lv_t0)))
    row$t_end          <- I(list(unname(lv_t1)))
    row$ref_continuous <- I(list(unname(lv_ref)))
    row$int_continuous <- I(list(unname(lv_int)))
    row$point_times    <- I(list(to_axis(pt)))
    row$point_ref      <- I(list(pr))
    rows[[length(rows) + 1]] <- row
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
            paste(short, collapse = ", "), ". They are read at their nearest ",
            "measured point beyond where they stop, so their first or last ",
            "level is held to the end. Check that time runs from 0 at each ",
            "token's first f0 to 1 at its last, as compute_mean_contour() gives.",
            call. = FALSE)
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  attr(out, "f0_min") <- f0_min
  attr(out, "f0_max") <- f0_max
  attr(out, "threshold") <- threshold
  attr(out, "max_points") <- max_points
  attr(out, "start_at") <- start_at
  attr(out, "end_at") <- end_at
  attr(out, "turn_margin") <- turn_margin
  attr(out, "segment_bounds") <- if (length(bounds)) bounds[names(bounds) %in% out$tone]
  out
}
