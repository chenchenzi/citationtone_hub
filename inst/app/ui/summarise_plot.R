# Chao tone numerals for the Summarise tab: mean contours on the reference-line FOR
# [1, 5] (digit chips) and the interval FOR (0, 5] (band watermarks), one legend.
# With word tones (T1T4_1, T1T4_2), each scale is a row of panels, one per
# syllable in order, and a column at its right gives each word tone's joined
# numeral on that scale.
# Used by summarise_ui.R (sourced in server.R). Call grid::grid.newpage() first,
# then grid::grid.draw(plot_chao_panels(...)): the layout reads the open device's
# size. base_family = "" leaves the family unset (thematic's font applies).
# Needs ggplot2 >= 3.5.0.

# ---- Style ----------------------------------------------------------------------
.chao_style <- list(
  ink_title = "#1e2321", ink_soft = "#5c6360", ink_tick = "#6b7a75",
  guide = "#e7e9e8", boundary = "#b4bab7",       # hairlines: limits 0 and 5; boundaries
  refline = "#c4dcd3", watermark = "#d2e6dd",    # reference lines; interval band digits
  chip_ink = "#2c5f4f", chip_fill = "#dcefe7",   # reference-line digit chips
  zone = "#f3969a", tag = "#78c2ad",             # boundary +/- tol wash; app mint tag
  # Okabe-Ito without yellow, then indigo, brown, black and raspberry (slot 10 is
  # >= 11.8 OKLab dE from every other slot under protan/deutan simulation).
  tones = c("#0072B2", "#E69F00", "#009E73", "#CC79A7", "#56B4E9",
            "#D55E00", "#332288", "#661100", "#000000", "#AD1457"),
  ink_contrast = 4.0,      # digit labels: tone hue darkened to this ratio on white
  pt = c(title = 13.5, subtitle = 11, axis_title = 10.5, axis_text = 10,
         legend = 10.5, digit = 10.5, chip = 10, watermark = 40),   # font sizes
  lw = c(contour = 0.85, refline = 0.55, guide = 0.35, boundary = 0.3,
         leader = 0.3, key = 0.7, cut = 0.55),                      # line widths
  alpha = c(zone = 0.15, key_zone = 0.21, leader = 0.8, halo = 0.85, cut = 0.4),
  dot = c(ring = 3.6, fill = 2.3, halo = 5.2, stroke = 0.5,         # point sizes;
          hollow = 0.9),                                            # hollow ring width
  chip = c(pad = 0.24, r = 0.5),                                    # lines
  inset = 10,                                          # pt: left edge of titles, legend
  tag_pt = c(w = 22, h = 3, row = 13), legend_pad = 22  # pt: title tag; legend row room
)

# ---- Geometry: x in normalised time, y in label heights (see gap) ---------------
.chao_geom <- list(
  app_in   = c(980, 440) / 72,  # app plot size (in) the sizes below are tuned for
  chrome   = c(68, 133),        # pt per panel around the plotting area (w, h)
  xlim     = c(-0.072, 1.155),  # gutters: onset digits | offset digits, chips
  zone_end = 1.088, chip_x = 1.125,  # hairlines and zones stop here; chip centres
  side_dx  = 0.042,             # dot centre to onset/offset digit centre
  label_w  = 0.05, gap = 0.071, # one digit label: width; height as a share of the span
  pad      = c(0.3, 0.6),       # least room below lo / above hi
  wm_half  = c(0.045, 0.32),    # watermark digit half-size at app size (x, band)
  # Label placement, in label widths (x) and label heights (y):
  edge = 0.02, moved = 0.45,    # onset/offset: time this near 0 or 1; leader: shift
  stack = 0.92, overhang = 1.05,  # stacked digit spacing; reach beyond lo and hi
  room = 0.55,                  # half-height kept free around a label
  cut_reach = 1.4,              # how far beyond lo and hi the ends left out are drawn
  knock = c(0.3, 0.3),          # white box behind onset/offset digits (half-size)
  dot_keep = c(0.75, 0.62),     # dots as obstacles (half-size)
  tp_off = 0.9,                 # turning point: dot centre to label centre
  tp_dy = seq(0, 3, by = 0.25), tp_dx = -3:3, tp_step = 0.8,  # shifts tried
  tp_cost = c(flip = 0.6, dx = 0.5),  # cost of the other side, of a sideways step
  trim = c(dot = 0.22, label = 0.33)  # leader ends held off the dot / label
)

# Darken a colour towards black until its WCAG contrast on white reaches
# `target`, so a digit keeps its tone's hue but stays readable.
.chao_readable_ink <- function(hex, target) {
  lum <- function(v) sum(c(0.2126, 0.7152, 0.0722) *
                           ifelse(v <= 0.04045, v / 12.92, ((v + 0.055) / 1.055)^2.4))
  v <- grDevices::col2rgb(hex)[, 1] / 255
  k <- seq(1, 0, by = -0.02)                 # k = 0 (black) always passes
  ok <- vapply(k, function(s) 1.05 / (lum(v * s) + 0.05) >= target, NA)
  v <- v * k[which(ok)[1]]
  grDevices::rgb(v[1], v[2], v[3])
}

# 1-D repel: overlapping labels merge into blocks, each centred on its labels'
# wanted positions and kept inside [lo, hi]; neighbours end at least `gap`
# apart and the vertical order never changes.
.chao_repel_1d <- function(y, gap, lo, hi) {
  if (length(y) < 2) return(pmin(pmax(y, lo), hi))
  o <- order(y); want <- y[o]
  place <- function(m) {
    p <- mean(want[m]) + (seq_along(m) - (length(m) + 1) / 2) * gap
    p <- p + max(0, lo - p[1])
    p - max(0, p[length(p)] - hi)
  }
  blocks <- as.list(seq_along(want))
  repeat {
    pos <- unlist(lapply(blocks, place))
    i <- which(diff(pos) < gap - 1e-9)[1]        # first clash between blocks
    if (is.na(i)) break
    b <- rep(seq_along(blocks), lengths(blocks))[i]
    blocks[[b]] <- c(blocks[[b]], blocks[[b + 1]]); blocks[[b + 1]] <- NULL
  }
  out <- numeric(length(y)); out[o] <- pos; out
}

# Where each sampled digit goes (lx, ly), whether it moved far enough to need a
# leader, and the leader's ends (x0, y0, x1, y1). `gap` is the label height in y
# units; `walls` are boxes to keep clear of (centre x, y; half-sizes hw, hh).
# `read` is the part of the time axis that was read: the onset and offset are the
# points at its two ends.
.chao_place_labels <- function(pts, lo, hi, gap, walls = NULL, read = c(0, 1)) {
  ge <- .chao_geom; W <- ge$label_w
  pts$side <- ifelse(pts$time <= read[1] + ge$edge, -1,
                     ifelse(pts$time >= read[2] - ge$edge, 1, 0))
  pts$lx <- pts$time; pts$ly <- pts$chao_val
  lim <- c(lo, hi) + c(-1, 1) * ge$overhang * gap
  # 1. Onset and offset digits sit beside their dots, stacked like a slopegraph.
  for (s in c(-1, 1)) {
    i <- which(pts$side == s)
    pts$lx[i] <- pts$time[i] + s * ge$side_dx
    pts$ly[i] <- .chao_repel_1d(pts$chao_val[i], ge$stack * gap, lim[1], lim[2])
  }
  # 2. Turning points: above a peak, below a dip, at the cheapest free spot among
  #    the shifts tried. Obstacles: every dot, labels placed so far, the walls.
  free <- function(x, y, done)
    !any(abs(pts$time - x) < ge$dot_keep[1] * W & abs(pts$chao_val - y) < ge$dot_keep[2] * gap) &&
    !any(abs(pts$lx[done] - x) < W & abs(pts$ly[done] - y) < gap) &&
    !any(abs(walls$x - x) < walls$hw + W / 2 & abs(walls$y - y) < walls$hh + gap / 2)
  cand <- expand.grid(dy = ge$tp_dy, flip = 0:1, dx = ge$tp_dx)
  cand <- cand[order(cand$dy + ge$tp_cost[["flip"]] * cand$flip +
                       ge$tp_cost[["dx"]] * abs(cand$dx)), ]
  done <- pts$side != 0
  for (i in which(!done)[order(pts$time[!done])]) {
    x0 <- pts$time[i]; y0 <- pts$chao_val[i]
    j <- which(pts$tone == pts$tone[i]); tj <- pts$time[j]
    nb <- c(pts$chao_val[j][tj < x0][which.max(tj[tj < x0])],
            pts$chao_val[j][tj > x0][which.min(tj[tj > x0])])
    up <- if (!length(nb) || y0 >= mean(nb)) 1 else -1
    xs <- x0 + cand$dx * ge$tp_step * W
    ys <- y0 + up * (1 - 2 * cand$flip) * (ge$tp_off + cand$dy) * gap
    ok <- which(ys >= lim[1] & ys <= lim[2] & xs >= 0 & xs <= 1)
    k <- Find(function(k) free(xs[k], ys[k], done), ok)
    if (is.null(k)) k <- 1                    # nothing free: stay at home
    pts$lx[i] <- xs[k]; pts$ly[i] <- min(max(ys[k], lim[1]), lim[2])
    done[i] <- TRUE
  }
  # 3. Leaders where a label left home: onsets/offsets run dot edge to label edge,
  #    turning points centre to centre (the dot's ring and label's halo trim them).
  home_dy <- ifelse(pts$side == 0, ge$tp_off * gap, 0)
  pts$moved <- abs(pts$lx - pts$time - pts$side * ge$side_dx) > 1e-9 |
    abs(abs(pts$ly - pts$chao_val) - home_dy) > ge$moved * gap
  pts$x0 <- pts$time + pts$side * ge$trim[["dot"]] * W; pts$y0 <- pts$chao_val
  pts$x1 <- pts$lx - pts$side * ge$trim[["label"]] * W; pts$y1 <- pts$ly
  pts
}

# Split contours at the ends of the part that was read, with the value at each cut
# interpolated so that the pieces meet: `piece` is 0 for that part, -1 and 1 for
# what is left out before and after it.
.chao_cut <- function(pdat, read, yvars) {
  out <- lapply(split(pdat, pdat$tone, drop = TRUE), function(td) {
    td <- td[is.finite(td$time) & is.finite(td[[yvars[1]]]), , drop = FALSE]
    td <- td[order(td$time), , drop = FALSE]
    if (nrow(td) < 2 || length(unique(td$time)) < 2) return(NULL)
    at <- read[read > min(td$time) & read < max(td$time) & !read %in% td$time]
    if (length(at)) {
      add <- td[rep(1, length(at)), , drop = FALSE]; add$time <- at
      for (v in yvars) add[[v]] <- stats::approx(td$time, td[[v]], xout = at, ties = mean)$y
      td <- rbind(td, add); td <- td[order(td$time), , drop = FALSE]
    }
    piece <- function(k, keep) {
      if (k != 0 && sum(keep) < 2) keep <- FALSE      # one point: nothing was left out
      x <- td[keep, , drop = FALSE]; x$piece <- rep(k, nrow(x)); x
    }
    rbind(piece(-1, td$time <= read[1]), piece(0, td$time >= read[1] & td$time <= read[2]),
          piece(1, td$time >= read[2]))
  })
  do.call(rbind, out)
}

# The ends left out on one scale, stopped at lo and hi (NA beyond them, so the line
# breaks there): an f0 far outside the range that was read, such as a halved one,
# would otherwise stretch the panel. Extra points place the stop on the line.
.chao_stop <- function(left_out, yvar, lo, hi) {
  if (is.null(left_out$.part)) left_out$.part <- rep(1L, nrow(left_out))   # one syllable
  out <- lapply(split(left_out, list(left_out$tone, left_out$piece, left_out$.part), drop = TRUE),
                function(td) {
    t <- sort(unique(c(td$time, seq(min(td$time), max(td$time), length.out = 200))))
    y <- stats::approx(td$time, td[[yvar]], xout = t, ties = mean)$y
    x <- data.frame(time = t, y = ifelse(y < lo | y > hi, NA, y), tone = td$tone[1], piece = td$piece[1],
                    .part = td$.part[1])
    names(x)[2] <- yvar; x
  })
  do.call(rbind, out)
}

# `read`: the part of the time axis the numerals were read from. The contours
# outside it are drawn lighter. `words`: for word tones, a list of `parts`
# (split_word_tones(), global.R: each tone label's word tone and place),
# `joined` (join_word_numerals(): each word tone's numerals) and `show` (the
# word tones to draw; NULL for all) and `cols` (their colours, named by
# word tone; NULL for the plot's own); NULL otherwise.
plot_chao_panels <- function(pdat, ref_point_df, int_point_df, tol, base_family = "",
                             read = c(0, 1), words = NULL) {
  st <- .chao_style; ge <- .chao_geom; W <- ge$label_w; .pt <- ggplot2::.pt
  u <- function(x, unit = "pt") grid::unit(x, unit)
  mg <- ggplot2::margin; blank <- ggplot2::element_blank()

  # ---- Inputs ---------------------------------------------------------------------
  tol <- suppressWarnings(as.numeric(tol)[1])
  if (!length(tol) || is.na(tol) || tol < 0) tol <- 0
  zone_label <- paste0("Within \u00b1", format(tol), " of a digit boundary")
  hollow_label <- "Turning point not in the numeral"
  clean_pts <- function(d) {
    if (is.null(d) || !nrow(d)) d <- data.frame(time = numeric(0), chao_val = numeric(0),
                                                chao_digit = character(0), tone = character(0))
    d <- as.data.frame(d, stringsAsFactors = FALSE)
    d$tone <- as.character(d$tone); d$chao_digit <- as.character(d$chao_digit)
    # shown = FALSE: a sampled turning point whose digit is not in the numeral
    d$shown <- if (is.null(d$shown)) rep(TRUE, nrow(d)) else !(d$shown %in% FALSE)
    d[is.finite(d$time) & is.finite(d$chao_val), , drop = FALSE]
  }
  pts <- lapply(list(ref = ref_point_df, int = int_point_df), clean_pts)
  # Word tones: each label becomes its word tone (the colour) and its place in
  # the word (.part, the panel). Otherwise every tone is in one panel per scale.
  wmode <- is.list(words) && is.data.frame(words$parts) && nrow(words$parts) > 0 &&
    is.data.frame(words$joined) && nrow(words$joined) > 0
  if (wmode) {
    relabel <- function(d) {
      d <- as.data.frame(d, stringsAsFactors = FALSE)
      k <- match(as.character(d$tone), words$parts$tone)
      d$.part <- words$parts$part[k]; d$tone <- words$parts$word[k]
      d[!is.na(k), , drop = FALSE]
    }
    all_words <- words$joined$word
    show <- intersect(all_words, if (length(words$show)) words$show else all_words)
    if (!length(show)) show <- all_words
    keep <- function(d) d[d$tone %in% show, , drop = FALSE]
    pdat <- keep(relabel(pdat)); pts <- lapply(pts, function(d) keep(relabel(d)))
    words$joined <- words$joined[words$joined$word %in% show, , drop = FALSE]
    # In the order of the table's word tones. Up to 10 word tones in all, each
    # keeps its colour whichever are shown; with more, the colours go to
    # those shown, in order.
    pal_levels <- if (length(all_words) <= length(st$tones)) all_words else show
    tone_levels <- show
  } else {
    # Chinese tone names in traditional order (阴平 阳平 上声 去声), then natural
    # order ("T2" < "T10"); a factor's own level order wins for the tones it lists.
    tone_levels <- sort_tones(c(as.character(pdat$tone), pts$ref$tone, pts$int$tone))
    if (is.factor(pdat$tone))
      tone_levels <- union(intersect(levels(pdat$tone), tone_levels), tone_levels)
    pdat$.part <- rep(1L, nrow(pdat))
    pts <- lapply(pts, function(d) { d$.part <- rep(1L, nrow(d)); d })
  }
  # With word tones, as many panels as the longest word tone shown has
  # syllables, also one whose last syllable has no contour ("?")
  n_parts <- max(1L, pdat$.part, pts$ref$.part, pts$int$.part,
                 if (wmode) words$joined$n, na.rm = TRUE)
  n_tones <- length(tone_levels)
  if (!wmode) pal_levels <- tone_levels
  n_pal <- length(pal_levels)
  tone_cols <- stats::setNames(if (n_pal <= length(st$tones)) st$tones[seq_len(n_pal)]
                               else grDevices::hcl.colors(n_pal, "Dark 3"), pal_levels)[tone_levels]
  # Colours given with the word tones (one first tone at a time, coloured
  # by the last syllable's tone): those, where they name a word tone shown
  if (wmode && length(words$cols)) {
    given <- words$cols[tone_levels]
    tone_cols[!is.na(given)] <- given[!is.na(given)]
  }
  tone_ink <- vapply(tone_cols, .chao_readable_ink, "", target = st$ink_contrast)
  pdat <- as.data.frame(pdat, stringsAsFactors = FALSE)
  pdat$tone <- factor(as.character(pdat$tone), levels = tone_levels)
  read <- if (is.numeric(read) && length(read) == 2 && !anyNA(read)) read else c(0, 1)
  whole <- read[1] <= 0 && read[2] >= 1
  if (!whole) {
    cut <- do.call(rbind, lapply(split(pdat, pdat$.part), .chao_cut, read = read,
                                 yvars = c("chao_ref", "chao_int")))
    # No piece at all (no contour in any part shown, as a word tone that is
    # "?" at every syllable): no rows, with the columns kept
    if (is.null(cut)) cut <- cbind(pdat[0, , drop = FALSE], piece = numeric(0))
    pdat <- cut[cut$piece == 0, , drop = FALSE]; left_out <- cut[cut$piece != 0, , drop = FALSE]
  }
  read_txt <- if (whole) "" else sprintf("; read from %s%% to %s%%", round(100 * read[1], 2),
                                         round(100 * read[2], 2))

  # The column of word tones' joined numerals, at the right of each row: wide
  # enough for the longest name and numeral (pt). A Chinese, Japanese or
  # Korean character is about 1 em wide (cjk_count(), global.R, by the code
  # points has_cjk() reads), others about 0.62.
  em <- function(x) {
    wide <- cjk_count(x)
    0.62 * (nchar(x) - wide) + 1.0 * wide
  }
  word_w <- if (wmode) 48 + st$pt[["legend"]] * max(em(words$joined$word)) +
    st$pt[["digit"]] * 0.66 * max(nchar(c(words$joined$refline, words$joined$interval))) else 0
  # Panels per row and rows: two scales side by side, or with word tones one
  # row per scale and one panel per syllable
  grid_dim <- if (wmode) c(n_parts, 2) else c(2, 1)

  # Rough panel size from the device (the app's if none is open) scales the watermarks.
  dev_in <- if (grDevices::dev.cur() > 1) grDevices::dev.size("in") else ge$app_in
  panel_pt <- pmax((dev_in * 72 - c(word_w, 0)) / grid_dim - ge$chrome, 1)
  app_pt <- ge$app_in * 72 / c(2, 1) - ge$chrome
  wm_scale <- min(1, panel_pt[2] / app_pt[2])
  wm_half <- ge$wm_half * wm_scale * app_pt / panel_pt   # in x units, band heights

  # ---- Panel specs and label layout -------------------------------------------------
  specs <- list(
    ref = list(yvar = "chao_ref", pts = pts$ref, lo = 1, hi = 5, bounds = 1:4 + 0.5,
               guides = NULL, anchors = 1:5, walls = NULL,
               title = "Reference-line FOR [1, 5]", subtitle = paste0("\u00d7 4 + 1, round()", read_txt)),
    int = list(yvar = "chao_int", pts = pts$int, lo = 0, hi = 5, bounds = 1:4,
               guides = c(0, 5), anchors = NULL,
               walls = data.frame(x = 0.5, y = 1:5 - 0.5, hw = wm_half[1], hh = wm_half[2]),
               wm = data.frame(x = 0.5, y = 1:5 - 0.5),
               title = "Interval-based FOR (0, 5]", subtitle = paste0("\u00d7 5, ceiling()", read_txt)))
  # One cell per scale and syllable (one per scale without word tones). `pad`
  # grows to the largest need of the cells, so they all line up.
  pad <- ge$pad
  cells <- list()
  for (k in names(specs)) {
    s <- specs[[k]]
    s$gap <- ge$gap * (s$hi - s$lo)
    # Zones: boundary +/- tol; from tol 0.5 on they merge into one band.
    s$zones <- if (tol >= 0.5) data.frame(ymin = max(s$lo, min(s$bounds) - tol),
                                          ymax = min(s$hi, max(s$bounds) + tol))
               else data.frame(ymin = s$bounds - tol, ymax = s$bounds + tol)
    for (j in seq_len(n_parts)) {
      cl <- s
      cl$scale <- k; cl$part <- j
      cl$pd <- pdat[pdat$.part %in% j, , drop = FALSE]
      cl$pts <- s$pts[s$pts$.part %in% j, , drop = FALSE]
      # Unlabelled turning points: hollow dots, kept clear of the digit labels
      cl$hollow <- cl$pts[!cl$pts$shown, , drop = FALSE]; cl$pts <- cl$pts[cl$pts$shown, , drop = FALSE]
      if (nrow(cl$hollow)) cl$walls <- rbind(cl$walls, data.frame(x = cl$hollow$time,
        y = cl$hollow$chao_val, hw = (ge$dot_keep[1] - 0.5) * W, hh = (ge$dot_keep[2] - 0.5) * cl$gap))
      cl$pts <- .chao_place_labels(cl$pts, cl$lo, cl$hi, cl$gap, cl$walls, read)
      lo_j <- if (!whole) left_out[left_out$.part %in% j, , drop = FALSE]
      if (!whole && NROW(lo_j)) cl$left_out <- .chao_stop(lo_j, cl$yvar,
        cl$lo - ge$cut_reach * cl$gap, cl$hi + ge$cut_reach * cl$gap)
      y <- c(cl$lo, cl$hi, cl$pd[[cl$yvar]], cl$left_out[[cl$yvar]],
             cl$pts$ly - ge$room * cl$gap, cl$pts$ly + ge$room * cl$gap)
      pad <- pmax(pad, c(cl$lo - min(y, na.rm = TRUE), max(y, na.rm = TRUE) - cl$hi) / cl$gap)
      cells[[length(cells) + 1L]] <- cl
    }
  }

  any_hollow <- any(vapply(cells, function(s) nrow(s$hollow) > 0, NA))

  # ---- Theme (family set only when given) and shared pieces ----------------------
  fam <- if (is.character(base_family) && length(base_family) == 1L &&
             !is.na(base_family) && nzchar(base_family)) list(family = base_family)
  lyr <- function(fun, ..., .extra = NULL) do.call(fun, c(list(...), .extra, fam))
  txt <- function(size, colour = st$ink_soft, ...)
    ggplot2::element_text(size = st$pt[[size]], colour = colour, ...)
  white <- ggplot2::element_rect(fill = "white", colour = NA)
  theme_chao <- ggplot2::theme(
    text = ggplot2::element_text(family = fam$family, colour = st$ink_soft),
    rect = white, panel.background = white, legend.key = white, panel.border = blank,
    panel.grid = blank, axis.line = blank, axis.ticks = blank, axis.ticks.length = u(0),
    plot.title = txt("title", st$ink_title, face = "bold", hjust = 0, vjust = 1,
                     margin = mg(b = 3)),
    plot.subtitle = txt("subtitle", hjust = 0, vjust = 1, margin = mg(b = 12)),
    plot.title.position = "plot", plot.margin = mg(9, 22, 6, st$inset),
    axis.title.x = txt("axis_title", margin = mg(t = 8)),
    axis.title.y = txt("axis_title", angle = 90, margin = mg(r = 8)),
    axis.text.x = txt("axis_text", st$ink_tick, margin = mg(t = 5)),
    axis.text.y = txt("axis_text", st$ink_tick, hjust = 1, margin = mg(r = 12)),
    legend.position = "none", legend.justification = c(0, 0.5), legend.box.just = "left",
    legend.title = txt("legend", st$ink_title, face = "bold", hjust = 0, margin = mg(r = 8)),
    legend.text = txt("legend", margin = mg(l = 4, r = 2)), legend.margin = mg(0, 0, 0, 0),
    legend.key.width = u(20), legend.key.height = u(12), legend.key.spacing.x = u(12),
    legend.key.spacing.y = u(5), legend.spacing.x = u(30), legend.spacing.y = u(8),
    legend.box.spacing = u(0))
  no_border <- if ("border.colour" %in% names(formals(ggplot2::geom_label)))
    list(border.colour = NA) else list(label.size = 0)   # ggplot2 < 4.0.0
  # Legend key for the zones: the wash crossed by a dashed boundary.
  key_zone <- function(...) grid::grobTree(grid::rectGrob(height = u(0.8, "npc"),
      gp = grid::gpar(col = NA, fill = grDevices::adjustcolor(st$zone, st$alpha[["key_zone"]]))),
    grid::segmentsGrob(0, 0.5, 1, 0.5,
                       gp = grid::gpar(col = st$boundary, lwd = st$lw[["key"]], lty = "22")))
  hline <- function(y, xend, colour, linewidth, ...) ggplot2::annotate("segment",
    x = -Inf, xend = xend, y = y, yend = y, colour = colour, linewidth = linewidth, ...)

  # The x range of a syllable's panel: between syllables, only the room the
  # offset digits need (the chips come after the last)
  cell_xlim <- function(part) if (part == n_parts) ge$xlim else c(ge$xlim[1], ge$zone_end + 0.01)

  # ---- One panel, back to front ------------------------------------------------------
  build_panel <- function(s) {
    d <- s$pts; side <- d[d$side != 0, ]; mid <- d[d$side == 0, ]; lead <- d[d$moved, ]
    first <- s$part == 1; last <- s$part == n_parts
    s$xlim <- cell_xlim(s$part)
    p <- ggplot2::ggplot(s$pd, ggplot2::aes(.data$time, .data[[s$yvar]],
                                           colour = .data$tone, group = .data$tone))
    # Structure: hairlines; white boxes that cut them behind onset/offset digits;
    # the zone wash (over the boxes); watermarks; chips.
    if (length(s$guides)) p <- p + hline(s$guides, ge$zone_end, st$guide, st$lw[["guide"]])
    p <- p + hline(s$bounds, ge$zone_end, st$boundary, st$lw[["boundary"]], linetype = "22")
    if (length(s$anchors)) p <- p + hline(s$anchors, if (last) ge$chip_x else ge$zone_end,
                                          st$refline, st$lw[["refline"]])
    # The ends that were not read, lighter and thinner. The white boxes cut them
    # too, so that a digit beside its point stays clear of them.
    if (length(s$left_out)) p <- p + ggplot2::geom_line(data = s$left_out,
      ggplot2::aes(group = interaction(.data$tone, .data$piece)), linewidth = st$lw[["cut"]],
      alpha = st$alpha[["cut"]], lineend = "round", na.rm = TRUE, show.legend = FALSE)
    if (nrow(side)) p <- p + ggplot2::annotate("rect", fill = "white", colour = NA,
      xmin = side$lx - ge$knock[1] * W, xmax = side$lx + ge$knock[1] * W,
      ymin = side$ly - ge$knock[2] * s$gap, ymax = side$ly + ge$knock[2] * s$gap)
    if (tol > 0) p <- p + list(
      ggplot2::geom_rect(data = cbind(s$zones, key = zone_label), inherit.aes = FALSE,
        ggplot2::aes(xmin = -Inf, xmax = ge$zone_end, ymin = .data$ymin, ymax = .data$ymax,
                     fill = .data$key), alpha = st$alpha[["zone"]], key_glyph = key_zone),
      ggplot2::scale_fill_manual(values = stats::setNames(st$zone, zone_label), name = NULL))
    if (length(s$wm)) p <- p + lyr(ggplot2::annotate, "text", x = s$wm$x,
      y = s$wm$y, label = ceiling(s$wm$y), colour = st$watermark, fontface = "bold",
      size = st$pt[["watermark"]] * wm_scale / .pt)
    # The chips once per row, at its right (after the last syllable)
    if (length(s$anchors) && last) p <- p + lyr(ggplot2::annotate, "label", x = ge$chip_x,
      y = s$anchors, label = s$anchors, colour = st$chip_ink, fill = st$chip_fill,
      fontface = "bold", size = st$pt[["chip"]] / .pt, .extra = no_border,
      label.padding = u(st$chip[["pad"]], "lines"), label.r = u(st$chip[["r"]], "lines"))

    # Data: contours, leaders, dots (white ring), turning-point halos, digits.
    p <- p + ggplot2::geom_line(linewidth = st$lw[["contour"]], lineend = "round",
                                linejoin = "round", na.rm = TRUE)
    if (nrow(lead)) p <- p + ggplot2::annotate("segment", x = lead$x0, y = lead$y0,
      xend = lead$x1, yend = lead$y1, colour = unname(tone_ink[lead$tone]),
      linewidth = st$lw[["leader"]], alpha = st$alpha[["leader"]])
    # Hollow dots (turning points not in the numeral) first, so a filled dot
    # with its digit always sits on top where two coincide.
    h <- s$hollow
    if (nrow(h)) p <- p +
      ggplot2::annotate("point", x = h$time, y = h$chao_val, colour = "white",
                        size = st$dot[["ring"]], stroke = st$dot[["stroke"]]) +
      ggplot2::annotate("point", x = h$time, y = h$chao_val, shape = 21, fill = "white",
                        colour = unname(tone_cols[h$tone]), size = st$dot[["fill"]],
                        stroke = st$dot[["hollow"]])
    if (nrow(d)) p <- p +
      ggplot2::geom_point(data = d, ggplot2::aes(.data$time, .data$chao_val), inherit.aes = FALSE,
                          colour = "white", size = st$dot[["ring"]], stroke = st$dot[["stroke"]]) +
      ggplot2::geom_point(data = d, ggplot2::aes(.data$time, .data$chao_val, colour = .data$tone),
                          inherit.aes = FALSE, size = st$dot[["fill"]], stroke = st$dot[["stroke"]])
    if (any_hollow) p <- p +       # legend key only; the data row is NA
      ggplot2::geom_point(data = data.frame(x = NA_real_, y = NA_real_, k = hollow_label),
        ggplot2::aes(.data$x, .data$y, shape = .data$k), inherit.aes = FALSE, na.rm = TRUE,
        colour = st$ink_soft, fill = "white", size = st$dot[["fill"]], stroke = st$dot[["hollow"]]) +
      ggplot2::scale_shape_manual(values = stats::setNames(21, hollow_label), name = NULL)
    if (nrow(mid)) p <- p + ggplot2::annotate("point", x = mid$lx, y = mid$ly, colour = "white",
      size = st$dot[["halo"]], stroke = st$dot[["stroke"]], alpha = st$alpha[["halo"]])
    if (nrow(d)) p <- p + lyr(ggplot2::annotate, "text", x = d$lx, y = d$ly,
      label = d$chao_digit, colour = unname(tone_ink[d$tone]),
      size = st$pt[["digit"]] / .pt, fontface = "bold")
    p <- p + ggplot2::scale_colour_manual(values = tone_cols, limits = tone_levels,
                                          name = if (wmode) "Word tone" else "Tone") +
      ggplot2::scale_x_continuous(breaks = 0:4 / 4, labels = as.character, expand = c(0, 0),
        # Word tones: each panel is headed by its syllable
        sec.axis = if (wmode) ggplot2::dup_axis(breaks = 0.5, labels = paste("Syllable", s$part),
                                                name = NULL) else ggplot2::waiver()) +
      ggplot2::scale_y_continuous(breaks = seq(s$lo, s$hi), expand = c(0, 0)) +
      ggplot2::coord_cartesian(xlim = s$xlim, clip = "off",
                               ylim = c(s$lo - pad[1] * s$gap, s$hi + pad[2] * s$gap)) +
      ggplot2::labs(title = if (first) s$title, subtitle = if (first) s$subtitle,
                    x = "Normalised time", y = "Chao scale") + theme_chao
    if (wmode) p <- p + ggplot2::theme(
      axis.text.x.top = txt("axis_title", st$ink_title, face = "bold", margin = mg(b = 8)))
    # After the first syllable, the scale's ticks and title are not repeated,
    # and the panels of one word sit next to each other
    if (!first) p <- p + ggplot2::theme(axis.text.y = blank, axis.title.y = blank)
    if (wmode) p <- p + ggplot2::theme(plot.margin = mg(9, if (last) 22 else 0, 6,
                                                       if (first) st$inset else 0))
    p
  }

  # Word tones: at the right of a row, each word tone's joined numeral on its
  # scale, in the word tone's colour, top down in the order of the legend
  build_words <- function(s) {
    jn <- words$joined
    num <- if (s$scale == "ref") jn$refline else jn$interval
    d <- data.frame(word = factor(jn$word, levels = tone_levels), num = num, y = -seq_len(nrow(jn)))
    # Rows a line and a half of text apart, from the panel's rough height
    rows <- max(nrow(jn), panel_pt[2] / (1.6 * st$pt[["legend"]]))
    ggplot2::ggplot(d) +
      lyr(ggplot2::geom_text, ggplot2::aes(x = 0, y = .data$y, label = .data$word), hjust = 0,
          colour = st$ink_title, size = st$pt[["legend"]] / .pt) +
      lyr(ggplot2::geom_text, ggplot2::aes(x = 1, y = .data$y, label = .data$num, colour = .data$word),
          hjust = 1, fontface = "bold", size = st$pt[["digit"]] / .pt) +
      ggplot2::scale_colour_manual(values = tone_ink, guide = "none") +
      ggplot2::scale_x_continuous(breaks = 0.5, labels = NULL, expand = c(0, 0),
        sec.axis = ggplot2::dup_axis(breaks = 0.5, labels = "Word", name = NULL)) +
      ggplot2::scale_y_continuous(expand = c(0, 0)) +
      ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(-rows - 0.5, -0.4), clip = "off") +
      ggplot2::labs(x = NULL, y = NULL) + theme_chao +
      ggplot2::theme(axis.text.y = blank, axis.text.x.bottom = blank,
                     axis.text.x.top = txt("axis_title", st$ink_title, face = "bold", margin = mg(b = 8)),
                     plot.margin = mg(9, 14, 6, 12))
  }

  # ---- Legend: built with the left panel, refitted until it fits the device ----
  with_legend <- function(p, rows = 1, stacked = FALSE) p +
    ggplot2::guides(colour = ggplot2::guide_legend(order = 1, nrow = rows, byrow = TRUE),
                    fill = ggplot2::guide_legend(order = 2),
                    shape = ggplot2::guide_legend(order = 3)) +
    ggplot2::theme(legend.position = "bottom",
                   legend.box = if (stacked) "vertical" else "horizontal")
  fixed <- function(x) if (length(x)) sum(x[grid::unitType(x) != "null"]) else u(0)
  box <- function(g) match("guide-box-bottom", g$layout$name)
  p <- lapply(cells, build_panel)
  g <- lapply(p, ggplot2::ggplotGrob)
  g[[1]] <- ggplot2::ggplotGrob(with_legend(p[[1]]))   # the legend comes with the first cell
  avail <- dev_in[1] * 72 - 2 * st$inset
  for (rows in seq_len(n_tones)) {      # too wide: zone key below, then more rows
    if (grid::convertWidth(fixed(g[[1]]$grobs[[box(g[[1]])]]$widths), "pt", TRUE) <= avail) break
    g[[1]] <- ggplot2::ggplotGrob(with_legend(p[[1]], rows, stacked = TRUE))
  }
  legend <- g[[1]]$grobs[[box(g[[1]])]]   # lift it out and close its row
  g[[1]]$grobs[[box(g[[1]])]] <- grid::nullGrob()
  g[[1]]$heights[g[[1]]$layout$t[box(g[[1]])]] <- u(0)

  # ---- Assemble: tags, exactly aligned panels, the legend row ----------------------
  # Heights shared by all; widths too, except that with word tones each
  # syllable's panels share theirs (below), so no axis or margin sits
  # between syllables
  heights <- Reduce(grid::unit.pmax, lapply(g, function(x) x$heights))
  for (k in seq_along(g)) g[[k]]$heights <- heights
  if (!wmode) {
    widths <- Reduce(grid::unit.pmax, lapply(g, function(x) x$widths))
    for (k in seq_along(g)) g[[k]]$widths <- widths
  }
  tag <- function() grid::rectGrob(x = u(st$inset), y = 0, just = c(0, 0), width =
    u(st$tag_pt[["w"]]), height = u(st$tag_pt[["h"]]), gp = grid::gpar(fill = st$tag, col = NA))
  legend_row <- gridExtra::arrangeGrob(grid::nullGrob(), legend, ncol = 2,
                                       widths = grid::unit.c(u(st$inset), u(1, "null")))
  legend_h <- fixed(legend$heights) + u(st$legend_pad)
  if (!wmode)
    return(gridExtra::arrangeGrob(tag(), tag(), g[[1]], g[[2]], legend_row,
      layout_matrix = rbind(1:2, 3:4, 5), widths = u(c(1, 1), "null"),
      heights = grid::unit.c(u(st$tag_pt[["row"]]), u(1, "null"), legend_h)))

  # Word tones: per scale, a tag over its first syllable, then its row of
  # syllables, joined edge to edge, and the column of joined numerals. Each
  # syllable's panels (one per scale) share their widths, so the rows line
  # up; each panel's width follows its x range, so 0 to 1 is as wide in all.
  n <- n_parts
  panel_col <- function(x) x$layout$l[grepl("^panel", x$layout$name)][1]
  for (k in seq_len(n)) {
    w <- grid::unit.pmax(g[[k]]$widths, g[[n + k]]$widths)
    w[panel_col(g[[k]])] <- u(diff(cell_xlim(k)), "null")
    g[[k]]$widths <- w; g[[n + k]]$widths <- w
  }
  rows <- lapply(1:2, function(r) {
    w <- ggplot2::ggplotGrob(build_words(cells[[(r - 1) * n + 1]]))
    w$heights <- heights
    w$widths[panel_col(w)] <- u(max(word_w - 26, 20))      # a fixed width, not a share
    do.call(cbind, c(g[(r - 1) * n + seq_len(n)], list(w), size = "first"))
  })
  gridExtra::arrangeGrob(tag(), rows[[1]], tag(), rows[[2]], legend_row, ncol = 1,
    heights = grid::unit.c(u(st$tag_pt[["row"]]), u(1, "null"), u(st$tag_pt[["row"]]),
                           u(1, "null"), legend_h))
}

# ---- Whole contours ---------------------------------------------------------------
# plot_whole_levels(): the whole-contour reading (contour_to_levels()), one panel
# per tone on the reference-line scale [1, 5]. Each contour is drawn with the
# points read (rings), the line through them (dashed), and a chip per level with
# its time as a percentage of the contour, on the side away from its neighbours.
# A level held over a span is a grey bar along it. The parts left out (Start at,
# End at) are lighter. `pdat`: tone (a factor in the table's order), time on 0-1
# and chao_ref; `lv`: the levels, as contour_to_levels() gives them. Where the
# syllables meet (its segment_bounds attribute), a dashed line marks each
# boundary. When they are known for every tone and some tone has two or more,
# each panel's time axis runs over its syllables, each one unit wide and
# numbered, as the `unit` ("syllable", or another tier's part). Returns a
# ggplot.
# base_family = "" leaves the family unset (thematic's font applies).
plot_whole_levels <- function(pdat, lv, read = c(0, 1), base_family = "", ncol = 4,
                              unit = "syllable") {
  st <- .chao_style
  tones <- as.character(lv$tone)
  fac <- function(x) factor(x, levels = tones)
  pc <- function(a, b) {
    a <- round(100 * a); b <- round(100 * b)
    paste0(ifelse(a == b, as.character(a), paste0(a, "\u2013", b)), "%")
  }
  pts <- do.call(rbind, lapply(seq_len(nrow(lv)), function(i)
    data.frame(tone = tones[i], time = lv$point_times[[i]], ref = lv$point_ref[[i]],
               stringsAsFactors = FALSE)))
  lev <- do.call(rbind, lapply(seq_len(nrow(lv)), function(i) {
    r <- lv$ref_continuous[[i]]; n <- length(r)
    # Each level's chip goes on the side away from its neighbours' levels
    side <- vapply(seq_len(n), function(k) {
      nb <- r[c(k - 1, k + 1)[c(k > 1, k < n)]]
      if (!length(nb) || r[k] >= mean(nb)) 1 else -1
    }, 0)
    t0 <- lv$t_start[[i]]; t1 <- lv$t_end[[i]]
    data.frame(tone = tones[i], t0 = t0, t1 = t1, x = (t0 + t1) / 2, ref = r, side = side,
               digit = strsplit(lv$refline[i], " ", fixed = TRUE)[[1]], tlab = pc(t0, t1),
               stringsAsFactors = FALSE)
  }))
  # A held level's bar runs along the line between its first and last points
  held <- lev[lev$t1 > lev$t0, , drop = FALSE]
  if (nrow(held)) {
    at <- function(tn, t) {
      p <- pts[pts$tone == tn, , drop = FALSE]
      stats::approx(p$time, p$ref, xout = t, ties = mean, rule = 2)$y
    }
    held$y0 <- mapply(at, held$tone, held$t0); held$y1 <- mapply(at, held$tone, held$t1)
  }
  lev$chip_y <- lev$ref + 0.62 * lev$side
  lev$time_y <- lev$ref + 1.1 * lev$side
  pts$tone <- fac(pts$tone); lev$tone <- fac(lev$tone)
  if (nrow(held)) held$tone <- fac(held$tone)
  pd <- pdat[as.character(pdat$tone) %in% tones, , drop = FALSE]
  pd$tone <- fac(as.character(pd$tone))
  pd <- pd[order(pd$tone, pd$time), , drop = FALSE]
  inside <- pd$time >= read[1] - 1e-9 & pd$time <= read[2] + 1e-9
  # Where the syllables meet: a dashed line at each boundary. With them known
  # for every tone, and two or more syllables in some, each panel's time runs
  # from 0 to its number of syllables, so the syllables can be numbered.
  sb <- attr(lv, "segment_bounds")
  sb <- if (is.list(sb) && !is.null(names(sb))) sb[names(sb) %in% tones] else list()
  sb <- lapply(sb, function(b) {
    b <- suppressWarnings(as.numeric(b)); sort(unique(b[is.finite(b) & b > 0 & b < 1]))
  })
  # A tone's boundaries, found by position ([[""]] finds no element named
  # "", a blank tone)
  bnd <- function(tn) { i <- match(tn, names(sb)); if (is.na(i)) NULL else sb[[i]] }
  by_seg <- length(sb) && all(tones %in% names(sb)) && any(lengths(sb) > 0)
  if (by_seg) {
    # Each syllable takes one unit: a time maps piecewise onto 0 to n, so the
    # boundaries fall on whole numbers and each number sits at the middle of
    # its syllable. (On a <tier>_tseq the syllables are equal already.)
    warp <- function(t, tn) {
      tn <- as.character(tn)
      for (u in unique(tn)) {
        w <- which(tn == u); B <- c(0, bnd(u), 1)
        j <- findInterval(t[w], B, all.inside = TRUE)
        t[w] <- (j - 1) + (t[w] - B[j]) / (B[j + 1] - B[j])
      }
      t
    }
    pd$time  <- warp(pd$time, pd$tone)
    pts$time <- warp(pts$time, pts$tone)
    lev$t0 <- warp(lev$t0, lev$tone); lev$t1 <- warp(lev$t1, lev$tone)
    lev$x  <- (lev$t0 + lev$t1) / 2
    if (nrow(held)) { held$t0 <- warp(held$t0, held$tone); held$t1 <- warp(held$t1, held$tone) }
    n_syl <- vapply(tones, function(u) length(bnd(u)) + 1, 0, USE.NAMES = FALSE)
    ends <- data.frame(tone = fac(rep(tones, 2)), x = c(rep(0, length(tones)), n_syl))
  }
  bounds <- do.call(rbind, lapply(which(lengths(sb) > 0), function(i)
    data.frame(tone = names(sb)[i], x = if (by_seg) seq_along(sb[[i]]) else sb[[i]],
               stringsAsFactors = FALSE)))
  if (!is.null(bounds)) bounds$tone <- fac(bounds$tone)
  unit_txt <- if (is.character(unit) && length(unit) == 1L && !is.na(unit) && nzchar(unit))
    unit else "syllable"
  expand_x <- 0.07
  line_col <- st$tones[1]
  no_border <- if ("border.colour" %in% names(formals(ggplot2::geom_label)))
    list(border.colour = NA) else list(label.size = 0)   # ggplot2 < 4.0.0
  fam <- if (is.character(base_family) && length(base_family) == 1L &&
             !is.na(base_family) && nzchar(base_family)) base_family else ""
  p <- ggplot2::ggplot() +
    ggplot2::geom_hline(yintercept = 1:5, colour = st$refline, linewidth = st$lw[["refline"]])
  if (!is.null(bounds))
    p <- p + ggplot2::geom_vline(data = bounds, ggplot2::aes(xintercept = .data$x),
                                 linetype = "22", colour = "grey62", linewidth = 0.45)
  if (by_seg)   # each panel from 0 to its number of syllables
    p <- p + ggplot2::geom_blank(data = ends, ggplot2::aes(x = .data$x, y = 3))
  p <- p +
    ggplot2::geom_line(data = pd, ggplot2::aes(.data$time, .data$chao_ref, group = .data$tone),
                       colour = line_col, alpha = st$alpha[["cut"]], linewidth = st$lw[["contour"]]) +
    ggplot2::geom_line(data = pd[inside, , drop = FALSE],
                       ggplot2::aes(.data$time, .data$chao_ref, group = .data$tone),
                       colour = line_col, linewidth = st$lw[["contour"]]) +
    ggplot2::geom_line(data = pts, ggplot2::aes(.data$time, .data$ref, group = .data$tone),
                       linetype = "22", linewidth = 0.45, colour = st$ink_soft)
  if (nrow(held))
    p <- p + ggplot2::geom_segment(data = held,
      ggplot2::aes(x = .data$t0, xend = .data$t1, y = .data$y0, yend = .data$y1),
      linewidth = 2.4, alpha = 0.22, colour = st$ink_title, lineend = "round")
  p +
    ggplot2::geom_point(data = pts, ggplot2::aes(.data$time, .data$ref), shape = 21, size = 2.4,
                        fill = "white", colour = st$chip_ink, stroke = 1) +
    do.call(ggplot2::geom_label, c(
      list(data = lev, mapping = ggplot2::aes(.data$x, .data$chip_y, label = .data$digit),
           size = 3.7, fill = st$chip_fill, colour = st$chip_ink,
           label.padding = grid::unit(0.14, "lines"), family = fam, fontface = "bold"),
      no_border)) +
    ggplot2::geom_text(data = lev, ggplot2::aes(.data$x, .data$time_y, label = .data$tlab),
                       size = 2.9, colour = st$ink_soft, family = fam) +
    ggplot2::facet_wrap(ggplot2::vars(.data$tone), ncol = min(ncol, length(tones)),
                        scales = if (by_seg) "free_x" else "fixed") +
    (if (by_seg)
       # Each panel's limits run from 0 to its number of syllables, n, widened
       # by expand_x at each end. Its labels number the syllables at their
       # middles.
       ggplot2::scale_x_continuous(
         paste0(toupper(substr(unit_txt, 1, 1)), substring(unit_txt, 2),
                " (the times are shares of the whole contour)"),
         breaks = function(l) seq_len(round(diff(l) / (1 + 2 * expand_x))) - 0.5,
         labels = function(b) as.character(ceiling(b)),
         expand = ggplot2::expansion(mult = expand_x))
     else
       ggplot2::scale_x_continuous("Time, as a share of each contour", breaks = c(0, 0.5, 1),
                                   labels = c("0", "0.5", "1"),
                                   expand = ggplot2::expansion(mult = expand_x))) +
    ggplot2::scale_y_continuous("Reference-line scale [1, 5]", breaks = 1:5,
                                expand = ggplot2::expansion(add = 0)) +
    ggplot2::coord_cartesian(ylim = c(-0.4, 6.4), clip = "off") +
    ggplot2::labs(title = "Whole contours",
                  subtitle = paste0("Rings: the points read. Chips: the levels, with their times. ",
                                    "Grey bar: a level held.",
                                    if (!is.null(bounds)) paste0("\nVertical dashed lines: ", unit_txt,
                                                                 " boundaries."))) +
    ggplot2::theme_minimal(base_size = 12, base_family = fam) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
                   strip.text = ggplot2::element_text(face = "bold", size = 12, colour = st$ink_title),
                   plot.title = ggplot2::element_text(face = "bold", colour = st$ink_title,
                                                      size = st$pt[["title"]]),
                   plot.subtitle = ggplot2::element_text(colour = st$ink_soft, size = st$pt[["subtitle"]]),
                   plot.title.position = "plot",
                   axis.title = ggplot2::element_text(colour = st$ink_soft, size = st$pt[["axis_title"]]),
                   axis.text = ggplot2::element_text(colour = st$ink_tick, size = st$pt[["axis_text"]]),
                   panel.spacing.y = grid::unit(18, "pt"))
}
