# contour_to_levels(): a whole contour read as levels at the onset, the turns
# and the offset, with their times (R/levels.R).

lv_steps <- function(tone, levels, n = 31) {
  t <- seq(0, 1, length.out = n)
  k <- length(levels)
  data.frame(tone = tone, time = t, f0_predicted = levels[pmin(k, floor(t * k) + 1)],
             stringsAsFactors = FALSE)
}

test_that("contour_to_levels reads held levels and turns, with their times", {
  d <- rbind(lv_steps("HLH", c(220, 150, 210)), lv_steps("LHL", c(150, 220, 150)))
  lv <- contour_to_levels(d)
  expect_identical(lv$tone, c("HLH", "LHL"))
  expect_identical(lv$refline, c("5 1 4", "1 5 1"))
  expect_identical(lv$interval, c("5 1 5", "1 5 1"))
  expect_identical(lv$n_levels, c(3L, 3L))
  # Each level is held over a span: two points each
  expect_identical(lv$n_points, c(6L, 6L))
  expect_identical(lv$times[1], "0\u201330, 34\u201363, 67\u2013100")
  expect_equal(lv$t_start[[1]][1], 0); expect_equal(lv$t_end[[1]][3], 1)
  expect_false(any(lv$capped))
  # The same range as contour_to_chao()
  ch <- contour_to_chao(d)
  expect_equal(attr(lv, "f0_min"), attr(ch, "f0_min"))
  expect_equal(attr(lv, "f0_max"), attr(ch, "f0_max"))
  expect_identical(attr(lv, "max_points"), 6)
})

test_that("contour_to_levels: a straight movement is its two ends, and agrees with the numeral", {
  t <- seq(0, 1, length.out = 21)
  d <- data.frame(tone = rep(c("fall", "rise", "level"), each = 21), time = rep(t, 3),
                  f0_predicted = c(230 - 110 * t, 120 + 110 * t, 0 * t + 175))
  lv <- contour_to_levels(d)
  ch <- contour_to_chao(d)
  expect_identical(lv$n_points, c(2L, 2L, 2L))
  expect_identical(lv$refline, c("5 1", "1 5", "3"))
  expect_identical(gsub(" ", "", lv$refline[1:2]), ch$refline[1:2])
  expect_identical(gsub(" ", "", lv$interval[1:2]), ch$interval[1:2])
  # A level tone is one level held from 0 to 100%
  expect_identical(lv$times, c("0, 100", "0, 100", "0\u2013100"))
})

test_that("contour_to_levels keeps a dip that a Chao numeral keeps, and its time", {
  t <- seq(0, 1, length.out = 41)
  d <- data.frame(tone = "T3", time = t, f0_predicted = 150 - 120 * sin(pi * t) + 60 * t)
  lv <- contour_to_levels(d)
  # The bends on the way down and up are no turns: onset, dip, offset
  expect_identical(lv$n_levels, 3L)
  # (read at its lowest point, 45%, or as a level held across it)
  expect_lte(lv$t_start[[1]][2], 0.46); expect_gte(lv$t_end[[1]][2], 0.44)
  # A low held from 40% to 60%, reached by a fall too small to be read: a
  # level held, not a turn at one end of it
  t <- seq(0, 1, length.out = 101)
  llh <- data.frame(tone = "LLH", time = t, f0_predicted = ifelse(t < 0.4, 150 - 25 * t / 0.4,
                    ifelse(t < 0.6, 125 + 2 * (t - 0.4), ifelse(t < 0.75, 125 + 95 * (t - 0.6) / 0.15, 220))))
  lv2 <- contour_to_levels(llh)
  expect_identical(lv2$refline, "2 1 5")
  expect_identical(lv2$times, "0, 40\u201360, 75\u2013100")
  expect_identical(gsub(" ", "", lv$refline), contour_to_chao(d)$refline)
  # A fall that slows down is one fall
  t <- seq(0, 1, length.out = 41)
  slow <- data.frame(tone = c(rep("F", 41), rep("H", 41)), time = rep(t, 2),
                     f0_predicted = c(230 - 200 * sqrt(t), rep(240, 41)))
  expect_identical(contour_to_levels(slow)$n_points[1], 2L)
})

test_that("contour_to_levels stops at max_points, and says when a point was left out", {
  d <- lv_steps("HLHLH", c(220, 150, 220, 150, 220))
  full <- contour_to_levels(d, max_points = 20)
  expect_identical(full$refline, "5 1 5 1 5")
  expect_false(full$capped)
  few <- contour_to_levels(d, max_points = 4)
  expect_identical(few$n_points, 4L)
  expect_true(few$capped)
  # A larger threshold reads fewer points: a dip of 0.6 Chao units is read
  # at 0.5, but not at 1
  small <- rbind(lv_steps("HhH", c(220, 205, 220)), lv_steps("L", 120))
  expect_identical(contour_to_levels(small)$refline[1], "5 4 5")
  expect_identical(contour_to_levels(small, threshold = 1)$refline[1], "5")
  expect_error(contour_to_levels(d, max_points = 1), "whole number from 2 to 20")
  expect_error(contour_to_levels(d, max_points = 3.5), "whole number from 2 to 20")
  expect_error(contour_to_levels(d, threshold = -1), "0 or more")
})

test_that("contour_to_levels reads each tone of a sequential axis on its own segments", {
  a <- lv_steps("HL", c(220, 150), n = 21)
  b <- lv_steps("LHL", c(150, 220, 150), n = 31)
  one <- contour_to_levels(rbind(a, b))
  a$time <- a$time * 2; b$time <- b$time * 3
  s <- rbind(a, b)
  attr(s, "time_axis") <- "sequential"
  seq_lv <- contour_to_levels(s)
  expect_identical(seq_lv$refline, one$refline)
  expect_identical(seq_lv$times, one$times)
  # The name of a sequential column says so too
  names(s)[2] <- "syllable_tseq"
  attr(s, "time_axis") <- NULL
  expect_identical(contour_to_levels(s, time_col = "syllable_tseq")$refline, one$refline)
  # Any other time past 1 is refused
  names(s)[2] <- "time"
  expect_error(contour_to_levels(s), "must hold normalised time")
})

test_that("contour_to_levels: the part read and the margin, as contour_to_chao has them", {
  t <- seq(0, 1, length.out = 101)
  # A level with a dip at 2% to 6%: no turn inside a 10% margin
  d <- data.frame(tone = "T", time = t, f0_predicted = ifelse(t > 0.015 & t < 0.065, 150, 214))
  d <- rbind(d, data.frame(tone = "L", time = t, f0_predicted = 120))
  expect_identical(contour_to_levels(d)$refline[1], "5")
  expect_identical(contour_to_levels(d, turn_margin = 0)$refline[1], "5 2 5")
  # From 10%, the dip is left out; times are on the whole contour's axis
  part <- contour_to_levels(d, start_at = 0.1, end_at = 0.9)
  expect_identical(part$refline[1], "5")
  expect_equal(part$t_start[[1]][1], 0.1)
  expect_equal(part$t_end[[1]][1], 0.9)
  expect_identical(attr(part, "start_at"), 0.1)
  expect_error(contour_to_levels(d, start_at = 0.3), "from 0 to 0.25")
  expect_error(contour_to_levels(d, turn_margin = 0.3), "from 0 to 0.2")
})

test_that("contour_to_levels keeps the order of a factor's levels and warns on short contours", {
  d <- rbind(lv_steps("b", c(220, 150)), lv_steps("a", c(150, 220)))
  d$tone <- factor(d$tone, levels = c("b", "a"))
  expect_identical(contour_to_levels(d)$tone, c("b", "a"))
  short <- d[!(d$tone == "a" & d$time > 0.6), ]
  expect_warning(contour_to_levels(short), "stop short")
  expect_error(contour_to_levels(d, f0_col = "f0"), "not found")
})

test_that("contour_to_levels reads a smooth turn at its highest or lowest point", {
  # Two equal peaks of a symmetric curve: the same digit, each one point
  for (n in c(101, 200)) {
    t <- seq(0, 1, length.out = n)
    d <- rbind(data.frame(tone = "HLH", time = t, f0_predicted = 170 + 55 * sin(3 * pi * t)),
               data.frame(tone = "r", time = t, f0_predicted = 110 + 130 * t))
    lv <- contour_to_levels(d)
    dig <- strsplit(lv$refline[1], " ")[[1]]
    expect_identical(dig[2], dig[4])
    expect_identical(lv$n_levels[1], 5L)
    expect_equal(lv$t_start[[1]][c(2, 4)], c(1, 5) / 6, tolerance = 0.01)
    expect_equal(lv$t_end[[1]], lv$t_start[[1]])
    ref <- (d$f0_predicted - attr(lv, "f0_min")) / (attr(lv, "f0_max") - attr(lv, "f0_min")) * 4 + 1
    pk <- max(ref[d$tone == "HLH"])
    expect_equal(lv$ref_continuous[[1]][c(2, 4)], c(pk, pk), tolerance = 0.01)
  }
  # Three turns, the last a dip at 1.44: read at it, with no cap at 6 points
  t <- seq(0, 1, length.out = 200)
  f <- stats::spline(seq(0, 1, 0.2), c(184.6, 129.9, 224.9, 151.7, 144.2, 160.3), xout = t,
                     method = "natural")$y
  lv <- contour_to_levels(data.frame(tone = "w", time = t, f0_predicted = f))
  expect_identical(lv$refline, "3 1 5 1 2")
  expect_false(lv$capped)
  expect_equal(lv$t_start[[1]][4], t[which.min(f[t > 0.5]) + sum(t <= 0.5)], tolerance = 0.01)
})

test_that("contour_to_levels reads each turn at its extreme, also past the cap", {
  set.seed(3)
  t <- seq(0, 1, length.out = 150)
  for (k in 1:40) {
    f <- stats::spline(seq(0, 1, length.out = 7), stats::runif(7, 120, 240), xout = t,
                       method = "natural")$y
    for (mp in c(4, 6, 20)) {
      lv <- contour_to_levels(data.frame(tone = "w", time = t, f0_predicted = f), max_points = mp)
      expect_lte(lv$n_points, mp)
      r  <- (f - attr(lv, "f0_min")) / (attr(lv, "f0_max") - attr(lv, "f0_min")) * 4 + 1
      pt <- lv$point_times[[1]]; pr <- lv$point_ref[[1]]
      n  <- length(pt)
      if (n < 3) next
      for (i in 2:(n - 1)) {
        a <- pr[i] - pr[i - 1]; b <- pr[i + 1] - pr[i]
        if (abs(a) < 0.25 || abs(b) < 0.25 || sign(a) == sign(b)) next
        between <- t > pt[i - 1] & t < pt[i + 1] & t >= 0.1 & t <= 0.9
        ext <- if (a > 0) max(r[between]) else min(r[between])
        # a turn: at the extreme of the contour between its neighbours
        expect_equal(pr[i], ext, tolerance = 0.02)
      }
    }
  }
})

test_that("contour_to_levels reads a fit's curves on a sequential axis only where its rows are", {
  # Predicted over the whole axis, 0 to 3: HL has rows on 0 to 2 only, and
  # its curve past 2 is extrapolated (a rise to 200)
  t <- seq(0, 3, length.out = 61)
  hl  <- ifelse(t < 1, 220, ifelse(t <= 2, 140, 140 + 60 * (t - 2)))
  lhl <- ifelse(t < 1, 140, ifelse(t < 2, 220, 140))
  pred <- data.frame(tone = rep(c("HL", "LHL"), each = 61), time = rep(t, 2),
                     f0_predicted = c(hl, lhl))
  attr(pred, "time_axis") <- "sequential"
  attr(pred, "time_coverage") <- data.frame(tone = c("HL", "LHL"), t_first = c(0, 0),
                                            t_last = c(1.98, 3))
  lv <- contour_to_levels(pred)
  expect_identical(lv$refline, c("5 1", "1 5 1"))
  expect_match(lv$times[1], "^0\u2013[0-9]+, [0-9]+\u2013100$")
  # The held high of HL ends near the middle of its own two syllables
  expect_equal(lv$t_end[[1]][1], 0.5, tolerance = 0.05)
  # Without time_coverage, HL runs to 3 and its extrapolated rise is read
  attr(pred, "time_coverage") <- NULL
  expect_identical(contour_to_levels(pred)$refline[1], "5 1 4")
})

# The moves between the points read: -1, 0 (a level held) or 1
lv_moves <- function(lv, flat = 0.25) {
  s <- diff(lv$point_ref[[1]])
  ifelse(abs(s) < flat, 0, sign(s))
}
# TRUE when no point is a bend (the same move on both sides of it)
no_bend <- function(lv) {
  s <- lv_moves(lv)
  length(s) < 2 || !any(s[-1] == s[-length(s)])
}

test_that("contour_to_levels keeps turns at their extremes and levels whole past the cap", {
  # Past the cap the peak is read again: the highest point, at 72%
  d <- data.frame(tone = "w", time = c(0, 0.1, 0.2, 0.72, 0.9, 1),
                  f0_predicted = c(100, 184, 128, 200, 126, 160))
  lv <- contour_to_levels(d, max_points = 4)
  expect_identical(lv$refline, "1 5 2 3")
  expect_identical(lv$times, "0, 72, 90, 100")
  expect_true(lv$capped)
  # Four levels in steps: a level held goes to one point before a level is lost
  t <- seq(0, 1, length.out = 61)
  lev <- c(120, 170, 220, 150)
  st <- data.frame(tone = "w", time = t, f0_predicted = lev[pmin(4, floor(t * 4) + 1)])
  expect_identical(contour_to_levels(st, max_points = 20)$refline, "1 3 5 2")
  for (mp in 5:7) {
    lv <- contour_to_levels(st, max_points = mp)
    expect_identical(lv$refline, "1 3 5 2")
    expect_lte(lv$n_points, mp)
    expect_true(no_bend(lv))
  }
  # Noisy curves where two turns once crossed: no bend is read
  for (seed in c(3525, 3718)) {
    set.seed(seed)
    tt <- seq(0, 1, length.out = 200)
    f <- stats::spline(seq(0, 1, length.out = 6), stats::runif(6, 120, 240), xout = tt,
                       method = "natural")$y + stats::rnorm(200, 0, 3)
    expect_true(no_bend(contour_to_levels(data.frame(tone = "w", time = tt, f0_predicted = f))))
  }
})

test_that("contour_to_levels reads no bend and each turn at its extreme on random curves", {
  set.seed(9)
  t <- seq(0, 1, length.out = 150)
  for (k in 1:60) {
    nk <- sample(5:10, 1)
    f <- stats::spline(seq(0, 1, length.out = nk), stats::runif(nk, 120, 240),
                       xout = t, method = "natural")$y + stats::rnorm(150, 0, sample(c(0, 3), 1))
    for (mp in c(3, 5, 20)) {
      lv <- contour_to_levels(data.frame(tone = "w", time = t, f0_predicted = f), max_points = mp)
      expect_lte(lv$n_points, mp)
      expect_true(no_bend(lv))
      expect_true(all(diff(lv$point_times[[1]]) > 0))
    }
  }
})

test_that("contour_to_levels cuts a fit's curve to its rows on a sequential axis", {
  # Tone A's rows stop at 1.5; past it, its curve is extrapolated (a rise)
  t <- seq(0, 3, length.out = 61)
  a <- ifelse(t < 0.75, 220, ifelse(t <= 1.5, 140, 140 + 120 * (t - 1.5)))
  b <- 150 + 30 * sin(pi * t)
  pred <- data.frame(tone = rep(c("A", "B"), each = 61), time = rep(t, 2), f0_predicted = c(a, b))
  attr(pred, "time_axis") <- "sequential"
  attr(pred, "time_coverage") <- data.frame(tone = c("A", "B"), t_first = 0, t_last = c(1.5, 3))
  lv <- suppressWarnings(contour_to_levels(pred))
  # (140 Hz is a 2 on the range of 120 to 220 Hz)
  expect_identical(lv$refline[1], "5 2")
  expect_equal(lv$t_last[1], 0.75)
  expect_equal(attr(lv, "f0_max"), 220)
  # A tone with a blank name is read too
  pred$tone[pred$tone == "B"] <- ""
  attr(pred, "time_coverage")$tone[2] <- ""
  expect_identical(suppressWarnings(contour_to_levels(pred))$tone, c("A", ""))
})

test_that("contour_to_levels keeps levels that fit past the cap, and cuts a one-segment fit", {
  # The highest point, 240 Hz at 12.5%, is kept within 6 points
  d <- data.frame(tone = "w", time = seq(0, 1, length.out = 9),
                  f0_predicted = c(190, 240, 120, 170, 120, 210, 130, 160, 220))
  lv <- contour_to_levels(d)
  expect_true(lv$capped)
  expect_identical(lv$n_levels, 6L)
  expect_match(lv$refline, "^3 5 ")
  # A sequential axis of one segment: the curve before the tone's rows
  # (an extrapolated fall from 300 Hz) is left out
  t <- seq(0, 1, length.out = 101)
  pred <- data.frame(tone = rep(c("A", "B"), each = 101), time = rep(t, 2),
                     f0_predicted = c(ifelse(t < 0.3, 300 - 500 * t, 150 + 50 * (t - 0.3)), 140 + 40 * t))
  attr(pred, "time_axis") <- "sequential"
  attr(pred, "time_coverage") <- data.frame(tone = c("A", "B"), t_first = c(0.3, 0), t_last = 1)
  lv <- suppressWarnings(contour_to_levels(pred))
  expect_equal(lv$t_first[1], 0.3)
  expect_equal(attr(lv, "f0_max"), 185)
})

test_that("contour_to_levels measures the turn margin by the first and last syllables", {
  # Four syllables on a sequential axis, with peaks at 7% and 93% of the
  # word (28% into its first syllable and 72% into its last). The default
  # margin is 10% of a syllable, 2.5% of the word, so both are read at their
  # tops. As a share of the whole word they would be read at 10% and 90%.
  t <- seq(0, 4, length.out = 401)
  f0 <- 150 + 60 * exp(-((t - 0.28) / 0.12)^2) + 60 * exp(-((t - 3.72) / 0.12)^2) -
    40 * exp(-((t - 2) / 0.5)^2)
  seq4 <- data.frame(tone = "w", time = t, f0_predicted = f0)
  attr(seq4, "time_axis") <- "sequential"
  lv <- contour_to_levels(seq4)
  pt <- lv$point_times[[1]]
  expect_equal(pt[2], 0.07, tolerance = 0.006)
  expect_equal(pt[length(pt) - 1], 0.93, tolerance = 0.006)
  expect_equal(attr(lv, "segment_bounds"), list(w = c(0.25, 0.5, 0.75)))
  # The same contour on 0 to 1, with no syllables known: a share of the word
  one <- data.frame(tone = "w", time = t / 4, f0_predicted = f0)
  lv1 <- contour_to_levels(one)
  pt1 <- lv1$point_times[[1]]
  expect_equal(pt1[2], 0.1, tolerance = 1e-9)
  expect_equal(pt1[length(pt1) - 1], 0.9, tolerance = 1e-9)
  expect_null(attr(lv1, "segment_bounds"))
  # With the syllables given as an attribute (as compute_mean_contour()
  # gives them), as on the sequential axis
  attr(one, "segment_bounds") <- list(w = c(0.25, 0.5, 0.75))
  expect_equal(contour_to_levels(one)$point_times, lv$point_times)
  # Unequal syllables: the margin follows the first and the last. A first
  # syllable of 90% of the word leaves no turn before 9%, and a last of 3%
  # keeps the late peak at its top.
  attr(one, "segment_bounds") <- list(w = c(0.9, 0.95, 0.97))
  pt2 <- contour_to_levels(one)$point_times[[1]]
  expect_equal(pt2[2], 0.09, tolerance = 1e-9)
  expect_equal(pt2[length(pt2) - 1], 0.93, tolerance = 0.006)
  # A part read, 20% to 80%, with peaks at 23.5% and 76.5%: the margin is
  # turn_margin of the syllable where the part starts (0 to 25%) and of the
  # one where it ends (75% to 100%). At 0.2 that is 5% of the word, so no
  # turn is searched before 25% or after 75%, and the peaks are read there.
  # (A share of the part read, 12% of the word, would keep them out to 32%
  # and 68%. A share of the part's own first syllable, 20% to 25%, would
  # read them at their tops.)
  tp <- seq(0, 1, length.out = 401)
  fp <- 150 + 60 * exp(-((tp - 0.235) / 0.03)^2) + 60 * exp(-((tp - 0.765) / 0.03)^2) -
    40 * exp(-((tp - 0.5) / 0.12)^2)
  pk <- data.frame(tone = "w", time = tp, f0_predicted = fp)
  attr(pk, "segment_bounds") <- list(w = c(0.25, 0.5, 0.75))
  ptp <- contour_to_levels(pk, start_at = 0.2, end_at = 0.8, turn_margin = 0.2)$point_times[[1]]
  expect_lt(abs(ptp[2] - 0.25), 0.003)
  expect_lt(abs(ptp[length(ptp) - 1] - 0.75), 0.003)
  # At most turn_margin of the part read: a word of one long syllable, as
  # with no syllables known
  attr(pk, "segment_bounds") <- list(w = numeric(0))
  expect_equal(contour_to_levels(pk, start_at = 0.2, end_at = 0.8, turn_margin = 0.2)$point_times,
               {pk0 <- pk; attr(pk0, "segment_bounds") <- NULL
                contour_to_levels(pk0, start_at = 0.2, end_at = 0.8, turn_margin = 0.2)$point_times})
  # A boundary on Start at or End at, give or take the rounding of a mean
  # (6 means of 0.8 give 0.79999999999999993), is on it: the part starts in
  # the next syllable, as with the boundaries exact
  # Syllables of 20%, 30%, 30% and 20% of the word, read from 20% to 80%:
  # the part starts in the second and ends in the third, both 30% long, so
  # with turn_margin 0.2 no turn is searched before 26% or after 74%. The
  # peaks at 23.5% and 76.5% are read there. (Taken from the first and last
  # syllables, 20% long, the margins would end at 24% and 76%.)
  four <- pk; attr(four, "segment_bounds") <- list(w = c(0.2, 0.5, 0.8))
  pt4 <- contour_to_levels(four, start_at = 0.2, end_at = 0.8, turn_margin = 0.2)$point_times[[1]]
  expect_lt(abs(pt4[2] - 0.26), 0.003)
  expect_lt(abs(pt4[length(pt4) - 1] - 0.74), 0.003)
  attr(four, "segment_bounds") <- list(w = c(0.2 + 4e-17, 0.5, rowMeans(matrix(rep(0.8, 6), nrow = 1))))
  expect_lt(attr(four, "segment_bounds")$w[3], 0.8)
  expect_equal(contour_to_levels(four, start_at = 0.2, end_at = 0.8, turn_margin = 0.2)$point_times[[1]],
               pt4)
  # The margin of a contour of one segment is turn_margin of the part read,
  # as in contour_to_chao(): a narrow dip at 19%, read from 10% to 90%,
  # lies past the margin of 8% of the part (18% of the contour)
  dip <- data.frame(tone = "w", time = tp, f0_predicted = 214 - 64 * exp(-((tp - 0.19) / 0.004)^2))
  lvd <- contour_to_levels(dip, start_at = 0.1, end_at = 0.9)
  expect_identical(lvd$refline, "5 1 5")
  expect_identical(nchar(contour_to_chao(dip, start_at = 0.1, end_at = 0.9)$refline), 3L)
  # Bounds that are no boundaries (outside 0 to 1, or not numbers) are left out
  attr(one, "segment_bounds") <- list(w = c(-1, NA, 1.5))
  lv3 <- contour_to_levels(one)
  expect_equal(lv3$point_times, lv1$point_times)
  expect_equal(attr(lv3, "segment_bounds"), list(w = numeric(0)))
})

test_that("compute_mean_contour says where the syllables meet on a time in sequence", {
  # Words of three syllables on syllable_tseq: f0 from 0 to 3 in each token
  mk <- function(tok, tone, n, lo = 0, hi = n) {
    t <- seq(lo, hi, length.out = 10 * n + 1)
    data.frame(token = tok, tone = tone, syllable_tseq = t, f0 = 150 + 20 * sin(t))
  }
  d <- rbind(mk("a1", "A", 3), mk("a2", "A", 3), mk("b1", "B", 2), mk("c1", "C", 1))
  mc <- suppressMessages(compute_mean_contour(d, time = "syllable_tseq"))
  expect_equal(attr(mc, "segment_bounds"), list(A = c(1, 2) / 3, B = 0.5, C = numeric(0)))
  # On syllable_tbound, with the gap kept: each token's boundaries on its own
  # 0-1 axis, from its first f0 to its last, then their mean
  names(d)[3] <- "syllable_tbound"
  d2 <- rbind(transform(mk("a1", "A", 3, lo = 0.2, hi = 2.9), syllable_tbound = syllable_tseq),
              transform(mk("a2", "A", 3, lo = 0, hi = 3), syllable_tbound = syllable_tseq))
  d2$syllable_tseq <- NULL
  mc2 <- suppressMessages(compute_mean_contour(d2, time = "syllable_tbound"))
  expect_equal(attr(mc2, "segment_bounds")$A,
               ((c(1, 2) - 0.2) / 2.7 + c(1, 2) / 3) / 2)
  # The most common number of syllables counts; a tie leaves the tone out
  d3 <- rbind(mk("a1", "A", 3), mk("a2", "A", 3), mk("a3", "A", 2),
              mk("b1", "B", 3), mk("b2", "B", 2))
  mc3 <- suppressMessages(compute_mean_contour(d3, time = "syllable_tseq"))
  expect_equal(attr(mc3, "segment_bounds"), list(A = c(1, 2) / 3))
  # Only tokens whose f0 starts in the first syllable count, so the
  # syllables are numbered from the word's first: a token with no f0 in it
  # spans the other two, and is left out of the count
  d4 <- rbind(mk("a1", "A", 3), mk("a2", "A", 3, lo = 1, hi = 3), mk("a3", "A", 3, lo = 1, hi = 3))
  expect_equal(attr(suppressMessages(compute_mean_contour(d4, time = "syllable_tseq")),
                    "segment_bounds"), list(A = c(1, 2) / 3))
  # With no token's f0 in its first syllable, a tone over more than one
  # has no entry
  d4b <- rbind(mk("a2", "A", 3, lo = 1, hi = 3), mk("b1", "B", 2))
  expect_equal(attr(suppressMessages(compute_mean_contour(d4b, time = "syllable_tseq")),
                    "segment_bounds"), list(B = 0.5))
  # Single syllables as tokens, wherever they are in the word (the second
  # syllables here, from 1 to 2), are one syllable each
  d4s <- rbind(mk("s1", "S", 2, lo = 1, hi = 2), mk("s2", "S", 2, lo = 1, hi = 2), mk("f1", "F", 1))
  expect_equal(attr(suppressMessages(compute_mean_contour(d4s, time = "syllable_tseq")),
                    "segment_bounds"), list(F = numeric(0), S = numeric(0)))
  # A syllable with no f0 in the middle still counts: f0 spans syllables 1 to 3
  mid <- mk("m1", "M", 3); mid <- mid[mid$syllable_tseq <= 1 | mid$syllable_tseq >= 2, ]
  expect_equal(attr(suppressMessages(compute_mean_contour(rbind(mid, mk("m2", "M", 3)),
                                                          time = "syllable_tseq")), "segment_bounds"),
               list(M = c(1, 2) / 3))
  # A token whose last syllable has no f0 spans the first two
  d4c <- rbind(mk("a1", "A", 3, lo = 0, hi = 2), mk("a2", "A", 3, lo = 0, hi = 2), mk("a3", "A", 3))
  expect_equal(attr(suppressMessages(compute_mean_contour(d4c, time = "syllable_tseq")),
                    "segment_bounds"), list(A = 0.5))
  # A time on 0 to 1 has none
  d5 <- transform(mk("a1", "A", 3), time = syllable_tseq / 3)
  expect_null(attr(suppressMessages(compute_mean_contour(d5, time = "time")), "segment_bounds"))
  # contour_to_levels() takes them from the mean contours
  lv <- contour_to_levels(mc)
  expect_equal(attr(lv, "segment_bounds"), attr(mc, "segment_bounds"))
})

test_that("contour_to_levels reads a tone with no syllables known as one, and finds a blank tone's", {
  # Two tones of the same shape, a peak at 6% of a three-syllable word
  t <- seq(0, 1, length.out = 301)
  f0 <- 150 + 60 * exp(-((t - 0.06) / 0.03)^2) - 40 * exp(-((t - 0.5) / 0.15)^2)
  d <- data.frame(tone = rep(c("A", "B"), each = 301), time = rep(t, 2), f0_predicted = rep(f0, 2))
  # B is left out of the attribute, as when its tokens tie on the number of
  # syllables: it is read as one segment, with no turn before 10%
  attr(d, "segment_bounds") <- list(A = c(1, 2) / 3)
  lv <- contour_to_levels(d)
  expect_lt(abs(lv$point_times[[1]][2] - 0.06), 0.003)
  expect_gte(lv$point_times[[2]][2], 0.1 - 1e-9)
  expect_identical(names(attr(lv, "segment_bounds")), "A")
  # A blank tone ("") keeps its syllables, from the attribute and on a
  # sequential axis, and the attribute gives those used
  d$tone[d$tone == "B"] <- ""
  attr(d, "segment_bounds") <- list(A = c(1, 2) / 3, c(1, 2) / 3)
  names(attr(d, "segment_bounds"))[2] <- ""
  lv <- contour_to_levels(d)
  expect_equal(lv$point_times[[2]], lv$point_times[[1]])
  expect_equal(unname(attr(lv, "segment_bounds")), list(c(1, 2) / 3, c(1, 2) / 3))
  sq <- data.frame(tone = d$tone, time = d$time * 3, f0_predicted = d$f0_predicted)
  attr(sq, "time_axis") <- "sequential"
  lvs <- contour_to_levels(sq)
  expect_equal(lvs$point_times[[2]], lvs$point_times[[1]])
  expect_lt(abs(lvs$point_times[[2]][2] - 0.06), 0.003)
})
