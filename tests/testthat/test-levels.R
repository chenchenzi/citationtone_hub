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
