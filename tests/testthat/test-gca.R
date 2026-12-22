skip_if_not_installed("lme4")

# Small synthetic dataset that lme4 can fit quickly.
make_gca_data <- function(n_speakers = 4, n_tones = 3, n_items = 5,
                          n_reps = 2, n_frames = 10) {
  set.seed(42)
  out <- expand.grid(
    speaker = paste0("S", seq_len(n_speakers)),
    tone    = paste0("T", seq_len(n_tones)),
    item    = paste0("w", seq_len(n_items)),
    rep     = seq_len(n_reps),
    stringsAsFactors = FALSE
  )
  out$token <- paste(out$speaker, out$tone, out$item, out$rep, sep = "_")

  do.call(rbind, lapply(seq_len(nrow(out)), function(i) {
    row <- out[i, ]
    t   <- seq(0, 1, length.out = n_frames)
    base <- as.numeric(factor(row$tone)) * 30 + 100
    f0  <- base + 20 * t + rnorm(n_frames, sd = 5)
    data.frame(
      speaker = row$speaker, tone = row$tone, item = row$item,
      token = row$token, time = t, f0 = f0,
      stringsAsFactors = FALSE
    )
  }))
}

test_that("fit_gca returns a shinytone_gca object with required fields", {
  df <- make_gca_data()
  fit <- suppressMessages(suppressWarnings(
    fit_gca(df, degree = 2,
            random_intercept_speaker = TRUE, random_slope_speaker = FALSE,
            random_intercept_item = TRUE,    random_slope_item    = FALSE)
  ))
  expect_s3_class(fit, "shinytone_gca")
  expect_true(all(c("model", "formula_str", "poly_coefs", "degree",
                    "col_names") %in% names(fit)))
  expect_equal(fit$degree, 2)
})

test_that("fit_gca display formula uses original column names", {
  df <- make_gca_data()
  fit <- suppressMessages(suppressWarnings(
    fit_gca(df, degree = 2,
            random_slope_speaker = FALSE, random_slope_item = FALSE)
  ))
  expect_match(fit$formula_str, "f0")
  expect_match(fit$formula_str, "tone")
  expect_match(fit$formula_str, "speaker")
  expect_match(fit$formula_str, "item")
  expect_false(grepl("\\.tone", fit$formula_str))   # internal names cleaned
})

test_that("predict_gca returns the expected shape", {
  df <- make_gca_data()
  fit <- suppressMessages(suppressWarnings(
    fit_gca(df, degree = 2,
            random_slope_speaker = FALSE, random_slope_item = FALSE)
  ))
  preds <- predict_gca(fit, n = 50)
  expect_true(all(c("time", "f0_predicted", "tone") %in% names(preds)))
  expect_equal(nrow(preds), 50 * length(unique(df$tone)))
  expect_true(all(preds$time >= 0 & preds$time <= 1))
})

test_that("fit_gca errors on missing columns", {
  df <- make_gca_data()
  expect_error(fit_gca(df, f0 = "nonexistent"), "Column.*not found")
})

test_that("fit_gca errors on invalid degree", {
  df <- make_gca_data()
  expect_error(fit_gca(df, degree = 0), "degree")
  expect_error(fit_gca(df, degree = 4), "degree")
})

test_that("predict_gca rejects non-shinytone_gca input", {
  expect_error(predict_gca(list(model = NULL)), "shinytone_gca")
})

test_that("fit_gca builds the basis on the rows it fits", {
  df <- make_gca_data()
  # Rows lmer() leaves out, inside the tokens: no f0 between two frames, and
  # a frame with f0 but no item. Neither changes any token's first or last
  # time, so the time axis is the same.
  extra <- do.call(rbind, lapply(split(df, df$token), function(d) {
    gap <- d[c(3, 3, 6), ]
    gap$time <- gap$time + c(0.01, 0.02, 0.01)
    gap$f0   <- c(NA, NA, 150)
    gap$item[3] <- NA
    gap
  }))
  padded <- rbind(df, extra)
  padded <- padded[order(padded$token, padded$time), ]
  fit_gca2 <- function(d, ...) suppressMessages(suppressWarnings(
    fit_gca(d, degree = 2, random_slope_speaker = FALSE, ...)))
  fit_df  <- fit_gca2(df)
  fit_pad <- fit_gca2(padded)
  expect_equal(nrow(fit_pad$model@frame), nrow(df))
  expect_equal(fit_pad$poly_coefs, fit_df$poly_coefs, tolerance = 1e-12)
  expect_equal(lme4::fixef(fit_pad$model), lme4::fixef(fit_df$model),
               tolerance = 1e-10)
  expect_equal(predict_gca(fit_pad)$f0_predicted,
               predict_gca(fit_df)$f0_predicted, tolerance = 1e-10)

  # With every row fitted, the basis is the one poly() gives on all rows.
  tn <- suppressMessages(resolve_time_norm(df, "time", "token"))$time_norm
  expect_equal(fit_df$poly_coefs, attr(stats::poly(tn, 2), "coefs"))
})

test_that("fit_gca fits a landmark axis with no time outside the tier", {
  df <- make_gca_data()
  # Each token gets a frame before and after the labelled interval, where
  # the landmark axis has no value; one of them also has no f0.
  lm_df <- do.call(rbind, lapply(split(df, df$token), function(d) {
    out <- d[c(1, seq_len(nrow(d)), nrow(d)), ]
    out$syl_tseq <- c(NA, d$time, NA)
    out$f0[1] <- NA
    out
  }))
  fit_gca2 <- function(d, ...) suppressMessages(suppressWarnings(
    fit_gca(d, time = "syl_tseq", degree = 2, random_slope_speaker = FALSE,
            time_normalised = "yes", ...)))
  fit_na <- NULL
  expect_no_error(fit_na <- fit_gca2(lm_df))
  expect_equal(nrow(fit_na$model@frame), nrow(df))
  fit_in <- fit_gca2(lm_df[!is.na(lm_df$syl_tseq), ])
  expect_equal(lme4::fixef(fit_na$model), lme4::fixef(fit_in$model),
               tolerance = 1e-10)
})

test_that("fit_gca says plainly when too few rows have f0", {
  df <- make_gca_data()
  df$f0[df$time > 0.15] <- NA     # two time points left, a degree 2 curve needs 3
  expect_error(suppressMessages(fit_gca(df, degree = 2)), "Too few rows to fit")
})

test_that("fit_gca keeps rows whose item or speaker is NA when the model has no term for it", {
  skip_if_not_installed("lme4")
  set.seed(11)
  d <- do.call(rbind, lapply(1:40, function(i) {
    tone <- c("T1", "T2")[1 + i %% 2]
    t <- seq(0, 0.2, length.out = 11)
    data.frame(token = paste0("k", i), speaker = paste0("s", 1 + i %% 4),
               item = paste0("w", 1 + i %% 5), tone = tone, time = t,
               f0 = 150 + (tone == "T2") * 200 * t + stats::rnorm(11, sd = 2))
  }))
  fit <- function(x, ...) suppressMessages(suppressWarnings(fit_gca(
    x, f0 = "f0", time = "time", token = "token", tone = "tone",
    speaker = "speaker", item = "item", degree = 2, ...)))
  na_item <- d
  na_item$item[na_item$token %in% c("k3", "k7", "k11")] <- NA
  # No item term: every row is fitted, as with the item filled in.
  a <- fit(na_item, random_intercept_item = FALSE)
  b <- fit(d, random_intercept_item = FALSE)
  expect_identical(nrow(a$model@frame), 440L)
  expect_identical(a$poly_coefs, b$poly_coefs)
  expect_equal(lme4::fixef(a$model), lme4::fixef(b$model))
  # With an item term the rows with no item go, and the basis follows them.
  c2 <- fit(na_item, random_intercept_item = TRUE)
  expect_identical(nrow(c2$model@frame), 407L)
  expect_equal(c2$poly_coefs,
               attr(stats::poly(rep(seq(0, 1, by = 0.1), 37), 2), "coefs"))
  # With no random effect chosen the model gets (1 | item), so they go too.
  e <- fit(na_item, random_intercept_speaker = FALSE, random_slope_speaker = FALSE,
           random_intercept_item = FALSE, random_slope_speaker_tone = FALSE)
  expect_match(e$formula_str, "(1 | item)", fixed = TRUE)
  expect_identical(nrow(e$model@frame), 407L)
  # The same for speaker.
  na_spk <- d
  na_spk$speaker[na_spk$token %in% c("k2", "k5")] <- NA
  f <- fit(na_spk, random_intercept_speaker = FALSE, random_slope_speaker = FALSE,
           random_slope_speaker_tone = FALSE)
  expect_identical(nrow(f$model@frame), 440L)
  g <- fit(na_spk, random_slope_speaker = FALSE)
  expect_identical(nrow(g$model@frame), 418L)
})

test_that("fit_gca on raw time: rows without f0 at the edges change nothing", {
  df  <- make_gca_data()
  pad <- do.call(rbind, lapply(split(df, df$token), function(d) {
    edge <- d[c(1, 1, nrow(d)), ]
    edge$f0   <- NA
    edge$time <- c(-0.2, -0.1, 1.1)
    rbind(edge[1:2, ], d, edge[3, ])
  }))
  fit <- function(d) suppressMessages(suppressWarnings(
    fit_gca(d, degree = 2, random_slope_speaker = FALSE, time_normalised = "no")))
  f_pad <- fit(pad)
  f_f0  <- fit(pad[!is.na(pad$f0), ])
  expect_false(f_pad$time_prenormalised)
  expect_equal(lme4::fixef(f_pad$model), lme4::fixef(f_f0$model), tolerance = 1e-10)
  expect_equal(f_pad$poly_coefs, f_f0$poly_coefs)
  expect_identical(nrow(f_pad$model@frame), nrow(df))
  # Every tone runs from 0 to 1 on the rescaled axis
  expect_equal(f_pad$time_coverage$t_first, rep(0, 3))
  expect_equal(f_pad$time_coverage$t_last, rep(1, 3))
})

test_that("fit_gca reads 0 Hz as no f0, as the time axis does", {
  df <- make_gca_data()
  z  <- df
  inner <- ave(z$time, z$token, FUN = seq_along) %in% c(1, 5, 10)
  z$f0[inner] <- 0              # 0 Hz at both edges and once inside each token
  fit <- function(d) suppressMessages(suppressWarnings(
    fit_gca(d, degree = 2, random_slope_speaker = FALSE, time_normalised = "no")))
  f_z  <- fit(z)
  f_na <- fit(z[z$f0 > 0, ])
  expect_equal(lme4::fixef(f_z$model), lme4::fixef(f_na$model), tolerance = 1e-10)
  expect_identical(nrow(f_z$model@frame), sum(z$f0 > 0))
})

test_that("fit_gca records where each tone's fitted rows start and end", {
  df <- make_gca_data()
  names(df)[names(df) == "time"] <- "time_prop"
  # time_prop is used as it is; T1 has no f0 at its first point
  df$f0[df$tone == "T1" & df$time_prop == 0] <- NA
  fit <- suppressMessages(suppressWarnings(
    fit_gca(df, time = "time_prop", degree = 2, random_slope_speaker = FALSE)))
  expect_true(fit$time_prenormalised)
  cov <- fit$time_coverage
  expect_identical(cov$tone, c("T1", "T2", "T3"))
  expect_equal(cov$t_first, c(1 / 9, 0, 0))
  expect_equal(cov$t_last, c(1, 1, 1))
  pred <- predict_gca(fit, n = 11)
  expect_identical(attr(pred, "time_coverage"), cov)
  expect_equal(range(pred$time), c(0, 1))    # the curve is extrapolated to 0
  old <- fit
  old$time_coverage <- NULL                  # a fit made by an earlier version
  expect_null(attr(predict_gca(old, n = 11), "time_coverage"))
})

test_that("fit_gca's default model has a speaker x tone term", {
  df <- make_gca_data()
  fit <- suppressMessages(suppressWarnings(fit_gca(df, degree = 2)))
  expect_identical(fit$formula_str,
                   paste("f0 ~ (ot1 + ot2) * tone + (1 + ot1 + ot2 | speaker) +",
                         "(1 + ot1 + ot2 | speaker:tone) + (1 | item)"))
  expect_true(fit$speaker_tone)
  expect_null(fit$speaker_tone_note)
  expect_true(".speaker:.tone" %in% names(lme4::getME(fit$model, "flist")))
  # 4 speakers x 3 tones, each with intercept, ot1 and ot2
  expect_identical(dim(lme4::ranef(fit$model)[[".speaker:.tone"]]), c(12L, 3L))
  # The degree sets the slopes, and the user's columns name it
  df3 <- df
  names(df3)[names(df3) == "speaker"] <- "talker"
  names(df3)[names(df3) == "tone"] <- "tone_cat"
  fit3 <- suppressMessages(suppressWarnings(
    fit_gca(df3, speaker = "talker", tone = "tone_cat", degree = 3,
            random_slope_speaker = FALSE)))
  expect_match(fit3$formula_str, "(1 + ot1 + ot2 + ot3 | talker:tone_cat)", fixed = TRUE)
  expect_no_match(fit3$formula_str, ".speaker", fixed = TRUE)
  # Population curves still come out
  expect_equal(nrow(predict_gca(fit, n = 20)), 20 * 3)
})

test_that("random_slope_speaker_tone = FALSE gives the model without the term", {
  df <- make_gca_data()
  fit <- suppressMessages(suppressWarnings(
    fit_gca(df, degree = 2, random_slope_speaker_tone = FALSE)))
  expect_identical(fit$formula_str,
                   "f0 ~ (ot1 + ot2) * tone + (1 + ot1 + ot2 | speaker) + (1 | item)")
  expect_false(fit$speaker_tone)
  expect_null(fit$speaker_tone_note)
  expect_identical(sort(names(lme4::getME(fit$model, "flist"))), c(".item", ".speaker"))
})

test_that("fit_gca leaves speaker x tone out with fewer than 3 speakers, and says so", {
  # The fit and every message it gives (lme4 may add a singular-fit note)
  fit_msgs <- function(...) {
    msgs <- character(0)
    fit <- withCallingHandlers(
      suppressWarnings(fit_gca(..., degree = 2, time_normalised = "no")),
      message = function(m) {
        msgs <<- c(msgs, conditionMessage(m))
        invokeRestart("muffleMessage")
      })
    list(fit = fit, msgs = msgs)
  }
  said <- function(r, x) any(grepl(x, r$msgs, fixed = TRUE))

  # 1 speaker: no other speaker term can be fitted either
  r1 <- fit_msgs(make_gca_data(n_speakers = 1), random_intercept_speaker = FALSE,
                 random_slope_speaker = FALSE)
  note1 <- paste("Speaker \u00d7 tone was left out because the rows the model fits have",
                 "only 1 speaker, and it needs at least 3. Differences in tone shape are",
                 "then tested against how much single f0 samples vary, so p-values will",
                 "look stronger than they are.")
  expect_identical(r1$fit$speaker_tone_note, note1)
  expect_true(said(r1, note1))
  expect_false(r1$fit$speaker_tone)
  expect_identical(r1$fit$formula_str, "f0 ~ (ot1 + ot2) * tone + (1 | item)")
  expect_identical(names(lme4::getME(r1$fit$model, "flist")), ".item")

  # 2 speakers: the other speaker terms stay
  r2 <- fit_msgs(make_gca_data(n_speakers = 2))
  expect_true(said(r2, "only 2 speakers, and it needs at least 3."))
  expect_match(r2$fit$speaker_tone_note, "only 2 speakers, and it needs at least 3.",
               fixed = TRUE)
  expect_false(r2$fit$speaker_tone)
  expect_identical(r2$fit$formula_str,
                   "f0 ~ (ot1 + ot2) * tone + (1 + ot1 + ot2 | speaker) + (1 | item)")

  # Speakers are counted in the rows the model fits: a third speaker with
  # no f0 does not count
  three <- make_gca_data(n_speakers = 3)
  three$f0[three$speaker == "S3"] <- NA
  r3 <- fit_msgs(three)
  expect_true(said(r3, "only 2 speakers"))
  expect_false(r3$fit$speaker_tone)
  expect_identical(r3$fit$counts[["speakers"]], 2L)   # as the note says

  # Asked not to have it: no note and no message about it
  r0 <- fit_msgs(make_gca_data(n_speakers = 2), random_slope_speaker_tone = FALSE)
  expect_null(r0$fit$speaker_tone_note)
  expect_false(said(r0, "Speaker \u00d7 tone"))
})

test_that("speaker x tone alone still drops the rows with no speaker", {
  set.seed(11)
  d <- do.call(rbind, lapply(1:40, function(i) {
    tone <- c("T1", "T2")[1 + i %% 2]
    t <- seq(0, 0.2, length.out = 11)
    data.frame(token = paste0("k", i), speaker = paste0("s", 1 + i %% 4),
               item = paste0("w", 1 + i %% 5), tone = tone, time = t,
               f0 = 150 + (tone == "T2") * 200 * t + stats::rnorm(11, sd = 2))
  }))
  d$speaker[d$token %in% c("k2", "k5")] <- NA
  fit <- function(x, ...) suppressMessages(suppressWarnings(fit_gca(
    x, degree = 2, random_intercept_speaker = FALSE, random_slope_speaker = FALSE, ...)))
  st <- fit(d)
  expect_true(st$speaker_tone)
  expect_identical(st$formula_str,
                   "f0 ~ (ot1 + ot2) * tone + (1 + ot1 + ot2 | speaker:tone) + (1 | item)")
  expect_identical(nrow(st$model@frame), 418L)
  expect_false(anyNA(st$model@frame$.speaker))
  # Only the item term otherwise: the rows with no speaker stay
  expect_identical(nrow(fit(d, random_slope_speaker_tone = FALSE)$model@frame), 440L)
  # Left out (2 speakers here): nothing in the model uses speaker, so the
  # rows with no speaker stay too
  d2 <- d[d$speaker %in% c("s1", "s2") | is.na(d$speaker), ]
  f2 <- fit(d2)
  expect_false(f2$speaker_tone)
  expect_identical(nrow(f2$model@frame), nrow(d2))
})

test_that("fit_gca leaves speaker x tone out when the rows are too few for it", {
  # 3 speakers x 3 tones, one token each with 3 f0 samples: 27 rows, and
  # the term has 27 random effects (3 for each speaker and tone pair), so
  # lme4 would stop. The model without it still fits.
  set.seed(5)
  g <- expand.grid(speaker = paste0("S", 1:3), tone = paste0("T", 1:3),
                   stringsAsFactors = FALSE)
  d <- do.call(rbind, lapply(seq_len(nrow(g)), function(i) {
    t <- c(0, 0.05, 0.1)
    data.frame(token = paste0(g$speaker[i], g$tone[i]), speaker = g$speaker[i],
               tone = g$tone[i], item = paste0("w", g$tone[i]), time = t,
               f0 = 150 + 20 * i + 100 * t + stats::rnorm(3), stringsAsFactors = FALSE)
  }))
  msgs <- character(0)
  fit <- withCallingHandlers(
    suppressWarnings(fit_gca(d)),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    })
  note <- paste("Speaker \u00d7 tone was left out because the rows the model fits have",
                "only 27 f0 samples, and it needs more than 27 (3 for each of the 9",
                "speaker and tone pairs).")
  expect_match(fit$speaker_tone_note, note, fixed = TRUE)
  expect_true(any(grepl(note, msgs, fixed = TRUE)))
  expect_false(fit$speaker_tone)
  expect_identical(fit$formula_str,
                   "f0 ~ (ot1 + ot2) * tone + (1 + ot1 + ot2 | speaker) + (1 | item)")
  # A degree 1 curve has 2 random effects per pair, 18 in all: the term stays
  fit1 <- suppressMessages(suppressWarnings(fit_gca(d, degree = 1)))
  expect_true(fit1$speaker_tone)
  expect_null(fit1$speaker_tone_note)
})

# The fit and every message it gives (lme4 may add a singular-fit note)
gca_fit_msgs <- function(...) {
  msgs <- character(0)
  fit <- withCallingHandlers(
    suppressWarnings(fit_gca(...)),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    })
  list(fit = fit, msgs = sub("\n$", "", msgs))
}

test_that("random_slope_item_tone adds item:tone for items that occur with several tones", {
  # make_gca_data(): every item in every tone, 5 items per tone
  df <- make_gca_data()
  off <- suppressMessages(suppressWarnings(fit_gca(df, degree = 2)))
  expect_false(off$item_tone)
  expect_null(off$item_tone_note)
  expect_no_match(off$formula_str, "item:tone", fixed = TRUE)

  r <- gca_fit_msgs(df, degree = 2, random_slope_item_tone = TRUE)
  fit <- r$fit
  expect_identical(fit$formula_str,
                   paste("f0 ~ (ot1 + ot2) * tone + (1 + ot1 + ot2 | speaker) +",
                         "(1 + ot1 + ot2 | speaker:tone) + (1 | item) +",
                         "(1 + ot1 + ot2 | item:tone)"))
  expect_true(fit$item_tone)
  expect_null(fit$item_tone_note)
  expect_false(any(grepl("Item \u00d7 tone", r$msgs, fixed = TRUE)))
  expect_true(".item:.tone" %in% names(lme4::getME(fit$model, "flist")))
  # 5 items x 3 tones, each with intercept, ot1 and ot2
  expect_identical(dim(lme4::ranef(fit$model)[[".item:.tone"]]), c(15L, 3L))
  expect_equal(nrow(predict_gca(fit, n = 20)), 20 * 3)
  # The degree sets the slopes, and the user's columns name it
  df3 <- df
  names(df3)[names(df3) == "item"] <- "word"
  names(df3)[names(df3) == "tone"] <- "tone_cat"
  fit3 <- suppressMessages(suppressWarnings(
    fit_gca(df3, item = "word", tone = "tone_cat", degree = 3, random_slope_speaker = FALSE,
            random_slope_speaker_tone = FALSE, random_slope_item_tone = TRUE)))
  expect_identical(fit3$formula_str,
                   paste("f0 ~ (ot1 + ot2 + ot3) * tone_cat + (1 | speaker) + (1 | word) +",
                         "(1 + ot1 + ot2 + ot3 | word:tone_cat)"))
  # Item x tone the only term that uses item: the rows with no item go, as
  # with a by-item term. Without it they stay.
  df$item[df$token %in% unique(df$token)[1:2]] <- NA
  no_item <- list(df, degree = 2, random_slope_speaker = FALSE,
                  random_slope_speaker_tone = FALSE, random_intercept_item = FALSE)
  alone <- suppressMessages(suppressWarnings(
    do.call(fit_gca, c(no_item, random_slope_item_tone = TRUE))))
  expect_identical(alone$formula_str,
                   "f0 ~ (ot1 + ot2) * tone + (1 | speaker) + (1 + ot1 + ot2 | item:tone)")
  expect_identical(nrow(alone$model@frame), nrow(df) - 20L)
  expect_false(anyNA(alone$model@frame$.item))
  # lmer() would drop those rows itself; poly() must build its basis
  # without them, which the scale of the time terms shows
  expect_equal(alone$ot_scale, sqrt(nrow(df) - 20 - 1))
  without <- suppressMessages(suppressWarnings(do.call(fit_gca, no_item)))
  expect_identical(without$formula_str, "f0 ~ (ot1 + ot2) * tone + (1 | speaker)")
  expect_identical(nrow(without$model@frame), nrow(df))
})

test_that("fit_gca leaves item x tone out when each item has one tone and a by-item term is in", {
  # Each item carries one tone (15 items, 5 per tone), so item x tone is
  # (1 + ot1 + ot2 | item): by-item slopes
  df <- make_gca_data()
  df$item <- paste(df$tone, df$item, sep = "_")
  one_tone <- paste("Item \u00d7 tone was left out because each item has only one tone in",
                    "the rows the model fits, so item and tone pairs are the same groups as",
                    "items")
  notes <- list(
    # Next to by-item slopes it repeats them
    paste0(one_tone, ". The by-item slopes already give each item its own height and shape."),
    # Next to the by-item intercept only, its intercept repeats that one
    paste0(one_tone, ". The intercept of Item \u00d7 tone would repeat the by-item ",
           "intercept. By-item slopes give each item its own shape."))
  bys <- list(list(random_intercept_item = FALSE, random_slope_item = TRUE),
              list(random_intercept_item = TRUE))
  for (k in 1:2) {
    r <- do.call(gca_fit_msgs, c(list(df, degree = 2, random_slope_speaker = FALSE,
                                      random_slope_item_tone = TRUE), bys[[k]]))
    expect_identical(r$fit$item_tone_note, notes[[k]])
    expect_true(any(r$msgs == notes[[k]]))
    expect_false(r$fit$item_tone)
    expect_no_match(r$fit$formula_str, "item:tone", fixed = TRUE)
  }
  # With no by-item term it is the only item term, and it stays: it is then
  # the same model as by-item slopes
  kept <- gca_fit_msgs(df, degree = 2, random_slope_speaker = FALSE,
                       random_intercept_item = FALSE, random_slope_item_tone = TRUE)
  expect_true(kept$fit$item_tone)
  expect_null(kept$fit$item_tone_note)
  expect_true(endsWith(kept$fit$formula_str, "+ (1 + ot1 + ot2 | item:tone)"))
  slopes <- suppressMessages(suppressWarnings(
    fit_gca(df, degree = 2, random_slope_speaker = FALSE, random_slope_item = TRUE)))
  expect_equal(stats::logLik(kept$fit$model), stats::logLik(slopes$model), tolerance = 1e-6)
})

test_that("fit_gca leaves item x tone out when each tone has one item, and says so", {
  note <- paste("Item \u00d7 tone was left out because each tone has only one item in the",
                "rows the model fits, so item and tone pairs are the same groups as tones.",
                "The tone differences are then those of these items, not of tones in general.")
  # 1 item, in every tone
  one <- make_gca_data(n_items = 1)
  r1 <- gca_fit_msgs(one, degree = 2, random_slope_speaker = FALSE,
                     random_intercept_item = FALSE, random_slope_item_tone = TRUE)
  expect_identical(r1$fit$item_tone_note, note)
  expect_true(any(r1$msgs == note))
  expect_false(r1$fit$item_tone)
  expect_identical(r1$fit$formula_str,
                   "f0 ~ (ot1 + ot2) * tone + (1 | speaker) + (1 + ot1 + ot2 | speaker:tone)")
  # Nothing in the model uses item once it is left out, so the rows with no
  # item stay
  one$item[one$token == one$token[1]] <- NA
  r1na <- gca_fit_msgs(one, degree = 2, random_slope_speaker = FALSE,
                       random_intercept_item = FALSE, random_slope_item_tone = TRUE)
  expect_false(r1na$fit$item_tone)
  expect_identical(nrow(r1na$fit$model@frame), nrow(one))
  # Two items that occur with more than one tone, but one item per tone
  two <- make_gca_data(n_items = 1)
  two$item <- ifelse(two$tone == "T3", "w2", "w1")
  r2 <- gca_fit_msgs(two, degree = 2, random_slope_speaker = FALSE,
                     random_intercept_item = FALSE, random_slope_item_tone = TRUE)
  expect_identical(r2$fit$item_tone_note, note)
  expect_false(r2$fit$item_tone)
  # One word per tone, so each item also has one tone: with a by-item term
  # the note is still this one, since item, item:tone and tone are then the
  # same groups
  per_tone <- make_gca_data(n_items = 1)
  per_tone$item <- paste0("w", per_tone$tone)
  for (by in list(list(random_intercept_item = TRUE), list(random_slope_item = TRUE))) {
    r3 <- do.call(gca_fit_msgs, c(list(per_tone, degree = 2, random_slope_speaker = FALSE,
                                       random_slope_item_tone = TRUE), by))
    expect_identical(r3$fit$item_tone_note, note)
    expect_false(r3$fit$item_tone)
  }
  # Asked not to have it: no note and no message about it
  r0 <- gca_fit_msgs(make_gca_data(n_items = 1), degree = 2, random_slope_speaker = FALSE,
                     random_intercept_item = FALSE)
  expect_null(r0$fit$item_tone_note)
  expect_false(any(grepl("Item \u00d7 tone", r0$msgs, fixed = TRUE)))
})

test_that("fit_gca leaves item x tone out when the rows are too few for it", {
  # 3 items x 3 tones, one token each with 3 f0 samples: 27 rows, and the
  # term has 27 random effects (3 for each item and tone pair), so lme4
  # would stop. The model without it still fits.
  set.seed(6)
  g <- expand.grid(item = paste0("w", 1:3), tone = paste0("T", 1:3),
                   stringsAsFactors = FALSE)
  d <- do.call(rbind, lapply(seq_len(nrow(g)), function(i) {
    t <- c(0, 0.05, 0.1)
    data.frame(token = paste0(g$item[i], g$tone[i]), speaker = "S1", item = g$item[i],
               tone = g$tone[i], time = t,
               f0 = 150 + 20 * i + 100 * t + stats::rnorm(3), stringsAsFactors = FALSE)
  }))
  args <- list(d, random_intercept_speaker = FALSE, random_slope_speaker = FALSE,
               random_slope_speaker_tone = FALSE, random_slope_item_tone = TRUE)
  r <- do.call(gca_fit_msgs, args)
  note <- paste("Item \u00d7 tone was left out because the rows the model fits have only 27",
                "f0 samples, and it needs more than 27 (3 for each of the 9 item and tone",
                "pairs). How an item differs between its tones is then not modelled, so",
                "p-values can look stronger than they are.")
  expect_identical(r$fit$item_tone_note, note)
  expect_true(any(r$msgs == note))
  expect_false(r$fit$item_tone)
  expect_identical(r$fit$formula_str, "f0 ~ (ot1 + ot2) * tone + (1 | item)")
  # A degree 1 curve has 2 random effects per pair, 18 in all: the term stays
  fit1 <- suppressMessages(suppressWarnings(do.call(fit_gca, c(args, degree = 1))))
  expect_true(fit1$item_tone)
  expect_null(fit1$item_tone_note)
  # One tone per item (6 items, 2 per tone): no difference between an
  # item's tones to lose, but each item's shape
  set.seed(6)
  g1 <- data.frame(item = paste0("w", 1:6), tone = rep(paste0("T", 1:3), each = 2),
                   stringsAsFactors = FALSE)
  d1 <- do.call(rbind, lapply(seq_len(nrow(g1)), function(i) {
    t <- c(0, 0.05, 0.1)
    data.frame(token = paste0(g1$item[i], g1$tone[i]), speaker = "S1", item = g1$item[i],
               tone = g1$tone[i], time = t,
               f0 = 150 + 20 * i + 100 * t + stats::rnorm(3), stringsAsFactors = FALSE)
  }))
  r1 <- do.call(gca_fit_msgs, c(list(d1), args[-1], random_intercept_item = FALSE))
  expect_identical(r1$fit$formula_str, "f0 ~ (ot1 + ot2) * tone + (1 | item)")
  expect_identical(r1$fit$item_tone_note,
                   paste("Item \u00d7 tone was left out because the rows the model fits have only",
                         "18 f0 samples, and it needs more than 18 (3 for each of the 6 item and",
                         "tone pairs). Each item's own shape is then not modelled, so p-values",
                         "can look stronger than they are."))
})

test_that("fit_gca brings back a term left out on rows that the final model does not fit", {
  # 3 speakers; S3 has no item. Item x tone narrows the rows to S1 and S2,
  # so speaker x tone fails there, then item x tone fails (one item per
  # tone). Without item x tone, nothing else uses item and S3's rows come
  # back: speaker x tone has 3 speakers and stays.
  d <- make_gca_data(n_speakers = 3, n_items = 1)
  d$item <- paste0("w", d$tone)
  d$item[d$speaker == "S3"] <- NA
  r <- gca_fit_msgs(d, degree = 2, random_slope_speaker = FALSE,
                    random_intercept_item = FALSE, random_slope_item_tone = TRUE)
  expect_true(r$fit$speaker_tone)
  expect_null(r$fit$speaker_tone_note)
  expect_false(any(grepl("Speaker \u00d7 tone", r$msgs, fixed = TRUE)))
  expect_false(r$fit$item_tone)
  expect_match(r$fit$item_tone_note, "each tone has only one item", fixed = TRUE)
  expect_identical(r$fit$counts[["speakers"]], 3L)
  expect_identical(nrow(r$fit$model@frame), nrow(d))
  expect_identical(r$fit$formula_str,
                   "f0 ~ (ot1 + ot2) * tone + (1 | speaker) + (1 + ot1 + ot2 | speaker:tone)")
  # A term that fails on its own rows stays out: with only S1 and S2,
  # speaker x tone is left out as before
  d2 <- d[d$speaker != "S3", ]
  r2 <- gca_fit_msgs(d2, degree = 2, random_slope_speaker = FALSE,
                     random_intercept_item = FALSE, random_slope_item_tone = TRUE)
  expect_false(r2$fit$speaker_tone)
  expect_match(r2$fit$speaker_tone_note, "only 2 speakers", fixed = TRUE)
  expect_false(r2$fit$item_tone)
})

test_that("fit_gca gives a left-out term's reason on the rows it would fit next to the final model", {
  # S1 reads w1 in T1 and w2 in T2; S2's items are NA; no speaker or item
  # intercepts. Speaker x tone is first judged on S1's rows (1 speaker),
  # then Item x tone is left out (one item per tone). Speaker x tone is
  # tried again on the rows it would fit, which hold S1 and S2: still too
  # few, and its note gives those 2 speakers.
  set.seed(2)
  tok <- function(id, spk, tone, item) data.frame(
    token = id, speaker = spk, tone = tone, item = item, time = seq(0, 0.1, length.out = 8),
    f0 = 150 + 20 * (tone == "T2") + stats::rnorm(8, sd = 3), stringsAsFactors = FALSE)
  d <- rbind(
    do.call(rbind, lapply(1:6, function(i)
      tok(paste0("a", i), "S1", c("T1", "T2")[i %% 2 + 1], c("w1", "w2")[i %% 2 + 1]))),
    do.call(rbind, lapply(1:6, function(i)
      tok(paste0("b", i), "S2", c("T1", "T2")[i %% 2 + 1], NA))))
  r <- gca_fit_msgs(d, random_intercept_speaker = FALSE, random_slope_speaker = FALSE,
                    random_intercept_item = FALSE, random_slope_speaker_tone = TRUE,
                    random_slope_item_tone = TRUE)
  expect_false(r$fit$speaker_tone)
  expect_match(r$fit$speaker_tone_note, "have only 2 speakers, and it needs at least 3",
               fixed = TRUE)
  expect_false(r$fit$item_tone)
  expect_match(r$fit$item_tone_note, "each tone has only one item", fixed = TRUE)

  # Each term passes on its own rows, but not together: with Item x tone
  # in, the model would fit only the rows with an item, and those have 2
  # speakers. Speaker x tone is kept, and the note says why Item x tone
  # is not.
  set.seed(1)
  tok1 <- function(id, spk, tone, item, nf) data.frame(
    token = id, speaker = spk, tone = tone, item = item, time = seq(0, 0.1, length.out = nf),
    f0 = 150 + 20 * (tone == "T2") + stats::rnorm(nf, sd = 3), stringsAsFactors = FALSE)
  g <- expand.grid(s = c("S1", "S2"), t = c("T1", "T2"), w = c("w1", "w2"),
                   stringsAsFactors = FALSE)
  d2 <- rbind(
    do.call(rbind, lapply(1:8, function(i) tok1(paste0("a", i), g$s[i], g$t[i], g$w[i], 8))),
    do.call(rbind, lapply(1:4, function(i)
      tok1(paste0("b", i), "S3", c("T1", "T2")[(i %% 2) + 1], NA, 8))),
    do.call(rbind, lapply(1:30, function(i)
      tok1(paste0("c", i), NA, c("T1", "T2")[(i %% 2) + 1], paste0("v", i), 1))))
  r2 <- gca_fit_msgs(d2, random_intercept_speaker = FALSE, random_slope_speaker = FALSE,
                     random_intercept_item = FALSE, random_slope_speaker_tone = TRUE,
                     random_slope_item_tone = TRUE)
  expect_true(r2$fit$speaker_tone)
  expect_false(r2$fit$item_tone)
  expect_identical(r2$fit$item_tone_note,
                   paste("Item \u00d7 tone was left out because with it in, the model would fit",
                         "only the rows with an item, and Speaker \u00d7 tone could not be used",
                         "on those rows."))
  expect_identical(r2$fit$formula_str,
                   "f0 ~ (ot1 + ot2) * tone + (1 + ot1 + ot2 | speaker:tone)")
})

test_that("fit_gca says when the rows have no items for item x tone", {
  d <- make_gca_data()
  d$item <- NA
  r <- gca_fit_msgs(d, degree = 2, random_slope_speaker = FALSE,
                    random_intercept_item = FALSE, random_slope_item_tone = TRUE)
  expect_false(r$fit$item_tone)
  expect_identical(r$fit$item_tone_note,
                   "Item \u00d7 tone was left out because the rows the model fits have no items.")
  expect_identical(nrow(r$fit$model@frame), nrow(d))
})

test_that("fit_gca records a singular fit and counts the rows it fits", {
  # make_gca_data() has no speaker or item variation, so the fit is singular
  expect_true(suppressMessages(suppressWarnings(fit_gca(make_gca_data())))$singular)
  # With speaker, speaker x tone and item variation it is not
  set.seed(7)
  d <- make_gca_data()
  spk  <- stats::setNames(stats::rnorm(4, sd = 15), paste0("S", 1:4))
  pair <- paste(d$speaker, d$tone)
  lv   <- unique(pair)
  st   <- stats::setNames(stats::rnorm(12, sd = 8), lv)
  stsl <- stats::setNames(stats::rnorm(12, sd = 15), lv)
  it   <- stats::setNames(stats::rnorm(5, sd = 6), paste0("w", 1:5))
  d$f0 <- d$f0 + spk[d$speaker] + st[pair] + stsl[pair] * (d$time - 0.5) + it[d$item]
  fit <- suppressMessages(suppressWarnings(fit_gca(d, degree = 1, random_slope_speaker = FALSE)))
  expect_true(fit$speaker_tone)
  expect_false(fit$singular)
  expect_identical(fit$counts, c(observations = 1200L, speakers = 4L, items = 5L,
                                 tokens = 120L, tones = 3L))

  # Counts leave out rows the model does not fit, and NA is not a group:
  # a speaker with no f0, and rows with no speaker that the model keeps
  # (no speaker term)
  d$f0[d$speaker == "S4"] <- NA
  d$speaker[d$token %in% c("S1_T1_w1_1", "S2_T2_w2_1")] <- NA
  fit2 <- suppressMessages(suppressWarnings(
    fit_gca(d, degree = 1, random_intercept_speaker = FALSE, random_slope_speaker = FALSE,
            random_slope_speaker_tone = FALSE)))
  expect_identical(fit2$counts, c(observations = 900L, speakers = 3L, items = 5L,
                                  tokens = 90L, tones = 3L))
})

test_that("fit_gca scales each time term to SD 1, and predict_gca uses the scale", {
  df  <- make_gca_data()
  fit <- suppressMessages(suppressWarnings(
    fit_gca(df, degree = 2, random_slope_speaker = FALSE, random_slope_speaker_tone = FALSE)))
  fr <- fit$model@frame
  n  <- nrow(fr)
  expect_equal(fit$ot_scale, sqrt(n - 1))
  expect_equal(c(stats::sd(fr$ot1), stats::sd(fr$ot2)), c(1, 1))
  # The same model as on the unit-length poly() terms: only the ot
  # coefficients and their SEs change, by ot_scale (with random intercepts
  # only, the fit does not depend on the scale of the fixed effects)
  fr$ot1 <- fr$ot1 / fit$ot_scale
  fr$ot2 <- fr$ot2 / fit$ot_scale
  raw <- lme4::lmer(.f0 ~ (ot1 + ot2) * .tone + (1 | .speaker) + (1 | .item), data = fr,
                    REML = TRUE)
  a <- stats::coef(summary(fit$model))
  b <- stats::coef(summary(raw))
  is_ot <- grepl("ot", rownames(a))
  expect_equal(a[is_ot, 1] * fit$ot_scale, b[is_ot, 1], tolerance = 1e-6)
  expect_equal(a[!is_ot, 1], b[!is_ot, 1], tolerance = 1e-6)
  expect_equal(a[, 3], b[, 3], tolerance = 1e-6)          # t values
  # The curves are those of the unscaled model
  p  <- predict_gca(fit, n = 11)
  nd <- data.frame(.time_norm = p$time, .tone = factor(p$tone, levels = levels(fr$.tone)),
                   .speaker = fr$.speaker[1], .item = fr$.item[1])
  pb <- stats::poly(nd$.time_norm, 2, coefs = fit$poly_coefs)
  nd$ot1 <- pb[, 1]
  nd$ot2 <- pb[, 2]
  expect_equal(p$f0_predicted, unname(stats::predict(raw, newdata = nd, re.form = NA)),
               tolerance = 1e-6)
  # A fit made before the scaling (no ot_scale) predicts on unscaled terms
  old <- fit
  old$ot_scale <- NULL
  old$model <- raw
  expect_equal(predict_gca(old, n = 11)$f0_predicted, p$f0_predicted, tolerance = 1e-6)
})
