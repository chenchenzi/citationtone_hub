skip_if_not_installed("mgcv")

# Reuse the same toy generator as test-gca.R but inline (testthat files are
# self-contained).
make_gamm_data <- function(n_speakers = 4, n_tones = 3, n_items = 4,
                           n_reps = 2, n_frames = 12) {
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
    f0  <- base + 20 * sin(pi * t) + rnorm(n_frames, sd = 5)
    data.frame(speaker = row$speaker, tone = row$tone, item = row$item,
               token = row$token, time = t, f0 = f0,
               stringsAsFactors = FALSE)
  }))
}

# Items that occur with every tone ("w1"), or with one tone each ("w1_T1")
item_fit <- function(nested = FALSE, ..., smooth_type = "difference", random_smooth = "speaker",
                     use_ar1 = FALSE, data = make_gamm_data()) {
  if (nested) data$item <- paste(data$item, data$tone, sep = "_")
  suppressWarnings(fit_gamm(data, f0 = "f0", time = "time", token = "token", tone = "tone",
                            speaker = "speaker", item = "item", k = 5, smooth_type = smooth_type,
                            random_smooth = random_smooth, use_ar1 = use_ar1, ...))
}

# The definition of the concurvity measures, worked out on the whole model
# matrix: the share of a smooth in the space that all other columns span.
# qr() leaves out the columns that others reproduce.
exact_concurvity <- function(model) {
  X     <- stats::model.matrix(model)
  span  <- function(Z) { q <- qr(Z, tol = 1e-7); qr.Q(q)[, seq_len(q$rank), drop = FALSE] }
  # mgcv's "para" is the intercept alone
  cols  <- c(1, lapply(model$smooth, function(s) s$first.para:s$last.para))
  out   <- vapply(cols, function(i) {
    Xi <- X[, i, drop = FALSE]
    Q  <- span(X[, -i, drop = FALSE])
    f  <- Xi %*% stats::coef(model)[i]
    c(worst    = svd(crossprod(Q, span(Xi)))$d[1]^2,
      observed = sum(crossprod(Q, f)^2) / sum(f^2),
      estimate = sum(crossprod(Q, Xi)^2) / sum(Xi^2))
  }, numeric(3))
  colnames(out) <- c("para", vapply(model$smooth, function(s) s$label, ""))
  out
}

test_that("fit_gamm returns a shinytone_gamm object (separate smooths)", {
  df <- make_gamm_data()
  fit <- suppressMessages(suppressWarnings(
    fit_gamm(df, k = 5, smooth_type = "separate",
             random_smooth = "none",
             random_intercept_speaker = TRUE,
             random_intercept_item    = TRUE,
             use_ar1 = FALSE)
  ))
  expect_s3_class(fit, "shinytone_gamm")
  expect_true(all(c("model", "formula_str", "smooth_type",
                    "random_smooth", "col_names") %in% names(fit)))
  expect_equal(fit$smooth_type, "separate")
})

test_that("fit_gamm handles difference smooths", {
  df <- make_gamm_data()
  fit <- suppressMessages(suppressWarnings(
    fit_gamm(df, k = 5, smooth_type = "difference",
             random_smooth = "none",
             random_intercept_speaker = TRUE,
             random_intercept_item    = TRUE)
  ))
  expect_s3_class(fit, "shinytone_gamm")
  expect_match(fit$formula_str, "tone.ord")
})

test_that("predict_gamm returns the expected shape", {
  df <- make_gamm_data()
  fit <- suppressMessages(suppressWarnings(
    fit_gamm(df, k = 5, smooth_type = "separate",
             random_smooth = "none",
             random_intercept_speaker = TRUE,
             random_intercept_item    = TRUE)
  ))
  preds <- predict_gamm(fit, n = 60)
  expect_true(all(c("time", "f0_predicted", "se", "tone") %in% names(preds)))
  expect_equal(nrow(preds), 60 * length(unique(df$tone)))
})

test_that("fit_gamm errors on missing column", {
  df <- make_gamm_data()
  expect_error(fit_gamm(df, f0 = "nonexistent"), "Column.*not found")
})

test_that("predict_gamm rejects non-shinytone_gamm input", {
  expect_error(predict_gamm(list(model = NULL)), "shinytone_gamm")
})

test_that("diagnose_gamm returns the expected structure", {
  df <- make_gamm_data()
  fit <- suppressMessages(suppressWarnings(
    fit_gamm(df, k = 5, smooth_type = "separate",
             random_smooth = "speaker",
             random_intercept_item = TRUE)
  ))
  diag <- suppressWarnings(diagnose_gamm(fit))

  expect_s3_class(diag, "shinytone_gamm_diag")
  expect_true(all(c("resid_df", "k_check", "concurvity", "acf",
                    "acf_ci", "n", "rho", "use_ar1") %in% names(diag)))

  # Residual frame has one row per fitted observation.
  expect_true(all(c("residual", "fitted", "observed") %in% names(diag$resid_df)))
  expect_equal(nrow(diag$resid_df), nrow(fit$model$model))
  expect_false(any(is.na(diag$resid_df$residual)))

  # ACF band matches n.
  expect_equal(diag$n, nrow(diag$resid_df))
  expect_equal(diag$acf_ci, 1.96 / sqrt(diag$n))
  expect_false(diag$use_ar1)
})

test_that("diagnose_gamm k_check back-maps terms and flags spline smooths", {
  df <- make_gamm_data()
  fit <- suppressMessages(suppressWarnings(
    fit_gamm(df, k = 5, smooth_type = "separate",
             random_smooth = "speaker",
             random_intercept_item = TRUE)
  ))
  diag <- suppressWarnings(diagnose_gamm(fit))

  expect_false(is.null(diag$k_check))
  expect_true(all(c("Smooth", "k_flag") %in% names(diag$k_check)))
  # Internal dotted names are mapped back to the user's columns.
  expect_false(any(grepl("\\.time_norm", diag$k_check$Smooth)))
  expect_true(any(grepl("time", diag$k_check$Smooth)))
  # k_flag is only ever one of the three allowed states.
  expect_true(all(diag$k_check$k_flag %in% c("ok", "low", "na")))
  # The by-speaker random smooth carries a comma, so it is not a spline check.
  rs_row <- diag$k_check[grepl(",", diag$k_check$Smooth), , drop = FALSE]
  if (nrow(rs_row) > 0) expect_true(all(rs_row$k_flag == "na"))
})

test_that("backmap_gamm_terms renames once, so dotted column names stay whole", {
  # Each user name holds another internal name (.item, .tone, .speaker). A
  # rename that searched its own output again gave lexicallexical.tone.ord.
  cn <- list(time = "t.item", tone = "lexical.tone", speaker = "spk.speaker",
             item = "word.item", duration = "dur.tone")
  x <- c("s(.time_norm)", "s(.time_norm):.tone_ordT2", "s(.time_norm):.toneT1",
         "s(.time_norm,.speaker)", "s(.time_norm,.speaker_tone)", "s(.speaker)",
         "s(.item)", "s(.duration)", "te(.time_norm,.duration)", ".tone_ordT2",
         ".toneT2", "(Intercept)", "para", "s(.time_norm,.speaker):.tone_ordT2", NA)
  expect_identical(backmap_gamm_terms(x, cn), c(
    "s(t.item)", "s(t.item):lexical.tone.ordT2", "s(t.item):lexical.toneT1",
    "s(t.item,spk.speaker)", "s(t.item,spk.speaker.lexical.tone)", "s(spk.speaker)",
    "s(word.item)", "s(dur.tone)", "te(t.item,dur.tone)", "lexical.tone.ordT2",
    "lexical.toneT2", "(Intercept)", "para", "s(t.item,spk.speaker):lexical.tone.ordT2", NA))
  # Plain names read as before. With no duration column, .duration stays.
  plain <- list(time = "time", tone = "tone", speaker = "speaker", item = "item")
  expect_identical(backmap_gamm_terms(c("s(.time_norm):.tone_ordT2", "s(.speaker)", "s(.duration)"),
                                      plain),
                   c("s(time):tone.ordT2", "s(speaker)", "s(.duration)"))
  expect_identical(backmap_gamm_terms(character(0), plain), character(0))
})

test_that("diagnose_gamm names dotted tone and speaker columns once", {
  df <- make_gamm_data()
  names(df)[names(df) == "tone"]    <- "lexical.tone"
  names(df)[names(df) == "speaker"] <- "spk.speaker"
  fit <- suppressMessages(suppressWarnings(
    fit_gamm(df, tone = "lexical.tone", speaker = "spk.speaker", k = 5,
             smooth_type = "difference", random_smooth = "speaker_tone")
  ))
  diag <- suppressWarnings(diagnose_gamm(fit))
  expect_identical(diag$k_check$Smooth,
                   c("s(time)", "s(time):lexical.tone.ordT2", "s(time):lexical.tone.ordT3",
                     "s(time,spk.speaker.lexical.tone)", "s(item)"))
  if (!is.null(diag$concurvity))
    expect_identical(names(diag$concurvity)[-1], c("para", diag$k_check$Smooth))
})

test_that("diagnose_gamm carries AR1 information through", {
  df <- make_gamm_data()
  fit <- suppressMessages(suppressWarnings(
    fit_gamm(df, k = 5, smooth_type = "separate",
             random_smooth = "none",
             random_intercept_item = TRUE, use_ar1 = TRUE)
  ))
  diag <- suppressWarnings(diagnose_gamm(fit))
  expect_true(diag$use_ar1)
  expect_true(is.numeric(diag$rho))
})

test_that("diagnose_gamm ACF is per token, and AR1-whitened when applicable", {
  # Data with genuine within-token AR(1) noise so an AR1 correction is real.
  set.seed(99)
  base <- expand.grid(speaker = paste0("S", 1:5), tone = paste0("T", 1:2),
                      item = paste0("w", 1:4), rep = 1:2, stringsAsFactors = FALSE)
  base$token <- paste(base$speaker, base$tone, base$item, base$rep, sep = "_")
  n_fr <- 20
  df <- do.call(rbind, lapply(seq_len(nrow(base)), function(i) {
    r <- base[i, ]; t <- seq(0, 1, length.out = n_fr)
    e <- numeric(n_fr); e[1] <- rnorm(1)
    for (j in 2:n_fr) e[j] <- 0.6 * e[j - 1] + rnorm(1)
    f0 <- as.numeric(factor(r$tone)) * 30 + 100 + 15 * sin(pi * t) + 4 * e
    data.frame(speaker = r$speaker, tone = r$tone, item = r$item,
               token = r$token, time = t, f0 = f0, stringsAsFactors = FALSE)
  }))

  # No AR1: grouped ACF, not whitened, exposes the autocorrelation.
  fit0  <- suppressWarnings(fit_gamm(df, k = 6, smooth_type = "separate",
                                     random_smooth = "none",
                                     random_intercept_item = TRUE))
  diag0 <- suppressWarnings(diagnose_gamm(fit0))
  expect_true(diag0$acf_grouped)
  expect_false(diag0$acf_whitened)
  expect_equal(diag0$acf$acf[1], 1)                 # lag 0 is 1 by construction
  expect_gt(diag0$acf$acf[2], 0.2)                  # lag-1 autocorrelation present

  # AR1: whitened per-token ACF should pull the lag-1 autocorrelation toward 0,
  # i.e. the panel can now confirm the correction worked.
  fit1  <- suppressWarnings(fit_gamm(df, k = 6, smooth_type = "separate",
                                     random_smooth = "none",
                                     random_intercept_item = TRUE, use_ar1 = TRUE))
  diag1 <- suppressWarnings(diagnose_gamm(fit1))
  expect_true(diag1$acf_whitened)
  expect_lt(abs(diag1$acf$acf[2]), 0.15)            # near white noise after whitening
  expect_lt(abs(diag1$acf$acf[2]), diag0$acf$acf[2])
})

test_that("fit_gamm estimates AR1 rho per token, not from the flat concatenation", {
  df <- make_gamm_data()
  fit_ar1 <- suppressMessages(suppressWarnings(
    fit_gamm(df, k = 5, smooth_type = "separate", random_smooth = "none",
             random_intercept_item = TRUE, use_ar1 = TRUE)
  ))
  # The stored rho must equal the within-token lag-1 autocorrelation of the
  # initial (no-AR1) fit's residuals: the per-token grouped estimate.
  fit0 <- suppressMessages(suppressWarnings(
    fit_gamm(df, k = 5, smooth_type = "separate", random_smooth = "none",
             random_intercept_item = TRUE, use_ar1 = FALSE)
  ))
  r0  <- stats::resid(fit0$model)
  tok <- as.character(fit0$data_for_predict$.token)
  if (!is.null(fit0$model$na.action)) tok <- tok[-as.integer(fit0$model$na.action)]
  rho_grouped <- grouped_acf(r0, tok, max_lag = 1)$acf[2]

  expect_equal(fit_ar1$rho, rho_grouped, tolerance = 1e-8)
  expect_true(fit_ar1$rho > -1 && fit_ar1$rho < 1)
})

# Rows without f0 at both edges of every token, as a track over padded
# audio has for silence or a voiceless consonant.
pad_edges <- function(df) {
  do.call(rbind, lapply(split(df, df$token), function(d) {
    edge <- d[c(1, 1, nrow(d)), ]
    edge$f0   <- NA
    edge$time <- c(-0.2, -0.1, 1.1)
    rbind(edge[1:2, ], d, edge[3, ])
  }))
}

test_that("fit_gamm starts the AR1 correction on each token's first row with f0", {
  df <- make_gamm_data()
  pad <- pad_edges(df)
  pad$tn <- resolve_time_norm(pad, "time", "token", f0 = "f0")$time_norm
  fit_ar1 <- function(d, ...) suppressMessages(suppressWarnings(
    fit_gamm(d, k = 5, smooth_type = "separate", random_smooth = "none",
             random_intercept_item = TRUE, use_ar1 = TRUE, ...)))
  fit_pad <- fit_ar1(pad)
  mf <- fit_pad$model$model
  ar_start <- mf[[grep("AR.start", names(mf), fixed = TRUE)]]
  expect_equal(sum(ar_start), length(unique(df$token)))
  # ... each on its token's first row with f0
  tok <- as.character(fit_pad$data_for_predict$.token)[-as.integer(fit_pad$model$na.action)]
  expect_identical(which(ar_start), which(!duplicated(tok)))

  # The same fit as on the rows with f0 alone, on the same time axis.
  fit_f0 <- fit_ar1(pad[!is.na(pad$f0), ], time = "tn", time_normalised = "yes")
  expect_equal(fit_pad$rho, fit_f0$rho, tolerance = 1e-8)
  expect_equal(predict_gamm(fit_pad)$f0_predicted,
               predict_gamm(fit_f0)$f0_predicted, tolerance = 1e-6)
})

test_that("fit_gamm starts the AR1 correction after a first row without f0 on a column used as it is", {
  # On raw time, the edge rows without f0 get no time and sort last, so each
  # token's first row has f0 anyway. A 0-1 column used as it is keeps them
  # first: here each token's first row has no f0, and bam() leaves it out.
  df <- make_gamm_data()
  names(df)[names(df) == "time"] <- "time_prop"
  df$f0[!duplicated(df$token)] <- NA
  fit_ar1 <- function(d) suppressMessages(suppressWarnings(
    fit_gamm(d, time = "time_prop", time_normalised = "yes", k = 5,
             smooth_type = "separate", random_smooth = "none",
             random_intercept_item = TRUE, use_ar1 = TRUE)))
  fit_na <- fit_ar1(df)
  expect_true(fit_na$time_prenormalised)
  mf <- fit_na$model$model
  ar_start <- mf[[grep("AR.start", names(mf), fixed = TRUE)]]
  expect_equal(sum(ar_start), length(unique(df$token)))
  tok <- as.character(fit_na$data_for_predict$.token)[-as.integer(fit_na$model$na.action)]
  expect_identical(which(ar_start), which(!duplicated(tok)))

  # The same fit as on the rows with f0 alone
  fit_f0 <- fit_ar1(df[!is.na(df$f0), ])
  expect_equal(fit_na$rho, fit_f0$rho, tolerance = 1e-8)
  expect_equal(predict_gamm(fit_na)$f0_predicted,
               predict_gamm(fit_f0)$f0_predicted, tolerance = 1e-6)
})

test_that("fit_gamm predicts a sequential axis over the part with f0", {
  df <- make_gamm_data(n_frames = 21)
  # Two syllables per token, end to end; no f0 before 0.19 on the axis. A
  # _tseq made elsewhere: one from normalise_time_landmarks() has no row
  # without f0 at its edges, as its first f0 is at 0.
  two <- do.call(rbind, lapply(split(df, df$token), function(d) {
    d2 <- d
    d2$time <- d$time + 1
    out <- rbind(d, d2)
    out$f0[out$time < 0.19] <- NA
    out
  }))
  names(two)[names(two) == "time"] <- "syl_tseq"
  fit <- suppressMessages(suppressWarnings(
    fit_gamm(two, time = "syl_tseq", k = 5, random_smooth = "none")))
  expect_equal(fit$time_range, c(0.2, 2), tolerance = 1e-8)
  expect_equal(fit$n_segments, 2L)
  expect_gte(min(predict_gamm(fit, n = 50)$time), 0.2 - 1e-8)
})

test_that("fit_gamm counts segments over the rows it fits", {
  df <- make_gamm_data(n_frames = 21)
  # A second segment after each syllable, with no f0 at all: a _tseq made
  # elsewhere, since normalise_time_landmarks() leaves such a segment NA
  two <- do.call(rbind, lapply(split(df, df$token), function(d) {
    d2 <- d
    d2$time <- d$time + 1
    d2$f0   <- NA
    rbind(d, d2)
  }))
  names(two)[names(two) == "time"] <- "syl_tseq"
  fit <- NULL
  expect_message(
    fit <- suppressWarnings(
      fit_gamm(two, time = "syl_tseq", k = 5, random_smooth = "none")),
    "(0 to 1)", fixed = TRUE)
  expect_equal(fit$n_segments, 1L)
  expect_equal(fit$time_range, c(0, 1), tolerance = 1e-8)
  expect_equal(attr(predict_gamm(fit, n = 20), "n_segments"), 1L)
})

test_that("raw time: rows without f0 at the edges change nothing", {
  df  <- make_gamm_data()
  pad <- pad_edges(df)
  fit <- function(d) suppressMessages(suppressWarnings(
    fit_gamm(d, k = 5, random_smooth = "none")))
  fit_pad <- fit(pad)
  expect_false(fit_pad$time_prenormalised)
  expect_equal(predict_gamm(fit_pad)$f0_predicted,
               predict_gamm(fit(pad[!is.na(pad$f0), ]))$f0_predicted,
               tolerance = 1e-6)
  expect_equal(predict_gamm(fit_pad)$f0_predicted,
               predict_gamm(fit(df))$f0_predicted, tolerance = 1e-6)
  cov <- fit_pad$time_coverage
  expect_identical(cov$tone, c("T1", "T2", "T3"))
  expect_equal(cov$t_first, rep(0, 3))
  expect_equal(cov$t_last, rep(1, 3))
  expect_identical(attr(predict_gamm(fit_pad), "time_coverage"), cov)
  # On time_prop used as it is, a tone with no f0 at its first point stops short
  tp <- df
  names(tp)[names(tp) == "time"] <- "time_prop"
  tp$f0[tp$tone == "T2" & tp$time_prop == 0] <- NA
  cov_tp <- suppressMessages(suppressWarnings(
    fit_gamm(tp, time = "time_prop", k = 5, random_smooth = "none")))$time_coverage
  expect_equal(cov_tp$t_first, c(0, 1 / 11, 0))
})

test_that("fit_gamm reads 0 Hz as no f0, as the time axis does", {
  df <- make_gamm_data()
  z  <- df
  z$f0[ave(z$time, z$token, FUN = seq_along) %in% c(1, 6, 12)] <- 0
  # "no": by value alone, removing the edge rows would change the decision
  fit <- function(d) suppressMessages(suppressWarnings(
    fit_gamm(d, k = 5, random_smooth = "none", time_normalised = "no")))
  f_z <- fit(z)
  expect_equal(predict_gamm(f_z)$f0_predicted,
               predict_gamm(fit(z[z$f0 > 0, ]))$f0_predicted, tolerance = 1e-6)
  expect_equal(nrow(f_z$model$model), sum(z$f0 > 0))
  # AR1 starts on each token's first row with f0 above 0
  f_ar <- suppressMessages(suppressWarnings(
    fit_gamm(z, k = 5, random_smooth = "none", use_ar1 = TRUE,
             time_normalised = "no")))
  st <- f_ar$data_for_predict$.start_event
  expect_equal(sum(st), length(unique(z$token)))
  expect_true(all(f_ar$data_for_predict$.f0[st] > 0))
})

# Disyllabic tokens with syllable landmark columns: syllable 1's f0 runs
# 0.05-0.20 s and syllable 2's 0.25-0.40 s, with rows without f0 at the
# token's edges and on both sides of the boundary at 0.22 s.
make_syllable_data <- function() {
  df <- make_gamm_data()
  do.call(rbind, lapply(split(df, df$token), function(d) {
    s1 <- d
    s1$time <- 0.05 + 0.15 * d$time
    s2 <- d
    s2$time <- 0.25 + 0.15 * d$time
    s2$f0   <- d$f0 + 40 * d$time
    gap <- d[rep(1, 5), ]
    gap$f0   <- NA
    gap$time <- c(0.01, 0.03, 0.21, 0.23, 0.43)
    out <- rbind(s1, s2, gap)
    out <- out[order(out$time), ]
    out$syllable_i     <- ifelse(out$time < 0.22, 1L, 2L)
    out$syllable_start <- ifelse(out$time < 0.22, 0, 0.22)
    out$syllable_end   <- ifelse(out$time < 0.22, 0.22, 0.45)
    out
  }))
}

test_that("fit_gamm on a <tier>_tseq from normalise_time_landmarks()", {
  syl <- normalise_time_landmarks(make_syllable_data(), "time", "syllable")
  fit <- function(d) suppressMessages(suppressWarnings(
    fit_gamm(d, time = "syllable_tseq", k = 8, random_smooth = "none")))
  f_all <- fit(syl)
  expect_equal(f_all$time_axis, "sequential")
  expect_equal(f_all$time_range, c(0, 2))
  expect_equal(f_all$n_segments, 2L)
  f_f0 <- fit(syl[!is.na(syl$f0), ])
  expect_equal(predict_gamm(f_all)$f0_predicted, predict_gamm(f_f0)$f0_predicted,
               tolerance = 1e-8)
  # The two rows at each boundary keep their order in the data: syllable
  # 1's last f0, then syllable 2's first
  dp <- f_all$data_for_predict
  at1 <- dp[which(dp$.time_norm == 1), ]
  expect_equal(nrow(at1), 2L * length(unique(syl$token)))
  expect_identical(at1$syllable_i, rep(1:2, length(unique(syl$token))))
  shuffled <- syl[rev(seq_len(nrow(syl))), ]
  dp2 <- fit(shuffled)$data_for_predict
  expect_identical(dp2$syllable_i[which(dp2$.time_norm == 1)],
                   rep(2:1, length(unique(syl$token))))
})

test_that("fit_gamm keeps a <tier>_tbound on its own scale", {
  syl <- normalise_time_landmarks(make_syllable_data(), "time", "syllable")
  # 0 at the first f0 (0.05 s), 1 at the boundary (0.22 s), 2 at the last
  # f0 (0.40 s); the rows without f0 at 0.21 and 0.23 s keep their place
  k <- !is.na(syl$f0)
  expect_equal(range(syl$syllable_tbound[k]), c(0, 2))
  expect_equal(unique(syl$syllable_tbound[syl$time == 0.21]), 1 - 0.01 / 0.17)
  expect_equal(unique(syl$syllable_tbound[syl$time == 0.23]), 1 + 0.01 / 0.18)
  fit <- function(d) suppressWarnings(
    fit_gamm(d, time = "syllable_tbound", k = 8, random_smooth = "none"))
  f_all <- NULL
  expect_message(f_all <- fit(syl), "(0 to 2)", fixed = TRUE)
  expect_equal(f_all$time_axis, "sequential")
  expect_identical(f_all$data_for_predict$.time_norm,
                   f_all$data_for_predict$syllable_tbound)
  expect_equal(f_all$time_range, c(0, 2))
  expect_equal(f_all$n_segments, 2L)
  pr <- predict_gamm(f_all, n = 41)
  expect_equal(range(pr$time), c(0, 2))
  # The same fit with the rows without f0 removed
  f_f0 <- suppressMessages(fit(syl[k, ]))
  expect_equal(pr$f0_predicted, predict_gamm(f_f0, n = 41)$f0_predicted,
               tolerance = 1e-8)
  # "no" still rescales it per token, to 0-1
  f_no <- suppressMessages(suppressWarnings(
    fit_gamm(syl, time = "syllable_tbound", k = 8, random_smooth = "none",
             time_normalised = "no")))
  expect_equal(f_no$time_axis, "unit")
})

test_that("grouped_acf restarts the whitening at the starts it is given", {
  set.seed(3)
  res <- rnorm(30)
  tok <- rep(c("a", "b", "c"), each = 10)
  expect_equal(grouped_acf(res, tok, rho = 0.5, starts = !duplicated(tok)),
               grouped_acf(res, tok, rho = 0.5))
  one <- grouped_acf(res, tok, rho = 0.5, starts = rep(FALSE, 30))
  expect_false(isTRUE(all.equal(one, grouped_acf(res, tok, rho = 0.5))))
  # Without a rho there is nothing to whiten, so the starts do not matter.
  expect_equal(grouped_acf(res, tok, starts = rep(FALSE, 30)),
               grouped_acf(res, tok))
})

test_that("diagnose_gamm whitens along the model's AR starts", {
  df <- make_gamm_data()
  # Rows without f0 at the start of every token
  pad <- do.call(rbind, lapply(split(df, df$token), function(d) {
    edge <- d[c(1, 1), ]
    edge$f0   <- NA
    edge$time <- c(-0.2, -0.1)
    rbind(edge, d)
  }))
  fit <- suppressMessages(suppressWarnings(
    fit_gamm(pad, k = 5, smooth_type = "separate", random_smooth = "none",
             random_intercept_item = TRUE, use_ar1 = TRUE)))
  res <- as.numeric(stats::residuals(fit$model, type = "deviance"))
  tok <- as.character(fit$data_for_predict$.token)[-as.integer(fit$model$na.action)]
  # One start per token, on its first fitted row, so the whitening restarts
  # at each token.
  diag <- suppressWarnings(diagnose_gamm(fit))
  expect_true(diag$acf_whitened)
  expect_equal(diag$acf, grouped_acf(res, tok, rho = fit$rho))

  # A model whose starts were lost (they sat on rows bam() left out) was
  # whitened as one series, and the diagnostics follow it.
  lost <- fit
  lost$model$model[["(AR.start)"]] <- rep(FALSE, length(res))
  diag_lost <- suppressWarnings(diagnose_gamm(lost))
  expect_equal(diag_lost$acf,
               grouped_acf(res, tok, rho = fit$rho, starts = rep(FALSE, length(res))))
  expect_false(isTRUE(all.equal(diag_lost$acf, diag$acf)))
})

test_that("fit_gamm puts an AR start on every token of f0_long.csv", {
  skip_on_cran()
  path <- test_path("..", "..", "test", "f0_long.csv")
  skip_if_not(file.exists(path), "test/f0_long.csv not found")
  fl <- zero_hz_to_na(utils::read.csv(path, encoding = "UTF-8",
                                      stringsAsFactors = FALSE))
  # Every token starts and ends with rows without f0. Speaker and the
  # repetition number are read from the token ID; the repetition stands in
  # for tone, since any grouping will do for the AR starts.
  fl$speaker <- sub("^([A-Za-z]+[0-9]+).*$", "\\1", fl$token, perl = TRUE)
  fl$tone    <- paste0("R", sub("^.*?([0-9]+)s[0-9.]+$", "\\1", fl$token,
                                perl = TRUE))
  fl$item    <- fl$token
  fit <- suppressMessages(suppressWarnings(
    fit_gamm(fl, k = 5, random_smooth = "none", random_intercept_speaker = TRUE,
             random_intercept_item = FALSE, use_ar1 = TRUE)))
  ar_start <- fit$model$model[["(AR.start)"]]
  expect_equal(length(unique(fl$token)), 1853L)
  expect_equal(nrow(fit$model$model), sum(!is.na(fl$f0)))
  expect_equal(sum(ar_start), 1853L)
})

test_that("diagnose_gamm falls back to a plain ACF without token grouping", {
  df  <- make_gamm_data()
  fit <- suppressMessages(suppressWarnings(
    fit_gamm(df, k = 5, smooth_type = "separate",
             random_smooth = "none", random_intercept_item = TRUE)
  ))
  fit$data_for_predict$.token <- NULL   # remove the grouping key
  diag <- suppressWarnings(diagnose_gamm(fit))
  expect_false(diag$acf_grouped)
  expect_true(all(c("lag", "acf") %in% names(diag$acf)))
})

test_that("diagnose_gamm rejects non-shinytone_gamm input", {
  expect_error(diagnose_gamm(list(model = NULL)), "shinytone_gamm")
})

# make_gamm_data() with one duration per token, `dur`, which tilts T2's
# contour: up for a long token, down for a short one.
make_duration_data <- function(...) {
  df <- make_gamm_data(...)
  set.seed(11)
  toks <- unique(df$token)
  dur  <- stats::setNames(round(stats::runif(length(toks), 0.12, 0.36), 4), toks)
  df$dur <- unname(dur[df$token])
  t2 <- df$tone == "T2"
  df$f0[t2] <- df$f0[t2] + 200 * (df$dur[t2] - 0.24) * (df$time[t2] - 0.5)
  df
}

fit_dur <- function(df, ...) suppressMessages(suppressWarnings(
  fit_gamm(df, k = 5, duration = "dur", ...)))

# Each tone's median over its tokens, one duration per token
dur_medians <- function(df) {
  tok <- df[!duplicated(df$token), ]
  vapply(split(tok$dur, factor(tok$tone)), stats::median, numeric(1))
}

test_that("concurvity is mgcv's, without the whole model matrix in memory", {
  df <- make_duration_data()
  # No random terms: no smooth is a copy of others, so the values are exact
  fit <- fit_dur(df, smooth_type = "difference", random_smooth = "none",
                 random_intercept_speaker = FALSE, random_intercept_item = FALSE,
                 duration_by_tone = TRUE)
  full <- mgcv::concurvity(fit$model, full = TRUE)
  expect_equal(gamm_concurvity(fit$model), full, tolerance = 1e-6)
  diag <- diagnose_gamm(fit)
  expect_identical(diag$concurvity$Measure, c("worst", "observed", "estimate"))
  expect_equal(unname(as.matrix(diag$concurvity[-1])), unname(full), tolerance = 1e-6)

  # R stands for the whole model matrix X: R'R is X'X, with every kind of
  # random smooth, with AR1, with a speaker who lacks a tone, with rows
  # without f0 and with the rows in small blocks
  df$f0[c(3, 40, 41)] <- NA
  df <- df[!(df$speaker == "S1" & df$tone == "T2"), ]
  for (rs in c("none", "speaker", "speaker_by_tone", "ref_diff", "speaker_tone")) {
    fit <- fit_dur(df, smooth_type = "difference", random_smooth = rs,
                   random_intercept_speaker = FALSE, duration_by_tone = TRUE,
                   use_ar1 = rs == "ref_diff")
    X <- stats::model.matrix(fit$model)
    for (size in c(5000, 50)) {
      R <- gamm_model_r(fit$model, max_rows = size)
      expect_identical(dim(R), rep(ncol(X), 2))
      expect_equal(crossprod(R), crossprod(X), tolerance = 1e-10, ignore_attr = TRUE,
                   info = paste(rs, size))
    }
    # The smooths overlap completely here, so mgcv's values move with the
    # order of the rows. The table is the same to about that much.
    full <- tryCatch(mgcv::concurvity(fit$model, full = TRUE), error = function(e) NULL)
    ours <- gamm_concurvity(fit$model)
    if (!is.null(full)) {
      expect_identical(dimnames(ours), dimnames(full))
      expect_lt(max(abs(ours - full)), 0.15, label = rs)
    }
    expect_equal(ours, exact_concurvity(fit$model), tolerance = 1e-6, info = rs)
  }
})

test_that("concurvity is given with by-item smooths, and not moved by the row order", {
  skip_if_not_installed("mgcv")
  d <- make_gamm_data()
  # As [ma] in the sample data, one item lacks a tone: its columns in that
  # tone's smooth are all 0, where mgcv::concurvity() stops
  d <- d[!(d$item == "w1" & d$tone == "T3"), ]
  for (st in c("difference", "separate")) {
    fit <- item_fit(random_smooth_item = "ref_diff", random_smooth = "ref_diff", smooth_type = st, data = d)
    X <- stats::model.matrix(fit$model)
    expect_gt(sum(colSums(X != 0) == 0), 0)
    expect_error(mgcv::concurvity(fit$model, full = TRUE), "singular")
    ours <- gamm_concurvity(fit$model)
    expect_equal(ours, exact_concurvity(fit$model), tolerance = 1e-6, info = st)
    expect_true(all(ours >= 0 & ours <= 1 + 1e-8))
    expect_identical(ncol(diagnose_gamm(fit)$concurvity), length(fit$model$smooth) + 2L)

    # The model matrix of the same model with its rows in another order
    other <- fit$model
    set.seed(1)
    other$model <- other$model[sample(nrow(other$model)), ]
    expect_equal(gamm_concurvity(other), ours, tolerance = 1e-6, info = st)
  }
})

test_that("concurvity is given for one speaker, when an item lacks a tone", {
  skip_if_not_installed("mgcv")
  # Without a speaker term, the only columns outside the item blocks are those
  # that are all 0
  d <- make_gamm_data()
  d <- d[d$speaker == d$speaker[1], ]
  for (nested in c(FALSE, TRUE)) for (choice in c("item_by_tone", "ref_diff")) {
    fit <- suppressMessages(item_fit(
      nested = nested, random_smooth = "none", random_intercept_speaker = FALSE, random_smooth_item = choice,
      data = d[!(d$item == "w1" & d$tone == "T3"), ]))
    k <- diagnose_gamm(fit)$concurvity
    expect_identical(ncol(k), length(fit$model$smooth) + 2L)
    expect_equal(gamm_concurvity(fit$model), exact_concurvity(fit$model), tolerance = 1e-4,
                 info = paste(nested, choice))
  }
})

test_that("fit_gamm with duration_by_tone adds duration terms by tone", {
  df <- make_duration_data()
  f_diff <- fit_dur(df, smooth_type = "difference", random_smooth = "none",
                    duration_by_tone = TRUE)
  labels <- vapply(f_diff$model$smooth, function(s) s$label, character(1))
  expect_identical(labels, c(
    "s(.time_norm)", "s(.time_norm):.tone_ordT2", "s(.time_norm):.tone_ordT3",
    "s(.duration)", "s(.duration):.tone_ordT2", "s(.duration):.tone_ordT3",
    "ti(.time_norm,.duration)", "ti(.time_norm,.duration):.tone_ordT2",
    "ti(.time_norm,.duration):.tone_ordT3", "s(.speaker)", "s(.item)"))
  expect_true(f_diff$duration_by_tone)
  # ti() takes the time smooth's basis and k for time, and "cr" with k = 5
  # for duration
  ti_sm <- f_diff$model$smooth[[which(labels == "ti(.time_norm,.duration)")]]
  expect_identical(vapply(ti_sm$margin, function(m) class(m)[1], ""),
                   c("tprs.smooth", "cr.smooth"))
  expect_identical(vapply(ti_sm$margin, function(m) as.integer(m$bs.dim), 1L), c(5L, 5L))
  expect_identical(f_diff$formula_str, paste0(
    'f0 ~ tone.ord + s(time, k = 5, bs = "tp") + s(time, by = tone.ord, k = 5, bs = "tp")',
    ' + s(dur) + s(dur, by = tone.ord)',
    ' + ti(time, dur, k = c(5, 5), bs = c("tp", "cr"))',
    ' + ti(time, dur, by = tone.ord, k = c(5, 5), bs = c("tp", "cr"))',
    ' + s(speaker, bs = "re") + s(item, bs = "re")'))
  expect_equal(f_diff$duration_median, dur_medians(df))

  f_sep <- fit_dur(df, smooth_type = "separate", random_smooth = "none", bs = "cr",
                   duration_by_tone = TRUE)
  expect_identical(vapply(f_sep$model$smooth, function(s) s$label, character(1)), c(
    "s(.time_norm):.toneT1", "s(.time_norm):.toneT2", "s(.time_norm):.toneT3",
    "s(.duration):.toneT1", "s(.duration):.toneT2", "s(.duration):.toneT3",
    "ti(.time_norm,.duration):.toneT1", "ti(.time_norm,.duration):.toneT2",
    "ti(.time_norm,.duration):.toneT3", "s(.speaker)", "s(.item)"))
  expect_identical(f_sep$formula_str, paste0(
    'f0 ~ tone + s(time, by = tone, k = 5, bs = "cr") + s(dur, by = tone)',
    ' + ti(time, dur, by = tone, k = c(5, 5), bs = c("cr", "cr"))',
    ' + s(speaker, bs = "re") + s(item, bs = "re")'))
})

test_that("fit_gamm without duration_by_tone keeps s(duration) alone", {
  df <- make_duration_data()
  f0 <- fit_dur(df, smooth_type = "difference", random_smooth = "none")
  expect_false(f0$duration_by_tone)
  expect_identical(vapply(f0$model$smooth, function(s) s$label, character(1)),
                   c("s(.time_norm)", "s(.time_norm):.tone_ordT2", "s(.time_norm):.tone_ordT3",
                     "s(.duration)", "s(.speaker)", "s(.item)"))
  expect_match(f0$formula_str, ' + s(dur) + s(speaker, bs = "re")', fixed = TRUE)
  # Curves at the mean duration with s(.duration), the speaker and the item
  # left out, as before; no duration_at
  pr <- predict_gamm(f0, n = 30)
  expect_null(attr(pr, "duration_at"))
  dat <- f0$data_for_predict
  nd <- data.frame(.time_norm = seq(0, 1, length.out = 30),
                   .speaker = factor("S1", levels = levels(dat$.speaker)),
                   .item = factor("w1", levels = levels(dat$.item)),
                   .tone_ord = ordered("T2", levels = c("T1", "T2", "T3")),
                   .duration = mean(dat$.duration))
  manual <- stats::predict(f0$model, nd, exclude = c("s(.speaker)", "s(.item)", "s(.duration)"))
  expect_equal(pr$f0_predicted[pr$tone == "T2"], as.numeric(manual), tolerance = 1e-8)
  # No duration column: no duration terms, duration_median NULL
  f_none <- suppressMessages(suppressWarnings(fit_gamm(df, k = 5, random_smooth = "none")))
  expect_false(f_none$duration_by_tone)
  expect_null(f_none$duration_median)
})

test_that("fit_gamm: duration_by_tone = TRUE needs a duration column", {
  df <- make_duration_data()
  expect_error(fit_gamm(df, k = 5, duration_by_tone = TRUE),
               "duration_by_tone = TRUE needs a duration column", fixed = TRUE)
  expect_error(fit_gamm(df, k = 5, duration = "dur", duration_by_tone = NA),
               "must be TRUE or FALSE", fixed = TRUE)
  expect_error(fit_gamm(df, k = 5, duration = "dur", duration_by_tone = "yes"),
               "must be TRUE or FALSE", fixed = TRUE)
})

test_that("predict_gamm draws each tone at its own median duration, duration terms kept", {
  df <- make_duration_data()
  for (st in c("difference", "separate")) {
    fit <- fit_dur(df, smooth_type = st, random_smooth = "none", duration_by_tone = TRUE)
    pr  <- predict_gamm(fit, n = 40)
    expect_equal(attr(pr, "duration_at"), dur_medians(df), info = st)
    expect_identical(gamm_exclude_terms(fit), c("s(.speaker)", "s(.item)"))
    for (tn in c("T1", "T2", "T3")) {
      nd <- gamm_newdata(fit, tn, seq(0, 1, length.out = 40),
                         duration = dur_medians(df)[[tn]])
      expect_equal(unique(nd$.duration), dur_medians(df)[[tn]])
      manual <- stats::predict(fit$model, nd, exclude = c("s(.speaker)", "s(.item)"),
                               se.fit = TRUE)
      expect_equal(pr$f0_predicted[pr$tone == tn], as.numeric(manual$fit),
                   tolerance = 1e-8, info = paste(st, tn))
      expect_equal(pr$se[pr$tone == tn], as.numeric(manual$se.fit),
                   tolerance = 1e-8, info = paste(st, tn))
    }
    # The duration terms count: T2 at a long duration rises more over time
    # than at a short one
    tg <- seq(0, 1, length.out = 40)
    p_at <- function(d) as.numeric(stats::predict(
      fit$model, gamm_newdata(fit, "T2", tg, duration = d), exclude = gamm_exclude_terms(fit)))
    slope <- function(p) p[40] - p[1]
    expect_gt(slope(p_at(0.34)) - slope(p_at(0.14)), 5)
  }
})

test_that("duration_by_tone fits with Speaker + Speaker by Tone smooths and AR1", {
  df <- make_duration_data(n_speakers = 3, n_items = 3)
  fit <- fit_dur(df, smooth_type = "difference", random_smooth = "ref_diff",
                 random_intercept_speaker = FALSE, use_ar1 = TRUE, duration_by_tone = TRUE)
  expect_true(is.numeric(fit$rho))
  expect_match(fit$formula_str,
               'ti(time, dur, by = tone.ord, k = c(5, 5), bs = c("tp", "cr")) + s(time, speaker, bs = "fs"',
               fixed = TRUE)
  pr <- predict_gamm(fit, n = 25)
  expect_identical(unique(pr$tone), c("T1", "T2", "T3"))
  expect_false(anyNA(pr$f0_predicted))
  expect_identical(names(attr(pr, "duration_at")), c("T1", "T2", "T3"))
  # The by-speaker smooths by tone are random effects too, each by its name
  expect_setequal(gamm_exclude_terms(fit),
                   c("s(.time_norm,.speaker)", "s(.item)",
                     "s(.time_norm,.speaker):.tone_ordT2", "s(.time_norm,.speaker):.tone_ordT3"))
  # A per-token duration counts once per token, however many rows it has:
  # the medians are those of the tokens, not of the rows
  expect_equal(fit$duration_median, dur_medians(df))
})

test_that("duration_median takes one value per token over the rows the model fits", {
  df <- make_duration_data()
  # A token with more rows does not weigh more, and rows without f0 do not
  # count: T1's first token gets 30 extra rows without f0 and a far duration
  extra <- df[rep(which(df$token == df$token[1])[1], 30), ]
  extra$f0  <- NA
  extra$dur <- 9
  extra$time <- seq(1.01, 1.3, length.out = 30)
  fit <- fit_dur(rbind(df, extra), smooth_type = "separate", random_smooth = "none",
                 duration_by_tone = TRUE)
  expect_equal(fit$duration_median, dur_medians(df))
  # A duration that varies within a token counts as its mean over the
  # token's rows
  td <- gamm_token_durations(data.frame(.token = factor(c("a", "a", "b", "b", "c")),
                                        .tone = factor(c("T1", "T1", "T1", "T1", "T2")),
                                        .duration = c(1, 3, 4, 4, 7)))
  expect_identical(td$token, c("a", "b", "c"))
  expect_equal(td$duration, c(2, 4, 7))
  expect_identical(levels(td$tone), c("T1", "T2"))
  expect_equal(gamm_tone_durations(data.frame(.token = factor(c("a", "a", "b", "b", "c")),
                                              .tone = factor(c("T1", "T1", "T1", "T1", "T2")),
                                              .duration = c(1, 3, 4, 4, 7))),
               c(T1 = 3, T2 = 7))
  # A whole word as a token, with a label per syllable: a duration for each
  # label, so that a later syllable's label has one too
  w <- data.frame(.token = factor(c("w1", "w1", "w1", "w2", "w2", "w2")),
                  .tone = factor(c("T1T4_1", "T1T4_1", "T1T4_2", "T1T4_1", "T1T4_2", "T1T4_2")),
                  .duration = c(0.2, 0.2, 0.3, 0.1, 0.4, 0.6))
  td <- gamm_token_durations(w)
  expect_identical(td$token, c("w1", "w1", "w2", "w2"))
  expect_identical(as.character(td$tone), c("T1T4_1", "T1T4_2", "T1T4_1", "T1T4_2"))
  expect_equal(td$duration, c(0.2, 0.3, 0.1, 0.5))
  expect_equal(gamm_tone_durations(w), c(T1T4_1 = 0.15, T1T4_2 = 0.4))
})

test_that("backmap_gamm_terms names the duration x tone terms", {
  cn <- list(time = "t.item", tone = "lexical.tone", speaker = "spk.speaker",
             item = "word.item", duration = "dur.tone")
  expect_identical(
    backmap_gamm_terms(c("s(.duration):.tone_ordT2", "ti(.time_norm,.duration)",
                         "ti(.time_norm,.duration):.tone_ordT2", "s(.duration):.toneT1",
                         "ti(.time_norm,.duration):.toneT3"), cn),
    c("s(dur.tone):lexical.tone.ordT2", "ti(t.item,dur.tone)",
      "ti(t.item,dur.tone):lexical.tone.ordT2", "s(dur.tone):lexical.toneT1",
      "ti(t.item,dur.tone):lexical.toneT3"))
})

test_that("backmap_gamm_terms writes a ti() term with time first, as the formula does", {
  cn <- list(time = "t.item", tone = "lexical.tone", duration = "dur.tone")
  # bam(discrete = TRUE) can name the duration margin first
  expect_identical(
    backmap_gamm_terms(c("ti(.duration,.time_norm)", "ti(.duration,.time_norm):.tone_ordT2",
                         "s(.duration)"), cn),
    c("ti(t.item,dur.tone)", "ti(t.item,dur.tone):lexical.tone.ordT2", "s(dur.tone)"))
})

test_that("diagnose_gamm checks k for the ti() terms", {
  df <- make_duration_data()
  fit <- fit_dur(df, smooth_type = "difference", random_smooth = "speaker",
                 duration_by_tone = TRUE)
  diag <- suppressWarnings(diagnose_gamm(fit))
  kc <- diag$k_check
  ti_rows <- startsWith(kc$Smooth, "ti(")
  expect_identical(kc$Smooth[ti_rows],
                   c("ti(time,dur)", "ti(time,dur):tone.ordT2", "ti(time,dur):tone.ordT3"))
  expect_true(all(kc$k_flag[ti_rows] %in% c("ok", "low")))
  # The by-speaker random smooth is still not checked
  expect_identical(kc$k_flag[kc$Smooth == "s(time,speaker)"], "na")
})

test_that("predict_gamm leaves out the by-speaker smooths by tone", {
  df <- make_duration_data(n_speakers = 3, n_items = 3)
  for (rs in c("ref_diff", "speaker_by_tone")) for (st in c("difference", "separate")) {
    fit <- fit_dur(df, smooth_type = st, random_smooth = rs, random_intercept_speaker = FALSE)
    labels <- vapply(fit$model$smooth, function(s) s$label, character(1))
    random <- labels[grepl(".speaker", labels, fixed = TRUE) | labels == "s(.item)"]
    expect_true(all(random %in% gamm_exclude_terms(fit)), info = paste(rs, st))
    # So the curves do not depend on the reference speaker
    pr <- predict_gamm(fit, n = 20)
    for (tn in c("T2", "T3")) {
      nd <- gamm_newdata(fit, tn, seq(0, 1, length.out = 20), duration = mean(df$dur))
      nd$.speaker[] <- "S3"
      p_s3 <- stats::predict(fit$model, nd, exclude = c(random, "s(.duration)"))
      expect_equal(pr$f0_predicted[pr$tone == tn], as.numeric(p_s3), tolerance = 1e-10,
                   info = paste(rs, st, tn))
    }
  }
})

test_that("predict_gamm_duration draws each tone at its short, median and long durations", {
  df <- make_duration_data()
  for (st in c("difference", "separate")) {
    fit <- fit_dur(df, smooth_type = st, random_smooth = "none", duration_by_tone = TRUE)
    dc  <- predict_gamm_duration(fit, n = 30)
    expect_identical(names(dc), c("tone", "duration_label", "prob", "duration", "time",
                                  "f0_predicted", "se"))
    expect_identical(nrow(dc), 3L * 3L * 30L)
    expect_identical(unique(dc$tone), c("T1", "T2", "T3"))
    expect_identical(levels(dc$duration_label), c("short", "median", "long"))
    expect_identical(attr(dc, "time_axis"), "unit")
    # The durations: the tone's token durations at the 10th, 50th, 90th percentile
    tok <- df[!duplicated(df$token), ]
    for (tn in c("T1", "T2", "T3")) {
      d_tn <- dc[dc$tone == tn & dc$time == 0, ]
      expect_equal(d_tn$duration,
                   stats::quantile(tok$dur[tok$tone == tn], c(0.1, 0.5, 0.9), names = FALSE),
                   info = paste(st, tn))
    }
    # The median curve is predict_gamm()'s
    pr  <- predict_gamm(fit, n = 30)
    med <- dc[dc$duration_label == "median", ]
    expect_equal(med$f0_predicted, pr$f0_predicted, tolerance = 1e-10, info = st)
    expect_equal(med$se, pr$se, tolerance = 1e-10, info = st)
    # The data tilts T2 with duration: its long curve rises more than its short one
    rise <- function(lab) {
      x <- dc$f0_predicted[dc$tone == "T2" & dc$duration_label == lab]
      x[30] - x[1]
    }
    expect_gt(rise("long") - rise("short"), 5)
  }
})

test_that("predict_gamm_duration takes other percentiles and checks its arguments", {
  df  <- make_duration_data()
  fit <- fit_dur(df, smooth_type = "separate", random_smooth = "none", duration_by_tone = TRUE)
  dc  <- predict_gamm_duration(fit, probs = c(0.25, 0.75), n = 10)
  expect_identical(levels(dc$duration_label), c("25%", "75%"))
  dc  <- predict_gamm_duration(fit, probs = c(0.25, 0.75), n = 10, labels = c("lo", "hi"))
  expect_identical(levels(dc$duration_label), c("lo", "hi"))
  # The words short, median and long only for three sorted percentiles
  # around the median, so "median" is always the 50th percentile
  lab <- function(p) levels(predict_gamm_duration(fit, probs = p, n = 5)$duration_label)
  expect_identical(lab(c(0.1, 0.5, 0.9)), c("short", "median", "long"))
  expect_identical(lab(c(0.25, 0.5, 0.75)), c("short", "median", "long"))
  expect_identical(lab(c(0.1, 0.3, 0.9)), c("10%", "30%", "90%"))
  expect_identical(lab(c(0.5, 0.1, 0.9)), c("50%", "10%", "90%"))
  expect_identical(lab(c(0.9, 0.5, 0.1)), c("90%", "50%", "10%"))
  expect_error(predict_gamm_duration(fit, probs = c(0.1, 1.2)), "between 0 and 1")
  expect_error(predict_gamm_duration(fit, labels = c("a", "b")), "one label per probability")
  expect_error(predict_gamm_duration(list()), "shinytone_gamm")
  plain <- fit_dur(df, smooth_type = "separate", random_smooth = "none")
  expect_error(predict_gamm_duration(plain), "needs a fit with duration_by_tone = TRUE")
})

test_that("predict_gamm_surface gives f0 over time and each tone's own durations", {
  df  <- make_duration_data()
  tok <- df[!duplicated(df$token), ]
  for (st in c("difference", "separate")) {
    fit <- fit_dur(df, smooth_type = st, random_smooth = "none", duration_by_tone = TRUE)
    s   <- predict_gamm_surface(fit, n_time = 12, n_duration = 7)
    expect_identical(names(s), c("tone", "duration", "time", "f0_predicted", "se"))
    expect_identical(nrow(s), 3L * 12L * 7L)
    expect_identical(unique(s$tone), c("T1", "T2", "T3"))
    expect_identical(attr(s, "time_axis"), "unit")
    expect_identical(attr(s, "n_segments"), 1L)
    expect_equal(range(s$time), c(0, 1))
    # Evenly spaced from the 5th to the 95th percentile of the tone's tokens
    for (tn in c("T1", "T2", "T3")) {
      q <- stats::quantile(tok$dur[tok$tone == tn], c(0.05, 0.95), names = FALSE)
      expect_equal(unique(s$duration[s$tone == tn]), seq(q[1], q[2], length.out = 7),
                   info = paste(st, tn))
    }
    # At the same durations, the values of predict_gamm_duration()
    s2 <- predict_gamm_surface(fit, range = c(0.1, 0.9), n_time = 12, n_duration = 2)
    dc <- predict_gamm_duration(fit, probs = c(0.1, 0.9), n = 12)
    expect_equal(s2$duration, dc$duration, tolerance = 1e-12, info = st)
    expect_equal(s2$f0_predicted, dc$f0_predicted, tolerance = 1e-10, info = st)
    expect_equal(s2$se, dc$se, tolerance = 1e-10, info = st)
    # Without standard errors, the same f0
    no_se <- predict_gamm_surface(fit, n_time = 12, n_duration = 7, se = FALSE)
    expect_identical(names(no_se), setdiff(names(s), "se"))
    expect_equal(no_se$f0_predicted, s$f0_predicted, tolerance = 1e-10, info = st)
  }
})

test_that("Speaker x Tone smooths: a tone the first speaker lacks is still predicted", {
  df   <- make_duration_data()
  df   <- df[!(df$speaker == sort(unique(df$speaker))[1] & df$tone == "T2"), ]
  expect_true("T2" %in% df$tone)
  for (st in c("difference", "separate")) {
    fit <- fit_dur(df, smooth_type = st, random_smooth = "speaker_tone",
                   random_intercept_speaker = FALSE, duration_by_tone = TRUE)
    pr  <- predict_gamm(fit, n = 10)
    expect_identical(unique(pr$tone), c("T1", "T2", "T3"))
    expect_false(anyNA(pr$f0_predicted), info = st)
    expect_false(anyNA(predict_gamm_duration(fit, n = 5)$f0_predicted), info = st)
    expect_false(anyNA(predict_gamm_surface(fit, n_time = 5, n_duration = 3)$f0_predicted), info = st)
    expect_false(anyNA(gamm_tone_differences(fit, n = 5)$diff), info = st)
    # The level given to the left-out term makes no difference
    nd <- gamm_newdata(fit, "T2", seq(0, 1, length.out = 10),
                       duration = fit$duration_median[["T2"]])
    nd$.speaker_tone[] <- utils::tail(levels(nd$.speaker_tone), 1)
    expect_equal(as.numeric(stats::predict(fit$model, nd, exclude = gamm_exclude_terms(fit))),
                 pr$f0_predicted[pr$tone == "T2"], tolerance = 1e-10, info = st)
  }
})

test_that("predict_gamm_surface takes a tone with one duration and checks its arguments", {
  df <- make_duration_data()
  df$dur[df$tone == "T1"] <- 0.2
  fit <- fit_dur(df, smooth_type = "separate", random_smooth = "none", duration_by_tone = TRUE)
  s   <- predict_gamm_surface(fit, n_time = 5, n_duration = 4)
  expect_identical(as.vector(table(s$tone)), c(5L, 20L, 20L))
  expect_identical(unique(s$duration[s$tone == "T1"]), 0.2)
  # Also when the durations differ only by rounding error, as end minus start
  # does for equal frame counts at different places in a recording
  fit$data_for_predict$.duration <- fit$data_for_predict$.duration +
    ifelse(fit$data_for_predict$.tone == "T1",
           rep(c(0, 5e-15, -5e-15), length.out = nrow(fit$data_for_predict)), 0)
  s <- predict_gamm_surface(fit, n_time = 5, n_duration = 4)
  expect_identical(as.vector(table(s$tone)), c(5L, 20L, 20L))
  for (bad in list(c(0.1, 0.5, 0.9), c(0.9, 0.1), c(0.5, 0.5), c(-0.1, 0.9), c(0.1, NA), "a"))
    expect_error(predict_gamm_surface(fit, range = bad), "two probabilities between 0 and 1")
  expect_error(predict_gamm_surface(fit, n_time = 1), "2 or more")
  expect_error(predict_gamm_surface(fit, n_duration = NA_real_), "2 or more")
  expect_error(predict_gamm_surface(list()), "shinytone_gamm")
  plain <- fit_dur(df, smooth_type = "separate", random_smooth = "none")
  expect_error(predict_gamm_surface(plain),
               "predict_gamm_surface() needs a fit with duration_by_tone = TRUE", fixed = TRUE)
})

test_that("gamm_tone_differences are predict_gamm's curves subtracted", {
  df <- make_duration_data()
  # T3 30 Hz above the others
  df$f0[df$tone == "T3"] <- df$f0[df$tone == "T3"] + 30
  for (st in c("difference", "separate")) for (byt in c(FALSE, TRUE)) {
    info <- paste(st, byt)
    fit <- fit_dur(df, smooth_type = st, random_smooth = "none", duration_by_tone = byt)
    pr  <- predict_gamm(fit, n = 25)
    dd  <- gamm_tone_differences(fit, n = 25)
    expect_identical(names(dd), c("pair", "tone_a", "tone_b", "time", "diff", "se",
                                  "lower", "upper", "excludes_zero"))
    expect_identical(levels(dd$pair),
                     paste(c("T2", "T3", "T3"), "\u2212", c("T1", "T1", "T2")))
    for (pp in levels(dd$pair)) {
      r <- dd[dd$pair == pp, ]
      expect_equal(r$diff, pr$f0_predicted[pr$tone == r$tone_b[1]] -
                     pr$f0_predicted[pr$tone == r$tone_a[1]], tolerance = 1e-10, info = info)
      expect_equal(r$time, pr$time[pr$tone == "T1"])
    }
    expect_equal(dd$lower, dd$diff - 1.96 * dd$se)
    expect_equal(dd$upper, dd$diff + 1.96 * dd$se)
    expect_identical(dd$excludes_zero, dd$lower > 0 | dd$upper < 0)
    # T3 lies 30 Hz above T1 all along; T2 is near T1 for much of it
    expect_true(all(dd$excludes_zero[dd$tone_a == "T1" & dd$tone_b == "T3"]), info = info)
    expect_false(all(dd$excludes_zero[dd$tone_a == "T1" & dd$tone_b == "T2"]), info = info)
    if (byt) expect_equal(attr(dd, "duration_at"), dur_medians(df), info = info)
    else expect_null(attr(dd, "duration_at"))
  }
})

test_that("gamm_tone_differences match itsadug::get_difference()", {
  skip_if_not_installed("itsadug")
  # Not in Suggests: called through getExportedValue(), and only when installed
  get_difference <- getExportedValue("itsadug", "get_difference")
  df <- make_duration_data(n_speakers = 3, n_items = 3)
  grid <- seq(0, 1, length.out = 20)
  for (st in c("difference", "separate")) for (byt in c(FALSE, TRUE)) {
    info <- paste(st, byt)
    fit <- fit_dur(df, smooth_type = st, random_smooth = "ref_diff",
                   random_intercept_speaker = FALSE, duration_by_tone = byt)
    dd  <- gamm_tone_differences(fit, n = 20)
    at  <- if (byt) dur_medians(df) else
             stats::setNames(rep(mean(fit$data_for_predict$.duration), 3), c("T1", "T2", "T3"))
    tone_col <- if (st == "difference") ".tone_ord" else ".tone"
    for (pp in levels(dd$pair)) {
      r <- dd[dd$pair == pp, ]
      a <- r$tone_a[1]
      b <- r$tone_b[1]
      comp <- stats::setNames(list(c(b, a)), tone_col)
      cond <- list(.time_norm = grid, .speaker = "S1", .item = "w1")
      if (byt) comp$.duration <- c(at[[b]], at[[a]]) else cond$.duration <- at[[a]]
      g <- suppressWarnings(get_difference(fit$model, comp = comp, cond = cond,
                                           rm.ranef = TRUE, print.summary = FALSE))
      expect_equal(r$diff, g$difference, tolerance = 1e-8, info = paste(info, pp))
      expect_equal(1.96 * r$se, g$CI, tolerance = 1e-8, info = paste(info, pp))
    }
  }
})

test_that("gamm_tone_differences takes pairs or a tone to compare against", {
  df  <- make_duration_data()
  fit <- fit_dur(df, smooth_type = "difference", random_smooth = "none")
  all <- gamm_tone_differences(fit, n = 10)
  vs2 <- gamm_tone_differences(fit, against = "T2", n = 10)
  expect_identical(levels(vs2$pair), c("T1 \u2212 T2", "T3 \u2212 T2"))
  expect_equal(vs2$diff[vs2$tone_b == "T1"], -all$diff[all$pair == "T2 \u2212 T1"],
               tolerance = 1e-10)
  expect_equal(vs2$se[vs2$tone_b == "T1"], all$se[all$pair == "T2 \u2212 T1"],
               tolerance = 1e-10)
  # A pair is c(A, B) for B minus A, as a vector, a list or a table
  one <- gamm_tone_differences(fit, pairs = c("T3", "T1"), n = 10)
  expect_identical(levels(one$pair), "T1 \u2212 T3")
  two <- gamm_tone_differences(fit, pairs = list(c("T1", "T3"), c("T2", "T3")), n = 10)
  tab <- gamm_tone_differences(fit, pairs = data.frame(a = c("T1", "T2"), b = c("T3", "T3")),
                               n = 10)
  expect_identical(levels(two$pair), c("T3 \u2212 T1", "T3 \u2212 T2"))
  expect_equal(tab, two)
  expect_error(gamm_tone_differences(fit, pairs = c("T1", "T9")), "two different tones")
  expect_error(gamm_tone_differences(fit, pairs = c("T1", "T1")), "two different tones")
  expect_error(gamm_tone_differences(fit, against = "T9"), "must be one of the model's tones")
  expect_error(gamm_tone_differences(fit, pairs = c("T1", "T2"), against = "T1"), "not both")
  expect_error(gamm_tone_differences(list()), "shinytone_gamm")
})

test_that("gamm_tone_differences keeps a sequential axis", {
  df <- make_gamm_data(n_speakers = 2, n_items = 2, n_tones = 2)
  # Two syllables in sequence: 0 to 2
  df$syl_tseq <- df$time * 2
  fit <- suppressMessages(suppressWarnings(
    fit_gamm(df, time = "syl_tseq", k = 5, random_smooth = "none")))
  dd <- gamm_tone_differences(fit, n = 15)
  expect_identical(attr(dd, "time_axis"), "sequential")
  expect_identical(attr(dd, "n_segments"), 2L)
  expect_equal(range(dd$time), c(0, 2))
})

# --- Independent checks of the duration x tone model and the differences ---

# make_duration_data() with tokens of 6 to 12 frames (the last frames cut),
# and a duration that varies a little within each token. A tone's median
# over its tokens then differs from its median over the rows.
make_uneven_duration_data <- function() {
  df <- make_duration_data()
  set.seed(23)
  n_keep <- stats::setNames(sample(6:12, length(unique(df$token)), replace = TRUE),
                            unique(df$token))
  df <- df[stats::ave(seq_len(nrow(df)), df$token, FUN = seq_along) <= n_keep[df$token], ]
  df$dur <- df$dur + stats::rnorm(nrow(df), sd = 0.01)
  rownames(df) <- NULL
  df
}

# The random-effect smooths of a model, by their mgcv class
gamm_random_labels <- function(model) {
  cls <- vapply(model$smooth, function(s) class(s)[1], "")
  vapply(model$smooth, function(s) s$label, "")[cls %in% c("fs.interaction", "random.effect")]
}

# New data for one tone, built here and not by gamm_newdata()
hand_newdata <- function(fit, tone, time, duration) {
  dat <- fit$data_for_predict
  nd  <- data.frame(.time_norm = time,
                    .speaker   = factor(levels(dat$.speaker)[1], levels = levels(dat$.speaker)),
                    .item      = factor(levels(dat$.item)[1], levels = levels(dat$.item)),
                    .duration  = duration)
  nd$.tone     <- factor(tone, levels = levels(dat$.tone))
  nd$.tone_ord <- ordered(tone, levels = levels(dat$.tone))
  stats::contrasts(nd$.tone_ord) <- "contr.treatment"
  if (".speaker_tone" %in% names(dat)) {
    nd$.speaker_tone <- factor(paste(nd$.speaker, tone, sep = "."), levels = levels(dat$.speaker_tone))
  }
  nd
}

test_that("fit_gamm: the model formula has the designed duration terms, and is as before without them", {
  df <- make_duration_data()
  formula_of <- function(...) paste(deparse(stats::formula(fit_dur(df, ...)$model),
                                            width.cutoff = 500L), collapse = "")
  re <- ' + s(.speaker, bs = "re") + s(.item, bs = "re")'
  # As before (the formula of shinytone 1.0.0.9000 before duration x tone)
  expect_identical(formula_of(smooth_type = "separate", random_smooth = "none"), paste0(
    '.f0 ~ .tone + s(.time_norm, by = .tone, k = 5, bs = "tp") + s(.duration)', re))
  expect_identical(formula_of(smooth_type = "difference", random_smooth = "none"), paste0(
    '.f0 ~ .tone_ord + s(.time_norm, k = 5, bs = "tp") + s(.time_norm, by = .tone_ord, k = 5, bs = "tp")',
    ' + s(.duration)', re))
  # Duration x tone, with a cyclic time basis
  expect_identical(formula_of(smooth_type = "separate", random_smooth = "none", bs = "cc",
                              duration_by_tone = TRUE), paste0(
    '.f0 ~ .tone + s(.time_norm, by = .tone, k = 5, bs = "cc") + s(.duration, by = .tone)',
    ' + ti(.time_norm, .duration, by = .tone, k = c(5, 5), bs = c("cc", "cr"))', re))
  expect_identical(formula_of(smooth_type = "difference", random_smooth = "none", bs = "cc",
                              duration_by_tone = TRUE), paste0(
    '.f0 ~ .tone_ord + s(.time_norm, k = 5, bs = "cc") + s(.time_norm, by = .tone_ord, k = 5, bs = "cc")',
    ' + s(.duration) + s(.duration, by = .tone_ord)',
    ' + ti(.time_norm, .duration, k = c(5, 5), bs = c("cc", "cr"))',
    ' + ti(.time_norm, .duration, by = .tone_ord, k = c(5, 5), bs = c("cc", "cr"))', re))
  # duration_by_tone = FALSE is the default
  a <- fit_dur(df, smooth_type = "difference", random_smooth = "none")
  b <- fit_dur(df, smooth_type = "difference", random_smooth = "none", duration_by_tone = FALSE)
  expect_identical(stats::coef(a$model), stats::coef(b$model))
})

test_that("duration_median and the duration percentiles are over tokens, each its mean over its fitted rows", {
  df <- make_uneven_duration_data()
  # Rows with f0 but no duration drop out, and so does a token with none
  set.seed(4)
  df$dur[sample(nrow(df), 25)] <- NA
  lost <- df$token[df$tone == "T2"][1]
  df$dur[df$token == lost] <- NA
  ok   <- !is.na(df$dur)
  tok_dur  <- tapply(df$dur[ok], df$token[ok], mean)
  tok_tone <- tapply(df$tone[ok], df$token[ok], function(x) x[1])
  med <- tapply(tok_dur, tok_tone, stats::median)
  # The data is such that the medians over the rows differ
  expect_gt(max(abs(tapply(df$dur[ok], df$tone[ok], stats::median) - med)), 1e-3)
  for (st in c("separate", "difference")) {
    fit <- fit_dur(df, smooth_type = st, random_smooth = "none", use_ar1 = TRUE,
                   duration_by_tone = TRUE)
    expect_identical(nrow(fit$model$model), sum(ok), info = st)
    # The AR1 series starts on each token's first fitted row
    expect_identical(sum(fit$model$model[["(AR.start)"]]), length(tok_dur), info = st)
    expect_equal(fit$duration_median, c(med), tolerance = 1e-12, info = st)
    expect_equal(attr(predict_gamm(fit, n = 10), "duration_at"), c(med), tolerance = 1e-12,
                 info = st)
    dc <- predict_gamm_duration(fit, n = 10)
    for (tn in c("T1", "T2", "T3")) {
      expect_equal(dc$duration[dc$tone == tn & dc$time == 0],
                   stats::quantile(tok_dur[tok_tone == tn], c(0.1, 0.5, 0.9), names = FALSE),
                   tolerance = 1e-12, info = paste(st, tn))
    }
    expect_false(lost %in% gamm_token_durations(gamm_fit_rows(fit))$token)
  }
})

test_that("predict_gamm with duration x tone matches predict() by hand, random effects by mgcv class", {
  df <- make_duration_data(n_speakers = 3, n_items = 3)
  med <- dur_medians(df)
  tg  <- seq(0, 1, length.out = 15)
  for (cfg in list(list(st = "difference", rs = "ref_diff", ar1 = TRUE),
                   list(st = "separate", rs = "speaker_tone", ar1 = FALSE))) {
    info <- paste(cfg$st, cfg$rs)
    fit <- fit_dur(df, smooth_type = cfg$st, random_smooth = cfg$rs, use_ar1 = cfg$ar1,
                   random_intercept_speaker = FALSE, duration_by_tone = TRUE)
    random <- gamm_random_labels(fit$model)
    # Every random effect is left out, and no other term
    expect_setequal(gamm_exclude_terms(fit), random)
    expect_false(any(grepl(".duration", gamm_exclude_terms(fit), fixed = TRUE)), info = info)
    pr <- predict_gamm(fit, n = 15)
    for (tn in c("T1", "T2", "T3")) {
      p <- stats::predict(fit$model, hand_newdata(fit, tn, tg, med[[tn]]),
                          exclude = random, se.fit = TRUE)
      expect_equal(pr$f0_predicted[pr$tone == tn], as.numeric(p$fit), tolerance = 1e-10,
                   info = paste(info, tn))
      expect_equal(pr$se[pr$tone == tn], as.numeric(p$se.fit), tolerance = 1e-10,
                   info = paste(info, tn))
    }
  }
})

test_that("gamm_tone_differences: diff and se from a hand lpmatrix with the whole Vp, cyclic basis too", {
  df <- make_duration_data()
  tg <- seq(0, 1, length.out = 15)
  for (cfg in list(list(st = "difference", bs = "cc", byt = TRUE),
                   list(st = "separate", bs = "cr", byt = FALSE))) {
    info <- paste(cfg$st, cfg$bs, cfg$byt)
    fit <- fit_dur(df, smooth_type = cfg$st, random_smooth = "speaker", bs = cfg$bs,
                   duration_by_tone = cfg$byt)
    m  <- fit$model
    at <- if (cfg$byt) dur_medians(df) else
            stats::setNames(rep(mean(fit$data_for_predict$.duration), 3), c("T1", "T2", "T3"))
    ex <- c(gamm_random_labels(m), if (!cfg$byt) "s(.duration)")
    X  <- lapply(c(T1 = "T1", T2 = "T2", T3 = "T3"), function(tn)
            stats::predict(m, hand_newdata(fit, tn, tg, at[[tn]]), type = "lpmatrix", exclude = ex))
    dd <- gamm_tone_differences(fit, n = 15)
    for (pp in levels(dd$pair)) {
      r <- dd[dd$pair == pp, ]
      D <- X[[r$tone_b[1]]] - X[[r$tone_a[1]]]
      expect_equal(r$diff, as.numeric(D %*% stats::coef(m)), tolerance = 1e-10, info = paste(info, pp))
      expect_equal(r$se, as.numeric(sqrt(rowSums((D %*% m$Vp) * D))), tolerance = 1e-10,
                   info = paste(info, pp))
    }
    # excludes_zero: |diff| > 1.96 se, and both kinds occur here
    expect_identical(dd$excludes_zero, abs(dd$diff) > 1.96 * dd$se)
    expect_true(any(dd$excludes_zero), info = info)
    expect_false(all(dd$excludes_zero), info = info)
  }
})

test_that("gamm_tone_differences match itsadug::get_difference() on an AR1 fit with by-speaker smooths", {
  skip_if_not_installed("itsadug")
  get_difference <- getExportedValue("itsadug", "get_difference")
  df  <- make_duration_data(n_speakers = 3, n_items = 3)
  med <- dur_medians(df)
  grid <- seq(0, 1, length.out = 12)
  for (st in c("difference", "separate")) {
    fit <- fit_dur(df, smooth_type = st, random_smooth = "speaker", use_ar1 = TRUE,
                   duration_by_tone = TRUE)
    dd  <- gamm_tone_differences(fit, against = "T3", n = 12)
    expect_identical(levels(dd$pair), c("T1 \u2212 T3", "T2 \u2212 T3"))
    tone_col <- if (st == "difference") ".tone_ord" else ".tone"
    for (pp in levels(dd$pair)) {
      r <- dd[dd$pair == pp, ]
      b <- r$tone_b[1]
      comp <- stats::setNames(list(c(b, "T3")), tone_col)
      comp$.duration <- c(med[[b]], med[["T3"]])
      g <- suppressWarnings(get_difference(fit$model, comp = comp,
                                           cond = list(.time_norm = grid, .speaker = "S1", .item = "w1"),
                                           rm.ranef = TRUE, print.summary = FALSE))
      expect_equal(r$diff, g$difference, tolerance = 1e-8, info = paste(st, pp))
      expect_equal(1.96 * r$se, g$CI, tolerance = 1e-8, info = paste(st, pp))
    }
  }
})

test_that("duration x tone with a tone of one token: the fit, curves and differences still work", {
  df  <- make_duration_data()
  t3  <- unique(df$token[df$tone == "T3"])
  df  <- df[df$tone != "T3" | df$token == t3[1], ]
  for (st in c("separate", "difference")) {
    fit <- fit_dur(df, smooth_type = st, random_smooth = "none", duration_by_tone = TRUE)
    expect_equal(fit$duration_median[["T3"]], df$dur[df$token == t3[1]][1], info = st)
    pr <- predict_gamm(fit, n = 12)
    dc <- predict_gamm_duration(fit, n = 12)
    dd <- gamm_tone_differences(fit, n = 12)
    expect_true(all(is.finite(c(pr$f0_predicted, pr$se, dc$f0_predicted, dc$se, dd$diff, dd$se))),
                info = st)
    # Its three durations are its one token's
    expect_equal(unique(dc$duration[dc$tone == "T3"]), df$dur[df$token == t3[1]][1], info = st)
  }
})

test_that("predict_gamm_duration and gamm_tone_differences keep a sequential axis with duration x tone", {
  df <- make_duration_data()
  df$syl_tseq <- df$time * 2
  fit <- fit_dur(df, time = "syl_tseq", smooth_type = "difference", random_smooth = "none",
                 duration_by_tone = TRUE)
  pr <- predict_gamm(fit, n = 21)
  dc <- predict_gamm_duration(fit, n = 21)
  dd <- gamm_tone_differences(fit, n = 21)
  for (x in list(dc, dd)) {
    expect_identical(attr(x, "time_axis"), "sequential")
    expect_identical(attr(x, "n_segments"), 2L)
    expect_equal(range(x$time), c(0, 2))
  }
  expect_equal(dc$f0_predicted[dc$duration_label == "median"], pr$f0_predicted, tolerance = 1e-10)
  expect_equal(attr(dd, "duration_at"), dur_medians(df))
})

test_that("fit_gamm sets the repeated-smooths warning apart from the others", {
  df <- make_gamm_data()
  f <- function(...) suppressMessages(fit_gamm(df, k = 5, ...))

  # The GAMM tab's default model: time in the fixed and by-speaker smooths
  fit <- f(smooth_type = "difference", random_smooth = "ref_diff", use_ar1 = TRUE)
  expect_true(fit$repeated_smooths)
  expect_null(fit$convergence_warning)
  # mgcv does give the warning for this model
  expect_warning(mgcv::bam(stats::formula(fit$model), data = fit$data_for_predict, discrete = TRUE),
                 "repeated 1-d smooths of same variable")

  fit <- f(smooth_type = "separate", random_smooth = "speaker")
  expect_false(fit$repeated_smooths)
  expect_null(fit$convergence_warning)
})

test_that("fit_gamm keeps every other warning, each once", {
  real <- mgcv::bam
  n <- 0
  local_mocked_bindings(bam = function(...) {
    n <<- n + 1
    warning("fitting terminated with step failure")
    if (n == 1) warning("only in the first fit")
    warning("model has repeated 1-d smooths of same variable.")
    cl <- sys.call()   # bam() evaluates rho and AR.start in the data
    cl[[1]] <- real
    eval(cl, parent.frame())
  }, .package = "mgcv")
  fit <- suppressMessages(fit_gamm(make_gamm_data(), k = 5, smooth_type = "separate",
                                   random_smooth = "none", use_ar1 = TRUE))
  expect_identical(n, 2)
  expect_identical(fit$convergence_warning,
                   c("fitting terminated with step failure", "only in the first fit"))
  expect_true(fit$repeated_smooths)
})

test_that("random_smooth_item gives items the smooths that random_smooth gives speakers", {
  skip_if_not_installed("mgcv")
  random <- function(fit) {
    sm <- fit$model$smooth
    vapply(sm, function(s) s$label, "")[
      vapply(sm, function(s) inherits(s, c("fs.interaction", "random.effect")), NA)]
  }
  for (st in c("difference", "separate")) for (nested in c(FALSE, TRUE)) {
    by   <- if (st == "difference") "tone.ord" else "tone"
    one  <- 's(time, item, bs = "fs", m = 1, k = 5)'
    want <- list(item         = one,
                 item_tone    = 's(time, item.tone, bs = "fs", m = 1, k = 5)',
                 item_by_tone = 's(time, item, by = tone, bs = "fs", m = 1, k = 5)',
                 ref_diff     = c(one, sprintf('s(time, item, by = %s, bs = "fs", m = 1, k = 5)', by)))
    for (choice in names(want)) {
      info <- paste(st, nested, choice)
      fit  <- suppressMessages(item_fit(nested = nested, random_smooth_item = choice, smooth_type = st))
      expect_identical(fit$random_smooth_item, choice)
      expect_true(endsWith(fit$formula_str, paste0("k = 5) + ", paste(want[[choice]], collapse = " + "))),
                  info = info)
      # The item smooths replace the item intercept, and the curves leave out
      # every random effect
      expect_no_match(fit$formula_str, 'bs = "re"', fixed = TRUE)
      expect_false("s(.item)" %in% random(fit))
      expect_setequal(gamm_exclude_terms(fit), random(fit))
      p  <- predict_gamm(fit, n = 9)
      tn <- unique(as.character(p$tone))[2]
      nd <- gamm_newdata(fit, tn, p$time[p$tone == tn])
      nd$.item[] <- levels(nd$.item)[2]
      expect_equal(p$f0_predicted[p$tone == tn],
                   as.numeric(stats::predict(fit$model, nd, exclude = random(fit))), info = info)
      # Tables name the terms by the user's columns, and compare_gamm() sees
      # the item column
      expect_false(any(grepl("[(, :][.]", backmap_gamm_terms(random(fit), fit$col_names))), info = info)
      expect_true("item" %in% names(fit$predictor_keys), info = info)
    }
  }
  # The same terms for speakers and items, but for the name
  for (choice in c("item", "item_tone", "item_by_tone", "ref_diff")) {
    a <- item_fit(random_smooth = sub("item", "speaker", choice), random_intercept_item = FALSE)
    b <- item_fit(random_smooth = "none", random_intercept_speaker = FALSE, random_smooth_item = choice)
    expect_identical(gsub("speaker", "item", a$formula_str), b$formula_str)
  }

  # The default keeps the intercept, and the model of before
  fit <- item_fit()
  expect_identical(fit$random_smooth_item, "none")
  expect_true(endsWith(fit$formula_str, '+ s(item, bs = "re")'))
  # The item smooth stands without random_intercept_item too
  expect_match(item_fit(random_smooth_item = "item", random_intercept_item = FALSE)$formula_str,
               one, fixed = TRUE)
  expect_error(item_fit(random_smooth_item = "speaker"), "should be one of")

  # The diagnostics give no k verdict on an item smooth, as on a speaker one
  for (choice in c("ref_diff", "item_tone")) {
    k <- diagnose_gamm(item_fit(random_smooth_item = choice))$k_check
    expect_true(all(k$k_flag[grepl("item", k$Smooth)] == "na"))
    expect_true(any(grepl("s(time,item", k$Smooth, fixed = TRUE)))
  }
})

test_that("fit_gamm says when items do not need smooths by tone", {
  expect_true(gamm_items_cross(c("a", "a", "b", "b", "c"), c(1, 2, 1, 2, 1)))
  expect_true(gamm_items_cross(c("a", "a", "b", "c"), c(1, 2, 1, 1)))
  expect_false(gamm_items_cross(c("a", "b", "c"), c(1, 2, 3)))
  expect_false(gamm_items_cross(c("a", "a", "a"), c(1, 1, 1)))
  expect_true(gamm_items_cross(factor(c("a", "a")), factor(c("x", "y"))))
  expect_false(gamm_items_cross(character(0), character(0)))

  skip_if_not_installed("mgcv")
  said <- "Each item in 'item' occurs with only one tone"
  for (choice in c("item_tone", "item_by_tone", "ref_diff")) {
    expect_message(item_fit(nested = TRUE, random_smooth = "none", random_smooth_item = choice), said)
    expect_no_message(item_fit(random_smooth = "none", random_smooth_item = choice), message = said)
  }
  for (choice in c("none", "item")) {
    expect_no_message(item_fit(nested = TRUE, random_smooth = "none", random_smooth_item = choice),
                      message = said)
  }
  # Only rows the model fits count: an item's second tone without f0 does not
  d <- make_gamm_data()
  keep <- d$tone == c("T1", "T2", "T3", "T1")[match(d$item, unique(d$item))]
  expect_message(item_fit(random_smooth_item = "ref_diff", random_smooth = "none",
                          data = transform(d, f0 = ifelse(keep, f0, NA))), said)
})

test_that("compare_gamm gives each model's AIC at one AR1 value", {
  skip_if_not_installed("mgcv")
  a <- item_fit(use_ar1 = TRUE)
  b <- item_fit(use_ar1 = TRUE, random_smooth_item = "ref_diff")
  expect_false(isTRUE(all.equal(a$rho, b$rho)))

  out <- compare_gamm(a, "item smooths" = b)
  expect_identical(names(out), c("model", "formula", "df", "AIC", "delta_AIC"))
  expect_identical(out$model, c("Model 1", "item smooths"))
  expect_identical(out$formula, c(a$formula_str, b$formula_str))
  expect_identical(attr(out, "rho"), a$rho)
  expect_equal(out$delta_AIC, out$AIC - min(out$AIC))
  # The first model as it is, the second fitted again with the first's rho
  expect_equal(out$AIC[1], stats::AIC(a$model))
  dat <- b$data_for_predict
  fo  <- stats::as.formula(paste(deparse(stats::formula(b$model)), collapse = " "))
  again <- suppressWarnings(mgcv::bam(fo, data = dat, rho = a$rho, AR.start = dat$.start_event,
                                      discrete = TRUE))
  expect_equal(out$AIC[2], stats::AIC(again))
  expect_equal(out$df[2], attr(stats::logLik(again), "df"))
  expect_false(isTRUE(all.equal(out$AIC[2], stats::AIC(b$model))))

  # AIC has the AR1 part of the likelihood, worked out by hand
  e  <- again$std.rsd
  n  <- length(e)
  ll <- -n / 2 * (log(2 * pi * sum(e^2) / n) + 1) -
    (n - length(unique(b$data_for_predict$token))) / 2 * log(1 - a$rho^2)
  expect_equal(out$AIC[2], 2 * out$df[2] - 2 * ll, tolerance = 1e-6)

  # A list of fits, one fit at a given rho, and a fit without AR1
  expect_equal(compare_gamm(list(a, "item smooths" = b)), out)
  one <- compare_gamm(b, rho = a$rho)
  expect_equal(one$AIC, out$AIC[2])
  expect_identical(one$delta_AIC, 0)
  plain <- item_fit()
  expect_identical(attr(compare_gamm(plain, b), "rho"), 0)
  expect_equal(compare_gamm(a, plain)$AIC, rep(out$AIC[1], 2), tolerance = 1e-8)

  # No warning about the repeated smooths from the refit
  expect_no_warning(compare_gamm(a, b))
})

test_that("a fit has a key for each predictor in the model", {
  skip_if_not_installed("mgcv")
  d <- make_gamm_data()
  a <- item_fit(data = d)
  expect_identical(names(a$predictor_keys), c("time", "tone", "speaker", "item"))
  # Other tone labels are the same f0 data, and another model
  d$tone[d$token == d$token[1]] <- "T2"
  b <- item_fit(data = d)
  expect_identical(b$data_key, a$data_key)
  expect_identical(names(which(b$predictor_keys != a$predictor_keys)), "tone")
  expect_false(isTRUE(all.equal(diff(compare_gamm(a, b)$AIC), 0)))
  # Only what the model has
  c <- item_fit(data = d, random_smooth = "none", random_intercept_speaker = FALSE,
                random_intercept_item = FALSE)
  expect_identical(names(c$predictor_keys), c("time", "tone"))
  expect_identical(names(item_fit(data = d, random_smooth = "speaker_tone")$predictor_keys),
                   c("time", "tone", "speaker", "item"))
})

test_that("compare_gamm refuses other data and other objects", {
  skip_if_not_installed("mgcv")
  d <- make_gamm_data()
  a <- item_fit(data = d)
  expect_error(compare_gamm(), "Pass shinytone_gamm objects")
  expect_error(compare_gamm(a, a$model), "Pass shinytone_gamm objects")
  expect_error(compare_gamm(a, rho = 1), "`rho` must be one number between -1 and 1")
  expect_error(compare_gamm(a, rho = "0.8"), "`rho` must be one number between -1 and 1")

  fewer <- d
  fewer$f0[1] <- NA
  other <- transform(d, f0 = f0 + 1)
  expect_error(compare_gamm(a, fewer = item_fit(data = fewer)),
               "in the same rows and tokens. Not the same as in Model 1: fewer.", fixed = TRUE)
  expect_error(compare_gamm(a, a, item_fit(data = other)), "Model 1: Model 3.", fixed = TRUE)
  # The order of the rows in the file does not matter
  expect_identical(item_fit(data = d[rev(seq_len(nrow(d))), ])$data_key, a$data_key)
  # Nor does the order of the tokens' levels, or their encoding
  lev <- transform(d, token = factor(token, levels = rev(unique(token))))
  expect_identical(item_fit(data = lev)$data_key, a$data_key)
  tok <- c("b", "a\u6bcd", "a\u6bcd")
  nat <- rawToChar(charToRaw(tok[2]))   # UTF-8 without a mark
  key <- gamm_data_key(data.frame(.token = tok, .f0 = 1:3))
  expect_identical(gamm_data_key(data.frame(.token = c("b", nat, nat), .f0 = 1:3)), key)
  expect_identical(gamm_data_key(data.frame(.token = tok[c(2, 3, 1)], .f0 = c(2, 3, 1))), key)
  # Nor do their names, as with a second token column. Which frames make up
  # a token does matter, as the AR1 series change.
  ren <- transform(d, token = as.integer(factor(token, levels = sample(unique(token)))))
  expect_identical(item_fit(data = ren)$data_key, a$data_key)
  expect_identical(item_fit(data = ren)$predictor_keys, a$predictor_keys)
  expect_false(identical(gamm_data_key(data.frame(.token = c("b", "b", "c"), .f0 = 1:3)), key))
  # A fit saved before the key was kept
  old <- a
  old$data_key <- NULL
  expect_equal(compare_gamm(old, a), compare_gamm(a, a))
})
