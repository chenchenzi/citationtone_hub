# sort_tones() and the tone order of tone_factor(), compute_mean_contour(),
# contour_to_chao(), cluster_agreement(), fit_gca() and fit_gamm(): one order
# everywhere. Chinese characters as \u escapes, so the tests read the same in
# any locale.

zh <- c(yinping   = "\u9634\u5e73", yangping = "\u9633\u5e73",
        shang     = "\u4e0a\u58f0", qu       = "\u53bb\u58f0",
        ru        = "\u5165\u58f0")
mandarin <- unname(zh[c("yinping", "yangping", "shang", "qu")])

# The order the natural sort in the Summarise plot gave before sort_tones().
old_natural <- function(x) {
  u <- unique(as.character(x[!is.na(x)]))
  key <- tolower(u)
  m <- gregexpr("[0-9]+", key)
  regmatches(key, m) <- lapply(regmatches(key, m), function(d)
    formatC(as.numeric(d), width = 12, format = "d", flag = "0"))
  u[order(key)]
}

test_that("sort_tones() puts Mandarin tone names in traditional order", {
  for (x in list(rev(mandarin), mandarin[c(3, 1, 4, 2)], sort(mandarin))) {
    expect_identical(sort_tones(x), mandarin)
    expect_identical(sort_tones(x, natural = FALSE), mandarin)
  }
  expect_identical(sort_tones(rep(rev(mandarin), 3)), mandarin)   # long format
  expect_identical(sort_tones(c(zh[["ru"]], rev(mandarin))), c(mandarin, zh[["ru"]]))
})

test_that("sort_tones() knows traditional characters and yin/yang splits", {
  trad <- c("\u9670\u5e73", "\u967d\u5e73", "\u4e0a\u8072", "\u53bb\u8072", "\u5165\u8072")
  expect_identical(sort_tones(rev(trad)), trad)
  # Cantonese: yin before yang within ping, shang, qu, ru; zhong ru between
  splits <- c("\u9634\u5e73", "\u9633\u5e73", "\u9634\u4e0a", "\u9633\u4e0a",
              "\u9634\u53bb", "\u9633\u53bb", "\u9634\u5165", "\u4e2d\u5165", "\u9633\u5165")
  expect_identical(sort_tones(rev(splits)), splits)
  expect_identical(sort_tones(c("\u9633\u5165", "\u4e0b\u9634\u5165", "\u4e0a\u9634\u5165")),
                   c("\u4e0a\u9634\u5165", "\u4e0b\u9634\u5165", "\u9633\u5165"))
  # Optional sheng / diao, either script; space around a label is ignored
  expect_identical(sort_tones(c("\u53bb", "\u9633\u5e73\u8c03", " \u9634\u5e73 ")),
                   c(" \u9634\u5e73 ", "\u9633\u5e73\u8c03", "\u53bb"))
})

test_that("sort_tones() puts other labels after the tone names, in natural order", {
  qing <- "\u8f7b\u58f0"                                     # neutral tone: not matched
  zhongping <- "\u4e2d\u5e73"                               # mid level: not matched
  expect_identical(sort_tones(c(qing, "T2", rev(mandarin))), c(mandarin, sort_tones(c(qing, "T2"))))
  expect_true(is.na(shinytone:::zh_tone_rank(zhongping)))
  expect_true(is.na(shinytone:::zh_tone_rank("\u4e0a\u4e0a")))
  expect_identical(sort_tones(c("T10", "T2", "t1", NA)), c("t1", "T2", "T10"))
})

test_that("sort_tones() leaves Latin labels in their old order", {
  sets <- list(c("T3", "T1", "T4", "T2"), c("T10", "T2", "T1"), c("tone2", "tone1", "Tone3"),
               c("55", "35", "214", "51"), c("H", "l", "M", "LH"), c(3L, 1L, 10L, 2L),
               c(2.5, 1, 10), c("b", NA, "a"))
  for (x in sets) {
    expect_identical(sort_tones(x), old_natural(x))
    expect_identical(sort_tones(x, natural = FALSE), levels(as.factor(x)))
  }
  expect_identical(sort_tones(character(0)), character(0))
  expect_identical(sort_tones(NA), character(0))
})

test_that("sort_tones() keeps a factor's own levels", {
  f <- factor(mandarin, levels = rev(mandarin))
  expect_identical(sort_tones(f), rev(mandarin))
  expect_identical(sort_tones(factor(c("T2", "T1"), levels = c("T2", "T1", "T3"))),
                   c("T2", "T1", "T3"))
})

# ---------- compute_mean_contour ------------------------------------------------

mean_contour_data <- function(tones) {
  data.frame(token = rep(paste0("tok", seq_along(tones)), each = 5),
             time  = rep(seq(0, 1, length.out = 5), length(tones)),
             f0    = rep(seq_along(tones), each = 5) * 10 + 100,
             tone  = rep(tones, each = 5), stringsAsFactors = FALSE)
}

test_that("compute_mean_contour() lists Chinese tone names in traditional order", {
  out <- compute_mean_contour(mean_contour_data(rev(mandarin)), time_normalised = "no")
  expect_identical(unique(out$tone), mandarin)
  chao <- contour_to_chao(out)
  expect_identical(chao$tone, mandarin)
})

test_that("compute_mean_contour() lists other labels in natural order", {
  tones <- c("T2", "T10", "a", "B", "T1")
  out <- compute_mean_contour(mean_contour_data(tones), time_normalised = "no")
  expect_identical(unique(out$tone), c("a", "B", "T1", "T2", "T10"))
  expect_identical(unique(out$tone), sort_tones(tones))
})

test_that("compute_mean_contour() follows a factor's levels", {
  d <- mean_contour_data(c("T1", "T2", "T3"))
  d$tone <- factor(d$tone, levels = c("T3", "T1", "T2"))
  expect_identical(unique(compute_mean_contour(d, time_normalised = "no")$tone), c("T3", "T1", "T2"))
})

# ---------- model fits ----------------------------------------------------------

fit_data <- function(tones) {
  set.seed(1)
  g <- expand.grid(speaker = paste0("S", 1:4), tone = tones, item = paste0("w", 1:4),
                   rep = 1:2, stringsAsFactors = FALSE)
  g$token <- paste(g$speaker, match(g$tone, tones), g$item, g$rep, sep = "_")
  do.call(rbind, lapply(seq_len(nrow(g)), function(i) {
    t <- seq(0, 1, length.out = 10)
    data.frame(speaker = g$speaker[i], tone = g$tone[i], item = g$item[i],
               token = g$token[i], time = t,
               f0 = match(g$tone[i], tones) * 30 + 100 + 20 * t + stats::rnorm(10, sd = 5),
               stringsAsFactors = FALSE)
  }))
}

test_that("fit_gca() and predict_gca() use the traditional tone order", {
  skip_if_not_installed("lme4")
  fit <- suppressMessages(suppressWarnings(
    fit_gca(fit_data(rev(mandarin)), degree = 2,
            random_slope_speaker = FALSE, random_slope_item = FALSE)))
  expect_identical(levels(fit$model@frame$.tone), mandarin)       # reference: yinping
  expect_identical(unique(predict_gca(fit, n = 5)$tone), mandarin)
})

test_that("fit_gca() puts Latin labels in natural order", {
  skip_if_not_installed("lme4")
  d <- fit_data(c("T2", "T10", "T1"))
  fit <- suppressMessages(suppressWarnings(
    fit_gca(d, degree = 1, random_slope_speaker = FALSE, random_slope_item = FALSE)))
  expect_identical(levels(fit$model@frame$.tone), c("T1", "T2", "T10"))   # reference: T1
  expect_identical(unique(predict_gca(fit, n = 5)$tone), c("T1", "T2", "T10"))
})

test_that("fit_gamm() and predict_gamm() use the traditional tone order", {
  skip_if_not_installed("mgcv")
  d <- fit_data(rev(mandarin))
  for (st in c("separate", "difference")) {
    fit <- suppressMessages(suppressWarnings(
      fit_gamm(d, k = 4, smooth_type = st, random_smooth = "none", use_ar1 = FALSE)))
    expect_identical(unique(predict_gamm(fit, n = 5)$tone), mandarin)
  }
})

# ---------- one tone order everywhere ---------------------------------------------

# Label sets and the order every caller must give them, as numbers and as text.
order_cases <- list(
  list(x = c(12:1), want = as.character(1:12)),
  list(x = as.character(c(12:1)), want = as.character(1:12)),
  list(x = c(55L, 35L, 214L, 51L), want = c("35", "51", "55", "214")),
  list(x = c("55", "35", "214", "51"), want = c("35", "51", "55", "214")),
  list(x = paste0("T", 12:1), want = paste0("T", 1:12)),
  list(x = rev(mandarin), want = mandarin))

test_that("sort_tones() puts number codes in numeric order, as numbers or as text", {
  for (cs in order_cases) expect_identical(sort_tones(cs$x), cs$want)
  # Integer columns keep the order factor() gives them
  for (x in list(c(3L, 1L, 10L, 2L), c(-1L, 2L, -2L), c(2.5, 1, 10, 1.25)))
    expect_identical(sort_tones(x), levels(factor(x)))
  # ... and so do the same codes once read as text (as Curate's relabels make them)
  expect_identical(sort_tones(as.character(c(-1L, 2L, -2L))), c("-2", "-1", "2"))
  expect_identical(sort_tones(c("1.3", "1.25")), c("1.25", "1.3"))
  expect_identical(sort_tones(c("1", "T2", "10")), c("1", "10", "T2"))   # not all numbers
})

test_that("tone_factor() uses the order of sort_tones()", {
  tf <- shinytone:::tone_factor
  for (cs in order_cases) expect_identical(levels(tf(cs$x)), cs$want)
  f <- factor(c("T1", "T2"), levels = c("T2", "T1"))
  expect_identical(tf(f), f)                                        # a factor's own levels
})

test_that("compute_mean_contour() and contour_to_chao() use the order of sort_tones()", {
  for (cs in order_cases) {
    out <- compute_mean_contour(mean_contour_data(cs$x), time_normalised = "no")
    expect_identical(unique(out$tone), cs$want)
    expect_identical(contour_to_chao(out)$tone, cs$want)
  }
  # Integer codes and the same codes as text: the same rows in the same order
  a <- compute_mean_contour(mean_contour_data(c(10L, 2L, 1L)), time_normalised = "no")
  b <- compute_mean_contour(mean_contour_data(c("10", "2", "1")), time_normalised = "no")
  expect_identical(a, b)
})

test_that("contour_to_chao() follows a factor's levels, else the rows' order", {
  mc <- compute_mean_contour(mean_contour_data(c("T1", "T2", "T3")), time_normalised = "no")
  expect_identical(contour_to_chao(mc[order(mc$tone != "T3"), ])$tone, c("T3", "T1", "T2"))
  mc$tone <- factor(mc$tone, levels = c("T2", "T3", "T1"))
  expect_identical(contour_to_chao(mc)$tone, c("T2", "T3", "T1"))
})

test_that("cluster_agreement() lists clusters in numeric order and labels by sort_tones()", {
  set.seed(3)
  cl  <- sample(1:12, 200, replace = TRUE)
  lab <- sample(paste0("T", 1:12), 200, replace = TRUE)
  ag  <- cluster_agreement(cl, lab)
  expect_identical(rownames(ag$table), as.character(1:12))
  expect_identical(colnames(ag$table), paste0("T", 1:12))
  expect_identical(names(dimnames(ag$table)), c("cluster", "label"))
  # The same counts and ARI as the table in string order
  old <- table(cluster = as.character(cl), label = lab)
  expect_identical(as.vector(ag$table[rownames(old), colnames(old)]), as.vector(old))
  n <- sum(old); c2 <- function(x) x * (x - 1) / 2
  e <- sum(c2(rowSums(old))) * sum(c2(colSums(old))) / c2(n)
  m <- (sum(c2(rowSums(old))) + sum(c2(colSums(old)))) / 2
  expect_equal(ag$ari, (sum(c2(old)) - e) / (m - e))
  # Chao codes, as numbers or as text; Chinese tone names; missing values left out
  chao <- c(55L, 35L, 214L, 51L)
  expect_identical(colnames(cluster_agreement(rep(1:2, 2), chao)$table), c("35", "51", "55", "214"))
  expect_identical(colnames(cluster_agreement(rep(1:2, 2), as.character(chao))$table),
                   c("35", "51", "55", "214"))
  expect_identical(colnames(cluster_agreement(rep(1:2, 2), rev(mandarin))$table), mandarin)
  ag2 <- cluster_agreement(c(2, NA, 1, 2), c("b", "a", NA, "a"))
  expect_identical(dimnames(ag2$table), list(cluster = "2", label = c("a", "b")))
  # A factor keeps its levels (unused ones left out)
  f <- factor(c("x", "y", "x"), levels = c("z", "y", "x"))
  expect_identical(colnames(cluster_agreement(c(1, 2, 1), f)$table), c("y", "x"))
})

test_that("fit_gca() gives Chao codes the same levels and reference as numbers or as text", {
  skip_if_not_installed("lme4")
  chao <- c(55L, 35L, 214L, 51L)
  lv <- lapply(list(chao, as.character(chao)), function(tones) {
    fit <- suppressMessages(suppressWarnings(
      fit_gca(fit_data(tones), degree = 1, random_slope_speaker = FALSE,
              random_slope_item = FALSE)))
    levels(fit$model@frame$.tone)
  })
  expect_identical(lv[[1]], c("35", "51", "55", "214"))   # reference: 35
  expect_identical(lv[[2]], lv[[1]])
})

test_that("fit_gamm() puts Latin labels and Chao codes in the order of sort_tones()", {
  skip_if_not_installed("mgcv")
  cases <- list(list(x = c("T2", "T10", "T1"), want = c("T1", "T2", "T10")),
                list(x = c(55L, 35L, 214L, 51L), want = c("35", "51", "55", "214")),
                list(x = c("55", "35", "214", "51"), want = c("35", "51", "55", "214")))
  for (cs in cases) {
    d <- fit_data(cs$x)
    lab <- paste(cs$x, collapse = " ")
    fit <- suppressMessages(suppressWarnings(
      fit_gamm(d, k = 4, smooth_type = "separate", random_smooth = "none", use_ar1 = FALSE)))
    expect_identical(levels(fit$model$model$.tone), cs$want, info = lab)
    expect_identical(unique(predict_gamm(fit, n = 5)$tone), cs$want, info = lab)
    # Difference smooths: the first level is the reference, with no smooth of its own
    fit <- suppressMessages(suppressWarnings(
      fit_gamm(d, k = 4, smooth_type = "difference", random_smooth = "none", use_ar1 = FALSE)))
    expect_identical(levels(fit$model$model$.tone_ord), cs$want, info = lab)
    by_lv <- grep(".tone_ord", vapply(fit$model$smooth, function(s) s$label, ""),
                  fixed = TRUE, value = TRUE)
    expect_identical(sub(".*\\.tone_ord", "", by_lv), cs$want[-1], info = lab)
    expect_identical(unique(predict_gamm(fit, n = 5)$tone), cs$want, info = lab)
  }
})
