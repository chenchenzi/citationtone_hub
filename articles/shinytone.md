# Getting started with shinytone

## What is shinytone?

**shinytone** is a research hub for *citation tone analysis* in tone
languages. It bundles:

- An interactive Shiny app that walks you through the full workflow:
  pitch extraction, by-speaker f0 normalisation, outlier detection,
  growth-curve and generalised additive mixed models, and Chao tone
  numeral summarisation.
- A small set of pure R functions that implement the analytical core, so
  you can run the same analyses scripted from RMarkdown or another
  package.

This vignette walks through the scripted side using the package’s
bundled sample dataset. If you prefer a graphical workflow, run
[`shinytone::run_app()`](https://chenchenzi.github.io/citationtone_hub/reference/run_app.md)
after installing, or visit the hosted app at
<https://chenzixu.shinyapps.io/shinytone/>.

## Setup

The examples below assume these three packages are loaded:

``` r

library(shinytone)
library(dplyr)
library(ggplot2)
```

## The bundled `sample_f0` dataset

shinytone ships with a real citation-tone corpus available immediately
after
[`library(shinytone)`](https://chenchenzi.github.io/citationtone_hub/).
It contains 38,808 f0 samples from 1,848 tokens across 13 speakers.

``` r

data(sample_f0)
glimpse(sample_f0)
#> Rows: 38,808
#> Columns: 12
#> $ token      <chr> "dc102椅1s10.0125", "dc102椅1s10.0125", "dc102椅1s10.0125", "d…
#> $ index      <int> 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, …
#> $ time       <dbl> 0.090, 0.105, 0.120, 0.135, 0.150, 0.165, 0.180, 0.195, 0.2…
#> $ f0_Hz      <dbl> 245.7078, 246.4516, 247.5111, 248.5496, 249.7015, 251.6647,…
#> $ intensity  <dbl> 69.39095, 71.51177, 72.51483, 72.93342, 73.17195, 73.41046,…
#> $ speaker    <chr> "dc102", "dc102", "dc102", "dc102", "dc102", "dc102", "dc10…
#> $ char       <chr> "椅", "椅", "椅", "椅", "椅", "椅", "椅", "椅", "椅", "椅", "椅", "椅",…
#> $ position   <int> 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,…
#> $ start_time <dbl> 10.0125, 10.0125, 10.0125, 10.0125, 10.0125, 10.0125, 10.01…
#> $ tone       <int> 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3,…
#> $ ipa        <chr> "i", "i", "i", "i", "i", "i", "i", "i", "i", "i", "i", "i",…
#> $ vowel      <chr> "i", "i", "i", "i", "i", "i", "i", "i", "i", "i", "i", "i",…
```

The columns we’ll use:

- `token`: unique identifier for each recorded syllable (groups rows of
  the same contour together)
- `time`: time in seconds within each token
- `f0_Hz`: fundamental frequency
- `speaker`: speaker ID
- `tone`: Chao tone category (1-5)
- `char`: the Chinese character of the syllable

See
[`?sample_f0`](https://chenchenzi.github.io/citationtone_hub/reference/sample_f0.md)
for the full schema and source citation.

## Screen the rows without f0

`sample_f0` has f0 on every row. Output straight from a pitch tracker
usually has rows without f0 (NA or 0 Hz) where there is no voicing. The
app’s Start page screens them on upload; in a script,
\[screen_f0_rows()\] counts them per token and
\[drop_rows_without_f0()\] removes them. The new `voiced_run` column
numbers the stretches with f0 in each token, so the gaps stay marked:

``` r

raw <- data.frame(
  token = rep(c("a", "b"), each = 8),
  time  = rep(0.005 + 0.01 * (0:7), 2),
  f0    = c(0, 0, 201, 204, 0, 0, 210, 211,
            0, 182, 184, 186, 188, 190, 191, 0))
raw <- zero_hz_to_na(raw)   # read 0 Hz as NA
scr <- screen_f0_rows(raw)
scr[c("token", "n_rows", "n_f0", "n_start", "n_end", "n_inside", "n_gaps")]
#>   token n_rows n_f0 n_start n_end n_inside n_gaps
#> 1     a      8    4       2     0        2      1
#> 2     b      8    6       1     1        0      0

voiced <- drop_rows_without_f0(raw)
voiced
#>    token  time  f0 voiced_run
#> 1      a 0.025 201          1
#> 2      a 0.035 204          1
#> 3      a 0.065 210          2
#> 4      a 0.075 211          2
#> 5      b 0.015 182          1
#> 6      b 0.025 184          1
#> 7      b 0.035 186          1
#> 8      b 0.045 188          1
#> 9      b 0.055 190          1
#> 10     b 0.065 191          1
```

On a regular time grid the time steps show the gaps too, so data saved
without these rows get the same `voiced_run`:

``` r

clean <- raw[!is.na(raw$f0), ]
identical(drop_rows_without_f0(clean)$voiced_run, voiced$voiced_run)
#> [1] TRUE
```

## Normalise f0 by speaker

Raw Hz isn’t comparable across speakers (men and women have very
different baseline f0).
[`normalise_f0()`](https://chenchenzi.github.io/citationtone_hub/reference/normalise_f0.md)
adds a `speaker_mean` column plus one of `f0_st` (semitones, default),
`f0_zscore` or `f0_lz` (log z-score, common in studies of Chinese tone),
computed per speaker:

``` r

normed <- normalise_f0(sample_f0,
                       f0          = "f0_Hz",
                       speaker     = "speaker",
                       tone        = "tone",
                       method      = "semitone",
                       mean_method = "weighted")
head(normed[, c("speaker", "tone", "f0_Hz", "speaker_mean", "f0_st")])
#>   speaker tone    f0_Hz speaker_mean     f0_st
#> 1   dc102    3 245.7078     237.0675 0.6197450
#> 2   dc102    3 246.4516     237.0675 0.6720735
#> 3   dc102    3 247.5111     237.0675 0.7463436
#> 4   dc102    3 248.5496     237.0675 0.8188289
#> 5   dc102    3 249.7015     237.0675 0.8988754
#> 6   dc102    3 251.6647     237.0675 1.0344568
```

Now `f0_st` puts every speaker on a comparable scale. To plot the mean
contour per tone, use \[compute_mean_contour()\], which puts time on a
`[0, 1]` axis and resamples every token at the same time points before
averaging. It rescales time within each token, from its first f0 to its
last, unless the time column is already proportional, which it detects
and leaves alone (`time_normalised` overrides either way). The package
function returns its result in the same `time / f0_predicted / tone`
schema used by \[predict_gca()\] and \[predict_gamm()\]:

``` r

mean_contour <- compute_mean_contour(normed,
                                     token = "token", f0 = "f0_st",
                                     time  = "time",  tone = "tone")

ggplot(mean_contour, aes(time, f0_predicted, colour = factor(tone))) +
  geom_line(linewidth = 1) +
  labs(x = "Normalised time", y = "f0 (semitones)", colour = "Tone")
```

![](shinytone_files/figure-html/unnamed-chunk-6-1.png)

## Inspect for outliers and pitch-tracking artefacts

[`inspect_f0()`](https://chenchenzi.github.io/citationtone_hub/reference/inspect_f0.md)
runs three complementary checks: tokens whose per-token maximum sits
more than `z_threshold` SDs above, or whose minimum more than
`z_threshold` SDs below, the speaker’s other tokens (extreme-value),
tokens whose median is unusual for their speaker and tone (token-level),
and individual samples where the rate of f0 change exceeds physiological
plausibility (sample-level; Sundberg 1973, Steffman & Cole 2022).

The token-level check is tone-relative, so it runs only when a `tone`
column is available. If your tone categories are not yet known (for
example before the clustering / tone-discovery step,
[`cluster_f0()`](https://chenchenzi.github.io/citationtone_hub/reference/cluster_f0.md)),
call
[`inspect_f0()`](https://chenchenzi.github.io/citationtone_hub/reference/inspect_f0.md)
with `tone = NULL`: the speaker-level extreme-value and sample-level
jump checks still run, and only the token-level check is skipped, with
the `tone` column omitted from the output.

``` r

inspected <- inspect_f0(sample_f0,
                        f0      = "f0_Hz",
                        token   = "token",
                        time    = "time",
                        speaker = "speaker",
                        tone    = "tone")

# How many tokens were flagged overall?
inspected |>
  distinct(token, .keep_all = TRUE) |>
  count(flagged_token)
#> # A tibble: 2 × 2
#>   flagged_token     n
#>   <lgl>         <int>
#> 1 FALSE          1586
#> 2 TRUE            262
```

The `flag_notes` column gives a human-readable reason for each flagged
sample (e.g., `"max too high; jump (rise)"`). On the live app, the
Inspect tab lets you click through flagged tokens one by one.

## Fit token-level polynomials

[`fit_polynomial()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_polynomial.md)
returns one row per token with Legendre polynomial coefficients (`c0`,
`c1`, `c2`, …). Useful as features for downstream classifiers, or as a
compact summary of contour shape.

``` r

poly_coefs <- fit_polynomial(normed,
                             f0      = "f0_st",
                             token   = "token",
                             time    = "time",
                             speaker = "speaker",
                             tone    = "tone",
                             degree  = 2)
head(poly_coefs)
#> # A tibble: 6 × 6
#>   token            speaker  tone    c0    c1    c2
#>   <chr>            <chr>   <int> <dbl> <dbl> <dbl>
#> 1 dc102一1s22.3525 dc102       6 -1.53  3.86 0.114
#> 2 dc102一2s22.9425 dc102       6 -1.07  2.62 0.282
#> 3 dc102一3s23.5725 dc102       6 -1.37  2.79 0.474
#> 4 dc102一4s24.1425 dc102       6 -1.14  1.76 0.732
#> 5 dc102一5s24.7925 dc102       6 -1.09  1.90 0.296
#> 6 dc102一6s25.3125 dc102       6 -1.87  2.14 1.28
```

Interpretation:

- `c0` ≈ token-level mean f0 (in semitones, relative to speaker mean)
- `c1` ≈ linear slope across the contour (positive = rising)
- `c2` ≈ curvature (positive = U-shaped, negative = inverted-U)

## Fit a Growth Curve Analysis (GCA)

[`fit_gca()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_gca.md)
is a convenience wrapper around
[`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) with sensible
defaults for tone-shape modelling: orthogonal polynomials on per-token
normalised time, plus conventional random effects on speaker and item,
and on each speaker’s tones (`speaker:tone`, with 3 or more speakers).
For items that occur with more than one tone, such as `ipa` in the
sample data, `random_slope_item_tone = TRUE` adds a random intercept and
slopes for each item and tone pair (`ipa:tone`). For non-standard model
structures, call
[`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) directly.

``` r

# (Skipped on package build for speed; uncomment to run locally.)
gca <- fit_gca(normed,
               f0      = "f0_st",
               time    = "time",
               token   = "token",
               tone    = "tone",
               speaker = "speaker",
               item    = "char",                 # use Chinese char as item
               degree  = 2,
               random_slope_speaker = FALSE,
               random_slope_item    = FALSE)

# Population-level per-tone curves
preds <- predict_gca(gca, n = 100)
ggplot(preds, aes(time, f0_predicted, colour = tone)) +
  geom_line(linewidth = 1)
```

## Fit a GAMM and check its diagnostics

[`fit_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_gamm.md)
wraps [`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) with the
smooth structure recommended for tone contours (Sóskuthy 2017): a
reference smooth plus per-tone difference smooths, by-speaker random
smooths, and an optional AR1 correction for the strong within-token
autocorrelation of densely-sampled f0 (`use_ar1 = TRUE`; the app’s GAMM
tab enables it by default). The AR1 parameter rho is estimated from the
lag-1 autocorrelation of the residuals *within* tokens, so token
boundaries do not bias it.
[`diagnose_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/diagnose_gamm.md)
then answers the model-checking questions in one call: is the basis
dimension `k` large enough, are the residuals well-behaved, and did the
AR1 correction actually remove the autocorrelation.

``` r

# (Skipped on package build for speed; uncomment to run locally.)
gamm <- fit_gamm(normed,
                 f0      = "f0_st",
                 time    = "time",
                 token   = "token",
                 tone    = "tone",
                 speaker = "speaker",
                 item    = "char",
                 use_ar1 = TRUE)

# Population-level per-tone curves, same schema as predict_gca()
preds <- predict_gamm(gamm, n = 100)
ggplot(preds, aes(time, f0_predicted, colour = tone)) +
  geom_line(linewidth = 1)

# Model checking: basis-dimension (k) check, residual panels, per-token
# residual ACF (AR1-whitened when use_ar1 = TRUE), and concurvity
diag <- diagnose_gamm(gamm)
diag$k_check
head(diag$acf)
```

## Convert to Chao tone numerals

[`contour_to_chao()`](https://chenchenzi.github.io/citationtone_hub/reference/contour_to_chao.md)
reduces per-tone mean (or model-predicted) contours into Chao numerals,
5-level digit strings like `55`, `35`, or `214`. Give it
speaker-normalised f0, here the semitone mean contours from above:
averaging Hz over speakers would mix higher and lower voices. (The app’s
Summarise tab converts raw f0 to LZ by speaker before converting.)

``` r

chao <- contour_to_chao(mean_contour)
chao[, c("tone", "refline", "interval", "shape")]
#>   tone refline interval         shape
#> 1    1      22       22 mid-low level
#> 2    2     212       12        rising
#> 3    3      33       32       falling
#> 4    4      45       55    high level
#> 5    5      31       21       falling
#> 6    6      23       23        rising
```

By default the numerals are read from the two ends of each contour. To
leave out effects of neighbouring consonants and of voicing starting or
stopping, read a shorter part with `start_at` and `end_at`, here without
the first and last 5%:

``` r

chao_mid <- contour_to_chao(mean_contour, start_at = 0.05, end_at = 0.95)
chao_mid[, c("tone", "refline", "interval")]
#>   tone refline interval
#> 1    1      22       22
#> 2    2      12       12
#> 3    3      33       33
#> 4    4      45       45
#> 5    5      22       21
#> 6    6      23       13
```

Two conversion methods in one pass, both on the range between the lowest
and highest points of the mean contours:

- **`refline`**: reference-line FOR, rounded on the `[1, 5]` scale
- **`interval`**: interval-based FOR, ceiling on the `(0, 5]` scale

The `shape` column summarises the contour (“rising”, “falling”,
“dipping”, etc.) and is derived from the interval numeral via
[`classify_contour()`](https://chenchenzi.github.io/citationtone_hub/reference/classify_contour.md).
Use `shape_from = "refline"` to take it from the reference-line numeral
instead.

## Read a word or phrase as one contour

A Chao numeral describes one syllable, so
[`contour_to_chao()`](https://chenchenzi.github.io/citationtone_hub/reference/contour_to_chao.md)
reads at most three points.
[`contour_to_levels()`](https://chenchenzi.github.io/citationtone_hub/reference/contour_to_levels.md)
reads a contour as one shape. It gives the level at its onset, at each
turn and at its offset, with the time of each as a share of the contour.
It suits words and phrases of more than one syllable, and also shows
where a syllable’s tone turns.

``` r

whole <- contour_to_levels(mean_contour)
whole[, c("tone", "refline", "interval", "times")]
#>   tone refline interval      times
#> 1    1     2 2      2 2     0, 100
#> 2    2   2 1 2    1 1 2 0, 30, 100
#> 3    3     3 3      3 2     0, 100
#> 4    4     4 5      5 5     0, 100
#> 5    5     3 1      2 1     0, 100
#> 6    6   2 1 3    2 1 3 0, 25, 100
```

Here tones 2 and 6 dip before they rise, at 30% and 25% of the contour.
A point is read where the contour lies more than `threshold` Chao units
(0.5 by default) off the line between its neighbours. A move of less
than half of that is a level held, given with its first and last times,
such as `40–60`. `max_points` caps the points read per contour, 6 by
default. On a time in sequence, such as `syllable_tseq`, each tone is
read over its own syllables, and `turn_margin` is a share of the first
and last syllables. In the app, Summarise gives this reading under
*Reading*, *Whole contour*.

## Where to go next

- Browse the [function
  reference](https://chenchenzi.github.io/citationtone_hub/reference/)
  for the full API.
- Run
  [`shinytone::run_app()`](https://chenchenzi.github.io/citationtone_hub/reference/run_app.md)
  locally for the full graphical workflow, including audio processing
  and a Praat script generator.
- Cite the package with `citation("shinytone")` in any work that uses
  it.

## References

- Sóskuthy, M. (2017). Generalised additive mixed models for dynamic
  analysis in linguistics: A practical introduction. arXiv:1703.05339.

- Steffman, J., & Cole, J. (2022). Pitch tracking artefacts and the
  detection of voicing errors in spontaneous speech.

- Sundberg, J. (1973). The acoustics of the singing voice. *Scientific
  American*, 229(3), 82–91.

- Xu, C. (2025). Plastic Mandarin tones: regional identity in prosody.
  *Phonetica*, 82(5), 331–362. <https://doi.org/10.1515/phon-2025-0001>

- Xu, C., & Zhang, C. (2024). A cross-linguistic review of citation tone
  production studies: Methodology and recommendations. *The Journal of
  the Acoustical Society of America*, 156(4), 2538–2565.
  <https://doi.org/10.1121/10.0032356>
