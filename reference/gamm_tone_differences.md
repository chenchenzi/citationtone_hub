# Pairwise differences between the predicted tone contours of a GAMM

For each pair of tones, the difference between their population-level
contours from a
[`fit_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_gamm.md)
fit, along the time axis, with a pointwise 95% confidence interval.
Where the interval excludes 0, the two tones differ there.

## Usage

``` r
gamm_tone_differences(gamm_obj, pairs = NULL, against = NULL, n = 200)
```

## Arguments

- gamm_obj:

  An object of class `"shinytone_gamm"` from
  [`fit_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_gamm.md).

- pairs:

  The pairs of tones, each as `c(A, B)` for B minus A: a list of such
  vectors, one such vector, or a two-column matrix or data frame with A
  in the first column. `NULL` (default) gives every pair, with A before
  B in the fit's tone level order.

- against:

  One tone, or `NULL` (default). With a tone, each other tone minus that
  tone. Give `pairs` or `against`, not both.

- n:

  Number of time points across the time axis. Default `200`.

## Value

A data frame with columns `pair` (a factor that names the pair as B, a
minus sign (U+2212) and A, with its levels in the order of the pairs),
`tone_a`, `tone_b`, `time`, `diff` (B minus A, on the scale of the f0
column), `se`, `lower` and `upper` (`diff` minus and plus 1.96 `se`) and
`excludes_zero` (`TRUE` where the interval excludes 0). It carries the
fit's `time_axis` and `n_segments` as attributes, and with
`duration_by_tone = TRUE` also `duration_at`, the duration each tone is
at.

## Details

The difference of tones A and B at each time point is \\(X_B - X_A)
\beta\\, where \\X_A\\ and \\X_B\\ are the rows of the model's linear
predictor matrix for the two curves of
[`predict_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm.md)
and \\\beta\\ the coefficients. Its standard error is the square root of
the diagonal of \\(X_B - X_A) V_p (X_B - X_A)^T\\, with \\V_p\\ the
model's Bayesian covariance matrix (`model$Vp`). This is what
`itsadug::get_difference()` and `itsadug::plot_diff()` compute, with
`rm.ranef = TRUE`. The settings are those of
[`predict_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm.md):
random effects are left out, and with `duration_by_tone = TRUE` each
tone is at its own median token duration, so a difference includes the
effect of their typical durations. The differences are therefore those
of the curves
[`predict_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm.md)
draws.

The interval is pointwise. Each time point is tested on its own, so over
many time points and pairs, some stretches will exclude 0 by chance.

## See also

[`fit_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_gamm.md),
[`predict_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm.md),
[`predict_gamm_duration()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm_duration.md).

## Examples

``` r
if (FALSE) { # \dontrun{
fit <- fit_gamm(dat, f0 = "f0_st", time = "time", token = "token",
                tone = "tone", speaker = "speaker", item = "item",
                smooth_type = "difference", random_smooth = "ref_diff")
d <- gamm_tone_differences(fit)                 # every pair
d <- gamm_tone_differences(fit, against = "T1") # each tone minus T1
library(ggplot2)
ggplot(d, aes(time, diff)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.25) +
  geom_line() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  facet_wrap(~ pair)
} # }
```
