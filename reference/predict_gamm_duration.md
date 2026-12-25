# Predict each tone's contour at a short, a median and a long duration

For a
[`fit_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_gamm.md)
fit with `duration_by_tone = TRUE`, predicts each tone's
population-level contour at several durations of its own: by default the
10th, 50th and 90th percentile of the tone's token durations. The curves
show how duration changes each tone's contour.

## Usage

``` r
predict_gamm_duration(
  gamm_obj,
  probs = c(0.1, 0.5, 0.9),
  n = 200,
  labels = NULL
)
```

## Arguments

- gamm_obj:

  An object of class `"shinytone_gamm"` from
  [`fit_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_gamm.md),
  fitted with a `duration` column and `duration_by_tone = TRUE`.

- probs:

  Percentiles of each tone's token durations, as probabilities. Default
  `c(0.1, 0.5, 0.9)`.

- n:

  Number of time points across the time axis. Default `200`.

- labels:

  A label for each of `probs`. `NULL` (default) gives `"short"`,
  `"median"` and `"long"` for three probabilities in increasing order
  with 0.5 in the middle, and the percentile (`"25%"`) otherwise.

## Value

A data frame with columns `tone`, `duration_label` (a factor with
`labels` as levels, in the order of `probs`), `prob`, `duration` (the
tone's duration at `prob`, in the duration column's units), `time`,
`f0_predicted` and `se`. Tones come in the fit's tone level order. Like
[`predict_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm.md),
it carries the fit's `time_axis` and `n_segments` as attributes.

## Details

The durations are those of the tone's tokens, one value per token (its
mean over the tone's rows the model fits), so a tone is drawn only at
durations its own tokens have. The curve at the 50th percentile is the
one
[`predict_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm.md)
draws. Random effects are left out, and the duration terms are kept, as
in
[`predict_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm.md).

## See also

[`fit_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_gamm.md),
[`predict_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm.md),
[`predict_gamm_surface()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm_surface.md)
for a grid of time and duration,
[`gamm_tone_differences()`](https://chenchenzi.github.io/citationtone_hub/reference/gamm_tone_differences.md).

## Examples

``` r
if (FALSE) { # \dontrun{
fit <- fit_gamm(dat, f0 = "f0_st", time = "time", token = "token",
                tone = "tone", speaker = "speaker", item = "item",
                duration = "token_f0_dur", duration_by_tone = TRUE)
curves <- predict_gamm_duration(fit)
library(ggplot2)
ggplot(curves, aes(time, f0_predicted, colour = duration_label)) +
  geom_line() +
  facet_wrap(~ tone)
} # }
```
