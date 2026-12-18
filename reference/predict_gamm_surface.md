# Predict each tone's f0 over a grid of time and duration

For a
[`fit_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_gamm.md)
fit with `duration_by_tone = TRUE`, predicts each tone's
population-level f0 at every combination of time and duration on a grid.
Drawn as a heatmap with contour lines, the grid shows how duration
changes the tone across all its durations, not only at the few that
[`predict_gamm_duration()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm_duration.md)
takes.

## Usage

``` r
predict_gamm_surface(
  gamm_obj,
  range = c(0.05, 0.95),
  n_time = 100,
  n_duration = 50,
  se = TRUE
)
```

## Arguments

- gamm_obj:

  An object of class `"shinytone_gamm"` from
  [`fit_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_gamm.md),
  fitted with a `duration` column and `duration_by_tone = TRUE`.

- range:

  The lowest and highest percentile of each tone's token durations, as
  probabilities. Default `c(0.05, 0.95)`.

- n_time, n_duration:

  Number of points along time and along duration. Defaults `100` and
  `50`.

- se:

  Logical. If `TRUE` (default), also return standard errors. `FALSE` is
  faster.

## Value

A data frame with one row per tone, duration and time point, and columns
`tone`, `duration` (in the duration column's units), `time`,
`f0_predicted` and, with `se = TRUE`, `se`. Tones come in the fit's tone
level order. Like
[`predict_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm.md),
it carries the fit's `time_axis` and `n_segments` as attributes.

## Details

Each tone has its own durations: evenly spaced from the 5th to the 95th
percentile of its token durations by default, so the grid leaves out the
shortest and longest tokens, where the model has little data. A token
has one duration, its mean over the rows the model fits. A tone whose
two percentiles are the same duration is predicted at that one duration
only. Random effects are left out, as in
[`predict_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm.md),
and at the same duration the values are those of
[`predict_gamm_duration()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm_duration.md).
A heatmap does not show uncertainty, so read it with those curves and
their confidence intervals.

`itsadug::fvisgam()` draws the same kind of plot for one tone at a time,
with `rm.ranef = TRUE`.

## See also

[`predict_gamm_duration()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm_duration.md)
for curves at a few durations, with confidence intervals.
[`fit_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_gamm.md),
[`predict_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm.md).

## Examples

``` r
if (FALSE) { # \dontrun{
fit <- fit_gamm(dat, f0 = "f0_st", time = "time", token = "token",
                tone = "tone", speaker = "speaker", item = "item",
                duration = "token_f0_dur", duration_by_tone = TRUE)
surface <- predict_gamm_surface(fit)
library(ggplot2)
ggplot(surface[surface$tone == "1", ], aes(time, duration)) +
  geom_raster(aes(fill = f0_predicted)) +
  geom_contour(aes(z = f0_predicted), colour = "black")
} # }
```
