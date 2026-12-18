# Predict population-level f0 smooth curves from a GAMM fit

Generates per-tone population-average smooth curves from a fitted
[`fit_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_gamm.md)
model. Useful for plotting predicted contours with confidence bands,
comparing tones at a glance, or feeding into downstream Chao numeral
summarisation via
[`contour_to_chao()`](https://chenchenzi.github.io/citationtone_hub/reference/contour_to_chao.md).

## Usage

``` r
predict_gamm(gamm_obj, n = 200)
```

## Arguments

- gamm_obj:

  An object of class `"shinytone_gamm"` from
  [`fit_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_gamm.md).

- n:

  Number of time points across the time axis. Default `200`.

## Value

A data frame with columns `time`, `f0_predicted`, `se`, `tone`, carrying
the fit's `time_axis` (`"unit"` or `"sequential"`), `n_segments` and
`time_coverage` (where each tone's fitted rows start and end on the time
axis; `NULL` for a fit made by an earlier version) as attributes of the
same names. A fit with `duration_by_tone = TRUE` also gives
`duration_at`: the duration each tone is drawn at, a numeric vector
named by tone.

## Details

Internally:

1.  Build a per-tone time grid with `n` evenly-spaced points across
    `[0, 1]`, or, for a fit on a sequential landmark axis (`<tier>_tseq`
    or `<tier>_tbound`), across the part of that axis the model was
    fitted to (rows with f0), so the curves keep the segment boundaries
    at whole numbers and are not extrapolated into stretches no token
    was measured in. On a `<tier>_tseq` or `<tier>_tbound` from
    [`normalise_time_landmarks()`](https://chenchenzi.github.io/citationtone_hub/reference/normalise_time_landmarks.md)
    that part is normally `0` to `n`: it is less only when no token has
    f0 in its first or last segment (on a `<tier>_tseq`, f0 at two
    times). On a `[0, 1]` axis the grid always runs from 0 to 1, so a
    tone whose fitted rows stop short of 0 or 1 (on a time column used
    as it is) is extrapolated there; the `time_coverage` attribute shows
    where each tone's rows start and end.

2.  Set random-effect columns (speaker, item, and any random-smooth
    grouping factors) to the first level of their respective factors;
    these reference values are placeholders that don't affect the
    prediction once the corresponding terms are excluded.

3.  Identify the random-effect terms that need to be excluded so the
    prediction reflects only the population-average fixed smooths. A
    by-speaker smooth by tone has one term per tone, and each is
    excluded.

4.  Call [`stats::predict()`](https://rdrr.io/r/stats/predict.html) on
    the mgcv model with `exclude = <random terms>` and `se.fit = TRUE`
    to also return standard errors.

With a duration column, the curves of a fit without `duration_by_tone`
are drawn at the mean duration, with `s(duration)` left out too. A fit
with `duration_by_tone = TRUE` draws each tone at its own median token
duration (the fit's `duration_median`) and keeps the duration terms, so
each curve shows that tone's contour at a typical duration for it.

Predictions are on the scale of the f0 column used to fit the model
(typically semitones if you passed `f0 = "f0_st"` from
[`normalise_f0()`](https://chenchenzi.github.io/citationtone_hub/reference/normalise_f0.md)).

## References

Sóskuthy, M. (2021). Evaluating generalised additive mixed modelling
strategies for dynamic speech analysis. *Journal of Phonetics*, 84,
101017.
[doi:10.1016/j.wocn.2020.101017](https://doi.org/10.1016/j.wocn.2020.101017)

Xu, C., & Zhang, C. (2024). A cross-linguistic review of citation tone
production studies: Methodology and recommendations. *The Journal of the
Acoustical Society of America*, 156(4), 2538–2565.
[doi:10.1121/10.0032356](https://doi.org/10.1121/10.0032356)

## See also

[`fit_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_gamm.md)
for the model fit.
[`contour_to_chao()`](https://chenchenzi.github.io/citationtone_hub/reference/contour_to_chao.md)
for converting the predicted contours to Chao numerals.
[`gamm_tone_differences()`](https://chenchenzi.github.io/citationtone_hub/reference/gamm_tone_differences.md)
for the differences between the curves, and
[`predict_gamm_duration()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm_duration.md)
and
[`predict_gamm_surface()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm_surface.md)
for each tone at several durations.
