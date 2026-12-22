# Fit a Growth Curve Analysis (GCA) model to f0 contours

Fits a Growth Curve Analysis model to f0 contours: a linear
mixed-effects regression of f0 on orthogonal polynomial terms of time,
interacted with tone, with conventional by-speaker, by-speaker-and-tone
and by-item random effects, and on request by-item-and-tone ones. GCA is
a standard analysis framework for time-varying dynamic speech data
(Mirman 2014; Xu & Zhang 2024) and is the recommended approach when you
want statistical inference about per-tone shape parameters such as
intercept, slope, and curvature.

This is a convenience wrapper around
[`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) that prepares
the data the way the citation-tone use case typically wants. For
non-standard model structures (custom contrasts, additional fixed
effects, alternative random-effects structures), call
[`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) directly.

## Usage

``` r
fit_gca(
  data,
  f0 = "f0",
  time = "time",
  token = "token",
  tone = "tone",
  speaker = "speaker",
  item = "item",
  degree = 2,
  random_intercept_speaker = TRUE,
  random_intercept_item = TRUE,
  random_slope_speaker = TRUE,
  random_slope_item = FALSE,
  random_slope_speaker_tone = TRUE,
  random_slope_item_tone = FALSE,
  time_normalised = c("auto", "no", "yes")
)
```

## Arguments

- data:

  A long-format data frame with one row per f0 sample.

- f0, time, token, tone, speaker, item:

  Column names for f0, time within token, token ID, tone category,
  speaker ID, and item or word. Tone levels follow a factor's own
  levels, or else
  [`sort_tones()`](https://chenchenzi.github.io/citationtone_hub/reference/sort_tones.md):
  traditional Chinese tone names in their traditional order, then the
  other labels in natural order (`T2` before `T10`, `35` before `214`,
  whether the codes are numbers or text). The first level is the
  reference.

- degree:

  Polynomial degree, one of `1`, `2`, or `3`. Default `2`.

- random_intercept_speaker, random_intercept_item:

  Logical; include a by-speaker or by-item random intercept. Default
  `TRUE`.

- random_slope_speaker, random_slope_item:

  Logical; include by-speaker or by-item random slopes on the
  orthogonal-polynomial terms (`ot1` ... `otK`). Default `TRUE` for
  speaker, `FALSE` for item.

- random_slope_speaker_tone:

  Logical; include a random intercept and random slopes on `ot1` ...
  `otK` for each speaker and tone pairing,
  `(1 + ot1 + ... + otK | speaker:tone)`, Mirman's (2014)
  Subject:Condition term. Default `TRUE`, because tone is the effect
  being tested and each speaker produces each tone a little differently.
  Without this term, differences in tone shape are tested against how
  much single f0 samples vary, and their p-values look stronger than
  they are. The term needs at least 3 speakers in the rows the model
  fits. With 1 speaker it is the same grouping as tone, and with 2 the
  fit is singular. It also needs more rows than its random effects
  (`degree + 1` for each speaker and tone pair), or
  [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) stops. When
  either is not met it is left out with a message, and
  `speaker_tone_note` says why.

- random_slope_item_tone:

  Logical; include a random intercept and random slopes on `ot1` ...
  `otK` for each item and tone pairing,
  `(1 + ot1 + ... + otK | item:tone)`. Default `FALSE`. For items that
  occur with more than one tone (see "Choosing the random-effects
  structure"). It is left out with a message, and `item_tone_note` says
  why, when the rows have no items, when each tone has only one item
  (item and tone pairs would be the same groups as tones), when each
  item has only one tone and a by-item term is in the model, or when the
  rows are no more than its random effects (`degree + 1` for each item
  and tone pair). With one tone per item the term is the same as by-item
  slopes. Next to them it would repeat them. Next to the by-item
  intercept alone, its intercept would repeat that one, so it is left
  out, and `random_slope_item = TRUE` gives each item its own shape.
  With no by-item term it stays, and gives the same model as
  `random_slope_item = TRUE`. Either this term or the speaker-by-tone
  term is also left out when adding it would narrow the rows the model
  fits (to those with an item, or with a speaker) so that the other
  could not be used.

- time_normalised:

  One of `"auto"` (default: detect an already-normalised `[0, 1]` time
  column and use it as-is), `"no"` (always rescale to `[0, 1]` within
  each token), or `"yes"` (declare the column already normalised). See
  [`resolve_time_norm()`](https://chenchenzi.github.io/citationtone_hub/reference/resolve_time_norm.md).

## Value

An S3 object of class `"shinytone_gca"`, a list with:

- `model`: the fitted
  [lme4::lmerMod](https://rdrr.io/pkg/lme4/man/merMod-class.html)
  object.

- `formula_str`: user-readable formula string (with original column
  names).

- `poly_coefs`: coefs from
  [`stats::poly()`](https://rdrr.io/r/stats/poly.html) needed by
  [`predict_gca()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gca.md).

- `ot_scale`: the factor, \\\sqrt{N - 1}\\, that the
  [`stats::poly()`](https://rdrr.io/r/stats/poly.html) terms were
  multiplied by, also needed by
  [`predict_gca()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gca.md).

- `degree`: polynomial degree.

- `col_names`: original column names (for back-mapping in summary
  tables).

- `time_prenormalised`: logical; was the time column used as-is because
  it was already normalised to `[0, 1]`?

- `time_coverage`: per tone, the first and last normalised time over the
  rows the model fits, as a data frame with `tone`, `t_first` and
  `t_last`. On a rescaled axis every tone runs from 0 to 1. On a time
  column used as it is, such as `time_prop` with no f0 at an end point,
  a tone can stop short of 0 or 1, and
  [`predict_gca()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gca.md)
  then extrapolates its curve to the ends.

- `convergence_warning`: `NULL` or the captured warning message.

- `singular`: logical; is the fit singular
  ([`lme4::isSingular()`](https://rdrr.io/pkg/lme4/man/isSingular.html))?
  Some random effect then has a variance of 0, or is linearly dependent
  on the others in its term, as with a correlation of -1 or 1.

- `speaker_tone`: logical; does the model have the speaker-by-tone term?
  `FALSE` when `random_slope_speaker_tone = FALSE`, or when the rows the
  model fits have fewer than 3 speakers or too few rows for its random
  effects.

- `speaker_tone_note`: `NULL`, or the sentence saying why the
  speaker-by-tone term was left out (also shown as a message).

- `item_tone`: logical; does the model have the item-by-tone term?
  `FALSE` when `random_slope_item_tone = FALSE`, or when it was left
  out.

- `item_tone_note`: `NULL`, or the sentences saying why the item-by-tone
  term was left out (also shown as a message).

- `counts`: the number of observations, speakers, items, tokens and
  tones in the rows the model fits, as a named integer vector.

## Details

### What the function does internally

1.  Within each token, normalise the time axis to `[0, 1]`, from its
    first f0 (0) to its last f0 (1). If the time column is *already*
    normalised (e.g. `token_t01` from
    [`normalise_time_token()`](https://chenchenzi.github.io/citationtone_hub/reference/normalise_time_token.md)),
    it is detected with
    [`time_already_normalised()`](https://chenchenzi.github.io/citationtone_hub/reference/time_already_normalised.md)
    and used as-is, so tokens whose samples do not span the full unit
    interval are not stretched a second time; override with
    `time_normalised`. A `<tier>_tseq` (syllables in sequence) or
    `<tier>_tbound` (in sequence, gap kept) is rescaled per token too: a
    token whose first or last syllable has no values on the axis (on a
    `<tier>_tseq`, f0 at fewer than two times; on a `<tier>_tbound`, no
    f0) is stretched, and its other syllables fill 0 to 1.

2.  Keep the rows the model fits: a finite normalised time, f0 (a finite
    value, above 0 in a column in Hz that
    [`hz_f0_columns()`](https://chenchenzi.github.io/citationtone_hub/reference/hz_f0_columns.md)
    finds) and a tone, and a speaker and item where the model has a term
    for them. With fewer than 3 speakers in these rows, or no more rows
    than the speaker-by-tone term has random effects, leave that term
    out (see `random_slope_speaker_tone`). Leave the item-by-tone term
    out when the rows have no items, when it cannot be told apart from
    tone, when it would repeat by-item slopes or the by-item intercept,
    or when the rows are too few for it (see `random_slope_item_tone`).
    Build orthogonal polynomial terms `ot1`, `ot2`, ..., `otK` on the
    normalised time of these rows using
    [`stats::poly()`](https://rdrr.io/r/stats/poly.html), caching the
    basis coefficients so that
    [`predict_gca()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gca.md)
    can reuse them. Each term is scaled to a standard deviation of 1
    (see "Scale of the time terms" below). Rows without f0 inside a
    token then leave the coefficients unchanged, and rows with no time
    (a landmark axis outside its tier, or outside a segment's
    first-to-last f0) are left out.

3.  Construct an `lmer` formula of the form
    `f0 ~ (ot1 + ... + otK) * tone + (random effects)` using the options
    below to decide which random effects to include.

4.  Fit the model with REML, capturing any convergence warning so the
    caller can decide whether to act on it, and record whether the fit
    is singular
    ([`lme4::isSingular()`](https://rdrr.io/pkg/lme4/man/isSingular.html)).

5.  Return everything bundled as an S3 object of class
    `"shinytone_gca"`, so downstream helpers
    ([`predict_gca()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gca.md),
    [`summary()`](https://rdrr.io/r/base/summary.html), etc.) have what
    they need.

### Choosing the polynomial degree

- `degree = 1`: linear (intercept + slope). Sufficient for purely rising
  or falling contours.

- `degree = 2` (default): linear + quadratic. Captures
  rising/falling/dipping/peaking shapes. The usual choice.

- `degree = 3`: adds a cubic term for sigmoid or S-shaped contours.
  Useful for languages with more elaborate contour shapes.

Higher degrees increase model complexity and the risk of over-fitting;
they also slow the fit and can degrade convergence.

### Scale of the time terms

[`stats::poly()`](https://rdrr.io/r/stats/poly.html) returns columns of
unit length, so on N rows each term has a standard deviation of about
\\1/\sqrt{N}\\ (0.005 on 38,000 rows). Random slopes on such small
values make [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html)
converge slowly. `fit_gca()` therefore multiplies every term by
\\\sqrt{N - 1}\\ (`ot_scale` in the result), which gives each a standard
deviation of 1. This is a linear rescaling. The fitted curves, t values
and tests are unchanged, up to optimiser tolerance. The `ot`
coefficients, their standard errors and the SDs of the random `ot`
slopes change units. A coefficient on `otk` is the change in f0 per
standard deviation of that term. Versions up to 1.0.0 did not rescale,
so their `ot` coefficients are `ot_scale` times larger. lme4's check for
a singular fit depends on the scale of the slopes, so a fit can now be
reported as singular where it was not before, or the reverse.

### Choosing the random-effects structure

The defaults follow conventional GCA practice for citation-tone work
(Mirman 2014): by-speaker random intercepts and slopes on the polynomial
terms, the same for each speaker and tone pairing (`speaker:tone`), plus
a by-item random intercept. The speaker-by-tone term lets each speaker
produce each tone with their own height and shape. Without it,
differences in tone shape are tested against how much single f0 samples
vary, not against how much speakers differ, and their standard errors
come out too small. On
[sample_f0](https://chenchenzi.github.io/citationtone_hub/reference/sample_f0.md)
they were 2 to 5 times smaller for `ot1` and `ot2`. Add by-item slopes
if items vary systematically in shape, or drop random slopes when
convergence is difficult.

An item can carry one tone (a character, `char` in
[sample_f0](https://chenchenzi.github.io/citationtone_hub/reference/sample_f0.md))
or occur with several (a syllable read in more than one tone, `ipa`). In
the second case a word is an item in a tone, and the by-item terms give
an item the same effect in all its tones.
`random_slope_item_tone = TRUE` adds
`(1 + ot1 + ... + otK | item:tone)`, so that each word also gets its own
height and shape. With by-item slopes too, the model separates what an
item shares across its tones, in height and shape, from how it differs
in each tone. With only the by-item intercept, an item shares just its
height across its tones. On
[sample_f0](https://chenchenzi.github.io/citationtone_hub/reference/sample_f0.md)
(`f0_st`, the default model with `ipa` as the item), the standard errors
of the tone differences were about 4 times smaller without the term for
height, and about 2 times smaller for shape. With one tone per item,
`item:tone` is the same grouping as `item`, so the term is the same as
by-item slopes. Use `random_slope_item = TRUE` for such items.

With f0 already centred on each speaker (`f0_st`, z-scores or log
z-scores from
[`normalise_f0()`](https://chenchenzi.github.io/citationtone_hub/reference/normalise_f0.md)),
the speaker-by-tone intercepts take up what the by-speaker intercepts
would explain, so the by-speaker intercept variance can come out at or
near 0 and the fit singular (`singular` in the result). This is
expected, and the fixed effects can still be read. With the variance at
0, leaving that intercept out gives the same fit. To do so while keeping
the by-speaker slopes, fit `(0 + ot1 + ... + otK | speaker)` with
[`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) directly.

## References

Mirman, D. (2014). *Growth Curve Analysis and Visualization Using R*.
Chapman and Hall/CRC.

Bates, D., Mächler, M., Bolker, B., & Walker, S. (2015). Fitting linear
mixed-effects models using lme4. *Journal of Statistical Software*,
67(1), 1–48.
[doi:10.18637/jss.v067.i01](https://doi.org/10.18637/jss.v067.i01)

Xu, C., & Zhang, C. (2024). A cross-linguistic review of citation tone
production studies: Methodology and recommendations. *The Journal of the
Acoustical Society of America*, 156(4), 2538–2565.
[doi:10.1121/10.0032356](https://doi.org/10.1121/10.0032356)

## See also

- [`predict_gca()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gca.md)
  for prediction on a time grid.

- [`fit_polynomial()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_polynomial.md)
  for a per-token (non-mixed-effects) alternative.

- [`fit_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_gamm.md)
  for the GAMM-based alternative when smooth (non-polynomial) tone
  shapes are preferred.

## Examples

``` r
if (FALSE) { # \dontrun{
data(sample_f0)
normed <- normalise_f0(sample_f0,
                       f0      = "f0_Hz",
                       speaker = "speaker",
                       tone    = "tone")
gca <- fit_gca(normed,
               f0      = "f0_st",
               time    = "time",
               token   = "token",
               tone    = "tone",
               speaker = "speaker",
               item    = "char",
               degree  = 2,
               random_slope_speaker      = FALSE,
               random_slope_item         = FALSE,
               random_slope_speaker_tone = TRUE)   # the default
gca$formula_str
# f0_st ~ (ot1 + ot2) * tone + (1 | speaker) +
#   (1 + ot1 + ot2 | speaker:tone) + (1 | char)
predict_gca(gca, n = 100)
} # }
```
