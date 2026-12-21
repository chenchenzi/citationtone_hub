# Compare GAMM fits by AIC

Puts the AIC of two or more
[`fit_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_gamm.md)
models side by side, all with the same AR1 value. It can help to judge,
for instance, whether the data support by-item smooths, or terms that
let duration change each tone's contour. Read the result with the
caution in Details.

## Usage

``` r
compare_gamm(..., rho = NULL)
```

## Arguments

- ...:

  Two or more objects of class `"shinytone_gamm"` from
  [`fit_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_gamm.md),
  or one list of them. Names, if given, label the rows. One object gives
  its AIC at `rho`.

- rho:

  The AR1 value for all models, between -1 and 1, where 0 is no AR1
  correction. The default, `NULL`, takes the first model's (0 when it
  has none).

## Value

A data frame with one row per model, in the order given, and the columns

- `model`: the name given, or `Model 1`, `Model 2`, and so on.

- `formula`: the model formula with the user's column names.

- `df`: effective degrees of freedom, as AIC counts them.

- `AIC`: the AIC at the shared `rho`.

- `delta_AIC`: the difference from the lowest AIC, which has 0.

The shared `rho` is in its `rho` attribute.

## Details

AIC values can be compared only when the models are fitted to the same
f0 values in the same rows and tokens, so anything else is an error.

The AR1 value (`rho`) has to be the same too.
[`fit_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_gamm.md)
estimates it for each model from that model's residuals, and a small
difference in `rho` can change AIC more than a term in the model does.
Here every model is taken at one `rho`, by default that of the first. A
model fitted with another value is fitted again with this one, which
takes about as long as a fit without an AR1 correction.

AIC is that of [`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html):
the likelihood includes the AR1 part, and the degrees of freedom are the
effective ones, corrected for the uncertainty in the smoothing
parameters (Wood et al. 2016). There are no p-values. A test of two
models with different fixed effects needs fits by maximum likelihood,
which `bam(discrete = TRUE)` does not give.

### Reading the difference

A lower AIC is better, but here AIC can favour the larger model when
there is no effect. The models have no term for single tokens, so
differences between tokens can pass for effects of their item or their
duration.

This was checked on
[sample_f0](https://chenchenzi.github.io/citationtone_hub/reference/sample_f0.md),
with the models of the example below. The item labels (`ipa`) were
shuffled among the tokens of each speaker and tone, six times, so that
no effect of item was left. By-item smooths still had the lower AIC, by
5 to 109 points. With the durations of the f0 contours shuffled in the
same way, `duration_by_tone = TRUE` had the lower AIC by 92 to 266
points. With the real labels and durations, the differences were 7,287
and 738. The same check on your own data shows how large a difference
has to be.

A lower AIC for by-item smooths does not have to come from contour
shape. The smooths by tone also let an item's overall f0 differ between
tones.

AIC is a guide. The random effects should also follow from the design of
the study.

## References

Wood, S. N., Pya, N., & Säfken, B. (2016). Smoothing parameter and model
selection for general smooth models. *Journal of the American
Statistical Association*, 111(516), 1548–1563.
[doi:10.1080/01621459.2016.1180986](https://doi.org/10.1080/01621459.2016.1180986)

## See also

[`fit_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_gamm.md)
for the fits,
[`diagnose_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/diagnose_gamm.md)
to check each.

## Examples

``` r
if (FALSE) { # \dontrun{
data(sample_f0)
normed <- normalise_f0(sample_f0, f0 = "f0_Hz",
                       speaker = "speaker", tone = "tone")
fit <- function(...) fit_gamm(normed, f0 = "f0_st", time = "time",
                              token = "token", tone = "tone",
                              speaker = "speaker", item = "ipa",
                              smooth_type = "difference",
                              random_smooth = "ref_diff",
                              use_ar1 = TRUE, ...)
compare_gamm("item intercept" = fit(),
             "item smooths"   = fit(random_smooth_item = "ref_diff"))
} # }
```
