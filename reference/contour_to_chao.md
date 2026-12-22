# Convert per-tone contours to Chao tone numerals

Summarises per-tone contours as Chao tone numerals (Chao 1930): 5-level
digit strings like `"55"`, `"35"`, or `"214"` that describe each contour
by its endpoints and any interior turning point. Two conversion methods
are computed in one pass so the user can compare them (Xu & Zhang 2024).

## Usage

``` r
contour_to_chao(
  contour_data,
  tone_col = "tone",
  time_col = "time",
  f0_col = "f0_predicted",
  threshold = 0.5,
  raw_data = NULL,
  raw_token = "token",
  raw_f0 = "f0",
  raw_tone = "tone",
  shape_from = c("interval", "refline"),
  start_at = 0,
  end_at = 1,
  turn_margin = 0.1
)
```

## Arguments

- contour_data:

  Per-tone contour data, typically from
  [`compute_mean_contour()`](https://chenchenzi.github.io/citationtone_hub/reference/compute_mean_contour.md),
  [`predict_gca()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gca.md),
  or
  [`predict_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm.md).
  Must contain `tone`, `time`, and `f0_predicted` columns (or rename via
  the `tone_col`, `time_col`, `f0_col` arguments).

- tone_col, time_col, f0_col:

  Column names within `contour_data`.

- threshold:

  Chao-units threshold for turning-point detection. Default `0.5`. See
  Details.

- raw_data, raw_token, raw_f0, raw_tone:

  Deprecated and ignored, with a warning. They supplied token-level data
  for a third, "robust" method, which has been removed: its range, one
  SD beyond the mean token extremes, squeezed averaged contours towards
  the middle digits and moved more with pitch-tracking errors than the
  range of the contours themselves.

- shape_from:

  Which numeral the `shape` name describes: `"interval"` (the default)
  or `"refline"`. The two can differ, so a tone can be `"rising"` by one
  and `"dipping"` by the other.

- start_at, end_at:

  Where on the 0-1 time axis to start and stop reading each contour. The
  defaults, 0 and 1, read all of it. `start_at` can be 0 to 0.25 and
  `end_at` 0.75 to 1. See Details.

- turn_margin:

  The share of the part read (the whole contour unless `start_at` or
  `end_at` is set) left out of the turning-point search at each end,
  from 0 to 0.2. Default 0.1, a search from 10% to 90% of it. See
  Details.

## Value

A data frame with one row per tone, containing:

- `tone`: tone label. The rows are in the order of the levels of a
  factor tone column, or else in the order the tones first appear in
  `contour_data`, which for
  [`compute_mean_contour()`](https://chenchenzi.github.io/citationtone_hub/reference/compute_mean_contour.md),
  [`predict_gca()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gca.md)
  and
  [`predict_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm.md)
  is the order of
  [`sort_tones()`](https://chenchenzi.github.io/citationtone_hub/reference/sort_tones.md)
  (or of a factor's levels).

- `n_digits`, `n_digits_int`: number of digits (`2` or `3`) in the
  reference-line and interval-based numerals.

- `refline`: reference-line method numeral, e.g. `"55"`.

- `interval`: interval-based numeral, e.g. `"45"`.

- `shape`: shape name from
  [`classify_contour()`](https://chenchenzi.github.io/citationtone_hub/reference/classify_contour.md)
  applied to the numeral chosen in `shape_from`.

- `dip`, `peak`: how far the lowest (highest) point between
  `turn_margin` and `1 - turn_margin` of the part read lies below
  (above) both endpoints, in Chao units on the reference-line scale;
  zero or negative when the contour has no dip (peak). The larger of the
  two is sampled as a turning point when it exceeds `threshold`; it adds
  a middle digit where that digit shows the turn (see Details).

- `move`: the change from onset to offset, in Chao units on the
  reference-line scale (positive for a rise, negative for a fall).

- `progress`, `timing`: the share of `move` done halfway between
  `start_at` and `end_at` (0.5 by default), and its name, `"early"`
  (above 0.75), `"mid"` or `"late"` (below 0.25). `NA` for a movement
  under half a unit or a sampled turning point (see Details).

- `t_first`, `t_last`: the first and last time at which the tone's
  contour has f0. When `t_first` is above 0 or `t_last` is below 1, the
  contour misses that end of the axis. Its onset or offset digit is then
  read from the nearest measured point, held flat, and so are `move`,
  `progress` and `timing`. With `start_at` and `end_at`, this applies
  when `t_first` is above `start_at` or `t_last` is below `end_at`.

- `sample_times`, `ref_continuous`, `int_continuous`: list columns of
  the per-sample numeric values underlying the digit strings, useful for
  plotting or further analysis. When a turning point is sampled these
  have three values even if a numeral keeps only two digits. The times
  are on the time axis of `contour_data`, so the first is `start_at` and
  the last `end_at`.

Seven attributes are attached to the returned data frame: `f0_min` and
`f0_max`, the lowest and highest points of the contours between
`start_at` and `end_at`, which set the range, `threshold`, `shape_from`,
`start_at`, `end_at` and `turn_margin`.

## Details

### The two conversion methods

Both use Fraction of Range (FOR) normalisation, which maps f0 onto a
bounded scale between `f0_min` and `f0_max`, the lowest and highest
points of `contour_data`. With mean contours from
[`compute_mean_contour()`](https://chenchenzi.github.io/citationtone_hub/reference/compute_mean_contour.md),
each of these points is itself an average over tokens, not a single f0
measurement. The two methods differ in how scaled values are mapped to
Chao digits.

- **Reference-line FOR on `[1, 5]`**:
  `f0' = (f0 - f0_min) / (f0_max - f0_min) * 4 + 1`, then rounded. Five
  reference lines at integer values; each sampled point snaps to the
  nearest integer.

- **Interval-based FOR on `(0, 5]`**:
  `f0' = (f0 - f0_min) / (f0_max - f0_min) * 5`, then ceilinged. Five
  equal-width intervals; each sampled point is assigned to its interval
  via [`ceiling()`](https://rdrr.io/r/base/Round.html).

### Input scale

Both methods are linear in the units of the input, so the input sets the
pitch scale of the numerals. Semitones and LZ from
[`normalise_f0()`](https://chenchenzi.github.io/citationtone_hub/reference/normalise_f0.md)
give a log-frequency scale, on which equal steps are equal pitch ratios,
as pitch is heard; Hz and z-scores give a scale linear in Hz. Negative
values, as in speaker-normalised f0, need no special handling.

f0 in Hz from several speakers should be normalised by speaker first,
for example to LZ, the log z-score of Zhu (1999): averaging Hz mixes
higher and lower voices, which shifts the mean contours. The app's Chao
tab converts raw f0 to LZ by speaker automatically.

### Turning-point detection

For each tone, the function samples the contour either at its two
endpoints or at the two endpoints plus one interior turning point. The
turning point is the lowest point in the search window (by default from
10% to 90% of the part read; see below) if it lies below both endpoints
(a *dip*), or the highest point if it lies above both (a *peak*),
whichever goes further, and it is sampled when it goes more than
`threshold` Chao units beyond the nearer endpoint.

The search window leaves out `turn_margin` at each end of the part read,
by default 0.1 (10%), so that a bend right next to the onset or offset
does not become a middle digit. It can be set from 0 to 0.2. A wider
margin can miss real turns near the ends. On the sample data (LZ mean
contours), margins from 0 to 0.1 gave the same numerals, for all
speakers together and for each of the 13 speakers alone. All speakers
together gave the same numerals up to 0.2. For single speakers, wider
margins changed one tone (from 0.125) or two (at 0.2) of the 78, because
a peak at 85% to 90% fell outside the search. The limits of the window
are rounded to a grid of 200 points, so they can differ from the margin
by up to one grid step (1/199).

Each scale then keeps the middle digit only if it differs from both
endpoint digits. A middle digit that repeats an endpoint digit merges
into it, since the turn is too shallow to show at five levels: `23`, not
`223` (which would read as a late rise). The turning point lies beyond
both endpoints, so its digit can only match an endpoint digit or go past
it. The two scales round differently, so a tone can get two digits on
one and three on the other.

The default `threshold = 0.5` (half a Chao unit on the `[1, 5]` scale)
is a conservative choice. Lower thresholds sample more turning points
and so give more 3-digit numerals, useful for tonally rich languages (a
sampled turn too shallow to show is still left out). Any value from 4
(the height of the scale) up means no turning point is sampled. The
`dip` and `peak` columns report how far each tone's turning point goes,
so a tone close to the threshold, whose digit count depends on it, can
be spotted.

### The part of the contour that is read

By default the onset and offset digits are read at 0 and 1 on the time
axis, the two ends of each contour as extracted. These ends can carry
effects of neighbouring consonants and of voicing starting or stopping,
so some studies leave them out. There is no agreed amount. `start_at`
and `end_at` set where reading starts and stops: with 0.05 and 0.95, the
first and last 5% of each contour are left out. The f0 range, the
turning point (between 10% and 90% by default) and the timing (at 50%)
are then all taken from the part between them, as if it were the whole
contour. A value at `start_at` or `end_at` that falls between two time
points is interpolated.

At most a quarter can be left out at each end, so the middle half is
always read. Leaving out too much can remove part of the tone itself,
such as the start of a fall. Choose the two values before looking at the
numerals, use the same ones for all tones, and report them. Speaker
normalisation and model fitting come before this step, so they still use
all of the f0.

### Timing of rises and falls

The numerals give pitch levels, not when a contour moves: an early and a
late rise between the same levels get the same digits. So for a rise or
a fall the function also reports how much of the movement is done at the
middle of the contour. `move` is the change from onset to offset, and
`progress` is the share of it covered halfway between `start_at` and
`end_at`. By default this is 0.5 on the time axis, which on the axes of
[`compute_mean_contour()`](https://chenchenzi.github.io/citationtone_hub/reference/compute_mean_contour.md),
[`normalise_time_token()`](https://chenchenzi.github.io/citationtone_hub/reference/normalise_time_token.md)
and
[`normalise_time_landmarks()`](https://chenchenzi.github.io/citationtone_hub/reference/normalise_time_landmarks.md)
is halfway between the first and last f0: 0.5 for a movement spread
evenly over the contour, 0 for a contour that stays level until 50% and
then moves, and 1 for one that has finished moving by 50%. `timing`
names it, with cut-offs midway between these: `"early"` above 0.75,
`"late"` below 0.25 and `"mid"` in between. A contour that stays level
and then moves in a straight line is late once the level part lasts more
than a third of it. One that dips slightly before it rises is late too,
so check `dip`.

Both are `NA` for a movement of less than half a Chao unit, too small to
time, and for a tone with a sampled turning point, which is not a simple
rise or fall. They describe the contour on normalised time, so they give
proportional, not absolute, timing, and tokens that differ in timing
average towards `"mid"`.

### Time axis

Time must run from 0 at the onset to 1 at the offset, as in the output
of
[`compute_mean_contour()`](https://chenchenzi.github.io/citationtone_hub/reference/compute_mean_contour.md)
and
[`predict_gca()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gca.md).
Both put each token on one 0-1 axis, from its first f0 to its last, so a
token that spans several syllables gets one numeral for the whole word.
For one numeral per syllable, make each syllable its own token, labelled
by the word's tone pattern and the syllable's place, on the
within-syllable time `<tier>_t01` from
[`normalise_time_landmarks()`](https://chenchenzi.github.io/citationtone_hub/reference/normalise_time_landmarks.md),
which runs from each syllable's first f0 to its last. Time outside
`[0, 1]` is an error, and so are
[`predict_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm.md)
contours across several segments of a sequential axis. A contour that
starts more than a quarter of the way into the part that is read (after
0.25 by default), or ends before its last quarter (before 0.75 by
default), gives a warning. An end digit that it does not reach is read
at its nearest measured point, but its turning point and timing at fixed
points of the part read. A contour misses 0 or 1 only on a time column
used as it is (see
[`resolve_time_norm()`](https://chenchenzi.github.io/citationtone_hub/reference/resolve_time_norm.md)):
`time_prop` with no f0 at an end point, a 0-1 column made by an older
version, or a subset taken after a column was made. It is held flat from
its first or last point, so its onset, offset and timing are
extrapolated; `t_first` and `t_last` show where it starts and stops.
Rows with no tone, time or f0 are left out. So is a tone with f0 at
fewer than two time points, with a warning, and it does not set the
range.

## References

Chao, Y. R. (1930). A system of tone-letters. *Le Maître Phonétique*,
30, 24–27.

Zhu, X. (1999). *Shanghai Tonetics*. LINCOM Europa.

Xu, C., & Zhang, C. (2024). A cross-linguistic review of citation tone
production studies: Methodology and recommendations. *The Journal of the
Acoustical Society of America*, 156(4), 2538–2565.
[doi:10.1121/10.0032356](https://doi.org/10.1121/10.0032356)

## See also

- [`compute_mean_contour()`](https://chenchenzi.github.io/citationtone_hub/reference/compute_mean_contour.md)
  for one common upstream step.

- [`classify_contour()`](https://chenchenzi.github.io/citationtone_hub/reference/classify_contour.md)
  for the shape classification helper.

- [`predict_gca()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gca.md)
  and
  [`predict_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm.md)
  for model-based contour sources.

## Examples

``` r
data(sample_f0)
# Normalise by speaker first (here LZ), so that higher and lower voices
# are averaged on a common scale.
lz <- normalise_f0(sample_f0, f0 = "f0_Hz", speaker = "speaker",
                   tone = "tone", method = "lz")
mc <- compute_mean_contour(lz, token = "token", f0 = "f0_lz",
                           time = "time", tone = "tone")
chao <- contour_to_chao(mc)
chao[, c("tone", "refline", "interval", "shape")]
#>   tone refline interval         shape
#> 1    1      32       22 mid-low level
#> 2    2     212       12        rising
#> 3    3      32       32       falling
#> 4    4      45       55    high level
#> 5    5      31       21       falling
#> 6    6      23       23        rising

# Leave out the first and last 5% of each contour
chao_mid <- contour_to_chao(mc, start_at = 0.05, end_at = 0.95)
chao_mid[, c("tone", "refline", "interval", "shape")]
#>   tone refline interval         shape
#> 1    1      22       22 mid-low level
#> 2    2      12       12        rising
#> 3    3      33       33     mid level
#> 4    4      45       45        rising
#> 5    5      22       21       falling
#> 6    6      23       13        rising

# Semitones also give numerals on a log-frequency scale, but keep each
# speaker's own pitch range.
st <- normalise_f0(sample_f0, f0 = "f0_Hz", speaker = "speaker",
                   tone = "tone", method = "semitone")
mc_st <- compute_mean_contour(st, token = "token", f0 = "f0_st",
                              time = "time", tone = "tone")
chao_st <- contour_to_chao(mc_st)
chao_st[, c("tone", "refline", "interval", "shape")]
#>   tone refline interval         shape
#> 1    1      22       22 mid-low level
#> 2    2     212       12        rising
#> 3    3      33       32       falling
#> 4    4      45       55    high level
#> 5    5      31       21       falling
#> 6    6      23       23        rising
```
