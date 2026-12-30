# Read a whole contour as levels with their times

Reads each tone's contour as one shape, as for a word or phrase whose
tones are not split by syllable. It gives the level at the onset, at
each turn and at the offset, on the same Chao scales as
[`contour_to_chao()`](https://chenchenzi.github.io/citationtone_hub/reference/contour_to_chao.md),
with the time of each. A Chao numeral describes one syllable's tone, so
[`contour_to_chao()`](https://chenchenzi.github.io/citationtone_hub/reference/contour_to_chao.md)
reads at most three points; this reading has no such limit, up to
`max_points`.

## Usage

``` r
contour_to_levels(
  contour_data,
  tone_col = "tone",
  time_col = "time",
  f0_col = "f0_predicted",
  threshold = 0.5,
  max_points = 6,
  start_at = 0,
  end_at = 1,
  turn_margin = 0.1
)
```

## Arguments

- contour_data:

  A data frame with one contour per tone, such as the output of
  [`compute_mean_contour()`](https://chenchenzi.github.io/citationtone_hub/reference/compute_mean_contour.md),
  [`predict_gca()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gca.md)
  or
  [`predict_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm.md).
  Time runs from 0 at the onset to 1 at the offset. A sequential axis,
  such as a GAMM fit on `<tier>_tseq` or `<tier>_tbound` (attribute
  `time_axis` `"sequential"`, or a time column of that name), runs from
  0 to the number of segments. Each tone is then read from 0 to its own
  number of segments, the whole number at or above its last time, so a
  word of two syllables and one of three are both read on 0 to 1. A
  fit's curves run over the whole axis, so each tone's curve is first
  cut to where its fitted rows are, from the `time_coverage` attribute
  of
  [`predict_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm.md)
  and
  [`predict_gca()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gca.md).
  The extrapolated part is left out. On such an axis the syllables meet
  at whole numbers. Mean contours from
  [`compute_mean_contour()`](https://chenchenzi.github.io/citationtone_hub/reference/compute_mean_contour.md)
  on a `<tier>_tseq` or `<tier>_tbound` run from 0 to 1, and their
  `segment_bounds` attribute says where the syllables meet.

- tone_col, time_col, f0_col:

  Names of the tone, time and f0 columns.

- threshold:

  How far, in Chao units on the reference-line scale, a point must lie
  off the line between its neighbours to be read. Points less than half
  of it apart are one level held. The default is 0.5, the turning-point
  threshold of
  [`contour_to_chao()`](https://chenchenzi.github.io/citationtone_hub/reference/contour_to_chao.md).

- max_points:

  The most points read per contour, with the onset and the offset, as a
  whole number from 2 to 20. The default is 6.

- start_at, end_at:

  The part of each contour to read, as in
  [`contour_to_chao()`](https://chenchenzi.github.io/citationtone_hub/reference/contour_to_chao.md):
  `start_at` from 0 to 0.25 and `end_at` from 0.75 to 1. The range, the
  points and the times are all taken from this part. The times returned
  are on the 0-1 axis of the whole contour.

- turn_margin:

  The margin at each end of the part read where no turn is searched,
  from 0 to 0.2, as a share of the part read, as in
  [`contour_to_chao()`](https://chenchenzi.github.io/citationtone_hub/reference/contour_to_chao.md).
  For a contour of several segments whose boundaries are known, such as
  a word of several syllables (see `contour_data`), it is a share of the
  segment where the part read starts and of the one where it ends
  instead, at most `turn_margin` of the part read. For a word read whole
  with the default 0.1, no turn is searched in the first 10% of its
  first syllable or the last 10% of its last.

## Value

A data frame with one row per tone:

- `tone`.

- `refline`, `interval`: the levels' digits on the reference-line and
  interval scales, in order, separated by spaces (`"5 2 4"`). The spaces
  keep them apart from Chao numerals.

- `times`: the time of each level, as a percentage of the contour,
  separated by commas. A level held over a span gives its first and last
  times, joined by a dash.

- `n_levels`, `n_points`: the number of levels and of points read.

- `capped`: `TRUE` when the contour has more points than `max_points`,
  so some were left out. A higher `max_points`, up to 20, reads more of
  them.

- `t_first`, `t_last`: where the tone's contour has f0, on the 0-1 axis.

- List columns, one value per level: `t_start` and `t_end` (on the 0-1
  axis of the whole contour), `ref_continuous` and `int_continuous`
  (each level's value on the two scales). And one value per point:
  `point_times` and `point_ref`.

Attributes `f0_min` and `f0_max` give the range of the part read, and
`threshold`, `max_points`, `start_at`, `end_at` and `turn_margin` the
settings. Attribute `segment_bounds`, for contours whose segments are
known, is a named list with one numeric vector per tone. It gives where
the tone's segments meet on the 0-1 axis of the whole contour, and is
empty for a tone of one segment.

## Details

The points are found by simplifying the contour on the reference-line
scale `[1, 5]`. The reading starts from the onset and the offset. It
then adds the point that lies farthest above or below the line between
the points kept on either side of it, while that point lies more than
`threshold` Chao units off the line. Turns are searched from
`turn_margin` to `1 - turn_margin` of the part read, as in
[`contour_to_chao()`](https://chenchenzi.github.io/citationtone_hub/reference/contour_to_chao.md).
For a word whose syllables are known, the margin is a share of its first
and last syllables instead (see `turn_margin`). A point where the
contour only bends, falling (or rising) on both sides, is no turn and is
left out. The points kept are the turns, where the contour changes
direction, and the ends of levels held. A turn is read at the highest or
lowest point of the contour between its neighbours. Neighbouring points
whose values lie less than half of `threshold` apart are one level held
over a span, read at the mean of their values. At a turn, a level held
is kept only where one point there would leave the contour more than
`threshold` off the lines to its neighbours. With more than `max_points`
points, points are left out one at a time, until `max_points` or fewer
remain. The search keeps the readings that can keep the most levels, and
returns the one with the most levels that lies closest to the contour.
Each level then takes a digit on both scales,
[`round()`](https://rdrr.io/r/base/Round.html) on the reference-line
scale `[1, 5]` and [`ceiling()`](https://rdrr.io/r/base/Round.html) on
the interval scale `(0, 5]`.

The levels describe the f0 shape across the contour, not the tone of
each syllable. f0 often drifts down over a word, so a late high can read
lower than an early one. GAMM predictions suit this reading best. A GCA
curve has few turns (a cubic has at most two), and mean f0 keeps the
effect of consonants on f0, which can read as a turn.

## See also

[`contour_to_chao()`](https://chenchenzi.github.io/citationtone_hub/reference/contour_to_chao.md)
for one Chao numeral per syllable, and its references for the two
scales.

## Examples

``` r
# Two made-up words of three syllables, H L H and L H L
t <- seq(0, 1, length.out = 31)
step <- function(levels) levels[pmin(3, floor(t * 3) + 1)]
contours <- data.frame(
  tone = rep(c("HLH", "LHL"), each = 31),
  time = rep(t, 2),
  f0_predicted = c(step(c(220, 150, 210)), step(c(150, 220, 150))))
lv <- contour_to_levels(contours)
lv[, c("tone", "refline", "interval", "times")]
#>   tone refline interval               times
#> 1  HLH   5 1 4    5 1 5 0–30, 34–63, 67–100
#> 2  LHL   1 5 1    1 5 1 0–30, 34–63, 67–100
```
