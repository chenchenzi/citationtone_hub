# Package index

## Launch the app

Run the bundled Shiny UI locally: the same interface as the hosted
version, with no upload limits, and recordings stay on your machine.

- [`run_app()`](https://chenchenzi.github.io/citationtone_hub/reference/run_app.md)
  : Launch the Shinytone app locally

## Read data

Read a CSV in any Unicode encoding, including the UTF-16 files Praat
saves for non-ASCII text. Find the f0 columns in Hz and read their 0 Hz
values as missing, and find other values that may mark no f0, such as
-1. Then screen the rows without f0 (at a token’s start or end, or in
gaps inside it) and remove them, as the app’s Start page does. The gaps
they leave are kept in a voiced_run column, and the time column shows
them as longer steps.

- [`read_csv_utf8()`](https://chenchenzi.github.io/citationtone_hub/reference/read_csv_utf8.md)
  : Read a CSV in any Unicode encoding
- [`zero_hz_to_na()`](https://chenchenzi.github.io/citationtone_hub/reference/zero_hz_to_na.md)
  : Read 0 Hz f0 values as missing
- [`hz_f0_columns()`](https://chenchenzi.github.io/citationtone_hub/reference/hz_f0_columns.md)
  : Find the f0 columns in Hz
- [`suggest_unvoiced()`](https://chenchenzi.github.io/citationtone_hub/reference/suggest_unvoiced.md)
  : Values that may mark rows without f0 in an f0 column in Hz
- [`screen_f0_rows()`](https://chenchenzi.github.io/citationtone_hub/reference/screen_f0_rows.md)
  : Screen f0 data for rows without f0
- [`drop_rows_without_f0()`](https://chenchenzi.github.io/citationtone_hub/reference/drop_rows_without_f0.md)
  : Remove rows without f0 and mark the gaps they leave
- [`flag_f0_tokens()`](https://chenchenzi.github.io/citationtone_hub/reference/flag_f0_tokens.md)
  : Flag tokens with too few samples with f0, or with points missing

## Normalisation

By-speaker semitone, z-score or log z-score (LZ) f0 normalisation, plus
time normalisation from each token’s, or each syllable’s, first f0 to
its last (whole token, or the syllables in sequence, with or without the
gap at each TextGrid boundary, for multisyllabic words), and
auto-detection of time columns that are already on a \[0, 1\] scale.

- [`normalise_f0()`](https://chenchenzi.github.io/citationtone_hub/reference/normalise_f0.md)
  : Normalise f0 by speaker
- [`normalise_time_landmarks()`](https://chenchenzi.github.io/citationtone_hub/reference/normalise_time_landmarks.md)
  : Landmark-normalised time columns
- [`normalise_time_token()`](https://chenchenzi.github.io/citationtone_hub/reference/normalise_time_token.md)
  : Whole-token 0-1 time
- [`resolve_time_norm()`](https://chenchenzi.github.io/citationtone_hub/reference/resolve_time_norm.md)
  : Per-token normalised time, honouring an already-normalised column
- [`time_already_normalised()`](https://chenchenzi.github.io/citationtone_hub/reference/time_already_normalised.md)
  : Does a time column look already normalised to \[0, 1\]?

## TextGrid landmarks

Read interval tiers from Praat TextGrids and attach per-frame segment
labels and boundaries (e.g. syllables) to long-format f0 data, and keep
only the frames inside chosen intervals (vowel, rhyme, or named labels).

- [`read_textgrid()`](https://chenchenzi.github.io/citationtone_hub/reference/read_textgrid.md)
  : Read a Praat TextGrid in any text encoding
- [`tg_interval_tiers()`](https://chenchenzi.github.io/citationtone_hub/reference/tg_interval_tiers.md)
  : Interval-tier names across a set of TextGrids
- [`tg_tier_names()`](https://chenchenzi.github.io/citationtone_hub/reference/tg_tier_names.md)
  : Tier names across a set of TextGrids, read quickly
- [`assign_tier_landmarks()`](https://chenchenzi.github.io/citationtone_hub/reference/assign_tier_landmarks.md)
  : Assign each time to its interval in a TextGrid interval tier
- [`attach_landmarks()`](https://chenchenzi.github.io/citationtone_hub/reference/attach_landmarks.md)
  : Attach TextGrid landmark columns to a long-format f0 data frame
- [`landmark_prefixes()`](https://chenchenzi.github.io/citationtone_hub/reference/landmark_prefixes.md)
  : Column names for TextGrid landmark tiers
- [`filter_interval_rows()`](https://chenchenzi.github.io/citationtone_hub/reference/filter_interval_rows.md)
  : Keep only f0 frames that fall inside chosen TextGrid intervals
- [`ipa_vowel_label()`](https://chenchenzi.github.io/citationtone_hub/reference/ipa_vowel_label.md)
  : Does an interval label denote a vowel (IPA)?

## Voiced-region trimming and resampling

Trim each token to its voiced span, flag contours with gaps inside the
measured region, measure how long each contour lasts (per token or per
landmark segment), and resample every contour to N equidistant points
for export or cross-token comparison. The first three still find the
gaps once the rows without f0 are removed, from voiced_run or from the
time steps; resampling reads gaps from rows only, so resample first.

- [`trim_to_voiced()`](https://chenchenzi.github.io/citationtone_hub/reference/trim_to_voiced.md)
  : Trim each token to its voiced region
- [`flag_f0_gaps()`](https://chenchenzi.github.io/citationtone_hub/reference/flag_f0_gaps.md)
  : Flag tokens whose f0 has gaps inside the measured region
- [`contour_duration()`](https://chenchenzi.github.io/citationtone_hub/reference/contour_duration.md)
  : Duration of each f0 contour
- [`resample_f0_equal()`](https://chenchenzi.github.io/citationtone_hub/reference/resample_f0_equal.md)
  : Resample each token's f0 contour to N equidistant points

## Outlier and artefact inspection

Token-level outlier detection by speaker z-score and by speaker x tone
level, plus sample-level pitch-tracking artefacts and a low-intensity
check (Sundberg 1973, Steffman & Cole 2022).

- [`inspect_f0()`](https://chenchenzi.github.io/citationtone_hub/reference/inspect_f0.md)
  : Inspect f0 data for token-level outliers and sample-level jumps
- [`flag_outliers()`](https://chenchenzi.github.io/citationtone_hub/reference/flag_outliers.md)
  : Flag per-token f0 outliers using by-speaker z-scores
- [`flag_level_outliers()`](https://chenchenzi.github.io/citationtone_hub/reference/flag_level_outliers.md)
  : Flag tokens whose overall f0 level is unusual for their speaker and
  tone
- [`flag_low_intensity()`](https://chenchenzi.github.io/citationtone_hub/reference/flag_low_intensity.md)
  : Flag low-intensity f0 samples within tokens
- [`flag_pitch_jumps()`](https://chenchenzi.github.io/citationtone_hub/reference/flag_pitch_jumps.md)
  : Flag sample-to-sample f0 jumps within tokens

## Contour clustering

Unsupervised grouping of tokens by f0-contour shape to discover
candidate tone categories when the number of tones is unknown (Kaland
2023), with feature extraction and a choice of how many groups.

- [`cluster_f0()`](https://chenchenzi.github.io/citationtone_hub/reference/cluster_f0.md)
  : Cluster f0 contours into candidate tone categories
- [`cluster_features()`](https://chenchenzi.github.io/citationtone_hub/reference/cluster_features.md)
  : Build per-token feature vectors for f0-contour clustering
- [`choose_k_f0()`](https://chenchenzi.github.io/citationtone_hub/reference/choose_k_f0.md)
  : Diagnostics for choosing the number of clusters (candidate tones)
- [`cluster_mdl()`](https://chenchenzi.github.io/citationtone_hub/reference/cluster_mdl.md)
  : Recompute MDL information cost for stored clusterings at a given
  bending
- [`cluster_agreement()`](https://chenchenzi.github.io/citationtone_hub/reference/cluster_agreement.md)
  : Agreement between clusters and known tone labels

## Sonification

Render an f0 contour as an audible waveform (pure tone, complex tone, or
a source-filter synthesised vowel) so prototypical tones can be heard,
not only seen.

- [`sonify_f0()`](https://chenchenzi.github.io/citationtone_hub/reference/sonify_f0.md)
  : Sonify an f0 contour

## Curate tone labels

Re-label tone-category variants or exclude tokens, without overwriting
the original labels, and sort tone labels for display, with Chinese tone
names in their traditional order.

- [`apply_relabels()`](https://chenchenzi.github.io/citationtone_hub/reference/apply_relabels.md)
  : Apply tone re-labels and exclusions to a long-format f0 table
- [`sort_tones()`](https://chenchenzi.github.io/citationtone_hub/reference/sort_tones.md)
  : Sort tone labels for display

## Contour modelling

Token-level polynomial fits, mixed-effects growth-curve analysis, and
GAMMs over tone contours, with AR1 correction and model-checking
diagnostics.

- [`fit_polynomial()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_polynomial.md)
  : Fit Legendre polynomials to f0 contours, token by token
- [`fit_gca()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_gca.md)
  : Fit a Growth Curve Analysis (GCA) model to f0 contours
- [`predict_gca()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gca.md)
  : Predict population-level f0 contours from a GCA fit
- [`fit_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/fit_gamm.md)
  : Fit a Generalised Additive Mixed Model (GAMM) to f0 contours
- [`predict_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm.md)
  : Predict population-level f0 smooth curves from a GAMM fit
- [`predict_gamm_duration()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm_duration.md)
  : Predict each tone's contour at a short, a median and a long duration
- [`predict_gamm_surface()`](https://chenchenzi.github.io/citationtone_hub/reference/predict_gamm_surface.md)
  : Predict each tone's f0 over a grid of time and duration
- [`gamm_tone_differences()`](https://chenchenzi.github.io/citationtone_hub/reference/gamm_tone_differences.md)
  : Pairwise differences between the predicted tone contours of a GAMM
- [`compare_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/compare_gamm.md)
  : Compare GAMM fits by AIC
- [`diagnose_gamm()`](https://chenchenzi.github.io/citationtone_hub/reference/diagnose_gamm.md)
  : Diagnose a fitted GAMM

## Chao tone numerals

Convert mean or predicted contours into Chao tone numerals
(reference-line and interval-based FOR methods) and tone letters, or
read a word or phrase as one contour.

- [`compute_mean_contour()`](https://chenchenzi.github.io/citationtone_hub/reference/compute_mean_contour.md)
  : Compute the per-tone mean f0 contour from long-format data
- [`contour_to_chao()`](https://chenchenzi.github.io/citationtone_hub/reference/contour_to_chao.md)
  : Convert per-tone contours to Chao tone numerals
- [`contour_to_levels()`](https://chenchenzi.github.io/citationtone_hub/reference/contour_to_levels.md)
  : Read a whole contour as levels with their times
- [`classify_contour()`](https://chenchenzi.github.io/citationtone_hub/reference/classify_contour.md)
  : Classify a Chao tone numeral string as a shape
- [`chao_to_letters()`](https://chenchenzi.github.io/citationtone_hub/reference/chao_to_letters.md)
  : Write Chao tone numerals as IPA tone letters

## Bundled data

A small citation-tone corpus that ships with the package for examples,
vignettes, and the Shiny app’s “Try with our sample data” button.

- [`sample_f0`](https://chenchenzi.github.io/citationtone_hub/reference/sample_f0.md)
  : Sample f0 contour dataset

## Package overview

- [`shinytone`](https://chenchenzi.github.io/citationtone_hub/reference/shinytone-package.md)
  [`shinytone-package`](https://chenchenzi.github.io/citationtone_hub/reference/shinytone-package.md)
  : shinytone: A Citation Tone Research Hub
