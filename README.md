# shinytone <img src="man/figures/logo.png" align="right" height="138" alt="shinytone hex logo" />

> A Citation Tone Research Hub: an interactive Shiny app and R package
> for citation-tone research workflows across tone languages.

Developed by [Chenzi Xu](https://chenzixu.rbind.io/). Co-authored with
[Cong Zhang](https://congzhang-linguist.github.io).

<!-- badges: start -->
[![License: GPL v3](https://img.shields.io/badge/License-GPLv3-blue.svg)](https://www.gnu.org/licenses/gpl-3.0)
[![pkgdown](https://github.com/chenchenzi/citationtone_hub/actions/workflows/pkgdown.yaml/badge.svg)](https://github.com/chenchenzi/citationtone_hub/actions/workflows/pkgdown.yaml)
[![Live app](https://img.shields.io/badge/app-shinyapps.io-78c2ad?logo=R)](https://chenzixu.shinyapps.io/shinytone/)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.22632508.svg)](https://doi.org/10.5281/zenodo.22632508)
<!-- badges: end -->

## Contents

- [Overview](#overview)
- [Features](#features)
- [Two ways to use it](#two-ways-to-use-it)
- [Installation](#installation)
- [Quick start](#quick-start)
- [When the online app is enough](#when-the-online-app-is-enough)
- [Documentation](#documentation)
- [Citation](#citation)
- [License](#license)
- [Authors](#authors)
- [Acknowledgements](#acknowledgements)

## Overview

**shinytone** integrates the full citation-tone analysis workflow into a
single place: pitch extraction, by-speaker f0 normalisation,
growth-curve and generalised additive mixed-effects models, outlier and
artefact inspection, and Chao tone numeral summarisation. It is
designed for phoneticians, typologists, fieldworkers, and students
working on lexical tone production.

## Features

- 🎙️ **F0 processing**: extract f0 from `.wav` files with `wrassp` or
  Praat, including a downloadable Praat script tailored to your settings.
- 🧹 **Data screening (Start page)**: on upload, finds the rows without f0
  (NA or 0 Hz) at the start, at the end and inside each token, and removes
  them by default (untick to keep them). It also reads gaps from the time
  steps, so a file saved without those rows still shows them. A
  `voiced_run` column numbers the stretches with f0 in each token.
- 🔍 **Inspect**: token-level outlier flags (by-speaker z-score, and by
  speaker and tone) and sample-level artefact detection (octave jumps,
  rate-of-change violations, carryover frames; Steffman & Cole 2022).
  Each sample is compared with the next sample that has f0, so the flags
  are the same with or without the rows without f0.
- 📏 **Normalise**: by-speaker semitone, z-score or log z-score (LZ)
  normalisation, with simple or weighted speaker means, and 0-1 time from
  each token's or syllable's first f0 to its last.
- 📈 **Visualise**: f0 contours coloured by tone, with optional
  faceting by speaker.
- 📊 **Model**: per-token Legendre polynomials, growth-curve analysis
  (GCA) on orthogonal polynomials, and generalised additive mixed
  models (GAMM) with AR1 correction (on by default in the app) and
  one-click model diagnostics: basis-dimension check, residual
  panels, per-token residual ACF, and concurvity.
- 🧮 **Summarise**: convert contours into Chao tone numerals using
  two FOR methods (reference-line and interval), optionally leaving out
  the ends of each contour. Or read a word or phrase as one contour,
  with its levels and their times.

## Two ways to use it

### 1. Online app (zero install)

The hosted version runs at
<https://chenzixu.shinyapps.io/shinytone/>. Best for classroom demos,
trying out the workflow without setup, and any analysis where
per-upload batches stay under ~100 MB.

### 2. Local R package (full control)

```r
# install.packages("remotes")
remotes::install_github("chenchenzi/citationtone_hub")
```

Then either launch the same Shiny UI offline:

```r
shinytone::run_app()
```

…or call the analytical functions directly from a script or
RMarkdown document:

```r
library(shinytone)
data(sample_f0)

# Normalise to semitones, by speaker
normed <- normalise_f0(sample_f0,
                       f0      = "f0_Hz",
                       speaker = "speaker",
                       tone    = "tone",
                       method  = "semitone")

# Convert the normalised mean contours to Chao tone numerals
# (averaging Hz would mix higher and lower voices)
mc   <- compute_mean_contour(normed,
                             token = "token", f0 = "f0_st",
                             time  = "time",  tone = "tone")
chao <- contour_to_chao(mc)
chao[, c("tone", "refline", "interval", "shape")]
```

## Installation

| Goal | Command |
|---|---|
| Try without installing | Visit <https://chenzixu.shinyapps.io/shinytone/> |
| Latest dev version | `remotes::install_github("chenchenzi/citationtone_hub")` |

Dependencies are listed in `DESCRIPTION`. The most demanding ones
(`mgcv`, `lme4`, `tuneR`, `rPraat`, `praatpicture`) are installed
automatically.

## Quick start

A complete walkthrough using the bundled `sample_f0` dataset lives in
the [Get started](https://chenchenzi.github.io/citationtone_hub/articles/shinytone.html)
vignette. Highlights:

```r
library(shinytone)
data(sample_f0)        # bundled corpus, 38,808 rows, 13 speakers

# Inspect for outliers and pitch-tracking artefacts
result <- inspect_f0(sample_f0, f0 = "f0_Hz", token = "token",
                     time = "time", speaker = "speaker", tone = "tone")

# Fit a polynomial model per token
poly_coefs <- fit_polynomial(sample_f0, f0 = "f0_Hz", degree = 2)
```

## When the online app is enough

| Use case | Online app | Local package |
|---|:---:|:---:|
| Trying it out / teaching | ✅ | ✅ |
| Typical research datasets (hundreds to a few thousand tokens) | ✅ | ✅ |
| Per-upload batch over 100 MB | ❌ | ✅ |
| Ethics-restricted recordings (children, clinical, etc.) | ❌ | ✅ |
| Scripted / batch / RMarkdown analysis | ❌ | ✅ |
| Three+ simultaneous collaborators | limited | ✅ |

## Documentation

- 📘 [Get started vignette](https://chenchenzi.github.io/citationtone_hub/articles/shinytone.html)
- 📚 [Function reference](https://chenchenzi.github.io/citationtone_hub/reference/)
- 📝 [Changelog](https://chenchenzi.github.io/citationtone_hub/news/)

## Citation

If you use Shinytone in published work, please cite both the package
and the methodology paper:

```r
citation("shinytone")
```

> Xu, C., & Zhang, C. (2026). shinytone: A Citation Tone Research Hub
> (Version 1.1.0) [Computer software]. Zenodo.
> <https://doi.org/10.5281/zenodo.22632508>

> Xu, C., & Zhang, C. (2024). A cross-linguistic review of citation
> tone production studies: Methodology and recommendations. *The
> Journal of the Acoustical Society of America*, 156(4), 2538–2565.
> <https://doi.org/10.1121/10.0032356>

The bundled sample dataset is a subset of:

> Xu, C. (2025). Plastic Mandarin tones: regional identity in prosody.
> *Phonetica*, 82(5), 331–362.
> <https://doi.org/10.1515/phon-2025-0001>

## License

[GPL (>= 3)](https://www.gnu.org/licenses/gpl-3.0.html) for code; see
[LICENSE.md](LICENSE.md) for the full text. Long-form tutorials and
vignettes are CC BY-NC 4.0; see individual files for notes.

## Authors

- [Chenzi Xu](https://chenzixu.rbind.io/), developer and maintainer
- [Cong Zhang](https://congzhang-linguist.github.io), co-author of the
  shinytone project

## Acknowledgements

Parts of the code, tests and documentation were written with the help of
[Claude Code](https://claude.com/claude-code) (Anthropic). The developer made
the design and methodological decisions, reviewed the changes, and takes
responsibility for the software.
