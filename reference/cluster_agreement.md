# Agreement between clusters and known tone labels

Agreement between clusters and known tone labels

## Usage

``` r
cluster_agreement(clusters, labels)
```

## Arguments

- clusters:

  Integer/character cluster assignment per token.

- labels:

  Known tone labels per token (same length/order).

## Value

A list with `table` (clusters x labels contingency table) and `ari`
(adjusted Rand index; 1 = perfect, ~0 = chance). The rows are the
clusters in numeric order (1, 2, ..., 10, not 1, 10, 2) and the columns
the labels in the order of
[`sort_tones()`](https://chenchenzi.github.io/citationtone_hub/reference/sort_tones.md),
or a factor's levels. Tokens with a missing cluster or label are left
out.
