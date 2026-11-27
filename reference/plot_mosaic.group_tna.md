# Plot State Frequencies as a Mosaic Between Two Groups

Plot State Frequencies as a Mosaic Between Two Groups

## Usage

``` r
# S3 method for class 'group_tna'
plot_mosaic(x, label, actor = NULL, ...)
```

## Arguments

- x:

  A `group_tna` object.

- label:

  An optional `character` string that can be provided to specify the
  grouping factor name if `x` was not constructed using a column name of
  the original data.

- actor:

  An optional actor identifier for sequences nested in actors (for
  example, sessions in students or students in teams): a column name of
  the non-sequence data the model was built from, or a vector with one
  value per sequence of the grouped data. When given, the residuals
  allow for the nesting; see Details.

- ...:

  Ignored.

## Value

A `ggplot` object.

## Nested data

The fill of each tile is its standardized (adjusted) Pearson residual,
which treats every state occurrence as an independent observation. When
the sequences are nested in actors, the occurrences of one actor
resemble each other and these residuals are too large. With `actor`, the
counts are taken actor by actor and each residual is divided by the
square root of its design effect (the actor-level variance of the cell's
contrast `p_ij - p_i. p_.j` over its variance under simple random
sampling), and the subtitle reports the second-order Rao-Scott test, an
F statistic on fractional degrees of freedom, with the mean design
effect (Rao & Scott, 1984). A design effect of 1 means the nesting costs
nothing. The method is ported from `mosaic_analysis(nested = TRUE)` of
the Nestimate package. Missing states are left out of the nested counts.

## References

Rao, J. N. K., & Scott, A. J. (1984). On chi-squared tests for multiway
contingency tables with cell proportions estimated from survey data.
*The Annals of Statistics*, 12(1), 46–60.
[doi:10.1214/aos/1176346391](https://doi.org/10.1214/aos/1176346391)

## See also

Basic functions:
[`build_model()`](https://sonsoles.me/tna/reference/build_model.md),
[`hist.group_tna()`](https://sonsoles.me/tna/reference/hist.group_tna.md),
[`hist.tna()`](https://sonsoles.me/tna/reference/hist.tna.md),
[`plot.group_tna()`](https://sonsoles.me/tna/reference/plot.group_tna.md),
[`plot.tna()`](https://sonsoles.me/tna/reference/plot.tna.md),
[`plot_frequencies()`](https://sonsoles.me/tna/reference/plot_frequencies.md),
[`plot_frequencies.group_tna()`](https://sonsoles.me/tna/reference/plot_frequencies.group_tna.md),
[`plot_mosaic()`](https://sonsoles.me/tna/reference/plot_mosaic.md),
[`plot_mosaic.tna_data()`](https://sonsoles.me/tna/reference/plot_mosaic.tna_data.md),
[`print.group_tna()`](https://sonsoles.me/tna/reference/print.group_tna.md),
[`print.summary.group_tna()`](https://sonsoles.me/tna/reference/print.summary.group_tna.md),
[`print.summary.tna()`](https://sonsoles.me/tna/reference/print.summary.tna.md),
[`print.tna()`](https://sonsoles.me/tna/reference/print.tna.md),
[`summary.group_tna()`](https://sonsoles.me/tna/reference/summary.group_tna.md),
[`summary.tna()`](https://sonsoles.me/tna/reference/summary.tna.md),
[`tna-package`](https://sonsoles.me/tna/reference/tna-package.md)

## Examples

``` r
model <- group_model(engagement, group = rep(1:3, length.out = 1000))
plot_mosaic(model)


# Sequences nested in 50 actors of 20 sequences each
plot_mosaic(model, actor = rep(1:50, each = 20))

```
