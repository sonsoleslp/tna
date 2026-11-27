# Plot State Frequencies as a Mosaic Between Two Groups

Plot State Frequencies as a Mosaic Between Two Groups

## Usage

``` r
# S3 method for class 'tna_data'
plot_mosaic(x, group, label = "Group", actor = NULL, ...)
```

## Arguments

- x:

  A `tna_data` object.

- group:

  A `character` string giving the column name of the (meta) data to
  contrast the frequencies with or a vector of group indicators with the
  the same length as the number of rows in the sequence data.

- label:

  An optional `character` string that specifies a label for the grouping
  variable when `group` is not a column name of the data.

- actor:

  An optional `character` string giving the column name of the (meta)
  data that identifies the actor of each sequence, or a vector of actor
  identifiers with one value per sequence. When given, the residuals
  allow for the nesting of the states in actors; see Details.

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
[`plot_mosaic.group_tna()`](https://sonsoles.me/tna/reference/plot_mosaic.group_tna.md),
[`print.group_tna()`](https://sonsoles.me/tna/reference/print.group_tna.md),
[`print.summary.group_tna()`](https://sonsoles.me/tna/reference/print.summary.group_tna.md),
[`print.summary.tna()`](https://sonsoles.me/tna/reference/print.summary.tna.md),
[`print.tna()`](https://sonsoles.me/tna/reference/print.tna.md),
[`summary.group_tna()`](https://sonsoles.me/tna/reference/summary.group_tna.md),
[`summary.tna()`](https://sonsoles.me/tna/reference/summary.tna.md),
[`tna-package`](https://sonsoles.me/tna/reference/tna-package.md)

## Examples

``` r
set.seed(1)
d <- data.frame(
  time = rep(1:5, times = 4),
  group = rep(1:4, each = 5),
  event = sample(c("A", "B", "C"), 20, replace = TRUE)
)
sequence_data <- prepare_data(
  d,
  time = "time",
  actor = "group",
  action = "event"
)
#> ── Preparing Data ──────────────────────────────────────────────────────────────
#> ℹ Input data dimensions: 20 rows, 3 columns
#> ℹ First few time values: 1, 2, and 3
#> ℹ Detected <numeric> time values: treating as Unix timestamp.
#> ℹ Number of values to parse: 20
#> ℹ Sample values: 1, 2, and 3
#> ℹ Sample of parsed times: 1970-01-01 00:00:01, 1970-01-01 00:00:02, and
#>   1970-01-01 00:00:03
#> ℹ Time threshold for new session: 900 seconds
#> ℹ Total number of sessions: 4
#> ℹ Number of unique users: 4
#> ℹ Total number of actions: 20
#> ℹ Maximum sequence length: 5 actions
#> ℹ Time range: 1970-01-01 00:00:01 to 1970-01-01 00:00:05
plot_mosaic(sequence_data, group = "group")

```
