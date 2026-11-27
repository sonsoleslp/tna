# Group analysis of transition networks with the tna R package: Permutation tests and bootstrapping

**Keywords:** group comparison; permutation test; bootstrap; transition
network analysis; R

## Introduction

This is the companion tutorial to the [main TNA
tutorial](https://pak.dynasite.org/tna/articles/tna-tutorial.html),
focusing on **group comparisons, permutation testing, bootstrapping, and
data-driven clustering**. We assume you have already worked through the
main tutorial and understand the basics of building and analyzing a TNA
model.

Transition network analysis is part of Dynalytics (Saqr, López-Pernas, &
Misiejuk, 2026), a framework for the rigorous analytics of dynamical
systems in which analysis and validation are inseparable. TNA applies
that rigour to transition networks: bootstrapping tests the stability of
each edge, case-dropping tests the stability of centralities, split-half
reliability tests the internal consistency of the network, and
permutation tests compare groups, conditions, and phases. A pattern is
reported or refuted based on a rigorous statistical test matching the
claims.

A single TNA model describes the *average* transition dynamics across
all individuals. But averages can hide important differences. Do high
and low achievers follow different regulatory strategies? Are there
latent subgroups with distinct behavioral patterns? Answering these
questions requires moving beyond the aggregate model to group-level
analysis.

We cover three complementary approaches:

1.  **Group comparison** — split data by a known variable and compare
    transition structures.
2.  **Permutation testing** — determine whether observed group
    differences are statistically significant or could have arisen by
    chance.
3.  **Bootstrap validation** — quantify the reliability of
    group-specific edges and centralities.

For **data-driven clustering** (discovering latent subgroups when no
grouping variable exists), see the companion tutorial: [TNA
Clustering](https://pak.dynasite.org/tna/articles/tna-clustering.html).

### Installation

The `tna` package is the only package required. It provides all the
functions needed for data preparation, model building, visualization,
group comparison, permutation testing, bootstrapping, clustering, and
sequence analysis.

Install from CRAN:

``` r

install.packages("tna")
```

Or install the development version from GitHub:

``` r

# install.packages("remotes")
remotes::install_github("sonsoleslp/tna")
```

### Setup

We use the same built-in `group_regulation_long` dataset introduced in
the main tutorial. This dataset contains coded collaborative regulation
behaviors from student groups, with each row recording an action
performed by an actor at a specific time. Crucially, the dataset
includes an `Achiever` column that classifies each actor as “High” or
“Low” — this is the grouping variable we will use for between-group
comparisons.

The
[`prepare_data()`](https://sonsoles.me/tna/reference/prepare_data.md)
function converts the long-format event log into sequences and
automatically preserves the `Achiever` column as metadata, making it
available for
[`group_tna()`](https://sonsoles.me/tna/reference/group_model.md) later.

``` r

# Load the built-in collaborative regulation dataset
data("group_regulation_long")

# Convert to sequences, preserving the Achiever metadata column
prepared_data <- prepare_data(
  group_regulation_long,
  action = "Action",   # behavioral states (network nodes)
  actor = "Actor",     # participant IDs (one sequence per actor)
  time = "Time"        # timestamps (for ordering and session splitting)
)

# Build the aggregate TNA model (all sequences combined)
model <- tna(prepared_data)
```

Each argument controls a different aspect of how the raw data is
converted into sequences.

#### `action` — what happened

The only required argument. The name of the column containing the events
or states to model (e.g., “Plan”, “Monitor”, “Discuss”). These become
the nodes in your network. Called with `action` alone, every row chains
into one long sequence — the last event of student A transitions
directly into the first event of student B. Fine for a single continuous
observation stream, but almost always wrong for multi-participant data.

#### `actor` — who did it

The column identifying who performed the action (student ID, user ID,
group ID). Creates one sequence per actor instead of one sequence for
the entire dataset. This is the single most important argument after
`action`. Events within each actor are sorted by row order, so if your
data is already sorted chronologically, this suffices.

#### `time` — when it happened

The column containing timestamps. Does two things: (1) sorts events
chronologically within each actor, and (2) splits sequences at temporal
gaps. If two consecutive events from the same actor are more than 15
minutes apart (the default), they become separate sequences. Change this
with `time_threshold` (in seconds):

``` r

# 10-minute gap starts a new sequence
prepared <- prepare_data(df, action = "Action", actor = "Actor",
                         time = "Time", time_threshold = 10 * 60)
```

#### `order` — what came first

A numeric column for event ordering when timestamps are unavailable
(step number, turn counter). If both `time` and `order` are provided,
data is sorted by `time` first with ties broken by `order`.

Any columns not specified as `action`, `actor`, `time`, or `order` are
automatically preserved as metadata. The `Achiever` column (High/Low) is
preserved and available for
[`group_tna()`](https://sonsoles.me/tna/reference/group_model.md).

This tutorial uses long-format event data via
[`prepare_data()`](https://sonsoles.me/tna/reference/prepare_data.md),
but [`tna()`](https://sonsoles.me/tna/reference/build_model.md) accepts
several other input formats directly. Choose whichever matches your
data.

#### Wide Data Frame

Each row is one sequence; each column is a time point. Cell values are
categorical state labels. `NA` values are permitted for variable-length
sequences.

``` r

data("group_regulation")
model <- tna(group_regulation)

# If extra columns exist, select sequence columns with `cols`:
model <- tna(group_regulation, cols = T1:T26)
```

#### Pre-Computed Transition Matrix

A square numeric matrix where element `[i, j]` is the weight of the
transition from state `i` to state `j`. Row and column names define the
state labels.

``` r

mat <- matrix(
  c(0.1, 0.6, 0.3,
    0.4, 0.2, 0.4,
    0.3, 0.3, 0.4),
  nrow = 3, byrow = TRUE,
  dimnames = list(c("A", "B", "C"), c("A", "B", "C"))
)
model <- tna(mat, inits = c(A = 0.5, B = 0.3, C = 0.2))
```

#### TraMineR Sequence Object (`stslist`)

Sequence objects created by
[`TraMineR::seqdef()`](https://rdrr.io/pkg/TraMineR/man/seqdef.html) can
be passed directly to
[`tna()`](https://sonsoles.me/tna/reference/build_model.md).

``` r

data("engagement")
model <- tna(engagement)
```

#### One-Hot Encoded Data

Binary (0/1) data where each column is a feature.
[`import_onehot()`](https://sonsoles.me/tna/reference/import_onehot.md)
computes co-occurrence weights and returns a `tna` model directly.

``` r

model <- import_onehot(binary_data, feature1:feature6, window = "window_id")
```

#### Summary

| Input Format | Function | Description |
|----|----|----|
| Long event log | [`prepare_data()`](https://sonsoles.me/tna/reference/prepare_data.md) then [`tna()`](https://sonsoles.me/tna/reference/build_model.md) | Timestamped events with actors |
| Wide data frame | `tna(df)` | Rows = sequences, columns = time points |
| Pre-computed matrix | `tna(mat)` | Square weight matrix with named rows and columns |
| TraMineR sequence | `tna(seqobj)` | Object from [`TraMineR::seqdef()`](https://rdrr.io/pkg/TraMineR/man/seqdef.html) |
| One-hot binary data | [`import_onehot()`](https://sonsoles.me/tna/reference/import_onehot.md) | Co-occurrence model from binary feature data |

## Group Analysis with Known Variables

When a meaningful grouping variable is available (e.g., achievement
level, course section, experimental condition), we can build separate
TNA models for each group and directly compare their transition
structures. Because
[`prepare_data()`](https://sonsoles.me/tna/reference/prepare_data.md)
preserved the `Achiever` column as metadata, we can use
[`group_tna()`](https://sonsoles.me/tna/reference/group_model.md) to
split the data into groups automatically:

``` r

# Split data by the Achiever variable and build one TNA model per group
gtna <- group_tna(prepared_data, group = "Achiever")
```

This creates two complete TNA models (one for “High”, one for “Low”),
each with its own transition probability matrix, initial probabilities,
and sequence data.

Each group is a standard `tna` object accessible with `$`:

``` r

# Transition probability matrix for the High achievers group
knitr::kable(round(gtna$High$weights, 3))
```

|  | adapt | cohesion | consensus | coregulate | discuss | emotion | monitor | plan | synthesis |
|:---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| adapt | 0.00 | 0.26 | 0.52 | 0.00 | 0.04 | 0.14 | 0.03 | 0.01 | 0.00 |
| cohesion | 0.00 | 0.04 | 0.54 | 0.08 | 0.04 | 0.12 | 0.02 | 0.15 | 0.01 |
| consensus | 0.00 | 0.02 | 0.08 | 0.17 | 0.23 | 0.08 | 0.04 | 0.36 | 0.01 |
| coregulate | 0.02 | 0.04 | 0.11 | 0.01 | 0.23 | 0.20 | 0.10 | 0.27 | 0.02 |
| discuss | 0.02 | 0.06 | 0.42 | 0.07 | 0.17 | 0.11 | 0.02 | 0.01 | 0.11 |
| emotion | 0.00 | 0.33 | 0.34 | 0.02 | 0.12 | 0.06 | 0.03 | 0.09 | 0.00 |
| monitor | 0.01 | 0.05 | 0.16 | 0.05 | 0.37 | 0.10 | 0.02 | 0.23 | 0.02 |
| plan | 0.00 | 0.03 | 0.29 | 0.02 | 0.06 | 0.18 | 0.08 | 0.33 | 0.00 |
| synthesis | 0.14 | 0.03 | 0.58 | 0.01 | 0.03 | 0.06 | 0.00 | 0.14 | 0.00 |

``` r

# Initial state probabilities for the Low achievers group
knitr::kable(t(round(gtna$Low$inits, 3)))
```

|      |      |      |      |      |      |      |      |      |
|-----:|-----:|-----:|-----:|-----:|-----:|-----:|-----:|-----:|
| 0.01 | 0.04 | 0.22 | 0.03 | 0.17 | 0.13 | 0.16 | 0.22 | 0.02 |

``` r

# Summary statistics for both groups
summary(gtna)
```

     [38;5;246m# A tibble: 13 × 3 [39m
       metric                          High      Low
      [38;5;250m* [39m  [3m [38;5;246m<chr> [39m [23m                           [3m [38;5;246m<dbl> [39m [23m     [3m [38;5;246m<dbl> [39m [23m
     [38;5;250m 1 [39m Node Count                  9    [38;5;246me [39m+ 0 9    [38;5;246me [39m+ 0
     [38;5;250m 2 [39m Edge Count                  7.6  [38;5;246me [39m+ 1 7.5  [38;5;246me [39m+ 1
     [38;5;250m 3 [39m Network Density             1    [38;5;246me [39m+ 0 1    [38;5;246me [39m+ 0
     [38;5;250m 4 [39m Mean Distance               4.23 [38;5;246me [39m [31m- 2 [39m 5.60 [38;5;246me [39m [31m- 2 [39m
     [38;5;250m 5 [39m Mean Out-Strength           1    [38;5;246me [39m+ 0 1    [38;5;246me [39m+ 0
     [38;5;250m 6 [39m SD Out-Strength             7.85 [38;5;246me [39m [31m-17 [39m 3.93 [38;5;246me [39m [31m-17 [39m
     [38;5;250m 7 [39m Mean In-Strength            1    [38;5;246me [39m+ 0 1    [38;5;246me [39m+ 0
     [38;5;250m 8 [39m SD In-Strength              9.14 [38;5;246me [39m [31m- 1 [39m 7.19 [38;5;246me [39m [31m- 1 [39m
     [38;5;250m 9 [39m Mean Out-Degree             8.44 [38;5;246me [39m+ 0 8.33 [38;5;246me [39m+ 0
     [38;5;250m10 [39m SD Out-Degree               1.13 [38;5;246me [39m+ 0 8.66 [38;5;246me [39m [31m- 1 [39m
     [38;5;250m11 [39m Centralization (Out-Degree) 4.69 [38;5;246me [39m [31m- 2 [39m 6.25 [38;5;246me [39m [31m- 2 [39m
     [38;5;250m12 [39m Centralization (In-Degree)  4.69 [38;5;246me [39m [31m- 2 [39m 6.25 [38;5;246me [39m [31m- 2 [39m
     [38;5;250m13 [39m Reciprocity                 9.57 [38;5;246me [39m [31m- 1 [39m 9.41 [38;5;246me [39m [31m- 1 [39m

### Visualizing Group Networks

Similar to standard TNA, almost all types of analysis work the same way
and require no extra arguments. Only
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) is needed here
with the group model — TNA recognizes that it is a group model and plots
all of its networks automatically. Plotting the group models side by
side reveals structural differences at a glance. Thicker edges indicate
higher transition probabilities; the `minimum` and `cut` arguments
control which edges are displayed.

``` r

# Side-by-side network plots; minimum hides edges below 0.05, cut fades below 0.1
plot(gtna, minimum = 0.05, cut = 0.1)
```

![Transition networks by achievement
group](tna-group-analysis_files/figure-html/fig-group-networks-1.png)![Transition
networks by achievement
group](tna-group-analysis_files/figure-html/fig-group-networks-2.png)

Transition networks by achievement group

### Group-Level Frequency and Mosaic Plots

State frequency and mosaic plots offer complementary views of how state
usage differs between groups. The frequency plot shows raw counts, while
the mosaic plot displays proportional composition.

``` r

# Bar chart of state frequencies for each group
plot_frequencies(gtna)
```

![State frequencies by
group](tna-group-analysis_files/figure-html/fig-freq-group-1.png)

State frequencies by group

``` r

# Mosaic plot showing proportional state composition by group
plot_mosaic(gtna)
```

![Mosaic plot comparing
groups](tna-group-analysis_files/figure-html/fig-mosaic-group-1.png)

Mosaic plot comparing groups

#### Difference Plot

While side-by-side plots are useful,
[`plot_compare()`](https://sonsoles.me/tna/reference/plot_compare.md)
makes differences explicit by overlaying both networks and coloring
edges by direction of difference. This makes it easy to spot which
transitions are stronger in one group versus the other.

``` r

# Overlay both networks; edges colored by which group is stronger
plot_compare(gtna$High, gtna$Low, minimum = 0.01, cut = 0.1)
```

![Difference network between High and Low
achievers](tna-group-analysis_files/figure-html/fig-group-compare-1.png)

Difference network between High and Low achievers

### Model Comparison with `compare()`

The [`compare()`](https://sonsoles.me/tna/reference/compare.md) function
provides a comprehensive numerical comparison between two TNA models. It
computes the difference in every edge weight, summarizes overall
divergence, and compares centrality rankings — giving you a full picture
of *how much* and *where* the two groups differ.

``` r

# Compute comprehensive numerical comparison between the two group models
comp <- tna::compare(gtna$High, gtna$Low,
                measures = c("OutStrength", "InStrength", "ClosenessIn", "ClosenessOut", "Closeness", "Betweenness", "BetweennessRSP", "Diffusion", "Clustering"))
```

#### Difference Matrix

Each cell is the difference in transition probability (High minus Low).
Positive values indicate transitions that are stronger in the High
group; negative values indicate transitions stronger in the Low group.

``` r

# Each cell: High minus Low transition probability (positive = stronger in High)
round(comp$difference_matrix, 3)
```

                adapt cohesion consensus coregulate discuss emotion monitor   plan
    adapt       0.000   -0.015     0.056     -0.030  -0.032   0.030  -0.007 -0.002
    cohesion    0.005    0.037     0.086     -0.085  -0.043   0.006  -0.036  0.023
    consensus  -0.001    0.011     0.003     -0.036   0.096   0.019  -0.024 -0.068
    coregulate  0.011    0.000    -0.048     -0.018  -0.071   0.058   0.018  0.050
    discuss    -0.096    0.029     0.210     -0.024  -0.052   0.013  -0.012  0.002
    emotion     0.002    0.001     0.035     -0.024   0.044  -0.031  -0.010 -0.021
    monitor     0.000   -0.012     0.001     -0.013  -0.010   0.010   0.001  0.018
    plan        0.001    0.012     0.007      0.013  -0.015   0.067   0.000 -0.088
    synthesis  -0.158   -0.009     0.191     -0.052  -0.059  -0.010  -0.021  0.120
               synthesis
    adapt          0.000
    cohesion       0.006
    consensus      0.001
    coregulate     0.000
    discuss       -0.070
    emotion        0.005
    monitor        0.005
    plan           0.003
    synthesis      0.000

#### Summary Metrics

``` r

# Overall divergence metrics between the two group networks
comp$summary_metrics
```

     [38;5;246m# A tibble: 22 × 3 [39m
       category          metric                value
        [3m [38;5;246m<chr> [39m [23m              [3m [38;5;246m<chr> [39m [23m                  [3m [38;5;246m<dbl> [39m [23m
     [38;5;250m 1 [39m Weight Deviations Mean Abs. Diff.      0.032 [4m2 [24m
     [38;5;250m 2 [39m Weight Deviations Median Abs. Diff.    0.018 [4m1 [24m
     [38;5;250m 3 [39m Weight Deviations RMS Diff.            0.052 [4m2 [24m
     [38;5;250m 4 [39m Weight Deviations Max Abs. Diff.       0.210 
     [38;5;250m 5 [39m Weight Deviations Rel. Mean Abs. Diff. 0.290 
     [38;5;250m 6 [39m Weight Deviations CV Ratio             1.10  
     [38;5;250m 7 [39m Correlations      Pearson              0.921 
     [38;5;250m 8 [39m Correlations      Spearman             0.915 
     [38;5;250m 9 [39m Correlations      Kendall              0.767 
     [38;5;250m10 [39m Correlations      Distance             0.916 
     [38;5;246m# ℹ 12 more rows [39m

#### Network-Level Properties

``` r

# Network-level properties for each group (density, reciprocity, etc.)
comp$network_metrics
```

                            metric                     x                     y
    1                   Node Count  9.000000000000000000  9.000000000000000000
    2                   Edge Count 76.000000000000000000 75.000000000000000000
    3              Network Density  1.000000000000000000  1.000000000000000000
    4                Mean Distance  0.042286768413417199  0.055955972261037705
    5            Mean Out-Strength  1.000000000000000000  1.000000000000000000
    6              SD Out-Strength  0.000000000000000079  0.000000000000000039
    7             Mean In-Strength  1.000000000000000000  1.000000000000000000
    8               SD In-Strength  0.914147522772659760  0.718567232202511397
    9              Mean Out-Degree  8.444444444444444642  8.333333333333333925
    10               SD Out-Degree  1.130388330520877949  0.866025403784438597
    11 Centralization (Out-Degree)  0.046875000000000000  0.062500000000000000
    12  Centralization (In-Degree)  0.046875000000000000  0.062500000000000000
    13                 Reciprocity  0.956521739130434812  0.941176470588235281

#### Centrality Differences

``` r

# Differences in centrality measures between the two groups
comp$centrality_differences
```

     [38;5;246m# A tibble: 81 × 5 [39m
       state    centrality           x       y difference
        [3m [38;5;246m<fct> [39m [23m     [3m [38;5;246m<chr> [39m [23m             [3m [38;5;246m<dbl> [39m [23m    [3m [38;5;246m<dbl> [39m [23m       [3m [38;5;246m<dbl> [39m [23m
     [38;5;250m 1 [39m adapt    OutStrength    1       1         1.11 [38;5;246me [39m [31m-16 [39m
     [38;5;250m 2 [39m adapt    InStrength     0.215   0.452    - [31m2 [39m [31m. [39m [31m37 [39m [38;5;246me [39m [31m- 1 [39m
     [38;5;250m 3 [39m adapt    ClosenessIn    0.006 [4m5 [24m [4m0 [24m 0.009 [4m4 [24m [4m8 [24m  - [31m2 [39m [31m. [39m [31m97 [39m [38;5;246me [39m [31m- 3 [39m
     [38;5;250m 4 [39m adapt    ClosenessOut   0.015 [4m4 [24m  0.014 [4m6 [24m    8.12 [38;5;246me [39m [31m- 4 [39m
     [38;5;250m 5 [39m adapt    Closeness      0.026 [4m3 [24m  0.024 [4m2 [24m    2.09 [38;5;246me [39m [31m- 3 [39m
     [38;5;250m 6 [39m adapt    Betweenness    1       4        - [31m3 [39m    [38;5;246me [39m+ 0
     [38;5;250m 7 [39m adapt    BetweennessRSP 1       1         0    [38;5;246m  [39m   
     [38;5;250m 8 [39m adapt    Diffusion      1       0.954     4.60 [38;5;246me [39m [31m- 2 [39m
     [38;5;250m 9 [39m adapt    Clustering     0.401   0.290     1.11 [38;5;246me [39m [31m- 1 [39m
     [38;5;250m10 [39m cohesion OutStrength    0.956   0.993    - [31m3 [39m [31m. [39m [31m71 [39m [38;5;246me [39m [31m- 2 [39m
     [38;5;246m# ℹ 71 more rows [39m

### Permutation Testing

The tests in this tutorial treat every sequence as independent. When
sequences are nested in a higher unit, such as several sessions per
student or students in teams (the 2,000 students of
`group_regulation_long` work in 200 teams of 10, recorded in `Group`),
[`bootstrap()`](https://sonsoles.me/tna/reference/bootstrap.md),
[`permutation_test()`](https://sonsoles.me/tna/reference/permutation_test.md),
[`estimate_cs()`](https://sonsoles.me/tna/reference/estimate_centrality_stability.md)
and [`reliability()`](https://sonsoles.me/tna/reference/reliability.md)
take an `actor` argument that resamples whole units instead, and
[`mosaic_test()`](https://sonsoles.me/tna/reference/mosaic_test.md)
gives the tests of a mosaic that allow for the nesting. Their help
pages, such as
[`bootstrap()`](https://pak.dynasite.org/tna/reference/bootstrap.html)
and
[`mosaic_test()`](https://pak.dynasite.org/tna/reference/mosaic_test.html),
show how, and the tutorial [*Transition network analysis of nested data
with the tna R
package*](https://pak.dynasite.org/tna/articles/tna-nested-data.html)
works through a complete example.

#### Why Permutation Tests?

The [`compare()`](https://sonsoles.me/tna/reference/compare.md) function
quantifies the magnitude of differences between two group models, but
magnitude alone does not establish statistical significance. Observed
differences may reflect genuine structural divergence between groups, or
they may be stochastic variation that would arise under any random
partition of the data. Without a formal inferential procedure, there is
no principled basis for distinguishing the two.

Permutation testing addresses between-group comparisons, which are
particularly susceptible to inflated Type I error rates when multiple
edges are tested simultaneously. By randomly reassigning group labels
while preserving the internal sequential structure of each case, the
procedure constructs exact null distributions for edge-level and
centrality-level differences, accompanied by effect sizes (van Borkulo
et al., 2023). This preserves the temporal dependency structure that
parametric tests on summary statistics necessarily violate, and provides
a principled basis for distinguishing substantive group differences from
stochastic variation.

The permutation approach is especially appropriate for TNA because
transition probability matrices are high-dimensional, dependent
structures for which standard parametric assumptions (normality,
independence, homoscedasticity) do not hold. The test makes no
distributional assumptions; it derives significance directly from the
data.

### How the Permutation Test Works

1.  **Observe**: Record the actual difference in each edge weight and
    centrality measure between the two groups.
2.  **Shuffle**: Randomly reassign sequences to groups, breaking the
    association between group membership and transition behavior while
    preserving the internal sequential structure of each case.
3.  **Recompute**: Build new TNA models from the shuffled data and
    calculate new differences.
4.  **Repeat**: Iterate 1,000 times (or more) to construct the **null
    distribution** — the distribution of differences expected if group
    membership had no systematic relationship with transition dynamics.
5.  **Compare**: The **p-value** for each edge is the proportion of
    permuted differences that equal or exceed the observed difference in
    absolute magnitude.

A small p-value (\< 0.05) indicates that the observed difference is
unlikely under the null hypothesis of no group effect, providing
evidence of a genuine structural difference. The accompanying effect
size quantifies the magnitude of that difference relative to the
variability in the null distribution.

#### Running the Test

All you need is to pass the group TNA model directly. TNA recognizes it
as a group model and compares the groups automatically.

``` r

set.seed(265)  # for reproducibility
# Test whether edge and centrality differences between groups exceed chance
Permutation <- permutation_test(
  gtna,
  iter = 1000,  # number of random group reassignments
  measures = c("InStrength", "OutStrength", "Betweenness")
)
```

The `measures` argument specifies which centrality measures to test in
addition to edge weights. With `iter = 1000`, the smallest achievable
p-value is 0.001, which provides adequate resolution for most analyses.
For publication-quality results where precise small p-values are needed,
increase to 5,000–10,000 iterations.

#### Edge-Level Results

Each row reports one edge (transition) with its observed difference,
effect size, and p-value:

``` r

# Results are nested by comparison pair; extract the first (and only) comparison
perm_results <- Permutation[[1]]
perm_results$edges$stats
```

                      edge_name diff_true effect_size p_value
    1            adapt -> adapt   0.00000          NA   1.000
    2         cohesion -> adapt   0.00533       2.029   0.060
    3        consensus -> adapt  -0.00132      -0.794   0.400
    4       coregulate -> adapt   0.01122       2.018   0.039
    5          discuss -> adapt  -0.09616     -11.547   0.001
    6          emotion -> adapt   0.00167       0.913   0.441
    7          monitor -> adapt  -0.00019      -0.034   0.954
    8             plan -> adapt   0.00077       0.967   0.229
    9        synthesis -> adapt  -0.15825      -4.670   0.001
    10        adapt -> cohesion  -0.01476      -0.361   0.700
    11     cohesion -> cohesion   0.03711       4.487   0.001
    12    consensus -> cohesion   0.01056       3.546   0.001
    13   coregulate -> cohesion  -0.00045      -0.055   0.943
    14      discuss -> cohesion   0.02905       4.163   0.001
    15      emotion -> cohesion   0.00102       0.057   0.954
    16      monitor -> cohesion  -0.01228      -1.024   0.317
    17         plan -> cohesion   0.01186       2.884   0.005
    18    synthesis -> cohesion  -0.00866      -0.620   0.524
    19       adapt -> consensus   0.05577       1.183   0.252
    20    cohesion -> consensus   0.08578       3.587   0.001
    21   consensus -> consensus   0.00308       0.464   0.653
    22  coregulate -> consensus  -0.04763      -3.126   0.004
    23     discuss -> consensus   0.21028      14.145   0.001
    24     emotion -> consensus   0.03465       1.881   0.069
    25     monitor -> consensus   0.00081       0.041   0.978
    26        plan -> consensus   0.00662       0.561   0.566
    27   synthesis -> consensus   0.19051       4.971   0.001
    28      adapt -> coregulate  -0.02989      -2.271   0.018
    29   cohesion -> coregulate  -0.08542      -5.263   0.001
    30  consensus -> coregulate  -0.03602      -3.613   0.002
    31 coregulate -> coregulate  -0.01818      -2.708   0.009
    32    discuss -> coregulate  -0.02412      -2.715   0.009
    33    emotion -> coregulate  -0.02417      -3.478   0.001
    34    monitor -> coregulate  -0.01320      -1.071   0.306
    35       plan -> coregulate   0.01253       3.837   0.001
    36  synthesis -> coregulate  -0.05246      -3.185   0.003
    37         adapt -> discuss  -0.03247      -1.584   0.111
    38      cohesion -> discuss  -0.04271      -3.863   0.001
    39     consensus -> discuss   0.09607       9.233   0.001
    40    coregulate -> discuss  -0.07086      -3.487   0.001
    41       discuss -> discuss  -0.05201      -4.003   0.001
    42       emotion -> discuss   0.04424       3.842   0.001
    43       monitor -> discuss  -0.01033      -0.415   0.678
    44          plan -> discuss  -0.01457      -2.287   0.027
    45     synthesis -> discuss  -0.05946      -3.102   0.001
    46         adapt -> emotion   0.03043       1.012   0.315
    47      cohesion -> emotion   0.00605       0.394   0.689
    48     consensus -> emotion   0.01872       2.854   0.003
    49    coregulate -> emotion   0.05767       3.283   0.002
    50       discuss -> emotion   0.01326       1.372   0.182
    51       emotion -> emotion  -0.03144      -2.828   0.006
    52       monitor -> emotion   0.01012       0.660   0.529
    53          plan -> emotion   0.06676       7.354   0.001
    54     synthesis -> emotion  -0.01012      -0.510   0.609
    55         adapt -> monitor  -0.00696      -0.434   0.673
    56      cohesion -> monitor  -0.03578      -4.246   0.001
    57     consensus -> monitor  -0.02421      -4.674   0.001
    58    coregulate -> monitor   0.01813       1.417   0.165
    59       discuss -> monitor  -0.01176      -2.498   0.013
    60       emotion -> monitor  -0.01035      -1.554   0.126
    61       monitor -> monitor   0.00146       0.213   0.819
    62          plan -> monitor   0.00038       0.058   0.952
    63     synthesis -> monitor  -0.02139      -2.541   0.006
    64            adapt -> plan  -0.00212      -0.187   0.761
    65         cohesion -> plan   0.02325       1.351   0.177
    66        consensus -> plan  -0.06769      -5.587   0.001
    67       coregulate -> plan   0.04968       2.468   0.018
    68          discuss -> plan   0.00170       0.523   0.616
    69          emotion -> plan  -0.02079      -1.895   0.059
    70          monitor -> plan   0.01841       0.843   0.411
    71             plan -> plan  -0.08751      -6.655   0.001
    72        synthesis -> plan   0.11982       5.777   0.001
    73       adapt -> synthesis   0.00000          NA   1.000
    74    cohesion -> synthesis   0.00640       2.150   0.027
    75   consensus -> synthesis   0.00081       0.365   0.726
    76  coregulate -> synthesis   0.00043       0.071   0.948
    77     discuss -> synthesis  -0.07025      -5.969   0.001
    78     emotion -> synthesis   0.00516       2.709   0.004
    79     monitor -> synthesis   0.00521       0.771   0.444
    80        plan -> synthesis   0.00315       2.920   0.004
    81   synthesis -> synthesis   0.00000          NA   1.000

| Column | Meaning | Interpretation |
|----|----|----|
| `edge_name` | The transition (from -\> to) | Which behavioral transition is being tested |
| `diff_true` | Observed difference (High minus Low) | Direction and magnitude of the group difference |
| `effect_size` | Difference / SD of permuted differences | Standardized effect size (analogous to Cohen’s *d*). Values \> 0.5 indicate moderate effects; \> 0.8 large effects |
| `p_value` | Proportion of permutations as extreme as observed | Statistical significance. Values \< 0.05 are conventionally significant |

#### Statistically Significant Edges

Filtering for p \< 0.05 identifies the transitions for which the
observed group difference exceeds what would be expected under the null
hypothesis:

``` r

# Filter for statistically significant edges and sort by effect size
sig_perm <- perm_results$edges$stats[perm_results$edges$stats$p_value < 0.05, ]
sig_perm <- sig_perm[order(-abs(sig_perm$effect_size)), ]
sig_perm
```

                      edge_name diff_true effect_size p_value
    23     discuss -> consensus    0.2103        14.1   0.001
    5          discuss -> adapt   -0.0962       -11.5   0.001
    39     consensus -> discuss    0.0961         9.2   0.001
    53          plan -> emotion    0.0668         7.4   0.001
    71             plan -> plan   -0.0875        -6.7   0.001
    77     discuss -> synthesis   -0.0703        -6.0   0.001
    72        synthesis -> plan    0.1198         5.8   0.001
    66        consensus -> plan   -0.0677        -5.6   0.001
    29   cohesion -> coregulate   -0.0854        -5.3   0.001
    27   synthesis -> consensus    0.1905         5.0   0.001
    57     consensus -> monitor   -0.0242        -4.7   0.001
    9        synthesis -> adapt   -0.1583        -4.7   0.001
    11     cohesion -> cohesion    0.0371         4.5   0.001
    56      cohesion -> monitor   -0.0358        -4.2   0.001
    14      discuss -> cohesion    0.0291         4.2   0.001
    41       discuss -> discuss   -0.0520        -4.0   0.001
    38      cohesion -> discuss   -0.0427        -3.9   0.001
    42       emotion -> discuss    0.0442         3.8   0.001
    35       plan -> coregulate    0.0125         3.8   0.001
    30  consensus -> coregulate   -0.0360        -3.6   0.002
    20    cohesion -> consensus    0.0858         3.6   0.001
    12    consensus -> cohesion    0.0106         3.5   0.001
    40    coregulate -> discuss   -0.0709        -3.5   0.001
    33    emotion -> coregulate   -0.0242        -3.5   0.001
    49    coregulate -> emotion    0.0577         3.3   0.002
    36  synthesis -> coregulate   -0.0525        -3.2   0.003
    22  coregulate -> consensus   -0.0476        -3.1   0.004
    45     synthesis -> discuss   -0.0595        -3.1   0.001
    80        plan -> synthesis    0.0032         2.9   0.004
    17         plan -> cohesion    0.0119         2.9   0.005
    48     consensus -> emotion    0.0187         2.9   0.003
    51       emotion -> emotion   -0.0314        -2.8   0.006
    32    discuss -> coregulate   -0.0241        -2.7   0.009
    78     emotion -> synthesis    0.0052         2.7   0.004
    31 coregulate -> coregulate   -0.0182        -2.7   0.009
    63     synthesis -> monitor   -0.0214        -2.5   0.006
    59       discuss -> monitor   -0.0118        -2.5   0.013
    67       coregulate -> plan    0.0497         2.5   0.018
    44          plan -> discuss   -0.0146        -2.3   0.027
    28      adapt -> coregulate   -0.0299        -2.3   0.018
    74    cohesion -> synthesis    0.0064         2.1   0.027
    4       coregulate -> adapt    0.0112         2.0   0.039

### Reading the Results

- **Positive `diff_true`**: The transition is more probable in the High
  group than the Low group.
- **Negative `diff_true`**: The transition is more probable in the Low
  group.
- **Large `|effect_size|`**: The difference is not only statistically
  significant but substantively meaningful. Effect sizes provide
  information that p-values alone cannot: a highly significant result
  with a small effect size may reflect a trivial difference detected
  through large sample size.
- **Non-significant edges**: Even where
  [`compare()`](https://sonsoles.me/tna/reference/compare.md) reported a
  nonzero difference, a non-significant p-value indicates that such a
  difference is consistent with chance variation. These edges should not
  be treated as evidence of group divergence.

#### Centrality-Level Results

Beyond individual edges, the permutation test evaluates whether group
differences in node-level centrality measures are statistically
significant. This determines whether certain states occupy structurally
different positions in the two groups’ networks — information that
cannot be obtained from edge-level tests alone:

``` r

# Filter for significant centrality differences between groups
sig_cent <- perm_results$centralities$stats[perm_results$centralities$stats$p_value < 0.05, ]
sig_cent
```

            state  centrality diff_true effect_size p_value
    1       adapt  InStrength    -0.237        -6.6   0.001
    3   consensus  InStrength     0.537         7.5   0.001
    4  coregulate  InStrength    -0.253        -7.7   0.001
    6     emotion  InStrength     0.193         4.1   0.001
    7     monitor  InStrength    -0.092        -3.4   0.001
    8        plan  InStrength     0.122         2.8   0.003
    9   synthesis  InStrength    -0.049        -3.1   0.002
    11   cohesion OutStrength    -0.037        -4.5   0.001
    13 coregulate OutStrength     0.018         2.7   0.009
    14    discuss OutStrength     0.052         4.0   0.001
    15    emotion OutStrength     0.031         2.8   0.006
    17       plan OutStrength     0.088         6.7   0.001
    19      adapt Betweenness    -3.000        -6.1   0.001
    21  consensus Betweenness     5.000         6.3   0.002
    24    emotion Betweenness     2.000        15.8   0.001
    27  synthesis Betweenness     7.000        22.4   0.003

A significant centrality difference indicates that the state’s role in
the network architecture differs between groups. For instance, if
“Monitor” has significantly higher betweenness centrality in the High
group, this indicates that monitoring occupies a more central bridging
position in the regulatory process of high achievers — a structural
difference that has direct implications for understanding how
self-regulation operates differently across achievement levels.

#### Visualization

The permutation plot displays only the edges that reached statistical
significance, providing a clear visual summary of the confirmed group
differences:

``` r

# Only edges with p < 0.05 are displayed
plot(Permutation, minimum = 0.01, cut = 0.1)
```

![Significant group differences in transition
probabilities](tna-group-analysis_files/figure-html/fig-permutation-1.png)

Significant group differences in transition probabilities

### Bootstrap Validation of Group Models

#### Why Bootstrap Group Models?

Permutation testing establishes which between-group differences are
statistically significant, but it does not address the reliability of
the individual group models themselves. A group-specific transition
probability of 0.15 is a point estimate. Without further validation,
there is no basis for determining whether this estimate reflects a
stable property of the underlying process or whether it would shift
substantially under a different sample of sequences.

Bootstrapping addresses the replicability of individual edges within
each group. By resampling sequences with replacement and reconstructing
the transition matrix across a large number of iterations, the procedure
generates empirical sampling distributions for each edge weight, thereby
distinguishing transitions that are stable properties of the underlying
process from those whose presence is contingent on the particular sample
at hand (Saqr, Lopez-Pernas, & Tikka, 2025). Edges that do not
consistently exceed a defined threshold or that deviate beyond an
acceptable consistency range are identified as non-significant, yielding
a model in which every retained transition has demonstrated resampling
support.

### Bootstrap and Permutation Test: Complementary Confirmatory Roles

These two procedures address distinct inferential questions and are both
necessary for a rigorous group analysis:

| Method | Inferential Target | What It Confirms |
|----|----|----|
| **Permutation test** | Between-group differences | Whether observed differences in edge weights and centralities exceed what would be expected under random group assignment |
| **Bootstrap** | Within-group edge stability | Whether individual edges within each group model are replicable properties of the data or artifacts of sampling variability |

A group difference can be statistically significant (permutation) even
when the constituent group estimates are individually imprecise
(bootstrap), and an edge can be stable within one group (bootstrap)
while not differing significantly from the other group (permutation).
Neither test subsumes the other. Together, they provide a complete
inferential framework: the bootstrap identifies which transitions
reliably exist within each group, and the permutation test identifies
which transitions reliably differ between groups.

#### Bootstrapping the Group Model

Just like
[`permutation_test()`](https://sonsoles.me/tna/reference/permutation_test.md),
[`bootstrap()`](https://sonsoles.me/tna/reference/bootstrap.md) accepts
the group model directly. TNA recognizes it as a group model and
bootstraps each group automatically:

``` r

set.seed(265)  # for reproducibility
# Pass the group model directly; TNA bootstraps each group automatically
boot_groups <- bootstrap(gtna, iter = 1000, level = 0.05)
```

#### Interpreting Bootstrap Results

Each bootstrap summary reports, for every edge, whether it demonstrated
resampling stability. An edge marked `sig = TRUE` appeared consistently
across 1,000 resampled datasets; an edge marked `sig = FALSE` did not
survive this replicability criterion and should not be treated as a
confirmed feature of the group’s transition structure:

**High achievers: significant edge**

``` r

# Edges that survived the bootstrap stability criterion
boot_high_df <- boot_groups$High$summary[boot_groups$High$summary$sig == TRUE, ]
boot_high_df
```

             from         to weight p_value  sig cr_lower cr_upper ci_lower
    12  consensus   cohesion  0.020   0.033 TRUE    0.015    0.025    0.015
    14    discuss   cohesion  0.062   0.003 TRUE    0.046    0.077    0.051
    15    emotion   cohesion  0.326   0.001 TRUE    0.244    0.407    0.304
    17       plan   cohesion  0.031   0.014 TRUE    0.024    0.039    0.025
    19      adapt  consensus  0.518   0.002 TRUE    0.388    0.647    0.429
    20   cohesion  consensus  0.536   0.001 TRUE    0.402    0.670    0.503
    21  consensus  consensus  0.083   0.001 TRUE    0.063    0.104    0.074
    22 coregulate  consensus  0.109   0.012 TRUE    0.081    0.136    0.089
    23    discuss  consensus  0.425   0.001 TRUE    0.319    0.531    0.405
    24    emotion  consensus  0.336   0.001 TRUE    0.252    0.420    0.311
    25    monitor  consensus  0.160   0.008 TRUE    0.120    0.199    0.131
    26       plan  consensus  0.294   0.001 TRUE    0.220    0.367    0.277
    27  synthesis  consensus  0.576   0.001 TRUE    0.432    0.719    0.516
    29   cohesion coregulate  0.081   0.021 TRUE    0.061    0.101    0.064
    30  consensus coregulate  0.171   0.001 TRUE    0.128    0.214    0.158
    32    discuss coregulate  0.072   0.003 TRUE    0.054    0.090    0.060
    35       plan coregulate  0.024   0.025 TRUE    0.018    0.030    0.019
    39  consensus    discuss  0.233   0.001 TRUE    0.174    0.291    0.218
    40 coregulate    discuss  0.235   0.002 TRUE    0.176    0.294    0.206
    41    discuss    discuss  0.169   0.001 TRUE    0.127    0.212    0.152
    42    emotion    discuss  0.122   0.001 TRUE    0.091    0.152    0.107
    43    monitor    discuss  0.370   0.001 TRUE    0.277    0.462    0.336
    44       plan    discuss  0.060   0.001 TRUE    0.045    0.075    0.052
    47   cohesion    emotion  0.118   0.004 TRUE    0.089    0.148    0.098
    48  consensus    emotion  0.081   0.001 TRUE    0.061    0.102    0.072
    49 coregulate    emotion  0.204   0.001 TRUE    0.153    0.254    0.177
    50    discuss    emotion  0.112   0.001 TRUE    0.084    0.140    0.099
    51    emotion    emotion  0.063   0.011 TRUE    0.047    0.078    0.051
    52    monitor    emotion  0.096   0.037 TRUE    0.072    0.120    0.075
    53       plan    emotion  0.182   0.001 TRUE    0.137    0.228    0.169
    57  consensus    monitor  0.035   0.003 TRUE    0.027    0.044    0.029
    58 coregulate    monitor  0.096   0.014 TRUE    0.072    0.120    0.079
    62       plan    monitor  0.076   0.001 TRUE    0.057    0.095    0.067
    65   cohesion       plan  0.151   0.002 TRUE    0.114    0.189    0.128
    66  consensus       plan  0.364   0.001 TRUE    0.273    0.455    0.348
    67 coregulate       plan  0.266   0.001 TRUE    0.200    0.333    0.238
    69    emotion       plan  0.090   0.003 TRUE    0.068    0.113    0.076
    70    monitor       plan  0.226   0.001 TRUE    0.169    0.282    0.196
    71       plan       plan  0.328   0.001 TRUE    0.246    0.410    0.311
    77    discuss  synthesis  0.106   0.001 TRUE    0.080    0.133    0.093
       ci_upper
    12    0.024
    14    0.072
    15    0.348
    17    0.038
    19    0.602
    20    0.568
    21    0.093
    22    0.130
    23    0.443
    24    0.361
    25    0.188
    26    0.311
    27    0.629
    29    0.098
    30    0.185
    32    0.084
    35    0.029
    39    0.248
    40    0.264
    41    0.185
    42    0.138
    43    0.406
    44    0.069
    47    0.139
    48    0.090
    49    0.232
    50    0.127
    51    0.075
    52    0.120
    53    0.196
    57    0.042
    58    0.115
    62    0.085
    65    0.176
    66    0.380
    67    0.294
    69    0.104
    70    0.258
    71    0.346
    77    0.119

**Low achievers: significant edges**

``` r

# Edges that survived the bootstrap stability criterion
boot_low_df <- boot_groups$Low$summary[boot_groups$Low$summary$sig == TRUE, ]
boot_low_df
```

             from         to weight p_value  sig cr_lower cr_upper ci_lower
    5     discuss      adapt  0.120   0.001 TRUE    0.090    0.150    0.106
    9   synthesis      adapt  0.302   0.005 TRUE    0.227    0.378    0.257
    10      adapt   cohesion  0.277   0.006 TRUE    0.208    0.346    0.231
    14    discuss   cohesion  0.033   0.040 TRUE    0.025    0.041    0.026
    15    emotion   cohesion  0.325   0.001 TRUE    0.244    0.406    0.298
    17       plan   cohesion  0.020   0.046 TRUE    0.015    0.025    0.015
    19      adapt  consensus  0.462   0.001 TRUE    0.346    0.577    0.410
    20   cohesion  consensus  0.450   0.001 TRUE    0.338    0.563    0.416
    21  consensus  consensus  0.080   0.001 TRUE    0.060    0.100    0.070
    22 coregulate  consensus  0.156   0.001 TRUE    0.117    0.195    0.134
    23    discuss  consensus  0.215   0.001 TRUE    0.161    0.268    0.198
    24    emotion  consensus  0.301   0.001 TRUE    0.226    0.377    0.276
    25    monitor  consensus  0.159   0.002 TRUE    0.119    0.198    0.134
    26       plan  consensus  0.287   0.001 TRUE    0.215    0.359    0.272
    27  synthesis  consensus  0.385   0.001 TRUE    0.289    0.481    0.335
    29   cohesion coregulate  0.166   0.006 TRUE    0.125    0.208    0.139
    30  consensus coregulate  0.207   0.001 TRUE    0.155    0.259    0.191
    32    discuss coregulate  0.097   0.001 TRUE    0.072    0.121    0.084
    33    emotion coregulate  0.047   0.041 TRUE    0.036    0.059    0.037
    38   cohesion    discuss  0.083   0.034 TRUE    0.062    0.104    0.065
    39  consensus    discuss  0.137   0.001 TRUE    0.102    0.171    0.124
    40 coregulate    discuss  0.306   0.001 TRUE    0.229    0.382    0.279
    41    discuss    discuss  0.221   0.001 TRUE    0.166    0.277    0.202
    42    emotion    discuss  0.078   0.007 TRUE    0.058    0.097    0.064
    43    monitor    discuss  0.380   0.001 TRUE    0.285    0.475    0.346
    44       plan    discuss  0.075   0.001 TRUE    0.056    0.093    0.067
    47   cohesion    emotion  0.112   0.010 TRUE    0.084    0.140    0.090
    48  consensus    emotion  0.063   0.002 TRUE    0.047    0.078    0.054
    49 coregulate    emotion  0.146   0.001 TRUE    0.109    0.182    0.127
    50    discuss    emotion  0.099   0.003 TRUE    0.074    0.124    0.086
    51    emotion    emotion  0.094   0.014 TRUE    0.071    0.118    0.076
    52    monitor    emotion  0.086   0.023 TRUE    0.065    0.108    0.068
    53       plan    emotion  0.115   0.001 TRUE    0.087    0.144    0.105
    57  consensus    monitor  0.060   0.001 TRUE    0.045    0.074    0.051
    58 coregulate    monitor  0.078   0.020 TRUE    0.059    0.098    0.062
    62       plan    monitor  0.075   0.001 TRUE    0.057    0.094    0.066
    65   cohesion       plan  0.128   0.014 TRUE    0.096    0.160    0.102
    66  consensus       plan  0.432   0.001 TRUE    0.324    0.540    0.415
    67 coregulate       plan  0.217   0.001 TRUE    0.162    0.271    0.192
    69    emotion       plan  0.111   0.004 TRUE    0.083    0.139    0.095
    70    monitor       plan  0.207   0.001 TRUE    0.156    0.259    0.180
    71       plan       plan  0.415   0.001 TRUE    0.311    0.519    0.398
    77    discuss  synthesis  0.177   0.001 TRUE    0.132    0.221    0.158
       ci_upper
    5     0.135
    9     0.349
    10    0.320
    14    0.041
    15    0.351
    17    0.024
    19    0.516
    20    0.489
    21    0.091
    22    0.178
    23    0.232
    24    0.327
    25    0.184
    26    0.302
    27    0.435
    29    0.193
    30    0.222
    32    0.110
    33    0.060
    38    0.102
    39    0.149
    40    0.333
    41    0.240
    42    0.093
    43    0.412
    44    0.084
    47    0.135
    48    0.072
    49    0.166
    50    0.113
    51    0.112
    52    0.105
    53    0.127
    57    0.068
    58    0.094
    62    0.084
    65    0.152
    66    0.450
    67    0.242
    69    0.129
    70    0.236
    71    0.431
    77    0.195

| Column | Meaning |
|----|----|
| `from`, `to` | The transition being evaluated |
| `mean` | Average edge weight across bootstrap resamples |
| `ci_lower`, `ci_upper` | 95% confidence interval for the edge weight |
| `sig` | `TRUE` if the edge demonstrated resampling stability — the transition is a confirmed feature of the network |

Edges where `sig = TRUE` constitute the replicable structure of the
group model. Edges where `sig = FALSE` may appear in the point-estimate
network but lack the resampling support necessary for substantive
interpretation.

#### Visualizing Bootstrapped Networks

The plot below displays only the edges that survived the bootstrap
procedure for each group — the confirmed, replicable transition
structure. As with other group-level functions,
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) recognizes the
group bootstrap object and plots all groups automatically:

``` r

# TNA plots both group bootstrap networks automatically
plot(boot_groups, cut = 0.1)
```

![Bootstrap-validated networks by achievement
group](tna-group-analysis_files/figure-html/fig-bootstrap-groups-1.png)![Bootstrap-validated
networks by achievement
group](tna-group-analysis_files/figure-html/fig-bootstrap-groups-2.png)

Bootstrap-validated networks by achievement group

Comparing these validated networks to the raw group networks reveals
which features of each group’s transition structure survive statistical
scrutiny. Transitions present in the raw model but absent from the
bootstrapped model were contingent on the particular sample and should
not form the basis of substantive conclusions.

## Group-Level Sequence Analysis

### Comparing Subsequence Patterns

While [`compare()`](https://sonsoles.me/tna/reference/compare.md)
compares *transition matrices* (single-step probabilities),
[`compare_sequences()`](https://sonsoles.me/tna/reference/compare_sequences.md)
compares the actual *multi-step subsequence patterns* in each group.
This captures higher-order dynamics that pairwise transitions miss. For
example, a three-step pattern like Plan -\> Monitor -\> Adapt may be
common in one group but rare in another, even if each individual
pairwise transition looks similar.

The function uses Fisher’s exact test on subsequence frequencies, with
Bonferroni correction for multiple comparisons:

``` r

# Compare multi-step subsequence frequencies between groups (lengths 2-5)
seq_comp <- compare_sequences(gtna, sub = 2:5, min_freq = 5, , test = TRUE)
seq_comp
```

                                                       pattern freq_High freq_Low
    1                                          adapt->cohesion        37      102
    2                                         adapt->consensus        73      170
    4                                           adapt->discuss         5       25
    5                                       cohesion->cohesion        41        5
    6                                      cohesion->consensus       503      341
    7                                      consensus->cohesion        67       27
    8                                       consensus->discuss       789      401
    9                                       consensus->emotion       276      184
    10                                   coregulate->consensus        97      168
    11                                     coregulate->discuss       210      329
    12                                          discuss->adapt        48      234
    13                                       discuss->cohesion       124       64
    14                                      discuss->consensus       851      418
    15                                      discuss->synthesis       213      344
    16                                      emotion->consensus       521      388
    17                                        emotion->discuss       189      100
    18                                           plan->discuss       174      244
    19                                           plan->emotion       527      377
    20                                              plan->plan       948     1356
    21                                        synthesis->adapt        40      113
    23                                      synthesis->discuss         8       33
    24                                         synthesis->plan        40        9
    25                                    cohesion->coregulate        76      126
    26                                       cohesion->monitor        16       40
    27                                      consensus->monitor       120      175
    28                                        monitor->discuss       234      304
    29                                          adapt->emotion        20       41
    30                                  coregulate->coregulate        12       34
    31                                        discuss->discuss       339      431
    32                                        plan->coregulate        69       37
    34                                       emotion->cohesion       505      418
    37                                          cohesion->plan       142       97
    38                            adapt->consensus->coregulate        14       42
    39                                  adapt->consensus->plan        21       61
    40                            cohesion->consensus->discuss       129       44
    41                          consensus->cohesion->consensus        33       10
    42                           consensus->consensus->discuss        56       26
    43                        consensus->coregulate->consensus        53       90
    44                            consensus->discuss->cohesion        39        7
    45                           consensus->discuss->consensus       291       87
    46                             consensus->discuss->discuss       140       79
    47                             consensus->discuss->emotion        92       33
    48                                consensus->plan->emotion       202      139
    49                                   consensus->plan->plan       382      495
    50                             coregulate->consensus->plan        34       67
    51                              coregulate->discuss->adapt         6       32
    52                          coregulate->discuss->synthesis        20       63
    53                                discuss->adapt->cohesion        12       58
    54                               discuss->adapt->consensus        26       96
    56                            discuss->cohesion->consensus        64       30
    57                           discuss->consensus->consensus        59       28
    58                          discuss->consensus->coregulate       128       78
    59                             discuss->consensus->discuss       198       41
    60                                discuss->consensus->plan       302      181
    61                                 discuss->discuss->adapt         6       49
    62                             discuss->discuss->consensus       144       86
    63                               discuss->synthesis->adapt        29       89
    66                            emotion->cohesion->consensus       235      164
    67                             emotion->consensus->discuss       111       57
    68                             emotion->discuss->consensus        75       19
    70                               monitor->discuss->discuss        27       65
    72                                plan->emotion->consensus       167      107
    73                                  plan->emotion->discuss        61       24
    74                                   plan->plan->consensus       256      363
    75                                     plan->plan->discuss        51       93
    76                                        plan->plan->plan       282      510
    77                              synthesis->adapt->cohesion         6       29
    78                             synthesis->adapt->consensus        20       48
    81                                     emotion->coregulate        36       61
    85                                       cohesion->discuss        38       63
    86                                       cohesion->emotion       111       85
    87                                        consensus->adapt        14       16
    88                                    consensus->consensus       283      236
    89                                   consensus->coregulate       580      608
    90                                         consensus->plan      1236     1269
    91                                    consensus->synthesis        27       21
    92                                       coregulate->adapt        20       12
    93                                    coregulate->cohesion        32       39
    94                                     coregulate->emotion       182      157
    95                                     coregulate->monitor        86       84
    96                                        coregulate->plan       238      233
    97                                   coregulate->synthesis        17       20
    98                                     discuss->coregulate       145      188
    99                                        discuss->emotion       225      193
    100                                       discuss->monitor        33       55
    101                                          discuss->plan        25       21
    103                                       emotion->emotion        97      121
    104                                       emotion->monitor        49       54
    105                                          emotion->plan       140      143
    106                                         monitor->adapt         7        9
    107                                      monitor->cohesion        31       49
    108                                     monitor->consensus       101      127
    109                                    monitor->coregulate        32       51
    110                                       monitor->emotion        61       69
    111                                       monitor->monitor        12       14
    112                                          monitor->plan       143      166
    113                                     monitor->synthesis        12       11
    115                                         plan->cohesion        91       64
    116                                        plan->consensus       850      938
    117                                          plan->monitor       219      246
    118                                    synthesis->cohesion         8       14
    119                                   synthesis->consensus       160      144
    120                                     synthesis->emotion        18       28
    122                             adapt->cohesion->consensus        22       49
    132                              adapt->consensus->discuss        18       17
    154                              adapt->emotion->consensus        10        8
    181                         cohesion->consensus->consensus        44       27
    182                        cohesion->consensus->coregulate        67       69
    183                           cohesion->consensus->emotion        46       22
    184                           cohesion->consensus->monitor        11       13
    185                              cohesion->consensus->plan       169      135
    189                        cohesion->coregulate->consensus         7       21
    191                          cohesion->coregulate->discuss        15       31
    192                          cohesion->coregulate->emotion        15       20
    194                             cohesion->coregulate->plan        20       26
    198                           cohesion->discuss->consensus        15       12
    202                           cohesion->discuss->synthesis         8        5
    204                            cohesion->emotion->cohesion        30       27
    205                           cohesion->emotion->consensus        36       18
    207                             cohesion->emotion->discuss        13        9
    208                             cohesion->emotion->emotion         5        6
    210                                cohesion->emotion->plan        10       10
    215                             cohesion->monitor->discuss        10       17
    219                              cohesion->plan->consensus        36       31
    222                                cohesion->plan->emotion        28        9
    223                                cohesion->plan->monitor         8        5
    224                                   cohesion->plan->plan        43       36
    230                             consensus->adapt->cohesion         6        7
    231                            consensus->adapt->consensus         5        8
    233                        consensus->cohesion->coregulate         8        5
    240                        consensus->consensus->consensus        27       19
    241                       consensus->consensus->coregulate        41       40
    242                          consensus->consensus->emotion        25       17
    243                          consensus->consensus->monitor        15       11
    244                             consensus->consensus->plan        82      105
    246                           consensus->coregulate->adapt        15        8
    247                        consensus->coregulate->cohesion        19       19
    248                      consensus->coregulate->coregulate        11       24
    249                         consensus->coregulate->discuss       135      166
    250                         consensus->coregulate->emotion       110       85
    251                         consensus->coregulate->monitor        52       41
    252                            consensus->coregulate->plan       141      116
    253                       consensus->coregulate->synthesis         7        8
    254                              consensus->discuss->adapt        22       43
    255                         consensus->discuss->coregulate        56       35
    256                            consensus->discuss->monitor        11        8
    257                               consensus->discuss->plan         7        5
    258                          consensus->discuss->synthesis        72       76
    260                           consensus->emotion->cohesion        72       52
    261                          consensus->emotion->consensus        86       52
    263                            consensus->emotion->discuss        33       17
    264                            consensus->emotion->emotion        18       16
    265                            consensus->emotion->monitor        13        9
    266                               consensus->emotion->plan        19       19
    269                           consensus->monitor->cohesion         6       12
    270                          consensus->monitor->consensus        17       23
    271                         consensus->monitor->coregulate         5        6
    272                            consensus->monitor->discuss        40       70
    273                            consensus->monitor->emotion         9       14
    275                               consensus->monitor->plan        30       27
    278                              consensus->plan->cohesion        37       18
    279                             consensus->plan->consensus       352      334
    280                            consensus->plan->coregulate        29       14
    281                               consensus->plan->discuss        67       91
    282                               consensus->plan->monitor        86       86
    286                        consensus->synthesis->consensus         9        5
    292                           coregulate->adapt->consensus         8        6
    298                        coregulate->cohesion->consensus        16       15
    303                             coregulate->cohesion->plan         5        5
    305                       coregulate->consensus->consensus        10       20
    306                      coregulate->consensus->coregulate        14       36
    307                         coregulate->consensus->discuss        16       20
    308                         coregulate->consensus->emotion        14        9
    319                          coregulate->discuss->cohesion         9        8
    320                         coregulate->discuss->consensus        86       68
    321                        coregulate->discuss->coregulate        16       27
    322                           coregulate->discuss->discuss        27       65
    323                           coregulate->discuss->emotion        16       29
    324                           coregulate->discuss->monitor         5        6
    327                          coregulate->emotion->cohesion        56       44
    328                         coregulate->emotion->consensus        45       34
    330                           coregulate->emotion->discuss        25       18
    331                           coregulate->emotion->emotion        11       13
    333                              coregulate->emotion->plan        19       18
    337                         coregulate->monitor->consensus        14       16
    339                           coregulate->monitor->discuss        30       25
    342                              coregulate->monitor->plan        21       16
    345                             coregulate->plan->cohesion         6        5
    346                            coregulate->plan->consensus        64       56
    348                              coregulate->plan->discuss        16       12
    349                              coregulate->plan->emotion        36       29
    350                              coregulate->plan->monitor        19       15
    351                                 coregulate->plan->plan        71       99
    354                       coregulate->synthesis->consensus         6        8
    361                                discuss->adapt->emotion         6       25
    366                          discuss->cohesion->coregulate         7       10
    367                             discuss->cohesion->discuss         5        8
    368                             discuss->cohesion->emotion        12        6
    370                                discuss->cohesion->plan        13        5
    373                            discuss->consensus->emotion        54       30
    374                            discuss->consensus->monitor        27       26
    377                          discuss->coregulate->cohesion         7        7
    378                         discuss->coregulate->consensus        17       20
    380                           discuss->coregulate->discuss        32       64
    381                           discuss->coregulate->emotion        25       20
    382                           discuss->coregulate->monitor         9       18
    383                              discuss->coregulate->plan        32       38
    385                             discuss->discuss->cohesion        14       17
    386                           discuss->discuss->coregulate        16       33
    387                              discuss->discuss->discuss        53       98
    388                              discuss->discuss->emotion        33       41
    389                              discuss->discuss->monitor         5        8
    390                                 discuss->discuss->plan         7        5
    391                            discuss->discuss->synthesis        31       60
    392                             discuss->emotion->cohesion        62       61
    393                            discuss->emotion->consensus        70       63
    394                           discuss->emotion->coregulate         5        9
    395                              discuss->emotion->discuss        26       11
    396                              discuss->emotion->emotion         9       10
    397                              discuss->emotion->monitor         5        5
    398                                 discuss->emotion->plan        24       16
    404                              discuss->monitor->discuss        16       20
    410                               discuss->plan->consensus         8        7
    414                                    discuss->plan->plan         5        6
    415                           discuss->synthesis->cohesion         5       12
    416                          discuss->synthesis->consensus       113      122
    418                            discuss->synthesis->emotion         8       23
    420                               discuss->synthesis->plan        28        9
    424                          emotion->cohesion->coregulate        40       65
    425                             emotion->cohesion->discuss        20       35
    426                             emotion->cohesion->emotion        64       45
    427                             emotion->cohesion->monitor         7       24
    428                                emotion->cohesion->plan        70       46
    432                          emotion->consensus->consensus        51       27
    433                         emotion->consensus->coregulate        87       71
    434                            emotion->consensus->emotion        29       16
    435                            emotion->consensus->monitor        18       24
    436                               emotion->consensus->plan       165      155
    441                           emotion->coregulate->discuss         5       20
    442                           emotion->coregulate->emotion         8        6
    443                           emotion->coregulate->monitor         7        8
    444                              emotion->coregulate->plan        10       11
    448                           emotion->discuss->coregulate         8        9
    449                              emotion->discuss->discuss        34       21
    450                              emotion->discuss->emotion        19        8
    453                            emotion->discuss->synthesis        21       16
    455                             emotion->emotion->cohesion        35       36
    456                            emotion->emotion->consensus        29       33
    458                              emotion->emotion->discuss         9        5
    459                              emotion->emotion->emotion         9       17
    464                            emotion->monitor->consensus         5       10
    466                              emotion->monitor->discuss        15       18
    467                              emotion->monitor->emotion         5        5
    472                               emotion->plan->consensus        38       37
    474                                 emotion->plan->discuss        10       10
    475                                 emotion->plan->emotion        21       14
    476                                 emotion->plan->monitor         9       14
    477                                    emotion->plan->plan        43       53
    486                           monitor->cohesion->consensus        16       22
    493                          monitor->consensus->consensus         5       12
    494                         monitor->consensus->coregulate        20       21
    495                            monitor->consensus->discuss        27       18
    497                            monitor->consensus->monitor         5       10
    498                               monitor->consensus->plan        31       52
    502                         monitor->coregulate->consensus         5        9
    504                           monitor->coregulate->discuss         8       11
    507                              monitor->coregulate->plan         7        9
    509                             monitor->discuss->cohesion        23       16
    510                            monitor->discuss->consensus        88       54
    511                           monitor->discuss->coregulate        15       28
    512                              monitor->discuss->emotion        25       32
    515                            monitor->discuss->synthesis        25       50
    516                             monitor->emotion->cohesion        12       23
    517                            monitor->emotion->consensus        21       22
    522                                 monitor->emotion->plan        10        5
    530                               monitor->plan->consensus        33       49
    532                                 monitor->plan->discuss         5       10
    533                                 monitor->plan->emotion        24       20
    534                                 monitor->plan->monitor         8        8
    535                                    monitor->plan->plan        57       60
    547                              plan->cohesion->consensus        53       24
    550                                plan->cohesion->emotion         9        8
    552                                   plan->cohesion->plan        12        9
    554                              plan->consensus->cohesion        12       10
    555                             plan->consensus->consensus        62       65
    556                            plan->consensus->coregulate       147      184
    557                               plan->consensus->discuss       161      117
    558                               plan->consensus->emotion        71       60
    559                               plan->consensus->monitor        28       59
    560                                  plan->consensus->plan       289      354
    561                             plan->consensus->synthesis         6       10
    564                              plan->coregulate->discuss        10       13
    565                              plan->coregulate->emotion        13        5
    567                                 plan->coregulate->plan        23        8
    569                                plan->discuss->cohesion         6        7
    570                               plan->discuss->consensus        70       47
    571                              plan->discuss->coregulate        20       25
    572                                 plan->discuss->discuss        26       52
    573                                 plan->discuss->emotion        14       20
    576                               plan->discuss->synthesis        18       36
    578                                plan->emotion->cohesion       161      107
    579                              plan->emotion->coregulate        11       22
    580                                 plan->emotion->emotion        30       35
    581                                 plan->emotion->monitor         9       14
    582                                    plan->emotion->plan        43       37
    585                                plan->monitor->cohesion         9       10
    586                               plan->monitor->consensus        34       44
    587                              plan->monitor->coregulate         9       18
    588                                 plan->monitor->discuss        76       75
    589                                 plan->monitor->emotion        22       16
    591                                    plan->monitor->plan        45       55
    594                                   plan->plan->cohesion        23       27
    595                                 plan->plan->coregulate        17       16
    596                                    plan->plan->emotion       164      137
    597                                    plan->plan->monitor        70       92
    615                        synthesis->consensus->consensus         9       13
    616                       synthesis->consensus->coregulate        22       23
    617                          synthesis->consensus->discuss        31       26
    620                             synthesis->consensus->plan        58       58
    637                           synthesis->emotion->cohesion         5       10
    638                          synthesis->emotion->consensus         8        9
    652                                  synthesis->plan->plan        10        5
    660                       adapt->cohesion->consensus->plan         9       17
    693                  adapt->consensus->coregulate->discuss         6       15
    717                      adapt->consensus->plan->consensus         5       12
    722                           adapt->consensus->plan->plan         6       34
    836                   cohesion->consensus->consensus->plan        11       13
    841               cohesion->consensus->coregulate->discuss        18       23
    842               cohesion->consensus->coregulate->emotion        10        5
    844                  cohesion->consensus->coregulate->plan        12       10
    847                cohesion->consensus->discuss->consensus        42       12
    848               cohesion->consensus->discuss->coregulate        10        6
    849                  cohesion->consensus->discuss->discuss        27       13
    850                  cohesion->consensus->discuss->emotion         9        5
    855                cohesion->consensus->emotion->consensus        18        6
    867                   cohesion->consensus->plan->consensus        52       37
    869                     cohesion->consensus->plan->discuss        10        9
    870                     cohesion->consensus->plan->emotion        28       19
    871                     cohesion->consensus->plan->monitor         7       12
    872                        cohesion->consensus->plan->plan        49       46
    890               cohesion->coregulate->discuss->consensus         5        5
    933                     cohesion->discuss->consensus->plan         8        5
    953                 cohesion->emotion->cohesion->consensus        11       17
    965                     cohesion->emotion->consensus->plan         9        9
    1026                 cohesion->plan->consensus->coregulate         9        6
    1030                       cohesion->plan->consensus->plan        13       12
    1056                       cohesion->plan->plan->consensus        16        8
    1058                         cohesion->plan->plan->emotion         7        5
    1060                            cohesion->plan->plan->plan        11       16
    1110                 consensus->consensus->consensus->plan        12        9
    1114             consensus->consensus->coregulate->discuss         6       12
    1115             consensus->consensus->coregulate->emotion        12        7
    1117                consensus->consensus->coregulate->plan        13        9
    1121              consensus->consensus->discuss->consensus        24        6
    1125              consensus->consensus->discuss->synthesis         5        8
    1127              consensus->consensus->emotion->consensus         6        5
    1136                consensus->consensus->monitor->discuss         8        6
    1140                 consensus->consensus->plan->consensus        36       33
    1143                   consensus->consensus->plan->emotion        13       10
    1145                      consensus->consensus->plan->plan        20       35
    1156            consensus->coregulate->cohesion->consensus         9        5
    1161           consensus->coregulate->consensus->consensus         7       10
    1162          consensus->coregulate->consensus->coregulate         7       24
    1163             consensus->coregulate->consensus->discuss        10       13
    1166                consensus->coregulate->consensus->plan        19       33
    1178             consensus->coregulate->discuss->consensus        60       35
    1179            consensus->coregulate->discuss->coregulate         9       12
    1180               consensus->coregulate->discuss->discuss        12       32
    1181               consensus->coregulate->discuss->emotion         9       12
    1184             consensus->coregulate->discuss->synthesis        14       33
    1185              consensus->coregulate->emotion->cohesion        33       18
    1186             consensus->coregulate->emotion->consensus        28       23
    1188               consensus->coregulate->emotion->discuss        15       10
    1189               consensus->coregulate->emotion->emotion         6        7
    1191                  consensus->coregulate->emotion->plan        12       10
    1195             consensus->coregulate->monitor->consensus        10       10
    1197               consensus->coregulate->monitor->discuss        17       10
    1199                  consensus->coregulate->monitor->plan        13       10
    1203                consensus->coregulate->plan->consensus        37       26
    1205                  consensus->coregulate->plan->discuss         7        7
    1206                  consensus->coregulate->plan->emotion        22       18
    1207                  consensus->coregulate->plan->monitor        14        5
    1208                     consensus->coregulate->plan->plan        39       49
    1215                  consensus->discuss->adapt->consensus        12       20
    1231             consensus->discuss->consensus->coregulate        42       14
    1232                consensus->discuss->consensus->discuss        63       10
    1233                consensus->discuss->consensus->emotion        16        6
    1234                consensus->discuss->consensus->monitor         7       11
    1235                   consensus->discuss->consensus->plan       103       36
    1240               consensus->discuss->coregulate->discuss        12       15
    1243                  consensus->discuss->coregulate->plan        13        9
    1246                consensus->discuss->discuss->consensus        51       10
    1247               consensus->discuss->discuss->coregulate         6        8
    1248                  consensus->discuss->discuss->discuss        26       16
    1249                  consensus->discuss->discuss->emotion        16        7
    1252                consensus->discuss->discuss->synthesis        14       14
    1253                 consensus->discuss->emotion->cohesion        23       12
    1254                consensus->discuss->emotion->consensus        33       11
    1272                  consensus->discuss->synthesis->adapt         9       26
    1274              consensus->discuss->synthesis->consensus        40       28
    1282               consensus->emotion->cohesion->consensus        37       15
    1283              consensus->emotion->cohesion->coregulate         7        9
    1285                 consensus->emotion->cohesion->emotion        10        5
    1287                    consensus->emotion->cohesion->plan         7       10
    1290             consensus->emotion->consensus->coregulate        21       10
    1291                consensus->emotion->consensus->discuss        17       10
    1294                   consensus->emotion->consensus->plan        24       20
    1307                 consensus->emotion->emotion->cohesion         9        6
    1323                        consensus->emotion->plan->plan         6        6
    1345                consensus->monitor->discuss->consensus        16       16
    1351                consensus->monitor->discuss->synthesis         5       13
    1363                   consensus->monitor->plan->consensus         7        8
    1368                        consensus->monitor->plan->plan        14        9
    1375                  consensus->plan->cohesion->consensus        25        7
    1382                  consensus->plan->consensus->cohesion         8        5
    1383                 consensus->plan->consensus->consensus        31       20
    1384                consensus->plan->consensus->coregulate        64       66
    1385                   consensus->plan->consensus->discuss        64       54
    1386                   consensus->plan->consensus->emotion        34       20
    1387                   consensus->plan->consensus->monitor        13       15
    1388                      consensus->plan->consensus->plan       108      120
    1399                   consensus->plan->discuss->consensus        30       20
    1400                  consensus->plan->discuss->coregulate         9        6
    1401                     consensus->plan->discuss->discuss        13       22
    1402                     consensus->plan->discuss->emotion         6        6
    1406                    consensus->plan->emotion->cohesion        67       44
    1407                   consensus->plan->emotion->consensus        64       41
    1409                     consensus->plan->emotion->discuss        18        6
    1410                     consensus->plan->emotion->emotion        12        8
    1411                     consensus->plan->emotion->monitor         5        6
    1412                        consensus->plan->emotion->plan        14       14
    1416                   consensus->plan->monitor->consensus         8       16
    1418                     consensus->plan->monitor->discuss        34       24
    1421                        consensus->plan->monitor->plan        18       24
    1424                       consensus->plan->plan->cohesion         8       10
    1425                      consensus->plan->plan->consensus        92      141
    1426                     consensus->plan->plan->coregulate        10        6
    1427                        consensus->plan->plan->discuss        25       32
    1428                        consensus->plan->plan->emotion        62       47
    1429                        consensus->plan->plan->monitor        31       34
    1430                           consensus->plan->plan->plan       118      187
    1475                 coregulate->cohesion->consensus->plan         5        8
    1511             coregulate->consensus->discuss->consensus         9        7
    1526                coregulate->consensus->plan->consensus        10       14
    1529                  coregulate->consensus->plan->emotion         5       10
    1531                     coregulate->consensus->plan->plan        11       33
    1564             coregulate->discuss->consensus->consensus         7        7
    1565            coregulate->discuss->consensus->coregulate        13       14
    1567               coregulate->discuss->consensus->emotion         5        5
    1569                  coregulate->discuss->consensus->plan        31       29
    1571              coregulate->discuss->coregulate->discuss         5        9
    1578               coregulate->discuss->discuss->consensus        15       17
    1584                coregulate->discuss->emotion->cohesion         5        9
    1601             coregulate->discuss->synthesis->consensus        13       29
    1609              coregulate->emotion->cohesion->consensus        22       20
    1612                coregulate->emotion->cohesion->emotion         9        5
    1617            coregulate->emotion->consensus->coregulate         5        5
    1618               coregulate->emotion->consensus->discuss         8        5
    1621                  coregulate->emotion->consensus->plan        18       16
    1651                       coregulate->emotion->plan->plan         5        6
    1675               coregulate->monitor->discuss->consensus        13        6
    1685                  coregulate->monitor->plan->consensus         6        5
    1689                       coregulate->monitor->plan->plan         7        5
    1700               coregulate->plan->consensus->coregulate        10        9
    1701                  coregulate->plan->consensus->discuss        12        7
    1702                  coregulate->plan->consensus->emotion         6        9
    1704                     coregulate->plan->consensus->plan        18       20
    1716                   coregulate->plan->emotion->cohesion        15        5
    1717                  coregulate->plan->emotion->consensus         8       12
    1726                    coregulate->plan->monitor->discuss         5        8
    1730                     coregulate->plan->plan->consensus        21       26
    1733                       coregulate->plan->plan->emotion        18       11
    1734                       coregulate->plan->plan->monitor         6       10
    1735                          coregulate->plan->plan->plan        16       31
    1751                   discuss->adapt->cohesion->consensus         8       28
    1760                 discuss->adapt->consensus->coregulate         6       23
    1761                    discuss->adapt->consensus->discuss         7        7
    1764                       discuss->adapt->consensus->plan         5       32
    1796              discuss->cohesion->consensus->coregulate         9       11
    1797                 discuss->cohesion->consensus->discuss        20        7
    1800                    discuss->cohesion->consensus->plan        21        7
    1834             discuss->consensus->consensus->coregulate         8        6
    1838                   discuss->consensus->consensus->plan        21       13
    1841             discuss->consensus->coregulate->consensus        11       11
    1843               discuss->consensus->coregulate->discuss        29       13
    1844               discuss->consensus->coregulate->emotion        23       13
    1845               discuss->consensus->coregulate->monitor        11        8
    1846                  discuss->consensus->coregulate->plan        32       16
    1850                discuss->consensus->discuss->consensus        68        8
    1852                  discuss->consensus->discuss->discuss        36        6
    1856                discuss->consensus->discuss->synthesis        17        9
    1857                 discuss->consensus->emotion->cohesion        16        8
    1858                discuss->consensus->emotion->consensus        17        6
    1860                  discuss->consensus->emotion->discuss         7        5
    1868                  discuss->consensus->monitor->discuss        11        5
    1875                   discuss->consensus->plan->consensus        89       45
    1877                     discuss->consensus->plan->discuss        14       12
    1878                     discuss->consensus->plan->emotion        46       19
    1879                     discuss->consensus->plan->monitor        24        8
    1880                        discuss->consensus->plan->plan        95       81
    1894                  discuss->coregulate->consensus->plan         6        8
    1896               discuss->coregulate->discuss->consensus        10       14
    1897              discuss->coregulate->discuss->coregulate         6        6
    1898                 discuss->coregulate->discuss->discuss         6       12
    1901                discuss->coregulate->emotion->cohesion        10        9
    1915                  discuss->coregulate->plan->consensus         9       11
    1920                       discuss->coregulate->plan->plan        12       13
    1931                 discuss->discuss->cohesion->consensus         8        9
    1938                discuss->discuss->consensus->consensus         6        7
    1939               discuss->discuss->consensus->coregulate        20       13
    1940                  discuss->discuss->consensus->discuss        36        7
    1941                  discuss->discuss->consensus->emotion        15        9
    1943                     discuss->discuss->consensus->plan        51       37
    1954                  discuss->discuss->discuss->consensus        16       26
    1956                    discuss->discuss->discuss->discuss         8       19
    1957                    discuss->discuss->discuss->emotion         8        6
    1960                  discuss->discuss->discuss->synthesis         6       13
    1961                   discuss->discuss->emotion->cohesion        10       14
    1962                  discuss->discuss->emotion->consensus         9       14
    1978                    discuss->discuss->synthesis->adapt         5       13
    1980                discuss->discuss->synthesis->consensus        13       21
    1988                 discuss->emotion->cohesion->consensus        31       28
    1989                discuss->emotion->cohesion->coregulate         6        9
    1991                   discuss->emotion->cohesion->emotion         5        8
    1996                discuss->emotion->consensus->consensus         6        8
    1997               discuss->emotion->consensus->coregulate         8       12
    2001                     discuss->emotion->consensus->plan        29       25
    2024                     discuss->emotion->plan->consensus         7        8
    2027                          discuss->emotion->plan->plan         5        7
    2073                   discuss->synthesis->adapt->cohesion         5       24
    2074                  discuss->synthesis->adapt->consensus        13       35
    2088             discuss->synthesis->consensus->coregulate        18       20
    2089                discuss->synthesis->consensus->discuss        23       20
    2092                   discuss->synthesis->consensus->plan        40       48
    2121                        discuss->synthesis->plan->plan         5        5
    2136               emotion->cohesion->consensus->consensus        23       16
    2137              emotion->cohesion->consensus->coregulate        31       31
    2138                 emotion->cohesion->consensus->discuss        61       19
    2139                 emotion->cohesion->consensus->emotion        24        9
    2141                    emotion->cohesion->consensus->plan        79       70
    2144              emotion->cohesion->coregulate->consensus         6       12
    2146                emotion->cohesion->coregulate->discuss         5       20
    2147                emotion->cohesion->coregulate->emotion         9        9
    2149                   emotion->cohesion->coregulate->plan         8       11
    2153                 emotion->cohesion->discuss->consensus         5        8
    2159                  emotion->cohesion->emotion->cohesion        16       13
    2160                 emotion->cohesion->emotion->consensus        21        9
    2162                   emotion->cohesion->emotion->discuss         9        6
    2174                    emotion->cohesion->plan->consensus        17       13
    2177                      emotion->cohesion->plan->emotion        13        6
    2179                         emotion->cohesion->plan->plan        22       15
    2190             emotion->consensus->consensus->coregulate         8        6
    2194                   emotion->consensus->consensus->plan        13       10
    2198             emotion->consensus->coregulate->consensus         6        9
    2200               emotion->consensus->coregulate->discuss        22       20
    2201               emotion->consensus->coregulate->emotion        18       12
    2203                  emotion->consensus->coregulate->plan        22       11
    2205                    emotion->consensus->discuss->adapt         7        6
    2207                emotion->consensus->discuss->consensus        41        9
    2208               emotion->consensus->discuss->coregulate         7        7
    2209                  emotion->consensus->discuss->discuss        20        8
    2210                  emotion->consensus->discuss->emotion        14        5
    2213                emotion->consensus->discuss->synthesis        11       14
    2215                emotion->consensus->emotion->consensus        13        5
    2229                   emotion->consensus->plan->consensus        47       43
    2231                     emotion->consensus->plan->discuss         7       11
    2232                     emotion->consensus->plan->emotion        25       19
    2233                     emotion->consensus->plan->monitor        14        9
    2234                        emotion->consensus->plan->plan        51       56
    2283               emotion->discuss->consensus->coregulate        13        6
    2287                     emotion->discuss->consensus->plan        27       10
    2314                emotion->discuss->synthesis->consensus        14        5
    2321                 emotion->emotion->cohesion->consensus        18        7
    2324                   emotion->emotion->cohesion->emotion         5        7
    2329                  emotion->emotion->consensus->discuss         5        6
    2332                     emotion->emotion->consensus->plan        15       21
    2346                  emotion->emotion->emotion->consensus         7        5
    2399                  emotion->plan->consensus->coregulate         8        7
    2403                        emotion->plan->consensus->plan         8       14
    2413                      emotion->plan->emotion->cohesion        10        5
    2427                        emotion->plan->plan->consensus         9       10
    2432                             emotion->plan->plan->plan        11       20
    2452                 monitor->cohesion->consensus->discuss         6        5
    2501                   monitor->consensus->plan->consensus        12       16
    2506                        monitor->consensus->plan->plan         7       23
    2549                 monitor->discuss->cohesion->consensus        11        5
    2556                monitor->discuss->consensus->consensus         8        6
    2557               monitor->discuss->consensus->coregulate        13        8
    2558                  monitor->discuss->consensus->discuss        21       10
    2561                     monitor->discuss->consensus->plan        27       23
    2566                 monitor->discuss->coregulate->discuss         5        8
    2572                  monitor->discuss->discuss->consensus        13       12
    2578                   monitor->discuss->emotion->cohesion         5        9
    2579                  monitor->discuss->emotion->consensus         9       12
    2594                monitor->discuss->synthesis->consensus        14       20
    2600                 monitor->emotion->cohesion->consensus         7        9
    2612                     monitor->emotion->consensus->plan         8        6
    2647                  monitor->plan->consensus->coregulate         5       11
    2651                        monitor->plan->consensus->plan        12       20
    2660                      monitor->plan->emotion->cohesion         7        9
    2673                        monitor->plan->plan->consensus        19       15
    2676                          monitor->plan->plan->emotion         9        6
    2678                             monitor->plan->plan->plan        17       23
    2713                       plan->cohesion->consensus->plan        15       11
    2745                 plan->consensus->consensus->consensus         6        8
    2746                plan->consensus->consensus->coregulate        13       11
    2747                   plan->consensus->consensus->discuss         7        9
    2750                      plan->consensus->consensus->plan        18       25
    2754                plan->consensus->coregulate->consensus        17       34
    2756                  plan->consensus->coregulate->discuss        35       46
    2757                  plan->consensus->coregulate->emotion        30       23
    2758                  plan->consensus->coregulate->monitor        12       14
    2759                     plan->consensus->coregulate->plan        36       41
    2763                   plan->consensus->discuss->consensus        56       21
    2764                  plan->consensus->discuss->coregulate         8       11
    2765                     plan->consensus->discuss->discuss        33       24
    2766                     plan->consensus->discuss->emotion        25       11
    2769                   plan->consensus->discuss->synthesis        15       22
    2771                    plan->consensus->emotion->cohesion        18       21
    2772                   plan->consensus->emotion->consensus        19       14
    2774                     plan->consensus->emotion->discuss         8        6
    2775                     plan->consensus->emotion->emotion         5        8
    2779                   plan->consensus->monitor->consensus         5        7
    2781                     plan->consensus->monitor->discuss         8       23
    2784                        plan->consensus->monitor->plan         7       11
    2787                       plan->consensus->plan->cohesion         6        8
    2788                      plan->consensus->plan->consensus        63       94
    2789                     plan->consensus->plan->coregulate         7        6
    2790                        plan->consensus->plan->discuss        19       25
    2791                        plan->consensus->plan->emotion        52       36
    2792                        plan->consensus->plan->monitor        25       29
    2793                           plan->consensus->plan->plan        97      128
    2839                  plan->discuss->consensus->coregulate         8       11
    2843                        plan->discuss->consensus->plan        30       20
    2850                       plan->discuss->coregulate->plan         6        5
    2854                     plan->discuss->discuss->consensus        12        9
    2860                     plan->discuss->discuss->synthesis         5        7
    2862                     plan->discuss->emotion->consensus         6        9
    2879                   plan->discuss->synthesis->consensus         7        7
    2886                    plan->emotion->cohesion->consensus        76       46
    2887                   plan->emotion->cohesion->coregulate         8       15
    2888                      plan->emotion->cohesion->discuss        10        6
    2889                      plan->emotion->cohesion->emotion        22       13
    2891                         plan->emotion->cohesion->plan        20       14
    2894                   plan->emotion->consensus->consensus        16        8
    2895                  plan->emotion->consensus->coregulate        28       22
    2896                     plan->emotion->consensus->discuss        37       18
    2898                     plan->emotion->consensus->monitor         7        7
    2899                        plan->emotion->consensus->plan        47       36
    2918                      plan->emotion->emotion->cohesion         9       11
    2919                     plan->emotion->emotion->consensus         8       10
    2933                        plan->emotion->plan->consensus        14        8
    2938                             plan->emotion->plan->plan        14       15
    2950                  plan->monitor->consensus->coregulate         7        5
    2951                     plan->monitor->consensus->discuss         7        7
    2954                        plan->monitor->consensus->plan         9       20
    2964                     plan->monitor->discuss->consensus        22       12
    2965                    plan->monitor->discuss->coregulate         5        8
    2966                       plan->monitor->discuss->discuss        13       20
    2967                       plan->monitor->discuss->emotion        13        5
    2970                     plan->monitor->discuss->synthesis         7        9
    2971                      plan->monitor->emotion->cohesion         5        7
    2972                     plan->monitor->emotion->consensus         6        5
    2984                        plan->monitor->plan->consensus         7       14
    2987                          plan->monitor->plan->emotion         8        6
    2989                             plan->monitor->plan->plan        19       19
    2997                       plan->plan->cohesion->consensus        11        9
    3005                      plan->plan->consensus->consensus        18       30
    3006                     plan->plan->consensus->coregulate        38       75
    3007                        plan->plan->consensus->discuss        47       40
    3008                        plan->plan->consensus->emotion        16       24
    3009                        plan->plan->consensus->monitor         8       27
    3010                           plan->plan->consensus->plan        99      134
    3019                         plan->plan->discuss->cohesion         5        6
    3020                        plan->plan->discuss->consensus        18       21
    3022                          plan->plan->discuss->discuss         7       15
    3026                        plan->plan->discuss->synthesis         7        8
    3027                         plan->plan->emotion->cohesion        41       33
    3028                        plan->plan->emotion->consensus        56       37
    3029                       plan->plan->emotion->coregulate         6        7
    3030                          plan->plan->emotion->discuss        22       10
    3031                          plan->plan->emotion->emotion        11       19
    3033                             plan->plan->emotion->plan        14       15
    3036                        plan->plan->monitor->consensus        14       17
    3038                          plan->plan->monitor->discuss        20       24
    3039                          plan->plan->monitor->emotion         7        7
    3041                             plan->plan->monitor->plan        15       22
    3044                            plan->plan->plan->cohesion         7        7
    3045                           plan->plan->plan->consensus        78      129
    3047                             plan->plan->plan->discuss         9       41
    3048                             plan->plan->plan->emotion        50       54
    3049                             plan->plan->plan->monitor        20       31
    3050                                plan->plan->plan->plan        83      195
    3069                  synthesis->adapt->consensus->discuss         6        6
    3072                     synthesis->adapt->consensus->plan         6       17
    3125              synthesis->consensus->discuss->consensus        10        8
    3144                 synthesis->consensus->plan->consensus        11       13
    3145                   synthesis->consensus->plan->discuss         5        6
    3148                      synthesis->consensus->plan->plan        22       23
    3256           adapt->cohesion->consensus->plan->consensus         5        7
    3566   cohesion->consensus->coregulate->discuss->consensus         7        5
    3601         cohesion->consensus->discuss->consensus->plan        14        5
    3666      cohesion->consensus->plan->consensus->coregulate         5       11
    3667         cohesion->consensus->plan->consensus->discuss        10        5
    3670            cohesion->consensus->plan->consensus->plan        16       11
    3679          cohesion->consensus->plan->emotion->cohesion         8       12
    3693            cohesion->consensus->plan->plan->consensus        15       14
    3695              cohesion->consensus->plan->plan->emotion        10        7
    3697                 cohesion->consensus->plan->plan->plan        15       10
    4001                 cohesion->plan->consensus->plan->plan         6        6
    4241           consensus->consensus->plan->consensus->plan        13       15
    4263           consensus->consensus->plan->plan->consensus         9       12
    4268                consensus->consensus->plan->plan->plan         5       10
    4331     consensus->coregulate->consensus->plan->consensus         5        7
    4335          consensus->coregulate->consensus->plan->plan         6       15
    4368 consensus->coregulate->discuss->consensus->coregulate         8        7
    4372       consensus->coregulate->discuss->consensus->plan        22       14
    4380    consensus->coregulate->discuss->discuss->consensus         6       10
    4386     consensus->coregulate->discuss->emotion->cohesion         5        5
    4402  consensus->coregulate->discuss->synthesis->consensus         9       12
    4408   consensus->coregulate->emotion->cohesion->consensus        14        8
    4419       consensus->coregulate->emotion->consensus->plan        11       11
    4487          consensus->coregulate->plan->consensus->plan        14        9
    4511          consensus->coregulate->plan->plan->consensus        11       13
    4516               consensus->coregulate->plan->plan->plan        10       16
    4580       consensus->discuss->consensus->coregulate->plan         7        5
    4603        consensus->discuss->consensus->plan->consensus        30        9
    4608             consensus->discuss->consensus->plan->plan        30       16
    4686      consensus->discuss->emotion->cohesion->consensus        12        7
    4731       consensus->discuss->synthesis->adapt->consensus         5        5
    4744        consensus->discuss->synthesis->consensus->plan        13       18
    4768         consensus->emotion->cohesion->consensus->plan        10        9
    4826             consensus->emotion->consensus->plan->plan         6       10
    4945          consensus->monitor->discuss->consensus->plan         5        6
    5040     consensus->plan->consensus->consensus->coregulate         7        5
    5044           consensus->plan->consensus->consensus->plan         9        6
    5049       consensus->plan->consensus->coregulate->discuss        15       18
    5050       consensus->plan->consensus->coregulate->emotion        14        8
    5051       consensus->plan->consensus->coregulate->monitor         5        6
    5052          consensus->plan->consensus->coregulate->plan        18       12
    5056        consensus->plan->consensus->discuss->consensus        18       11
    5058          consensus->plan->consensus->discuss->discuss        15       11
    5059          consensus->plan->consensus->discuss->emotion        10        5
    5062        consensus->plan->consensus->discuss->synthesis         7        8
    5064         consensus->plan->consensus->emotion->cohesion         8        5
    5065        consensus->plan->consensus->emotion->consensus        11        5
    5077           consensus->plan->consensus->plan->consensus        26       36
    5079             consensus->plan->consensus->plan->discuss         6       13
    5080             consensus->plan->consensus->plan->emotion        21        9
    5081             consensus->plan->consensus->plan->monitor         8        9
    5082                consensus->plan->consensus->plan->plan        34       43
    5114             consensus->plan->discuss->consensus->plan        10        7
    5143         consensus->plan->emotion->cohesion->consensus        34       21
    5148              consensus->plan->emotion->cohesion->plan         8        6
    5150       consensus->plan->emotion->consensus->coregulate        10        7
    5151          consensus->plan->emotion->consensus->discuss        18        5
    5154             consensus->plan->emotion->consensus->plan        13       15
    5226                  consensus->plan->monitor->plan->plan         7        9
    5235           consensus->plan->plan->consensus->consensus         8       14
    5236          consensus->plan->plan->consensus->coregulate        14       31
    5237             consensus->plan->plan->consensus->discuss        16       17
    5238             consensus->plan->plan->consensus->emotion         7        8
    5240                consensus->plan->plan->consensus->plan        36       47
    5249             consensus->plan->plan->discuss->consensus         8        5
    5256              consensus->plan->plan->emotion->cohesion        16       11
    5257             consensus->plan->plan->emotion->consensus        19       16
    5260               consensus->plan->plan->emotion->emotion         8        7
    5264             consensus->plan->plan->monitor->consensus         7        7
    5266               consensus->plan->plan->monitor->discuss         8        7
    5268                  consensus->plan->plan->monitor->plan         7        8
    5272                consensus->plan->plan->plan->consensus        37       42
    5275                  consensus->plan->plan->plan->emotion        21       20
    5276                  consensus->plan->plan->plan->monitor        10       11
    5277                     consensus->plan->plan->plan->plan        25       73
    5558       coregulate->discuss->consensus->plan->consensus         9       11
    5563            coregulate->discuss->consensus->plan->plan         9       11
    5592         coregulate->discuss->discuss->consensus->plan         6        6
    5671        coregulate->emotion->cohesion->consensus->plan         8       13
    5910               coregulate->plan->consensus->plan->plan         6        8
    6009                    coregulate->plan->plan->plan->plan         6        9
    6244        discuss->consensus->consensus->plan->consensus         9        5
    6269     discuss->consensus->coregulate->emotion->cohesion         5        5
    6288            discuss->consensus->coregulate->plan->plan         8        9
    6332     discuss->consensus->discuss->synthesis->consensus        10        5
    6388       discuss->consensus->plan->consensus->coregulate        20       13
    6389          discuss->consensus->plan->consensus->discuss        17       12
    6392             discuss->consensus->plan->consensus->plan        26       12
    6405           discuss->consensus->plan->emotion->cohesion        19        6
    6420             discuss->consensus->plan->plan->consensus        24       24
    6423               discuss->consensus->plan->plan->emotion        20        7
    6424               discuss->consensus->plan->plan->monitor         7       11
    6425                  discuss->consensus->plan->plan->plan        30       30
    6625          discuss->discuss->consensus->plan->consensus        17       11
    6630               discuss->discuss->consensus->plan->plan        16       18
    6739          discuss->discuss->synthesis->consensus->plan         8        7
    6759        discuss->emotion->cohesion->consensus->discuss         8        5
    6762           discuss->emotion->cohesion->consensus->plan         9        9
    6810          discuss->emotion->consensus->plan->consensus         8        6
    6813               discuss->emotion->consensus->plan->plan         9       10
    6964            discuss->synthesis->adapt->consensus->plan         5       11
    7007     discuss->synthesis->consensus->discuss->consensus         7        7
    7024        discuss->synthesis->consensus->plan->consensus        11       10
    7028             discuss->synthesis->consensus->plan->plan        16       18
    7132         emotion->cohesion->consensus->consensus->plan         8        5
    7137     emotion->cohesion->consensus->coregulate->discuss        12        9
    7143      emotion->cohesion->consensus->discuss->consensus        20        6
    7145        emotion->cohesion->consensus->discuss->discuss        14        5
    7160         emotion->cohesion->consensus->plan->consensus        22       20
    7163           emotion->cohesion->consensus->plan->emotion        12       12
    7165              emotion->cohesion->consensus->plan->plan        21       25
    7227       emotion->cohesion->emotion->cohesion->consensus         8        9
    7304                   emotion->cohesion->plan->plan->plan         5        6
    7387            emotion->consensus->coregulate->plan->plan         9        5
    7399          emotion->consensus->discuss->consensus->plan        11        6
    7470       emotion->consensus->plan->consensus->coregulate         9       11
    7471          emotion->consensus->plan->consensus->discuss         8        5
    7474             emotion->consensus->plan->consensus->plan        16       14
    7485           emotion->consensus->plan->emotion->cohesion         6        7
    7486          emotion->consensus->plan->emotion->consensus        10        6
    7499             emotion->consensus->plan->plan->consensus        13       12
    7500               emotion->consensus->plan->plan->discuss         6        5
    7503                  emotion->consensus->plan->plan->plan        16       25
    7605               emotion->discuss->consensus->plan->plan         8        8
    7714          emotion->emotion->consensus->plan->consensus         5        6
    8186          monitor->discuss->consensus->plan->consensus         6        5
    8191               monitor->discuss->consensus->plan->plan         7        9
    8221            monitor->discuss->discuss->consensus->plan         5        5
    8470                  monitor->plan->plan->consensus->plan         8        5
    8483                  monitor->plan->plan->plan->consensus         5        6
    8487                       monitor->plan->plan->plan->plan         9        8
    8634           plan->consensus->consensus->plan->consensus         9        9
    8639                plan->consensus->consensus->plan->plan         5       11
    8651          plan->consensus->coregulate->consensus->plan         8       12
    8661       plan->consensus->coregulate->discuss->consensus        16       10
    8667        plan->consensus->coregulate->emotion->cohesion        13        5
    8668       plan->consensus->coregulate->emotion->consensus         5        7
    8682          plan->consensus->coregulate->plan->consensus         9        8
    8685            plan->consensus->coregulate->plan->emotion         7        9
    8687               plan->consensus->coregulate->plan->plan        10       18
    8702             plan->consensus->discuss->consensus->plan        28        7
    8729        plan->consensus->discuss->synthesis->consensus        12       10
    8736         plan->consensus->emotion->cohesion->consensus        10        5
    8779          plan->consensus->monitor->discuss->consensus         5        5
    8806           plan->consensus->plan->consensus->consensus         6        5
    8807          plan->consensus->plan->consensus->coregulate        15       12
    8808             plan->consensus->plan->consensus->discuss        11       19
    8809             plan->consensus->plan->consensus->emotion         6        7
    8811                plan->consensus->plan->consensus->plan        18       32
    8821             plan->consensus->plan->discuss->consensus         9        6
    8826              plan->consensus->plan->emotion->cohesion        18        6
    8827             plan->consensus->plan->emotion->consensus        13       15
    8838               plan->consensus->plan->monitor->discuss        11        6
    8841                  plan->consensus->plan->monitor->plan         6       12
    8844                plan->consensus->plan->plan->consensus        20       40
    8846                  plan->consensus->plan->plan->discuss         7        9
    8847                  plan->consensus->plan->plan->emotion        13       12
    8848                  plan->consensus->plan->plan->monitor        12        6
    8849                     plan->consensus->plan->plan->plan        30       48
    8968                  plan->discuss->consensus->plan->plan        15        8
    9076         plan->emotion->cohesion->consensus->consensus         7        8
    9077        plan->emotion->cohesion->consensus->coregulate         6       11
    9078           plan->emotion->cohesion->consensus->discuss        20        5
    9081              plan->emotion->cohesion->consensus->plan        24       15
    9109                   plan->emotion->cohesion->plan->plan         5        5
    9123       plan->emotion->consensus->coregulate->consensus         5        5
    9125         plan->emotion->consensus->coregulate->discuss         7        5
    9151             plan->emotion->consensus->plan->consensus         9       11
    9155               plan->emotion->consensus->plan->monitor         5        5
    9156                  plan->emotion->consensus->plan->plan        19       11
    9329            plan->monitor->discuss->consensus->discuss         6        6
    9403                  plan->monitor->plan->plan->consensus         6        8
    9407                       plan->monitor->plan->plan->plan         6        7
    9450          plan->plan->consensus->coregulate->consensus         9       12
    9452            plan->plan->consensus->coregulate->discuss         9       15
    9453            plan->plan->consensus->coregulate->emotion         6       10
    9455               plan->plan->consensus->coregulate->plan         8       22
    9459             plan->plan->consensus->discuss->consensus        20        8
    9461               plan->plan->consensus->discuss->discuss         8       10
    9465              plan->plan->consensus->emotion->cohesion         5        9
    9481                plan->plan->consensus->plan->consensus        20       34
    9483                  plan->plan->consensus->plan->discuss        11        8
    9484                  plan->plan->consensus->plan->emotion        18       10
    9485                  plan->plan->consensus->plan->monitor        11       12
    9486                     plan->plan->consensus->plan->plan        28       45
    9518                  plan->plan->discuss->consensus->plan        10       11
    9547              plan->plan->emotion->cohesion->consensus        15       12
    9550                plan->plan->emotion->cohesion->emotion         6        9
    9555            plan->plan->emotion->consensus->coregulate        10        6
    9556               plan->plan->emotion->consensus->discuss         9        7
    9559                  plan->plan->emotion->consensus->plan        20       14
    9596                  plan->plan->monitor->consensus->plan         5        6
    9603               plan->plan->monitor->discuss->consensus         5        7
    9605                 plan->plan->monitor->discuss->discuss         6        6
    9621                       plan->plan->monitor->plan->plan         7        7
    9634               plan->plan->plan->consensus->coregulate         9       28
    9635                  plan->plan->plan->consensus->discuss        12       13
    9638                     plan->plan->plan->consensus->plan        30       52
    9646                  plan->plan->plan->discuss->consensus         5       10
    9653                   plan->plan->plan->emotion->cohesion         8       14
    9654                  plan->plan->plan->emotion->consensus        17       14
    9656                    plan->plan->plan->emotion->discuss         6        5
    9659                       plan->plan->plan->emotion->plan        10        7
    9664                    plan->plan->plan->monitor->discuss         6        8
    9666                       plan->plan->plan->monitor->plan         5        7
    9669                     plan->plan->plan->plan->consensus        18       56
    9672                       plan->plan->plan->plan->emotion        19       20
    9673                       plan->plan->plan->plan->monitor         6       13
    9674                          plan->plan->plan->plan->plan        31       76
    9881                synthesis->consensus->plan->plan->plan        11       13
         prop_High prop_Low effect_size p_value
    1      0.00291  0.00796      8.0416   0.078
    2      0.00574  0.01327      8.7996   0.078
    4      0.00039  0.00195      4.8295   0.078
    5      0.00322  0.00039      6.9598   0.078
    6      0.03954  0.02662      9.0420   0.078
    7      0.00527  0.00211      5.8073   0.078
    8      0.06202  0.03130     17.5856   0.078
    9      0.02170  0.01436      6.2292   0.078
    10     0.00763  0.01311      6.1644   0.078
    11     0.01651  0.02568      7.1207   0.078
    12     0.00377  0.01826     17.4290   0.078
    13     0.00975  0.00500      5.9905   0.078
    14     0.06690  0.03263     19.5140   0.078
    15     0.01674  0.02685      8.1667   0.078
    16     0.04096  0.03028      6.6683   0.078
    17     0.01486  0.00781      7.9528   0.078
    18     0.01368  0.01904      4.4841   0.078
    19     0.04143  0.02943      8.0069   0.078
    20     0.07452  0.10584      9.4545   0.078
    21     0.00314  0.00882      8.6363   0.078
    23     0.00063  0.00258      4.8804   0.078
    24     0.00314  0.00070      5.7172   0.078
    25     0.00597  0.00983      4.3103   0.156
    26     0.00126  0.00312      3.9696   0.156
    27     0.00943  0.01366      3.9349   0.156
    28     0.01839  0.02373      3.9280   0.156
    29     0.00157  0.00320      3.1950   0.234
    30     0.00094  0.00265      3.8905   0.234
    31     0.02665  0.03364      3.4874   0.234
    32     0.00542  0.00289      3.9005   0.234
    34     0.03970  0.03263      3.5334   0.312
    37     0.01116  0.00757      3.4857   0.468
    38     0.00119  0.00356      4.8584   0.573
    39     0.00179  0.00516      6.0820   0.573
    40     0.01101  0.00373      9.6649   0.573
    41     0.00282  0.00085      4.7058   0.573
    42     0.00478  0.00220      4.3890   0.573
    43     0.00452  0.00762      3.8339   0.573
    44     0.00333  0.00059      6.8467   0.573
    45     0.02483  0.00737     15.1413   0.573
    46     0.01194  0.00669      5.8464   0.573
    47     0.00785  0.00279      7.6696   0.573
    48     0.01723  0.01177      4.5123   0.573
    49     0.03259  0.04191      5.4926   0.573
    50     0.00290  0.00567      4.4158   0.573
    51     0.00051  0.00271      5.8092   0.573
    52     0.00171  0.00533      6.4205   0.573
    53     0.00102  0.00491      7.9799   0.573
    54     0.00222  0.00813      9.0247   0.573
    56     0.00546  0.00254      4.6657   0.573
    57     0.00503  0.00237      4.2615   0.573
    58     0.01092  0.00660      4.5864   0.573
    59     0.01689  0.00347     13.8164   0.573
    60     0.02577  0.01532      8.5051   0.573
    61     0.00051  0.00415      8.2461   0.573
    62     0.01229  0.00728      5.2235   0.573
    63     0.00247  0.00753      7.7654   0.573
    66     0.02005  0.01388      4.7537   0.573
    67     0.00947  0.00483      5.8063   0.573
    68     0.00640  0.00161      8.2739   0.573
    70     0.00230  0.00550      5.3615   0.573
    72     0.01425  0.00906      4.9647   0.573
    73     0.00520  0.00203      5.4152   0.573
    74     0.02184  0.03073      6.1872   0.573
    75     0.00435  0.00787      4.2884   0.573
    76     0.02406  0.04318      7.8949   0.573
    77     0.00051  0.00246      4.9489   0.573
    78     0.00171  0.00406      4.5501   0.573
    81     0.00283  0.00476      2.9294   0.857
    85     0.00299  0.00492      2.8304   1.000
    86     0.00873  0.00663      1.9449   1.000
    87     0.00110  0.00125     -0.7331   1.000
    88     0.02225  0.01842      2.0469   1.000
    89     0.04559  0.04746     -0.1267   1.000
    90     0.09716  0.09905     -0.3974   1.000
    91     0.00212  0.00164      0.1345   1.000
    92     0.00157  0.00094      1.1184   1.000
    93     0.00252  0.00304     -0.0175   1.000
    94     0.01431  0.01225      0.9741   1.000
    95     0.00676  0.00656     -1.0068   1.000
    96     0.01871  0.01819     -0.8159   1.000
    97     0.00134  0.00156     -0.5704   1.000
    98     0.01140  0.01467      2.5007   1.000
    99     0.01769  0.01506      1.5216   1.000
    100    0.00259  0.00429      2.3692   1.000
    101    0.00197  0.00164     -0.2820   1.000
    103    0.00763  0.00944      1.0470   1.000
    104    0.00385  0.00421     -0.5374   1.000
    105    0.01101  0.01116     -1.1329   1.000
    106    0.00055  0.00070     -0.4452   1.000
    107    0.00244  0.00382      1.8705   1.000
    108    0.00794  0.00991      1.4742   1.000
    109    0.00252  0.00398      2.0877   1.000
    110    0.00480  0.00539     -0.2194   1.000
    111    0.00094  0.00109     -0.7095   1.000
    112    0.01124  0.01296      0.6676   1.000
    113    0.00094  0.00086     -0.9300   1.000
    115    0.00715  0.00500      2.5533   1.000
    116    0.06682  0.07321      2.0477   1.000
    117    0.01722  0.01920      0.5824   1.000
    118    0.00063  0.00109      0.8379   1.000
    119    0.01258  0.01124      0.3638   1.000
    120    0.00141  0.00219      1.0851   1.000
    122    0.00188  0.00415      4.1150   1.000
    132    0.00154  0.00144     -1.0274   1.000
    154    0.00085  0.00068     -0.5014   1.000
    181    0.00375  0.00229      2.0491   1.000
    182    0.00572  0.00584     -1.1156   1.000
    183    0.00392  0.00186      3.8781   1.000
    184    0.00094  0.00110     -0.6527   1.000
    185    0.01442  0.01143      2.1343   1.000
    189    0.00060  0.00178      3.0819   1.000
    191    0.00128  0.00262      2.5373   1.000
    192    0.00128  0.00169     -0.0019   1.000
    194    0.00171  0.00220      0.1399   1.000
    198    0.00128  0.00102     -0.3168   1.000
    202    0.00068  0.00042      0.0440   1.000
    204    0.00256  0.00229     -0.6535   1.000
    205    0.00307  0.00152      2.9047   1.000
    207    0.00111  0.00076      0.1180   1.000
    208    0.00043  0.00051     -0.8578   1.000
    210    0.00085  0.00085     -1.2876   1.000
    215    0.00085  0.00144      0.8012   1.000
    219    0.00307  0.00262     -0.2751   1.000
    222    0.00239  0.00076      3.8362   1.000
    223    0.00068  0.00042      0.0502   1.000
    224    0.00367  0.00305      0.0734   1.000
    230    0.00051  0.00059     -0.9184   1.000
    231    0.00043  0.00068      0.0279   1.000
    233    0.00068  0.00042      0.0789   1.000
    240    0.00230  0.00161      0.6544   1.000
    241    0.00350  0.00339     -1.0647   1.000
    242    0.00213  0.00144      0.7244   1.000
    243    0.00128  0.00093      0.0827   1.000
    244    0.00700  0.00889      1.4267   1.000
    246    0.00128  0.00068      1.1992   1.000
    247    0.00162  0.00161     -1.2746   1.000
    248    0.00094  0.00203      2.2852   1.000
    249    0.01152  0.01405      1.5181   1.000
    250    0.00938  0.00720      1.7099   1.000
    251    0.00444  0.00347      0.5725   1.000
    252    0.01203  0.00982      1.3615   1.000
    253    0.00060  0.00068     -0.9658   1.000
    254    0.00188  0.00364      3.0477   1.000
    255    0.00478  0.00296      2.4484   1.000
    256    0.00094  0.00068     -0.1991   1.000
    257    0.00060  0.00042     -0.3480   1.000
    258    0.00614  0.00643     -0.8651   1.000
    260    0.00614  0.00440      1.5663   1.000
    261    0.00734  0.00440      3.6145   1.000
    263    0.00282  0.00144      2.6262   1.000
    264    0.00154  0.00135     -0.6972   1.000
    265    0.00111  0.00076      0.1947   1.000
    266    0.00162  0.00161     -1.3195   1.000
    269    0.00051  0.00102      1.0555   1.000
    270    0.00145  0.00195      0.1669   1.000
    271    0.00043  0.00051     -0.9087   1.000
    272    0.00341  0.00593      3.3952   1.000
    273    0.00077  0.00119      0.3976   1.000
    275    0.00256  0.00229     -0.6462   1.000
    278    0.00316  0.00152      3.1299   1.000
    279    0.03003  0.02828     -0.0039   1.000
    280    0.00247  0.00119      2.7814   1.000
    281    0.00572  0.00770      1.8499   1.000
    282    0.00734  0.00728     -1.2349   1.000
    286    0.00077  0.00042      0.4235   1.000
    292    0.00068  0.00051     -0.3571   1.000
    298    0.00137  0.00127     -0.9977   1.000
    303    0.00043  0.00042     -1.2760   1.000
    305    0.00085  0.00169      1.6377   1.000
    306    0.00119  0.00305      3.4920   1.000
    307    0.00137  0.00169     -0.2389   1.000
    308    0.00119  0.00076      0.4230   1.000
    319    0.00077  0.00068     -0.9163   1.000
    320    0.00734  0.00576      1.0982   1.000
    321    0.00137  0.00229      1.2232   1.000
    322    0.00230  0.00550      5.0541   1.000
    323    0.00137  0.00246      1.9630   1.000
    324    0.00043  0.00051     -0.9313   1.000
    327    0.00478  0.00373      0.6835   1.000
    328    0.00384  0.00288      0.7803   1.000
    330    0.00213  0.00152      0.3972   1.000
    331    0.00094  0.00110     -0.6239   1.000
    333    0.00162  0.00152     -1.0006   1.000
    337    0.00119  0.00135     -0.7789   1.000
    339    0.00256  0.00212     -0.1043   1.000
    342    0.00179  0.00135      0.0529   1.000
    345    0.00051  0.00042     -0.8667   1.000
    346    0.00546  0.00474     -0.0794   1.000
    348    0.00137  0.00102     -0.0031   1.000
    349    0.00307  0.00246      0.1689   1.000
    350    0.00162  0.00127     -0.1452   1.000
    351    0.00606  0.00838      2.2891   1.000
    354    0.00051  0.00068     -0.4991   1.000
    361    0.00051  0.00212      4.5901   1.000
    366    0.00060  0.00085     -0.1549   1.000
    367    0.00043  0.00068     -0.0657   1.000
    368    0.00102  0.00051      1.1096   1.000
    370    0.00111  0.00042      1.9075   1.000
    373    0.00461  0.00254      3.2246   1.000
    374    0.00230  0.00220     -1.1055   1.000
    377    0.00060  0.00059     -1.3084   1.000
    378    0.00145  0.00169     -0.5477   1.000
    380    0.00273  0.00542      3.7616   1.000
    381    0.00213  0.00169     -0.0740   1.000
    382    0.00077  0.00152      1.5727   1.000
    383    0.00273  0.00322     -0.1873   1.000
    385    0.00119  0.00144     -0.4767   1.000
    386    0.00137  0.00279      2.6634   1.000
    387    0.00452  0.00830      4.0617   1.000
    388    0.00282  0.00347      0.1471   1.000
    389    0.00043  0.00068      0.0549   1.000
    390    0.00060  0.00042     -0.3496   1.000
    391    0.00264  0.00508      3.7212   1.000
    392    0.00529  0.00516     -1.1147   1.000
    393    0.00597  0.00533     -0.2444   1.000
    394    0.00043  0.00076      0.4642   1.000
    395    0.00222  0.00093      3.0172   1.000
    396    0.00077  0.00085     -1.0254   1.000
    397    0.00043  0.00042     -1.2460   1.000
    398    0.00205  0.00135      0.8051   1.000
    404    0.00137  0.00169     -0.2246   1.000
    410    0.00068  0.00059     -0.8958   1.000
    414    0.00043  0.00051     -0.9125   1.000
    415    0.00043  0.00102      1.5748   1.000
    416    0.00964  0.01033     -0.4427   1.000
    418    0.00068  0.00195      3.0355   1.000
    420    0.00239  0.00076      3.7394   1.000
    424    0.00341  0.00550      2.5896   1.000
    425    0.00171  0.00296      2.0889   1.000
    426    0.00546  0.00381      1.7956   1.000
    427    0.00060  0.00203      3.7765   1.000
    428    0.00597  0.00389      2.4522   1.000
    432    0.00435  0.00229      3.4254   1.000
    433    0.00742  0.00601      0.8637   1.000
    434    0.00247  0.00135      1.9511   1.000
    435    0.00154  0.00203      0.2238   1.000
    436    0.01408  0.01312     -0.2401   1.000
    441    0.00043  0.00169      3.5843   1.000
    442    0.00068  0.00051     -0.4766   1.000
    443    0.00060  0.00068     -0.9990   1.000
    444    0.00085  0.00093     -1.0425   1.000
    448    0.00068  0.00076     -0.9763   1.000
    449    0.00290  0.00178      1.6783   1.000
    450    0.00162  0.00068      1.9792   1.000
    453    0.00179  0.00135      0.1048   1.000
    455    0.00299  0.00305     -1.1662   1.000
    456    0.00247  0.00279     -0.5207   1.000
    458    0.00077  0.00042      0.4503   1.000
    459    0.00077  0.00144      0.9831   1.000
    464    0.00043  0.00085      0.7854   1.000
    466    0.00128  0.00152     -0.4514   1.000
    467    0.00043  0.00042     -1.2686   1.000
    472    0.00324  0.00313     -1.0382   1.000
    474    0.00085  0.00085     -1.3448   1.000
    475    0.00179  0.00119      0.7168   1.000
    476    0.00077  0.00119      0.3947   1.000
    477    0.00367  0.00449      0.3081   1.000
    486    0.00137  0.00186      0.2541   1.000
    493    0.00043  0.00102      1.4937   1.000
    494    0.00171  0.00178     -1.1263   1.000
    495    0.00230  0.00152      0.9730   1.000
    497    0.00043  0.00085      0.7747   1.000
    498    0.00264  0.00440      2.3583   1.000
    502    0.00043  0.00076      0.4314   1.000
    504    0.00068  0.00093     -0.2241   1.000
    507    0.00060  0.00076     -0.5313   1.000
    509    0.00196  0.00135      0.5715   1.000
    510    0.00751  0.00457      3.4759   1.000
    511    0.00128  0.00237      1.9190   1.000
    512    0.00213  0.00271      0.2038   1.000
    515    0.00213  0.00423      3.5911   1.000
    516    0.00102  0.00195      1.7861   1.000
    517    0.00179  0.00186     -1.0905   1.000
    522    0.00085  0.00042      0.7918   1.000
    530    0.00282  0.00415      1.4080   1.000
    532    0.00043  0.00085      0.7397   1.000
    533    0.00205  0.00169     -0.3064   1.000
    534    0.00068  0.00068     -1.2942   1.000
    535    0.00486  0.00508     -0.9262   1.000
    547    0.00452  0.00203      4.5638   1.000
    550    0.00077  0.00068     -0.9624   1.000
    552    0.00102  0.00076     -0.2104   1.000
    554    0.00102  0.00085     -0.5764   1.000
    555    0.00529  0.00550     -0.9331   1.000
    556    0.01254  0.01558      1.9214   1.000
    557    0.01374  0.00991      3.3561   1.000
    558    0.00606  0.00508      0.4176   1.000
    559    0.00239  0.00499      3.8939   1.000
    560    0.02466  0.02997      2.4471   1.000
    561    0.00051  0.00085      0.3762   1.000
    564    0.00085  0.00110     -0.3363   1.000
    565    0.00111  0.00042      1.8197   1.000
    567    0.00196  0.00068      3.3148   1.000
    569    0.00051  0.00059     -0.9810   1.000
    570    0.00597  0.00398      2.2219   1.000
    571    0.00171  0.00212     -0.1676   1.000
    572    0.00222  0.00440      3.6386   1.000
    573    0.00119  0.00169      0.2940   1.000
    576    0.00154  0.00305      2.6675   1.000
    578    0.01374  0.00906      4.3423   1.000
    579    0.00094  0.00186      1.8923   1.000
    580    0.00256  0.00296     -0.3412   1.000
    581    0.00077  0.00119      0.3731   1.000
    582    0.00367  0.00313     -0.1659   1.000
    585    0.00077  0.00085     -1.0655   1.000
    586    0.00290  0.00373      0.5204   1.000
    587    0.00077  0.00152      1.5225   1.000
    588    0.00648  0.00635     -1.1034   1.000
    589    0.00188  0.00135      0.3050   1.000
    591    0.00384  0.00466      0.2260   1.000
    594    0.00196  0.00229     -0.4529   1.000
    595    0.00145  0.00135     -1.0179   1.000
    596    0.01399  0.01160      1.4647   1.000
    597    0.00597  0.00779      1.4223   1.000
    615    0.00077  0.00110      0.0706   1.000
    616    0.00188  0.00195     -1.1249   1.000
    617    0.00264  0.00220     -0.1635   1.000
    620    0.00495  0.00491     -1.2394   1.000
    637    0.00043  0.00085      0.7413   1.000
    638    0.00068  0.00076     -0.9943   1.000
    652    0.00085  0.00042      0.8328   1.000
    660    0.00084  0.00157      1.2371   1.000
    693    0.00056  0.00138      1.8881   1.000
    717    0.00046  0.00111      1.5029   1.000
    722    0.00056  0.00313      5.8596   1.000
    836    0.00102  0.00120     -0.6541   1.000
    841    0.00167  0.00212     -0.1394   1.000
    842    0.00093  0.00046      0.8358   1.000
    844    0.00111  0.00092     -0.5481   1.000
    847    0.00390  0.00111      5.3631   1.000
    848    0.00093  0.00055      0.3782   1.000
    849    0.00251  0.00120      2.2727   1.000
    850    0.00084  0.00046      0.4671   1.000
    855    0.00167  0.00055      2.9235   1.000
    867    0.00483  0.00341      1.4561   1.000
    869    0.00093  0.00083     -0.9499   1.000
    870    0.00260  0.00175      0.9086   1.000
    871    0.00065  0.00111      0.5253   1.000
    872    0.00455  0.00424     -0.7551   1.000
    890    0.00046  0.00046     -1.2508   1.000
    933    0.00074  0.00046      0.0628   1.000
    953    0.00102  0.00157      0.5275   1.000
    965    0.00084  0.00083     -1.2557   1.000
    1026   0.00084  0.00055      0.0035   1.000
    1030   0.00121  0.00111     -0.9854   1.000
    1056   0.00149  0.00074      1.5334   1.000
    1058   0.00065  0.00046     -0.2510   1.000
    1060   0.00102  0.00147      0.1856   1.000
    1110   0.00111  0.00083     -0.1955   1.000
    1114   0.00056  0.00111      1.0553   1.000
    1115   0.00111  0.00064      0.5677   1.000
    1117   0.00121  0.00083      0.0339   1.000
    1121   0.00223  0.00055      3.9527   1.000
    1125   0.00046  0.00074      0.0095   1.000
    1127   0.00056  0.00046     -0.8282   1.000
    1136   0.00074  0.00055     -0.3419   1.000
    1140   0.00334  0.00304     -0.6738   1.000
    1143   0.00121  0.00092     -0.3056   1.000
    1145   0.00186  0.00322      1.9415   1.000
    1156   0.00084  0.00046      0.4793   1.000
    1161   0.00065  0.00092     -0.2029   1.000
    1162   0.00065  0.00221      3.3680   1.000
    1163   0.00093  0.00120     -0.3078   1.000
    1166   0.00176  0.00304      1.9171   1.000
    1178   0.00557  0.00322      2.8231   1.000
    1179   0.00084  0.00111     -0.3106   1.000
    1180   0.00111  0.00295      3.6420   1.000
    1181   0.00084  0.00111     -0.3130   1.000
    1184   0.00130  0.00304      3.1624   1.000
    1185   0.00306  0.00166      2.2606   1.000
    1186   0.00260  0.00212     -0.1219   1.000
    1188   0.00139  0.00092      0.3503   1.000
    1189   0.00056  0.00064     -0.9258   1.000
    1191   0.00111  0.00092     -0.5292   1.000
    1195   0.00093  0.00092     -1.2492   1.000
    1197   0.00158  0.00092      0.9623   1.000
    1199   0.00121  0.00092     -0.2715   1.000
    1203   0.00344  0.00239      1.0034   1.000
    1205   0.00065  0.00064     -1.2584   1.000
    1206   0.00204  0.00166     -0.2367   1.000
    1207   0.00130  0.00046      2.1326   1.000
    1208   0.00362  0.00451      0.3984   1.000
    1215   0.00111  0.00184      0.9639   1.000
    1231   0.00390  0.00129      5.0459   1.000
    1232   0.00585  0.00092      8.2720   1.000
    1233   0.00149  0.00055      2.2587   1.000
    1234   0.00065  0.00101      0.2357   1.000
    1235   0.00957  0.00332      8.6564   1.000
    1240   0.00111  0.00138     -0.4098   1.000
    1243   0.00121  0.00083      0.1309   1.000
    1246   0.00474  0.00092      7.4625   1.000
    1247   0.00056  0.00074     -0.4223   1.000
    1248   0.00241  0.00147      1.3358   1.000
    1249   0.00149  0.00064      1.9255   1.000
    1252   0.00130  0.00129     -1.3104   1.000
    1253   0.00214  0.00111      1.7342   1.000
    1254   0.00306  0.00101      4.1587   1.000
    1272   0.00084  0.00239      3.6058   1.000
    1274   0.00371  0.00258      1.2057   1.000
    1282   0.00344  0.00138      3.7518   1.000
    1283   0.00065  0.00083     -0.5696   1.000
    1285   0.00093  0.00046      0.8393   1.000
    1287   0.00065  0.00092     -0.1831   1.000
    1290   0.00195  0.00092      1.9596   1.000
    1291   0.00158  0.00092      0.9196   1.000
    1294   0.00223  0.00184     -0.2381   1.000
    1307   0.00084  0.00055     -0.0832   1.000
    1323   0.00056  0.00055     -1.2998   1.000
    1345   0.00149  0.00147     -1.2738   1.000
    1351   0.00046  0.00120      1.7308   1.000
    1363   0.00065  0.00074     -0.8888   1.000
    1368   0.00130  0.00083      0.4301   1.000
    1375   0.00232  0.00064      4.0891   1.000
    1382   0.00074  0.00046      0.0746   1.000
    1383   0.00288  0.00184      1.0951   1.000
    1384   0.00594  0.00608     -1.1354   1.000
    1385   0.00594  0.00497      0.3144   1.000
    1386   0.00316  0.00184      1.8370   1.000
    1387   0.00121  0.00138     -0.7516   1.000
    1388   0.01003  0.01105     -0.2103   1.000
    1399   0.00279  0.00184      0.9340   1.000
    1400   0.00084  0.00055     -0.0049   1.000
    1401   0.00121  0.00203      1.1930   1.000
    1402   0.00056  0.00055     -1.2503   1.000
    1406   0.00622  0.00405      2.1990   1.000
    1407   0.00594  0.00378      2.5159   1.000
    1409   0.00167  0.00055      3.0732   1.000
    1410   0.00111  0.00074      0.2631   1.000
    1411   0.00046  0.00055     -0.9091   1.000
    1412   0.00130  0.00129     -1.3163   1.000
    1416   0.00074  0.00147      1.3824   1.000
    1418   0.00316  0.00221      0.9203   1.000
    1421   0.00167  0.00221      0.1202   1.000
    1424   0.00074  0.00092     -0.5699   1.000
    1425   0.00854  0.01299      3.7564   1.000
    1426   0.00093  0.00055      0.3382   1.000
    1427   0.00232  0.00295      0.1454   1.000
    1428   0.00576  0.00433      1.1380   1.000
    1429   0.00288  0.00313     -0.7589   1.000
    1430   0.01096  0.01722      5.2240   1.000
    1475   0.00046  0.00074      0.0190   1.000
    1511   0.00084  0.00064     -0.4234   1.000
    1526   0.00093  0.00129      0.0432   1.000
    1529   0.00046  0.00092      0.7907   1.000
    1531   0.00102  0.00304      4.4966   1.000
    1564   0.00065  0.00064     -1.2579   1.000
    1565   0.00121  0.00129     -1.0581   1.000
    1567   0.00046  0.00046     -1.2528   1.000
    1569   0.00288  0.00267     -0.8715   1.000
    1571   0.00046  0.00083      0.2872   1.000
    1578   0.00139  0.00157     -0.7965   1.000
    1584   0.00046  0.00083      0.4548   1.000
    1601   0.00121  0.00267      2.6086   1.000
    1609   0.00204  0.00184     -0.8177   1.000
    1612   0.00084  0.00046      0.4760   1.000
    1617   0.00046  0.00046     -1.2431   1.000
    1618   0.00074  0.00046      0.1206   1.000
    1621   0.00167  0.00147     -0.7168   1.000
    1651   0.00046  0.00055     -0.9246   1.000
    1675   0.00121  0.00055      1.4444   1.000
    1685   0.00056  0.00046     -0.8841   1.000
    1689   0.00065  0.00046     -0.3222   1.000
    1700   0.00093  0.00083     -0.9669   1.000
    1701   0.00111  0.00064      0.6950   1.000
    1702   0.00056  0.00083     -0.0570   1.000
    1704   0.00167  0.00184     -0.7839   1.000
    1716   0.00139  0.00046      2.3935   1.000
    1717   0.00074  0.00111      0.1160   1.000
    1726   0.00046  0.00074     -0.0035   1.000
    1730   0.00195  0.00239     -0.1985   1.000
    1733   0.00167  0.00101      0.9377   1.000
    1734   0.00056  0.00092      0.2666   1.000
    1735   0.00149  0.00286      2.2256   1.000
    1751   0.00074  0.00258      4.3019   1.000
    1760   0.00056  0.00212      4.0241   1.000
    1761   0.00065  0.00064     -1.2988   1.000
    1764   0.00046  0.00295      5.8762   1.000
    1796   0.00084  0.00101     -0.5949   1.000
    1797   0.00186  0.00064      3.1685   1.000
    1800   0.00195  0.00064      3.0167   1.000
    1834   0.00074  0.00055     -0.3940   1.000
    1838   0.00195  0.00120      0.9342   1.000
    1841   0.00102  0.00101     -1.3372   1.000
    1843   0.00269  0.00120      3.0178   1.000
    1844   0.00214  0.00120      1.5264   1.000
    1845   0.00102  0.00074     -0.1619   1.000
    1846   0.00297  0.00147      2.4859   1.000
    1850   0.00632  0.00074      9.4184   1.000
    1852   0.00334  0.00055      6.1704   1.000
    1856   0.00158  0.00083      1.3171   1.000
    1857   0.00149  0.00074      1.4996   1.000
    1858   0.00158  0.00055      2.6244   1.000
    1860   0.00065  0.00046     -0.3330   1.000
    1868   0.00102  0.00046      1.2397   1.000
    1875   0.00827  0.00414      5.2648   1.000
    1877   0.00130  0.00111     -0.6467   1.000
    1878   0.00427  0.00175      4.1818   1.000
    1879   0.00223  0.00074      3.3330   1.000
    1880   0.00882  0.00746      0.6547   1.000
    1894   0.00056  0.00074     -0.4502   1.000
    1896   0.00093  0.00129      0.0107   1.000
    1897   0.00056  0.00055     -1.3291   1.000
    1898   0.00056  0.00111      0.9991   1.000
    1901   0.00093  0.00083     -0.9434   1.000
    1915   0.00084  0.00101     -0.6053   1.000
    1920   0.00111  0.00120     -1.0527   1.000
    1931   0.00074  0.00083     -0.9766   1.000
    1938   0.00056  0.00064     -0.9305   1.000
    1939   0.00186  0.00120      0.7874   1.000
    1940   0.00334  0.00064      5.6914   1.000
    1941   0.00139  0.00083      0.7824   1.000
    1943   0.00474  0.00341      1.3749   1.000
    1954   0.00149  0.00239      1.3727   1.000
    1956   0.00074  0.00175      1.8014   1.000
    1957   0.00074  0.00055     -0.3971   1.000
    1960   0.00056  0.00120      1.3388   1.000
    1961   0.00093  0.00129     -0.0119   1.000
    1962   0.00084  0.00129      0.3728   1.000
    1978   0.00046  0.00120      1.7673   1.000
    1980   0.00121  0.00193      0.8913   1.000
    1988   0.00288  0.00258     -0.6675   1.000
    1989   0.00056  0.00083     -0.0983   1.000
    1991   0.00046  0.00074     -0.0282   1.000
    1996   0.00056  0.00074     -0.4945   1.000
    1997   0.00074  0.00111      0.1421   1.000
    2001   0.00269  0.00230     -0.3483   1.000
    2024   0.00065  0.00074     -0.9885   1.000
    2027   0.00046  0.00064     -0.3273   1.000
    2073   0.00046  0.00221      4.4707   1.000
    2074   0.00121  0.00322      4.1719   1.000
    2088   0.00167  0.00184     -0.8487   1.000
    2089   0.00214  0.00184     -0.5044   1.000
    2092   0.00371  0.00442      0.1136   1.000
    2121   0.00046  0.00046     -1.2860   1.000
    2136   0.00214  0.00147      0.4992   1.000
    2137   0.00288  0.00286     -1.2583   1.000
    2138   0.00566  0.00175      6.4962   1.000
    2139   0.00223  0.00083      3.0896   1.000
    2141   0.00734  0.00645      0.0300   1.000
    2144   0.00056  0.00111      0.9551   1.000
    2146   0.00046  0.00184      3.5641   1.000
    2147   0.00084  0.00083     -1.2997   1.000
    2149   0.00074  0.00101     -0.2220   1.000
    2153   0.00046  0.00074      0.0227   1.000
    2159   0.00149  0.00120     -0.3834   1.000
    2160   0.00195  0.00083      2.3644   1.000
    2162   0.00084  0.00055     -0.0027   1.000
    2174   0.00158  0.00120     -0.1136   1.000
    2177   0.00121  0.00055      1.3429   1.000
    2179   0.00204  0.00138      0.5918   1.000
    2190   0.00074  0.00055     -0.3171   1.000
    2194   0.00121  0.00092     -0.2339   1.000
    2198   0.00056  0.00083     -0.1178   1.000
    2200   0.00204  0.00184     -0.7718   1.000
    2201   0.00167  0.00111      0.4659   1.000
    2203   0.00204  0.00101      1.9794   1.000
    2205   0.00065  0.00055     -0.8986   1.000
    2207   0.00381  0.00083      6.4926   1.000
    2208   0.00065  0.00064     -1.2221   1.000
    2209   0.00186  0.00074      2.5723   1.000
    2210   0.00130  0.00046      2.1344   1.000
    2213   0.00102  0.00129     -0.3542   1.000
    2215   0.00121  0.00046      1.7401   1.000
    2229   0.00436  0.00396     -0.4963   1.000
    2231   0.00065  0.00101      0.2403   1.000
    2232   0.00232  0.00175      0.2361   1.000
    2233   0.00130  0.00083      0.4976   1.000
    2234   0.00474  0.00516     -0.5996   1.000
    2283   0.00121  0.00055      1.3776   1.000
    2287   0.00251  0.00092      3.4788   1.000
    2314   0.00130  0.00046      2.1974   1.000
    2321   0.00167  0.00064      2.3390   1.000
    2324   0.00046  0.00064     -0.4412   1.000
    2329   0.00046  0.00055     -0.9297   1.000
    2332   0.00139  0.00193      0.3514   1.000
    2346   0.00065  0.00046     -0.2824   1.000
    2399   0.00074  0.00064     -0.9094   1.000
    2403   0.00074  0.00129      0.8351   1.000
    2413   0.00093  0.00046      0.8646   1.000
    2427   0.00084  0.00092     -1.0136   1.000
    2432   0.00102  0.00184      1.3122   1.000
    2452   0.00056  0.00046     -0.8433   1.000
    2501   0.00111  0.00147     -0.1979   1.000
    2506   0.00065  0.00212      3.6199   1.000
    2549   0.00102  0.00046      1.1806   1.000
    2556   0.00074  0.00055     -0.3614   1.000
    2557   0.00121  0.00074      0.5399   1.000
    2558   0.00195  0.00092      2.0945   1.000
    2561   0.00251  0.00212     -0.3092   1.000
    2566   0.00046  0.00074     -0.0128   1.000
    2572   0.00121  0.00111     -0.9250   1.000
    2578   0.00046  0.00083      0.4389   1.000
    2579   0.00084  0.00111     -0.2734   1.000
    2594   0.00130  0.00184      0.3325   1.000
    2600   0.00065  0.00083     -0.5196   1.000
    2612   0.00074  0.00055     -0.3749   1.000
    2647   0.00046  0.00101      1.0872   1.000
    2651   0.00111  0.00184      0.7935   1.000
    2660   0.00065  0.00083     -0.5167   1.000
    2673   0.00176  0.00138     -0.1458   1.000
    2676   0.00084  0.00055     -0.0755   1.000
    2678   0.00158  0.00212      0.2265   1.000
    2713   0.00139  0.00101      0.0117   1.000
    2745   0.00056  0.00074     -0.4429   1.000
    2746   0.00121  0.00101     -0.5939   1.000
    2747   0.00065  0.00083     -0.5071   1.000
    2750   0.00167  0.00230      0.4120   1.000
    2754   0.00158  0.00313      2.6883   1.000
    2756   0.00325  0.00424      0.6996   1.000
    2757   0.00279  0.00212      0.2846   1.000
    2758   0.00111  0.00129     -0.7152   1.000
    2759   0.00334  0.00378     -0.4598   1.000
    2763   0.00520  0.00193      5.5613   1.000
    2764   0.00074  0.00101     -0.2224   1.000
    2765   0.00306  0.00221      0.8186   1.000
    2766   0.00232  0.00101      2.5881   1.000
    2769   0.00139  0.00203      0.6167   1.000
    2771   0.00167  0.00193     -0.5453   1.000
    2772   0.00176  0.00129      0.1161   1.000
    2774   0.00074  0.00055     -0.3413   1.000
    2775   0.00046  0.00074      0.0094   1.000
    2779   0.00046  0.00064     -0.3423   1.000
    2781   0.00074  0.00212      3.0248   1.000
    2784   0.00065  0.00101      0.1926   1.000
    2787   0.00056  0.00074     -0.5405   1.000
    2788   0.00585  0.00866      2.2943   1.000
    2789   0.00065  0.00055     -0.8771   1.000
    2790   0.00176  0.00230      0.1323   1.000
    2791   0.00483  0.00332      1.6623   1.000
    2792   0.00232  0.00267     -0.4879   1.000
    2793   0.00901  0.01179      1.9468   1.000
    2839   0.00074  0.00101     -0.2544   1.000
    2843   0.00279  0.00184      1.0514   1.000
    2850   0.00056  0.00046     -0.8782   1.000
    2854   0.00111  0.00083     -0.1306   1.000
    2860   0.00046  0.00064     -0.3625   1.000
    2862   0.00056  0.00083     -0.0781   1.000
    2879   0.00065  0.00064     -1.2864   1.000
    2886   0.00706  0.00424      3.4986   1.000
    2887   0.00074  0.00138      1.1052   1.000
    2888   0.00093  0.00055      0.3502   1.000
    2889   0.00204  0.00120      1.2854   1.000
    2891   0.00186  0.00129      0.3547   1.000
    2894   0.00149  0.00074      1.5025   1.000
    2895   0.00260  0.00203      0.0981   1.000
    2896   0.00344  0.00166      3.0041   1.000
    2898   0.00065  0.00064     -1.2724   1.000
    2899   0.00436  0.00332      0.8950   1.000
    2918   0.00084  0.00101     -0.6002   1.000
    2919   0.00074  0.00092     -0.5212   1.000
    2933   0.00130  0.00074      0.8412   1.000
    2938   0.00130  0.00138     -1.0663   1.000
    2950   0.00065  0.00046     -0.3017   1.000
    2951   0.00065  0.00064     -1.3199   1.000
    2954   0.00084  0.00184      2.1293   1.000
    2964   0.00204  0.00111      1.5442   1.000
    2965   0.00046  0.00074     -0.0422   1.000
    2966   0.00121  0.00184      0.6655   1.000
    2967   0.00121  0.00046      1.8005   1.000
    2970   0.00065  0.00083     -0.4876   1.000
    2971   0.00046  0.00064     -0.4125   1.000
    2972   0.00056  0.00046     -0.8407   1.000
    2984   0.00065  0.00129      1.1781   1.000
    2987   0.00074  0.00055     -0.4583   1.000
    2989   0.00176  0.00175     -1.2908   1.000
    2997   0.00102  0.00083     -0.5125   1.000
    3005   0.00167  0.00276      1.5434   1.000
    3006   0.00353  0.00691      4.4945   1.000
    3007   0.00436  0.00368     -0.0207   1.000
    3008   0.00149  0.00221      0.8435   1.000
    3009   0.00074  0.00249      3.8972   1.000
    3010   0.00919  0.01234      2.5250   1.000
    3019   0.00046  0.00055     -0.9633   1.000
    3020   0.00167  0.00193     -0.5459   1.000
    3022   0.00065  0.00138      1.6532   1.000
    3026   0.00065  0.00074     -0.9878   1.000
    3027   0.00381  0.00304      0.2687   1.000
    3028   0.00520  0.00341      2.1273   1.000
    3029   0.00056  0.00064     -0.9138   1.000
    3030   0.00204  0.00092      2.1110   1.000
    3031   0.00102  0.00175      1.1409   1.000
    3033   0.00130  0.00138     -1.0944   1.000
    3036   0.00130  0.00157     -0.4932   1.000
    3038   0.00186  0.00221     -0.3952   1.000
    3039   0.00065  0.00064     -1.2696   1.000
    3041   0.00139  0.00203      0.6287   1.000
    3044   0.00065  0.00064     -1.3454   1.000
    3045   0.00724  0.01188      4.5431   1.000
    3047   0.00084  0.00378      6.4865   1.000
    3048   0.00464  0.00497     -0.7470   1.000
    3049   0.00186  0.00286      1.0987   1.000
    3050   0.00771  0.01796      5.9154   1.000
    3069   0.00056  0.00055     -1.2522   1.000
    3072   0.00056  0.00157      2.4542   1.000
    3125   0.00093  0.00074     -0.5147   1.000
    3144   0.00102  0.00120     -0.6037   1.000
    3145   0.00046  0.00055     -0.9025   1.000
    3148   0.00204  0.00212     -1.1214   1.000
    3256   0.00051  0.00070     -0.3918   1.000
    3566   0.00071  0.00050     -0.3523   1.000
    3601   0.00141  0.00050      2.2200   1.000
    3666   0.00051  0.00110      1.0696   1.000
    3667   0.00101  0.00050      0.8424   1.000
    3670   0.00162  0.00110      0.2952   1.000
    3679   0.00081  0.00120      0.0258   1.000
    3693   0.00152  0.00140     -0.9784   1.000
    3695   0.00101  0.00070     -0.1412   1.000
    3697   0.00152  0.00100      0.3727   1.000
    4001   0.00061  0.00060     -1.2655   1.000
    4241   0.00131  0.00150     -0.7392   1.000
    4263   0.00091  0.00120     -0.3717   1.000
    4268   0.00051  0.00100      0.8605   1.000
    4331   0.00051  0.00070     -0.3614   1.000
    4335   0.00061  0.00150      2.0344   1.000
    4368   0.00081  0.00070     -0.9255   1.000
    4372   0.00222  0.00140      0.9255   1.000
    4380   0.00061  0.00100      0.3376   1.000
    4386   0.00051  0.00050     -1.2588   1.000
    4402   0.00091  0.00120     -0.2724   1.000
    4408   0.00141  0.00080      0.8223   1.000
    4419   0.00111  0.00110     -1.2728   1.000
    4487   0.00141  0.00090      0.4470   1.000
    4511   0.00111  0.00130     -0.6822   1.000
    4516   0.00101  0.00161      0.5733   1.000
    4580   0.00071  0.00050     -0.3314   1.000
    4603   0.00303  0.00090      4.2654   1.000
    4608   0.00303  0.00161      2.2619   1.000
    4686   0.00121  0.00070      0.4430   1.000
    4731   0.00051  0.00050     -1.2651   1.000
    4744   0.00131  0.00181      0.1887   1.000
    4768   0.00101  0.00090     -0.9869   1.000
    4826   0.00061  0.00100      0.3496   1.000
    4945   0.00051  0.00060     -0.8768   1.000
    5040   0.00071  0.00050     -0.3027   1.000
    5044   0.00091  0.00060     -0.0441   1.000
    5049   0.00152  0.00181     -0.4815   1.000
    5050   0.00141  0.00080      0.8416   1.000
    5051   0.00051  0.00060     -0.9057   1.000
    5052   0.00182  0.00120      0.4143   1.000
    5056   0.00182  0.00110      0.8655   1.000
    5058   0.00152  0.00110      0.0732   1.000
    5059   0.00101  0.00050      0.8504   1.000
    5062   0.00071  0.00080     -0.9009   1.000
    5064   0.00081  0.00050      0.0833   1.000
    5065   0.00111  0.00050      1.0898   1.000
    5077   0.00263  0.00361      0.5709   1.000
    5079   0.00061  0.00130      1.3748   1.000
    5080   0.00212  0.00090      2.2750   1.000
    5081   0.00081  0.00090     -0.9827   1.000
    5082   0.00343  0.00431      0.3007   1.000
    5114   0.00101  0.00070     -0.1167   1.000
    5143   0.00343  0.00211      1.5737   1.000
    5148   0.00081  0.00060     -0.3671   1.000
    5150   0.00101  0.00070     -0.1278   1.000
    5151   0.00182  0.00050      3.3184   1.000
    5154   0.00131  0.00150     -0.7332   1.000
    5226   0.00071  0.00090     -0.5516   1.000
    5235   0.00081  0.00140      0.7422   1.000
    5236   0.00141  0.00311      2.9043   1.000
    5237   0.00162  0.00171     -1.1353   1.000
    5238   0.00071  0.00080     -0.9449   1.000
    5240   0.00364  0.00472      0.5622   1.000
    5249   0.00081  0.00050      0.0644   1.000
    5256   0.00162  0.00110      0.3011   1.000
    5257   0.00192  0.00161     -0.4300   1.000
    5260   0.00081  0.00070     -0.8775   1.000
    5264   0.00071  0.00070     -1.2478   1.000
    5266   0.00081  0.00070     -0.9112   1.000
    5268   0.00071  0.00080     -0.9211   1.000
    5272   0.00374  0.00421     -0.4836   1.000
    5275   0.00212  0.00201     -1.0383   1.000
    5276   0.00101  0.00110     -1.0685   1.000
    5277   0.00253  0.00732      6.8640   1.000
    5558   0.00091  0.00110     -0.6085   1.000
    5563   0.00091  0.00110     -0.5599   1.000
    5592   0.00061  0.00060     -1.3125   1.000
    5671   0.00081  0.00130      0.4870   1.000
    5910   0.00061  0.00080     -0.5168   1.000
    6009   0.00061  0.00090     -0.0917   1.000
    6244   0.00091  0.00050      0.4695   1.000
    6269   0.00051  0.00050     -1.2772   1.000
    6288   0.00081  0.00090     -0.9675   1.000
    6332   0.00101  0.00050      0.9283   1.000
    6388   0.00202  0.00130      0.7657   1.000
    6389   0.00172  0.00120      0.3114   1.000
    6392   0.00263  0.00120      2.4148   1.000
    6405   0.00192  0.00060      3.0858   1.000
    6420   0.00242  0.00241     -1.2597   1.000
    6423   0.00202  0.00070      3.1463   1.000
    6424   0.00071  0.00110      0.2231   1.000
    6425   0.00303  0.00301     -1.3254   1.000
    6625   0.00172  0.00110      0.6289   1.000
    6630   0.00162  0.00181     -0.8044   1.000
    6739   0.00081  0.00070     -0.9392   1.000
    6759   0.00081  0.00050     -0.0685   1.000
    6762   0.00091  0.00090     -1.2845   1.000
    6810   0.00081  0.00060     -0.3534   1.000
    6813   0.00091  0.00100     -1.0233   1.000
    6964   0.00051  0.00110      1.2248   1.000
    7007   0.00071  0.00070     -1.2713   1.000
    7024   0.00111  0.00100     -0.8698   1.000
    7028   0.00162  0.00181     -0.7591   1.000
    7132   0.00081  0.00050      0.0279   1.000
    7137   0.00121  0.00090     -0.2937   1.000
    7143   0.00202  0.00060      3.3664   1.000
    7145   0.00141  0.00050      2.2562   1.000
    7160   0.00222  0.00201     -0.8145   1.000
    7163   0.00121  0.00120     -1.2755   1.000
    7165   0.00212  0.00251     -0.3750   1.000
    7227   0.00081  0.00090     -0.9884   1.000
    7304   0.00051  0.00060     -0.9182   1.000
    7387   0.00091  0.00050      0.4625   1.000
    7399   0.00111  0.00060      0.7413   1.000
    7470   0.00091  0.00110     -0.6470   1.000
    7471   0.00081  0.00050      0.0928   1.000
    7474   0.00162  0.00140     -0.6972   1.000
    7485   0.00061  0.00070     -0.9512   1.000
    7486   0.00101  0.00060      0.4320   1.000
    7499   0.00131  0.00120     -1.0017   1.000
    7500   0.00061  0.00050     -0.8989   1.000
    7503   0.00162  0.00251      1.0302   1.000
    7605   0.00081  0.00080     -1.2931   1.000
    7714   0.00051  0.00060     -0.8701   1.000
    8186   0.00061  0.00050     -0.8532   1.000
    8191   0.00071  0.00090     -0.5040   1.000
    8221   0.00051  0.00050     -1.2858   1.000
    8470   0.00081  0.00050      0.0526   1.000
    8483   0.00051  0.00060     -0.9111   1.000
    8487   0.00091  0.00080     -0.9185   1.000
    8634   0.00091  0.00090     -1.3095   1.000
    8639   0.00051  0.00110      1.1696   1.000
    8651   0.00081  0.00120      0.0945   1.000
    8661   0.00162  0.00100      0.6853   1.000
    8667   0.00131  0.00050      1.7960   1.000
    8668   0.00051  0.00070     -0.3232   1.000
    8682   0.00091  0.00080     -0.9757   1.000
    8685   0.00071  0.00090     -0.5243   1.000
    8687   0.00101  0.00181      1.1274   1.000
    8702   0.00283  0.00070      4.5029   1.000
    8729   0.00121  0.00100     -0.5606   1.000
    8736   0.00101  0.00050      0.7909   1.000
    8779   0.00051  0.00050     -1.2429   1.000
    8806   0.00061  0.00050     -0.8760   1.000
    8807   0.00152  0.00120     -0.3146   1.000
    8808   0.00111  0.00191      1.0999   1.000
    8809   0.00061  0.00070     -0.9434   1.000
    8811   0.00182  0.00321      1.6978   1.000
    8821   0.00091  0.00060     -0.1343   1.000
    8826   0.00182  0.00060      2.8702   1.000
    8827   0.00131  0.00150     -0.7241   1.000
    8838   0.00111  0.00060      0.7473   1.000
    8841   0.00061  0.00120      1.0002   1.000
    8844   0.00202  0.00401      3.0064   1.000
    8846   0.00071  0.00090     -0.5493   1.000
    8847   0.00131  0.00120     -1.0121   1.000
    8848   0.00121  0.00060      1.0913   1.000
    8849   0.00303  0.00482      1.9645   1.000
    8968   0.00152  0.00080      1.1874   1.000
    9076   0.00071  0.00080     -0.9831   1.000
    9077   0.00061  0.00110      0.6479   1.000
    9078   0.00202  0.00050      3.6912   1.000
    9081   0.00242  0.00150      1.1190   1.000
    9109   0.00051  0.00050     -1.2750   1.000
    9123   0.00051  0.00050     -1.1718   1.000
    9125   0.00071  0.00050     -0.3409   1.000
    9151   0.00091  0.00110     -0.5372   1.000
    9155   0.00051  0.00050     -1.2683   1.000
    9156   0.00192  0.00110      1.2484   1.000
    9329   0.00061  0.00060     -1.3227   1.000
    9403   0.00061  0.00080     -0.4631   1.000
    9407   0.00061  0.00070     -0.9426   1.000
    9450   0.00091  0.00120     -0.2768   1.000
    9452   0.00091  0.00150      0.6983   1.000
    9453   0.00061  0.00100      0.3269   1.000
    9455   0.00081  0.00221      2.6726   1.000
    9459   0.00202  0.00080      2.5858   1.000
    9461   0.00081  0.00100     -0.5583   1.000
    9465   0.00051  0.00090      0.4812   1.000
    9481   0.00202  0.00341      1.7312   1.000
    9483   0.00111  0.00080     -0.2671   1.000
    9484   0.00182  0.00100      1.3449   1.000
    9485   0.00111  0.00120     -1.0042   1.000
    9486   0.00283  0.00451      1.8925   1.000
    9518   0.00101  0.00110     -1.0233   1.000
    9547   0.00152  0.00120     -0.3326   1.000
    9550   0.00061  0.00090     -0.0737   1.000
    9555   0.00101  0.00060      0.3829   1.000
    9556   0.00091  0.00070     -0.4391   1.000
    9559   0.00202  0.00140      0.5432   1.000
    9596   0.00051  0.00060     -0.8896   1.000
    9603   0.00051  0.00070     -0.3890   1.000
    9605   0.00061  0.00060     -1.2644   1.000
    9621   0.00071  0.00070     -1.2425   1.000
    9634   0.00091  0.00281      3.9591   1.000
    9635   0.00121  0.00130     -0.9953   1.000
    9638   0.00303  0.00522      2.5471   1.000
    9646   0.00051  0.00100      0.8722   1.000
    9653   0.00081  0.00140      0.7664   1.000
    9654   0.00172  0.00140     -0.3804   1.000
    9656   0.00061  0.00050     -0.8480   1.000
    9659   0.00101  0.00070     -0.1335   1.000
    9664   0.00061  0.00080     -0.4282   1.000
    9666   0.00051  0.00070     -0.3835   1.000
    9669   0.00182  0.00562      6.2063   1.000
    9672   0.00192  0.00201     -1.1493   1.000
    9673   0.00061  0.00130      1.3581   1.000
    9674   0.00313  0.00762      3.3753   1.000
    9881   0.00111  0.00130     -0.6731   1.000

``` r

plot(seq_comp)
```

![Most differentially frequent patterns between
groups](tna-group-analysis_files/figure-html/fig-compare-sequences-1.png)

Most differentially frequent patterns between groups

[`compare()`](https://sonsoles.me/tna/reference/compare.md) looks at
pairwise transition probabilities (e.g., “how likely is Adapt -\>
Plan?”).
[`compare_sequences()`](https://sonsoles.me/tna/reference/compare_sequences.md)
looks at multi-step subsequence patterns (e.g., “how often does Plan -\>
Monitor -\> Adapt appear?”). Subsequences capture higher-order dynamics
that pairwise transitions miss.

| Argument   | Description                    | Default        |
|------------|--------------------------------|----------------|
| `sub`      | Subsequence lengths to compare | `2:5`          |
| `min_freq` | Minimum frequency to test      | `5`            |
| `adjust`   | Multiple comparison correction | `"bonferroni"` |

### Sequence Plots by Group

Sequence plots provide a visual overview of the raw sequences, split by
group. The index plot shows each individual sequence as a horizontal
bar, while the distribution plot shows the proportion of each state at
each sequence position.

``` r

# Each row is one sequence, colored by state; faceted by Achiever group
plot_sequences(prepared_data, group = "Achiever")
```

![Sequence index plot by achievement
group](tna-group-analysis_files/figure-html/fig-seq-group-index-1.png)

Sequence index plot by achievement group

``` r

# Proportion of each state at each position, by group
plot_sequences(prepared_data, group = "Achiever", type = "distribution")
```

![State distribution by achievement
group](tna-group-analysis_files/figure-html/fig-seq-group-dist-1.png)

State distribution by achievement group

## Summary of Statistical Testing

Descriptive comparison of transition networks — visual inspection,
difference matrices, centrality rankings — is a necessary starting point
but is insufficient for drawing conclusions. Without inferential
procedures, there is no basis for distinguishing genuine structural
properties from sampling artifacts, or genuine group differences from
stochastic variation. This tutorial demonstrated two complementary
confirmatory procedures that address distinct inferential targets:

| Method | Inferential Target | What It Establishes | Key Output |
|----|----|----|----|
| **Permutation test** | Between-group differences | Whether observed differences in transition probabilities and centralities exceed what would be expected under random group assignment | p-values, effect sizes for each edge and centrality measure |
| **Bootstrap** | Within-group edge stability | Whether individual transitions within each group model are replicable properties of the data or sample-contingent artifacts | Confidence intervals, significance flags for each edge |

Neither procedure subsumes the other. A permutation-significant
difference between groups can involve edges that are individually
imprecise within each group; conversely, a bootstrap-stable edge within
one group may not differ significantly from the corresponding edge in
another group.

**Recommended workflow:**

1.  Build group models with
    [`group_tna()`](https://sonsoles.me/tna/reference/group_model.md)
    and inspect them visually.
2.  Use [`compare()`](https://sonsoles.me/tna/reference/compare.md) to
    quantify the direction and magnitude of differences.
3.  Run
    [`permutation_test()`](https://sonsoles.me/tna/reference/permutation_test.md)
    to determine which differences are statistically significant,
    obtaining both p-values and effect sizes.
4.  Run [`bootstrap()`](https://sonsoles.me/tna/reference/bootstrap.md)
    on each group model to identify which edges constitute replicable
    features of each group’s transition structure.
5.  Report and interpret only edges and differences that survive the
    relevant inferential test. Edges that failed the bootstrap should
    not be interpreted substantively; group differences that failed the
    permutation test should not be reported as findings.

## How to cite this article

Saqr, M., & López-Pernas, S. (2026). *Group analysis of transition
networks with the tna R package: Permutation tests and bootstrapping*.
tna. <https://doi.org/10.5281/zenodo.24581497> ·
[HTML](https://pak.dynasite.org/tna/articles/tna-group-analysis.html) ·
[PDF](https://pak.dynasite.org/tna/pdf/tna-group-analysis.pdf)

## Additional Resources

- [Dynalytics](https://dynasite.org/) — a framework for the rigorous
  analytics of dynamical systems: the packages, tutorials, papers, and
  book chapters behind it.
- [Package sites and articles](https://pak.dynasite.org/) —
  documentation of the R packages of the Dynalytics framework, with
  their articles and tutorials.
- [Nestimate](https://pak.dynasite.org/Nestimate/) — dynamic,
  probabilistic, and higher-order network analysis in R
  ([CRAN](https://cran.r-project.org/package=Nestimate)).

If you prefer a visual interface to writing code, use **CarmNote TNA**.
It runs transition network analysis in a single HTML file that opens in
your browser: no installation, no internet connection needed, and your
data never leave your computer. It covers network estimation, bootstrap
and permutation validation, group comparison, clustering, pattern and
process mining, and higher-order Markov models.

[Get CarmNote TNA](https://carmstore.lacarm.com/#/note/tna) ·
[Website](https://lacarm.com/CarmNote/tna/) ·
[Documentation](https://lacarm.com/CarmNote/tna/docs/) · [All
CarmNotes](https://dynasite.org/carmnotes)

Prefer jamovi? [JTNA](https://sonsoles.me/extra/JTNA.html) brings TNA to
jamovi as a point-and-click module, with its own tutorial.

## References

- Bakeman, R., & Gottman, J. M. (1997). *Observing interaction: An
  introduction to sequential analysis* (2nd ed.). Cambridge University
  Press. <https://doi.org/10.1017/CBO9780511527685>
- Davison, A. C., & Hinkley, D. V. (1997). *Bootstrap methods and their
  application*. Cambridge University Press.
  <https://doi.org/10.1017/CBO9780511802843>
- Efron, B. (1979). Bootstrap methods: Another look at the jackknife.
  *The Annals of Statistics*, *7*(1), 1–26.
  <https://doi.org/10.1214/aos/1176344552>
- Efron, B., & Tibshirani, R. (1986). Bootstrap methods for standard
  errors, confidence intervals, and other measures of statistical
  accuracy. *Statistical Science*, *1*(1), 54–75.
  <https://doi.org/10.1214/ss/1177013815>
- Efron, B., & Tibshirani, R. J. (1994). *An introduction to the
  bootstrap*. Chapman & Hall/CRC.
  <https://doi.org/10.1201/9780429246593>
- Helske, J., Helske, S., Saqr, M., López-Pernas, S., & Murphy, K.
  (2024). A modern approach to transition analysis and process mining
  with Markov models in education. In M. Saqr & S. López-Pernas (Eds.),
  *Learning analytics methods and tutorials* (pp. 381–427). Springer.
  <https://doi.org/10.1007/978-3-031-54464-4_12>
- Lambiotte, R., Rosvall, M., & Scholtes, I. (2019). From networks to
  optimal higher-order models of complex systems. *Nature Physics*,
  *15*(4), 313–320. <https://doi.org/10.1038/s41567-019-0459-y>
- López-Pernas, S., Tikka, S., & Saqr, M. (2025). Mining Patterns and
  Clusters with Transition Network Analysis: A Heterogeneity Approach.
  In M. Saqr & S. López-Pernas (Eds.), *Advanced Learning Analytics
  Methods: AI, Precision and Complexity*. Springer.
  <https://lamethods.org/book2/chapters/ch17-tna-clusters/ch17-tna-clusters.html>
- Molenaar, I., & Järvelä, S. (2014). Sequential and temporal
  characteristics of self and socially regulated learning.
  *Metacognition and Learning*, *9*(2), 75–85.
  <https://doi.org/10.1007/s11409-014-9114-2>
- Peeters, W., Saqr, M., & Viberg, O. (2020). Applying learning
  analytics to map students’ self-regulated learning tactics in an
  academic writing course. In *Proceedings of the 28th International
  Conference on Computers in Education (ICCE 2020)* (pp. 245–254).
  Asia-Pacific Society for Computers in Education.
  <https://library.apsce.net/index.php/ICCE/article/view/3926>
- Reimann, P. (2009). Time is precious: Variable- and event-centred
  approaches to process analysis in CSCL research. *International
  Journal of Computer-Supported Collaborative Learning*, *4*(3),
  239–257. <https://doi.org/10.1007/s11412-009-9070-z>
- Rosvall, M., Esquivel, A. V., Lancichinetti, A., West, J. D., &
  Lambiotte, R. (2014). Memory in network flows and its effects on
  spreading dynamics and community detection. *Nature Communications*,
  *5*, 4630. <https://doi.org/10.1038/ncomms5630>
- Saqr, M., & López-Pernas, S. (2023). The temporal dynamics of online
  problem-based learning: Why and when sequence matters. *International
  Journal of Computer-Supported Collaborative Learning*, *18*(1), 11–37.
  <https://doi.org/10.1007/s11412-023-09385-1>
- Saqr, M., López-Pernas, S., & Misiejuk, K. (2026). *Dynalytics: The
  birth of a framework for rigorous analytics of dynamical systems*
  \[Preprint\]. SSRN. <https://doi.org/10.2139/ssrn.6832584>
- Saqr, M., López-Pernas, S., Törmänen, T., Kaliisa, R., Misiejuk, K., &
  Tikka, S. (2025). Transition network analysis: A novel framework for
  modeling, visualizing, and identifying the temporal patterns of
  learners and learning processes. In *Proceedings of the 15th
  International Learning Analytics and Knowledge Conference (LAK ’25)*
  (pp. 351–361). ACM. <https://doi.org/10.1145/3706468.3706513>
- Saqr, M., Nouri, J., & Fors, U. (2019). Time to focus on the temporal
  dimension of learning: A learning analytics study of the temporal
  patterns of students’ interactions and self-regulation. *International
  Journal of Technology Enhanced Learning*, *11*(4), 398–412.
  <https://doi.org/10.1504/IJTEL.2019.102549>
- Scholtes, I. (2017). When is a network a network? Multi-order
  graphical model selection in pathways and temporal networks. In
  *Proceedings of the 23rd ACM SIGKDD International Conference on
  Knowledge Discovery and Data Mining* (pp. 1037–1046). ACM.
  <https://doi.org/10.1145/3097983.3098145>
- Tikka, S., López-Pernas, S., & Saqr, M. (2025). tna: An R package for
  transition network analysis. *Applied Psychological Measurement*,
  *49*(6), 326–328. <https://doi.org/10.1177/01466216251348840>
- van Borkulo, C. D., van Bork, R., Boschloo, L., Kossakowski, J. J.,
  Tio, P., Schoevers, R. A., Borsboom, D., & Waldorp, L. J. (2023).
  Comparing network structures on three aspects: A permutation test.
  *Psychological Methods*, *28*(6), 1273–1285.
  <https://doi.org/10.1037/met0000476>
- Package website: <https://sonsoles.me/tna/>
