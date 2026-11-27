# Comparing transition networks with the tna R package: Network, edge, and centrality differences

**Keywords:** network comparison; edge differences; centrality;
transition network analysis; R

## Introduction

Transition Network Analysis (TNA) has emerged as a methodologically
rigorous framework for modeling behavioral processes as weighted
directed networks, combining the temporal resolution of stochastic
process mining with the structural analytic capacity of graph theory
(Saqr, López-Pernas, Törmänen, et al., 2025). Since its introduction at
LAK 2025, the framework has expanded rapidly: it now supports multiple
model types—first-order Markov models, frequency-based transition
models, co-occurrence.

Transition network analysis is part of Dynalytics (Saqr, López-Pernas, &
Misiejuk, 2026), a framework for the rigorous analytics of dynamical
systems in which analysis and validation are inseparable. TNA applies
that rigour to transition networks: bootstrapping tests the stability of
each edge, case-dropping tests the stability of centralities, split-half
reliability tests the internal consistency of the network, and
permutation tests compare groups, conditions, and phases. A pattern is
reported or refuted based on a rigorous statistical test matching the
claims.

This is the companion tutorial to the [main TNA
tutorial](https://pak.dynasite.org/tna/articles/tna-tutorial.html),
focusing on **pairwise model comparison** using the
[`compare()`](https://sonsoles.me/tna/reference/compare.md) function. We
assume you have already worked through the main tutorial and understand
the basics of building a TNA model.

A single TNA model describes one set of transition dynamics. But most
research questions involve *two* models — high vs. low achievers, pre
vs. post intervention, treatment vs. control. Visual inspection can
suggest differences, but cannot tell you whether a 3% weight gap is
meaningful or which of two nearly-equal edges is actually stronger.
[`compare()`](https://sonsoles.me/tna/reference/compare.md) quantifies
what changed, by how much, and where, so that you can report precise
differences rather than eyeball them.

This tutorial works through comparison at three levels of resolution:

1.  **Network-level properties** — are the two networks structurally
    different? One might be denser, more centralized, or more
    reciprocal, and these whole-network differences would be invisible
    if you only compared individual edges.
2.  **Edge-level differences** — which specific transitions changed and
    by how much? This includes the raw difference matrix, 16 per-edge
    metrics, summary statistics that condense overall divergence into
    reportable numbers, and visualizations (heatmaps, scatterplots,
    density plots).
3.  **Centrality** — did states change roles? A state that acts as a
    bridge in one group may be peripheral in the other, and centrality
    differences reveal these structural role shifts.

The [`compare()`](https://sonsoles.me/tna/reference/compare.md) function
returns seven components that map onto these levels:

| Component | What It Contains |
|----|----|
| `$network_metrics` | 13 network-level structural properties |
| `$difference_matrix` | Element-wise difference ($`x - y`$) |
| `$edge_metrics` | 16 edge-level comparison metrics |
| `$summary_metrics` | 22 aggregate divergence metrics across 5 categories |
| `$matrices` | The (optionally scaled) input matrices |
| `$centrality_differences` | Per-node centrality differences across 9 measures |
| `$centrality_correlations` | Cross-model centrality rank correlations |

**Companion tutorials:**

- [TNA Main
  Tutorial](https://pak.dynasite.org/tna/articles/tna-tutorial.html) —
  building and analyzing a single TNA model
- [TNA Group
  Analysis](https://pak.dynasite.org/tna/articles/tna-group-analysis.html)
  — group comparisons, permutation testing, and bootstrapping
- [TNA
  Clustering](https://pak.dynasite.org/tna/articles/tna-clustering.html)
  — data-driven clustering of sequences
- [Preparing Data for
  TNA](https://pak.dynasite.org/tna/articles/tna-data-preparation.html)
  — data import and preparation

### Installation

The `tna` package is the only package required. Install from CRAN:

``` r

install.packages("tna")
```

Or install the development version from GitHub:

``` r

# install.packages("remotes")
remotes::install_github("sonsoleslp/tna")
```

## Setup: Building Two Models to Compare

We use the built-in `group_regulation_long` dataset and build
group-level TNA models for High and Low achievers. This gives us two
models with different transition structures.

``` r

# Load the built-in collaborative regulation dataset
data("group_regulation_long")

# Convert to sequences, preserving the Achiever metadata column
prepared_data <- prepare_data(
  group_regulation_long,
  action = "Action",
  actor = "Actor",
  time = "Time"
)

# Build separate TNA models for High and Low achievers
gtna <- group_tna(prepared_data, group = "Achiever")
```

The simplest way to call
[`compare()`](https://sonsoles.me/tna/reference/compare.md) is to pass
the group TNA object directly. If the object has more than two groups,
it picks the first two by default. You can also specify which groups to
compare with `i` and `j` (by name or index):

``` r

# Pass the group object directly; compares the first two groups
comp <- tna::compare(gtna, measures = c("OutStrength", "InStrength", "ClosenessIn", "ClosenessOut", "Closeness", "Betweenness", "BetweennessRSP", "Diffusion", "Clustering"))
```

``` r

# Pick specific groups by name or index
comp <- compare(gtna, i = "High", j = "Low")

# Compare two individual tna models directly
comp <- compare(gtna$High, gtna$Low)
```

## Network Plots

Plotting the two networks side by side is the fastest way to get a sense
of whether they look similar or different — before committing to any
specific metric. Look for which transitions are strongest, which states
are most active, and whether the two networks share the same dominant
pathways. The `minimum` argument hides edges below a threshold, and
`cut` fades edges below a second threshold, so the dominant structure
stands out.

``` r

# Side-by-side network plots
plot(gtna, minimum = 0.05, cut = 0.1)
```

![Transition networks for High and Low
achievers](tna-model-comparison_files/figure-html/fig-group-networks-1.png)![Transition
networks for High and Low
achievers](tna-model-comparison_files/figure-html/fig-group-networks-2.png)

Transition networks for High and Low achievers

### Difference Network

Side-by-side plots make it hard to compare specific edges because the
eye has to jump between two layouts.
[`plot_compare()`](https://sonsoles.me/tna/reference/plot_compare.md)
solves this by overlaying both networks on the same node positions,
coloring each edge by which group uses it more. This makes it
immediately clear which behavioral pathways distinguish the groups.

``` r

# Overlay both networks; edge color shows direction of difference
plot_compare(gtna$High, gtna$Low, minimum = 0.01)
```

![Network overlay: edges colored by direction of
difference](tna-model-comparison_files/figure-html/fig-plot-compare-1.png)

Network overlay: edges colored by direction of difference

## Network Metrics

Before looking at individual edges, it is worth checking whether the two
networks differ in overall structure. Two models can share similar
average edge weights yet differ in how connections are distributed — one
may route behavior through a few hub states (high centralization) while
the other spreads transitions more evenly (high density, low
centralization). `$network_metrics` reports 13 structural properties for
each model, side by side, so you can spot these architectural
differences early.

``` r

# 13 network-level properties, one value per model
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

| Metric | What It Tells You |
|----|----|
| **Node Count** | Whether both models have the same state space |
| **Edge Count** | Network complexity; more edges = more interconnected |
| **Network Density** | Proportion of possible edges that exist |
| **Mean Distance** | Average shortest path length between states |
| **Mean/SD Out-Strength** | Average and variability of outgoing transition weight per node |
| **Mean/SD In-Strength** | Average and variability of incoming transition weight per node |
| **Mean/SD Out-Degree** | Average and variability of outgoing connections per node |
| **Centralization (Out/In-Degree)** | Whether connections are dominated by a few hub nodes (higher = more hub-like) |
| **Reciprocity** | Proportion of mutual (bidirectional) edges |

If two models differ on these properties, it tells you the groups have
fundamentally different behavioral architectures — not just different
strengths on the same pathways.

## Edge-Level Comparisons

Network metrics tell you *whether* the two networks differ structurally,
but not *where*. If density or centralization differs, you need to know
which specific transitions drive that difference. The
[`compare()`](https://sonsoles.me/tna/reference/compare.md) output
includes three edge-level components for this: a difference matrix, a
table of 16 per-edge metrics, and 22 summary metrics that aggregate
across all edges.

### The Difference Matrix

The `$difference_matrix` is the starting point for edge-level comparison
— it shows exactly which transitions are stronger in which group. The
matrix is the element-wise subtraction ($`x_{ij} - y_{ij}`$), so
positive values are transitions stronger in the first model and negative
values are transitions stronger in the second. For example, if high
achievers transition from Planning to Monitoring more often while low
achievers cycle within Monitoring, those cells will have opposite signs.
Rows are source states, columns are target states.

``` r

# Element-wise: High minus Low (positive = stronger in High)
comp$difference_matrix
```

                  adapt cohesion consensus coregulate discuss emotion  monitor
    adapt       0.00000 -0.01476   0.05577     -0.030  -0.032  0.0304 -0.00696
    cohesion    0.00533  0.03711   0.08578     -0.085  -0.043  0.0061 -0.03578
    consensus  -0.00132  0.01056   0.00308     -0.036   0.096  0.0187 -0.02421
    coregulate  0.01122 -0.00045  -0.04763     -0.018  -0.071  0.0577  0.01813
    discuss    -0.09616  0.02905   0.21028     -0.024  -0.052  0.0133 -0.01176
    emotion     0.00167  0.00102   0.03465     -0.024   0.044 -0.0314 -0.01035
    monitor    -0.00019 -0.01228   0.00081     -0.013  -0.010  0.0101  0.00146
    plan        0.00077  0.01186   0.00662      0.013  -0.015  0.0668  0.00038
    synthesis  -0.15825 -0.00866   0.19051     -0.052  -0.059 -0.0101 -0.02139
                  plan synthesis
    adapt      -0.0021   0.00000
    cohesion    0.0232   0.00640
    consensus  -0.0677   0.00081
    coregulate  0.0497   0.00043
    discuss     0.0017  -0.07025
    emotion    -0.0208   0.00516
    monitor     0.0184   0.00521
    plan       -0.0875   0.00315
    synthesis   0.1198   0.00000

### Difference Heatmap

With many states, scanning a numeric matrix for patterns is slow. The
heatmap makes structure visible: clusters of same-colored cells in a row
mean one group has systematically stronger outgoing transitions from
that state, which indicates the state plays a different role for each
group. Isolated intense cells point to specific transitions that
distinguish the groups.

``` r

# Difference heatmap
plot(comp, type = "heatmap", population = "difference")
```

![Difference heatmap: blue = stronger in High, red = stronger in
Low](tna-model-comparison_files/figure-html/fig-heatmap-diff-1.png)

Difference heatmap: blue = stronger in High, red = stronger in Low

### Scatterplot

The heatmap and difference matrix show *which* edges differ, but not
whether the two models agree on the overall pattern of transition
weights. The scatterplot answers that: each point is one edge, plotted
by its weight in both models, and the correlation coefficient printed on
the plot quantifies overall linear agreement. A Pearson $`r`$ above 0.9
indicates that both models prioritize the same transitions — they share
the same structure at different intensities. A low $`r`$ means the
models disagree about which transitions matter. Points far from the
diagonal are the specific edges driving any disagreement; these are
candidates for closer inspection in the edge metrics table.

``` r

# Each point is one edge; diagonal = identical weights
plot(comp, type = "scatterplot", method = "pearson")
```

![Edge weight scatterplot with Pearson
correlation](tna-model-comparison_files/figure-html/fig-scatter-pearson-1.png)

Edge weight scatterplot with Pearson correlation

The `method` argument can also be `"spearman"` (rank-based, robust to
outliers), `"kendall"` (concordance-based), or `"distance"` (detects
nonlinear relationships).

``` r

# Rank-based correlation, robust to outliers
plot(comp, type = "scatterplot", method = "spearman")
```

![Edge weight scatterplot with Spearman rank
correlation](tna-model-comparison_files/figure-html/fig-scatter-spearman-1.png)

Edge weight scatterplot with Spearman rank correlation

### Weight Density

The difference matrix and scatterplot compare individual edges, but two
models can have similar edge-by-edge profiles yet distribute their total
probability very differently. The density plot reveals this: if one
group concentrates its weight on a few dominant transitions (peaked,
long-tailed distribution) while the other spreads weight more evenly
(flatter distribution), the groups differ in behavioral diversity even
when their strongest edges agree. This connects directly to the CV Ratio
in the summary metrics — a ratio far from 1.0 means unequal dispersion,
and the density plot shows where that dispersion difference comes from.

``` r

# Overlay of weight distributions
plot(comp, type = "weight_density")
```

![Distribution of edge weights in both
models](tna-model-comparison_files/figure-html/fig-weight-density-1.png)

Distribution of edge weights in both models

| `type` | `population` options | `method` options | What It Shows |
|----|----|----|----|
| `"heatmap"` | `"difference"`, `"x"`, `"y"` | — | Edge weight matrices as color grids |
| `"scatterplot"` | — | `"pearson"`, `"spearman"`, `"kendall"`, `"distance"` | Edge weights plotted against each other |
| `"centrality_heatmap"` | — | — | Centrality differences by state and measure |
| `"weight_density"` | — | — | Overlaid weight distributions |

All plot types accept `name_x` and `name_y` to label the two models in
the plot.

### Edge Metrics Table

A raw difference of 0.05 between edges weighted 0.06 and 0.01 is a very
different situation from the same 0.05 between edges weighted 0.50 and
0.45 — the first is a fivefold change, the second is a 10% shift. The
`$edge_metrics` table ($`n^2`$ rows, 16 columns) provides multiple ways
to quantify each edge’s difference so you can distinguish these cases.
Sorting by `absolute_difference` identifies the transitions with the
largest raw gaps; sorting by `relative_difference` or
`similarity_strength_index` surfaces proportionally large changes that
raw magnitude would miss. Here are the edges with the largest absolute
differences:

``` r

# Edges sorted by largest absolute difference
edge_sorted <- comp$edge_metrics[order(-comp$edge_metrics$absolute_difference), ]
edge_sorted[, c("source", "target", "weight_x", "weight_y",
                        "raw_difference", "absolute_difference",
                        "relative_difference", "rank_difference")]
```

           source     target weight_x weight_y raw_difference absolute_difference
    23    discuss  consensus   0.4249  0.21458        0.21028             0.21028
    27  synthesis  consensus   0.5755  0.38503        0.19051             0.19051
    9   synthesis      adapt   0.1439  0.30214       -0.15825             0.15825
    72  synthesis       plan   0.1439  0.02406        0.11982             0.11982
    5     discuss      adapt   0.0240  0.12012       -0.09616             0.09616
    39  consensus    discuss   0.2326  0.13653        0.09607             0.09607
    71       plan       plan   0.3278  0.41531       -0.08751             0.08751
    20   cohesion  consensus   0.5362  0.45046        0.08578             0.08578
    29   cohesion coregulate   0.0810  0.16645       -0.08542             0.08542
    40 coregulate    discuss   0.2349  0.30576       -0.07086             0.07086
    77    discuss  synthesis   0.1063  0.17659       -0.07025             0.07025
    66  consensus       plan   0.3644  0.43207       -0.06769             0.06769
    53       plan    emotion   0.1822  0.11547        0.06676             0.06676
    45  synthesis    discuss   0.0288  0.08824       -0.05946             0.05946
    49 coregulate    emotion   0.2036  0.14591        0.05767             0.05767
    19      adapt  consensus   0.5177  0.46196        0.05577             0.05577
    36  synthesis coregulate   0.0144  0.06684       -0.05246             0.05246
    41    discuss    discuss   0.1692  0.22125       -0.05201             0.05201
    67 coregulate       plan   0.2662  0.21654        0.04968             0.04968
    22 coregulate  consensus   0.1085  0.15613       -0.04763             0.04763
    42    emotion    discuss   0.1219  0.07770        0.04424             0.04424
    38   cohesion    discuss   0.0405  0.08322       -0.04271             0.04271
    11   cohesion   cohesion   0.0437  0.00661        0.03711             0.03711
    30  consensus coregulate   0.1710  0.20701       -0.03602             0.03602
    56   cohesion    monitor   0.0171  0.05284       -0.03578             0.03578
    24    emotion  consensus   0.3361  0.30148        0.03465             0.03465
    37      adapt    discuss   0.0355  0.06793       -0.03247             0.03247
    51    emotion    emotion   0.0626  0.09402       -0.03144             0.03144
    46      adapt    emotion   0.1418  0.11141        0.03043             0.03043
    28      adapt coregulate   0.0000  0.02989       -0.02989             0.02989
    14    discuss   cohesion   0.0619  0.03285        0.02905             0.02905
    57  consensus    monitor   0.0354  0.05958       -0.02421             0.02421
    33    emotion coregulate   0.0232  0.04740       -0.02417             0.02417
    32    discuss coregulate   0.0724  0.09651       -0.02412             0.02412
    65   cohesion       plan   0.1514  0.12814        0.02325             0.02325
    63  synthesis    monitor   0.0000  0.02139       -0.02139             0.02139
    69    emotion       plan   0.0903  0.11111       -0.02079             0.02079
    48  consensus    emotion   0.0814  0.06265        0.01872             0.01872
    70    monitor       plan   0.2259  0.20750        0.01841             0.01841
    31 coregulate coregulate   0.0134  0.03160       -0.01818             0.01818
    58 coregulate    monitor   0.0962  0.07807        0.01813             0.01813
    10      adapt   cohesion   0.2624  0.27717       -0.01476             0.01476
    44       plan    discuss   0.0602  0.07473       -0.01457             0.01457
    50    discuss    emotion   0.1123  0.09908        0.01326             0.01326
    34    monitor coregulate   0.0506  0.06375       -0.01320             0.01320
    35       plan coregulate   0.0239  0.01133        0.01253             0.01253
    16    monitor   cohesion   0.0490  0.06125       -0.01228             0.01228
    17       plan   cohesion   0.0315  0.01960        0.01186             0.01186
    59    discuss    monitor   0.0165  0.02823       -0.01176             0.01176
    4  coregulate      adapt   0.0224  0.01115        0.01122             0.01122
    12  consensus   cohesion   0.0198  0.00919        0.01056             0.01056
    60    emotion    monitor   0.0316  0.04196       -0.01035             0.01035
    43    monitor    discuss   0.3697  0.38000       -0.01033             0.01033
    54  synthesis    emotion   0.0647  0.07487       -0.01012             0.01012
    52    monitor    emotion   0.0964  0.08625        0.01012             0.01012
    18  synthesis   cohesion   0.0288  0.03743       -0.00866             0.00866
    55      adapt    monitor   0.0284  0.03533       -0.00696             0.00696
    26       plan  consensus   0.2939  0.28729        0.00662             0.00662
    74   cohesion  synthesis   0.0064  0.00000        0.00640             0.00640
    47   cohesion    emotion   0.1183  0.11229        0.00605             0.00605
    2    cohesion      adapt   0.0053  0.00000        0.00533             0.00533
    79    monitor  synthesis   0.0190  0.01375        0.00521             0.00521
    78    emotion  synthesis   0.0052  0.00000        0.00516             0.00516
    80       plan  synthesis   0.0035  0.00031        0.00315             0.00315
    21  consensus  consensus   0.0834  0.08035        0.00308             0.00308
    64      adapt       plan   0.0142  0.01630       -0.00212             0.00212
    68    discuss       plan   0.0125  0.01078        0.00170             0.00170
    6     emotion      adapt   0.0032  0.00155        0.00167             0.00167
    61    monitor    monitor   0.0190  0.01750        0.00146             0.00146
    3   consensus      adapt   0.0041  0.00545       -0.00132             0.00132
    15    emotion   cohesion   0.3258  0.32479        0.00102             0.00102
    75  consensus  synthesis   0.0080  0.00715        0.00081             0.00081
    25    monitor  consensus   0.1596  0.15875        0.00081             0.00081
    8        plan      adapt   0.0014  0.00061        0.00077             0.00077
    13 coregulate   cohesion   0.0358  0.03625       -0.00045             0.00045
    76 coregulate  synthesis   0.0190  0.01859        0.00043             0.00043
    62       plan    monitor   0.0757  0.07534        0.00038             0.00038
    7     monitor      adapt   0.0111  0.01125       -0.00019             0.00019
    1       adapt      adapt   0.0000  0.00000        0.00000             0.00000
    73      adapt  synthesis   0.0000  0.00000        0.00000             0.00000
    81  synthesis  synthesis   0.0000  0.00000        0.00000             0.00000
       relative_difference rank_difference
    23              0.3289            11.0
    27              0.1983             4.0
    9               0.3548            13.5
    72              0.7134            35.5
    5               0.6674            29.0
    39              0.2603             9.0
    71              0.1178             4.0
    20              0.0869             0.0
    29              0.3452            16.0
    40              0.1311             5.0
    77              0.2483            11.0
    66              0.0850             3.0
    53              0.2243             9.0
    45              0.5081            18.5
    49              0.1650             6.0
    19              0.0569             2.0
    36              0.6457            21.0
    41              0.1332             6.0
    67              0.1029             3.0
    22              0.1800             7.0
    42              0.2216            13.0
    38              0.3452            10.0
    11              0.7375            27.0
    30              0.0953             1.0
    56              0.5119            14.0
    24              0.0543             3.0
    37              0.3141             5.0
    51              0.2007             7.0
    46              0.1202             4.0
    28              1.0000            23.0
    14              0.3066            14.0
    57              0.2549             1.0
    33              0.3423             7.0
    32              0.1428             6.0
    65              0.0832             3.0
    63              1.0000            20.0
    69              0.1032             3.0
    48              0.1300            11.0
    70              0.0425             1.0
    31              0.4037            11.0
    58              0.1040             6.0
    10              0.0274             0.0
    44              0.1080             0.0
    50              0.0627             3.0
    34              0.1155             2.0
    35              0.3560            10.0
    16              0.1114             3.0
    17              0.2323            10.0
    59              0.2630             6.0
    4               0.3347            10.0
    12              0.3648            11.0
    60              0.1406             1.0
    43              0.0138             1.0
    54              0.0725             2.0
    52              0.0554             4.0
    18              0.1307             0.5
    55              0.1092             0.0
    26              0.0114             1.0
    74              1.0000             8.5
    47              0.0262             1.0
    2               1.0000             7.5
    79              0.1592             3.5
    78              1.0000             6.5
    80              0.8373             1.0
    21              0.0188             3.0
    64              0.0695             2.0
    68              0.0731             1.0
    6               0.3498             2.0
    61              0.0400             1.5
    3               0.1379             1.0
    15              0.0016             2.0
    75              0.0536             1.0
    25              0.0025             0.0
    8               0.3861             2.0
    13              0.0063             6.0
    76              0.0114             2.0
    62              0.0025             3.0
    7               0.0086             2.0
    1                  NaN             0.5
    73                 NaN             0.5
    81                 NaN             0.5

#### Which Edge Metric for Which Question?

| Question | Best Metric | Why |
|----|----|----|
| Which direction is the difference? | `raw_difference` | Preserves sign |
| How large is the difference? | `absolute_difference` | Simple, interpretable |
| Is this edge *proportionally* different? | `relative_difference` | Normalizes by magnitude |
| How many times stronger? | `similarity_strength_index` | Multiplicative ratio |
| What % change from baseline? | `difference_index` | Percentage change from model $`y`$ |
| Did the edge change in *rank order*? | `rank_difference` | Ordinal, robust to outliers |
| Is the edge at the same percentile? | `percentile_difference` | Distribution-based |
| Proportional comparison with zeros? | `logarithmic_ratio` | Handles zeros gracefully |
| Did relative position change? | `standardized_score_inflation` | Compares z-scores |

**`raw_difference`**: $`w^x_{ij} - w^y_{ij}`$ — the signed difference.
Positive = stronger in model $`x`$.

**`absolute_difference`**: $`|w^x_{ij} - w^y_{ij}|`$ — unsigned
magnitude of difference.

**`squared_difference`**: $`(w^x_{ij} - w^y_{ij})^2`$ — penalizes large
differences disproportionately.

**`relative_difference`**:
$`\frac{|w^x_{ij} - w^y_{ij}|}{w^x_{ij} + w^y_{ij}}`$ — normalized by
combined magnitude. Range: $`[0, 1]`$. A difference of 0.01 between
edges of weight 0.02 and 0.01 (relative = 0.33) is more meaningful than
the same 0.01 between 0.50 and 0.49 (relative = 0.01).

**`similarity_strength_index`**: $`\frac{w^x_{ij}}{w^y_{ij}}`$ —
multiplicative ratio. Value of 2.0 = edge is twice as strong in model
$`x`$.

**`difference_index`**: $`\frac{w^x_{ij} - w^y_{ij}}{w^y_{ij}}`$ —
percentage change from model $`y`$.

**`rank_difference`**:
$`|\text{rank}(w^x_{ij}) - \text{rank}(w^y_{ij})|`$ — ordinal comparison
regardless of absolute values.

**`percentile_difference`**: $`|F_x(w^x_{ij}) - F_y(w^y_{ij})|`$ —
ECDF-based. Range: $`[0, 1]`$.

**`logarithmic_ratio`**: $`\log(1+w^x_{ij}) - \log(1+w^y_{ij})`$ —
proportional comparison that handles zeros.

**`standardized_weight_x` / `standardized_weight_y`**: Z-scores within
each model: $`z^x_{ij} = (w^x_{ij} - \bar{w}^x) / \sigma_{w^x}`$.

**`standardized_score_inflation`**: $`z^x_{ij} / z^y_{ij}`$ — ratio of
standardized weights.

### NaN and Inf Values in Edge Metrics

Several metrics involve division and produce `NaN` or `Inf` when
denominators are zero:

- **`similarity_strength_index`** and **`difference_index`**: `Inf` when
  $`w^y = 0`$
- **`standardized_score_inflation`**: `Inf` or `NaN` when $`z^y = 0`$
- **`relative_difference`**: `NaN` when both weights are zero

These occur for edges that exist in only one model. Filter before
aggregation (e.g.,
`dplyr::filter(is.finite(similarity_strength_index))`).

### Summary Metrics

Edge-level metrics tell you about specific transitions, but a paper or
presentation often needs a single number: “how different are these two
networks?” The `$summary_metrics` table condenses all edge-level
differences into 22 aggregate measures across 5 categories. You can
report MAD or Bray-Curtis for overall magnitude, Pearson or Spearman for
pattern similarity, or Jaccard and Dice for distributional overlap —
each captures a different aspect of divergence.

``` r

# 22 aggregate metrics across 5 categories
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

#### Which Summary Metric for Which Research Question?

| Research Question | Recommended Metrics | Why |
|----|----|----|
| How different are the models overall? | MAD, RMSD, Bray-Curtis | Intuitive, interpretable magnitudes |
| Are differences concentrated or spread? | Compare MAD vs RMSD, Max Abs. Diff. | RMSD \>\> MAD = concentrated in few edges |
| Do models share the same pattern? | Pearson, Spearman, Cosine | Pattern similarity, scale-invariant |
| How similar are the weight distributions? | Jaccard, Dice, RV | Overlap-based, bounded \[0,1\] |
| Is there a nonlinear relationship? | Distance correlation | Detects nonlinear dependencies |
| As a percentage of baseline? | Rel. Mean Abs. Diff., Bray-Curtis | Normalized, percentage-like |
| Is one model more heterogeneous? | CV Ratio | Relative dispersion comparison |
| Do models agree on priority ordering? | Rank Agreement, Kendall | Ordinal, robust to outliers |

These metrics quantify the typical magnitude of edge-level differences.

**Mean Abs. Diff.:**
``` math
\text{MAD} = \frac{1}{n^2} \sum_{i,j} |w^x_{ij} - w^y_{ij}|
```
The average absolute difference across all edges. Range:
$`[0, \infty)`$. Value of 0 means identical models.

**Median Abs. Diff.:** The median of $`|w^x_{ij} - w^y_{ij}|`$. More
robust to outliers than the mean. If MAD $`\gg`$ median, a few edges
dominate the overall difference.

**RMS Diff.:**
``` math
\text{RMSD} = \sqrt{\frac{1}{n^2} \sum_{i,j} (w^x_{ij} - w^y_{ij})^2}
```
Penalizes large differences disproportionately. If RMSD $`\gg`$ MAD, the
difference is concentrated in a few edges.

**Max Abs. Diff.:**
``` math
\max_{i,j} |w^x_{ij} - w^y_{ij}|
```
The single largest edge difference — a quick worst-case check.

**Rel. Mean Abs. Diff.:**
``` math
\frac{\text{MAD}}{\frac{1}{n^2} \sum_{i,j} |w^y_{ij}|}
```
MAD as a proportion of the baseline weight magnitude. A value of 0.29
means the average edge differs by 29%.

**CV Ratio:**
``` math
\frac{\text{CV}(w^x)}{\text{CV}(w^y)} = \frac{\sigma_{w^x} / \bar{w}^x}{\sigma_{w^y} / \bar{w}^y}
```
Compares relative dispersion. Value of 1.0 = same spread; \> 1 = model
$`x`$ more heterogeneous.

These assess whether both models agree on the *pattern* of edge weights,
independent of absolute magnitudes.

**Pearson:**
``` math
r = \frac{\sum (w^x_{ij} - \bar{w}^x)(w^y_{ij} - \bar{w}^y)}{\sqrt{\sum(w^x_{ij} - \bar{w}^x)^2 \cdot \sum(w^y_{ij} - \bar{w}^y)^2}}
```
Linear correlation. Range: $`[-1, 1]`$. Sensitive to outliers.

**Spearman:**
``` math
\rho = 1 - \frac{6 \sum d^2_{ij}}{n^2(n^4 - 1)}
```
Rank-based correlation, robust to outliers. Answers: “Do the models
agree on which edges are strongest?”

**Kendall:**
``` math
\tau = \frac{C - D}{\binom{n^2}{2}}
```
Concordance-based. More robust than Spearman for small samples and tied
values.

**Distance:** The distance correlation of Székely et al. (2007). Detects
*nonlinear* dependencies. Range: $`[0, 1]`$. A value of 0 implies
statistical independence.

**Important:** Correlation $`\neq`$ agreement. Two models can correlate
at $`r = 0.99`$ yet differ systematically. A uniformly scaled version of
model $`y`$ gives perfect correlation but every edge weight is
different. Always pair correlation metrics with deviation metrics (MAD,
RMSD).

These quantify the *distance* between two models. Larger = more
different.

**Euclidean:**
``` math
d_E = \sqrt{\sum_{i,j} (w^x_{ij} - w^y_{ij})^2}
```
Straight-line distance. Sensitive to outlier edges.

**Manhattan:**
``` math
d_M = \sum_{i,j} |w^x_{ij} - w^y_{ij}|
```
Sum of absolute differences (L1 norm). Less sensitive to outliers.
Manhattan = $`n^2 \times`$ MAD.

**Canberra:**
``` math
d_C = \sum_{i,j} \frac{|w^x_{ij} - w^y_{ij}|}{|w^x_{ij}| + |w^y_{ij}|}
```
Per-edge normalization before summing. Range: $`[0, n^2]`$.

**Bray-Curtis:**
``` math
d_{BC} = \frac{\sum |w^x_{ij} - w^y_{ij}|}{\sum (w^x_{ij} + w^y_{ij})}
```
Proportion of total weight that differs. Range: $`[0, 1]`$. A value of
0.14 = 14% of weight is allocated differently.

**Frobenius:**
``` math
\|W^x - W^y\|_F = \sqrt{\sum_{i,j} (w^x_{ij} - w^y_{ij})^2}
```
Matrix norm, divided by $`\sqrt{n/2}`$ for normalization.

These quantify how *alike* two models are. Larger = more similar.

**Cosine:**
``` math
\cos(\theta) = \frac{\sum w^x_{ij} \cdot w^y_{ij}}{\sqrt{\sum (w^x_{ij})^2} \cdot \sqrt{\sum (w^y_{ij})^2}}
```
Directional alignment. Range: $`[-1, 1]`$. Value of 1 = identical
patterns regardless of scale.

**Jaccard (weighted):**
``` math
J = \frac{\sum \min(w^x_{ij}, w^y_{ij})}{\sum \max(w^x_{ij}, w^y_{ij})}
```
Overlap relative to union. Range: $`[0, 1]`$. Sensitive to absolute
differences.

**Dice:**
``` math
D = \frac{2 \sum \min(w^x_{ij}, w^y_{ij})}{\sum w^x_{ij} + \sum w^y_{ij}}
```
Emphasizes shared elements. Mathematically: $`D = 2J/(1+J)`$.

**Overlap:**
``` math
O = \frac{\sum \min(w^x_{ij}, w^y_{ij})}{\min(\sum w^x_{ij}, \sum w^y_{ij})}
```
Normalizes by the smaller total. Useful when models have very different
total weight.

**RV Coefficient:** Multivariate generalization of squared Pearson
correlation for matrices (Robert & Escoufier, 1976). Range: $`[0, 1]`$.
Considers full matrix structure.

**Rank Agreement:** Proportion of edge pairs where both models agree on
relative ordering. Range: $`[0, 1]`$. Value of 1 = identical priority
structure.

**Sign Agreement:** Proportion of edges where the sign relative to the
mean is the same. Range: $`[0, 1]`$. Value of 0.94 = 94% of edges are on
the same side of their respective means.

## Centrality

Network and edge metrics compare the *connections* between states.
Centrality shifts the focus to the *states themselves*: did any state
change its structural role between groups? A state that acts as a bridge
(high betweenness) in one group may be peripheral in the other — meaning
the groups route their behavior through different hubs. A state that
gains outstrength has become a more dominant launching point.
[`compare()`](https://sonsoles.me/tna/reference/compare.md) provides
three centrality-related outputs: a table of per-node differences, a
heatmap visualization, and cross-model correlations.

### Centrality Differences

To identify *which* states changed roles and *how*, check
`$centrality_differences`. Each row is one state–measure combination,
with columns for each model’s value and their difference. A positive
difference means the state has higher centrality in the first model;
negative means higher in the second.

``` r

# Centrality values and differences: 9 measures × 9 states = 81 rows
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

The 9 centrality measures:

| Measure | What It Captures |
|----|----|
| **OutStrength** | Total outgoing transition probability. Higher = stronger outgoing transitions |
| **InStrength** | Total incoming transition probability. Higher = more frequently transitioned *to* |
| **ClosenessIn** | How quickly a state can be reached from all others. Higher = more accessible |
| **ClosenessOut** | How quickly all others can be reached from this state. Higher = better launching point |
| **Closeness** | Combined in/out closeness. Higher = more central overall |
| **Betweenness** | Shortest paths passing through the state. Higher = more of a bridge |
| **BetweennessRSP** | Randomized shortest-path betweenness. Considers near-optimal paths too |
| **Diffusion** | How broadly influence spreads from this state. Higher = more influential |
| **Clustering** | Local clustering coefficient. Higher = neighbors tend to connect to each other |

### Centrality Heatmap

The heatmap maps all centrality differences at once. Rows (states) with
consistently strong colors have changed roles across the board; isolated
bright cells point to specific state–measure shifts. Each cell is one
state–measure combination; the color intensity shows how large the
difference is.

``` r

# Heatmap of centrality differences across all states and measures
plot(comp, type = "centrality_heatmap")
```

![Centrality differences: positive = higher in first model, negative =
higher in
second](tna-model-comparison_files/figure-html/fig-centrality-heatmap-1.png)

Centrality differences: positive = higher in first model, negative =
higher in second

### Centrality Correlations

The per-state differences show individual shifts, but you may also want
to know whether the overall *hierarchy* of states is preserved.
`$centrality_correlations` reports, for each centrality measure, the
Pearson correlation of its values across states between the two models.
High correlation means both groups agree on which states are important —
the same hierarchy at different magnitudes. Low correlation means the
groups organize around different states entirely.

``` r

# How consistently do states maintain their centrality rankings?
comp$centrality_correlations
```

     [38;5;246m# A tibble: 9 × 3 [39m
      centrality     Centrality     correlation
       [3m [38;5;246m<chr> [39m [23m           [3m [38;5;246m<chr> [39m [23m                 [3m [38;5;246m<dbl> [39m [23m
     [38;5;250m1 [39m Betweenness    Betweenness          0.950
     [38;5;250m2 [39m BetweennessRSP BetweennessRSP       0.989
     [38;5;250m3 [39m Closeness      Closeness            0.896
     [38;5;250m4 [39m ClosenessIn    ClosenessIn          0.969
     [38;5;250m5 [39m ClosenessOut   ClosenessOut         0.885
     [38;5;250m6 [39m Clustering     Clustering           0.868
     [38;5;250m7 [39m Diffusion      Diffusion            0.983
     [38;5;250m8 [39m InStrength     InStrength           0.986
     [38;5;250m9 [39m OutStrength    OutStrength          0.989

- **High correlation** (e.g., OutStrength at 0.99) — states keep similar
  structural roles in both models.
- **Low correlation** (e.g., Betweenness at 0.95) — structural roles are
  reshuffled. A state that acts as a bridge in one model may be
  peripheral in the other.

When correlations are low, check `$centrality_differences` to see
*which* states changed roles and *how*.

## Scaling Options

The `scaling` argument in
[`compare()`](https://sonsoles.me/tna/reference/compare.md) transforms
both matrices before comparison. This matters when comparing **different
types of TNA models** that live on different scales — for example, a
relative (probability) TNA versus a frequency-based model, or an
absolute TNA versus a fitted TNA. Raw values are not directly comparable
in those cases, and scaling puts both matrices on a common footing.

``` r

# Compare raw vs minmax-scaled summary metrics side by side
comp_raw <- compare(gtna, i = "High", j = "Low", scaling = "none")
comp_minmax <- compare(gtna, i = "High", j = "Low", scaling = "minmax")

# Merge for comparison
merged <- merge(
  comp_raw$summary_metrics,
  comp_minmax$summary_metrics,
  by = c("category", "metric"),
  suffixes = c("_raw", "_minmax")
)
merged
```

                   category               metric value_raw value_minmax
    1          Correlations             Distance     0.916        0.916
    2          Correlations              Kendall     0.767        0.767
    3          Correlations              Pearson     0.921        0.921
    4          Correlations             Spearman     0.915        0.915
    5       Dissimilarities          Bray-Curtis     0.145        0.172
    6       Dissimilarities             Canberra    19.761       21.722
    7       Dissimilarities            Euclidean     0.469        1.019
    8       Dissimilarities            Frobenius     0.221        0.480
    9       Dissimilarities            Manhattan     2.612        6.052
    10 Pattern Similarities       Rank Agreement     0.819        0.819
    11 Pattern Similarities       Sign Agreement     0.938        0.938
    12         Similarities               Cosine     0.954        0.954
    13         Similarities                 Dice     0.855        0.828
    14         Similarities              Jaccard     0.747        0.706
    15         Similarities              Overlap     0.855        0.929
    16         Similarities                   RV     0.898        0.898
    17    Weight Deviations             CV Ratio     1.103        1.103
    18    Weight Deviations       Max Abs. Diff.     0.210        0.404
    19    Weight Deviations      Mean Abs. Diff.     0.032        0.075
    20    Weight Deviations    Median Abs. Diff.     0.018        0.045
    21    Weight Deviations Rel. Mean Abs. Diff.     0.290        0.311
    22    Weight Deviations            RMS Diff.     0.052        0.113

The available scaling methods:

| Method | Formula | Best For |
|----|----|----|
| `"none"` | No transformation (default) | Comparing models on the same scale (e.g., two relative TNA models) |
| `"minmax"` | $`\frac{w - \min(w)}{\max(w) - \min(w)}`$ | Normalizing to $`[0, 1]`$; comparing models with different weight ranges (e.g., frequency vs. probability) |
| `"rank"` | Min-max normalization of ranks | Ordinal comparison; robust to outliers and nonlinear relationships |
| `"zscore"` | $`\frac{w - \bar{w}}{\sigma_w}`$ | Standardizing to mean 0, SD 1; comparing relative positions |
| `"log"` | $`\log(w)`$ | Skewed distributions with strictly positive weights |
| `"log1p"` | $`\log(1 + w)`$ | Skewed distributions that may include zeros (e.g., frequency models) |
| `"softmax"` | $`\frac{e^{w_i}}{\sum_j e^{w_j}}`$ | Converting to probability-like scale; useful for frequency or absolute TNA models |
| `"quantile"` | Empirical CDF via [`stats::ecdf()`](https://rdrr.io/r/stats/ecdf.html) | Purely distributional comparison; fully nonparametric |

### When to Use Scaling

**Use `"none"` (default) when:** Both models are on the same scale — the
most common scenario (e.g., comparing two relative TNA models from
different groups or time periods).

**Use scaling when:** You are comparing models of different types (e.g.,
a frequency TNA vs. a relative TNA, or an absolute TNA vs. a fitted
TNA), where raw weights are on fundamentally different scales.

### Scaling Caveats

- **`"zscore"`** produces negative values, which can cause errors in
  centrality computations that require non-negative weights.
- **`"log"`** requires strictly positive weights (no zeros). Use
  `"log1p"` instead if your matrix contains zeros.
- Scaling changes the *magnitude* of all downstream metrics. Summary
  metrics from scaled matrices are not directly comparable to those from
  unscaled matrices.

## From Comparison to Significance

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

[`compare()`](https://sonsoles.me/tna/reference/compare.md) tells you
*how much* two models differ, but not whether those differences are
statistically significant. A difference of 0.05 in a transition
probability could be real or could be sampling noise. The
[`permutation_test()`](https://sonsoles.me/tna/reference/permutation_test.md)
function tests this by randomly reassigning group labels thousands of
times to build a null distribution.

``` r

set.seed(265)
# Permutation test: which differences exceed chance?
perm <- permutation_test(gtna, iter = 500)

# Significant edges
perm_results <- perm[[1]]
sig_edges <- perm_results$edges$stats[perm_results$edges$stats$p_value < 0.05, ]
sig_edges[order(-abs(sig_edges$effect_size)), ]
```

                      edge_name diff_true effect_size p_value
    23     discuss -> consensus    0.2103        14.3   0.002
    5          discuss -> adapt   -0.0962       -11.9   0.002
    39     consensus -> discuss    0.0961         9.3   0.002
    53          plan -> emotion    0.0668         7.1   0.002
    71             plan -> plan   -0.0875        -6.5   0.002
    77     discuss -> synthesis   -0.0703        -6.1   0.002
    72        synthesis -> plan    0.1198         5.8   0.002
    66        consensus -> plan   -0.0677        -5.5   0.002
    29   cohesion -> coregulate   -0.0854        -5.2   0.002
    27   synthesis -> consensus    0.1905         4.9   0.002
    57     consensus -> monitor   -0.0242        -4.6   0.002
    11     cohesion -> cohesion    0.0371         4.5   0.002
    9        synthesis -> adapt   -0.1583        -4.5   0.002
    14      discuss -> cohesion    0.0291         4.4   0.002
    56      cohesion -> monitor   -0.0358        -4.3   0.002
    41       discuss -> discuss   -0.0520        -4.1   0.002
    42       emotion -> discuss    0.0442         3.9   0.002
    38      cohesion -> discuss   -0.0427        -3.8   0.002
    35       plan -> coregulate    0.0125         3.8   0.002
    20    cohesion -> consensus    0.0858         3.6   0.002
    30  consensus -> coregulate   -0.0360        -3.6   0.002
    12    consensus -> cohesion    0.0106         3.5   0.002
    33    emotion -> coregulate   -0.0242        -3.5   0.002
    40    coregulate -> discuss   -0.0709        -3.3   0.002
    49    coregulate -> emotion    0.0577         3.2   0.004
    22  coregulate -> consensus   -0.0476        -3.2   0.006
    36  synthesis -> coregulate   -0.0525        -3.1   0.004
    45     synthesis -> discuss   -0.0595        -3.0   0.002
    17         plan -> cohesion    0.0119         3.0   0.002
    80        plan -> synthesis    0.0032         3.0   0.008
    48     consensus -> emotion    0.0187         2.9   0.002
    31 coregulate -> coregulate   -0.0182        -2.9   0.012
    51       emotion -> emotion   -0.0314        -2.8   0.008
    32    discuss -> coregulate   -0.0241        -2.8   0.010
    78     emotion -> synthesis    0.0052         2.7   0.002
    67       coregulate -> plan    0.0497         2.6   0.018
    63     synthesis -> monitor   -0.0214        -2.5   0.008
    59       discuss -> monitor   -0.0118        -2.5   0.014
    44          plan -> discuss   -0.0146        -2.3   0.026
    28      adapt -> coregulate   -0.0299        -2.3   0.024
    74    cohesion -> synthesis    0.0064         2.1   0.028
    4       coregulate -> adapt    0.0112         2.0   0.040

The recommended workflow: use
[`compare()`](https://sonsoles.me/tna/reference/compare.md) to find
*where* and *how much* models differ, then
[`permutation_test()`](https://sonsoles.me/tna/reference/permutation_test.md)
to check *which differences are statistically reliable*. See the [Group
Analysis
tutorial](https://pak.dynasite.org/tna/articles/tna-group-analysis.html)
for full treatment of permutation testing and bootstrapping.

### Magnitude ≠ Significance

A large difference may not be significant if it falls within the range
of chance variation. A small difference can be significant if the null
distribution is tight. Always pair
[`compare()`](https://sonsoles.me/tna/reference/compare.md) with
[`permutation_test()`](https://sonsoles.me/tna/reference/permutation_test.md)
for inferential claims.

## Quick Reference

### Summary Metrics

| Category | Metric | Range | Value When Identical |
|----|----|----|----|
| Weight Deviations | Mean Abs. Diff. | $`[0, \infty)`$ | 0 |
| Weight Deviations | Median Abs. Diff. | $`[0, \infty)`$ | 0 |
| Weight Deviations | RMS Diff. | $`[0, \infty)`$ | 0 |
| Weight Deviations | Max Abs. Diff. | $`[0, \infty)`$ | 0 |
| Weight Deviations | Rel. Mean Abs. Diff. | $`[0, \infty)`$ | 0 |
| Weight Deviations | CV Ratio | $`(0, \infty)`$ | 1 |
| Correlations | Pearson | $`[-1, 1]`$ | 1 |
| Correlations | Spearman | $`[-1, 1]`$ | 1 |
| Correlations | Kendall | $`[-1, 1]`$ | 1 |
| Correlations | Distance | $`[0, 1]`$ | 1 |
| Dissimilarities | Euclidean | $`[0, \infty)`$ | 0 |
| Dissimilarities | Manhattan | $`[0, \infty)`$ | 0 |
| Dissimilarities | Canberra | $`[0, n^2]`$ | 0 |
| Dissimilarities | Bray-Curtis | $`[0, 1]`$ | 0 |
| Dissimilarities | Frobenius | $`[0, \infty)`$ | 0 |
| Similarities | Cosine | $`[-1, 1]`$ | 1 |
| Similarities | Jaccard | $`[0, 1]`$ | 1 |
| Similarities | Dice | $`[0, 1]`$ | 1 |
| Similarities | Overlap | $`[0, 1]`$ | 1 |
| Similarities | RV | $`[0, 1]`$ | 1 |
| Pattern Similarities | Rank Agreement | $`[0, 1]`$ | 1 |
| Pattern Similarities | Sign Agreement | $`[0, 1]`$ | 1 |

### Edge Metrics

| Metric | Range | Handles Zeros? | Preserves Sign? |
|----|----|----|----|
| `raw_difference` | $`(-\infty, \infty)`$ | Yes | Yes |
| `absolute_difference` | $`[0, \infty)`$ | Yes | No |
| `squared_difference` | $`[0, \infty)`$ | Yes | No |
| `relative_difference` | $`[0, 1]`$ | NaN if both 0 | No |
| `similarity_strength_index` | $`(0, \infty)`$ | Inf if $`y = 0`$ | No (ratio) |
| `difference_index` | $`(-\infty, \infty)`$ | Inf if $`y = 0`$ | Yes |
| `rank_difference` | $`[0, n^2 - 1]`$ | Yes | No |
| `percentile_difference` | $`[0, 1]`$ | Yes | No |
| `logarithmic_ratio` | $`(-\infty, \infty)`$ | Yes (via log1p) | Yes |
| `standardized_weight_x` | $`(-\infty, \infty)`$ | Yes | Yes |
| `standardized_weight_y` | $`(-\infty, \infty)`$ | Yes | Yes |
| `standardized_score_inflation` | $`(-\infty, \infty)`$ | Inf/NaN if $`z_y = 0`$ | Yes |

### Decision Guide

| Goal | Metric(s) to Use |
|----|----|
| Quick overall similarity check | Pearson, Cosine, Bray-Curtis |
| Identify the most different edges | Sort `edge_metrics` by `absolute_difference` |
| Compare edge importance orderings | Spearman, Rank Agreement, `rank_difference` |
| Check if structural roles changed | `centrality_correlations`, `centrality_differences` |
| Assess global network structure | `network_metrics` (density, reciprocity, centralization) |
| Statistical significance of differences | Pair with [`permutation_test()`](https://sonsoles.me/tna/reference/permutation_test.md) |

## How to cite this article

Saqr, M., & López-Pernas, S. (2026). *Comparing transition networks with
the tna R package: Network, edge, and centrality differences*. tna.
<https://doi.org/10.5281/zenodo.24581499> ·
[HTML](https://pak.dynasite.org/tna/articles/tna-model-comparison.html)
· [PDF](https://pak.dynasite.org/tna/pdf/tna-model-comparison.pdf)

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
- Robert, P., & Escoufier, Y. (1976). A unifying tool for linear
  multivariate statistical methods: The RV-coefficient. *Journal of the
  Royal Statistical Society: Series C*, 25(3), 257–265.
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
- Székely, G. J., Rizzo, M. L., & Bakirov, N. K. (2007). Measuring and
  testing dependence by correlation of distances. *The Annals of
  Statistics*, 35(6), 2769–2794.
- Tikka, S., López-Pernas, S., & Saqr, M. (2025). tna: An R package for
  transition network analysis. *Applied Psychological Measurement*,
  *49*(6), 326–328. <https://doi.org/10.1177/01466216251348840>
- van Borkulo, C. D., van Bork, R., Boschloo, L., Kossakowski, J. J.,
  Tio, P., Schoevers, R. A., Borsboom, D., & Waldorp, L. J. (2023).
  Comparing network structures on three aspects: A permutation test.
  *Psychological Methods*, *28*(6), 1273–1285.
  <https://doi.org/10.1037/met0000476>
- Package website: <https://sonsoles.me/tna/>
