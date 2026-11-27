# `tna`: An R package for Transition Network Analysis

`tna` is an R package for the analysis of relational dynamics through
Transition Network Analysis (TNA). TNA provides tools for building TNA
models, plotting transition networks, calculating centrality measures,
and identifying dominant events and patterns. TNA statistical techniques
(e.g., bootstrapping and permutation tests) ensure the reliability of
observed insights and confirm that identified dynamics are meaningful.
See [(Saqr et al., 2025)](https://doi.org/10.1145/3706468.3706513) for
more details on TNA.

![](reference/figures/method.png)

## Resources

### Tutorials

Five in-depth tutorials cover the main features of `tna`. Each one is an
article on the package website with a PDF and a DOI, and the
[Resources](https://pak.dynasite.org/tna/articles/cite-articles.html)
page gives the reference to cite.

1.  [Transition network analysis with the tna R package: A comprehensive
    tutorial](https://pak.dynasite.org/tna/articles/tna-tutorial.html) ·
    [PDF](https://pak.dynasite.org/tna/pdf/tna-tutorial.pdf) ·
    [doi:10.5281/zenodo.24581503](https://doi.org/10.5281/zenodo.24581503)
2.  [Preparing event data for transition network analysis with the tna R
    package](https://pak.dynasite.org/tna/articles/tna-data-preparation.html)
    · [PDF](https://pak.dynasite.org/tna/pdf/tna-data-preparation.pdf) ·
    [doi:10.5281/zenodo.24581493](https://doi.org/10.5281/zenodo.24581493)
3.  [Comparing transition networks with the tna R package: Network,
    edge, and centrality
    differences](https://pak.dynasite.org/tna/articles/tna-model-comparison.html)
    · [PDF](https://pak.dynasite.org/tna/pdf/tna-model-comparison.pdf) ·
    [doi:10.5281/zenodo.24581499](https://doi.org/10.5281/zenodo.24581499)
4.  [Group analysis of transition networks with the tna R package:
    Permutation tests and
    bootstrapping](https://pak.dynasite.org/tna/articles/tna-group-analysis.html)
    · [PDF](https://pak.dynasite.org/tna/pdf/tna-group-analysis.pdf) ·
    [doi:10.5281/zenodo.24581497](https://doi.org/10.5281/zenodo.24581497)
5.  [Discovering subgroups with sequence clustering and transition
    network analysis in the tna R
    package](https://pak.dynasite.org/tna/articles/tna-clustering.html)
    · [PDF](https://pak.dynasite.org/tna/pdf/tna-clustering.pdf) ·
    [doi:10.5281/zenodo.24581489](https://doi.org/10.5281/zenodo.24581489)

### Vignettes

- [Getting started with the tna
  package](https://pak.dynasite.org/tna/articles/tna.html)
- [How to prepare data for
  tna](https://pak.dynasite.org/tna/articles/prepare_data.html)
- [A showcase of the main tna
  functions](https://pak.dynasite.org/tna/articles/complete_tutorial.html)
- [Using grouped sequence data with
  tna](https://pak.dynasite.org/tna/articles/grouped_sequences.html)
- [Finding cliques and communities with
  tna](https://pak.dynasite.org/tna/articles/communities_and_cliques.html)
- [Frequency-based TNA](https://pak.dynasite.org/tna/articles/ftna.html)
- [Attention TNA](https://pak.dynasite.org/tna/articles/atna.html)
- [Validating a transition
  network](https://pak.dynasite.org/tna/articles/model-validation.html)
- [Full reference guide to the tna
  functions](https://sonsoles.me/tna/tna.html)

### Book chapters

The book *Advanced Learning Analytics Methods* has three chapters on
TNA, each with an online tutorial:

- Saqr, M., López-Pernas, S., & Tikka, S. *Mapping relational dynamics
  with transition network analysis: A primer and tutorial.*
  <https://doi.org/10.1007/978-3-031-95365-1_15> · [Online
  tutorial](https://lamethods.org/book2/chapters/ch15-tna/ch15-tna.html)
- Saqr, M., López-Pernas, S., & Tikka, S. *Capturing the breadth and
  dynamics of the temporal processes with frequency transition network
  analysis: A primer and tutorial.*
  <https://doi.org/10.1007/978-3-031-95365-1_16> · [Online
  tutorial](https://lamethods.org/book2/chapters/ch16-ftna/ch16-ftna.html)
- López-Pernas, S., Tikka, S., & Saqr, M. *Mining patterns and clusters
  with transition network analysis: A heterogeneity approach.*
  <https://doi.org/10.1007/978-3-031-95365-1_17> · [Online
  tutorial](https://lamethods.org/book2/chapters/ch17-tna-clusters/ch17-tna-clusters.html)

### Dynalytics

`tna` is part of [Dynalytics](https://dynasite.org/), a framework for
the rigorous analytics of dynamical systems. The Dynalytics site gathers
the packages, tutorials, papers, and book chapters behind it, and
[pak.dynasite.org](https://pak.dynasite.org/) hosts the documentation of
every package.

### Related R packages

- [Nestimate](https://pak.dynasite.org/Nestimate/): dynamic,
  probabilistic, and higher-order network analysis.
- [htna](https://pak.dynasite.org/htna/): heterogeneous transition
  network analysis.
- [codyna](https://pak.dynasite.org/codyna/): complex dynamic systems,
  with sequence patterns, outcomes, and indices
  ([tutorial](https://sonsoles.me/posts/codyna-seq-tutorial/)).
- [cograph](https://pak.dynasite.org/cograph/): analysis and
  visualization of complex networks.
- [transitiontrees](https://pak.dynasite.org/transitiontrees/):
  trajectories and dynamics of variable-length pathways and sequences.
- [lagdynamics](https://pak.dynasite.org/lagdynamics/): lag sequential
  analysis and lag transition networks.
- [VaSSTra](https://pak.dynasite.org/VaSStra/): from variables to
  states, sequences, and trajectories.
- [Snakeplot](https://pak.dynasite.org/Snakeplot/): serpentine plots for
  long timelines and sequential data.

### TNA without code

- [CarmNote TNA](https://carmstore.lacarm.com/#/note/tna): transition
  network analysis in a single HTML file that runs in your browser, with
  no installation and no data leaving your computer
  ([website](https://lacarm.com/CarmNote/tna/),
  [documentation](https://lacarm.com/CarmNote/tna/docs/), [all
  CarmNotes](https://dynasite.org/carmnotes)).
- [Shiny app](https://sonsoleslp.shinyapps.io/tna-app/) for TNA in the
  browser.
- [JTNA](https://sonsoles.me/extra/JTNA.html), a point-and-click module
  for jamovi ([source](https://github.com/sonsoleslp/jTNA)).

## Installation

You can install the most recent stable version of `tna` from
[CRAN](https://cran.r-project.org/package=tna) or the development
version from [GitHub](https://github.com/) by running one of the
following:

``` r

install.packages("tna")

# install.packages("devtools")
# devtools::install_github("sonsoleslp/tna")
```

## Example

Load the package

``` r

library("tna")
```

Example data

``` r

data("group_regulation", package = "tna")
```

Build a Markov model

``` r

tna_model <- tna(group_regulation)
```

``` r

summary(tna_model)
```

| metric                      | value |
|:----------------------------|------:|
| Node Count                  |  9.00 |
| Edge Count                  | 78.00 |
| Network Density             |  1.00 |
| Mean Distance               |  0.05 |
| Mean Out-Strength           |  1.00 |
| SD Out-Strength             |  0.00 |
| Mean In-Strength            |  1.00 |
| SD In-Strength              |  0.81 |
| Mean Out-Degree             |  8.67 |
| SD Out-Degree               |  0.71 |
| Centralization (Out-Degree) |  0.02 |
| Centralization (In-Degree)  |  0.02 |
| Reciprocity                 |  0.99 |

Plot the transition network

``` r

plot(tna_model) 
#> Registered S3 method overwritten by 'cograph':
#>   method             from
#>   plot.tna_bootstrap tna
```

![](reference/figures/README-tnaplot-1.svg) Calculate the centrality
measures

``` r

cent <- centralities(tna_model)
```

| state | OutStrength | InStrength | ClosenessIn | ClosenessOut | Closeness | Betweenness | BetweennessRSP | Diffusion | Clustering | PageRank |
|:--:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| adapt | 1.000 | 0.345 | 0.008 | 0.015 | 0.025 | 1.000 | 1.000 | 1.000 | 0.337 | 0.039 |
| cohesion | 0.973 | 0.812 | 0.014 | 0.012 | 0.027 | 0.000 | 19.000 | 0.820 | 0.300 | 0.084 |
| consensus | 0.918 | 2.667 | 0.035 | 0.013 | 0.038 | 30.000 | 103.000 | 0.559 | 0.161 | 0.253 |
| coregulate | 0.977 | 0.567 | 0.016 | 0.015 | 0.021 | 0.000 | 27.000 | 0.791 | 0.306 | 0.095 |
| discuss | 0.805 | 1.188 | 0.020 | 0.013 | 0.027 | 16.000 | 53.000 | 0.543 | 0.240 | 0.139 |
| emotion | 0.923 | 0.894 | 0.014 | 0.012 | 0.023 | 5.000 | 36.000 | 0.754 | 0.290 | 0.117 |
| monitor | 0.982 | 0.346 | 0.008 | 0.014 | 0.019 | 0.000 | 11.000 | 0.795 | 0.289 | 0.063 |
| plan | 0.626 | 1.194 | 0.027 | 0.012 | 0.027 | 9.000 | 61.000 | 0.000 | 0.287 | 0.167 |
| synthesis | 1.000 | 0.192 | 0.010 | 0.016 | 0.024 | 7.000 | 3.000 | 0.998 | 0.359 | 0.043 |

Plot the centrality measures

``` r

plot(cent, ncol = 3)
```

![](reference/figures/README-centralitiesplot-1.svg)

Estimate centrality stability

``` r

estimate_centrality_stability(tna_model)
#> Centrality Stability Coefficients
#> 
#>  InStrength OutStrength Betweenness 
#>         0.9         0.9         0.9
```

Identify and plot communities

``` r

coms <- communities(tna_model)
plot(coms)
```

![](reference/figures/README-unnamed-chunk-12-1.svg)

Find and plot cliques

``` r

cqs <- cliques(tna_model, threshold = 0.12)
plot(cqs)
```

![](reference/figures/README-unnamed-chunk-14-1.svg)

Compare high achievers (first 1000) with low achievers (last 1000)

``` r

tna_model_start_high <- tna(head(group_regulation, 1000))
tna_model_start_low <- tna(tail(group_regulation, 1000))
set.seed(1)
comparison <- permutation_test(
  tna_model_start_high, 
  tna_model_start_low,
  measures = c("InStrength")
)
```

Simple comparison vs. permutation test comparison

``` r

plot_compare(tna_model_start_high, tna_model_start_low)
plot(comparison)
```

![](reference/figures/README-unnamed-chunk-16-1.svg)

Compare centralities

``` r

summary(comparison, what = "centralities")
```

| state      | centrality | diff_true | effect_size |     p_value |
|:-----------|:-----------|----------:|------------:|------------:|
| adapt      | InStrength |     -0.24 |       -6.45 | 0.000999001 |
| cohesion   | InStrength |      0.02 |        0.34 | 0.738261738 |
| consensus  | InStrength |      0.54 |        7.78 | 0.000999001 |
| coregulate | InStrength |     -0.25 |       -7.77 | 0.000999001 |
| discuss    | InStrength |     -0.09 |       -1.92 | 0.060939061 |
| emotion    | InStrength |      0.19 |        4.03 | 0.000999001 |
| monitor    | InStrength |     -0.09 |       -3.41 | 0.000999001 |
| plan       | InStrength |      0.12 |        2.69 | 0.004995005 |
| synthesis  | InStrength |     -0.05 |       -3.33 | 0.001998002 |

# Papers using TNA

- Saqr, M., Lopez-Pernas, S., Tormanen, T., Kaliisa, R., Misiejuk, K., &
  Tikka, S. (2025). Transition Network Analysis: A Novel Framework for
  Modeling, Visualizing, and Identifying the Temporal Patterns of
  Learners and Learning Processes. Proceedings of the 15th International
  Learning Analytics and Knowledge Conference (LAK ’25), 351–361. ACM.
  <https://doi.org/10.1145/3706468.3706513>
- Tikka, S., Lopez-Pernas, S., & Saqr, M. (2025). tna: An R Package for
  Transition Network Analysis. Applied Psychological Measurement (online
  ahead of print). <doi:10.1177/01466216251348840>
- López-Pernas, S., Misiejuk, K., Kaliisa, R., & Saqr, M. (2025).
  Capturing the process of students’ AI interactions when creating and
  learning complex network structures. IEEE Transactions on Learning
  Technologies, 1–13. <https://doi.org/10.1109/tlt.2025.3568599>
- Törmänen, T., Saqr, M., López-Pernas, S., Mänty, K., Suoraniemi, J.,
  Heikkala, N., & Järvenoja, H. (2025). Emotional dynamics and
  regulation in collaborative learning. Learning and Instruction,
  100, 102188. <https://doi.org/10.1016/j.learninstruc.2025.102188>
- López-Pernas, S., Misiejuk, K., Oliveira, E., & Saqr, M. (2025). The
  dynamics of the self-regulation process in student-AI interactions:
  The case of problem-solving in programming education. Proceedings of
  the 25th Koli Calling International Conference on Computing Education
  Research, 1–12. <https://doi.org/10.1145/3769994.3770043>
- Misiejuk, K., Kaliisa, R., Lopez-Pernas, S., & Saqr, M. (2026).
  Expanding the Quantitative Ethnography Toolkit with Transition Network
  Analysis: Exploring Methodological Synergies and Boundaries. In
  Advances in Quantitative Ethnography. ICQE 2025, CCIS vol. 2677.
  Springer. <https://doi.org/10.1007/978-3-032-12229-2_10>
- Lopez-Pernas, S., Misiejuk, K., Tikka, S., & Saqr, M. (2026). Role
  Dynamics in Student-AI Collaboration: A Heterogeneous Transition
  Network Analysis Approach. SSRN preprint.
  <https://doi.org/10.2139/ssrn.6082190>
