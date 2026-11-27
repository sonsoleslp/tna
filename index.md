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

Six in-depth tutorials cover the main features of `tna`. Each one is an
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
6.  [Transition network analysis of nested data with the tna R package:
    Resampling, permutation, and mosaic tests that respect the
    nesting](https://pak.dynasite.org/tna/articles/tna-nested-data.html)
    · [PDF](https://pak.dynasite.org/tna/pdf/tna-nested-data.pdf) ·
    [doi:10.5281/zenodo.24608489](https://doi.org/10.5281/zenodo.24608489)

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

``` R
#> <environment: namespace:cograph>
```

``` r

library("tna")
```

### Prepare the data

[`prepare_data()`](https://sonsoles.me/tna/reference/prepare_data.md)
turns an event log into sequences, here one sequence per student ordered
by time.

``` r

prepared <- prepare_data(
  group_regulation_long,
  action = "Action",
  actor = "Actor",
  time = "Time"
)
```

``` r

plot_sequences(prepared, type = "distribution")
```

![](reference/figures/README-sequences-1.svg)

### Build and plot the network

``` r

model <- tna(prepared)
plot(model, minimum = 0.05)
```

![](reference/figures/README-network-1.svg)

### Validate the edges

[`bootstrap()`](https://sonsoles.me/tna/reference/bootstrap.md)
resamples the sequences and keeps the edges that are stable across the
resamples.

``` r

set.seed(265)
boot <- bootstrap(model, iter = 1000)
plot(boot)
```

![](reference/figures/README-bootstrap-1.svg)

### Centralities and their stability

``` r

cent <- centralities(model)
plot(cent, ncol = 3)
```

![](reference/figures/README-centralities-1.svg)

[`estimate_cs()`](https://sonsoles.me/tna/reference/estimate_centrality_stability.md)
drops cases to test whether the centrality ranking holds.

``` r

set.seed(265)
stability <- estimate_cs(model)
stability
#> Centrality Stability Coefficients
#> 
#>  InStrength OutStrength Betweenness 
#>         0.9         0.9         0.9
plot(stability)
```

![](reference/figures/README-stability-1.svg)

### Communities and cliques

``` r

plot(communities(model))
```

![](reference/figures/README-communities-1.svg)

``` r

plot(cliques(model, size = 3, threshold = 0.05))
```

![](reference/figures/README-cliques-1.svg)![](reference/figures/README-cliques-2.svg)![](reference/figures/README-cliques-3.svg)

### Compare groups

[`group_model()`](https://sonsoles.me/tna/reference/group_model.md)
builds one network per group, here high and low achievers.

``` r

groups <- group_model(prepared, group = "Achiever")
plot(groups, minimum = 0.05)
```

![](reference/figures/README-groups-1.svg)![](reference/figures/README-groups-2.svg)

[`permutation_test()`](https://sonsoles.me/tna/reference/permutation_test.md)
tests every edge and centrality difference between the groups.

``` r

set.seed(265)
permutation <- permutation_test(
  groups,
  iter = 1000,
  measures = c("InStrength", "OutStrength")
)
plot(permutation, minimum = 0.01)
```

![](reference/figures/README-permutation-1.svg)

[`plot_mosaic()`](https://sonsoles.me/tna/reference/plot_mosaic.md)
shows which states each group uses more than expected. The students work
in teams, so `actor = "Group"` adjusts the test for the nesting;
[`mosaic_test()`](https://sonsoles.me/tna/reference/mosaic_test.md)
gives the other tests that allow for it.

``` r

plot_mosaic(groups, actor = "Group")
```

![](reference/figures/README-mosaic-1.svg)

The [tutorials](#tutorials) cover each step in depth, together with
sequence clustering, model comparison, and the other model types
(frequency, co-occurrence, and attention TNA).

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
