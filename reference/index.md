# Package index

## Basic functions

- [`tna-package`](https://sonsoles.me/tna/reference/tna-package.md) :

  The `tna` Package.

- [`build_model()`](https://sonsoles.me/tna/reference/build_model.md)
  [`tna()`](https://sonsoles.me/tna/reference/build_model.md)
  [`ftna()`](https://sonsoles.me/tna/reference/build_model.md)
  [`ctna()`](https://sonsoles.me/tna/reference/build_model.md)
  [`atna()`](https://sonsoles.me/tna/reference/build_model.md)
  [`tsn()`](https://sonsoles.me/tna/reference/build_model.md) : Build a
  Transition Network Analysis Model

- [`print(`*`<tna>`*`)`](https://sonsoles.me/tna/reference/print.tna.md)
  :

  Print a `tna` Object

- [`summary(`*`<tna>`*`)`](https://sonsoles.me/tna/reference/summary.tna.md)
  : Calculate Summary of Network Metrics for a Transition Network

- [`plot(`*`<tna>`*`)`](https://sonsoles.me/tna/reference/plot.tna.md) :
  Plot a Transition Network Analysis Model

- [`hist(`*`<tna>`*`)`](https://sonsoles.me/tna/reference/hist.tna.md) :
  Plot a Histogram of Edge Weights in the Network

- [`sna()`](https://sonsoles.me/tna/reference/sna.md) : Build a Social
  Network Analysis Model

- [`print(`*`<summary.tna>`*`)`](https://sonsoles.me/tna/reference/print.summary.tna.md)
  : Print a TNA Summary

- [`plot_frequencies()`](https://sonsoles.me/tna/reference/plot_frequencies.md)
  : Plot the Frequency Distribution of States

- [`plot_frequencies(`*`<group_tna>`*`)`](https://sonsoles.me/tna/reference/plot_frequencies.group_tna.md)
  : Plot the Frequency Distribution of States

- [`plot_mosaic()`](https://sonsoles.me/tna/reference/plot_mosaic.md) :
  Create a Mosaic Plot of Transitions or Events

- [`plot_mosaic(`*`<tna_data>`*`)`](https://sonsoles.me/tna/reference/plot_mosaic.tna_data.md)
  : Plot State Frequencies as a Mosaic Between Two Groups

- [`plot_associations()`](https://sonsoles.me/tna/reference/plot_associations.md)
  : Plot an Association Network

- [`print(`*`<group_tna>`*`)`](https://sonsoles.me/tna/reference/print.group_tna.md)
  :

  Print a `group_tna` Object

- [`plot(`*`<group_tna>`*`)`](https://sonsoles.me/tna/reference/plot.group_tna.md)
  : Plot a Grouped Transition Network Analysis Model

- [`summary(`*`<group_tna>`*`)`](https://sonsoles.me/tna/reference/summary.group_tna.md)
  : Calculate Summary of Network Metrics for a grouped Transition
  Network

- [`hist(`*`<group_tna>`*`)`](https://sonsoles.me/tna/reference/hist.group_tna.md)
  :

  Plot a Histogram of Edge Weights for a `group_tna` Object.

- [`plot_mosaic(`*`<group_tna>`*`)`](https://sonsoles.me/tna/reference/plot_mosaic.group_tna.md)
  : Plot State Frequencies as a Mosaic Between Two Groups

- [`mosaic_test()`](https://sonsoles.me/tna/reference/mosaic_test.md) :
  Test the Association of a Mosaic, With and Without Nesting

- [`print(`*`<summary.group_tna>`*`)`](https://sonsoles.me/tna/reference/print.summary.group_tna.md)
  : Print a Summary of a Grouped Transition Network Analysis Model

- [`plot_sequences()`](https://sonsoles.me/tna/reference/plot_sequences.md)
  : Create a Sequence Index Plot or a Distribution Plot

## Importing/generating data

- [`import_data()`](https://sonsoles.me/tna/reference/import_data.md) :
  Import Wide Format Sequence Data as Long Format Sequence Data

- [`import_onehot()`](https://sonsoles.me/tna/reference/import_onehot.md)
  : Import One-Hot Data

- [`prepare_data()`](https://sonsoles.me/tna/reference/prepare_data.md)
  : Compute User Sessions from Event Data

- [`print(`*`<tna_data>`*`)`](https://sonsoles.me/tna/reference/print.tna_data.md)
  : Print a TNA Data Object

- [`random_tna()`](https://sonsoles.me/tna/reference/random_tna.md) :
  Build a Random Transition Network Analysis Model

- [`random_group_tna()`](https://sonsoles.me/tna/reference/random_group_tna.md)
  : Build a Random Group Transition Network Analysis Model

- [`random_tna_mmm()`](https://sonsoles.me/tna/reference/random_tna_mmm.md)
  : Build a Random Mixture Markov Model Object

- [`list_random_state_pools()`](https://sonsoles.me/tna/reference/list_random_state_pools.md)
  :

  List Built-in Label Pools for
  [`random_tna()`](https://sonsoles.me/tna/reference/random_tna.md)

- [`simulate()`](https://sonsoles.me/tna/reference/simulate.md) :

  Simulate Method (Re-export of
  [stats::simulate](https://rdrr.io/r/stats/simulate.html))

- [`simulate(`*`<tna>`*`)`](https://sonsoles.me/tna/reference/simulate.tna.md)
  : Simulate Data from a Transition Network Analysis Model

- [`simulate(`*`<group_tna>`*`)`](https://sonsoles.me/tna/reference/simulate.group_tna.md)
  : Simulate Data from a Group Transition Network Analysis Model

## Centralities

- [`centralities()`](https://sonsoles.me/tna/reference/centralities.md)
  : Calculate Centrality Measures for a Transition Matrix
- [`betweenness_network()`](https://sonsoles.me/tna/reference/betweenness_network.md)
  : Build and Visualize a Network with Edge Betweenness
- [`print(`*`<tna_centralities>`*`)`](https://sonsoles.me/tna/reference/print.tna_centralities.md)
  : Print Centrality Measures
- [`plot(`*`<tna_centralities>`*`)`](https://sonsoles.me/tna/reference/plot.tna_centralities.md)
  : Plot Centrality Measures
- [`print(`*`<group_tna_centralities>`*`)`](https://sonsoles.me/tna/reference/print.group_tna_centralities.md)
  : Print Centrality Measures
- [`plot(`*`<group_tna_centralities>`*`)`](https://sonsoles.me/tna/reference/plot.group_tna_centralities.md)
  : Plot Centrality Measures

## Communities

- [`communities()`](https://sonsoles.me/tna/reference/communities.md) :
  Community Detection for Transition Networks
- [`print(`*`<tna_communities>`*`)`](https://sonsoles.me/tna/reference/print.tna_communities.md)
  : Print Detected Communities
- [`plot(`*`<tna_communities>`*`)`](https://sonsoles.me/tna/reference/plot.tna_communities.md)
  : Plot Communities
- [`print(`*`<group_tna_communities>`*`)`](https://sonsoles.me/tna/reference/print.group_tna_communities.md)
  : Print Detected Communities
- [`plot(`*`<group_tna_communities>`*`)`](https://sonsoles.me/tna/reference/plot.group_tna_communities.md)
  : Plot Detected Communities

## Cliques

- [`cliques()`](https://sonsoles.me/tna/reference/cliques.md) : Identify
  Cliques in a Transition Network
- [`print(`*`<tna_cliques>`*`)`](https://sonsoles.me/tna/reference/print.tna_cliques.md)
  : Print Found Cliques of a TNA Network
- [`plot(`*`<tna_cliques>`*`)`](https://sonsoles.me/tna/reference/plot.tna_cliques.md)
  : Plot Cliques of a TNA Network
- [`print(`*`<group_tna_cliques>`*`)`](https://sonsoles.me/tna/reference/print.group_tna_cliques.md)
  : Print Found Cliques
- [`plot(`*`<group_tna_cliques>`*`)`](https://sonsoles.me/tna/reference/plot.group_tna_cliques.md)
  : Plot Found Cliques

## Clusters

- [`cluster_data()`](https://sonsoles.me/tna/reference/cluster_data.md)
  [`cluster_sequences()`](https://sonsoles.me/tna/reference/cluster_data.md)
  : Clustering via Dissimilarity Matrix based on String Distances
- [`mmm_stats()`](https://sonsoles.me/tna/reference/mmm_stats.md) :
  Retrieve Statistics from a Mixture Markov Model (MMM)
- [`print(`*`<tna_clustering>`*`)`](https://sonsoles.me/tna/reference/print.tna_clustering.md)
  : Print the Results of Clustering

## Comparison

- [`compare()`](https://sonsoles.me/tna/reference/compare.md) : Compare
  Two Matrices or TNA Models with Comprehensive Metrics
- [`compare(`*`<group_tna>`*`)`](https://sonsoles.me/tna/reference/compare.group_tna.md)
  : Compare Grouped TNA Models with Comprehensive Metrics
- [`compare_sequences()`](https://sonsoles.me/tna/reference/compare_sequences.md)
  : Compare Sequences Between Groups
- [`print(`*`<tna_comparison>`*`)`](https://sonsoles.me/tna/reference/print.tna_comparison.md)
  : Print Comparison Results
- [`print(`*`<tna_sequence_comparison>`*`)`](https://sonsoles.me/tna/reference/print.tna_sequence_comparison.md)
  : Print a Comparison of Sequences
- [`plot_compare()`](https://sonsoles.me/tna/reference/plot_compare.md)
  : Plot the Difference Network Between Two Models
- [`plot_compare(`*`<group_tna>`*`)`](https://sonsoles.me/tna/reference/plot_compare.group_tna.md)
  : Plot the Difference Network Between Two Groups
- [`plot(`*`<tna_comparison>`*`)`](https://sonsoles.me/tna/reference/plot.tna_comparison.md)
  : Plot the Comparison of Two TNA Models or Matrices
- [`plot(`*`<tna_sequence_comparison>`*`)`](https://sonsoles.me/tna/reference/plot.tna_sequence_comparison.md)
  : Plot a Sequence Comparison

## Validation

- [`permutation_test()`](https://sonsoles.me/tna/reference/permutation_test.md)
  : Compare Two Networks from Sequence Data using a Permutation Test

- [`permutation_test(`*`<group_tna>`*`)`](https://sonsoles.me/tna/reference/permutation_test.group_tna.md)
  : Compare Networks using a Permutation Test

- [`print(`*`<tna_permutation>`*`)`](https://sonsoles.me/tna/reference/print.tna_permutation.md)
  : Print Permutation Test Results

- [`print(`*`<group_tna_permutation>`*`)`](https://sonsoles.me/tna/reference/print.group_tna_permutation.md)
  : Print Permutation Test Results

- [`plot(`*`<tna_permutation>`*`)`](https://sonsoles.me/tna/reference/plot.tna_permutation.md)
  : Plot the Significant Differences from a Permutation Test

- [`plot(`*`<group_tna_permutation>`*`)`](https://sonsoles.me/tna/reference/plot.group_tna_permutation.md)
  : Plot Permutation Test Results

- [`print(`*`<tna_bootstrap>`*`)`](https://sonsoles.me/tna/reference/print.tna_bootstrap.md)
  : Print Bootstrap Results

- [`print(`*`<summary.tna_bootstrap>`*`)`](https://sonsoles.me/tna/reference/print.summary.tna_bootstrap.md)
  : Print a Bootstrap Summary

- [`print(`*`<summary.group_tna_bootstrap>`*`)`](https://sonsoles.me/tna/reference/print.summary.group_tna_bootstrap.md)
  : Print a Bootstrap Summary for a Grouped Transition Network Model

- [`print(`*`<tna_stability>`*`)`](https://sonsoles.me/tna/reference/print.tna_stability.md)
  : Print Centrality Stability Results

- [`plot(`*`<tna_stability>`*`)`](https://sonsoles.me/tna/reference/plot.tna_stability.md)
  : Plot Centrality Stability Results

- [`print(`*`<group_tna_bootstrap>`*`)`](https://sonsoles.me/tna/reference/print.group_tna_bootstrap.md)
  :

  Print `group_tna` Bootstrap Results

- [`print(`*`<group_tna_stability>`*`)`](https://sonsoles.me/tna/reference/print.group_tna_stability.md)
  : Print Centrality Stability Results

- [`plot(`*`<group_tna_stability>`*`)`](https://sonsoles.me/tna/reference/plot.group_tna_stability.md)
  : Plot Centrality Stability Results

- [`estimate_cs()`](https://sonsoles.me/tna/reference/estimate_centrality_stability.md)
  [`estimate_centrality_stability()`](https://sonsoles.me/tna/reference/estimate_centrality_stability.md)
  : Estimate Centrality Stability

- [`prune()`](https://sonsoles.me/tna/reference/prune.md) : Prune a
  Transition Network based on Transition Probabilities

- [`deprune()`](https://sonsoles.me/tna/reference/deprune.md) : Restore
  a Pruned Transition Network Analysis Model

- [`reprune()`](https://sonsoles.me/tna/reference/reprune.md) : Restore
  Previous Pruning of a Transition Network Analysis Model

- [`pruning_details()`](https://sonsoles.me/tna/reference/pruning_details.md)
  : Print Detailed Information on the Pruning Results

- [`bootstrap()`](https://sonsoles.me/tna/reference/bootstrap.md) :
  Bootstrap Transition Networks from Sequence Data

- [`bootstrap_cliques()`](https://sonsoles.me/tna/reference/bootstrap_cliques.md)
  : Bootstrap Cliques of Transition Networks from Sequence Data

- [`plot(`*`<tna_bootstrap>`*`)`](https://sonsoles.me/tna/reference/plot.tna_bootstrap.md)
  : Plot a Bootstrapped Transition Network Analysis Model

- [`plot(`*`<group_tna_bootstrap>`*`)`](https://sonsoles.me/tna/reference/plot.group_tna_bootstrap.md)
  : Plot a Bootstrapped Grouped Transition Network Analysis Model

- [`summary(`*`<tna_bootstrap>`*`)`](https://sonsoles.me/tna/reference/summary.tna_bootstrap.md)
  : Summarize Bootstrap Results

- [`summary(`*`<group_tna_bootstrap>`*`)`](https://sonsoles.me/tna/reference/summary.group_tna_bootstrap.md)
  : Summarize Bootstrap Results for a Grouped Transition Network

- [`reliability()`](https://sonsoles.me/tna/reference/reliability.md) :
  Assess Model Reliability

- [`print(`*`<tna_reliability>`*`)`](https://sonsoles.me/tna/reference/print.tna_reliability.md)
  : Print Reliability Analysis Results

- [`plot(`*`<tna_reliability>`*`)`](https://sonsoles.me/tna/reference/plot.tna_reliability.md)
  : Plot Reliability Analysis Results

- [`summary(`*`<tna_reliability>`*`)`](https://sonsoles.me/tna/reference/summary.tna_reliability.md)
  : Summarize Split-Half Reliability Results

- [`markov_order()`](https://sonsoles.me/tna/reference/markov_order.md)
  : Test the Markov Order of Sequence Data

- [`print(`*`<tna_markov_order>`*`)`](https://sonsoles.me/tna/reference/print.tna_markov_order.md)
  [`print(`*`<group_tna_markov_order>`*`)`](https://sonsoles.me/tna/reference/print.tna_markov_order.md)
  : Print the Results of a Markov Order Test

- [`summary(`*`<tna_markov_order>`*`)`](https://sonsoles.me/tna/reference/summary.tna_markov_order.md)
  [`summary(`*`<group_tna_markov_order>`*`)`](https://sonsoles.me/tna/reference/summary.tna_markov_order.md)
  : Summarize a Markov Order Test

- [`print(`*`<summary.tna_markov_order>`*`)`](https://sonsoles.me/tna/reference/print.summary.tna_markov_order.md)
  : Print a Summary of a Markov Order Test

- [`plot(`*`<tna_markov_order>`*`)`](https://sonsoles.me/tna/reference/plot.tna_markov_order.md)
  [`plot(`*`<group_tna_markov_order>`*`)`](https://sonsoles.me/tna/reference/plot.tna_markov_order.md)
  : Plot the Results of a Markov Order Test

- [`summary(`*`<tna_permutation>`*`)`](https://sonsoles.me/tna/reference/summary.tna_permutation.md)
  [`summary(`*`<group_tna_permutation>`*`)`](https://sonsoles.me/tna/reference/summary.tna_permutation.md)
  : Summarize Permutation Test Results

- [`summary(`*`<tna_stability>`*`)`](https://sonsoles.me/tna/reference/summary.tna_stability.md)
  [`summary(`*`<group_tna_stability>`*`)`](https://sonsoles.me/tna/reference/summary.tna_stability.md)
  : Summarize Case-Dropping Stability Results

## Groups

- [`group_model()`](https://sonsoles.me/tna/reference/group_model.md)
  [`group_tna()`](https://sonsoles.me/tna/reference/group_model.md)
  [`group_ftna()`](https://sonsoles.me/tna/reference/group_model.md)
  [`group_ctna()`](https://sonsoles.me/tna/reference/group_model.md)
  [`group_atna()`](https://sonsoles.me/tna/reference/group_model.md) :
  Build a Grouped Transition Network Analysis Model
- [`rename_groups()`](https://sonsoles.me/tna/reference/rename_groups.md)
  : Rename Groups

## Helpers

- [`as.igraph(`*`<group_tna>`*`)`](https://sonsoles.me/tna/reference/as.igraph.group_tna.md)
  :

  Coerce a Specific Group from a `group_tna` Object into an `igraph`
  Object.

- [`as.igraph(`*`<matrix>`*`)`](https://sonsoles.me/tna/reference/as.igraph.matrix.md)
  :

  Coerce a Weight Matrix into an `igraph` Object.

- [`as.igraph(`*`<tna>`*`)`](https://sonsoles.me/tna/reference/as.igraph.tna.md)
  :

  Coerce a `tna` Object into an `igraph` Object.

## Datasets

- [`engagement`](https://sonsoles.me/tna/reference/engagement.md) :
  Example Data on Student Engagement

- [`engagement_mmm`](https://sonsoles.me/tna/reference/engagement_mmm.md)
  :

  Example Mixture Markov Model Object for the `engagement` Data

- [`group_regulation`](https://sonsoles.me/tna/reference/group_regulation.md)
  : Example Wide Data on Group Regulation

- [`group_regulation_long`](https://sonsoles.me/tna/reference/group_regulation_long.md)
  : Example Long Data on Group Regulation
