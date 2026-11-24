#' Print a TNA Summary
#'
#' @export
#' @family basic
#' @param x A `summary.tna` object.
#' @param ... Ignored.
#' @return A `summary.tna` object (invisibly) containing the TNA model network
#' metrics and values.
#' @examples
#' model <- tna(group_regulation)
#' print(summary(model))
#'
print.summary.tna <- function(x, ...) {
  NextMethod(generic = "print", object = x, ...)
}

#' Print a Bootstrap Summary
#'
#' @export
#' @family validation
#' @param x A `summary.tna_bootstrap` object.
#' @param ... Arguments passed to the generic `print` method.
#' @return A `summary.tna_bootstrap` object (invisibly) containing the weight,
#' estimated p-value and confidence interval of each edge.
#' @examples
#' model <- tna(group_regulation)
#' # Small number of iterations for CRAN
#' boot <- bootstrap(model, iter = 10)
#' print(summary(boot))
#'
print.summary.tna_bootstrap <- function(x, ...) {
  NextMethod(generic = "print", object = x, ...)
}

#' Print a `tna` Object
#'
#' @export
#' @family basic
#' @param x A `tna` object.
#' @param generic A `logical` value. If `TRUE`, use generic print method
#' instead. Defaults to `FALSE`.
#' @param ... Additional arguments passed to the generic `print` methods.
#' @return The `tna` object passed as argument `x` (invisibly).
#' @examples
#' model <- tna(group_regulation)
#' print(model)
#'
print.tna <- function(x, generic = FALSE, ...) {
  check_missing(x)
  check_class(x, "tna")
  check_flag(generic)
  if (generic) {
    NextMethod(generic = "print", object = x, ...)
    return()
  }
  type <- attr(x, "type")
  mat_type <- switch(type,
    `relative` = "Transition Probability",
    `frequency` = "Transition Frequency",
    `co-occurrence` = "Co-occurrence",
    `n-gram` = "N-gram Transition",
    `gap` = "Gap-allowed Transition",
    `window` = "Sliding Window Transition",
    `betweenness` = "Edge Betweenness",
    "Edge Weight"
  )
  cat("State Labels : \n\n")
  cat("  ", paste(x$labels, collapse = ", "), "\n")
  cat("\n", mat_type, " Matrix :\n\n", sep = "")
  print(x$weights, ...)
  if (!is.null(x$inits)) {
    inits <- stats::setNames(x$inits, x$labels)
    cat("\nInitial Probabilities : \n\n", sep = "")
    print(inits, ...)
  }
  invisible(x)
}

#' Print Bootstrap Results
#'
#' @export
#' @family validation
#' @param x A `tna_bootstrap` object.
#' @param digits An `integer` giving the minimal number of
#' *significant* digits to print.
#' @param type A `character` vector giving the type of edges to print.
#' The default option `"both"` prints both statistically significant and
#' non-significant edges, `"sig"` prints only significant edges, and `"nonsig"`
#' prints only the non-significant edges.
#' @param ... Ignored.
#' @return `x` (invisibly).
#' @examples
#' model <- tna(group_regulation)
#' # Small number of iterations for CRAN
#' boot <- bootstrap(model, iter = 10)
#' print(boot)
#'
print.tna_bootstrap <- function(x, digits = getOption("digits"),
                                type = "both", ...) {
  check_missing(x)
  check_class(x, "tna_bootstrap")
  check_values(digits)
  type <- check_match(type, c("both", "sig", "nonsig"))
  sig <- x$summary$sig
  edges <- x$summary |>
    dplyr::select(!sig)
  if (any(sig) && type %in% c("both", "sig")) {
    cat("Significant Edges\n\n")
    print(edges[which(sig), ], digits = digits)
  }
  if (any(sig) && any(!sig) && type == "both") {
    cat("\n")
  }
  if (any(!sig) && type %in% c("both", "nonsig")) {
    cat("Non-significant Edges\n\n")
    print(edges[which(!sig), ], digits = digits)
  }
  invisible(x)
}

#' Print Centrality Measures
#'
#' @export
#' @family centralities
#' @param x A `tna_centralities` object.
#' @param ... Ignored.
#' @return `x` (invisibly).
#' @examples
#' model <- tna(group_regulation)
#' cm <- centralities(model)
#' print(cm)
#'
print.tna_centralities <- function(x, ...) {
  NextMethod(generic = "print", object = x, ...)
}

#' Print Detected Communities
#'
#' @export
#' @family communities
#' @param x A `tna_communities` object.
#' @param ... Additional arguments passed to the generic `print` method.
#' @return `x` (invisibly).
#' @examples
#' model <- tna(group_regulation)
#' comm <- communities(model)
#' print(comm)
#'
print.tna_communities <- function(x, ...) {
  check_missing(x)
  check_class(x, "tna_communities")
  cat("Number of communities found by each algorithm\n\n")
  print(x$counts, ...)
  cat("\nCommunity assignments\n\n")
  print(x$assignments, ...)
  invisible(x)
}

#' Print Comparison Results
#'
#' @export
#' @family comparison
#' @param x A `tna_comparison` object.
#' @param ... Additional arguments passed to the tibble `print` method.
#' @return `x` (invisibly).
#' @examples
#' model_x <- tna(head(group_regulation, 200))
#' model_y <- tna(tail(group_regulation, 200))
#' comp <- compare(model_x, model_y)
#' print(comp)
#'
print.tna_comparison <- function(x, ...) {
  check_missing(x)
  check_class(x, "tna_comparison")
  cat("Edge difference metrics\n")
  print(tibble::as_tibble(x$edge_metrics), ...)
  cat("\nSummary metrics of differences\n")
  print(x$summary_metrics, ...)
  cat("\nNetwork metrics\n")
  print(tibble::as_tibble(x$network_metrics), ...)
  if (!is.null(x$centrality_differences)) {
    cat("\nCentrality differences\n")
    print(x$centrality_differences, ...)
  }
  if (!is.null(x$centrality_correlations)) {
    cat("\nCentrality correlations\n")
    print(x$centrality_correlations, ...)
  }
  invisible(x)
}

#' Print Found Cliques of a TNA Network
#'
#' @export
#' @family cliques
#' @param x A `tna_cliques` object.
#' @param n An `integer` defining the maximum number of cliques to show.
#' The default is `6`.
#' @param first An `integer` giving the index of the first clique to show.
#' The default index is `1`.
#' @param digits An `integer` giving the minimal number of
#' *significant* digits to print.
#' @param ... Ignored.
#' @return `x` (invisibly).
#' @examples
#' model <- tna(group_regulation)
#' cliq <- cliques(model, size = 2)
#' print(cliq)
#'
print.tna_cliques <- function(x, n = 6, first = 1,
                              digits = getOption("digits"), ...) {
  check_missing(x)
  check_class(x, "tna_cliques")
  n_cliques <- length(x$weights)
  size <- attr(x, "size")
  if (n_cliques == 0) {
    cat("No ", attr(x, "size"), "-cliques were found in the network.", sep = "")
    return(invisible(x))
  }
  check_values(n, strict = TRUE)
  check_values(first, strict = TRUE)
  check_values(digits)
  n <- min(n, n_cliques)
  threshold <- attr(x, "threshold")
  cluster <- attr(x, "cluster")
  cat(
    "Number of ", size, "-cliques = ", n_cliques, " ",
    "(weight threshold = ", threshold, ")\n",
    sep = ""
  )
  max_cliques <- min(first + n - 1L, n_cliques)
  cat(
    "Showing ", max_cliques, " cliques starting from clique number ", first,
    sep = ""
  )
  cat("\n")
  for (i in seq(first, max_cliques)) {
    cat("\nClique ", i, "\n", sep = "")
    print(x$weights[[i]], digits = digits)
  }
  invisible(x)
}

#' Print a TNA Data Object
#'
#' @export
#' @family data
#' @param x A `tna_data` object.
#' @param data A `character` string that defines the data to be printed
#' as a tibble. Accepts either `"sequence"` (default) for wide format sequence
#' data, `"meta"`, for the wide format metadata, or `"long"` for the long
#' format data.
#' @param ... Arguments passed to the tibble `print` method.
#' @return `x` (invisibly).
#' @examples
#' res <- prepare_data(
#'   group_regulation_long, action = "Action", actor = "Actor", time = "Time"
#' )
#' print(res, data = "sequence")
#' print(res, data = "meta")
#' print(res, data = "long")
#'
print.tna_data <- function(x, data = "sequence", ...) {
  check_missing(x)
  check_class(x, "tna_data")
  data <- check_match(data, c("sequence", "meta", "long", "names"))
  idx <- paste0(data, "_data")
  print(x[[idx]])
}

#' Print Centrality Stability Results
#'
#' @export
#' @family validation
#' @param x A `tna_stability` object.
#' @param ... Additional arguments passed to the generic `print` method.
#' @return `x` (invisibly).
#' @examples
#' model <- tna(group_regulation)
#' # Small number of iterations and drop proportions for CRAN
#' cs <- estimate_cs(
#'   model,
#'   measures = c("InStrength", "OutStrength"),
#'   drop_prop = seq(0.3, 0.9, by = 0.2),
#'   iter = 10
#' )
#' print(cs)
#'
print.tna_stability <- function(x, ...) {
  check_missing(x)
  check_class(x, "tna_stability")
  cs_coefs <- unlist(lapply(x, "[[", "cs_coefficient"))
  names(cs_coefs) <- names(x)
  cat(
    ifelse_(
      "Edges" %in% names(x),
      "Centrality and Edge Stability Coefficients\n\n",
      "Centrality Stability Coefficients\n\n"
    )
  )
  print(cs_coefs, ...)
  invisible(x)
}

#' Print Permutation Test Results
#'
#' @export
#' @family validation
#' @param x A `tna_permutation` object.
#' @param ... Additional arguments passed to the `tibble` print method.
#' @return `x` (invisibly).
#' @examples
#' model_x <- tna(head(group_regulation, 200))
#' model_y <- tna(tail(group_regulation, 200))
#' # Small number of iterations for CRAN
#' perm <- permutation_test(model_x, model_y, iter = 20)
#' print(perm)
#'
print.tna_permutation <- function(x, ...) {
  check_missing(x)
  check_class(x, "tna_permutation")
  if (!is.null(x$centralities)) {
    cat("Edges\n\n")
  }
  print(tibble::as_tibble(x$edges$stats), ...)
  if (!is.null(x$centralities)) {
    cat("\nCentralities\n\n")
    print(x$centralities$stats, ...)
  }
  invisible(x)
}

#' Print the Results of Clustering
#'
#' @export
#' @family clusters
#' @param x A `tna_clustering` object.
#' @param ... Additional arguments passed to the generic print method.
#' @return `x` (invisibly).
#' @examples
#' data <- data.frame(
#'   T1 = c("A", "B", "A", "C", "A", "B"),
#'   T2 = c("B", "A", "B", "A", "C", "A"),
#'   T3 = c("C", "C", "A", "B", "B", "C")
#' )
#'
#' # PAM clustering with the Hamming distance (the defaults)
#' result <- cluster_sequences(data, k = 2)
#' print(result)
#' 
print.tna_clustering <- function(x, ...) {
  cat("Clustering method:", x$method, "\n")
  cat("Number of clusters:", x$k, "\n")
  cat("Silhouette score:", x$silhouette, "\n")
  cat("Cluster sizes:\n")
  print(x$sizes, ...)
  invisible(x)
}

#' Print a Comparison of Sequences
#'
#' @export
#' @family comparison
#' @param x A `tna_sequence_comparison` object.
#' @param ... Arguments passed to the generic `print` method.
#' @return `x` (invisibly).
#' @examples
#' # A small subset (100 high and 100 low achievers) without the test
#' sequences <- rbind(head(group_regulation, 100), tail(group_regulation, 100))
#' group <- rep(c("High", "Low"), each = 100)
#' comp <- compare_sequences(sequences, group, test = FALSE)
#' print(comp)
#' \donttest{
#' # With the permutation test (small number of iterations for CRAN)
#' sequences <- rbind(head(group_regulation, 500), tail(group_regulation, 500))
#' group <- rep(c("High", "Low"), each = 500)
#' comp <- compare_sequences(sequences, group, sub = 2:3, iter = 20)
#' print(comp)
#' }
#'
print.tna_sequence_comparison <- function(x, ...) {
  NextMethod(generic = "print", object = x, ...)
}

#' Print Reliability Analysis Results
#'
#' @export
#' @family validation
#' @param x A `tna_reliability` object.
#' @param summary_metrics A `character` vector of metrics to display. The
#'   default is `"Mean Abs. Diff."`, `"Median Abs. Diff."`, `"Pearson"`, and
#'   `"Bray-Curtis"`. See [summary.tna_reliability()] for all metrics.
#' @param ... Arguments passed to the generic `print` method.
#' @return `x` (invisibly).
#' @examples
#' # Small number of iterations for CRAN
#' model <- tna(engagement)
#' rel <- reliability(model, iter = 20)
#' print(rel)
#'
print.tna_reliability <- function(x, summary_metrics, ...) {
  summary_metrics <- summary_metrics %m% c(
    "Mean Abs. Diff.",
    "Median Abs. Diff.",
    "Pearson",
    "Bray-Curtis"
  )
  cat("Reliability summary\n")
  sumr <- x$summary |>
    dplyr::filter(!!rlang::sym("metric") %in% summary_metrics) |>
    dplyr::arrange(
      factor(!!rlang::sym("metric"), levels = summary_metrics)
    )
  print(sumr, ...)
}

# Groups ----------------------------------------------------------------

#' Print a `group_tna` Object
#'
#' @export
#' @family basic
#' @param x A `group_tna` object.
#' @param ... Arguments passed to [print.tna()].
#' @return `x` (invisibly).
#' @examples
#' model <- group_model(engagement_mmm)
#' print(model)
#'
print.group_tna <- function(x, ...) {
  check_missing(x)
  check_class(x, "group_tna")
  print.listof(x, ...)
  invisible(x)
}

#' Print `group_tna` Bootstrap Results
#'
#' @export
#' @family validation
#' @param x A `group_tna_bootstrap` object.
#' @param ... Arguments passed to [print.tna_bootstrap()].
#' @return `x` (invisibly).
#' @examples
#' model <- group_model(engagement_mmm)
#' # Low number of iteration for CRAN
#' boot <- bootstrap(model, iter = 10)
#' print(boot)
#'
print.group_tna_bootstrap <- function(x, ...) {
  check_missing(x)
  check_class(x, "group_tna_bootstrap")
  print.listof(x, ...)
  invisible(x)
}

#' Print a Summary of a Grouped Transition Network Analysis Model
#'
#' @export
#' @family basic
#' @param x A `summary.group_tna` object.
#' @param ... Arguments passed to the `tibble` print method
#' @return `x` (invisibly).
#' @examples
#' model <- group_model(engagement_mmm)
#' print(summary(model))
#'
print.summary.group_tna <- function(x, ...) {
  check_missing(x)
  check_class(x, "summary.group_tna")
  NextMethod(generic = "print", object = x, ...)
}

#' Print a Bootstrap Summary for a Grouped Transition Network Model
#'
#' @export
#' @family validation
#' @param x A `summary.group_tna_bootstrap` object.
#' @param ... Arguments passed to the generic `print` method.
#' @return `x` (invisibly).
#' @examples
#' model <- group_model(engagement_mmm)
#' # Low number of iteration for CRAN
#' boot <- bootstrap(model, iter = 10)
#' print(summary(boot))
#'
print.summary.group_tna_bootstrap <- function(x, ...) {
  check_missing(x)
  check_class(x, "summary.group_tna_bootstrap")
  NextMethod(generic = "print", object = x, ...)
}

#' Print Centrality Measures
#'
#' @export
#' @family centralities
#' @param x A `group_tna_centralities` object.
#' @param ... Ignored.
#' @return `x` (invisibly).
#' @examples
#' model <- group_model(engagement_mmm)
#' cm <- centralities(model)
#' print(cm)
#'
print.group_tna_centralities <- function(x, ...) {
  check_missing(x)
  check_class(x, "group_tna_centralities")
  NextMethod(generic = "print", object = x, ...)
}

#' Print Detected Communities
#'
#' @export
#' @family communities
#' @param x A `group_tna_communities` object.
#' @param ... Arguments passed to [print.tna_communities()].
#' @return `x` (invisibly).
#' @examples
#' model <- group_model(engagement_mmm)
#' comm <- communities(model)
#' print(comm)
#'
print.group_tna_communities <- function(x, ...) {
  check_missing(x)
  check_class(x, "group_tna_communities")
  print.listof(x, ...)
  invisible(x)
}

#' Print Found Cliques
#'
#' @export
#' @family cliques
#' @param x A `group_tna_cliques` object.
#' @param ... Arguments passed to [print.tna_cliques()].
#' @return `x` (invisibly).
#' @examples
#' model <- group_model(engagement_mmm)
#' cliq <- cliques(model, size = 2)
#' print(cliq)
#'
print.group_tna_cliques <- function(x, ...) {
  check_missing(x)
  check_class(x, "group_tna_cliques")
  print.listof(x, ...)
  invisible(x)
}

#' Print Centrality Stability Results
#'
#' @export
#' @family validation
#' @param x A `group_tna_stability` object.
#' @param ... Arguments passed to [print.tna_stability()].
#' @return `x` (invisibly).
#' @examples
#' model <- group_model(engagement_mmm)
#' # Low number of iterations for CRAN
#' stability <- estimate_cs(
#'   model,
#'   drop_prop = c(0.3, 0.5, 0.7, 0.9),
#'   iter = 10
#' )
#' print(stability)
#'
print.group_tna_stability <- function(x, ...) {
  check_missing(x)
  check_class(x, "group_tna_stability")
  print.listof(x, ...)
  invisible(x)
}

#' Print Permutation Test Results
#'
#' @export
#' @family validation
#' @param x A `group_tna_permutation` object.
#' @param ... Arguments passed to [print.tna_permutation()].
#' @return `x` (invisibly).
#' @examples
#' model <- group_model(engagement_mmm)
#' # Small number of iterations for CRAN
#' perm <- permutation_test(model, iter = 20)
#' print(perm)
#'
print.group_tna_permutation <- function(x, ...) {
  check_missing(x)
  check_class(x, "group_tna_permutation")
  print.listof(x, ...)
  invisible(x)
}

#' Print a Markov Alphabet Adequacy Test
#'
#' @export
#' @family validation
#' @param x A `tna_maat` object.
#' @param ... Ignored.
#' @return `x` invisibly.
print.tna_maat <- function(x, ...) {
  cat(sprintf(
    "\nMarkov Alphabet Adequacy Test (target q95 <= %.3f, %s)\n",
    x$target, ifelse(x$calibrated, "calibrated", "uncalibrated")
  ))
  cat(strrep("-", 68), "\n", sep = "")
  tab <- x$table
  for (i in seq_len(nrow(tab))) {
    cat(sprintf(
      "  K = %-3d D = %-6.2f  have %5d  need %5d [%d, %d]  %s%s\n",
      tab$k[i], tab$d[i], tab$units_available[i], tab$units_needed[i],
      tab$units_lower[i], tab$units_upper[i],
      ifelse(tab$adequate[i], "ADEQUATE", "SHORT"),
      ifelse(tab$extrapolation[i] == "within range", "",
             paste0("  (", tab$extrapolation[i], ")"))
    ))
  }
  cat(strrep("-", 68), "\n", sep = "")
  n_have <- tab$units_available[1L]
  ok <- tab$d <= x$d_supported
  if (x$d_position == "above the alphabets given") {
    cat(sprintf(
      "These %d units carry every alphabet given (to D = %.2f); the ceiling\nlies above them and was not measured.\n",
      n_have, x$d_tested[2L]
    ))
  } else if (x$d_position == "below the alphabets given") {
    cat(sprintf(
      "These %d units carry no alphabet given: the target needs D <= %.2f,\nbelow the coarsest measured (%.2f). Coarsening within this range\nwill not reach it.\n",
      n_have, x$d_supported, x$d_tested[1L]
    ))
  } else {
    cat(sprintf(
      "These %d units carry an alphabet up to D = %.2f, which here means\nK = %s.\n",
      n_have, x$d_supported, paste(tab$k[ok], collapse = ", ")
    ))
  }
  cat(sprintf(
    "Fitted on %d to %d units. Exponents: units %.2f, alphabet %.2f.\n",
    x$units_tested[1L], x$units_tested[2L],
    x$coefficients[["units"]], x$coefficients[["alphabet"]]
  ))
  cat("The sample sizes are upper bounds when far outside the range fitted.\n")
  cat("Stability is not validity.\n\n")
  invisible(x)
}
