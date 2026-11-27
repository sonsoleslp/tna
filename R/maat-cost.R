#' What Coarsening a Transition Network Costs
#'
#' [maat()] says what granularity a sample can support. On its own that
#' advice is always to coarsen, since a smaller alphabet is always easier to
#' estimate. This supplies the other half: what a coarser alphabet costs in
#' fidelity, on the same scale, so that the two can be weighed.
#'
#' A partition is **strongly lumpable** when every state in a group sends the
#' same share of its mass to every other group; the collapsed process is then
#' still Markov and nothing is lost. Real merges are not exactly lumpable.
#' Writing \eqn{q_i(B)} for the share of state \eqn{i}'s mass reaching group
#' \eqn{B}, and \eqn{q_A(B)} for where group \eqn{A} appears to go,
#' \deqn{L = \sum_A \pi_A \sum_{i \in A} \frac{\pi_i}{\pi_A}
#'            \mathrm{TV}(q_i, q_A)}
#' is the deviation, and is zero exactly when the merge is lossless. \eqn{L}
#' is a stationary-weighted mean row-wise total variation, the same quantity
#' [maat()] reports, so the two **add**: coarsening lowers the estimation
#' error and raises the representation error, and the total has a minimum.
#'
#' @section Validation:
#'
#' \eqn{L} is zero to machine precision on partitions constructed to be
#' strongly lumpable, matches its definition recomputed independently, is
#' monotone in departure from lumpability and bounded in \[0, 1\]. Checked
#' against simulation, the sum of the two errors bounds the true error of the
#' coarse model and overstates it by about 8%. For a single pair the
#' deviation has the closed form
#' \eqn{L_{ij} = 2\pi_i\pi_j/(\pi_i+\pi_j)\,\mathrm{TV}(q_i, q_j)},
#' verified to 1e-17, which is why a rare pair is cheap to merge whatever it
#' does.
#'
#' @export
#' @family validation
#' @param x A `tna` object at the finest alphabet.
#' @param ... Further `tna` objects, giving the same sequences coded at
#'   coarser alphabets. Each must be a genuine collapse of `x`: every state
#'   of `x` must map to exactly one state of the coarser model.
#' @inheritParams maat
#' @return A `tna_maat_cost` object: a `list` with `table`, one row per
#'   model, giving the number of states `k`, the effective alphabet size `d`,
#'   the `estimation` error at the sample in hand, the `representation` error
#'   the collapse introduces, and their `total`. The finest alphabet has
#'   representation error zero by construction.
#' @examples
#' fine <- tna(engagement)
#' coarser <- as.data.frame(engagement)
#' coarser[] <- lapply(
#'   coarser,
#'   function(x) ifelse(x == "Active", "engaged", "other")
#' )
#'
#' # Small number of iterations for CRAN
#' maat_cost(fine, tna(coarser), iter = 50)
#'
maat_cost <- function(x, ...) {
  UseMethod("maat_cost")
}

#' @export
#' @rdname maat_cost
maat_cost.tna <- function(x, ..., target = 0.05,
                          fractions = c(0.1, 0.2, 0.3, 0.4),
                          iter = 300L, actor = NULL, calibrate = TRUE) {
  models <- c(list(x), list(...))
  if (length(models) < 2L) {
    stop_(
      "{.fun maat_cost} needs at least two models: a finest alphabet and at
       least one collapse of it."
    )
  }
  fit <- maat(x, ..., target = target, fractions = fractions,
              iter = iter, actor = actor, calibrate = calibrate)

  # the finest model supplies the matrix the collapses are judged against
  unit <- if (is.null(actor)) seq_len(nrow(x$data)) else as.character(actor_ids(x, actor))
  cn <- maat_unit_counts(x, unit)
  k <- cn$k
  counts <- matrix(colSums(cn$units), k, k, dimnames = list(x$labels, x$labels))
  p <- counts / pmax(rowSums(counts), 1)
  pi <- rowSums(counts) / sum(counts)

  n_have <- nrow(cn$units)
  b <- fit$coefficients
  est <- function(d) exp(b[["intercept"]] + b[["units"]] * log(n_have) +
                           b[["alphabet"]] * log(d))

  out <- do.call(rbind, lapply(seq_along(models), function(i) {
    m <- models[[i]]
    rep_err <- if (i == 1L) 0 else
      maat_lumpability(p, maat_collapse_map(x, m, unit), pi)
    d <- fit$table$d[match(length(m$labels), fit$table$k)]
    data.frame(k = length(m$labels), d = d,
               estimation = est(d), representation = rep_err,
               total = est(d) + rep_err)
  }))
  out <- out[order(-out$k), ]
  structure(list(table = out, target = target, units = n_have,
                 best = out$k[which.min(out$total)]),
            class = "tna_maat_cost")
}

# Deviation from strong lumpability: zero exactly when the collapse loses
# nothing. `map` sends every state of the fine alphabet to a group label.
maat_lumpability <- function(p, map, pi) {
  states <- rownames(p)
  map <- map[states]
  pi <- pi[states]
  g <- factor(map, levels = unique(map))
  q <- t(rowsum(t(p), g, reorder = FALSE))      # states x groups
  mass <- tapply(pi, g, sum)
  total <- 0
  for (a in levels(g)) {
    idx <- which(g == a)
    if (length(idx) < 2L) next                  # a singleton loses nothing
    w <- pi[idx] / sum(pi[idx])
    qa <- colSums(q[idx, , drop = FALSE] * w)   # where the group appears to go
    tv <- vapply(seq_along(idx), function(m) 0.5 * sum(abs(q[idx[m], ] - qa)),
                 numeric(1L))
    total <- total + mass[[a]] * sum(w * tv)
  }
  as.numeric(total)
}

# Recover the fine -> coarse map by reading both codings of the same
# sequences. Refuses anything that is not a genuine collapse.
maat_collapse_map <- function(fine, coarse, unit) {
  if (!identical(dim(fine$data), dim(coarse$data))) {
    stop_("The models must be built from the same sequences.")
  }
  f <- fine$labels[as.vector(fine$data)]
  c_ <- coarse$labels[as.vector(coarse$data)]
  keep <- !is.na(f) & !is.na(c_)
  tab <- unique(data.frame(f = f[keep], c = c_[keep]))
  if (anyDuplicated(tab$f)) {
    bad <- tab$f[duplicated(tab$f)][1L]
    stop_(
      "The coarser model is not a collapse of the finer one: state
       {.val {bad}} maps to more than one coarse state."
    )
  }
  stats::setNames(tab$c, tab$f)
}

#' @export
#' @family validation
#' @param x A `tna_maat_cost` object.
#' @param ... Ignored.
#' @return `x` invisibly.
#' @rdname maat_cost
print.tna_maat_cost <- function(x, ...) {
  cat(sprintf("\nWhat coarsening costs (target q95 <= %.3f, %d units)\n",
              x$target, x$units))
  cat(strrep("-", 62), "\n", sep = "")
  tab <- x$table
  for (i in seq_len(nrow(tab))) {
    cat(sprintf("  K = %-3d D = %-6.2f  estimation %.3f + representation %.3f = %.3f%s\n",
                tab$k[i], tab$d[i], tab$estimation[i], tab$representation[i],
                tab$total[i], ifelse(tab$k[i] == x$best, "  <- lowest", "")))
  }
  cat(strrep("-", 62), "\n", sep = "")
  cat("Both are weighted total-variation distances, so they add. Coarsening\n")
  cat("lowers the first and raises the second; the total has a minimum.\n\n")
  invisible(x)
}


#' Which Codes Could Be Merged
#'
#' For every pair of states, how much merging them would cost in fidelity and
#' how much it would save in effective alphabet size. Pairs that are cheap on
#' both counts are distinctions the data did not support.
#'
#' A merge can be cheap for two quite different reasons, and only one of them
#' is informative. States that **behave alike** are a distinction the data did
#' not support, and `divergence` is low. States that are merely **rare** are
#' cheap to merge whatever they do, because the cost is weighted by how often
#' they occur: for a pair the deviation is
#' \eqn{2\pi_i\pi_j/(\pi_i+\pi_j)\,\mathrm{TV}(q_i, q_j)}, so a small mass
#' hides any amount of divergence. The two are separated here: `redundant`
#' requires low divergence *and* enough observations to judge it, while
#' `rare_only` marks the pairs that are cheap for the uninformative reason.
#'
#' @export
#' @family validation
#' @param x A `tna` object.
#' @param actor An optional actor identifier, as in [maat()].
#' @param max_divergence A `numeric` value. Pairs below this are treated as
#'   behaving alike. The default is `0.15`.
#' @param min_count An `integer`. Pairs where either state has fewer
#'   transitions than this are not judged redundant, because the divergence
#'   cannot be trusted. The default is `30`.
#' @param ... Ignored.
#' @return A `data.frame` with one row per pair of states, ordered by
#'   `divergence`: the two states, their combined `mass`, the `divergence`
#'   between their successor distributions, the `cost` of merging them, the
#'   `d_saved`, and the flags `redundant` and `rare_only`.
#' @examples
#' maat_merges(tna(engagement))
#'
maat_merges <- function(x, ...) {
  UseMethod("maat_merges")
}

#' @export
#' @rdname maat_merges
maat_merges.tna <- function(x, actor = NULL, max_divergence = 0.15,
                            min_count = 30L, ...) {
  check_tna_seq(x)
  check_actor(actor)
  check_range(max_divergence, lower = 0.0, upper = 1.0)
  check_values(min_count)
  unit <- if (is.null(actor)) seq_len(nrow(x$data)) else as.character(actor_ids(x, actor))
  cn <- maat_unit_counts(x, unit)
  k <- cn$k
  if (k < 3L) {
    stop_("{.fun maat_merges} needs at least three states to consider a merge.")
  }
  states <- x$labels
  counts <- matrix(colSums(cn$units), k, k, dimnames = list(states, states))
  p <- counts / pmax(rowSums(counts), 1)
  pi <- rowSums(counts) / sum(counts)
  d0 <- maat_d(counts)
  rows <- utils::combn(k, 2L)
  out <- do.call(rbind, lapply(seq_len(ncol(rows)), function(m) {
    i <- rows[1L, m]; j <- rows[2L, m]
    map <- stats::setNames(states, states)
    map[c(i, j)] <- paste(states[i], states[j], sep = "+")
    g <- factor(map[states], levels = unique(map[states]))
    merged <- t(rowsum(t(rowsum(counts, g, reorder = FALSE)), g, reorder = FALSE))
    # the two rows compared at the resolution of the merge
    q <- t(rowsum(t(p), g, reorder = FALSE))
    data.frame(
      state_a = states[i], state_b = states[j],
      mass = pi[[i]] + pi[[j]],
      min_count = min(rowSums(counts)[c(i, j)]),
      divergence = 0.5 * sum(abs(q[i, ] - q[j, ])),
      cost = maat_lumpability(p, map, pi),
      d_saved = d0 - maat_d(merged),
      row.names = NULL
    )
  }))
  out$redundant <- out$divergence < max_divergence & out$min_count >= min_count
  out$rare_only <- out$cost < 0.01 & out$divergence >= max_divergence
  out <- out[order(out$divergence), ]
  rownames(out) <- NULL
  out
}
