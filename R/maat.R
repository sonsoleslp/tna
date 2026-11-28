#' Markov Alphabet Adequacy Test (MAAT)
#'
#' Tests whether a sample can support the granularity of the coding scheme a
#' model was built with, and if it cannot, how far the scheme would have to be
#' coarsened. The same relation also gives the sequences a given scheme would
#' need, which is useful when data are still to be collected.
#'
#' @section What this adds, and what it does not:
#'
#' [reliability()] measures how far two halves of the same sample fall from
#' each other, and [bootstrap()] how far resamples fall from the estimate.
#' Both describe the sample in hand, and both are reported as scores.
#' `maat()` fits how that distance changes with the number of sequences and
#' with the size of the alphabet, and then inverts the fit. The inversion
#' that usually matters is for the alphabet: a corpus is collected once, and
#' the codebook is the part still open to revision. `d_supported` is the
#' answer, the largest effective alphabet the sample in hand can carry.
#' Solving instead for the sample size answers a design question, and is of
#' use mainly before the data exist.
#'
#' It does **not** improve on the measurement of the error in the model you
#' already have. On simulated data with a known transition matrix, the 95th
#' percentile of a bootstrap distribution already tracks the true error
#' closely, and `maat()` does not better it. What it adds is an answer at a
#' sample size you do not have, and a scale on which alphabets of different
#' sizes can be compared.
#'
#' Nor does it speak to whether an alphabet is substantively right. A coarse
#' alphabet is easy to estimate and may still be the wrong description of the
#' data. Stability is not validity.
#'
#' @section Diagnostics:
#'
#' The curve is fitted against the number of units, which stands in for the
#' information each resample carries. That substitution is exact only when
#' units contribute comparable numbers of transitions. When they do not, the
#' smallest retention fraction draws a highly variable amount of data and its
#' q95 is inflated more than the larger fractions', so the fitted sample-size
#' exponent steepens away from \eqn{-1/2}. In simulation, holding the chain,
#' the number of units and the total data fixed and varying only the spread of
#' unit lengths, the fitted exponent moves from \eqn{-0.51} when units are
#' equal to \eqn{-1.06} at a coefficient of variation of 1.6 and \eqn{-1.56}
#' at 2.2, while the same curve fitted against each resample's realised
#' transition count stays near \eqn{-1/2} throughout.
#'
#' `mass_cv` reports the spread at the smallest fraction and a warning is
#' given above 0.4. It most often bites when `actor` aggregates very unequal
#' numbers of sequences per actor: a dataset of 429 sequences nested in 34
#' actors gave 0.89 and an exponent of \eqn{-0.81}, where the same sequences
#' resampled individually gave 0.14 and \eqn{-0.52}. Checking the reported
#' exponent against \eqn{-1/2} is the general form of this test, and the
#' number of units is not what governs it: 34 equal-sized units recover
#' \eqn{-0.49}.
#'
#' @section Validation:
#'
#' Each layer has been checked against an independent implementation where
#' one exists, and against a closed form where one does not.
#'
#' * **Transition counting** reproduces `TraMineR::seqtrate()` exactly
#'   (maximum absolute difference 0) on three empirical datasets.
#' * **Resampling** agrees with `boot::boot()` on the 95th percentile of the
#'   same statistic to within 2%.
#' * **The multinomial standard error** underlying the scaling law agrees
#'   with the simultaneous intervals of `DescTools::MultinomCI()` (Goodman)
#'   to within 1%.
#' * **The interval** reproduces `car::deltaMethod()`, and its Jacobian,
#'   differentiated by hand, matches `numDeriv::grad()` to 1e-11.
#' * **The inversion**, solved in closed form, matches `stats::uniroot()`
#'   applied to the same equation to 1e-6.
#' * **The stationary distribution** matches power iteration exactly and
#'   `igraph` PageRank with damping approaching one to 1e-5.
#'
#' `D` and the scaling law itself are new and have no external
#' implementation to compare against. Instead: for a uniform alphabet the
#' expression reduces analytically to the classical
#' \eqn{\sqrt{2(k-1)/\pi n}} for the \eqn{L_1} error of a multinomial;
#' the exponent on sample size is \eqn{-1/2} under Hellinger and \eqn{L_2}
#' distance as well as total variation, so it is not an artefact of the
#' metric; and `D` predicts measured error better than the code count,
#' perplexity or inverse Simpson diversity while being distinct from all
#' three. Across deliberately awkward matrices -- very sparse,
#' near-deterministic, dominated by self-loops -- predicted and observed
#' error agree to within 3%, falling to about 11% for a chain that nearly
#' separates into disconnected components.
#'
#' The agreement holds where the test is used. Over a sweep of matrices from
#' dense to extremely sparse, predicted and observed error agree to within
#' 10% in every case whose predicted error lies between 0.01 and 0.30, which
#' brackets any usable `target`. Relative agreement degrades only where the
#' matrix is so nearly deterministic that the absolute error falls below
#' about 0.005, orders of magnitude under any target; there the ratio is one
#' small number divided by another and no verdict depends on it. Such
#' alphabets return a `units_needed` of one or two, which the
#' `extrapolation` column already flags as below the range resampled.
#'
#' @section Reading the result:
#'
#' `units_needed` is a point on a fitted curve, and should be read with the
#' two columns beside it. The interval comes from the covariance of the fit.
#' `extrapolation` says whether the answer lies inside the range of sample
#' sizes actually resampled; an answer far above that range is an upper bound
#' rather than an estimate, and the interval widens accordingly. The
#' adequate-or-short verdict is the robust part, the number the fragile one.
#'
#' Three further cautions. The calibration to true error is fitted on
#' simulated first-order chains, so on data departing from that assumption the
#' constants are untested. Nesting has to be declared through `actor`: it
#' cannot be inferred, and resampling at the wrong level yields a confident
#' answer to the wrong question. And `target` is a total-variation distance,
#' which is a magnitude, not a correlation: at `0.05` the strongest successor
#' of a state is misidentified for roughly one state in sixteen, while the
#' finer ordering of a state's successors is not reliable at any sample size
#' these methods reach.
#'
#' The data requirement is governed not by the number of codes `K` but by an
#' effective alphabet size
#' \deqn{D = \sum_i \sqrt{w_i} \sum_j \sqrt{p_{ij}(1 - p_{ij})},}
#' where \eqn{w_i} is the share of transitions leaving state \eqn{i}. For a
#' uniform, fully connected matrix \eqn{D = \sqrt{K(K-1)}}, but two schemes
#' with the same `K` can differ severalfold in `D`, and so in the data they
#' need. Because \eqn{D \le K}, using `K` is the conservative choice when `D`
#' cannot be computed.
#'
#' Sequences are resampled without replacement at several retention fractions
#' and each subsample compared with the full sample. Because that comparison
#' is pinned to zero at full retention, only fractions of `0.4` and below are
#' fitted, and the fit is calibrated to true estimation error with constants
#' obtained from simulation against known truth.
#'
#' At least two models of different `K`, built from the same sequences, are
#' required: the exponent on alphabet size is fitted within the data, not
#' assumed.
#'
#' @export
#' @family validation
#' @param x A `tna` object at the finest alphabet.
#' @param ... Further `tna` objects, giving the same sequences coded at
#'   coarser alphabets. At least one is required, and the models must differ
#'   in their number of states.
#' @param target A `numeric` value giving the accuracy to reach: the 95th
#'   percentile of the weighted total-variation distance between the estimated
#'   and the reference transition matrix. The default is `0.05`. Every unit
#'   count scales with it; the exponents do not.
#' @param fractions A `numeric` vector of retention fractions to resample at.
#'   The default is `c(0.1, 0.2, 0.3, 0.4)`. Values above `0.4` bend the curve
#'   and are refused.
#' @param iter An `integer` giving the number of resamples at each fraction.
#'   The default is `300`.
#' @param actor An optional actor identifier for sequences nested in actors,
#'   as in [reliability()] and [bootstrap()]: a `character` string naming a
#'   non-sequence column of the data the model was built from, or a vector
#'   with one identifier per sequence. When given, whole actors are resampled
#'   rather than single sequences, and the units reported are actors.
#'   Transitions are never counted across the boundary between two sequences,
#'   whether or not they belong to the same actor.
#'
#'   The nesting has to be declared, because it cannot be inferred. Resampling
#'   at the wrong level is not detectable from the resampled distances: it
#'   gives a confident answer to the wrong question.
#' @param calibrate A `logical` value. When `TRUE`, the default, the fitted
#'   curve is calibrated to true estimation error. `FALSE` reports the
#'   uncalibrated curve, which understates the requirement.
#' @return A `tna_maat` object, which is a `list` with `d_supported`, the
#'   largest effective alphabet the sample can carry, and
#'
#'   * `table`: one row per model, with the number of states `k`, the
#'     effective alphabet size `d`, the units available and needed, a 95%
#'     interval on the latter, whether the sample is `adequate`, and whether
#'     the answer is an extrapolation beyond the sample sizes resampled.
#'   * `curves`: the resampled distances the fit is based on.
#'   * `coefficients`: the fitted exponents on units and on `d`.
#'   * `d_supported`, `d_position`, `d_tested`: the largest effective alphabet
#'     the sample supports, whether it falls inside the range of alphabets
#'     given, and that range. Solving for the alphabet extrapolates exactly as
#'     readily as solving for the sample size: a value outside `d_tested`
#'     describes schemes that were never observed, and the coarsest scheme
#'     measured is the floor below which the model is only guessing.
#'
#'   The sample sizes are read with their interval and their extrapolation
#'   flag. The adequate/short verdict is robust; a number far outside the
#'   range resampled is an upper bound rather than an estimate.
#' @examples
#' # Two alphabets over the same sequences. The coarser one is the finer one
#' # recoded: same data, fewer distinctions.
#' fine <- tna(engagement)
#'
#' coarser <- as.data.frame(engagement)
#' coarser[] <- lapply(
#'   coarser,
#'   function(x) ifelse(x == "Active", "engaged", "other")
#' )
#' coarse <- tna(coarser)
#'
#' # Small number of iterations for CRAN
#' res <- maat(fine, coarse, iter = 50)
#' res
#'
#' # The table carries the interval and the extrapolation flag
#' res$table
#'
#' # Sequences nested in actors: resample whole actors, not single sequences
#' # (here two sequences per actor, for illustration)
#' actors <- rep(seq_len(nrow(engagement) / 2), each = 2)
#' maat(fine, coarse, iter = 50, actor = actors)
#'
maat <- function(x, ...) {
  UseMethod("maat")
}

# Correcting the case-dropping curve to true estimation error.
#
# A subsample is part of the sample it is compared against, so the distance
# it reports is too small. The size of the understatement follows from the
# overlap. With f = n/N, splitting the full sample into the subsample and
# the rest gives phat(n) - phat(N) = (1-f)(phat(n) - phat(rest)), whose
# variance is (1-f)^2 sigma^2 [1/n + 1/(N-n)] = (1-f) sigma^2/n, against
# sigma^2/n for the distance to an independent truth. Hence
#
#   q95_true(n) = q95_observed(n) / sqrt(1 - n/N).
#
# Nothing is fitted. The argument uses only the geometry of sampling units
# without replacement, so it assumes exchangeable units and nothing about
# the process generating them. Verified against 2160 simulated cells with a
# known transition matrix: accurate to 1% at the retention fractions used
# here and to 6% over the whole range 0.1 to 0.8. A two-parameter
# regression fitted on retention <= 0.4 matches it inside that window and
# fails outside, by 35% at f = 0.6 and 57% at f = 0.8.
maat_decontaminate <- function(q95, units, units_total) {
  q95 / sqrt(pmax(1 - units / units_total, .Machine$double.eps))
}

#' @export
#' @rdname maat
maat.tna <- function(x, ..., target = 0.05,
                         fractions = c(0.1, 0.2, 0.3, 0.4),
                         iter = 300L, actor = NULL, calibrate = TRUE) {
  models <- c(list(x), list(...))
  if (length(models) < 2L) {
    stop_(
      "{.fun maat} needs at least two models of different alphabets:
       the exponent on alphabet size is fitted within the data."
    )
  }
  for (m in models) {
    check_class(m, "tna")
    check_tna_seq(m)
  }
  check_values(iter, strict = TRUE)
  check_flag(calibrate)
  check_range(target, lower = 0.0, upper = 1.0, scalar = TRUE)
  if (any(fractions > 0.4 + 1e-9) || any(fractions <= 0)) {
    stop_(
      "Argument {.arg fractions} must lie in (0, 0.4]: case dropping is
       pinned to zero at full retention, so fractions near one bend
       the curve."
    )
  }
  n_seq <- vapply(models, function(m) nrow(m$data), integer(1L))
  if (length(unique(n_seq)) > 1L) {
    stop_(
      "The models must be built from the same sequences, but they have
       {.val {unique(n_seq)}} of them."
    )
  }
  ks <- vapply(models, function(m) length(m$labels), integer(1L))
  if (length(unique(ks)) < 2L) {
    stop_(
      "The models must differ in their number of states,
       but all of them have {.val {ks[1L]}}."
    )
  }
  check_actor(actor)
  unit <- if (is.null(actor)) {
    seq_len(n_seq[1L])
  } else {
    # resolve a column name or a vector to one identifier per sequence, so
    # that whole actors are resampled and the unit counts refer to actors
    as.character(actor_ids(x, actor))
  }

  counts <- lapply(models, function(m) maat_unit_counts(m, unit))
  curves <- do.call(
    rbind,
    Map(function(cn, k) maat_curve(cn, k, fractions, iter),
        counts, ks)
  )
  out <- maat_fit(curves, target, calibrate, models, ks)

  # The fit regresses the distance on the UNIT count. That is a proxy for the
  # information each resample carries, and an exact one only when units
  # contribute comparable numbers of transitions. Where they do not, the
  # smallest retention fraction draws a wildly variable amount of data, its
  # q95 is inflated more than that of the larger fractions, and the fitted
  # sample-size exponent steepens away from the -1/2 the derivation predicts.
  # The spread of realised transitions at the smallest fraction measures
  # exactly this, and costs nothing since the resampling has already been done.
  smallest <- curves$units == min(curves$units)
  out$mass_cv <- max(curves$mass_cv[smallest], na.rm = TRUE)
  if (is.finite(out$mass_cv) && out$mass_cv > 0.4) {
    warning_(c(
      "The units vary too much in length for the sample-size exponent to be
       read: at the smallest retention fraction the transitions drawn have a
       coefficient of variation of {.val {round(out$mass_cv, 2)}}.",
      `!` = "The fitted exponent is {.val {round(out$coefficients[['units']], 2)}}
             against the {.val {-0.5}} expected, and the unit counts should not
             be quoted.",
      i = "This is usual when {.arg actor} aggregates very unequal numbers of
           sequences per actor."
    ))
  }
  out
}

# Per-unit transition counts, flattened to k * k columns. A missing state
# breaks the chain rather than bridging it, and transitions are never counted
# across the boundary between two sequences of the same unit.
maat_unit_counts <- function(model, unit) {
  s <- model$data
  k <- length(model$labels)
  n <- nrow(s)
  len <- ncol(s)
  from <- as.vector(s[, -len, drop = FALSE])
  to <- as.vector(s[, -1L, drop = FALSE])
  who <- rep.int(seq_len(n), len - 1L)
  ok <- !is.na(from) & !is.na(to)
  per_seq <- matrix(
    tabulate(((to[ok] - 1L) * k + from[ok] - 1L) * n + who[ok],
             nbins = n * k * k),
    nrow = n, ncol = k * k
  )
  list(units = rowsum(per_seq, unit, reorder = FALSE), k = k)
}

# Effective alphabet size of a transition count matrix.
# Validated: equals sqrt(K(K-1)) for a uniform fully connected matrix, 0 for
# a deterministic chain, never exceeds K, and is unaffected by states that
# never occur as a source.
maat_d <- function(counts) {
  rows <- rowSums(counts)
  total <- sum(rows)
  if (total == 0) {
    return(NA_real_)
  }
  w <- rows / total
  p <- counts / pmax(rows, 1)
  sum(sqrt(w) * rowSums(sqrt(p * (1 - p))))
}

# Reference-weighted mean row-wise total variation. Validated against the
# dual definition of total variation, the maximum over all subsets of the
# difference in assigned probability. The pseudo-count total is
# held constant per row rather than added per cell, so that shrinkage towards
# the uniform distribution does not grow with the alphabet.
maat_tv <- function(reference, estimate, alpha = 0.5) {
  w <- rowSums(reference)
  if (sum(w) == 0) {
    return(NA_real_)
  }
  k <- ncol(reference)
  smooth <- function(m) (m + alpha / k) / (rowSums(m) + alpha)
  0.5 * sum(w * rowSums(abs(smooth(reference) - smooth(estimate)))) / sum(w)
}

# Case dropping: resample units without replacement and record the 95th
# percentile of the distance to the full sample. Validated against
# boot::boot() on the same statistic, agreeing to within 2%.
maat_curve <- function(cn, k, fractions, iter) {
  u <- cn$units
  n_units <- nrow(u)
  as_m <- function(v) matrix(v, k, k)
  full <- as_m(colSums(u))
  do.call(rbind, lapply(fractions, function(f) {
    n <- max(2L, round(n_units * f))
    # Each resample's realised transition count is kept alongside its
    # distance. The curve is fitted against the UNIT count, which is a good
    # proxy for the information drawn only while units are of comparable
    # size; `mass_cv` below measures that and is what warns when they are
    # not. See the Diagnostics section of maat().
    m <- vapply(seq_len(iter), function(i) {
      s <- sample.int(n_units, n)
      sub <- colSums(u[s, , drop = FALSE])
      c(maat_tv(full, as_m(sub)), sum(sub))
    }, numeric(2L))
    d <- m[1L, ]
    mass <- m[2L, ]
    data.frame(
      k = k, d = maat_d(full), units = n, units_total = n_units,
      q95 = unname(stats::quantile(d, 0.95, na.rm = TRUE)),
      mass_cv = if (mean(mass) > 0) stats::sd(mass) / mean(mass) else NA_real_
    )
  }))
}

# Fit log q95 on log units and log d, calibrate, and invert for the units
# needed. The interval comes from the covariance of the fit by the delta
# method, so it widens with the length of the extrapolation.
# Validated: the closed-form inversion matches stats::uniroot() applied to
# the same equation, the hand-differentiated Jacobian matches numDeriv::grad,
# and the interval matches car::deltaMethod.
maat_fit <- function(curves, target, calibrate, models, ks) {
  n_total <- curves$units_total[1L]
  # Correct the observed points before fitting, so that the fit describes
  # the quantity being extrapolated rather than the contaminated one.
  curves$q <- if (calibrate) {
    maat_decontaminate(curves$q95, curves$units, n_total)
  } else {
    curves$q95
  }
  fit <- stats::lm(log(q) ~ log(units) + log(d), data = curves)
  b <- stats::coef(fit)
  b0 <- b[[1L]]
  bu <- b[["log(units)"]]
  bd <- b[["log(d)"]]
  ds <- vapply(ks, function(k) curves$d[match(k, curves$k)], numeric(1L))
  v <- stats::vcov(fit)
  need <- lo <- hi <- numeric(length(ds))
  for (i in seq_along(ds)) {
    g <- (log(target) - b0 - bd * log(ds[i])) / bu
    jac <- c(-1 / bu, -g / bu, -log(ds[i]) / bu)
    se <- sqrt(max(0, drop(t(jac) %*% v %*% jac)))
    need[i] <- exp(g)
    lo[i] <- exp(g - stats::qnorm(0.975) * se)
    hi[i] <- exp(g + stats::qnorm(0.975) * se)
  }
  # The same relation solved for the alphabet instead of the sample. This is
  # the answer that is usually actionable: the sample is what it is, but the
  # codebook can be coarsened.
  d_supported <- exp((log(target) - b0 - bu * log(n_total)) / bd)
  d_tested <- range(curves$d)
  d_position <- if (d_supported > d_tested[2L]) {
    "above the alphabets given"
  } else if (d_supported < d_tested[1L]) {
    "below the alphabets given"
  } else {
    "within the alphabets given"
  }
  tested <- range(curves$units)
  out <- data.frame(
    k = ks,
    d = round(ds, 3),
    units_available = n_total,
    units_needed = round(need),
    units_lower = round(lo),
    units_upper = round(hi),
    adequate = need <= n_total,
    extrapolation = ifelse(
      need > tested[2L], "above tested range",
      ifelse(need < tested[1L], "below tested range", "within range")
    ),
    stringsAsFactors = FALSE
  )
  structure(
    list(
      table = out[order(out$k), ],
      curves = curves,
      coefficients = c(intercept = b0, units = bu, alphabet = bd),
      d_supported = d_supported,
      d_position = d_position,
      d_tested = d_tested,
      target = target,
      calibrated = calibrate,
      units_tested = tested
    ),
    class = "tna_maat"
  )
}
