# Association of nested (clustered) counts ----------------------------------
#
# The Rao-Scott correction behind `plot_mosaic(actor = )`, ported from
# Nestimate (`.nested_association()` and `.nest_rao_scott()` in
# R/nested_association.R, Saqr, Lopez-Pernas & Misiejuk). Pooling the tables
# of K actors and running Pearson's chi-square treats every count as an
# independent draw; when the counts of one actor resemble each other, the
# residuals and the test are too liberal. The design-based second-order
# Rao-Scott F (Rao & Scott, 1981, 1984; survey::svychisq()'s default for an
# unweighted one-stage cluster sample) allows for that, and each cell's
# residual is divided by the square root of its design effect.

#' The Nested Association Tests of a Mosaic
#'
#' @noRd
nested_methods <- c("chisq", "rao_scott", "donner_klar", "cmh", "gee")

nested_labels <- c(
  chisq = "Pearson",
  rao_scott = "Rao-Scott",
  donner_klar = "Donner-Klar",
  cmh = "Cochran-Mantel-Haenszel",
  gee = "GEE Wald"
)

#' One Association Test and Its Residuals for a Nested Table
#'
#' Empty rows, columns and actors are left out (their residuals are `NA`).
#' A design the test cannot handle raises an error of class
#' `tna_error_nested`.
#'
#' @param counts A numeric `array`, rows x columns x actors, of whole
#'   numbers: the contingency table of each actor.
#' @param method One of `nested_methods`.
#' @return A `list`: `residuals`, an R x C `matrix` (`NA` where undefined),
#'   and `test`, a one-row `data.frame` with `test`, `statistic` (F for
#'   Rao-Scott, chi-square otherwise), `df`, `df2` (Rao-Scott's denominator
#'   degrees of freedom), `p_value`, `n`, `actors` (the actors the test
#'   used), `design_effect` (Rao-Scott's mean generalised design effect, or
#'   Donner-Klar's mean inflation factor) and `icc` (Donner-Klar's
#'   intracluster correlation).
#' @noRd
nested_fit <- function(counts, method = "rao_scott") {
  stopifnot_(
    is.array(counts) && is.numeric(counts) && length(dim(counts)) == 3L,
    "The counts must be a numeric array of three dimensions."
  )
  tab <- rowSums(counts, dims = 2L)
  keep_r <- rowSums(tab) > 0
  keep_c <- colSums(tab) > 0
  stopifnot_(
    sum(keep_r) >= 2L && sum(keep_c) >= 2L,
    "A mosaic test needs at least two non-empty groups and two non-empty
     states.",
    class = "tna_error_nested"
  )
  sub <- counts[keep_r, keep_c, , drop = FALSE]
  sub <- sub[, , apply(sub, 3L, sum) > 0, drop = FALSE]
  stopifnot_(
    method == "chisq" || dim(sub)[3L] >= 2L,
    "Argument {.arg actor} must identify at least two actors with counts.",
    class = "tna_error_nested"
  )
  fit <- switch(
    method,
    chisq = chisq_fit(sub),
    rao_scott = rao_scott_fit(sub),
    donner_klar = donner_klar_fit(sub),
    cmh = cmh_fit(sub),
    gee = gee_fit(sub)
  )
  residuals <- matrix(NA_real_, nrow(tab), ncol(tab), dimnames = dimnames(tab))
  residuals[keep_r, keep_c] <- fit$residuals
  list(
    residuals = residuals,
    test = data.frame(
      test = nested_labels[[method]],
      statistic = fit$statistic,
      df = fit$df,
      df2 = fit$df2 %||% NA_real_,
      p_value = fit$p_value,
      n = as.integer(sum(tab)),
      actors = ifelse_(method == "chisq", NA_integer_,
                       as.integer(fit$actors %||% dim(sub)[3L])),
      design_effect = fit$design_effect %||% NA_real_,
      icc = fit$icc %||% NA_real_
    )
  )
}

#' Rao-Scott Test and Cluster-Adjusted Residuals of a Nested Table
#'
#' @param counts A numeric `array`, rows x columns x actors.
#' @noRd
rao_scott <- function(counts) {
  nested_fit(counts, "rao_scott")
}

#' Pearson Chi-Square and Adjusted Residuals of a Table Without Empty Margins
#'
#' @param tab A numeric `matrix`.
#' @noRd
pearson_table <- function(tab) {
  N <- sum(tab)
  r <- rowSums(tab) / N
  cc <- colSums(tab) / N
  E <- outer(rowSums(tab), colSums(tab)) / N
  list(
    x2 = sum((tab - E)^2 / E),
    stdres = (tab - E) / sqrt(E * outer(1 - r, 1 - cc)),
    expected = E,
    r = r,
    c = cc,
    N = N
  )
}

#' Rao-Scott F and Per-Cell Design Effects
#'
#' The generalised design effects are the eigenvalues of
#' `denom^-1 numr`, taken from the symmetric form on the eigenvectors of
#' `denom` with positive eigenvalues (identical traces when `denom` is
#' invertible, the design effects of the estimable contrasts when it is not).
#' `X2 / tr(Delta)` is referred to `F(d0, d0 (K - 1))`. Per cell: the
#' adjusted residual divided by the square root of the design effect of
#' `p_ij - p_i. p_.j` (cluster-robust over simple-random-sampling variance,
#' both by linearisation). With one observation per actor the two variances
#' coincide and the residual is `chisq.test()`'s.
#'
#' @param n A numeric `array`, rows x columns x actors, without empty rows,
#'   columns or actors.
#' @noRd
rao_scott_fit <- function(n) {
  R <- dim(n)[1L]
  C <- dim(n)[2L]
  K <- dim(n)[3L]
  tab <- rowSums(n, dims = 2L)
  pr <- pearson_table(tab)
  N <- pr$N
  p <- as.vector(tab) / N
  m <- apply(n, 3L, sum)
  # Actor totals of the linearised cell proportions, one column per actor
  Z <- (matrix(n, R * C, K) - outer(p, m)) / N
  Z <- Z - rowMeans(Z)
  V <- tcrossprod(Z) * K / (K - 1)
  grid <- expand.grid(rows = seq_len(R), cols = seq_len(C))
  X1 <- stats::model.matrix(~ factor(rows) + factor(cols), grid)
  X12 <- stats::model.matrix(~ factor(rows) * factor(cols), grid)
  Cmat <- qr.resid(qr(X1), X12[, -seq_len(R + C - 1L), drop = FALSE])
  ip <- ifelse(p == 0, 0, 1 / p)
  ICm <- Cmat * ip
  denom <- crossprod(Cmat, ICm) / N
  numr <- crossprod(ICm, V %*% ICm)
  ed <- eigen((denom + t(denom)) / 2, symmetric = TRUE)
  keep <- ed$values > max(ed$values) * 1e-10
  tmat <- ed$vectors[, keep, drop = FALSE] %*%
    diag(1 / sqrt(ed$values[keep]), sum(keep))
  smat <- crossprod(tmat, numr %*% tmat)
  tr_delta <- sum(diag(smat))
  stopifnot_(
    is.finite(tr_delta) && tr_delta > 0,
    "The design effects are zero or undefined (no variation between actors),
     so the Rao-Scott test cannot be formed.",
    class = "tna_error_nested"
  )
  d0 <- tr_delta^2 / sum(smat * t(smat))
  nu <- K - 1
  f_stat <- pr$x2 / tr_delta
  # Per-cell design effects of d_ij = p_ij - p_i. p_.j
  r <- pr$r
  cc <- pr$c
  h <- tab / N - 2 * outer(r, cc)
  nik <- apply(n, c(1L, 3L), sum)
  njk <- apply(n, c(2L, 3L), sum)
  nik_spread <- aperm(array(nik, c(R, K, C)), c(1L, 3L, 2L))
  cc_spread <- aperm(array(cc, c(C, R, K)), c(2L, 1L, 3L))
  z <- (n - nik_spread * cc_spread - outer(r, njk) - outer(h, m)) / N
  v_clus <- rowSums(z^2, dims = 2L) * K / (K - 1)
  ni <- matrix(rowSums(tab), R, C)
  nj <- matrix(colSums(tab), R, C, byrow = TRUE)
  r_m <- matrix(r, R, C)
  c_m <- matrix(cc, R, C, byrow = TRUE)
  s_srs <- tab * (1 - c_m - r_m - h)^2 +
    (ni - tab) * (c_m + h)^2 +
    (nj - tab) * (r_m + h)^2 +
    (N - ni - nj + tab) * h^2
  v_srs <- s_srs / (N * (N - 1))
  deff <- v_clus / v_srs
  # No actor-to-actor variation in a contrast leaves its residual undefined
  deff[!is.finite(deff) | !(v_srs > 0) | deff < 1e-8] <- NA_real_
  list(
    residuals = pr$stdres / sqrt(deff),
    statistic = f_stat,
    df = d0,
    df2 = d0 * nu,
    p_value = stats::pf(f_stat, d0, d0 * nu, lower.tail = FALSE),
    design_effect = tr_delta / sum(keep)
  )
}

#' A One-Line Report of the Rao-Scott Test
#'
#' @param test The `test` element of `rao_scott()`.
#' @noRd
rao_scott_label <- function(test) {
  p <- test$p_value
  sprintf(
    "Rao-Scott F(%.2f, %.1f) = %.2f, p %s; %d actors, design effect %.2f",
    test$df, test$df2, test$statistic,
    ifelse_(p < 0.001, "< 0.001", paste("=", format(round(p, 3), nsmall = 3))),
    test$actors, test$design_effect
  )
}

#' Counts of States by Group and Actor
#'
#' @param group A `vector` with the group of each sequence.
#' @param states A `matrix` or `data.frame` of states, one row per sequence.
#' @param ids A `character` vector with the actor of each sequence.
#' @param group_levels,state_levels The levels of the groups and states.
#' @param state_labels The labels of the states.
#' @return An `array`, groups x states x actors.
#' @noRd
nested_counts <- function(group, states, ids, group_levels, state_levels,
                          state_labels = state_levels) {
  states <- as.matrix(states)
  n_col <- ncol(states)
  value <- as.vector(t(states))
  keep <- !is.na(value)
  row <- rep(seq_len(nrow(states)), each = n_col)[keep]
  counts <- table(
    factor(group[row], levels = group_levels),
    factor(value[keep], levels = state_levels, labels = state_labels),
    factor(ids[row], levels = unique(ids))
  )
  array(
    as.vector(counts),
    dim = dim(counts),
    dimnames = dimnames(counts)
  )
}

#' Actor Identifier of Each Sequence of a `tna_data` Object
#'
#' @param x A `tna_data` object.
#' @param actor A column name of `x$meta_data` or a vector with one value per
#'   sequence.
#' @noRd
tna_data_actor_ids <- function(x, actor) {
  n <- nrow(x$sequence_data)
  if (is_actor_column(actor)) {
    stopifnot_(
      actor %in% names(x$meta_data),
      "Argument {.arg actor} must name a column of the input data,
       but {.val {actor}} was not found."
    )
    ids <- x$meta_data[[actor]]
  } else {
    stopifnot_(
      length(actor) == n,
      "Argument {.arg actor} must have one value per sequence
       ({n}), not {length(actor)}."
    )
    ids <- actor
  }
  stopifnot_(
    !anyNA(ids),
    "Argument {.arg actor} must not contain missing values."
  )
  as.character(ids)
}

#' Pearson's Chi-Square of the Pooled Table
#'
#' @param n A numeric `array`, rows x columns x actors, without empty rows or
#'   columns.
#' @noRd
chisq_fit <- function(n) {
  tab <- rowSums(n, dims = 2L)
  pr <- pearson_table(tab)
  df <- (nrow(tab) - 1) * (ncol(tab) - 1)
  list(
    residuals = pr$stdres,
    statistic = pr$x2,
    df = df,
    p_value = stats::pchisq(pr$x2, df, lower.tail = FALSE)
  )
}

#' Donner-Klar Adjusted Chi-Square
#'
#' Donner, Birkett & Buck (1981); Donner & Klar (1994). The actors are nested
#' in the levels of one margin (the groups): Pearson's chi-square with each
#' group's terms divided by its inflation factor
#' `sum_k m_k (1 + (m_k - 1) rho) / N_g`, where `rho` is the ANOVA
#' intracluster correlation of the state indicators pooled within groups (a
#' negative estimate is reported and used as 0). Residuals: the adjusted
#' residuals divided by the square root of their group's factor.
#'
#' @param n A numeric `array`, rows x columns x actors.
#' @noRd
donner_klar_fit <- function(n) {
  rows_per_k <- colSums(apply(n, c(1L, 3L), sum) > 0)
  cols_per_k <- colSums(apply(n, c(2L, 3L), sum) > 0)
  if (all(rows_per_k == 1L)) {
    return(donner_klar_groups(n))
  }
  if (all(cols_per_k == 1L)) {
    fit <- donner_klar_groups(aperm(n, c(2L, 1L, 3L)))
    fit$residuals <- t(fit$residuals)
    return(fit)
  }
  stopifnot_(
    FALSE,
    "Donner-Klar needs one variable that is constant within every actor
     (actors nested in the groups, as in a cluster-randomised design); here
     both vary within actors.",
    class = "tna_error_nested"
  )
}

#' @noRd
donner_klar_groups <- function(n) {
  G <- dim(n)[1L]
  C <- dim(n)[2L]
  K <- dim(n)[3L]
  tab <- rowSums(n, dims = 2L)
  pr <- pearson_table(tab)
  N <- pr$N
  group_k <- apply(apply(n, c(1L, 3L), sum) > 0, 2L, which)
  y <- apply(n, c(2L, 3L), sum)
  m <- colSums(y)
  stopifnot_(
    K - G >= 1L && N - K >= 1L,
    "Donner-Klar needs more actors than groups and at least one actor with
     two or more observations, to estimate the intracluster correlation.",
    class = "tna_error_nested"
  )
  n_g <- rowSums(tab)
  sq_k <- colSums(y^2) / m
  ssw <- sum(m - sq_k)
  ssc <- sum(sq_k) - sum(rowSums(tab^2) / n_g)
  msc <- ssc / (K - G)
  msw <- ssw / (N - K)
  m0 <- (N - sum(m^2 / n_g[group_k])) / (K - G)
  rho_den <- msc + (m0 - 1) * msw
  stopifnot_(
    rho_den > 0,
    "Donner-Klar: the intracluster correlation is undefined (no variation
     within or between actors).",
    class = "tna_error_nested"
  )
  rho <- (msc - msw) / rho_den
  infl <- m * (1 + (m - 1) * max(rho, 0))
  c_g <- as.vector(rowsum(infl, group_k, reorder = TRUE)) / n_g
  x2a <- sum((tab - pr$expected)^2 / (c_g * pr$expected))
  df <- (G - 1) * (C - 1)
  list(
    residuals = pr$stdres / sqrt(c_g),
    statistic = x2a,
    df = df,
    p_value = stats::pchisq(x2a, df, lower.tail = FALSE),
    design_effect = sum(infl) / N,
    icc = rho
  )
}

#' Generalised Cochran-Mantel-Haenszel Test with Actors as Strata
#'
#' Mantel & Haenszel (1959); Landis, Heyman & Koch (1978). Is there an
#' association within actors? `stats::mantelhaen.test()` without continuity
#' correction; actors with fewer than two observations carry no information
#' and are left out. Residuals: the summed observed minus expected counts
#' over the square root of the summed hypergeometric variances.
#'
#' @param n A numeric `array`, rows x columns x actors.
#' @noRd
cmh_fit <- function(n) {
  n <- n[, , apply(n, 3L, sum) >= 2, drop = FALSE]
  K <- dim(n)[3L]
  R <- dim(n)[1L]
  C <- dim(n)[2L]
  nik <- apply(n, c(1L, 3L), sum)
  njk <- apply(n, c(2L, 3L), sum)
  informative <- colSums(nik > 0) >= 2L & colSums(njk > 0) >= 2L
  stopifnot_(
    K >= 2L,
    "Cochran-Mantel-Haenszel needs at least two actors with two or more
     observations.",
    class = "tna_error_nested"
  )
  stopifnot_(
    any(informative),
    "Cochran-Mantel-Haenszel stratifies by actor, so both variables must
     vary within actors; here no actor holds two levels of each.",
    class = "tna_error_nested"
  )
  ht <- tryCatch(
    stats::mantelhaen.test(n, correct = FALSE),
    error = function(e) {
      stopifnot_(
        FALSE,
        "Cochran-Mantel-Haenszel failed: {conditionMessage(e)}. With many
         sparse actors the generalised statistic can be singular.",
        class = "tna_error_nested"
      )
    }
  )
  m <- colSums(nik)
  tab <- rowSums(n, dims = 2L)
  expected <- (nik * rep(1 / m, each = R)) %*% t(njk)
  a <- nik * (rep(m, each = R) - nik)
  a <- a * rep(1 / (m^2 * (m - 1)), each = R)
  b <- njk * (rep(m, each = C) - njk)
  v <- a %*% t(b)
  res <- (tab - expected) / sqrt(v)
  res[!is.finite(res) | !(v > 0)] <- NA_real_
  list(
    residuals = res,
    statistic = as.numeric(ht$statistic),
    df = as.numeric(ht$parameter),
    p_value = ht$p.value,
    actors = sum(informative)
  )
}

#' GEE Wald Test of Equal State Distributions Across Groups
#'
#' Liang & Zeger (1986). Marginal model of the state given the group, with an
#' identity link and independence working correlation: the estimates are the
#' group-conditional proportions and the covariance is the cluster-robust
#' sandwich. Wald chi-square for equal distributions across groups. A
#' covariance of lower rank than the test's degrees of freedom would make the
#' test depend on the order of the rows and columns, so it is refused.
#' Residuals: group-conditional minus pooled proportion, over its
#' cluster-robust standard error.
#'
#' @param n A numeric `array`, rows (groups) x columns (states) x actors.
#' @noRd
gee_fit <- function(n) {
  R <- dim(n)[1L]
  C <- dim(n)[2L]
  K <- dim(n)[3L]
  tab <- rowSums(n, dims = 2L)
  N <- sum(tab)
  ni <- rowSums(tab)
  pc <- tab / ni
  nik <- apply(n, c(1L, 3L), sum)
  njk <- apply(n, c(2L, 3L), sum)
  m <- colSums(nik)
  nik_spread <- aperm(array(nik, c(R, K, C)), c(1L, 3L, 2L))
  U <- (n - nik_spread * as.vector(pc)) / ni
  u_theta <- t(matrix(U[, -C, , drop = FALSE], R * (C - 1L), K))
  v_theta <- crossprod(u_theta)
  theta <- as.vector(pc[, -C, drop = FALSE])
  L <- kronecker(diag(C - 1L), cbind(diag(R - 1L), -1))
  lt <- as.vector(L %*% theta)
  lvl <- L %*% v_theta %*% t(L)
  eig <- eigen((lvl + t(lvl)) / 2, symmetric = TRUE)
  pos <- eig$values > max(eig$values) * 1e-10
  stopifnot_(
    sum(pos) >= nrow(lvl),
    "GEE: the cluster-robust covariance has rank {sum(pos)}, below the
     {nrow(lvl)} degrees of freedom of the test (fewer actors than degrees of
     freedom, or states that never occur).",
    class = "tna_error_nested"
  )
  proj <- crossprod(eig$vectors[, pos, drop = FALSE], lt)
  wald <- sum(proj^2 / eig$values[pos])
  df <- sum(pos)
  pj <- colSums(tab) / N
  u_pool <- aperm(array(njk - outer(pj, m), c(C, K, R)), c(3L, 1L, 2L)) / N
  ue <- U - u_pool
  v_e <- rowSums(ue^2, dims = 2L)
  e <- pc - matrix(pj, R, C, byrow = TRUE)
  res <- e / sqrt(v_e)
  res[!is.finite(res) | !(v_e > 0)] <- NA_real_
  list(
    residuals = res,
    statistic = wald,
    df = df,
    p_value = stats::pchisq(wald, df, lower.tail = FALSE)
  )
}

#' Counts of a `group_tna` Mosaic, Actor by Actor
#'
#' @param x A `group_tna` object.
#' @param actor `NULL` (every sequence is its own actor), a column name, or a
#'   vector of actor identifiers.
#' @return An `array`, groups x states x actors.
#' @noRd
group_mosaic_counts <- function(x, actor) {
  combined <- combine_data(x)
  ids <- ifelse_(
    is.null(actor),
    as.character(seq_len(nrow(combined))),
    {
      acts <- group_actor(x, actor)
      unlist(
        lapply(seq_along(x), function(i) actor_ids(x[[i]], acts[[i]])),
        use.names = FALSE
      )
    }
  )
  labels <- x[[1L]]$labels
  nested_counts(
    group = combined$.group,
    states = combined[, setdiff(names(combined), ".group"), drop = FALSE],
    ids = ids,
    group_levels = attr(x, "levels"),
    state_levels = seq_along(labels),
    state_labels = labels
  )
}

#' Counts of a `tna_data` Mosaic, Actor by Actor
#'
#' @param x A `tna_data` object.
#' @param group A `factor` with the group of each sequence.
#' @param actor `NULL`, a column name, or a vector of actor identifiers.
#' @noRd
data_mosaic_counts <- function(x, group, actor) {
  ids <- ifelse_(
    is.null(actor),
    as.character(seq_len(nrow(x$sequence_data))),
    tna_data_actor_ids(x, actor)
  )
  nested_counts(
    group = group,
    states = x$sequence_data,
    ids = ids,
    group_levels = levels(group),
    state_levels = sort(unique(stats::na.omit(unlist(x$sequence_data))))
  )
}

#' The Group of Each Sequence of a `tna_data` Object
#'
#' @param x A `tna_data` object.
#' @param group A column name of the (meta) data or a vector of group
#'   indicators, one per sequence.
#' @return A `factor`.
#' @noRd
tna_data_group <- function(x, group) {
  n_group <- length(group)
  stopifnot_(
    n_group == nrow(x$sequence_data) || n_group == 1L,
    "Argument {.arg group} must be of length one or the same length as the
     number of rows/sequences in {.arg x}."
  )
  if (n_group == 1L) {
    stopifnot_(
      group %in% names(x$meta_data),
      "Argument {.arg group} must be a column name of the input data
       when of length one."
    )
    group <- x$meta_data[[group]]
  }
  ifelse_(is.factor(group), group, factor(group))
}

#' Test the Association of a Mosaic, With and Without Nesting
#'
#' Runs the tests behind [plot_mosaic()] on the table of states by group and
#' returns their results as a `data.frame`. By default Pearson's chi-square,
#' which treats every state occurrence as independent, is shown next to four
#' tests that allow for sequences nested in actors (sessions in students,
#' students in teams), so the table shows what the nesting changes.
#'
#' The tests (ported from `mosaic_test()` of the Nestimate package):
#' * `"chisq"`: Pearson's chi-square of the pooled table.
#' * `"rao_scott"`: the second-order Rao-Scott corrected chi-square, an F
#'   statistic on fractional degrees of freedom (Rao & Scott, 1984), the test
#'   of `plot_mosaic(actor = )`. `design_effect` is the mean generalised
#'   design effect; 1 means the nesting costs nothing.
#' * `"donner_klar"`: Pearson's chi-square divided, group by group, by the
#'   inflation factor `1 + (m - 1) rho`, with `rho` the intracluster
#'   correlation (`icc`) of the states (Donner & Klar, 1994). It needs actors
#'   nested in the groups (each actor in one group).
#' * `"cmh"`: the generalised Cochran-Mantel-Haenszel test with each actor as
#'   a stratum (Landis, Heyman & Koch, 1978): is there an association within
#'   actors? It needs both variables to vary within actors, and tests
#'   conditional rather than marginal association.
#' * `"gee"`: the Wald test of a marginal model of the state given the group
#'   with a cluster-robust covariance (Liang & Zeger, 1986). It is liberal
#'   unless the actors are many relative to its degrees of freedom.
#'
#' Not every test fits every design. When several methods are asked for, a
#' test that cannot run gives a row of `NA` with the reason in `note`; asked
#' for alone, it raises an error of class `tna_error_nested`.
#'
#' @export
#' @seealso [plot_mosaic()], which draws the Rao-Scott residuals.
#' @param x A `group_tna` or a `tna_data` object.
#' @param ... Arguments passed to the methods.
#' @return A `data.frame`. With `level = "test"`, one row per test with the
#'   columns `method`, `test`, `statistic` (F for Rao-Scott, chi-square
#'   otherwise), `df`, `df2` (Rao-Scott's denominator degrees of freedom),
#'   `p_value`, `n` (state occurrences), `actors` (the actors the test used),
#'   `design_effect`, `icc` and `note`. With `level = "cells"`, one row per
#'   cell and test with the columns `method`, `group`, `state`, `observed`
#'   and `residual` (the residual that test gives the tile; `NA` where it is
#'   undefined).
#' @references
#' Rao, J. N. K., & Scott, A. J. (1984). On chi-squared tests for multiway
#' contingency tables with cell proportions estimated from survey data.
#' *The Annals of Statistics*, 12(1), 46--60. \doi{10.1214/aos/1176346391}
#'
#' Donner, A., & Klar, N. (1994). Methods for comparing event rates in
#' intervention studies when the unit of allocation is a cluster.
#' *American Journal of Epidemiology*, 140(3), 279--289.
#' \doi{10.1093/oxfordjournals.aje.a117247}
#'
#' Landis, J. R., Heyman, E. R., & Koch, G. G. (1978). Average partial
#' association in three-way contingency tables: A review and discussion of
#' alternative tests. *International Statistical Review*, 46(3), 237--254.
#' \doi{10.2307/1402373}
#'
#' Liang, K.-Y., & Zeger, S. L. (1986). Longitudinal data analysis using
#' generalized linear models. *Biometrika*, 73(1), 13--22.
#' \doi{10.1093/biomet/73.1.13}
#' @examples
#' d <- prepare_data(
#'   group_regulation_long,
#'   actor = "Actor",
#'   action = "Action",
#'   time = "Time"
#' )
#' model <- group_model(d, group = "Course")
#' # Students nested in teams
#' mosaic_test(model, actor = "Group")
#'
mosaic_test <- function(x, ...) {
  UseMethod("mosaic_test")
}

#' @export
#' @rdname mosaic_test
#' @param actor An optional actor identifier for sequences nested in actors:
#'   a column name of the non-sequence data, or a vector with one value per
#'   sequence. The default `NULL` makes every sequence its own actor.
#' @param method The tests to run, any of `"chisq"`, `"rao_scott"`,
#'   `"donner_klar"`, `"cmh"` and `"gee"`. The default runs all five.
#' @param level `"test"` (the default) for one row per test, `"cells"` for
#'   one row per cell per test.
mosaic_test.group_tna <- function(x, actor = NULL, method = nested_methods,
                                  level = "test", ...) {
  check_missing(x)
  check_class(x, "group_tna")
  check_actor(actor)
  level <- check_match(level, c("test", "cells"))
  mosaic_test_run(group_mosaic_counts(x, actor), method, level)
}

#' @export
#' @rdname mosaic_test
#' @param group For a `tna_data` object: a column name of the (meta) data, or
#'   a vector of group indicators with one value per sequence.
mosaic_test.tna_data <- function(x, group, actor = NULL,
                                 method = nested_methods, level = "test",
                                 ...) {
  check_missing(x)
  check_class(x, "tna_data")
  check_missing(group)
  check_actor(actor)
  level <- check_match(level, c("test", "cells"))
  group <- tna_data_group(x, group)
  mosaic_test_run(data_mosaic_counts(x, group, actor), method, level)
}

#' Run the Requested Tests on One Count Array
#'
#' @param counts An `array`, groups x states x actors.
#' @param method A `character` vector of tests.
#' @param level `"test"` or `"cells"`.
#' @noRd
mosaic_test_run <- function(counts, method, level) {
  stopifnot_(
    is.character(method) && length(method) >= 1L &&
      all(method %in% nested_methods) && !anyDuplicated(method),
    "Argument {.arg method} must name tests among
     {.val {nested_methods}}, without duplicates."
  )
  fits <- lapply(method, function(m) {
    if (length(method) == 1L) {
      return(nested_fit(counts, m))
    }
    # A test that cannot run on this design becomes a row with the reason
    tryCatch(
      nested_fit(counts, m),
      tna_error_nested = function(e) {
        msg <- gsub("\\s+", " ", cli::ansi_strip(conditionMessage(e)))
        sub("\\s*[(;].*$", "", msg)
      }
    )
  })
  tab <- rowSums(counts, dims = 2L)
  if (level == "cells") {
    out <- do.call(
      rbind,
      lapply(seq_along(method), function(i) {
        res <- ifelse_(
          is.character(fits[[i]]),
          rep(NA_real_, length(tab)),
          as.vector(fits[[i]]$residuals)
        )
        data.frame(
          method = method[i],
          group = rep(rownames(tab), times = ncol(tab)),
          state = rep(colnames(tab), each = nrow(tab)),
          observed = as.vector(tab),
          residual = res
        )
      })
    )
    rownames(out) <- NULL
    return(out)
  }
  gee_note <- paste0(
    "Wald test with a cluster-robust covariance; liberal unless the actors ",
    "are many relative to the degrees of freedom"
  )
  out <- do.call(
    rbind,
    lapply(seq_along(method), function(i) {
      f <- fits[[i]]
      if (is.character(f)) {
        return(
          data.frame(
            method = method[i], test = nested_labels[[method[i]]],
            statistic = NA_real_, df = NA_real_, df2 = NA_real_,
            p_value = NA_real_, n = as.integer(sum(tab)), actors = NA_integer_,
            design_effect = NA_real_, icc = NA_real_, note = f
          )
        )
      }
      cbind(
        method = method[i],
        f$test,
        note = ifelse_(method[i] == "gee", gee_note, NA_character_)
      )
    })
  )
  rownames(out) <- NULL
  out
}
