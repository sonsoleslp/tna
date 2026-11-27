# Mosaics of nested counts: plot_mosaic(actor = ) and the Rao-Scott engine ----

# A 2 x 3 table of each of 5 actors
rs_counts <- function() {
  array(
    c(3, 1, 4, 1, 5, 9, 2, 6, 5, 3, 5, 8, 9, 7, 9, 3, 2, 3,
      8, 4, 6, 2, 6, 4, 3, 3, 8, 3, 2, 7),
    dim = c(2, 3, 5)
  )
}

test_that("Rao-Scott matches the values of Nestimate's implementation", {
  # Reference: Nestimate:::.nested_association(rs_counts(), "rao_scott"),
  # Nestimate 1.0.24, which reproduces survey::svychisq() for an unweighted
  # cluster sample.
  fit <- rao_scott(rs_counts())
  expect_equal(
    as.vector(fit$residuals),
    c(-0.069022957815, 0.069022957815, 4.496466965702,
      -4.496466965702, -3.387868968666, 3.387868968666),
    tolerance = 1e-10
  )
  expect_equal(fit$test$statistic, 16.0909781559, tolerance = 1e-10)
  expect_equal(fit$test$df, 1.53915263151, tolerance = 1e-10)
  expect_equal(fit$test$df2, 6.15661052606, tolerance = 1e-10)
  expect_equal(fit$test$p_value, 0.00451663276348, tolerance = 1e-10)
  expect_equal(fit$test$design_effect, 0.332599115219, tolerance = 1e-10)
  expect_identical(fit$test$actors, 5L)
})

test_that("with one observation per actor the residuals are chisq.test()'s", {
  set.seed(1)
  g <- sample(1:2, 300, replace = TRUE)
  s <- sample(1:4, 300, replace = TRUE)
  one <- array(0, c(2, 4, 300))
  one[cbind(g, s, seq_len(300))] <- 1
  pearson <- suppressWarnings(
    stats::chisq.test(table(factor(g, 1:2), factor(s, 1:4)))
  )$stdres
  expect_equal(
    unname(rao_scott(one)$residuals),
    unname(unclass(pearson)),
    tolerance = 1e-12
  )
})

test_that("the order of the actors does not change the result", {
  n <- rs_counts()
  a <- rao_scott(n)
  b <- rao_scott(n[, , c(5, 2, 4, 1, 3)])
  expect_equal(a$residuals, b$residuals, tolerance = 1e-12)
  expect_equal(a$test, b$test, tolerance = 1e-12)
})

test_that("swapping the groups swaps the rows of the residuals", {
  n <- rs_counts()
  a <- rao_scott(n)
  b <- rao_scott(n[2:1, , ])
  expect_equal(unname(a$residuals[2:1, ]), unname(b$residuals), tolerance = 1e-12)
  expect_equal(a$test$statistic, b$test$statistic, tolerance = 1e-12)
})

test_that("empty states are left out and get no residual", {
  n <- array(0, c(2, 4, 5))
  n[, 1:3, ] <- rs_counts()
  fit <- rao_scott(n)
  expect_true(all(is.na(fit$residuals[, 4])))
  expect_equal(
    unname(fit$residuals[, 1:3]),
    unname(rao_scott(rs_counts())$residuals),
    tolerance = 1e-12
  )
})

test_that("fewer than two actors is an error", {
  expect_error(rao_scott(rs_counts()[, , 1, drop = FALSE]), "two actors")
})

# ---- plot_mosaic(actor = ) ----

# Twelve actors with five identical sequences each (as in test-actor.R):
# actors 1-4 in group "x", 5-8 in "y", 9-12 with sequences in both.
mosaic_wide <- function() {
  patterns <- list(
    c("A", "A", "A", "B"), c("B", "C", "C", "C"),
    c("C", "A", "B", "A"), c("A", "B", "C", "B")
  )
  actor <- rep(seq_len(12L), each = 5L)
  wide <- as.data.frame(do.call(rbind, patterns[(actor - 1L) %% 4L + 1L]))
  names(wide) <- paste0("T", 1:4)
  wide$actor <- actor
  wide$grp <- ifelse(
    actor <= 4L,
    "x",
    ifelse(actor <= 8L, "y", rep(c("x", "y", "y", "x", "y"), 12L))
  )
  wide
}

test_that("plot_mosaic() of a group_tna takes actor", {
  rlang::local_options(rlib_message_verbosity = "quiet")
  wide <- mosaic_wide()
  model <- group_model(wide, cols = T1:T4, group = "grp")
  plain <- plot_mosaic(model)
  nested <- plot_mosaic(model, actor = "actor")
  expect_s3_class(nested, "ggplot")
  expect_match(nested$labels$subtitle, "^Rao-Scott F")
  expect_match(nested$labels$subtitle, "12 actors")
  expect_null(plain$labels$subtitle)
  # the tiles hold the same counts
  expect_equal(nested$data$freq, plain$data$freq, ignore_attr = TRUE)
  # a vector of actor identifiers gives the same plot as the column
  by_vector <- plot_mosaic(model, actor = wide$actor)
  expect_identical(by_vector$data, nested$data)
})

test_that("nesting shrinks residuals when actors cluster the states", {
  rlang::local_options(rlib_message_verbosity = "quiet")
  d <- prepare_data(
    group_regulation_long,
    actor = "Actor",
    action = "Action",
    time = "Time"
  )
  model <- group_model(d, group = "Course")
  plain <- plot_mosaic(model)$data$stdres
  nested <- plot_mosaic(model, actor = "Group")$data$stdres
  # residuals keep their sign; the design effects change their size
  expect_identical(sign(nested), sign(plain))
  expect_false(isTRUE(all.equal(nested, plain)))
})

test_that("plot_mosaic() of tna_data takes actor", {
  rlang::local_options(rlib_message_verbosity = "quiet")
  d <- prepare_data(
    group_regulation_long,
    actor = "Actor",
    action = "Action",
    time = "Time"
  )
  plain <- plot_mosaic(d, group = "Course")
  nested <- plot_mosaic(d, group = "Course", actor = "Group")
  expect_match(nested$labels$subtitle, "200 actors")
  expect_equal(nested$data$freq, plain$data$freq, ignore_attr = TRUE)
})

test_that("actor errors: unknown column, missing values, one actor", {
  rlang::local_options(rlib_message_verbosity = "quiet")
  wide <- mosaic_wide()
  model <- group_model(wide, cols = T1:T4, group = "grp")
  expect_error(plot_mosaic(model, actor = "nope"), "nope")
  ids <- wide$actor
  ids[1] <- NA
  expect_error(plot_mosaic(model, actor = ids), "missing values")
  expect_error(plot_mosaic(model, actor = rep(1, nrow(wide))), "two actors")
})

test_that("each tile's row and column labels match its count", {
  rlang::local_options(rlib_message_verbosity = "quiet")
  wide <- mosaic_wide()
  model <- group_model(wide, cols = T1:T4, group = "grp")
  p <- plot_mosaic(model)
  long <- data.frame(
    grp = rep(wide$grp, times = 4),
    state = unlist(wide[paste0("T", 1:4)], use.names = FALSE)
  )
  tab <- table(long$grp, long$state)
  expect_equal(
    p$data$freq,
    as.vector(tab[cbind(p$data$row, p$data$col)]),
    ignore_attr = TRUE
  )
})

# ---- mosaic_test() ----

test_that("each test matches the values of Nestimate's implementation", {
  # Reference: Nestimate:::.mosaic_test_run(counts, ..., method), 1.0.24
  ref <- list(
    chisq = c(10.7036901953, 2, 0.00473939827443),
    rao_scott = c(16.0909781559, 1.53915263151, 0.00451663276348),
    cmh = c(10.1106845937, 2, 0.00637518418325),
    gee = c(31.3407081427, 2, 1.5647742738e-07)
  )
  for (m in names(ref)) {
    t <- mosaic_test_run(rs_counts(), m, "test")
    expect_equal(
      c(t$statistic, t$df, t$p_value), ref[[m]],
      tolerance = 1e-9, label = m
    )
  }
  # Donner-Klar needs actors nested in the groups
  g <- array(0, c(2, 3, 6))
  g[1, , 1:3] <- c(5, 2, 1, 4, 3, 2, 6, 1, 1)
  g[2, , 4:6] <- c(1, 4, 4, 2, 3, 5, 1, 5, 3)
  dk <- mosaic_test_run(g, "donner_klar", "test")
  expect_equal(
    c(dk$statistic, dk$df, dk$p_value, dk$icc, dk$design_effect),
    c(12.2378195489, 2, 0.00220085408294, -0.0667692787475, 1),
    tolerance = 1e-9
  )
})

test_that("mosaic_test() of a group_tna gives one row per test", {
  rlang::local_options(rlib_message_verbosity = "quiet")
  d <- prepare_data(
    group_regulation_long,
    actor = "Actor",
    action = "Action",
    time = "Time"
  )
  model <- group_model(d, group = "Course")
  out <- mosaic_test(model, actor = "Group")
  expect_s3_class(out, "data.frame")
  expect_identical(out$method, nested_methods)
  expect_named(
    out,
    c("method", "test", "statistic", "df", "df2", "p_value", "n", "actors",
      "design_effect", "icc", "note")
  )
  expect_identical(out$n, rep(27533L, 5L))
  # students are nested in teams, each team in one course: CMH cannot run
  expect_true(is.na(out$statistic[out$method == "cmh"]))
  expect_match(out$note[out$method == "cmh"], "vary within actors")
  # the Rao-Scott row is the test that plot_mosaic(actor = ) reports
  rs <- out[out$method == "rao_scott", ]
  expect_match(
    plot_mosaic(model, actor = "Group")$labels$subtitle,
    sprintf("F\\(%.2f, %.1f\\) = %.2f", rs$df, rs$df2, rs$statistic)
  )
  # a test asked for alone raises its error
  expect_error(
    mosaic_test(model, actor = "Group", method = "cmh"),
    class = "tna_error_nested"
  )
})

test_that("mosaic_test() cells hold the residuals of the plot", {
  rlang::local_options(rlib_message_verbosity = "quiet")
  d <- prepare_data(
    group_regulation_long,
    actor = "Actor",
    action = "Action",
    time = "Time"
  )
  cells <- mosaic_test(
    d, group = "Course", actor = "Group", method = "rao_scott",
    level = "cells"
  )
  plot_data <- plot_mosaic(d, group = "Course", actor = "Group")$data
  key <- paste(cells$group, cells$state)
  expect_equal(
    cells$residual[match(paste(plot_data$row, plot_data$col), key)],
    plot_data$stdres
  )
  expect_equal(sum(cells$observed), 27533)
})

test_that("without actor every sequence is its own actor", {
  rlang::local_options(rlib_message_verbosity = "quiet")
  model <- group_model(engagement, group = rep(1:2, length.out = 1000))
  a <- mosaic_test(model, method = c("chisq", "rao_scott"))
  b <- mosaic_test(model, actor = seq_len(1000), method = c("chisq", "rao_scott"))
  expect_equal(a, b)
  expect_identical(a$actors[2], 1000L)
})

test_that("mosaic_test() rejects unknown methods", {
  model <- group_model(engagement, group = rep(1:2, length.out = 1000))
  expect_error(mosaic_test(model, method = "glmm"), "method")
})
