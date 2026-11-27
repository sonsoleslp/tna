coarsen <- function(x, keep) {
  d <- as.data.frame(x)
  d[] <- lapply(d, function(col) ifelse(col %in% keep, "a", "b"))
  d
}

test_that("maat_cost can be applied", {
  expect_error(
    maat_cost(tna(engagement), tna(coarsen(engagement, "Active")), iter = 20),
    NA
  )
})

test_that("maat_cost refuses a single model", {
  expect_error(maat_cost(tna(engagement), iter = 20), "at least two models")
})

test_that("maat_cost refuses a coarsening that is not a collapse", {
  set.seed(1)
  bad <- as.data.frame(engagement)
  bad[] <- lapply(bad, function(col) sample(c("p", "q"), length(col), TRUE))
  expect_error(
    maat_cost(tna(engagement), tna(bad), iter = 20),
    "not a collapse"
  )
})

test_that("the two errors add, and the finest loses nothing", {
  r <- maat_cost(tna(engagement), tna(coarsen(engagement, "Active")), iter = 20)
  expect_s3_class(r, "tna_maat_cost")
  expect_equal(r$table$total, r$table$estimation + r$table$representation)
  expect_equal(r$table$representation[which.max(r$table$k)], 0)
})

test_that("lumpability is zero exactly when the collapse is lossless", {
  L <- tna:::maat_lumpability
  set.seed(2)
  k <- 6L
  p <- matrix(rgamma(k * k, 1), k, k)
  p <- p / rowSums(p)
  dimnames(p) <- list(paste0("s", 1:k), paste0("s", 1:k))
  pi <- rep(1 / k, k)
  names(pi) <- rownames(p)
  identity_map <- stats::setNames(rownames(p), rownames(p))
  expect_equal(L(p, identity_map, pi), 0)
  # a strongly lumpable partition: every member of a group sends the same
  # total mass to every group, so collapsing loses nothing
  q <- matrix(c(.5, .5, .2, .8), 2, 2)
  s <- c(.3, .7)
  pl <- rbind(
    c(q[1, 1] * s, q[1, 2] * s), c(q[1, 1] * s, q[1, 2] * s),
    c(q[2, 1] * s, q[2, 2] * s), c(q[2, 1] * s, q[2, 2] * s)
  )
  dimnames(pl) <- list(paste0("t", 1:4), paste0("t", 1:4))
  pil <- stats::setNames(rep(.25, 4), rownames(pl))
  expect_equal(L(pl, stats::setNames(c("A", "A", "B", "B"), rownames(pl)), pil), 0)
})

test_that("maat_merges separates alike pairs from merely rare ones", {
  m <- maat_merges(tna(engagement))
  expect_true(all(c("divergence", "cost", "redundant", "rare_only") %in% names(m)))
  expect_equal(nrow(m), choose(length(tna(engagement)$labels), 2))
  expect_false(any(m$redundant & m$rare_only))   # the two reasons are disjoint
  expect_true(all(m$divergence >= 0 & m$divergence <= 1))
})

test_that("maat_merges needs three states", {
  two <- tna(coarsen(engagement, "Active"))
  expect_error(maat_merges(two), "at least three states")
})
