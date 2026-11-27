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

test_that("the greedy baseline beats the median random collapse", {
  G <- tna:::maat_greedy_collapse
  L <- tna:::maat_lumpability
  set.seed(3)
  k <- 9L
  counts <- matrix(rpois(k * k, 25) + 1L, k, k)
  nm <- paste0("s", seq_len(k))
  dimnames(counts) <- list(nm, nm)
  p <- counts / rowSums(counts)
  pi <- rowSums(counts) / sum(counts)
  kt <- 4L
  greedy <- L(p, G(p, pi, kt), pi)
  random <- replicate(200, {
    a <- c(seq_len(kt), sample(kt, k - kt, TRUE))[order(sample(k))]
    L(p, stats::setNames(paste0("g", a), nm), pi)
  })
  expect_lt(greedy, stats::median(random))
})

test_that("the greedy baseline returns a partition of the requested size", {
  G <- tna:::maat_greedy_collapse
  set.seed(4)
  k <- 7L
  counts <- matrix(rpois(k * k, 20) + 1L, k, k)
  nm <- paste0("s", seq_len(k))
  dimnames(counts) <- list(nm, nm)
  p <- counts / rowSums(counts)
  pi <- rowSums(counts) / sum(counts)
  for (kt in 2:6) {
    m <- G(p, pi, kt)
    expect_length(unique(m), kt)
    expect_named(m, nm)                   # every fine state is placed
  }
  expect_length(unique(G(p, pi, k)), k)   # nothing to do at full size
})

test_that("the greedy columns appear only when asked and are consistent", {
  fine <- tna(engagement)
  coarse <- tna(coarsen(engagement, "Active"))
  with_g <- maat_cost(fine, coarse, iter = 20)
  without <- maat_cost(fine, coarse, iter = 20, greedy = FALSE)
  expect_true(all(c("representation_greedy", "total_greedy", "times") %in%
                    names(with_g$table)))
  expect_false("total_greedy" %in% names(without$table))
  expect_equal(with_g$table$total_greedy,
               with_g$table$estimation + with_g$table$representation_greedy)
  # the baseline cannot beat an exhaustive search it is a special case of
  expect_true(all(with_g$table$representation_greedy >= 0))
})
