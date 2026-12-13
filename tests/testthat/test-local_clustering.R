# A brute-force reference for local_clustering(): plain breadth-first search
# over all pairs, with the distances taken from dist_point_to_vector() instead
# of the C routine's own formula. This pins both the membership rules (a cluster
# is a connected component, numbered by its lowest indexed member) and the
# distance semantics (geodist's "cheap" measure).
ref_local_clustering <- function(lon, lat, adjDist) {
  n <- length(lon)
  seen <- rep(FALSE, n)
  membership <- numeric(n)
  label <- 0

  for (i in seq_len(n)) {
    if (seen[i]) next
    label <- label + 1
    seen[i] <- TRUE
    membership[i] <- label
    queue <- i

    while (length(queue) > 0) {
      p <- queue[[1]]
      queue <- queue[-1]
      d <- dist_point_to_vector(lon[p], lat[p], lon, lat)
      hit <- which(!seen & d <= adjDist)
      if (length(hit) > 0) {
        seen[hit] <- TRUE
        membership[hit] <- label
        queue <- c(queue, hit)
      }
    }
  }

  membership
}

expect_same_clustering <- function(lon, lat, adjDist) {
  expect_equal(local_clustering(lon, lat, adjDist),
               ref_local_clustering(lon, lat, adjDist))
}

test_that("local_clustering() finds the same clusters as a brute-force search", {
  # Two dense clusters far apart, plus scattered points in between.
  set.seed(1)
  lon <- c(rnorm(40, 141.00, 0.004), rnorm(40, 141.50, 0.004), runif(30, 141.1, 141.4))
  lat <- c(rnorm(40, -37.80, 0.004), rnorm(40, -37.90, 0.004), runif(30, -37.85, -37.85))
  expect_same_clustering(lon, lat, 3000)

  # A single chain: every point is a neighbour of the next one only.
  lon <- 141 + seq(0, 0.06, length.out = 30)
  lat <- rep(-37, 30)
  expect_same_clustering(lon, lat, 1000)

  # Nothing within `adjDist`.
  expect_same_clustering(runif(50, 141, 146), runif(50, -38, -35), 1000)
})

test_that("local_clustering() agrees on real windows", {
  time_id <- transform_time_id(hotspots$obsTime, "h", 1)

  # A handful of windows of different sizes, including the largest ones.
  sizes <- vapply(seq_len(max(time_id)), function(t) {
    sum(time_id >= max(1, t - 24) & time_id <= t)
  }, numeric(1))
  windows <- c(which(sizes == max(sizes))[1],
               which(sizes >= 100)[c(1, length(which(sizes >= 100)))],
               which(sizes >= 10)[1])

  for (t in windows) {
    idx <- which(time_id >= max(1, t - 24) & time_id <= t)
    expect_same_clustering(hotspots$lon[idx], hotspots$lat[idx], 3000)
  }
})

test_that("local_clustering() keeps degenerate cases intact", {
  expect_equal(local_clustering(141, -37, 3000), 1)
  expect_equal(local_clustering(141 + c(0, 0.001, 0.002), rep(-37, 3), 3000), c(1, 1, 1))

  # A tolerance just above the separation is a neighbour, just below is not.
  # (The test is deliberately not made at exact equality: `dist_point_to_vector()`
  # and the C routine may round the last bit differently across platforms.)
  d <- dist_point_to_vector(141, -37, 141.02, -37)
  expect_equal(local_clustering(c(141, 141.02), c(-37, -37), d * (1 + 1e-9)), c(1, 1))
  expect_equal(local_clustering(c(141, 141.02), c(-37, -37), d * (1 - 1e-9)), c(1, 2))

  # Duplicated coordinates still produce one cluster.
  expect_equal(local_clustering(rep(141.1, 20), rep(-37.1, 20), 3000), rep(1, 20))
})

test_that("local_clustering() matches the reference on random windows", {
  set.seed(7)
  for (iter in 1:60) {
    n_cluster <- sample(1:4, 1)
    lon <- unlist(lapply(seq_len(n_cluster), function(j) {
      rnorm(sample(5:60, 1), runif(1, 141, 142), runif(1, 0.0005, 0.02))
    }))
    lat <- unlist(lapply(seq_len(n_cluster), function(j) {
      rnorm(sample(5:60, 1), runif(1, -38, -36), runif(1, 0.0005, 0.02))
    }))
    n <- min(length(lon), length(lat))
    lon <- lon[seq_len(n)]
    lat <- lat[seq_len(n)]
    expect_same_clustering(lon, lat, sample(c(1000, 3000, 10000), 1))
  }
})

test_that("local_clustering() falls back correctly when the grid is too large", {
  # A tolerance of a millimetre makes the grid larger than the cell cap, so the
  # plain all-pairs search is used instead.
  lon <- c(141 + runif(300, 0, 0.2), 141.5)
  lat <- c(-37 + runif(300, 0, 0.2), -36.8)
  expect_equal(local_clustering(lon, lat, 1e-3),
               seq_along(lon))

  # Duplicated coordinates are neighbours even at a tiny tolerance.
  expect_equal(local_clustering(rep(141, 10), rep(-37, 10), 1e-3),
               rep(1, 10))
  expect_same_clustering(c(141, 141.0001, 141), c(-37, -37, -37), 1e-3)
})

test_that("local_clustering() rejects invalid input", {
  expect_error(local_clustering(141, -37, 0), "positive number")
  expect_error(local_clustering(141, -37, -1), "positive number")
  expect_error(local_clustering(141, -37, NA_real_), "positive number")
  expect_error(local_clustering(141, -37, Inf), "positive number")
  expect_error(local_clustering(141:142, -37, 3000), "same length")
  expect_equal(local_clustering(numeric(0), numeric(0), 3000), numeric(0))
})
