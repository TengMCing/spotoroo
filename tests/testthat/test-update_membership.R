test_that("update_membership() works 1", {

  lon <- c(140, 141, 142, 143)
  lat <- c(-37, -37, -37, -37)
  global_membership <- c(1,1,2,0)
  local_membership <- c(1,1,1,1)
  indexes <- c(3,4)

  expect_equal(update_membership(lon,
                                 lat,
                                 global_membership,
                                 local_membership,
                                 indexes),
               c(1,1,2,2)
               )
})


test_that("update_membership() works 2", {

  lon <- c(140, 141, 142, 143)
  lat <- c(-37, -37, -37, -37)
  global_membership <- c(0,0,0,0)
  local_membership <- c(1,2,3,4)
  indexes <- c(1,2,3,4)

  expect_equal(update_membership(lon,
                                 lat,
                                 global_membership,
                                 local_membership,
                                 indexes),
               c(1,2,3,4)
  )
})


test_that("update_membership() works 3", {

  lon <- c(140, 141, 142, 143, 144)
  lat <- c(-37, -37, -37, -37, -37)
  global_membership <- c(1,1,2,0,0)
  local_membership <- c(1,1,1,1,2)
  indexes <- c(1,2,3,4,5)

  expect_equal(update_membership(lon,
                                 lat,
                                 global_membership,
                                 local_membership,
                                 indexes),
               c(1,1,2,2,3)
  )
})


# An independent implementation of the documented rule, used as a reference.
# A newly labelled hot spot takes the label of the nearest already labelled hot
# spot in its local cluster (ties go to the lowest window position); new points
# whose local cluster contains no labelled hot spot are given successive new
# labels (taken from the sorted unique labels of that subset).
ref_update_membership <- function(lon, lat, global_membership, local_membership, indexes) {
  k <- length(indexes)
  lm <- local_membership[seq_len(k)]
  window <- global_membership[indexes]
  out <- global_membership
  maxg <- max(global_membership)

  if (sum(window) == 0) {
    out[indexes] <- as.numeric(factor(lm)) + maxg
    return(out)
  }

  if (all(window != 0)) return(out)

  fin <- window
  new_p <- which(fin == 0)
  old_p <- which(fin != 0)
  shared <- unique(lm[old_p])
  type1 <- new_p[lm[new_p] %in% shared]
  type2 <- new_p[!lm[new_p] %in% shared]

  for (i in type1) {
    current_old <- old_p[lm[old_p] == lm[i]]
    d <- dist_point_to_vector(lon[indexes[i]], lat[indexes[i]],
                              lon[indexes[current_old]],
                              lat[indexes[current_old]])
    fin[i] <- fin[current_old[which.min(d)]]
  }

  if (length(type2) != 0) {
    fin[type2] <- as.numeric(factor(lm[type2])) + maxg
  }

  out[indexes] <- fin
  out
}

random_membership_scenario <- function() {
  n <- sample(1:120, 1)
  lon <- round(runif(n, 141, 141.2), 4)
  lat <- round(runif(n, -37.2, -37), 4)

  # a few duplicated coordinates make distance ties likely
  if (n >= 4) {
    dup <- sample(seq_len(n), 2)
    lon[dup] <- lon[dup[1]]
    lat[dup] <- lat[dup[1]]
  }

  k <- sample(0:n, 1)
  indexes <- if (k == 0) integer(0) else sort(sample(seq_len(n), k))
  m <- sample(1:6, 1)
  local <- if (k == 0) numeric(0) else sample(1:m, k, replace = TRUE)

  global <- numeric(n)
  n_old <- sample(0:k, 1)
  if (n_old > 0) {
    global[indexes[sample(k, n_old)]] <- sample(1:5, n_old, replace = TRUE)
  }

  # labelled hot spots outside the window must never be used
  outside <- setdiff(seq_len(n), indexes)
  if (length(outside) > 0 && runif(1) < 0.5) {
    global[outside] <- sample(1:5, length(outside), replace = TRUE)
  }

  # Sometimes make `local_membership` longer than the window, which the R
  # implementation tolerated when the window is mixed (it only indexes the
  # window positions). The all-new branch of the R code recycled the extra
  # labels instead, so that combination is not generated.
  if (k > 0 && n_old > 0 && n_old < k && runif(1) < 0.25) {
    local <- c(local, sample(1:m, 2, replace = TRUE))
  }

  list(lon = lon, lat = lat, global = global, local = local, indexes = indexes)
}

test_that("update_membership() matches the reference rules on random windows", {
  set.seed(2024)
  for (iter in 1:300) {
    s <- random_membership_scenario()
    expect_identical(
      update_membership(s$lon, s$lat, s$global, s$local, s$indexes),
      ref_update_membership(s$lon, s$lat, s$global, s$local, s$indexes),
      info = paste("random scenario", iter)
    )
  }
})

test_that("update_membership() breaks distance ties by window position", {
  # The new hot spot sits exactly between two labelled ones.
  lon <- c(140, 141.5, 140.75)
  lat <- c(-37, -37, -37)
  global_membership <- c(1, 2, 0)
  local_membership <- c(1, 1, 1)
  expect_equal(update_membership(lon, lat, global_membership, local_membership, 1:3),
               c(1, 2, 1))

  # ... and when the order is reversed, the first of the tied candidates wins.
  expect_equal(update_membership(lon, lat, c(2, 1, 0), local_membership, 1:3),
               c(2, 1, 2))
})

test_that("update_membership() ignores labelled hot spots outside the window", {
  # Index 2 is labelled and much closer, but it is not in the window.
  lon <- c(140, 140.01, 141)
  lat <- c(-37, -37, -37)
  global_membership <- c(9, 7, 0)
  local_membership <- c(1, 1, 1)
  expect_equal(update_membership(lon, lat, global_membership, local_membership, c(1, 3)),
               c(9, 7, 9))
})

test_that("update_membership() numbers completely new clusters after the maximum", {
  # the maximum is 3, and it sits outside the window
  global_membership <- c(0, 0, 0, 0, 3)
  local_membership <- c(2, 1, 2, 1)
  # factor levels of c(2, 1, 2, 1) are 1, 2 -> 3 + 1 and 3 + 2
  expect_equal(update_membership(rep(141, 5), rep(-37, 5),
                                 global_membership, local_membership, 1:4),
               c(5, 4, 5, 4, 3))

  # type 2 labels are ranked within the type 2 subset only, in sorted order
  lon <- c(140, 141, 142, 143)
  global_membership <- c(1, 1, 0, 0)
  local_membership <- c(1, 1, 5, 3)
  expect_equal(update_membership(lon, rep(-37, 4), global_membership,
                                 local_membership, 1:4),
               c(1, 1, 3, 2))

  # out-of-order labels must not leak their value into the new numbering:
  # position 4 shares local cluster 1 with the labelled points, so it takes
  # their label; position 3 is type 2 and becomes max + 1
  expect_equal(update_membership(lon, rep(-37, 4), c(2, 2, 0, 0),
                                 c(1, 1, 3, 1), 1:4),
               c(2, 2, 3, 2))
})

test_that("update_membership() leaves an all-old window alone", {
  global_membership <- c(4, 5, 0, 0)
  out <- update_membership(rep(141, 4), rep(-37, 4), global_membership,
                           c(1, 1, 1, 1), c(1, 2))
  expect_equal(out, global_membership)

  # the input is not modified in place
  expect_equal(global_membership, c(4, 5, 0, 0))
})

test_that("update_membership() handles an empty window", {
  global_membership <- c(1, 0, 2)
  expect_equal(update_membership(rep(141, 3), rep(-37, 3), global_membership,
                                 numeric(0), integer(0)),
               global_membership)
})

test_that("update_membership() rejects invalid input", {
  lon <- c(140, 141)
  lat <- c(-37, -37)
  expect_error(update_membership(lon, lat, c(0, 0), c(1, 1), c(1, 3)),
               "invalid hot spot index")
  expect_error(update_membership(lon, lat, c(0, 0), c(1, 1), c(0, 1)),
               "invalid hot spot index")
  expect_error(update_membership(lon, lat, c(0, 0), c(1, 1), c(NA, 1)),
               "invalid hot spot index")
  expect_error(update_membership(lon, lat, c(0, 0), 1, c(1, 2)),
               "at least as long as")
  expect_error(update_membership(lon, -37, c(0, 0), c(1, 1), c(1, 2)),
               "same length as")
})
