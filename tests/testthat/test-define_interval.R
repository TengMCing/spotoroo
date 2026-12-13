ref_define_interval <- function(timeID, t, activeTime) {
  left <- max(1, t - activeTime)
  right <- t
  indexes <- (timeID >= left) & (timeID <= right)
  if (!any(indexes, na.rm = TRUE)) return(NULL)
  which(indexes)
}

test_that("multiplication works", {
  timeID <- c(1,1,3,4,5,6,7)
  expect_equal(define_interval(timeID, 3, 3),
               c(1,2,3))
})

test_that("define_interval() returns the same indexes as the interval definition", {

  set.seed(2026)

  for (i in 1:200) {
    n <- sample(1:60, 1)
    timeID <- sample(1:sample(1:25, 1), n, replace = TRUE)
    if (i %% 10 == 0) timeID <- timeID[sample(n)] # unsorted
    activeTime <- sample(c(0, 1, 3, 24), 1)
    time_index <- prepare_time_index(timeID)

    for (t in c(0, 1, sample(1:30, 5), 40)) {
      expected <- ref_define_interval(timeID, t, activeTime)
      expect_identical(define_interval(timeID, t, activeTime), expected)
      expect_identical(define_interval(timeID, t, activeTime, time_index), expected)
    }
  }

})

test_that("define_interval() handles gaps, clamping and missing values", {

  # empty windows inside the range
  timeID <- c(1, 1, 7, 8)
  expect_identical(define_interval(timeID, 4, 2), ref_define_interval(timeID, 4, 2))
  expect_null(define_interval(timeID, 4, 2))

  # activeTime larger than t clamps the left bound to 1
  expect_identical(define_interval(timeID, 2, 24), c(1L, 2L))

  # beyond the last timestamp
  expect_null(define_interval(timeID, 20, 3))

  # missing time indexes are never selected
  with_na <- c(1, NA, 3, 3, NA, 5)
  expect_identical(define_interval(with_na, 3, 0), c(3L, 4L))
  expect_identical(define_interval(with_na, 6, 24), ref_define_interval(with_na, 6, 24))

})
