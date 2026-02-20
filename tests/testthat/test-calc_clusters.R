test_that("calc_clusters returns kmeans object", {
  x <- iris[, 1:2]
  km <- calc_clusters(x, 3)
  expect_s3_class(km, "kmeans")
})

test_that("calc_clusters errors with bad input", {
  expect_error(calc_clusters("not data", 3))
  expect_error(calc_clusters(iris[, 1:2], -1))
})
