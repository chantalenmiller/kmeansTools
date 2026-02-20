#' Calculate k-means clusters
#'
#' Runs k-means clustering on a numeric data frame or matrix.
#'
#' @param x A numeric data frame or matrix (rows = observations).
#' @param k Number of clusters (centers).
#' @param ... Extra arguments passed to stats::kmeans().
#'
#' @return A kmeans object.
#' @export
calc_clusters <- function(x, k, ...) {
  if (!is.data.frame(x) && !is.matrix(x)) {
    stop("x must be a data.frame or matrix")
  }
  x <- as.matrix(x)
  if (!is.numeric(x)) stop("x must be numeric")

  if (length(k) != 1 || is.na(k) || k < 1) {
    stop("k must be a positive integer")
  }
  k <- as.integer(k)

  stats::kmeans(x, centers = k, ...)
}
