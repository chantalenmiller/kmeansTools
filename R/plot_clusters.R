#' Plot k-means clustering result
#'
#' Plots a 2D scatterplot colored by cluster and overlays centers.
#'
#' @param x A numeric data frame/matrix with exactly 2 columns.
#' @param km A kmeans object returned by calc_clusters() or stats::kmeans().
#' @param ... Extra arguments passed to graphics::plot().
#'
#' @return Invisibly returns NULL.
#' @export
plot_clusters <- function(x, km, ...) {
  x <- as.matrix(x)

  if (ncol(x) != 2) stop("x must have exactly 2 columns for plotting")
  if (!inherits(km, "kmeans")) stop("km must be a kmeans object")

  graphics::plot(x, col = km$cluster, ...)
  graphics::points(km$centers, pch = 4, cex = 2, lwd = 2)

  invisible(NULL)
}
