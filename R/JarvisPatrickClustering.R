JarvisPatrickClustering = function(DataOrDistances, Knn, SharedNeighbors,
                                   PlotIt = FALSE, ...) {
  # Cls = JarvisPatrickClustering(DataOrDistances, Knn, SharedNeighbors)$Cls
  # Jarvis-Patrick clustering [Jarvis/Patrick, 1973].
  #
  # INPUT
  # DataOrDistances  Numeric data matrix (rows are observations), symmetric
  #                  distance matrix, or dist object.
  # Knn              Number of nearest neighbors, integer in 1:(n-1).
  # SharedNeighbors  Minimum number of shared neighbors, integer in 1:Knn,
  #                  following the convention of dbscan::jpclust.
  # OPTIONAL
  # PlotIt           Boolean. Plot the clustering with ClusterPlotMDS.
  # ...              Additional nearest-neighbor search arguments for jpclust.
  # OUTPUT
  # Cls              Named cluster-label vector; labels are preserved from dbscan.
  # Object           Complete result of dbscan::jpclust.
  #
  # Reference: Jarvis, R. A., and Patrick, E. A. (1973), IEEE Transactions
  # on Computers, C-22(11), 1025-1034, doi:10.1109/T-C.1973.223640.

  distance_input = IsDissimilarity(DataOrDistances)
  DataOrDistances = as.matrix(DataOrDistances)
  n = nrow(DataOrDistances)
  if (!is.numeric(DataOrDistances) || n < 2L || ncol(DataOrDistances) < 1L ||
      any(!is.finite(DataOrDistances))) {
    stop("DataOrDistances must contain finite numeric values and at least two observations.")
  }
  if (!is.numeric(Knn) || length(Knn) != 1L || !is.finite(Knn) ||
      Knn != floor(Knn) || Knn < 1L || Knn >= n) {
    stop("Knn must be an integer between 1 and the number of observations minus one.")
  }
  if (!is.numeric(SharedNeighbors) || length(SharedNeighbors) != 1L ||
      !is.finite(SharedNeighbors) || SharedNeighbors != floor(SharedNeighbors) ||
      SharedNeighbors < 1L || SharedNeighbors > Knn) {
    stop("SharedNeighbors must be an integer between 1 and Knn.")
  }
  if (!requireNamespace('dbscan', quietly = TRUE)) {
    message("Subordinate clustering package (dbscan) is missing. No computations are performed.")
    return(list(Cls = rep(1, n),
                Object = "Subordinate clustering package (dbscan) is missing. Please install it from 'Suggests'."))
  }
  Input = if (distance_input) as.dist(DataOrDistances) else DataOrDistances
  res = dbscan::jpclust(x = Input, k = Knn, kt = SharedNeighbors, ...)
  Cls = ClusterRename(res$cluster, DataOrDistances)
  if (PlotIt) ClusterPlotMDS(DataOrDistances, Cls)
  return(list(Cls = Cls, Object = res))
}
