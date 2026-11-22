GmeansClustering = function(Data, InitialClusterNo = 1, MaxClusterNo = Inf,
                           Significance = 0.0001, PlotIt = FALSE, ...) {
  # Cls = GmeansClustering(Data)$Cls
  # G-means estimates the number of clusters using Gaussianity tests
  # [Hamerly/Elkan, 2003].
  #
  # INPUT
  # Data              Numeric data matrix with observations in rows.
  # OPTIONAL
  # InitialClusterNo  Initial number of centers. Default: 1.
  # MaxClusterNo      Maximum number of centers, or Inf. Default: Inf.
  # Significance      Anderson-Darling test level, strictly between 0 and 1.
  #                   Default: 0.0001. Larger levels permit more splitting.
  # PlotIt            Boolean. Plot the clustering with ClusterPlotMDS.
  # ...               Arguments forwarded to gmeans::gmeans, including iter.max.
  # OUTPUT
  # Cls               Named cluster-label vector; the cluster count is estimated.
  # Object            Complete gmeans/kmeans result, including centers and settings.
  #
  # Reference: Hamerly, G., and Elkan, C. (2003), Learning the k in k-means,
  # Advances in Neural Information Processing Systems 16, pp. 281-288.

  if (inherits(Data, "dist")) stop("Data must contain observations, not distances.")
  Data = as.matrix(Data)
  if (!is.numeric(Data) || nrow(Data) < 2L || ncol(Data) < 1L || any(!is.finite(Data))) {
    stop("Data must contain finite numeric values and at least two observations.")
  }
  if (!is.numeric(InitialClusterNo) || length(InitialClusterNo) != 1L ||
      !is.finite(InitialClusterNo) || InitialClusterNo != floor(InitialClusterNo) ||
      InitialClusterNo < 1L || InitialClusterNo >= nrow(Data)) {
    stop("InitialClusterNo must be a positive integer smaller than the number of observations.")
  }
  if (!is.numeric(MaxClusterNo) || length(MaxClusterNo) != 1L ||
      is.na(MaxClusterNo) || MaxClusterNo < InitialClusterNo ||
      (is.finite(MaxClusterNo) && MaxClusterNo != floor(MaxClusterNo))) {
    stop("MaxClusterNo must be an integer at least InitialClusterNo, or Inf.")
  }
  if (!is.numeric(Significance) || length(Significance) != 1L ||
      !is.finite(Significance) || Significance <= 0 || Significance >= 1) {
    stop("Significance must be a number strictly between 0 and 1.")
  }
  if (!requireNamespace('gmeans', quietly = TRUE)) {
    message("Subordinate clustering package (gmeans) is missing. No computations are performed.")
    return(list(Cls = rep(1, nrow(Data)),
                Object = "Subordinate clustering package (gmeans) is missing. Please install it from 'Suggests'."))
  }
  res = gmeans::gmeans(x = Data, k_init = InitialClusterNo, k_max = MaxClusterNo,
                       level = Significance, ...)
  Cls = ClusterRename(res$cluster, Data)
  if (PlotIt) ClusterPlotMDS(Data, Cls)
  return(list(Cls = Cls, Object = res))
}
