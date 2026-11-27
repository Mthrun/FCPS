ClusterCIndex = function(Cls, DataOrDistances, DistanceMethod = "euclidean",
                         Silent = TRUE, ...) {
  # V=ClusterCIndex(Cls,Data)
  #
  # Hubert-Levin C-Index [Hubert/Levin, 1976]
  #
  # INPUT
  # Cls[1:n]                 Numeric, character or factor cluster labels; no missing labels
  # DataOrDistances          Data[1:n,1:d], dissimilarities[1:n,1:n] or a dist object
  #
  # OPTIONAL
  # DistanceMethod           Distance method; default "euclidean"; ignored for distances
  # Silent                   TRUE suppresses distance progress, not warnings/messages
  # ...                      Further arguments for parallelDist::parDist()
  #                          or stats::dist() if parallelDist is unavailable
  #
  # OUTPUT
  # List V with
  #   CIndex                   C-index in [0,1]; smaller values are better
  #   Object                   List of WithinSum, MinimumSum, MaximumSum, WithinPairCount
  #
  # DETAILS
  # Each unordered pair is used once, excluding the diagonal. If m
  # pairs are within clusters, C = (S - Smin)/(Smax - Smin), where
  # Smin/Smax sum the m smallest/largest distances among ALL pairs.
  # Zero is an ordinary cluster label. Undefined ratios yield NaN with a warning.
  #
  # Author: Michael Thrun, 11/2026
  #
  # [Hubert/Levin, 1976] Hubert, L. J., & Levin, J. R.: A general statistical framework for assessing categorical clustering in free recall, Psychological Bulletin, Vol. 83(6), pp. 1072-1080, DOI:10.1037/0033-2909.83.6.1072, 1976.
  #
  Input = internalClusterValidation(Cls, DataOrDistances, "ClusterCIndex",
                                    TRUE, DistanceMethod, Silent, ...)
  DataDists = Input$Data
  Cls = Input$Cls
  Pairs = lower.tri(DataDists)
  Distances = DataDists[Pairs]
  Within = outer(Cls, Cls, "==")[Pairs]
  PairCount = sum(Within)
  if (PairCount == 0 || PairCount == length(Distances)) {
    warning("ClusterCIndex: requires both within-cluster and between-cluster pairs")
    return(list(CIndex = NaN, Object = NULL))
  }
  Ordered = sort(Distances)
  WithinSum = sum(Distances[Within])
  MinimumSum = sum(utils::head(Ordered, PairCount))
  MaximumSum = sum(utils::tail(Ordered, PairCount))
  Score = (WithinSum - MinimumSum) / (MaximumSum - MinimumSum)
  if (MaximumSum == MinimumSum) {
    warning("ClusterCIndex: minimum and maximum distance sums are equal")
    Score = NaN
  }
  return(list(CIndex = Score,
              Object = list(WithinSum = WithinSum, MinimumSum = MinimumSum,
                            MaximumSum = MaximumSum, WithinPairCount = PairCount)))
}
