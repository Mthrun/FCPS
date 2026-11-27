\name{ClusterCalinskiHarabaszIndex}
\alias{ClusterCalinskiHarabaszIndex}
\title{Calinski-Harabasz Variance-Ratio Criterion}
\description{
Calinski-Harabasz Variance-Ratio Criterion [Calinski/Harabasz, 1974] evaluates a hard partition without a
reference classification. Variance-ratio criterion; larger values are better.
}
\usage{
ClusterCalinskiHarabaszIndex(Cls, Data)
}
\arguments{
\item{Cls}{Vector of length n containing arbitrary numeric, character, or factor
cluster labels. Missing labels and non-finite numeric labels are not allowed.
Rows and labels are matched by position. Zero is an ordinary cluster label; remove noise observations explicitly if they should not be evaluated.}
\item{Data}{Finite numeric matrix or data frame with n observations in rows
and d variables in columns. Feature data are required, not precomputed
dissimilarities. Euclidean geometry and arithmetic centroids are used.
Data are not standardized automatically.}
}
\details{
\code{ClusterCalinskiHarabaszIndex} calculates
\deqn{CH = \frac{B/(k-1)}{W/(n-k)},}
where W is the sum of squared distances to assigned cluster centroids and B
is the sum of squared distances from cluster centroids to the global mean,
weighted by cluster size. It requires \eqn{2 \leq k < n}.

Malformed inputs cause an error. Invalid partitions or zero within-cluster dispersion produce a warning. Undefined values are returned as \code{NaN}; zero within-cluster dispersion with a positive numerator gives \code{Inf}.

This function is also called by \code{\link{ClusterNoEstimation}}.
The standalone function evaluates one given partition without selecting a
number of clusters.
}
\value{
List of
\item{CalinskiHarabaszIndex}{Variance-ratio criterion; larger values are better.}
\item{Object}{List of \code{WithinSS}, \code{BetweenSS}, \code{Centers}, \code{ClusterSizes} and \code{ClusterLabels}. Center rows and sizes follow \code{ClusterLabels}. Invalid partitions return \code{NULL}.}
}
\references{
[Calinski/Harabasz, 1974] Calinski, T., & Harabasz, J.: A dendrite method for cluster analysis, Communications in Statistics, Vol. 3(1), pp. 1-27, \doi{10.1080/03610927408827101}, 1974.
}
\author{
Michael Thrun
}
\seealso{
\code{\link{ClusterNoEstimation}},
\code{\link{ClusterDunnIndex}},
\code{\link{ClusterDaviesBouldinIndex}}
}
\examples{
Data = matrix(c(0, 1, 2, 10, 11, 12), ncol = 1)
Cls = rep(c(10, 20), each = 3)
V = ClusterCalinskiHarabaszIndex(Cls, Data)
V$CalinskiHarabaszIndex
}
\keyword{cluster}
\concept{Internal clustering validation}
