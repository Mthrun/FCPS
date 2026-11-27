\name{ClusterSilhouette}
\alias{ClusterSilhouette}
\title{Mean Silhouette Width}
\description{
Mean Silhouette Width [Rousseeuw, 1987] evaluates a hard partition without a
reference classification. Mean silhouette width; larger values are better.
}
\usage{
ClusterSilhouette(Cls, DataOrDistances, DistanceMethod = "euclidean",
                             Silent = TRUE, ...)
}
\arguments{
\item{Cls}{Vector of length n containing arbitrary numeric, character, or factor
cluster labels. Missing labels and non-finite numeric labels are not allowed.
Rows and labels are matched by position. Zero is an ordinary cluster label; remove noise observations explicitly if they should not be evaluated.}
\item{DataOrDistances}{Finite numeric data matrix or data frame with n rows,
a symmetric n by n dissimilarity matrix with non-negative entries and a zero
diagonal, or a \code{dist} object. Matrices are recognized as dissimilarities
by \code{\link{IsDissimilarity}}. A square raw-data matrix satisfying that
test is therefore interpreted as distances. Each unordered pair is counted
once, without self-pairs.}
\item{DistanceMethod}{Distance method for feature data, passed to
\code{parallelDist::parDist()} or \code{stats::dist()} if \pkg{parallelDist}
is unavailable. Ignored for precomputed dissimilarities. Default:
\code{"euclidean"}.}
\item{Silent}{Logical scalar. Suppresses the progress message for distance
calculation when \code{TRUE}; warnings and missing-package messages remain.}
\item{...}{Further arguments for \code{parallelDist::parDist()} or its
\code{stats::dist()} fallback. Ignored for precomputed dissimilarities.}
}
\details{
\code{ClusterSilhouette} wraps \code{\link[cluster]{silhouette}} and returns
the observation-weighted mean silhouette width. A singleton has width zero.
At least two and at most n-1 clusters are required.

Malformed inputs cause an error. Undefined partitions produce a warning and return \code{NaN}. A missing optional \pkg{cluster} package gives \code{NaN}, a message, and an explanatory string in \code{Object}.

Pairwise distance storage is quadratic in the number of observations.
No observations are subsampled.

This function is also called by \code{\link{ClusterNoEstimation}}.
The standalone function evaluates one given partition without selecting a
number of clusters.
}
\value{
List of
\item{Silhouette}{Mean silhouette width; larger values are better.}
\item{Object}{The \code{silhouette} object with a \code{ClusterLabels} attribute mapping its consecutive labels to the input labels. Undefined partitions return \code{NULL}; a missing \pkg{cluster} package returns an explanatory string.}
}
\references{
[Rousseeuw, 1987] Rousseeuw, P. J.: Silhouettes: A graphical aid to the interpretation and validation of cluster analysis, Journal of Computational and Applied Mathematics, Vol. 20, pp. 53-65, \doi{10.1016/0377-0427(87)90125-7}, 1987.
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
if (requireNamespace("cluster", quietly = TRUE)) {
  V = ClusterSilhouette(Cls, Data)
  V$Silhouette
}
}
\keyword{cluster}
\concept{Internal clustering validation}
