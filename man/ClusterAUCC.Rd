\name{ClusterAUCC}
\alias{ClusterAUCC}
\title{Area under the ROC Curve for Clustering}
\description{
Area under the ROC Curve for Clustering [Jaskowiak et al., 2022] evaluates a hard partition without a
reference classification. Area under the clustering ROC curve in [0,1]; larger is better.
}
\usage{
ClusterAUCC(Cls, DataOrDistances, DistanceMethod = "euclidean",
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
\code{ClusterAUCC} calculates the probability that a within-cluster distance
is smaller than a between-cluster distance, giving half credit to ties. It
uses average ranks, equivalent to trapezoidal ROC integration with smaller
distances predicting membership of the same cluster. Normalization of
distances is unnecessary because the score depends only on their ordering.
The range is [0,1]; 0.5 is the expectation under the random-partition model
of [Jaskowiak et al., 2022]. Both within- and between-cluster pairs are required.

Malformed inputs cause an error. Absence of either within-cluster or between-cluster pairs produces a warning and returns \code{NaN}.

Pairwise distance storage is quadratic in the number of observations.
No observations are subsampled.
}
\value{
List of
\item{AUCC}{Area under the clustering ROC curve in [0,1]; larger is better.}
\item{Object}{List of \code{WithinPairCount} and \code{BetweenPairCount}. Invalid partitions return \code{NULL}.}
}
\references{
[Jaskowiak et al., 2022] Jaskowiak, P. A., Costa, I. G., & Campello, R. J. G. B.: The area under the ROC curve as a measure of clustering quality, Data Mining and Knowledge Discovery, Vol. 36, pp. 1219-1245, \doi{10.1007/s10618-022-00829-0}, 2022.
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
V = ClusterAUCC(Cls, Data)
V$AUCC
}
\keyword{cluster}
\concept{Internal clustering validation}
