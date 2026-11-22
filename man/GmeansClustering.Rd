\name{GmeansClustering}
\alias{GmeansClustering}
\title{G-Means Clustering}
\description{
G-means estimates the number of clusters by testing projected clusters for Gaussianity [Hamerly/Elkan, 2003]. Uses \code{gmeans::gmeans}.
}
\usage{
GmeansClustering(Data, InitialClusterNo=1, MaxClusterNo=Inf,
                 Significance=0.0001, PlotIt=FALSE, ...)
}
\arguments{
\item{Data}{Numeric [1:n,1:d] data matrix with observations in rows. Missing and infinite values and \code{dist} objects are not accepted.}
\item{InitialClusterNo}{Initial number of centers, a positive integer smaller than n. Default: 1.}
\item{MaxClusterNo}{Maximum number of centers, an integer at least \code{InitialClusterNo}, or \code{Inf}. Default: \code{Inf}.}
\item{Significance}{Anderson-Darling test significance level, strictly between 0 and 1. Default: 0.0001. Larger values allow more splits.}
\item{PlotIt}{Default: FALSE. If TRUE, plot the clustering using \code{ClusterPlotMDS}.}
\item{\dots}{Further arguments to \code{\link[gmeans]{gmeans}}, including \code{iter.max} (default: 100) and supported \code{stats::kmeans} arguments. Do not pass \code{centers}; use \code{InitialClusterNo}.}
}
\details{
Starting from the initial centers, the method tests projected data in each cluster for Gaussianity and splits clusters for which this hypothesis is rejected. It repeats k-means after accepted splits. The estimated cluster count depends on \code{Significance}, \code{MaxClusterNo}, and the data. Features are not automatically standardized by this wrapper.
}
\value{
List of
\item{Cls}{[1:n] numeric vector of cluster labels, named after the input observations. The number of clusters is estimated.}
\item{Object}{Complete \code{gmeans}/\code{kmeans} result, including centers, within-cluster sums of squares, and fitted settings.}
}
\note{
The optional package \pkg{gmeans} is required. If it is missing, no computation is performed: a message is issued, \code{Cls} contains only 1, and \code{Object} contains the reason, following the FCPS wrapper convention.
}
\references{
[Hamerly/Elkan, 2003] Hamerly, G., & Elkan, C.: Learning the k in k-means, Advances in Neural Information Processing Systems, Vol. 16, pp. 281-288, 2003. \url{https://papers.nips.cc/paper_files/paper/2003/hash/234833147b97bb6aed53a8f4f1c7a7d8-Abstract.html}.
}
\examples{
if (requireNamespace("gmeans", quietly=TRUE)) {
  data("Hepta")
  out = GmeansClustering(Hepta$Data, MaxClusterNo=10)
}
}
\author{Michael Thrun}
\keyword{cluster}
\concept{Automatic cluster number estimation}
