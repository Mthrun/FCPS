\name{JarvisPatrickClustering}
\alias{JarvisPatrickClustering}
\title{Jarvis-Patrick Clustering}
\description{
Shared-nearest-neighbor clustering according to [Jarvis/Patrick, 1973], using \code{dbscan::jpclust}.
}
\usage{
JarvisPatrickClustering(DataOrDistances, Knn, SharedNeighbors, PlotIt=FALSE, ...)
}
\arguments{
\item{DataOrDistances}{Numeric [1:n,1:d] data matrix, symmetric [1:n,1:n] distance matrix, or a \code{dist} object. Observations are rows. Missing and infinite values are not accepted.}
\item{Knn}{Number of nearest neighbors, an integer between 1 and n-1.}
\item{SharedNeighbors}{Required number of shared neighbors, an integer between 1 and \code{Knn}, using the \code{kt} convention of \code{dbscan::jpclust}.}
\item{PlotIt}{Default: FALSE. If TRUE, plot the clustering using \code{ClusterPlotMDS}.}
\item{\dots}{Further nearest-neighbor search arguments to \code{\link[dbscan]{jpclust}}, such as \code{search}.}
}
\details{
Two observations are linked if they are mutual nearest neighbors and share enough neighbors. Clusters are the connected components of these links. The cluster count is determined by the neighbor parameters; it is not an input. Unconnected observations form singleton clusters. Data matrices use Euclidean nearest neighbors; distance input is passed as a \code{dist} object.
}
\value{
List of
\item{Cls}{[1:n] numeric vector of cluster labels, named after the input observations. Labels from \code{dbscan::jpclust} are retained.}
\item{Object}{Complete result of \code{dbscan::jpclust}.}
}
\note{
The optional package \pkg{dbscan} is required. If it is missing, no computation is performed: a message is issued, \code{Cls} contains only 1, and \code{Object} contains the reason, following the FCPS wrapper convention.
}
\references{
[Jarvis/Patrick, 1973] Jarvis, R. A., & Patrick, E. A.: Clustering Using a Similarity Measure Based on Shared Near Neighbors, IEEE Transactions on Computers, Vol. C-22(11), pp. 1025-1034, 1973. \doi{10.1109/T-C.1973.223640}.
}
\examples{
if (requireNamespace("dbscan", quietly=TRUE)) {
  data("Hepta")
  out = JarvisPatrickClustering(Hepta$Data, Knn=10, SharedNeighbors=5)
}
}
\author{Michael Thrun}
\keyword{cluster}
\concept{Shared nearest neighbor clustering}
