\name{DPmeansClustering}
\alias{DPmeansClustering}
\title{DP-Means Clustering}
\description{
DP-means creates new clusters using a threshold motivated by a small-variance limit of Dirichlet-process mixture models [Kulis/Jordan, 2012]. Uses \code{T4cluster::dpmeans}.
}
\usage{
DPmeansClustering(Data, Lambda, PlotIt=FALSE, ...)
}
\arguments{
\item{Data}{Numeric [1:n,1:d] data matrix with observations in rows. Missing and infinite values and \code{dist} objects are not accepted.}
\item{Lambda}{Positive finite cluster-creation threshold, passed unchanged to \code{T4cluster::dpmeans}. Choose it for the scale of the data. There is no default.}
\item{PlotIt}{Default: FALSE. If TRUE, plot the clustering using \code{ClusterPlotMDS}.}
\item{\dots}{Further arguments to \code{\link[T4cluster]{dpmeans}}: \code{maxiter} (default: 10, minimum: 5), \code{eps} (default: 1e-5), and \code{permute} (default: FALSE).}
}
\details{
The number of clusters is estimated rather than supplied. Increasing \code{Lambda} generally favors fewer clusters. Neither feature standardization nor threshold selection is performed by this wrapper. The \pkg{T4cluster} backend delegates the computation to \pkg{maotai} and may optionally permute the observation update order with \code{permute=TRUE}.
}
\value{
List of
\item{Cls}{[1:n] numeric vector of cluster labels, named after the input observations. The number of clusters is estimated.}
\item{Object}{Complete result of \code{T4cluster::dpmeans}.}
}
\note{
The optional package \pkg{T4cluster} is required. If it is missing, no computation is performed: a message is issued, \code{Cls} contains only 1, and \code{Object} contains the reason, following the FCPS wrapper convention.
}
\references{
[Kulis/Jordan, 2012] Kulis, B., & Jordan, M. I.: Revisiting k-means: New Algorithms via Bayesian Nonparametrics, Proceedings of the 29th International Conference on Machine Learning, pp. 1131-1138, 2012. \url{https://people.eecs.berkeley.edu/~jordan/papers/kulis-jordan-icml12.pdf}.
}
\examples{
if (requireNamespace("T4cluster", quietly=TRUE)) {
  data("Hepta")
  out = DPmeansClustering(Hepta$Data, Lambda=5)
}
}
\author{Michael Thrun}
\keyword{cluster}
\concept{Automatic cluster number estimation}
