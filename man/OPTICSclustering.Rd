\name{OPTICSclustering}
\alias{OPTICSclustering}
\title{
OPTICS Clustering
}
\description{
OPTICS (Ordering points to identify the clustering structure) clustering algorithm [Ankerst et al.,1999].
}
\usage{
OPTICSclustering(Data, MaxRadius,RadiusThreshold, minPts = 5, PlotIt=FALSE,\dots,

 Extraction="DBSCAN", Xi=0.05, Minimum=TRUE, CorrectPredecessors=TRUE)
}
\arguments{
\item{Data}{[1:n,1:d] matrix containing the dataset to be clustered. It consists of n cases of d-dimensional data points. Every case has d attributes, variables or features.}

  \item{MaxRadius}{
Upper limit neighborhood in the R-ball graph/unit disk graph), size of the epsilon neighborhood  (eps) [Ester et al., 1996, p. 227].
 If NULL, automatic estimation is done using insights of [Ultsch, 2005].
}
  \item{RadiusThreshold}{
Threshold to identify clusters (RadiusThreshold <= MaxRadius), if NULL \code{0.9*MaxRadius} is set. Only used for \code{Extraction="DBSCAN"}; it may be omitted for \code{Extraction="Xi"}.
}
  \item{minPts}{
 Number of minimum points in the eps region (for core points).
 In principle minimum number of points in the unit disk, if the unit disk is within the cluster (core) [Ester et al., 1996, p. 228].
 If NULL, its 2.5 percent of points.
}
\item{PlotIt}{Default: FALSE, If TRUE plots the first three dimensions of the dataset with colored three-dimensional data points defined by the clustering stored in \code{Cls}}
\item{\dots}{Further arguments to \code{dbscan::optics}; if not set, default arguments are used.}
\item{Extraction}{\code{"DBSCAN"} retains the existing radius-based extraction. \code{"Xi"} extracts clusters from relative changes in reachability [Ankerst et al.,1999]. Must be supplied by name.}
\item{Xi}{Relative steepness threshold strictly between 0 and 1, used only for \code{Extraction="Xi"}. Default: 0.05. Must be supplied by name.}
\item{Minimum}{Logical, used only for Xi. If TRUE, select minimal non-overlapping clusters; if FALSE, select maximal clusters. Default: TRUE. Must be supplied by name.}
\item{CorrectPredecessors}{Logical, used only for Xi. Apply the predecessor correction of [Schubert/Gertz, 2018]. Default: TRUE. Must be supplied by name.}
}
\details{
The ordering is computed with \code{dbscan::optics}. The existing default uses \code{dbscan::extractDBSCAN}; \code{Extraction="Xi"} uses \code{dbscan::extractXi}. Xi does not require a radius cut. \code{MaxRadius} is still required and may be \code{Inf} to avoid limiting the neighborhood radius. The hierarchy of Xi intervals is retained in \code{Object$clusters_xi}; \code{Cls} is the selected flat partition, with 0 for noise.
}
\value{
List of
\item{Cls}{[1:n]  numerical vector defining the clustering; this classification is the main output of the algorithm. Points which cannot be assigned to a cluster will be reported as members of the noise cluster with 0.}
\item{Object}{Object defined by clustering algorithm as the other output of this algorithm}
}
\references{
[Schubert/Gertz, 2018] Schubert, E., & Gertz, M.: Improving the Cluster Structure Extracted from OPTICS Plots, Lernen, Wissen, Daten, Analysen (LWDA 2018), CEUR Workshop Proceedings, Vol. 2191, pp. 318-329, 2018. \url{https://ceur-ws.org/Vol-2191/paper37.pdf}.

[Ankerst et al.,1999]   Mihael Ankerst, Markus M. Breunig, Hans-Peter Kriegel, Joerg Sander: OPTICS: Ordering Points To Identify the Clustering Structure, ACM SIGMOD international conference on Management of data, ACM Press, pp. 49-60, 1999. \doi{10.1145/304181.304187}.

[Ester et al., 1996] Ester, M., Kriegel, H.-P., Sander, J., & Xu, X.: A density-based algorithm for discovering clusters in large spatial databases with noise, Proc. Kdd, Vol. 96, pp. 226-231, 1996.

[Ultsch, 2005] Ultsch, A.: Pareto density estimation: A density estimation for knowledge discovery, In Baier, D. & Werrnecke, K. D. (Eds.), Innovations in classification, data science, and information systems, (Vol. 27, pp. 91-100), Berlin, Germany, Springer, 2005.
}
\author{
Michael Thrun
}
\seealso{
 \code{\link[dbscan]{optics}}
}
\examples{
data('Hepta')
out=OPTICSclustering(Hepta$Data,MaxRadius=NULL,RadiusThreshold=NULL,minPts=NULL,PlotIt = FALSE)
}
\keyword{optics}% use one of  RShowDoc("KEYWORDS")
\keyword{Clustering}