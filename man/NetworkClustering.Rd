\name{NetworkClustering}
\alias{NetworkClustering}

\title{
Network Clustering
}
\description{
Leiden [Traag et al., 2019], Louvain [Blondel et al., 2008], Infomap [Rosvall/Bergstrom, 2008], Walktrap [Pons/Latapy, 2005], or label propagation [Raghavan et al., 2007] clustering.
}
\usage{
NetworkClustering(DataOrDistances=NULL,Adjacency=NULL,

Type="louvain",Radius=FALSE,PlotIt=FALSE,\dots)
}

\arguments{
\item{DataOrDistances}{NULL or: [1:n,1:d] matrix containing the dataset to be clustered. It consists of n cases of d-dimensional data points. Every case has d attributes, variables or features. Alternatively, symmetric [1:n,1:n] distance matrix}
\item{Adjacency}{Used if \code{DataOrDistances} is NULL, matrix [1:n,1:n] defining which points are adjacent to each other by the number 1; not adjacent: 0. For \code{"infomap"}, \code{"walktrap"}, and \code{"labelprop"}, finite non-negative edge weights are also accepted; zero denotes no edge.}
\item{Type}{
Either \code{"louvain"}, \code{"leiden"}, \code{"infomap"}, \code{"walktrap"}, or \code{"labelprop"}
}
\item{Radius}{Scalar, Radius for unit disk graph (r-ball graph) if adjacency matrix is missing. Automatic estimation can be done either with =TRUE [Ultsch, 2005] or FALSE [Thrun et al., 2016]}

\item{PlotIt}{Default: FALSE, If TRUE plots the first three dimensions of the dataset with colored three-dimensional data points defined by the clustering stored in \code{Cls}}
\item{\dots}{Further arguments to be set for the clustering algorithm, if not set, default arguments are used. The new options call \code{igraph::cluster_infomap}, \code{igraph::cluster_walktrap}, and \code{igraph::cluster_label_prop}, respectively.}
}
\details{
\code{DataOrDistances} is used to compute the \code{Adjecency} matrix if this input is missing. Then a unit-disk (R-ball) graph is calculated.
\code{Radius=TRUE} only works if data matrix is given.

For Infomap, Walktrap, and label propagation, symmetric adjacency matrices define undirected weighted graphs. Asymmetric matrices define directed graphs for Infomap and label propagation; Walktrap requires a symmetric matrix. Diagonal entries are ignored. These methods determine the number of communities. With adjacency-only input, \code{PlotIt=TRUE} plots the graph and its communities.
}
\value{
List of
\item{Cls}{[1:n]  numerical vector with n numbers defining the classification as the main output of the clustering algorithm. It has k unique numbers representing the arbitrary labels of the clustering.
Points which cannot be assigned to a cluster will be reported with 0.}
\item{Object}{Object defined by clustering algorithm as the other output of this algorithm}
}
\references{
[Rosvall/Bergstrom, 2008] Rosvall, M., & Bergstrom, C. T.: Maps of random walks on complex networks reveal community structure, Proceedings of the National Academy of Sciences, Vol. 105(4), pp. 1118-1123, 2008. \doi{10.1073/pnas.0706851105}.

[Pons/Latapy, 2005] Pons, P., & Latapy, M.: Computing Communities in Large Networks Using Random Walks, Computer and Information Sciences - ISCIS 2005, Lecture Notes in Computer Science, Vol. 3733, pp. 284-293, 2005. \doi{10.1007/11569596_31}.

[Raghavan et al., 2007] Raghavan, U. N., Albert, R., & Kumara, S.: Near linear time algorithm to detect community structures in large-scale networks, Physical Review E, Vol. 76(3), 036106, 2007. \doi{10.1103/PhysRevE.76.036106}.

[Blondel et al., 2008]  Blondel, V. D., Guillaume, J.-L., Lambiotte, R., & Lefebvre, E.: Fast unfolding of communities in large networks, Journal of statistical mechanics: theory and experiment, Vol. 2008(10), pp. P10008. 2008.

[Traag et al., 2019]  Traag, V. A., Waltman, L., & van Eck, N. J.: From Louvain to Leiden: guaranteeing well-connected communities, Scientific reports, Vol. 9(1), pp. 1-12. 2019.
}
\author{
Michael Thrun
}
\examples{
\dontshow{
data('Hepta')
#out=NetworkClustering(Hepta$Data[sample(1:212,10),],PlotIt=FALSE)
}
\donttest{
data('Hepta')
#out=NetworkClustering(Hepta$Data,PlotIt=FALSE)
}
}
\note{
leiden requires igraph package and an installed python version. automatic installation may not work. manual call in console has to be  in this case \code{conda install -c conda-forge leidenalg}
}
\concept{Network Clustering}
\keyword{leiden}
\keyword{louvain}