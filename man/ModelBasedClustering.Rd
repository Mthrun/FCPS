\name{ModelBasedClustering}
\alias{ModelBasedClustering}
%- Also NEED an '\alias' for EACH other topic documented here.
\title{
Model Based Clustering
}
\description{
Calls Model based clustering of [Fraley/Raftery, 2006] which models a  Mixture Of Gaussians (MoG). Further options fit Student-t mixtures [Andrews/McNicholas, 2012] or robust Gaussian mixtures with an improper noise component [Coretto/Hennig, 2016].
}
\usage{
ModelBasedClustering(Data,ClusterNo=2,PlotIt=FALSE,...,Type="Gaussian")
}
%- maybe also 'usage' for other objects documented here.
\arguments{
\item{Data}{[1:n,1:d] matrix containing the dataset to be clustered. It consists of n cases of d-dimensional data points. Every case has d attributes, variables or features.}

\item{ClusterNo}{A number k which defines k different clusters to be built by the algorithm.}
\item{PlotIt}{Default: FALSE, If TRUE plots the first three dimensions of the dataset with colored three-dimensional data points defined by the clustering stored in \code{Cls}}
\item{\dots}{Further arguments to the selected backend. For StudentT, see \code{\link[teigen]{teigen}}, e.g. \code{models}, \code{dfstart}, \code{dfupdate}, \code{scale}, and \code{maxit}. For OTRIMLE, see \code{\link[otrimle]{otrimle}}, e.g. \code{initial}, \code{logicd}, \code{npr.max}, \code{erc}, and \code{beta}.}
\item{Type}{\code{"Gaussian"} (default) uses \code{mclust::Mclust}, \code{"StudentT"} uses \code{teigen::teigen}, and \code{"OTRIMLE"} uses \code{otrimle::otrimle}. Must be supplied by name.}

}
\details{
see [Thrun, 2017, p. 23] or [Fraley/Raftery, 2002] and [Fraley/Raftery, 2006].

StudentT fits the tEIGEN family at the specified \code{ClusterNo}, selecting among covariance and degrees-of-freedom models by BIC [Andrews/McNicholas, 2012; Andrews et al., 2018]. The \pkg{teigen} default scales the data; pass \code{scale=FALSE} to disable scaling. \code{models} controls the candidate models.

OTRIMLE estimates \code{ClusterNo} Gaussian clusters and an additional improper constant-density noise component. Noise keeps label 0 in \code{Cls}; it is not counted in \code{ClusterNo}. To avoid starting parallel workers by default, this wrapper uses \code{ncores=1} unless \code{ncores} is supplied through \code{\dots}.
}
\value{
List of
\item{Cls}{[1:n]  numerical vector with n numbers defining the classification as the main output of the clustering algorithm. It has k unique numbers representing the arbitrary labels of the clustering. For OTRIMLE, label 0 denotes noise.}
\item{Object}{Complete result of the selected clustering algorithm, including fitted parameters and membership probabilities where provided.}
}
\references{
[Andrews/McNicholas, 2012] Andrews, J. L., & McNicholas, P. D.: Model-based clustering, classification, and discriminant analysis via mixtures of multivariate t-distributions: The tEIGEN family, Statistics and Computing, Vol. 22(5), pp. 1021-1029, 2012. \doi{10.1007/s11222-011-9272-x}.

[Andrews et al., 2018] Andrews, J. L., Wickins, J. R., Boers, N. M., & McNicholas, P. D.: teigen: An R Package for Model-Based Clustering and Classification via the Multivariate t Distribution, Journal of Statistical Software, Vol. 83(7), pp. 1-32, 2018. \doi{10.18637/jss.v083.i07}.

[Coretto/Hennig, 2016] Coretto, P., & Hennig, C.: Robust Improper Maximum Likelihood: Tuning, Computation, and a Comparison With Other Methods for Robust Gaussian Clustering, Journal of the American Statistical Association, Vol. 111(516), pp. 1648-1659, 2016. \doi{10.1080/01621459.2015.1100996}.

[Thrun, 2017]  Thrun, M. C.:A System for Projection Based Clustering through Self-Organization and Swarm Intelligence, (Doctoral dissertation), Philipps-Universitaet Marburg, Marburg, 2017.

[Fraley/Raftery, 2002]  Fraley, C., and Raftery, A. E.: Model-based clustering, discriminant analysis, and density estimation, Journal of the American Statistical Association, Vol. 97(458), pp. 611-631. 2002.

[Fraley/Raftery, 2006]  Fraley, C., and Raftery, A. E.MCLUST version 3: an R package for normal mixture modeling and model-based clustering,DTIC Document, 2006.
}
\author{
Michael Thrun
}
 \examples{
data('Hepta')
out=ModelBasedClustering(Hepta$Data,PlotIt=FALSE)
}
\note{MoGclustering used in [Thrun, 2017] was renamed to \code{\link{ModelBasedClustering}} in this package.}
\seealso{
\code{\link{MoGclustering}}
}

\keyword{MixtureOfGaussians}
\keyword{MoG}
\concept{Model based clustering}
\concept{Mixture Of Gaussians}