\name{Lsun}
\alias{Lsun}
\docType{data}
\title{Two-dimensional Lsun Dataset}
\description{
Clustering dataset with 400 observations, two numeric features and three
reference classes.
}
\usage{data("Lsun")}
\format{
A list with two components:
\describe{
\item{Data}{A numeric matrix with 400 rows and two columns named
\code{X1} and \code{X2}.}
\item{Cls}{A numeric vector of 400 reference class labels. Classes 1, 2
and 3 contain 200, 100 and 100 observations, respectively.}
}
}
\details{
This two-dimensional dataset is distinct from \code{Lsun3D}, which contains
404 observations in three dimensions.
}
\seealso{\code{\link{Lsun3D}}}
\examples{
data(Lsun)
Data=Lsun$Data
Cls=Lsun$Cls
dim(Data)
table(Cls)
}
\keyword{datasets}
\keyword{Lsun}
\keyword{FCPS}
