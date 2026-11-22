NetworkClustering <-function(DataOrDistances=NULL,Adjacency=NULL,Type="louvain",Radius=FALSE,PlotIt=FALSE,...){
  # INPUT
  # DataOrDistances  Data matrix or symmetric distance matrix; NULL uses Adjacency.
  # Adjacency        Square adjacency matrix if DataOrDistances is NULL.
  # Type             'louvain', 'leiden', 'infomap', 'walktrap', or 'labelprop'.
  # Radius           Radius used to construct a graph from data or distances.
  # PlotIt           Plot the clustering; adjacency-only input uses a graph plot
  #                  for the three new igraph methods.
  # ...              Further arguments passed to the selected algorithm.
  # OUTPUT
  # Cls              Cluster labels; Object retains the complete algorithm result.
  # REFERENCES
  # Infomap: Rosvall/Bergstrom (2008); Walktrap: Pons/Latapy (2005);
  # label propagation: Raghavan et al. (2007). See the Rd references.
 
   if(!is.null(DataOrDistances)){
    if (!IsDissimilarity(DataOrDistances)) {
      #Data = DataOrDistances
      if(Radius==TRUE){
        if(requireNamespace('DataVisualizations')){
          Radius=DataVisualizations::ParetoRadius(DataOrDistances)
        }else{
          stop('DataVisualizations package is missing.')
        }
        #Radius=AdaptGauss::ParetoRadius(Data)
      }
      if(Radius==FALSE){
        if(requireNamespace('parallelDist')){
          Radius=EstimateRadiusByDistance(as.matrix(parallelDist::parallelDist(DataOrDistances)))
        }else{
          stop('parallelDist package is missing.')
        }
      }
      DistanceMatrix = as.matrix(dist(DataOrDistances))
  
    }else{
      DistanceMatrix=DataOrDistances
      if(isFALSE(Radius))
        Radius=EstimateRadiusByDistance(DistanceMatrix)
    }
    
    AnzPunkte = nrow(DistanceMatrix)
    N = ncol(DistanceMatrix)
    Adjacency = matrix(0, ncol = N, nrow = N)
    for (i in 1:AnzPunkte) {
      RInd = which(DistanceMatrix[i, ] <= Radius, arr.ind = T)
      Adjacency[i, RInd] = 1
    }
    #Alternative:
    #result=cccd::nng(dx = d, k = 7, mutual = TRUE, method = NULL)
    #Adjacency=KNNGraphAdjMatrix=igraph::get.adjacency(result,sparse=FALSE,type='both')
    #louvain dauert dann aber ewig...
  }#Adjacency not given
  if (Type %in% c("infomap", "walktrap", "labelprop")) {
    Adjacency = as.matrix(Adjacency)
    if (!is.numeric(Adjacency) || nrow(Adjacency) < 1L ||
        nrow(Adjacency) != ncol(Adjacency) ||
        any(!is.finite(Adjacency)) || any(Adjacency < 0)) {
      stop("Adjacency must be a finite, non-negative square numeric matrix.")
    }
    symmetric = isSymmetric(unname(Adjacency), tol = 0)
    if (Type == "walktrap" && !symmetric) {
      stop("Walktrap requires a symmetric adjacency matrix.")
    }
    if (!requireNamespace('igraph', quietly = TRUE)) {
      message("Subordinate clustering package (igraph) is missing. No computations are performed.")
      return(list(Cls = rep(1, nrow(Adjacency)),
                  Object = "Subordinate clustering package (igraph) is missing. Please install it from 'Suggests'."))
    }
    graph_object = igraph::graph_from_adjacency_matrix(
      Adjacency, mode = if (symmetric) "undirected" else "directed",
      weighted = TRUE, diag = FALSE)
    CA = switch(Type,
      infomap = igraph::cluster_infomap(graph_object, ...),
      walktrap = igraph::cluster_walktrap(graph_object, ...),
      labelprop = igraph::cluster_label_prop(graph_object, ...))
    Cls = as.integer(igraph::membership(CA))
    Cls = ClusterRename(Cls, if (is.null(DataOrDistances)) Adjacency else DataOrDistances)
    if (PlotIt) {
      if (is.null(DataOrDistances)) plot(CA, graph_object)
      else ClusterPlotMDS(DataOrDistances, Cls)
    }
    return(list(Cls = Cls, Object = CA))
  }
    switch(
      Type,
      'leiden' = {
        if (!requireNamespace('leiden')) {
          message(
            'Subordinate clustering package (leiden) is missing. No computations are performed.
            Please install the package which is defined in "Suggests".'
          )
          return(
            list(
              Cls = rep(1, nrow(DataOrDistances)),
              Object = "Subordinate clustering package is missing.
                Please install the package which is defined in 'Suggests'."
            )
          )
        }
        if (!requireNamespace('igraph')) {
          message(
            'Subordinate igraph package is missing. No computations are performed.
            Please install the package which is defined in "Suggests".'
          )
          return(
            list(
              Cls = rep(1, nrow(DataOrDistances)),
              Object = "Subordinate clustering package is missing.
                Please install the package which is defined in 'Suggests'."
            )
          )
        }
        graph_object <- igraph::graph_from_adjacency_matrix(Adjacency, mode = "directed")
        
        CA=leiden::leiden(object = graph_object,...)
        warning("Cls is not given back and in Object hte clustering vector has to be found manually. Function is under development")
        # s. http://epub.wu.ac.at/1542/1/document.pdf p.5
        # An examination of indices for determining the number of clusters in binary data sets
        # Weingessel, Andreas and Dimitriadou, Evgenia and Dolnicar, Sara (1999)

        #Cls = ClusterRename(Cls, DataOrDistances)
        #if (PlotIt) {
        #  ClusterPlotMDS(DataOrDistances, Cls)
        #}
        return(list(
          Cls = NULL,
          Object = CA
          )
        )
      },
      "louvain" = {
        if (!requireNamespace('NetworkToolbox')) {
          message(
            'Subordinate clustering package (NetworkToolbox) is missing. No computations are performed.
            Please install the package which is defined in "Suggests".'
          )
          return(
            list(
              Cls = rep(1, nrow(DataOrDistances)),
              Object = "Subordinate clustering package is missing.
                Please install the package which is defined in 'Suggests'."
            )
          )
        }
        
        CA=NetworkToolbox::louvain(A = Adjacency,...)
        Cls= CA$community
        
        Cls = ClusterRename(Cls, DataOrDistances)
        if (PlotIt) {
          ClusterPlotMDS(DataOrDistances, Cls)
        }
        return(list(
          Cls = Cls,
          Object = CA
        ))
      },
      {
        message("Incorrect method selected")
        return(
          list(
            Cls = rep(1, nrow(DataOrDistances)),
            Object = "Incorrect method selected."
          )
        )
      }
    )
}
