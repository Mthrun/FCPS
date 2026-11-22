SubspaceClustering <-function(Data,ClusterNo,DimSubspace,Type='Orclus',PlotIt=FALSE,OrclusInitialClustersNo=ClusterNo+2,...){
  # Cls=SubspaceClustering(Data,ClusterNo=2)
  #  
  # liefert eine Klassenzuweisung
  # INPUT
  # Data[1:n,1:d]     Data set with n observations and d features
  # ClusterNo         Number of clusters to search for
  #
  # OPTIONAL
  # PlotIt            Boolean. Decision to plot or not
  # Type            'Orclus', Subspace Clustering Based on Arbitrarily Oriented Projected Cluster Generation
  #                   'ProClus'
  #                   'SubClu'
  #                   'Clique' (archived backend; currently disabled)
  #                   'SSC', 'LRR', or 'LRSC' use T4cluster.
  # DimSubspace      Used only by Orclus; LRR accepts rank through ... .
  # ...              LRR: rank; LRSC: type ('relaxed'/'exact') and tau.
  #                  SSC has no additional tuning arguments.
  #                  SSC and LRR use the uncorrupted-data formulations; LRSC
  #                  offers exact or relaxed reconstruction, not the full noise model.
  #
  # OrclusInitialClustersNo
  # note: JAVA_HOME has to be set for rJava to use this method
  # 
  # OUTPUT
  # Cls[1:n]          Clustering of data
  # Object            Complete result of orclus::orclus or the selected T4cluster method.
  # Type        
  # 
  # Author: MT 04/2018
  
  # Orclus
  d = dim(Data)[2]
  n = d = dim(Data)[1]
  
  switch(
    Type,
    SSC =, LRR =, LRSC = {
      if (inherits(Data, "dist")) stop("Data must contain observations, not distances.")
      Data = as.matrix(Data)
      if (!is.numeric(Data) || nrow(Data) < 2L || ncol(Data) < 1L ||
          any(!is.finite(Data))) {
        stop("SSC, LRR and LRSC require finite numeric data with at least two rows.")
      }
      if (!is.numeric(ClusterNo) || length(ClusterNo) != 1L ||
          !is.finite(ClusterNo) || ClusterNo != floor(ClusterNo) ||
          ClusterNo < 1L || ClusterNo > nrow(Data)) {
        stop("ClusterNo must be an integer between 1 and the number of observations.")
      }
      if (!missing(DimSubspace)) {
        warning("DimSubspace is used only by Orclus. For LRR, supply rank through '...'.")
      }
      if (!requireNamespace('T4cluster', quietly = TRUE)) {
        message("Subordinate clustering package (T4cluster) is missing. No computations are performed.")
        return(list(Cls = rep(1, nrow(Data)),
                    Object = "Subordinate clustering package (T4cluster) is missing. Please install it from 'Suggests'."))
      }
      obj = switch(Type,
        SSC = T4cluster::SSC(data = Data, k = ClusterNo, ...),
        LRR = T4cluster::LRR(data = Data, k = ClusterNo, ...),
        LRSC = T4cluster::LRSC(data = Data, k = ClusterNo, ...))
      Cls = obj$cluster
      if (length(unique(Cls)) != ClusterNo) {
        warning(paste0(Type, " returned ", length(unique(Cls)),
                       " clusters instead of the requested ", ClusterNo,
                       ". The backend labels are retained."))
      }
    },
    Orclus = {
      if (missing(DimSubspace)) {
        if (d > 3) {
          DimSubspace = dim(Data)[2] - 1
          if (DimSubspace > n / ClusterNo) {
            DimSubspace = n / ClusterNo - 1
          }
          DimSubspace = min(c(DimSubspace, 20)) # Higher subspace is not computable
        } else{
          DimSubspace = dim(Data)[2] * 0.99
        }
      }
      
      
      if (!requireNamespace('orclus',quietly = TRUE)) {
        message(
          'Subordinate clustering package (orclus) is missing. No computations are performed.
            Please install the package which is defined in "Suggests".'
        )
        return(
          list(
            Cls = rep(1, nrow(Data)),
            Object = "Subordinate clustering package (orclus) is missing.
                Please install the package which is defined in 'Suggests'."
          )
        )
      }
      obj = orclus::orclus(x = Data,
                           k = ClusterNo,
                           l = DimSubspace,
                           k0 = OrclusInitialClustersNo,
                           ...)
      Cls = obj$cluster
    },
    # ProClus = {
      # if (!requireNamespace('subspace',quietly = TRUE)) {
      #   message(
      #     'Subordinate clustering package (subspace) is missing. No computations are performed.
      #       Please install the package which is defined in "Suggests".'
      #   )
      #   return(
      #     list(
      #       Cls = rep(1, nrow(Data)),
      #       Object = "Subordinate clustering package (subspace) is missing.
      #           Please install the package which is defined in 'Suggests'."
      #     )
      #   )
      # }
      # 
      # if (!missing(DimSubspace))
      #   obj = subspace::ProClus(data = Data, k = ClusterNo, d = DimSubspace, ...)
      # else
      #   obj = subspace::ProClus(data = Data, k = ClusterNo, ...)
      # 
      # Cls = rep(NaN, nrow(Data))
      # for (i in 1:length(obj)) {
      #   Cls[obj[[i]]$objects] = i
      # }
      # Cls[!is.finite(Cls)] = 9999
    # },
    # SubClu = {
    #   if (!requireNamespace('subspace',quietly = TRUE)) {
    #     message(
    #       'Subordinate clustering package (subspace) is missing. No computations are performed.
    #         Please install the package which is defined in "Suggests".'
    #     )
    #     return(
    #       list(
    #         Cls = rep(1, nrow(Data)),
    #         Object = "Subordinate clustering package (subspace) is missing.
    #             Please install the package which is defined in 'Suggests'."
    #       )
    #     )
    #   }
    #   
    #   obj = subspace::SubClu(data = Data, ...)
    #   
    #   Cls = rep(NaN, nrow(Data))
    #   for (i in 1:length(obj)) {
    #     Cls[obj[[i]]$objects] = i
    #   }
    #   Cls[!is.finite(Cls)] = 9999
    # },
    # Clique = {
    #   if (!requireNamespace('subspace',quietly = TRUE)) {
    #     message(
    #       'Subordinate clustering package (subspace) is missing. No computations are performed.
    #         Please install the package which is defined in "Suggests".'
    #     )
    #     return(
    #       list(
    #         Cls = rep(1, nrow(Data)),
    #         Object = "Subordinate clustering package (subspace) is missing.
    #             Please install the package which is defined in 'Suggests'."
    #       )
    #     )
    #   }
    #   obj = subspace::CLIQUE(data = Data, ...)
    #   
    #   Cls = rep(NaN, nrow(Data))
    #   for (i in 1:length(obj)) {
    #     Cls[obj[[i]]$objects] = i
    #   }
    #   Cls[!is.finite(Cls)] = 9999
    # },
    stop("Wrong Type string entered/subspace package was taken dwon from cran")
    
  )
  
  if (PlotIt) {
    ClusterPlotMDS(Data, Cls)
  }
  Cls = ClusterRename(Cls, Data)
  return(list(
    Cls = Cls,
    Object = obj,
    Method = Type
  ))
}