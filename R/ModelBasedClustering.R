ModelBasedClustering <-function(Data,ClusterNo=2,PlotIt=FALSE,...,Type="Gaussian"){
  # Cls <- MoGclustering(Data,ClusterNo);
  # call R's Model based clustering or MixtureOfGaussians (MoG) clustering
  # Additional models: Student-t mixtures and robust mixtures with a noise component.
  #
  # INPUT
  # Data[1:n,1:d]     Data set with n observations and d features
  # ClusterNo         Number of clusters to search for
  #
  # OPTIONAL
  # PlotIt            Boolean. Decision to plot or not
  # Type              'Gaussian' (existing Mclust default), 'StudentT' (teigen),
  #                   or 'OTRIMLE' (otrimle). Must be supplied by name.
  # ...               Arguments to the selected backend. StudentT scales data by
  #                   default (scale=FALSE disables it). OTRIMLE uses ncores=1
  #                   unless ncores is supplied, and labels noise with 0.
  #
  # OUTPUT
  # Cls[1:n]          Clustering of data
  # Object            Complete result of mclust::Mclust, teigen::teigen, or otrimle::otrimle.
  #
  # MT 2017
  # Uebersicht/Kurz-Zfssg in  [Thrun, 2017, p. 23]
  #
  # [Thrun, 2017]  Thrun, M. C.:A System for Projection Based Clustering through Self-Organization and Swarm Intelligence, (Doctoral dissertation), Philipps-Universitaet Marburg, Marburg, 2017.
  # Algorithmus from:  
  # [Fraley/Raftery, 2002]  Fraley, C., & Raftery, A. E.: Model-based clustering, discriminant analysis, and density estimation, Journal of the American Statistical Association, Vol. 97(458), pp. 611-631. 2002.
  # [Fraley/Raftery, 2006]  Fraley, C., & Raftery, A. E.MCLUST version 3: an R package for normal mixture modeling and model-based clustering,DTIC Document, 2006.
  
  Type = match.arg(Type, c("Gaussian", "StudentT", "OTRIMLE"))
  if (Type != "Gaussian") {
    if (inherits(Data, "dist")) stop("Data must contain observations, not distances.")
    Data = as.matrix(Data)
    if (!is.numeric(Data) || nrow(Data) < 2L || ncol(Data) < 1L || any(!is.finite(Data))) {
      stop("StudentT and OTRIMLE require finite numeric data with at least two rows.")
    }
    if (!is.numeric(ClusterNo) || length(ClusterNo) != 1L ||
        !is.finite(ClusterNo) || ClusterNo != floor(ClusterNo) ||
        ClusterNo < 1L || ClusterNo > nrow(Data)) {
      stop("ClusterNo must be an integer between 1 and the number of observations.")
    }
    Package = if (Type == "StudentT") "teigen" else "otrimle"
    if (!requireNamespace(Package, quietly = TRUE)) {
      Reason = paste0("Subordinate clustering package (", Package,
                      ") is missing. Please install it from 'Suggests'.")
      message(Reason, " No computations are performed.")
      return(list(Cls = rep(1, nrow(Data)), Object = Reason))
    }
    if (Type == "StudentT") {
      res = teigen::teigen(x = Data, Gs = ClusterNo, ...)
      Cls = res$classification
    } else {
      dots = list(...)
      if (!("ncores" %in% names(dots))) dots$ncores = 1L
      res = do.call(otrimle::otrimle, c(list(data = Data, G = ClusterNo), dots))
      Cls = res$cluster
    }
    if (!is.null(Cls)) {
      Cls = ClusterRename(Cls, Data)
      if (PlotIt) ClusterPlotMDS(Data, Cls)
    }
    return(list(Cls = Cls, Object = res))
  }
  if (!requireNamespace('mclust',quietly = TRUE)) {
    message(
      'Subordinate clustering package (mclust) is missing. No computations are performed.
            Please install the package which is defined in "Suggests".'
    )
    return(
      list(
        Cls = rep(1, nrow(Data)),
        Object = "Subordinate clustering package (mclust) is missing.
                Please install the package which is defined in 'Suggests'."
      )
    )
  }
  
  if (ClusterNo<2){
    warning("ClusterNo should be an integer > 2. Now, all of your data is in one cluster.")
    if(is.null(nrow(Data))){# dann haben wir einen Vektor
      return(cls <- rep(1,length(Data)))
    }else{ # Matrix
      return(cls <- rep(1, nrow(Data)))
    }
  }
  
  res=mclust::Mclust(Data,G=ClusterNo,modelNames=mclust::mclust.options("emModelNames"),...)
  Cls=res$classification
  if(PlotIt){
    ClusterPlotMDS(Data,Cls)
  }
  Cls=ClusterRename(Cls,Data)
  return(list(Cls=Cls,Object=res))
  }