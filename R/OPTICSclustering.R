OPTICSclustering=function(Data, MaxRadius,RadiusThreshold, minPts = 5, PlotIt=FALSE,...,
                            Extraction="DBSCAN",Xi=0.05,Minimum=TRUE,CorrectPredecessors=TRUE){
  # INPUT
  # Data[1:n,1:d]     Data set with n observations and d features
  # MaxRadius         upper limit neighborhood in the R-ball graph/unit disk graph), size of the
  #                   epsilon neighborhood  (eps) [Ester et al., 1996, p. 227]. If NULL, automatic
  #                   estimation is done using insights of [Ultsch, 2005].
  # RadiusThreshold   Threshold to identify clusters (RadiusThreshold <= MaxRadius), if NULL 0.9*MaxRadius is set.
  #
  # OPTIONAL
  # minPts            Default = 5
  # PlotIt            Boolean. Decision to plot or not
  # Extraction        'DBSCAN' (existing radius cut) or 'Xi' (relative steepness).
  # Xi                Steepness threshold strictly between 0 and 1; only for Xi.
  # Minimum           Extract minimal, non-overlapping Xi clusters. Default: TRUE.
  # CorrectPredecessors  Apply the Xi predecessor correction. Default: TRUE.
  #                  These four arguments must be supplied by name after ... .
  #
  # OUTPUT
  # Cls[1:n]          Clustering of data
  # Object            OPTICS result including the selected extraction and, for Xi, clusters_xi.
  #
  # Author: MT, 04/2018
  Extraction = match.arg(Extraction, c("DBSCAN", "Xi"))
  if (Extraction == "Xi") {
    if (!is.numeric(Xi) || length(Xi) != 1L || !is.finite(Xi) || Xi <= 0 || Xi >= 1) {
      stop("Xi must be a number strictly between 0 and 1.")
    }
    if (!is.logical(Minimum) || length(Minimum) != 1L || is.na(Minimum) ||
        !is.logical(CorrectPredecessors) || length(CorrectPredecessors) != 1L ||
        is.na(CorrectPredecessors)) {
      stop("Minimum and CorrectPredecessors must each be TRUE or FALSE.")
    }
  }
  if (!requireNamespace('dbscan',quietly = TRUE)) {
    message(
      'Subordinate clustering package (dbscan) is missing. No computations are performed.
            Please install the package which is defined in "Suggests".'
    )
    return(
      list(
        Cls = rep(1, nrow(Data)),
        Object = "Subordinate clustering package (dbscan) is missing.
                Please install the package which is defined in 'Suggests'."
      )
    )
  }
  
  if(is.null(MaxRadius)){  
    warning('The MaxRadius (eps) parameter is missing but it is required in OPTICS. Trying to estimate..')
	  if(requireNamespace("DataVisualizations",quietly = TRUE)){
	    MaxRadius=0.5*DataVisualizations::ParetoRadius(Data)
	  }else{
	    stop('DataVisualizations package not loaded or installed.')
	  }
  }
  if(Extraction == "DBSCAN" && is.null(RadiusThreshold)){
    warning('The RadiusThreshold (eps_cl) parameter is missing but it is required in OPTICS. Trying to estimate..')
    RadiusThreshold=0.9*MaxRadius
  } 
  if(is.null(minPts)){
    minPts=round(0.025*nrow(Data),0)
    warning('The minPts parameter is missing but it is required in DBscan. Trying to estimate..')
  }  
  out=dbscan::optics(Data,eps=MaxRadius,minPts=minPts,...)
  if (Extraction == "Xi") {
    OPTICScobject = dbscan::extractXi(out, xi = Xi, minimum = Minimum,
                                     correctPredecessors = CorrectPredecessors)
  } else {
    OPTICScobject=dbscan::extractDBSCAN(out, eps_cl = RadiusThreshold)
  }

  Cls=OPTICScobject$cluster
  if (Extraction == "Xi") Cls = as.integer(Cls)
  Cls[!is.finite(Cls)]=0
  if(!is.null(rownames(Data))){
    names(Cls)=rownames(Data)
  }
  
  if(PlotIt){
    ClusterPlotMDS(Data,Cls)
  }
	Cls=ClusterRename(Cls,Data)
  return(list(Cls=Cls,Object=OPTICScobject))
}
