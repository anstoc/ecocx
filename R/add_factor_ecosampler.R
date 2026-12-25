#' Add loading a random Ecosampler sample (alternative balanced model) before each run to the factor set
#'
#' @param factor_set The factor set without Ecosampler.
#' @param model The model as object of class \code{ecocx_model}.
#' @param sampleIDs The sample IDs. Must be a subset of sample IDs occurring in \code{model} or NA. If NA, all samples are included.
#'
#' @returns The factor set with an Ecosampler factor that allows loading a a random alternative model before model execution on or off.
#' @export
add_factor_ecosampler=function(factor_set,model,sampleIDs=NA)
{
  #Check if model has samples, if provided samples exist in model, and if samples are already set
  if(is.null(model$ecosampler)) {stop("Model contains no samples.")}
  if(!is.na(sampleIDs[1]) & !all(sampleIDs %in% model$ecosampler$groups$SampleID)) {stop("Requested sample IDs not in model.")}
  if(!is.null(factor_set$others$ecosampler)) {stop("Samples to use are already set. Remove them first with remove_factor_ecosampler().")}

  #add two options
  factor_set$others$ecosampler$default=numeric(0)
  if(is.na(sampleIDs[1])) {
    factor_set$others$ecosampler$samples=unique(model$ecosampler$groups$SampleID)
  } else {
    factor_set$others$ecosampler$samples=sampleIDs
  }
  factor_set
}

#' Remove picking Ecosampler samples from the factor set
#'
#' @param factor_set A factor set with an Ecosampler factor.
#'
#' @returns The factor set without the Ecosampler factor.
#' @export
remove_factor_ecosampler=function(factor_set)
{
  factor_set$others$ecosampler=NULL
  if(length(factor_set$others)==0) {factor_set$others=NULL}
  factor_set
}
