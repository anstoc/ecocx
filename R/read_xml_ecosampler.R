#' Read basic estimate (B, Q/B, P/B, etc.) samples from an EIIXML document
#'
#' The samples represent alternative balanced models and must have been created using Ecosampler and the Monte Carlo Routine in the EwE GUI.
#'
#' @param xmldoc XML2 document.
#' @param basic_estimates The basic estimates table of the model, as created by \code{get_basic_estimates()}.
#'
#' @returns Data frame with basic estimates in each sample. If there are no samples: NULL.
#' @export
get_group_samples=function(xmldoc, basic_estimates)
{
  tab=get_tables_from_name(xmldoc,"EcopathGroupSample")[[1]]      #find table
  dh=table_to_df(tab)
  if(!is.null(dh))
  {
    #add group names
    dh$GroupName=""
    for(group_id in unique(dh$GroupID)) {
      dh$GroupName[dh$GroupID==group_id] = basic_estimates$GroupName[basic_estimates$GroupID==group_id]
    }
  }
  dh
}


#' Read diet samples from an EIIXML document
#'
#' The samples represent alternative balanced models and must have been created using Ecosampler and the Monte Carlo Routine in the EwE GUI.
#'
#' @param xmldoc XML2 document.
#' @param basic_estimates The basic estimates table of the model, as created by \code{get_basic_estimates()}.
#'
#' @returns Data frame with diet composition in each sample. If there are no samples: NULL.
#' @export
get_diet_samples=function(xmldoc, basic_estimates)
{
  tab=get_tables_from_name(xmldoc,"EcopathDietCompSample")[[1]]      #find table
  dh=table_to_df(tab)
  if(!is.null(dh))
  {
    #add pred and prey group names
    dh$PredName=""
    dh$PreyName=""
    for(pred_id in unique(dh$PredID)) {
      dh$PredName[dh$PredID==pred_id] = basic_estimates$GroupName[basic_estimates$GroupID==pred_id]
    }
    for(prey_id in unique(dh$PreyID)) {
      dh$PreyName[dh$PreyID==prey_id] = basic_estimates$GroupName[basic_estimates$GroupID==prey_id]
    }
  }
  dh
}

#' Read catch samples from an EIIXML document
#'
#' The samples represent alternative balanced models and must have been created using Ecosampler and the Monte Carlo Routine in the EwE GUI.
#'
#' @param xmldoc XML2 document.
#' @param basic_estimates The Ecopath basic estimates table of the model, as created by \code{get_basic_estimates()}.
#' @param fleets The Ecopath fleets table of the model, as created by \code{get_fleets()}.
#' @returns Data frame with Ecopath catches in each sample. If there are no samples: NULL.
#' @export
get_catch_samples=function(xmldoc, basic_estimates, fleets)
{
  tab=get_tables_from_name(xmldoc,"EcopathGroupCatchSample")[[1]]      #find table
  dh=table_to_df(tab)
  if(!is.null(dh))
  {
    #add group and fleet names
    dh$GroupName=""
    dh$FleetName=""
    for(group_id in unique(dh$GroupID)) {
      dh$GroupName[dh$GroupID==group_id] = basic_estimates$GroupName[basic_estimates$GroupID==group_id]
    }
    for(fleet_id in unique(dh$FleetID)) {
      dh$FleetName[dh$FleetID==fleet_id] = fleets$FleetName[fleets$FleetID==fleet_id]
    }
  }
  dh
}

#' Read samples recorded with Ecosampler from an EIIXML document.
#'
#' The samples represent alternative balanced models and must have been created using Ecosampler and the Monte Carlo Routine in the EwE GUI.
#'
#' @param xmldoc XML2 document.
#' @param basic_estimates The Ecopath basic estimates table of the model, as created by \code{get_basic_estimates()}.
#' @param fleets The Ecopath fleets table of the model, as created by \code{get_fleets()}.
#' @returns List containing three data frames (groups, diets, catches) with the parameters for each recorded sample. NULL if there are no recorded samples.
#' @export
get_ecosampler_samples=function(xmldoc, basic_estimates, fleets)
{
  samples=list()
  samples$groups=get_group_samples(xmldoc, basic_estimates)
  samples$diet=get_diet_samples(xmldoc, basic_estimates)
  samples$catch=get_catch_samples(xmldoc, basic_estimates, fleets)
  if(length(samples)==0) {samples=NULL}
  samples
}

