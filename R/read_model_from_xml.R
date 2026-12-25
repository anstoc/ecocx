#' Load an EwE model from an XML file exported with the Ecopath software
#'
#' @param xmlfile Path to .xml file.
#' @returns An object of class 'ecocx_model'. Its elements contain core information about functional groups and their parameters, fisheries, mediation and environmental response functions, and other information. Currently, only
#' Ecopath and Ecosim (but not Ecospace) information is loaded. Furthermore, the package currently supports only models with one Ecosim scenario.
#' @examples
#' xmlfile=paste0(ecocx::get_path_to_exampledata(),'anchovy_bay_ecosim_ex.eiixml')
#' m <- ecocx::load_model_from_xml(xmlfile)
#' m$ecopath$basic_estimates
#' m$ecosim$shapes$Tempcold$x[1:5]
#' m$ecosim$shapes$Tempcold$y[1:5]
#' @export
load_model_from_xml=function(xmlfile, ecosim_scenario=NA, ecospace_scenario=NA)
{
  xmldoc=read_eiixml(xmlfile)

  m=list()
  class(m)="ecocx_model"
  m$ecopath=list()
  m$ecosim=list()

  m$ecosim$scenario=ecosim_scenario

  #load basic Ecopath inputs
  m$ecopath$basic_estimates=get_basic_estimates(xmldoc)
  m$ecopath$dietmatrix=get_diet_matrix(xmldoc, m$ecopath$basic_estimates)
  m$ecopath$fleets=get_fleets(xmldoc)
  m$ecopath$catches=get_catches(xmldoc,m$ecopath$fleets,m$ecopath$basic_estimates)

  #load basic Ecosim inputs
  m$ecosim$fleetIDs=get_ecosim_fleetIDs(xmldoc)
  m$ecosim$groupIDs=get_ecosim_groupIDs(xmldoc)
  m$ecosim$scenarios=get_ecosim_scenarios(xmldoc)

  #handle multiple scenarios
  if(nrow(m$ecosim$scenarios)>0) {
    if(nrow(m$ecosim$scenarios)>1 & is.na(ecosim_scenario)) {
      stop(paste("Parameter 'ecosim_scenario' is required for models with multiple scenarios. Options:",
                 paste(m$ecosim$scenarios$ScenarioName,collapse="; ")))
    } else if(is.na(ecosim_scenario) & nrow(m$ecosim$scenarios)==1) {
      ecosim_scenario=m$ecosim$scenarios$ScenarioName[1]
    } else if(!(ecosim_scenario %in% m$ecosim$scenarios$ScenarioName)) {
      stop(paste("Scenario not found. Options:",
                 paste(m$ecosim$scenarios$ScenarioName,collapse="; ")))}}
  m$ecosim$scenario=ecosim_scenario

  m$ecosim$vulnerabilities=get_vulnerability_matrix(xmldoc,m$ecopath$basic_estimates)
  m$ecosim$timeseries=get_time_series(xmldoc,m$ecopath$basic_estimates ,m$ecopath$fleets)
  m$ecosim$fishing_effort=get_fishing_effort(xmldoc)
  m$ecosim$shapes=get_shapes(xmldoc)
  m$ecosim$forcing_functions=get_forcing_functions(xmldoc)
  m$ecosim$foraging_response_table=get_foraging_response_table(xmldoc)
  m$ecosim$mediation_table=get_mediation_table(xmldoc)
  m$ecosim$shapetypes=get_shape_table(xmldoc)

  #keep only mediation and env. response shapes
  unknowns=character(0)

  for(i in 1:length(m$ecosim$shapes)) {
        m$ecosim$shapes[[i]]$type=m$ecosim$shapetypes$ShapeTypeName[m$ecosim$shapetypes$ShapeID==m$ecosim$shapes[[i]]$id]
        if(!(m$ecosim$shapes[[i]]$type %in% c("envresponse","mediation"))) {
          unknowns=c(unknowns,m$ecosim$shapes[[i]]$name)}
  }
  #remove unknown shapes
  if(length(unknowns)>0) {
    warning(paste("Ignoring shapes with unsupported types. They will still be used when executing the model but cannot be changed:",paste(unknowns,collapse=", ")))
    for(shapename in unknowns) {m$ecosim$shapes[[shapename]]=NULL}
  }

  #load Ecospace base maps

  m$ecospace=list()
  m$ecospace$scenarios=get_ecospace_scenarios(xmldoc)
  m$ecospace$scenario=NA

  #handle multiple scenarios
  if(nrow(m$ecospace$scenarios)>0) {
    if(nrow(m$ecospace$scenarios)>1 & is.na(ecospace_scenario)) {
      stop(paste("Parameter 'ecospace_scenario' is required for models with multiple scenarios. Options:",
                 paste(m$ecospace$scenarios$ScenarioName,collapse="; ")))
    } else if(is.na(ecospace_scenario) & nrow(m$ecospace$scenarios)==1) {
      ecospace_scenario=m$ecospace$scenarios$ScenarioName[1]
    } else if(!(ecospace_scenario %in% m$ecospace$scenarios$ScenarioName)) {
      stop(paste("Scenario not found. Options:",
                 paste(m$ecospace$scenarios$ScenarioName,collapse="; ")))}
    m$ecospace$scenario=ecospace_scenario
    #scenario name is valid --> load maps
    m$ecospace$basemap=get_ecospace_basemap(xmldoc,ecospace_scenario)
    m$ecospace$depthmap=get_ecospace_depthmap(xmldoc,ecospace_scenario)
    m$ecospace$relppmap=get_ecospace_relppmap(xmldoc,m$ecospace$basemap,ecospace_scenario)
    m$ecospace$envmaps=get_ecospace_envmaps(xmldoc,ecospace_scenario)
    m$ecospace$habmaps=get_ecospace_habmaps(xmldoc,ecospace_scenario)
    if("All" %in% names(m$ecospace$habmaps)) {m$ecospace$habmaps[["All"]]=NULL}
    m$ecospace$mpamaps=get_ecospace_mpamaps(xmldoc,ecospace_scenario)
  }

  #load samples - will be an empty list if none recorded
  m$ecosampler=get_ecosampler_samples(xmldoc,m$ecopath$basic_estimates,m$ecopath$fleets)

  m
}



