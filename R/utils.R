#' Obtain information about types of time series
#'
#' 'lut_tscode' provides information about time series types, like descriptive names and units, from an Ecosim-specific code, for example, whether they are drivers (forcing certain values at model runtime) or reference time series (for model fitting).
#' @param code The numerical time series code or NULL.
#' @returns If a code was provided, a data frame with one row containing information about the code provided. If the code was NULL, a look-up table with codes and associated information.
#' @examples
#' lut_tscode(1)
#' lut_tscode("3")
#' lut_tscode()
#' @export
lut_tscode=function(code=NULL)
{
  lut=utils::read.csv(paste0(system.file('extdata', package = 'ecocx'),"/ts_codes.csv"))
  if(is.null(code)) {return(lut)} else
  {
    code=as.numeric(code)
    ix=which(lut$Type==code)
    return(lut[ix,])
  }
}

#' Obtain the path of the folder with raw example data
#' @returns A string with the path.
#' @export
get_path_to_exampledata=function()
{
  paste0(system.file('extdata', package = 'ecocx'),"/")
}

#' Gradually change values by multiplying with a factor
#' @param values Numeric vector with the original values.
#' @param multi Multiplier. For example, 1.2 implies a 20 percent increase and 0.8 a 20 percent decrease.
#' @param start Index where change starts
#' @param end Index where change ends
#' @returns Numeric vector that contains original values before \code{start}, \code{multi} times the original values from \code{end} onwards, and linearly changed values in between.
#' @export
#' @examples
#' v1=c(1,1,1,1,1)
#' ecocx::change_values_mult(v1,1.5,2,4)
change_values_mult=function(values,multi,start,end)
{
  v_mult=numeric(length(values))
  steps=end-start+1
  v_mult[1:(start-1)]=0
  v_mult[start:end]=(1:(length(start:end)))*(multi-1)/steps
  v_mult[end:length(v_mult)]=multi-1
  v_mult=v_mult+1
  values*v_mult
}

#' Gradually change values by adding a number
#' @param values Numeric vector with the original values.
#' @param summand The number to add.
#' @param start Index where change starts.
#' @param end Index where change ends.
#' @returns Numeric vector that contains original values before \code{start}, the original values plus \code{summand} from \code{end} onwards, and linearly changed values in between.
#' @export
#' @examples
#' v1=c(2,2,2,2,2)
#' ecocx::change_values_add(v1,1,2,4)
change_values_add=function(values,summand,start,end)
{
  v_add=numeric(length(values))
  steps=end-start+1
  v_add[1:(start-1)]=0
  v_add[start:end]=(1:(length(start:end)))*(summand)/steps
  v_add[end:length(v_add)]=summand
  values+v_add

}

#' Write a vulnerability table to disk for loading in the .json file.
#' @param m The EwE model.
#' @param table The vulnerability table.
#' @param path Where should it be saved?
#' @returns Nothing.
write_vulnerability_csv=function(m,table,path)
{
  file_conn=file(path)
  on.exit(close(file_conn))
  v=character(nrow(table)+1)
  v[1]=paste0(",\"Prey \\ predator\",", noquote(paste0(get_seq_ids(m,colnames(table)),collapse=',')))
  for(i in 1:nrow(table)) {
    table[i,is.na(table[i,])]=""
    v[i+1]=paste0(i,",",rownames(table)[i],",",noquote(paste0(table[i,],collapse=',')))
  }
  writeLines(v, file_conn)
  return()
}

#' Get Ecopath group IDs from names
#'
#' @param m The model.
#' @param names Group names.
#'
#' @returns A numeric (integer) vector with group IDs corresponding to the names.
#' @export
get_ecopath_ids=function(m,names)
{
  m$ecopath$basic_estimates$GroupID[m$ecopath$basic_estimates$GroupName %in% names]
}

#' Get Ecosim group IDs from names
#' @param m The model.
#' @param names Group names.
#'
#' @returns A numeric (integer) vector with group IDs corresponding to the names.
get_ecosim_ids=function(m,names)
{
  m$ecosim$groupIDs$EcosimGroupID[m$ecosim$groupIDs$EcopathGroupID %in% get_ecopath_ids(m,names)]
}

#' Get Ecopath sequential IDs from names
#'
#' @param m The model.
#' @param names Group names.
#'
#' @returns A numeric (integer) vector with sequential IDs corresponding to the names.
#' @export
get_seq_ids=function(m,names)
{
  m$ecopath$basic_estimates$Sequence[m$ecopath$basic_estimates$GroupName %in% names]
}

#' Get a factor from a factor set by name
#'
#' @param factor_set A factor set.
#' @param name Name of the factor.
#'
#' @returns Object representing the factor.
#' @export
get_factor_by_name=function(factor_set,name)
{
  h=get_factor_scalar_values(factor_set)
  ix=which(name == h$name)[1]
  factor_set[[h$type[ix]]][[h$name[[ix]]]]
}


#' Obtain header for writing an ASC file for Ecospace
#'
#' TODO: Currently sets corner coordinates to zero and cell size to one.
#' @param model The model loaded from EIIXML.
#' @param nodata_value Value for "no data". Must be numeric.
#' @returns Header for writing an ASC file for this model with 6 lines. Currently, only number of columns are set correctly
get_asc_header=function(model, nodata_value=-9999)
{
  v=character(6)
  v[1]=paste0("ncols ",model$ecospace$basemap$ncol)
  v[2]=paste0("nrows ",model$ecospace$basemap$nrow)
  v[3]=paste0("xllcorner ", 0)
  v[4]=paste0("yllcorner ", 0)
  v[5]=paste0("cellsize ", 1)
  v[6]=paste0("NODATA_value ", nodata_value)
  v
}



#' Write ASC file for Ecospace to disk.
#'
#' @param header Character vector with six elements containing the six lines of the header. Can be obtained with \code{get_asc_header}.
#' @param mat Matrix with regular grid of values.
#' @param filename Path to the file to write.
#'
#' @returns Nothing.
#' @export
write_asc=function(header,mat,filename)
{
  ndv=as.numeric(substr(header[6],14,nchar(header[6])))
  mat[is.na(mat)]=ndv
  v=c(header,apply(mat, 1, paste, collapse = " "))
  writeLines(v, con=filename)
}

#' Obtain a link for downloading the EwE Run Console
#'
#' Each version of EcoCX is tested against a specific release of the EwE Run Console. This function returns a link to that release.
#'
#' @returns Link to a release of the Run Console that the package was tested with.
#' @export
get_run_console_link=function()
{
  return("https://github.com/Official-EwE/Eii.Ecopath.Runner/releases/tag/v1.0.63")
}

#' Get a fortune saying prepared by AI.
#'
#' @returns Character string with the saying.
get_ai_fortune_saying=function()
{
  sayings=utils::read.csv(paste0(system.file('extdata', package = 'ecocx'),"/fortune_sayings.csv"),header=F)
  rn=ceiling(300*runif(1))
  if(rn==301) {rn=300}
  paste0("AI fortune cookie #",rn,": ", sayings[rn,1])
}

