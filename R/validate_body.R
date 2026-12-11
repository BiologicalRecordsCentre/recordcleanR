#' Produces the specific POST body for validate()
#' @description This combines the standard record body with the additional information needed for the JSON body of validate queries.
#'
#' @keywords internal
#'


validate_body <- function(df, id, name = NA, tvk = NA, date, gridref = NA, longitude = NA, latitude = NA, coord_uncertainty = NA, vc = NA){

  df_script <- df

  df_script <- record_body(df, id, name, tvk, date, gridref, longitude, latitude, coord_uncertainty)

  if(!is.na(vc)) {

    df_script$record_vc_json <- paste(', "vc": "',
                                      as.character(df_script[[vc]]),
                                      '"}')

  } else {

    df_script$record_vc_json <- '}'

  }

  df_script$record_full_json <- paste(df_script$record_full_json,
                                      df_script$record_vc_json,
                                      sep = "")

  script <- paste(df_script$record_full_json, collapse = ", ")

  noquote(paste('[', script, ']', sep = ""))

}
