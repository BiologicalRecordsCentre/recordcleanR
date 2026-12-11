#' Produces the specific POST body for verify()
#' @description This combines the standard record body with the additional information needed for the JSON body of verify queries.
#'
#' @keywords internal
#'


verify_body <- function(df, id, name = NA, tvk = NA, date, gridref = NA, longitude = NA, latitude = NA, coord_uncertainty = NA, stage = NA){

  df_script <- df

  df_script <- record_body(df, id, name, tvk, date, gridref, longitude, latitude, coord_uncertainty)

  if(!is.na(stage)) {

    df_script$record_stage_json <- paste(', "stage": "',
                                      as.character(df_script[[stage]]),
                                      '"}')

  } else {

    df_script$record_stage_json <- '}'

  }

  df_script$record_full_json <- paste(df_script$record_full_json,
                                      df_script$record_stage_json,
                                      sep = "")

  script <- paste(df_script$record_full_json, collapse = ", ")

  noquote(paste('{"records": [', script, ']}', sep = ""))

}
