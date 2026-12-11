#' Produces the bulk of the Record Cleaner POST bodies
#' @description This formats the core section of the post queries (verify and validate), to be combined with validate_body() and verify_body() to create the full JSON body.
#'
#' @keywords internal
#'

record_body <- function(df, id, name = NA, tvk = NA, date, gridref = NA, longitude = NA, latitude = NA, coord_uncertainty = NA, vc = NA){

  record_id_json <- record_name_json <- record_date_json <- record_sref_json <- NULL

  df_script <- df

  df_script$record_id_json <- paste('{"id": ', df_script[[id]], ', ', sep = "")

  if(is.na(name)) {

    df_script$record_name_json <- paste('"tvk": "', df_script[[tvk]], '",', sep = "")

  } else {

    df_script$record_name_json <- paste('"name": "', df_script[[name]], '",', sep = "")

  }

  df_script$record_date_json <- paste('"date": "', as.character(df_script[[date]]), '",', sep = "")

  if(is.na(gridref)) {

    df_script$record_sref_json <- paste('"sref": {"srid": 4326, "longitude": ',
                                        as.character(df_script[[longitude]]),
                                        ',"latitude": ',
                                        as.character(df_script[[latitude]]),
                                        ',"accuracy": ',
                                        as.character(df_script[[coord_uncertainty]]),
                                        '}',
                                        sep = "")

  } else {

    df_script$record_sref_json <- paste('"sref": {"srid": 0, "gridref": "',
                                        df_script[[gridref]],
                                        '"}',
                                        sep = "")

  }


  df_script$record_full_json <- paste(df_script$record_id_json,
                                      df_script$record_name_json,
                                      df_script$record_date_json,
                                      df_script$record_sref_json,
                                      sep = "")

  df_script <- df_script %>%
    select(-record_id_json,
           -record_name_json,
           -record_date_json,
           -record_sref_json)

  return(df_script)

}

