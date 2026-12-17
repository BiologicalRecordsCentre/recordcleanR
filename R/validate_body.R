#' Produces the specific POST body for validate()
#' @description This combines the standard record body with the additional information needed for the JSON body of validate queries.
#'
#' @keywords internal
#'


validate_body <- function(df, id, name = NA, tvk = NA, date, gridref = NA, longitude = NA, latitude = NA, coord_uncertainty = NA, vc = NA){

  row_n <- NULL
  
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

  script_batches <- c()
  df_script <- df_script %>%
    ungroup() %>%
    mutate(row_n = row_number())
  
  for(i in 1:ceiling(nrow(df_script)/2000)) {
    
    max <- i*2000
    min <- ((i-1)*2000) + 1
    
    script_batch <- df_script %>%
      filter(row_n >= min,
             row_n <= max)
    
    script <- paste(script_batch$record_full_json, collapse = ", ")
    script_new <- noquote(paste('[', script, ']', sep = ""))
    script_batches <- c(script_batches, script_new)
    
  }
  
  return(script_batches)
  
}

