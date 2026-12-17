#' Validate recording data formats
#' @description This function checks that the records provided are in a standard, recognised format.
#'
#' @param df The dataframe containing your records
#' @param id Unique identification code for the record
#' @param name Common or latin names of the recorded taxa
#' @param tvk Taxon version keys of the recorded taxa (an alternative to name)
#' @param date Date the record was made, in Darwin Core format
#' @param gridref The grid reference of your records (OSGB, OSIE or CI)
#' @param longitude The coordinate of the records (combined with latitude and coord_uncertainty) - alternative to gridref
#' @param latitude The coordinate of the records (combined with longitude and coord_uncertainty) - alternative to gridref
#' @param coord_uncertainty The area of uncertainty around a latitude and longitude coordinate in metres
#' @param vc Optional extra - providing a vice county allows checks with the spatial reference, enabling cross-checks between the fields
#' @param username Your username for the Record Cleaner API
#' @param password Your password for the Record Cleaner API
#' @export
#'

validate <- function(df, id, name = NA, tvk = NA, date, gridref = NA, longitude = NA, latitude = NA, coord_uncertainty = NA, vc = NA, username, password){

  id_1 <- id_2 <- v1 <- srid <- NULL

  token <- login_token(user = username, pwd = password)

  body <- validate_body(df, id, name, tvk, date, gridref, longitude, latitude, coord_uncertainty, vc)

  resps <- list()
  
  for(i in 1:length(body)){
    
    val <- body[i]
    list_new <- request("https://record-cleaner.brc.ac.uk/validate") |>
      req_headers(Authorization = paste("Bearer", token)) |>
      req_body_raw(val, type = "application/json")
    
    resps <- append(resps, list(list_new))
    
  }
  
  answer <- req_perform_sequential(
    resps,
    paths = NULL,
    on_error = "continue",
    progress = TRUE,
    mock = getOption("httr2_mock", NULL)
  )
  
  answer_body <- data.frame()
  
  for(i in 1:length(body)){
    
    answer_new <- unlist2d(resp_body_json(answer[[i]])) %>%
      clean_names()  %>%
      mutate(id_2 = case_when(is.na(id_3) ~ id_2,
                              TRUE ~ id_3)) %>%
      select(id_1, id_2, v1) %>%
      mutate(id_2 = case_when(grepl("^[0-9]", id_2) ~ paste("message_", id_2, sep = ""),
                              TRUE ~ id_2)) %>%
      pivot_wider(names_from = id_2, values_from = v1, values_fill = NA) %>%
      select(-id_1,-srid)
    answer_body <- bind_rows(answer_body, answer_new)
    
  }

  flat <-  answer_body %>%
    mutate(record_cleaner_version = record_cleaner_version())

  return(flat)

}
