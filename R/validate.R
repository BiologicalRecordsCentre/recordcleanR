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

  answer <- request("https://record-cleaner.brc.ac.uk/validate") |>
      req_headers(Authorization = paste("Bearer", token)) |>
      req_body_raw(body, type = "application/json")


  answer <- req_perform(answer)

  flat <- unlist2d(resp_body_json(answer)) %>%
    clean_names()  %>%
    mutate(id_2 = case_when(is.na(id_3) ~ id_2,
                            TRUE ~ id_3)) %>%
    select(id_1, id_2, v1) %>%
    pivot_wider(names_from = id_2, values_from = v1, values_fill = NA) %>%
    select(-id_1,-srid) %>%
    mutate(record_cleaner_version = record_cleaner_version())

  return(flat)

}

