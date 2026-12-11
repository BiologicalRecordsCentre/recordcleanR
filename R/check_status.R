#' Checks that the Record Cleaner service is online
#'
#' @return A vector with TRUE if the system is in maintenance mode
#' @export
#'

check_status <- function(){

  req <- request("https://record-cleaner.brc.ac.uk")
  resp <- req_perform(req)

  service <- fromJSON(rawToChar(resp$body))

  maintenance_info <- c(service$maintenance_mode, service$maintenance_message)

  return(maintenance_info)

}

