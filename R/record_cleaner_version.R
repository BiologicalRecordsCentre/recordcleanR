#' Version control for Record Cleaner
#' @description This function gives the version of the Record Cleaner Service, and the most recent rule commit. This allows comparison between datasets for open data sharing.
#' @export
#'


record_cleaner_version <- function() {

  status <- check_status()

  if(status[1] == TRUE) {

    print("Record Cleaner Service is in maintenance mode")

    return("Record Cleaner checks not completed - service offline")

  } else {

    req <- request("https://record-cleaner.brc.ac.uk")
    resp <- req_perform(req)

    service <- fromJSON(rawToChar(resp$body))

    rule_message <- paste("Rulesets version used: ", service$rules_commit, " (Updated ", service$rules_update_time, ")", sep = "")
    service_message <- paste("Record Cleaner Service version: ", service$version, sep = "")

    return(paste(service_message, rule_message, sep = "; "))

  }


}
