#' Produces the Record Cleaner token
#' @description This calls the Record Cleaner API and retrieves a token that can be used by other functions within the package to query Record Cleaner.
#'
#' @param user Your username for the Record Cleaner API
#' @param pwd Your password for the Record Cleaner API
#' @keywords internal
#'

login_token <- function(user, pwd){

  resp <- request("https://record-cleaner.brc.ac.uk/token") |>
    req_body_form(
      username = user,
      password = pwd
    ) |>
    req_perform()
  token_data <- resp_body_json(resp)
  token_data$access_token

}
