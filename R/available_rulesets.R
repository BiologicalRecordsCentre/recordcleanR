#' Lists the available rulesets
#' @description This function provides the organisation and groups that have provided rules within Record Cleaner.
#'
#' @param username Your username for the Record Cleaner API
#' @param password Your password for the Record Cleaner API
#' @export

available_rulesets <- function(username, password) {

  token <- login_token(user = username, pwd = password)

  orgs <- request("https://record-cleaner.brc.ac.uk/rules/org-groups") |>
    req_headers(Authorization = paste("Bearer", token)) |>
    req_perform()

  orgs <- resp_body_json(orgs)

  bind_rows(orgs)

}
