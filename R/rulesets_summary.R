#' Gives information on the available rules
#' @description This function provides the organisation and groups that have provided rules within Record Cleaner. It then states when each of the provided rule types were last updated.
#'
#' @param username Your username for the Record Cleaner API
#' @param password Your password for the Record Cleaner API
#' @export
#'
rulesets_summary <- function(username, password){

  organisation <- group <- difficulty_rule_update <- tenkm_rule_update <- phenology_rule_update <- period_rule_update <- additional_rule_update <- NULL

  token <- login_token(user = username, pwd = password)

  ids <- available_rulesets(username, password)

  ids <- unique(ids$id)

  resps <- list()

  for(i in 1:length(ids)){

    val <- ids[i]
    list_new <- request("https://record-cleaner.brc.ac.uk/rules/org-groups") |>
      req_headers(Authorization = paste("Bearer", token)) |>
      req_url_path_append(as.character(val))

    resps <- append(resps, list(list_new))

  }
  names(resps) <- ids

  answer <- req_perform_parallel(
    resps,
    paths = NULL,
    on_error = "continue",
    progress = TRUE,
    max_active = 10,
    mock = getOption("httr2_mock", NULL)
  )

  answer_body <- list()

  for(i in 1:length(ids)){

    answer_new <- resp_body_json(answer[[i]])
    answer_body <- append(answer_body, list(answer_new))

  }
  names(answer_body) <- ids
  info <- bind_rows(answer_body) %>%
    select(organisation, group, difficulty_rule_update, tenkm_rule_update, phenology_rule_update, period_rule_update, additional_rule_update) %>%
    rename(distribution_rule_update = tenkm_rule_update)

  return(info)

}
