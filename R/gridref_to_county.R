#' Provides the vice-county that a record is within
#' @description This function uses a provided grid reference to identify the vice-county that a record is from.
#'
#' @param df The dataframe containing your records
#' @param sref The column that contains grid references to look up
#' @param username Your username for the Record Cleaner API
#' @param password Your password for the Record Cleaner API
#' @export
#'

gridref_to_county <- function(df, sref, username, password) {

  name <- code <- gridref <- NULL

  token <- login_token(user = username, pwd = password)

  df$gridref <- df[[sref]]
  grids <- df[[sref]]
  grids <- unique(grids)

  resps <- list()

  for(i in 1:length(grids)){

    val <- grids[i]
    list_new <- request("https://record-cleaner.brc.ac.uk/county/gridref") |>
      req_headers(Authorization = paste("Bearer", token)) |>
      req_url_path_append(val)

    resps <- append(resps, list(list_new))

  }
  names(resps) <- grids

  answer <- req_perform_parallel(
    resps,
    paths = NULL,
    on_error = "continue",
    progress = TRUE,
    max_active = 10,
    mock = getOption("httr2_mock", NULL)
  )

  answer_body <- list()

  for(i in 1:length(grids)){

    answer_new <- resp_body_json(answer[[i]])
    answer_body <- append(answer_body, list(answer_new))

  }
  names(answer_body) <- grids
  info <- bind_rows(answer_body) %>%
    rename(vice_county = name,
           vice_county_code = code)

  info <- left_join(df, info, by = "gridref")

  if(sref != "gridref") {

    info <- info %>%
      select(-gridref)

  }

  return(info)

}
