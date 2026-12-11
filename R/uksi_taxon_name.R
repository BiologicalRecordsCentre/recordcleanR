#' Provides the UK taxon name associated with the record
#' @description This function uses a provided taxon name to identify the UKSI taxon name it refers to. It provides the exact match and taxon version key, as well as the preferred taxon details.
#'
#' @param df The dataframe containing your records
#' @param taxa The column that contains taxon names to look up
#' @param username Your username for the Record Cleaner API
#' @param password Your password for the Record Cleaner API
#' @export
#'

uksi_taxon_name <- function(df, taxa, username, password) {

  name <- preferred_name <- tvk <- preferred_tvk <- preferred <- organism_key <- NULL

  token <- login_token(user = username, pwd = password)

  df$name <- df[[taxa]]
  names <- df[[taxa]]
  names <- unique(names)

  resps <- list()

  for(i in 1:length(names)){

    val <- names[i]

    list_new <- request("https://record-cleaner.brc.ac.uk/species/taxon_by_name") |>
      req_headers(Authorization = paste("Bearer", token)) |>
      req_url_path_append(val)

    resps <- append(resps, list(list_new))

  }


  names(resps) <- names

  answer <- req_perform_parallel(
    resps,
    paths = NULL,
    on_error = "continue",
    progress = TRUE,
    max_active = 10,
    mock = getOption("httr2_mock", NULL)
  )

  answer_body <- list()


  for(i in 1:length(names)){


    answer_new <- resp_body_json(answer[[i]])

    answer_body <- append(answer_body, list(answer_new))

  }
  names(answer_body) <- names
  info <- bind_rows(answer_body) %>%
    select(name, preferred_name, tvk, preferred_tvk, preferred, organism_key)

  info <- left_join(df, info, by = "name")

  if(taxa != "name") {

    info <- info %>%
      select(-name)

  }

  return(info)


}
