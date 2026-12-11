#' Verify recording data
#' @description This function uses rulesets provided by recording schemes to check that your data are consistent with where and when we know the species to be found.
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
#' @param stage Optional extra - providing a life stage allows identification difficulty and phenology checks to be relevant to the stage of the taxa recorded.
#' @param username Your username for the Record Cleaner API
#' @param password Your password for the Record Cleaner API
#' @export
#'

verify <- function(df, id, name = NA, tvk = NA, date, gridref = NA, longitude = NA, latitude = NA,coord_uncertainty = NA, stage = NA, username, password){

  preferred_tvk <- v1 <- id_1 <- id_2 <- id_3 <- km10 <- km100 <- srid <- rules_run <- id_difficulty_text <- organisation <- accuracy <- country <- organism_key <- preferred_key <- result <- id_difficulty <- distribution <- phenology <- period <- additional <- group <- difficulty_rule_update <- distribution_rule_update <- phenology_rule_update <- period_rule_update <- additional_rule_update <- api_duration_seconds <- NULL

  token <- login_token(user = username, pwd = password)

  body <- verify_body(df, id, name, tvk, date, gridref, longitude, latitude, coord_uncertainty, stage)

  answer <- request("https://record-cleaner.brc.ac.uk/verify") |>
    req_headers(Authorization = paste("Bearer", token)) |>
    req_body_raw(body, type = "application/json")

  answer <- req_perform(answer)

  flat <- collapse::unlist2d(resp_body_json(answer)) %>%
     janitor::clean_names()  %>%
     mutate(id_3 = case_when(id_3 == "messages" & v1 == "No rules exist for this taxon." ~ "rules_run",
                             id_3 == "messages" & grepl("Rules run", v1) ~ "rules_run",
                             id_3 == "messages" & grepl("difficulty", v1) ~ "id_difficulty_text",
                             id_3 == "messages" & grepl("tenkm", v1) ~ "distribution",
                             id_3 == "messages" & grepl("phenology", v1) ~ "phenology",
                             id_3 == "messages" & grepl("period", v1) ~ "period",
                             id_3 == "messages" & grepl("additional", v1) ~ "additional",
                             !is.na(id_4) ~ id_4,
                             TRUE ~ id_3),
            v1 = gsub("No rules exist for this taxon.", "none", v1),
            v1 = case_when(id_3 == "rules_run" ~ gsub("tenkm", "distribution", gsub("Rules run:", "", v1, fixed = TRUE)),
                           id_3 == "distribution" ~ gsub("^.+tenkm.", "", v1),
                           id_3 == "phenology" ~ gsub("^.+phenology.", "", v1),
                           id_3 == "additional" ~ gsub("^.+additional.", "", v1),
                           id_3 == "period" ~ gsub("^.+period.", "", v1),
                           TRUE ~ v1),
             v1 = trimws(v1)
            )

  duration <- flat %>%
    filter(id_1 == "duration_ns")
  duration <- as.numeric(duration$v1)

  rs <- rulesets_summary(username,
                         password)

  flat <- flat %>%
    select(id_2, id_3, v1) %>%
    filter(!is.na(id_2)) %>%
    tidyr::pivot_wider(names_from = id_3, values_from = v1, values_fill = NA) %>%
    select(-id_2, -km10, -km100, -srid, -rules_run)%>%
    mutate(api_duration_seconds = duration/1000000000,
           organisation = str_extract(id_difficulty_text, "^.+difficulty"),
           organisation = gsub(".difficulty$", "", organisation),
           group = gsub("^.+\\:", "", organisation),
           organisation = gsub("\\:.+$", "", organisation),
           id_difficulty_text = trimws(gsub("^.+difficulty.[0-9]+.", "", id_difficulty_text))) %>%
    left_join(rs, by = c("organisation", "group")) %>%
    mutate(id_difficulty_text = case_when(is.na(difficulty_rule_update) ~ "No rule",
                                          is.na(id_difficulty_text) ~ "Passed",
                                          TRUE ~ id_difficulty_text))

  if(!("distribution" %in% colnames(flat))) {

    flat <- flat %>%
      mutate(distribution = case_when(is.na(distribution_rule_update) ~ "No rule",
                                      TRUE ~ "Passed"))

  } else {

    flat <- flat %>%
      mutate(distribution = case_when(is.na(distribution_rule_update) ~ "No rule",
                                      is.na(distribution) ~ "Passed",
                                      TRUE ~ distribution))

  }


  if(!("phenology" %in% colnames(flat))) {

    flat <- flat %>%
      mutate(phenology = case_when(is.na(phenology_rule_update) ~ "No rule",
                                      TRUE ~ "Passed"))

  } else {

    flat <- flat %>%
      mutate(phenology = case_when(is.na(phenology_rule_update) ~ "No rule",
                                      is.na(phenology) ~ "Passed",
                                      TRUE ~ phenology))

  }

  if(!("period" %in% colnames(flat))) {

    flat <- flat %>%
      mutate(period = case_when(is.na(period_rule_update) ~ "No rule",
                                      TRUE ~ "Passed"))

  } else {

    flat <- flat %>%
      mutate(period = case_when(is.na(period_rule_update) ~ "No rule",
                                      is.na(period) ~ "Passed",
                                      TRUE ~ period))

  }

  if(!("additional" %in% colnames(flat))) {

    flat <- flat %>%
      mutate(additional = case_when(is.na(additional_rule_update) ~ "No rule",
                                      TRUE ~ "Passed"))

  } else {

    flat <- flat %>%
      mutate(additional = case_when(is.na(additional_rule_update) ~ "No rule",
                                      is.na(additional) ~ "Passed",
                                      TRUE ~ additional))

  }


  colnames(df)

  flat <- flat %>%
    select(id, name, tvk, date, gridref, accuracy, country, organism_key, preferred_tvk,
           result, id_difficulty, id_difficulty_text, distribution, phenology, period, additional,
           organisation, group, difficulty_rule_update, distribution_rule_update, phenology_rule_update, period_rule_update, additional_rule_update,
           api_duration_seconds)

  return(flat)

}

