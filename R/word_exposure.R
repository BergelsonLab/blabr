#' 
#' 
#' @return 
#' @export
#' 
wrangle_word_exposure <- function(df, with_metadata=FALSE) {
  clean_col_df <- df %>% 
    dplyr::select(ResponseId, `Q1`, starts_with("Q4")) %>% 
    janitor::row_to_names(1) %>%
    .[-c(1,2), ] 
  
  metadata_df <- df %>% 
    dplyr::select(ResponseId, !starts_with("Q4"), -`Q1`) %>% 
    janitor::row_to_names(1) %>%
    .[-c(1,2), ] %>% 
    janitor::clean_names() %>% 
    dplyr::select(response_id, date, experimenter_initials, start_date, end_date, progress, duration_in_seconds, finished, recorded_date)
  
  wrangled_df <- clean_col_df %>% 
    dplyr::select(`Response ID`, `Subject number`, tidyselect::matches("(?:\\bRating\\b|\\bNotes\\b)")) %>%
    dplyr::rename_with(~ str_replace(., "Vocabulary exposure - ", "")) %>% 
    dplyr::rename_with(~ str_replace(., " - Notes", "_notes")) %>% 
    dplyr::rename_with(~ str_replace(., " - Rating", "_rating")) %>% 
    janitor::clean_names()
  
  item_cols <- get_word_exposure_wordlist(wrangled_df)
  
  wrangled_df <- wrangled_df %>%
    tidyr::pivot_longer(
      cols = -c(response_id, subject_number),
      names_to = c("item", ".value"),
      names_sep = "_"
    ) %>%
    dplyr::mutate(
      converted_rating = suppressWarnings(as.numeric(rating)),
      error_rating = ifelse(
        !is.na(rating) & is.na(converted_rating),
        paste0("Non-numeric value: '", rating, "'"),
        NA_character_
      ),
      rating = ifelse(
        !is.na(error_rating),
        rating,
        converted_rating
      )
    ) %>%
    dplyr::select(-converted_rating)
  
  # TODO: This works, and theoretically I could just coalesce date_error and rating_error
  # HOWEVER, rating_error is a value of each item, which date_error is a value of the entire response. 
  # And it'll appear for every item in that response, which is not ideal. So I need to figure out a better way to handle this prolly
  #
  # metadata_df <- metadata_df %>% 
  #   dplyr::mutate(
  #     converted_date = suppressWarnings(lubridate::parse_date_time(date, c("mdy"))),
  #     date_error = ifelse(
  #       is.na(converted_date) & !is.na(date), 
  #       paste0("Badly formatted date value: '", date, "'"),
  #       NA_character_
  #     ),
  #     date = ifelse(
  #       !is.na(date_error),
  #       date,
  #       converted_date
  #     )
  #   )  %>% 
  #   dplyr::select(-converted_date)

  errors <- wrangled_df %>%
    dplyr::filter(!is.na(error_rating))

  if (nrow(errors) > 0) {
    warning("There are non-numeric values in the rating column. Please check the 'error' column for details.")
  } else {
    wrangled_df <- wrangled_df %>% dplyr::select(-error_rating)
  }

  if (with_metadata) {
    wrangled_df <- wrangled_df %>%
      left_join(metadata_df, by = "response_id")
  }

  return(wrangled_df %>% select(-response_id))
}

#' 
#' 
#' @return 
#' 
get_word_exposure_wordlist <- function(wrangled_df) {
  word_list <- wrangled_df %>% 
    dplyr::select(tidyselect::ends_with("_rating")) %>% 
    dplyr::rename_with(~ str_replace(., "_rating", "")) %>%
    colnames()
  return(word_list)
}
