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
    dplyr::mutate(
      start_date = lubridate::ymd_hms(start_date),
      end_date = lubridate::ymd_hms(end_date),
      recorded_date = lubridate::ymd_hms(recorded_date)
    ) %>%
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
      rating_error = ifelse(
        !is.na(rating) & is.na(converted_rating),
        paste0("Non-numeric value: '", rating, "'"),
        NA_character_
      ),
      rating = ifelse(
        !is.na(rating_error),
        rating,
        converted_rating
      )
    ) %>%
    dplyr::select(-converted_rating)

  metadata_df <- metadata_df %>%
    dplyr::mutate(
      converted_date = suppressWarnings(lubridate::parse_date_time(date, c("mdy"))),
      date_error = ifelse(
        is.na(converted_date) & !is.na(date),
        paste0("Badly formatted date value: '", date, "'"),
        NA_character_
      )
    ) 
    # dplyr::mutate(
    #   date = dplyr::replace_when(
    #     date,
    #     is.na(date_error) ~ converted_date
    #   )
    # )
    # dplyr::select(-converted_date)

  errors <- wrangled_df %>%
    dplyr::filter(!is.na(rating_error))

  if (nrow(errors) > 0) {
    warning("There are non-numeric values in the rating column. Please check the 'rating_error' column for details.")
  } else {
    wrangled_df <- wrangled_df %>% dplyr::select(-rating_error)
  }

  if (with_metadata) {
    date_errors <- metadata_df %>%
      dplyr::filter(!is.na(date_error))
    if (nrow(date_errors) > 0) {
      warning("There are badly formatted date values in the metadata. Please check the 'date_error' column for details.")
    } else {
      metadata_df <- metadata_df %>% dplyr::select(-date_error)
    }
    wrangled_df <- wrangled_df %>%
      left_join(metadata_df, by = "response_id")
  }

  return(wrangled_df)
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
