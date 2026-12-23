#' Wrangle word exposure data from downloaded Qualtrics survey.
#'
#' @return
#' @export
#'
wrangle_word_exposure <- function(df, with_metadata=FALSE, save_error=FALSE) {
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
    janitor::clean_names() %>%
    tidyr::pivot_longer(
      cols = -c(response_id, subject_number),
      names_to = c("item", ".value"),
      names_sep = "_"
    )
  
  converted_df_and_errors <- check_type_wordexp_ratings_and_dates(wrangled_df, metadata_df)
  wrangled_df <- converted_df_and_errors$wrangled_df
  metadata_df <- converted_df_and_errors$metadata_df
  errors_df <- data.frame()
  
  if (!all(is.na(wrangled_df$rating_error))) {
    errors_df <- wrangled_df %>%
      dplyr::filter(!is.na(rating_error)) %>%
      dplyr::select(subject_number, item, rating, rating_error) %>% 
      dplyr::bind_rows(errors_df)
  }
  
  if (with_metadata) {
    wrangled_df <- wrangled_df %>%
      dplyr::left_join(metadata_df, by = "response_id")
    
    if (!all(is.na(metadata_df$date_error))) {
      errors_df <- wrangled_df %>% 
        dplyr::filter(!is.na(date_error)) %>%
        dplyr::select(subject_number, date, date_error) %>% 
        dplyr::bind_rows(errors_df)
    }
  }

  if (nrow(errors_df) > 0) {
    if (!save_error) {
      warning(glue::glue(
        'There are badly-formatted values in the rating or date column.\n',
        'These have been converted to a numeric value,replaced with the "start_date" as recorded by Qualtrics, or removed.\n',
        'Add ", save_error = TRUE" to the `wrangle_word_exposure` function call to view errors.',
        'Errors will be saved to "word_exposure_errors_timestamp.csv" in the current working directory.'))
      
    } else {
      timestamped_filename <- paste0("word_exposure_errors_", format(lubridate::now(), "%Y%m%d_%H%M%S"), ".csv")
      warning("Check the ", timestamped_filename, " file for badly-formatted rating/date values.")
      errors_df %>%
        unique() %>% 
        readr::write_csv(timestamped_filename)
    }
    
  }
    
  return(wrangled_df %>% dplyr::select(-tidyselect::any_of(c("response_id", "rating_error", "date_error"))))
}

#' Convert manually inputted column "rating" and "date". If there are any badly-formatted values, they will be converted to a numeric value (for ratings) or replaced with the "start_date" (for dates) as recorded by Qualtrics. 
#' 
#' @param wrangled_df 
#' @param metadata_df 
#' @return
check_type_wordexp_ratings_and_dates <- function(wrangled_df, metadata_df) {
  # Define a regex pattern to match the specific rating range format "number - number" (e.g., "2-3")
  # This is to fix one very specific edge case, more details below
  rating_range_regex <- "^[0-5]\\s*-\\s*[0-5]$"
  
  wrangled_df_with_errors <- wrangled_df %>%
    dplyr::mutate(
      converted_rating = suppressWarnings(as.numeric(rating)), # coerce rating to numeric, suppress warnings for non-numeric values
      rating_error = dplyr::if_else(
        !is.na(rating) & is.na(converted_rating),
        paste0("Non-numeric value: '", rating, "'"),
        NA_character_
      ),
      # There's a very specific edge case error, where the value inputted was "2-3",
      # which should evaluate to 2.5. Here, I fixed it by checking if the rating is in the form "number - number", and if so, converting it to the first number found plus 0.5. This is a very specific fix for a specific error, and should not be generalized to other cases.
      converted_rating = dplyr::if_else(
        is.na(converted_rating) & stringr::str_detect(rating, rating_range_regex),
        as.numeric(stringr::str_extract(rating, "[0-5]")) + 0.5,
        converted_rating,
      ),
    ) 
  
  wrangled_df_converted <- wrangled_df_with_errors %>%
    dplyr::mutate(
      rating = converted_rating
    ) %>% 
    dplyr::select(-converted_rating)
  
  metadata_df_with_errors <- metadata_df %>%
    dplyr::mutate(
      # coerce manually input date, only allow for cases with month-day-year or day-month-year formats, suppress warnings for non-date values
      converted_date = suppressWarnings(lubridate::parse_date_time(date, c("mdy","dmy"))), 
      date_error = dplyr::if_else(
        is.na(converted_date) & !is.na(date),
        paste0("Badly formatted date value: '", date, "', converted to: '", lubridate::date(start_date), "'"),
        NA_character_
      ),
    )
      
 metadata_df_converted <-  metadata_df_with_errors %>% 
   dplyr::mutate(
      # if the manually input date is missing certain values, use the start_date instead
      date = dplyr::if_else(
        is.na(converted_date),
        lubridate::date(start_date),
        converted_date
      )
    ) %>% 
    dplyr::select(-converted_date)
  
  return(list(
    wrangled_df = wrangled_df_converted,
    metadata_df = metadata_df_converted
  ))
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
