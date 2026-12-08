archived_version <- "0.0.0.9011"

#' Load all tables from the vihi_annotations repo, with preliminary cleaning
#' for annotations and intervals table, adding top-5 and first-90 related columns
#' @noRd
get_vihi_annotations_tables <- function(version = NULL) {
  col_types <- list(
    annotations = readr::cols(
      eaf_filename = readr::col_character(),
      participant = readr::col_character(),
      onset = readr::col_integer(),
      offset = readr::col_integer(),
      transcription = readr::col_character(),
      transcription_id = readr::col_character(),
      mwu = readr::col_character(),
      lex = readr::col_character(),
      vcm = readr::col_character(),
      cds = readr::col_character(),
      xds = readr::col_character(),
      # The type of `code_num` has to match (a) blabpy, (b) intervals. Change
      # all three together if necessary.
      code_num = readr::col_character(),
      PI = readr::col_character(),
      inq = readr::col_character(),
      utt = readr::col_character(),
      fun = readr::col_character(),
      pro = readr::col_character(),
      rep = readr::col_character()
    ),
    intervals = readr::cols(
      eaf_filename = readr::col_character(),
      # See note before code_num in `annotations` above
      code_num = readr::col_character(),
      sampling_type = readr::col_character(),
      onset = readr::col_integer(),
      offset = readr::col_integer(),
      context_onset = readr::col_integer(),
      context_offset = readr::col_integer(),
      is_silent = readr::col_character(),
      rank = readr::col_integer()),
    matches = readr::cols(
      VIHI_recording_id = readr::col_character(),
      population = readr::col_character(),
      TD_recording_id = readr::col_character(),
      match_type = readr::col_character()),
    recordings = NULL,
    subjects = NULL
  )

  version <- handle_dataset_version(repo = 'vihi_annotations',
                                    version = version,
                                    tags_already_updated = FALSE,
                                    check_for_updates = TRUE)

  # Load necessary tables
  get_table <- function(table_name) {
    get_df_file(repo = 'vihi_annotations',
                filename = glue::glue('{table_name}.csv'),
                version = version,
                col_types = col_types[[table_name]],
                version_already_handled = TRUE)}
  if (version <= archived_version) {
    tables <- list(
      annotations = get_table('annotations'),
      intervals = get_table('intervals'),
      matches = get_table('vi_td_matches')
    )
  } else {
    tables <- list(
      annotations = get_table('annotations'),
      intervals = get_table('intervals'),
      matches = get_table('matches'),
      recordings = get_table('recordings'),
      subjects = get_table('subjects_with_td'),
      interval_groups = get_table('interval_groups')
    )
  }

  tables$intervals <- tables$intervals %>%
    dplyr::mutate(
      is_top_5_high_vol = (sampling_type == 'high-volubility')
      & (dplyr::dense_rank(rank) <= 5),
      .by = eaf_filename) %>% 
    dplyr::rename(interval_onset = onset, interval_offset = offset)

  interval_0 <- tables$intervals %>%
    dplyr::select(eaf_filename) %>%
    unique() %>%
    dplyr::mutate(
      code_num = "0",
      sampling_type = "initial",
      is_silent = NA,
      interval_onset = 0,
      interval_offset = 5400000,
      context_onset = 0,  # First 90 minute interval doesn't have context on/offset
      context_offset = 5400000,
      rank = NA,
      is_top_5_high_vol = FALSE
    )

  tables$intervals <- tables$intervals %>%
    rbind(interval_0) %>%
    dplyr::arrange(eaf_filename, interval_onset)

  tables$annotations <- tables$annotations %>%
    dplyr::mutate(is_first_90_minutes = onset < 90*60*1000) %>%
    dplyr::mutate(
      code_num = ifelse(
        is_first_90_minutes & code_num == "-1",
        "0",
        code_num
      )
    )

  return(tables)
}

find_errors_in_vihi_annotations <- function(annotations, raise_error = TRUE) {
  # For interactive debugging
  # tables <- get_vihi_annotations(version = '0.0.0.9006-dev.2',
  #                                table = 'all', subset = 'VI+TD-VI')
  # annotations <- tables$annotations

  # Helper functions
  is_empty <- function(column) {
    tidyr::replace_na({{ column }}, '') == ''
  }

  is_not_empty <- function(...) {!is_empty(...)}

  add_age_in_months <- function(df) {
    df %>%
      dplyr::mutate(
        days = stringr::str_match(eaf_filename,
                                  '\\w_\\d{3}_(\\d{3})\\.eaf')[, 2],
        months = as.numeric(days) / 30.25) %>%
      dplyr::select(-days)
  }

  errors <- dplyr::bind_rows(
    # "Empty" transcriptions
    annotations %>%
      dplyr::filter(transcription == '0.',
                    !(participant %in% c('CHI', 'EE1'))) %>%
      dplyr::mutate(
        error = 'transcription is 0. but participant is not CHI or EE1'),
    empty_transcriptions <- annotations %>%
      dplyr::filter(is_empty(transcription)) %>%
      dplyr::mutate(error = 'transcription is empty'),
    # Tiers that should be empty but aren't for CHI/non-CHI
    too_young_for_lex_or_mwu <- annotations %>%
      add_age_in_months %>%
      dplyr::filter(months < 8,
                    participant == 'CHI',
                    is_not_empty(lex) | is_not_empty(mwu)) %>%
      dplyr::select(-months) %>%
      dplyr::mutate(error = glue::glue('participant is younger than 8 months',
                                       ' but lex/mwu is filled')),
    chi_with_xds <- annotations %>%
      dplyr::filter(participant == 'CHI', is_not_empty(xds)) %>%
      dplyr::mutate(error = glue::glue('participant is CHI but xds is filled')),
    non_chi_with_chi_subtiers <- annotations %>%
      dplyr::filter(
        participant != 'CHI',
        is_not_empty(lex) | is_not_empty(mwu) | is_not_empty(vcm)) %>%
      dplyr::mutate(error = 'participant is not CHI but lex/mwu/vcm is filled'),
    # Tiers that shouldn't be empty but are for CHI/non-CHI
    non_chi_without_xds <- annotations %>%
      dplyr::filter(participant != 'CHI', is_empty(xds)) %>%
      dplyr::mutate(error = 'participant is not CHI but xds is empty'),
    old_chi_without_vcm <- annotations %>%
      add_age_in_months %>%
      dplyr::filter(participant == 'CHI',
                    months >= 8,
                    is_empty(vcm)) %>%
      dplyr::select(-months) %>%
      dplyr::mutate(
        error = 'participant is older than 8 months but vcm is empty'),
    # vcm/lex/mwu dependencies
    annotations %>%
      add_age_in_months %>%
      dplyr::filter(months >= 8) %>%
      dplyr::select(-months) %>%
      # vcm is 'C', lex should be filled; if lex is 'W', mwu should be filled
      dplyr::mutate(error = dplyr::case_when(
        vcm == 'C' & is_empty(lex) ~ 'vcm is C but lex is empty',
        vcm != 'C' & is_not_empty(lex) ~ 'vcm is not C but lex is filled',
        lex == 'W' & is_empty(mwu) ~ 'lex is W but mwu is empty',
        lex != 'W' & is_not_empty(mwu) ~ 'lex is not W but mwu is filled',
        TRUE ~ NA_character_
      )) %>%
      dplyr::filter(!is.na(error)),
    # vcm, lex, mwu, xds only take expected values
    annotations %>%
      dplyr::filter(is_not_empty(vcm),
             !vcm %in% c('C', 'N', 'Y', 'L', 'U')) %>%
      dplyr::mutate(error = 'vcm is not C, N, Y, L, or U'),
    annotations %>%
      dplyr::filter(is_not_empty(lex),
                    !lex %in% c('W', '0')) %>%
      dplyr::mutate(error = 'lex is not W or 0'),
    annotations %>%
      dplyr::filter(is_not_empty(mwu),
                    !mwu %in% c('1', 'M')) %>%
      dplyr::mutate(error = 'mwu is not 1 or M'),
    annotations %>%
      dplyr::filter(is_not_empty(xds),
                    !xds %in% c("A", "C", "U", "O", "B", "P")) %>%
      dplyr::mutate(error = 'xds is not A, C, U, O, B, or P'),
    )

  # Check that there is just one error column added in all the chains above
  assertthat::are_equal(colnames(annotations),
                        colnames(errors %>% dplyr::select(-error))) %>%
    invisible()

  errors_wide <- errors %>%
    dplyr::select(eaf_filename, transcription_id, error) %>%
    dplyr::mutate(error_number = dplyr::row_number(),
                  .by = c(eaf_filename, transcription_id)) %>%
    tidyr::pivot_wider(values_from = error, names_from = error_number,
                       names_prefix = 'error_')

  return(errors_wide)
}


#' Load VIHI annotation data
#'
#' Clone BLAB-private [vihi_annotations](https://github.com/bergelsonlab/vihi_annotations.git)
#' repo to `~/BLAB_DATA` once before using this function.
#'
#' The speaker TIER is identified by the `participant` column. Other tiers are
#' in columns.
#'
#' Notes:
#' - Annotation are checked for errors for the standard ACLEW tiers only.
#'   Interval-level checks aren't currently checked at all.
#' - Annotations marked as PI are included. Filter them out if you don't want
#'   them.
#' - Every recording has been given an interval 0 with sampling type "initial",
#'   which corresponds to the first 90 minutes but EXCLUDING any overlap with
#'   the random or hi-vol intervals. If any of the sampled intervals (random or
#'   hi-vol) is in the first 90 minutes, their annotations will NOT be included
#'   in interval 0. However, any annotations within the first 90 minutes will
#'   be given the value `TRUE` in the `is_first_90_minutes` column regardless of
#'   whether it is in interval 0 or not.
#' - The transcribed utterance can be empty (''). Normally, that means that a
#'   code interval has been segmented but not annotated. But there might be
#'   other stray utterance segments like that.
#' - (relevant for non-speaker TIERs only) Currently, there is no way to tell
#'   whether an annotation is missing because it was not segmented or because it
#'   was segmented but not yet annotated: both are represented as NA. This will
#'   change in the future: missing segment will still be NA, but missing
#'   annotation will be ''.
#'
#' @inheritParams get_seedlings_nouns
#'
#' @param table Which table to return - `annotations` (the default) or
#' `intervals`. If `merged`, returns the `annotations` table with the interval
#' information merged in. Intervals without annotations won't be included. If
#' `all`, returns a named list of both tables.#'
#'
#' @param subset Which pre-defined subset of the data should be loaded?
#' - 'random_hivol' (the default) loads the annotations from the 15 randomly sampled
#' intervals and the top-5 high-volubility intervals from all recordings in the corpus.
#' - 'VI_TD' loads the annotations from the random, the top-5
#' high-volubility intervals, and the initial 90 minutes interval
#' from VI recordings and their TD matches.
#' - 'HI_TD_HAM' loads the annotations from the random and the top-5
#' high-volubility intervals from HI recordings and their TD hearing age matches.
#' - 'HI_TD_CAM' loads the annotations from the random and the top-5
#' high-volubility intervals from HI recordings and their TD chronological age matches.
#' - 'everything' loads all annotations from all tiers. Exercise caution with
#' this option: the data will include incomplete and unchecked annotations.
#'
#' @param include_all_tier_types Should all tier types be included in the
#' output? If `FALSE` (the default), only tiers that are relevant to the subset
#' are returned. For all subsets but 'everything, the relevant tier types are: 
#' transcription, vcm, lex, mwu, xds. For the 'everything' subset, this parameter 
#' is ignored as all tier types are returned.
#'
#' @param allow_annotation_errors In case errors are found in the annotations,
#' should the function throw an error (`FALSE`, the default) or add `error_n`
#' columns to the `annotations` table? Use only as a way to inspect the errors,
#' not as a way to ignore them.
#'
#' @param include_pi Should annotations marked as PI be included in the output?
#' If `FALSE` (the default), they are filtered out.
#'
#' @return A table or a list of tables depending on the `table` parameter.
#' @export
#'
#' @examples
#' \dontrun{
#' vitd_annotations <- get_vihi_annotations(version='0.0.0.9006-dev.5',
#'                                          subset='VI+TD-VI')
#'
#' vitd <- get_vihi_annotations(version='0.0.0.9006-dev.5', subset='VI+TD-VI',
#'                              table='all')
#' vitd$annotations %>% head()
#' vitd$intervals %>% head()
#' }
#'
get_vihi_annotations <- function(
    version = NULL,
    subset = c('random_hivol', 'VI_TD', "HI_TD_CAM", "HI_TD_HAM", "repetition", "babbling", 'everything'),
    table = c('annotations', 'intervals', 'merged', 'all'),
    include_all_tier_types = FALSE,
    allow_annotation_errors = FALSE,
    include_pi = FALSE) {

  subset <- match.arg(subset)
  table <- match.arg(table)
  
  if (!is.null(version) && version <= archived_version) {
    warning(glue::glue('You are using an archived version of the vihi_annotations dataset ({version}). \\
                      This will only allow you get the raw table and does not support any new features. Please update to the latest version.'))
  }

  tables <- get_vihi_annotations_tables(version)

  if (subset != "everything" & version > "0.0.0.9011") {
    # Select the intervals
    tables$intervals <- get_vihi_intervals(tables, subset)

    # Keep only annotations from the selected intervals
    tables$annotations <- tables$annotations %>%
      dplyr::semi_join(tables$intervals, by=c('eaf_filename', 'code_num'))

    # Select tiers, unless include_all_tier_types is TRUE
    if (!isTRUE(include_all_tier_types)) {
      tables$annotations <- tables$annotations %>%
        dplyr::select(-any_of(c('utt', 'inq', 'fun', 'pro', 'rep', 'cds')))
    }
  }

  if (!include_pi) {
    tables$annotations <- tables$annotations %>%
      dplyr::filter(is.na(PI)) %>% 
      dplyr::select(-any_of(c("PI")))
  }

  # Run checks on annotations
  annotation_errors <- find_errors_in_vihi_annotations(tables$annotations)
  if (nrow(annotation_errors) > 0) {
    if (isTRUE(allow_annotation_errors)) {
      tables$annotations <- tables$annotations %>%
        dplyr::left_join(annotation_errors,
                         by=c('eaf_filename', 'transcription_id'))
      warning(glue::glue('
        Errors found in {nrow(annotation_errors)} annotations - check the \\
        `error` column in the `annotations` table.

        You set `allow_annotation_errors` to TRUE. This setting should only \\
        be used to inspect the errors. Do not use it to ignore and forget.'))
    } else {
      stop(glue::glue("
        Errors found in {nrow(annotation_errors)} annotations. \\
        Rerun with allow_annotation_errors=TRUE and `table` set to anything \\
        but `intervals` and check the `error` column in the `annotations` \\
        table. For example:

        library(dplyr)

        tables <- get_vihi_annotations(version=\'{version}\',
                                       table = \'all\',
                                       allow_annotation_errors=TRUE)
        tables$annotations %>%
           filter(if_any(starts_with('error_'), ~ !is.na(.)))
        "))
    }
  }

  result <- switch(table,
                   'annotations' = tables$annotations,
                   'intervals' = tables$intervals,
                   'merged' = dplyr::left_join(tables$annotations,
                                               tables$intervals,
                                               by=c('eaf_filename', 'code_num'),
                                               relationship = 'many-to-one'),
                   'all' = tables[c('annotations', 'intervals')])

  if (rlang::is_null(result)) {
    stop(glue::glue('Unknown values of the `table` argument: `table`'))
  }

  return(result)
}

#' 
#' @noRd
get_vihi_intervals <- function(tables, subset){
  intervals <- tables$intervals
  matches <- tables$matches
  interval_groups <- tables$interval_groups
  
  if (subset == 'random_hivol') {
    intervals <- intervals %>%
      dplyr::filter(sampling_type == 'random' | is_top_5_high_vol)
  } else if (subset == 'VI_TD') {
    vi_td_matches <- matches %>% 
      dplyr::filter(match_type == "VAM")
    intervals <- intervals %>%
      dplyr::filter(
        fs::path_ext_remove(eaf_filename) %in% c(vi_td_matches$VIHI_recording_id, vi_td_matches$TD_recording_id),
        sampling_type == 'random' | is_top_5_high_vol | sampling_type == 'initial'
      )
  } else if (stringr::str_starts(subset, "HI_TD")) {
    subset_match_type <- stringr::str_split_i(subset, "_", 3) 
    hi_td_matches <- matches %>% 
      dplyr::filter(match_type == subset_match_type)
    intervals <- intervals %>%
      dplyr::filter(
        fs::path_ext_remove(eaf_filename) %in% c(hi_td_matches$VIHI_recording_id, hi_td_matches$TD_recording_id),
        sampling_type == 'random' | is_top_5_high_vol
      )
  } else if (subset %in% c('repetition', 'babbling')) {
    selected_groups <- interval_groups %>% 
      dplyr::filter(.data[[subset]] == "finished")
    intervals <- intervals %>% 
      dplyr::mutate(recording_id = fs::path_ext_remove(eaf_filename)) %>% 
      dplyr::semi_join(selected_groups, by = c("recording_id", "sampling_type")) %>% 
      dplyr::filter(sampling_type != "high-volubility" | is_top_5_high_vol) %>% 
      dplyr::select(-recording_id)
  }

  return(intervals)
}

get_VIHI_recordings_with_matches <- function(
    matches, 
    paired=FALSE,
    subset = c('VI_TD', "HI_TD", "HI_TD_CAM", "HI_TD_HAM")) {
  
  subset = match.arg(subset)
  
  if (subset == 'VI_TD') {
    only_matches <- matches %>% 
      dplyr::filter(match_type == "VAM")
  } else if (stringr::str_starts(subset, "HI_TD")) {
    subset_match_type <- stringr::str_split_i(subset, "_", 3) 
    if (is.na(subset_match_type)) {
      only_matches <- matches %>% 
        dplyr::filter(match_type %in% c("CAM", "HAM"))
    } else {
      only_matches <- matches %>% 
        dplyr::filter(match_type == subset_match_type)
    }
  }
  if (paired) return(only_matches %>% dplyr::select(VIHI_recording_id, TD_recording_id))
  return(unique(c(only_matches$VIHI_recording_id, only_matches$TD_recording_id)))
  
}

check_intervals_for_tier <- function(){
  #' PSEUDOCODE
  #' annotations %>% 
  #' Check for error
  #' group by code num, sum count the number of "errors" or missing anno for each category 
  #' Also count number of annotations
  #' compare to see if unfinished or in progress
  #' check for is_silent intervals
  #' intervals %>% 
  #' filter for top 5 and add initial
  #' merged with error summary table from annotations
  #' group by sampling type and sum count total number of errors/total number of errorful intervals
  
  annotations_with_errors <- annotations %>% 
    dplyr::mutate(
      cds_anno = (xds == "C"),
      cds_error = (xds == "C" & is.na(cds)),
      interqual_anno = !participant %in% c("CHI", "EE1"),
      interqual_error = (!participant %in% c("CHI", "EE1")) & (is.na(utt) | is.na(inq)),
      babbling_anno = (participant == "CHI" & vcm == "C"),
      babbling_error = participant == "CHI" & vcm == "C" & (transcription == "0." | is.na(transcription)),
      rep_anno = (lex == "W"),
      rep_error = (lex == "W" & is.na(rep))
    ) 
  
  intervals_with_error <- annotations_with_errors %>% 
    group_by(eaf_filename, code_num) %>% 
    # i need to calculate total number of anno that SHOULD be filled out, and number of anno that is not
    summarize(
      cds_count = sum(cds_anno, na.rm = TRUE), 
      cds_error = sum(cds_error, na.rm = TRUE), 
      interqual_count = sum(interqual_anno, na.rm = TRUE),
      interqual_error = sum(interqual_error, na.rm = TRUE),
      babbling_count = sum(babbling_anno, na.rm = TRUE),
      babbling_error = sum(babbling_error, na.rm = TRUE),
      rep_count = sum(rep_anno, na.rm = TRUE),
      rep_error = sum(rep_error, na.rm = TRUE)
    ) %>% 
    mutate(
      cds_tier = case_when(
        cds_count == 0 | is.na(cds_count) ~ "finished",
        cds_count != 0 & (cds_error == 0 | is.na(cds_error)) ~ "finished",
        cds_count != 0 & cds_error < cds_count ~ "in_progress",
        TRUE ~ "not_started"
      ),
      interqual = case_when(
        interqual_count == 0 | is.na(interqual_count) ~ "finished",
        interqual_count != 0 & (interqual_error == 0 | is.na(interqual_error)) ~ "finished",
        interqual_count != 0 & interqual_error < interqual_count ~ "in_progress",
        TRUE ~ "not_started"
      ),
      babbling = case_when(
        babbling_count == 0 | is.na(babbling_count) ~ "finished",
        babbling_count != 0 & (babbling_error == 0 | is.na(babbling_error)) ~ "finished",
        babbling_count != 0 & babbling_error < babbling_count ~ "in_progress",
        TRUE ~ "not_started"
      ),
      repetition = case_when(
        rep_count == 0 | is.na(rep_count) ~ "finished",
        rep_count != 0 & (rep_error == 0 | is.na(rep_error)) ~ "finished",
        rep_count != 0 & rep_error < rep_count ~ "in_progress",
        TRUE ~ "not_started"
      )
    ) %>% 
    select(eaf_filename, code_num, cds_tier, interqual, babbling, repetition)
  
  interval_check <- intervals %>% 
    filter(sampling_type %in% c("initial", "random") | is_top_5_high_vol) %>% 
    left_join(intervals_with_error, by = c("eaf_filename", "code_num")) %>% 
    mutate(
      cds_tier = ifelse(is_silent == "Y", "finished", cds_tier),
      interqual = ifelse(is_silent == "Y", "finished", interqual),
      babbling = ifelse(is_silent == "Y", "finished", babbling),
      repetition = ifelse(is_silent == "Y", "finished", repetition)
    )
  
  interval_groups_check <- interval_check %>% 
    group_by(eaf_filename, sampling_type) %>%
    summarize(
      cds_tier = case_when(
        all(cds_tier == "not_started" | is.na(cds_tier)) ~ "not_started",
        all(cds_tier == "finished") ~ "finished",
        TRUE ~ "in_progress"
      ),
      interqual = case_when(
        all(interqual == "not_started" | is.na(interqual)) ~ "not_started",
        all(interqual == "finished") ~ "finished",
        TRUE ~ "in_progress"
      ),
      babbling = case_when(
        all(babbling == "not_started" | is.na(babbling)) ~ "not_started",
        all(babbling == "finished") ~ "finished",
        TRUE ~ "in_progress"
      ),
      repetition = case_when(
        all(repetition == "not_started" | is.na(repetition)) ~ "not_started",
        all(repetition == "finished") ~ "finished",
        TRUE ~ "in_progress"
      )
    )
  return(interval_groups_check)
}
