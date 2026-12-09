#' Get the legends for the item columns for CDI forms, with which category they belong to. 
#' 
#' @details
#' Items include the vocabulary checklist items, gesture items, and sentence items.
#' These two csv (for WG and WS) was downloaded from WebCDI's GitHub [repo](https://github.com/langcog/web-cdi/tree/master/webcdi/cdi_form_csv/cdi_forms), 
#' specifically the files `[English_WG].csv` and `[English_WS].csv`.
#' 
#' @param form Which kind of cdi form is this (`WG` or `WS`)?
#' 
#' @export
get_cdi_dict <- function(form = c("WG", "WS")) {
  form <- match.arg(form)
  
  wg_key <- readr::read_csv(system.file("extdata", "English_WG_dictionary.csv", package = "blabr"), show_col_types=FALSE)
  ws_key <- readr::read_csv(system.file("extdata", "English_WS_dictionary.csv", package = "blabr"), show_col_types=FALSE)
  
  if (form == "WG") {
    return(wg_key)
  } else if (form == "WS") {
    return(ws_key)
  }
}

#' Clean up raw CDI output (item + summary) for any project administered through
#' WebCDI.
#' 
#' @param cdi_df Dataframe of the csv file downloaded from WebCDI 
#' (you should use the csv with both item level and summary data)
#' @param form Which kind of cdi form is this (`WG` or `WS`). 
#' Will only include columns from each form.
#' @param table Which subset of the output to include? 
#' All table include id-related columns: "study_name", "subject_id", "repeat_num".
#' - "summary" (default): each row is one cdi form, including aggregated score 
#' for each form (e.g. total words produced, total number of first gestures, etc.).
#' - "wordlevel": each row is an item on one cdi form, with an "item" column 
#' for the name of the item and a "response" column.
#' - "raw": this is the rawest form of the data as downloaded from webcdi, with 
#' id-related columns added, each row is one cdi form, including columns for 
#' each item and columns for aggregated score, 
#' as well as metadata columns (e.g. date created, webcdi link, admin id, etc.). 
#' Is not affected by `withDemographic` and `justWord` parameters.
#' @param new_cols a vector of string, names of new colummns added to the output 
#' from WebCDI (if any). Will count these new columns as ID and keep them in every 
#' version of the CDI tables. Useful for any unique id columns generated from
#' the WebCDI output
#' @param withDemographic Should the data include answers to demographic questions 
#' (e.g. sibling count, birth order, caregive info, etc.)? These columns are not 
#' treated as item, so if you select `wordlevel` table, the demographic 
#' answers will be included in every row. If you select `raw` table, demographic 
#' columns will always be included. `FALSE` is default. 
#' @param justWord Should the data include only vocabulary checklist item? If 
#' `TRUE` (default), returns only `Words Produced` and `Words Understood` related 
#' columns for `summary` table and vocabulary items for `wordlevel` table. If 
#' `FALSE`, will include gestures-related items for `WG` form and sentence-related 
#' items for `WS` form. If you select `raw` table, all items will be included 
#' regardless of this variable. 
#' @param rename For `WS` form, do we standardize the name of the 
#' word-related summary item to be the same as `WG` form. If `TRUE` (default), the 
#' three summary columns in WS named `Total Produced`, `Total Produced Percentile-sex`, 
#' and `Total Produced Percentile-both` will  changed to `Words Produced`, 
#' `Words Produced Percentile-sex` and `Words Produced Percentile-both`. Otherwise, 
#' they will remain unchanged
#' 
#' @return A dataframe of the wrangled CDI output according to the parameters
#' @export
#' 
wrangle_web_cdi <- function(cdi_df,
                            form = c("WG", "WS"),
                            table = c("summary", "wordlevel", "raw"),
                            new_cols = NULL,
                            withDemographic = FALSE,
                            justWord = TRUE,
                            rename = TRUE) {
  form <- match.arg(form)
  table <- match.arg(table)
  
  wg_key <- get_cdi_dict("WG")
  ws_key <- get_cdi_dict("WS")
  wg_cols <- wg_key$item
  ws_cols <- ws_key$item
  
  item_cols <- union(wg_cols, ws_cols)
  summary_cols <- union(wg_summary_cols, ws_summary_cols) # these are defined in in_cdi.R
  
  all_cols <- colnames(cdi_df)
  id_cols <- c("study_name", "subject_id", "repeat_num")
  if (!is.null(new_cols)) {
    id_cols <- c(id_cols, new_cols)
  }
  admin_cols <- c("opt_out", "local_lab_id", "administration_id", "link", "completed", "completedBackgroundInfo", "due_date", "last_modified", "created_date", "completed_date", "event_id")
  demographic_cols <- all_cols[!all_cols %in% c(id_cols, admin_cols, summary_cols, item_cols)]
  
  if (withDemographic) {
    cols_to_keep <- c(id_cols, demographic_cols)
  } else {
    cols_to_keep <- id_cols
  }
  
  if (justWord) {
    wg_cols <- wg_key %>% 
      dplyr::filter(item_type == "word") %>% 
      dplyr::pull(item)
    ws_cols <- ws_key %>% 
      dplyr::filter(item_type == "word") %>% 
      dplyr::pull(item)
    wg_summary_cols <- wg_summary_cols[stringr::str_detect(wg_summary_cols, "(Produced)|(Understood)")]
    ws_summary_cols <- ws_summary_cols[stringr::str_detect(ws_summary_cols, "(Produced)|(Understood)")]
  }
  
  # decide for each form
  if (form == "WG") {
    item_cols <- wg_cols
    summary_cols <- wg_summary_cols
  } else if (form == "WS") {
    if (rename == TRUE) {
      cdi_df <- cdi_df %>% 
        dplyr::rename(
          `Words Produced` = `Total Produced`, 
          `Words Produced Percentile-sex` = `Total Produced Percentile-sex`, 
          `Words Produced Percentile-both`= `Total Produced Percentile-both`
        ) # so we have the same name for form WG and WS
    }
    item_cols <- ws_cols
    summary_cols <- ws_summary_cols 
  } 
  
  if (table != "wordlevel") {
    if (table == "summary") {
      cols_to_keep <- c(cols_to_keep, summary_cols)
    } else {
      cols_to_keep <- all_cols
    }
    cdi_df <- cdi_df %>% 
      dplyr::select(dplyr::any_of(cols_to_keep))
    
  } else {
    cdi_df <- cdi_df %>% 
      dplyr::select(dplyr::any_of(c(cols_to_keep, item_cols))) %>% 
      tidyr::pivot_longer(cols = dplyr::all_of(item_cols), names_to = "item", values_to = "response")
  }
  
  return(cdi_df)
}

#' Convert summary scores in CDIs subsections into percentage of items selected over total number of items
#' 
#' @details
#' This function takes the summary score of each subsection and divide it by the total number of items in that subsection, returning a percentage score. It will apply this calculation to any column that matches the name of a summary column (either from WebCDI output or from the SEEDLingS CDI spreadsheet). E.g., for column `CDIcomp` in the SEEDLingS CDI spreadsheet, the new column will be called `CDIcomp-percentage`, while for column `Words Produced` in a WebCDI output, it will be named `Words Produced Percentage`, to stay consistent with other columns naming convention. The function uses a lookup table to determine the total number of items in each subsection, which is stored in a CSV file within the package.
#' 
#' @param df A wrangled CDI dataframe (either from WebCDI output or from the SEEDLingS CDI spreadsheet)
#' @param is_seedlings A boolean indicating whether the dataframe is from the SEEDLingS CDI spreadsheet (`TRUE`) or from WebCDI output (`FALSE`), since these two formats have different column names. Default is `TRUE`.
#' 
#' @return A dataframe with a new column with percentage scores for each subsection. The new column is added right after the original column
#' 
#' @export
add_cdi_percentage_score <- function(df, is_seedlings = TRUE){
  pomp_lookup <- readr::read_csv(system.file("extdata", "pomp_lookup.csv", package = "blabr"), show_col_types=FALSE)
  
  if (is_seedlings) {
    pomp_by_cdi <- pomp_lookup %>% dplyr::rename(cdi_section = seedlings_cdi_section)
    suffix <- "-percentage"
  } else {
    pomp_by_cdi <- pomp_lookup %>% dplyr::rename(cdi_section = webcdi_section)
    suffix <- " Percentage"
  }
  pomp_by_cdi <- pomp_by_cdi %>% 
    dplyr::filter(!is.na(cdi_section)) %>% 
    dplyr::select(cdi_section, n_items)
  
  old_columns <- pomp_by_cdi$cdi_section

  final_df <- df %>% 
    dplyr::mutate(
      dplyr::across(
        dplyr::any_of(pomp_by_cdi$cdi_section),
        ~round(.x / pomp_by_cdi$n_items[pomp_by_cdi$cdi_section == cur_column()], 2),
        .names = "{.col}{suffix}"
      )
    ) 
  
  # The original mutate across functions add all the new columns to the end. Use relocate to move them behind their original column, and reduce to iteratively apply this relocation to every possible column that has a percentage score (if any)
  final_df <- purrr::reduce(
    old_columns,
    \(d, col) relocate(d, any_of(paste0(col, suffix)), .after = any_of(col)),
    .init = final_df
  ) 

  
  return(final_df)
}

#' Load VIHI cdi output from BLAB_SHARE 
#' 
#' (blab_share server will need to be mounted)
#' 
#' @inheritParams wrangle_web_cdi
#' @param population Which group of participants to include (`VI`, `HI`, `TD`, or 
#' `VIHI` (which will include all three, default))?
#' @param form Which kind of cdi forms to include (`WG`, `WS`, or `both` (default))? 
#' The data will only include items that are featured on said form.
#' 
#' @export
#' 
get_vihi_cdi <- function(population = c("VIHI", "VI", "HI", "TD"),
                         form = c("all", "WG", "WS"),
                         table = c("summary", "wordlevel", "raw"),
                         withDemographic = FALSE,
                         justWord = TRUE) {
  population <- match.arg(population)
  form <- match.arg(form)
  table <- match.arg(table)
  
  cdi_path <- file.path(get_blab_share_path(), "VIHI/Surveys/CDI/VIHI/VIHI_CDI_wordlevel.csv")
  cdi_full <- readr::read_csv(cdi_path, show_col_types=FALSE) %>% 
    dplyr::mutate(Population = stringr::str_sub(VIHI_ID, 1, 2)) 
  
  vihi_id_key <- cdi_full %>%
    dplyr::select(VIHI_ID, Population, Form, exact_age, subject_id, repeat_num, study_name)

  cdi_wg <- cdi_full %>%
    dplyr::filter(Form == "WG") %>%
    dplyr::select(-VIHI_ID, -Population, -Form, -exact_age)

  cdi_ws <- cdi_full %>%
    dplyr::filter(Form == "WS") %>%
    dplyr::select(-VIHI_ID, -Population, -Form, -exact_age)

  cdi_wg_wrangled <- wrangle_web_cdi(cdi_wg,
                                     form = "WG",
                                     table = table,
                                     withDemographic = withDemographic,
                                     justWord = justWord,
                                     rename = FALSE) %>%
    dplyr::mutate(Form = "WG") %>%
    dplyr::left_join(vihi_id_key)


  cdi_ws_wrangled <- wrangle_web_cdi(cdi_ws,
                                     form = "WS",
                                     table = table,
                                     withDemographic = withDemographic,
                                     justWord = justWord,
                                     rename = FALSE) %>%
    dplyr::mutate(Form = "WS") %>%
    dplyr::left_join(vihi_id_key)

  if (form == "all") {
    final_cdi <- dplyr::bind_rows(cdi_wg_wrangled, cdi_ws_wrangled)
  } else if (form == "WS") {
    final_cdi <- cdi_ws_wrangled
  } else {
    final_cdi <- cdi_wg_wrangled
  }

  if (population != "VIHI") {
    final_cdi <- final_cdi %>%
      dplyr::filter(Population == population)
  }

  final_cdi <- final_cdi %>%
    dplyr::select(-study_name) %>%
    dplyr::select(VIHI_ID, Population, Form, exact_age, everything())

  return(final_cdi)
}

#' Load CDI output from all RO1 studies and SemPhonD
#' 
#' @details
#' Clone BLAB-private [r01_cdi_spreadsheet](https://github.com/bergelsonlab/r01_cdi_spreadsheet.git)
#' repo to `~/BLAB_DATA` once before using this function. 
#' 
#' @inheritParams wrangle_web_cdi
#' @param study Which study(s) to include among (`WFR`, `CLF`, `PBS`, `MISCOM`, 
#' `ProsPr`, `PreFunc`, `SemPhonD`, or `SPARKED`)? Provide either a string (if only 
#' selecting one study) or a vector of strings (for multiple studies)
#' If `NULL` (default), will include all studies. 
#' @param version version tag to checkout
#' 
#' @export
#'
get_r01_cdi <- function(table = c("summary", "wordlevel", "raw"),
                        study = NULL,
                        withDemographic = FALSE,
                        justWord = TRUE,
                        version=NULL) {
  ro1_cdi <- get_df_file('r01_cdi_spreadsheet', "all_cdi.csv",
                         version = version)
  
  all_studies = c("WFR", "CLF", "PBS", "MISCOM", "ProsPr", "PreFunc", "SemPhonD", "SPARKED")
  if (is.null(study)) {
    message(glue::glue(
      "Reading CDIs from all R01 project (WFR, CLF, PBS, MISCOM, ProsPr, PreFunc, SPAKRED) and SemPhonD.\n",
      "If you want to only get a subset of them, provide the `study` parameter.\n",
      "For example, add ', study=c('WFR', 'MISCOM')' to get the CDIs from WFR and MISCOM")
    )
    study <- all_studies
  } else {
    study <- match.arg(study, all_studies, several.ok = TRUE)
  }
  message("Reading CDIs from the following projects:")
  print(study)
  message(glue::glue(
    "\nAny misspelled or unknown studies are ignored. If this is not what you are expecting, make sure that the name of the study is spelled correctly (including capitalization) as follows:\n",
    "WFR, CLF, PBS, MISCOM, ProsPr, PreFunc, SemPhonD, SPARKED\n",
    "Remove the 'study' parameter to get all studies by default.")
  )
  
  table <- match.arg(table)
  new_cols = c("study_id", "study_name_webcdi", "unique_cdi_id")
  
  cdi_wg <- ro1_cdi %>%
    dplyr::filter(form == "WG") %>%
    dplyr::select(-form) %>% 
    wrangle_web_cdi(form = "WG",
                    new_cols = new_cols,
                    table = table,
                    withDemographic = withDemographic,
                    justWord = justWord,
                    rename = FALSE) %>%
    dplyr::mutate(form = "WG") %>% 
    dplyr::filter(study_id %in% study)
  
  cdi_ws <- ro1_cdi %>%
    dplyr::filter(form == "WS") %>%
    dplyr::select(-form) %>% 
    wrangle_web_cdi(form = "WS",
                    new_cols = new_cols,
                    table = table,
                    withDemographic = withDemographic,
                    justWord = justWord,
                    rename = FALSE) %>%
    dplyr::mutate(form = "WS") %>% 
    dplyr::filter(study_id %in% study)
  
  if (nrow(cdi_wg) == 0 & nrow(cdi_ws) == 0) {
    stop("No CDIs found for the specified study/studies. Please check the spelling and capitalization of the study name(s).")
  } else if (nrow(cdi_ws) == 0) {
    final_cdi <- cdi_wg
  } else if (nrow(cdi_wg) == 0) {
    final_cdi <- cdi_ws
  } else {
    final_cdi <- dplyr::bind_rows(cdi_wg, cdi_ws)
  }
  
  final_cdi <- final_cdi %>% 
    dplyr::select(study_id, study_name, subject_id, repeat_num, form, unique_cdi_id, dplyr::everything()) 
  
  return(final_cdi)
}

#' Select all word item columns for a cdi spreadsheet
#' 
#' @details
#' This function was used to generate the current seedlings cdi spreadsheet
#' as retrieved by `get_cdi_spreadsheet()`.
#'
#' @param data a dataframe of the original cdi csv
#' @param cdi_type Either wg or ws
#'
#' @return New dataframe containing only vocabulary item column
#' 
#' @export
cdi_get_words <- function(data, cdi_type = "wg") {

  data <- if (cdi_type == "wg" | cdi_type == "WG") {
    dplyr::select(data, subject_id, completed, `baa baa`:some)
  } else {
    dplyr::select(data, subject_id, completed, `baa baa`:then)
  }

  ifelse(cdi_type == "WG" | cdi_type == "wg", dict <- system.file("extdata", "English_WG_dictionary.csv", package = "blabr"),
         ifelse(cdi_type == "WS" |cdi_type == "ws", dict <- system.file("extdata", "English_WG_dictionary.csv", package = "blabr"),
                stop("This function does not support that CDI type. Did you mean WS or WG?")))

  dict <- dict %>%
    filter(item_type == "word")

  new_names <- c("subject_ID", "completed", as.character(dict$gloss)) %>%
    str_replace_all(" ", "_")

  names(data) <- as.character(new_names)

  return(data)
}

#' Calculate the vocabulary checklist score of a cdi spreadsheet
#' 
#' @details
#' This function was used to generate the current seedlings cdi spreadsheet
#' as retrieved by `get_cdi_spreadsheet()`.
#'
#' @param data a dataframe of the original cdi csv
#' @param cdi_type Either wg or ws
#' @param remove_incomplete whether to remove any incomplete cdi forms
#'
#' @return New dataframe with vocab score
#' @export
get_vocab_score <- function(data, cdi_type, remove_incomplete = T) {

  if (remove_incomplete == T){
    data <- data %>%
      filter(completed == T)}

  data <- data %>%
    gather(key = word, value = value, 3:ncol(data)) %>%
    mutate(value = as.factor(value)) %>%
    rename(SubjectNumber = subject_ID) %>%
    group_by(SubjectNumber, value) %>%
    tally()

  if (cdi_type == "wg" | cdi_type == "WG") {
    data <- data %>%
      dplyr::mutate(
        value = forcats::fct_recode(
          value,
          "understands" = "understands",
          "produces" = "produces",
          "neither" = "NA"
        )
      )
  } else {
    data <- data %>%
      dplyr::mutate(value = forcats::fct_recode(value,
                                                "understands" = "understands",
                                                "neither" = "NA"))
  }

  data <- data %>%
    tidyr::spread(value, n, fill=0)

  if (cdi_type == "wg" | cdi_type == "WG") {
    data <- data %>%
      dplyr::mutate(CDIcomp = understands+produces,
             CDIprod = produces) %>%
      dplyr::select(SubjectNumber, CDIcomp, CDIprod)
  } else {
    data <- data %>%
      dplyr::select(SubjectNumber, produces) %>%
      dplyr::rename(CDIprod = produces)
  }
  return(data)

}

#' Get the CDI spreadsheet for SEEDLingS babies (wrangled and with added summary values)
#' 
#' @details
#' Get the seedlings CDI table from the BLAB_DATA [repo](https://github.com/BergelsonLab/cdi_spreadsheet) 
#' using `get_cdi_spreadsheet()`, but wrangled to include summary values and 
#' with options for which form to retrieve the dataframe. Clone said repo to 
#' `~/BLAB_DATA` once before using this function.
#' 
#' @param version version tag to checkout
#' @param table Which subset of the output to include? 
#' All table include demographic related items: "ResponseID", "SubjectNumber", 
#' "subj", "month", "Date_Completed", "AgeMonthUncorrected", 
#' "SeedlingsFinalSample", "Relation_to_child", "Child_gender"
#' - "summary" (default): each row is one CDI form, including aggregated score 
#' for for each section of the CDI (CDIcomp, game gestures, later gestures). If
#' a section does not have an aggregate (i.e. first signs, starting to talk), 
#' will include them as separate items with binary values (1 or 0).
#' - "wordlevel": each row is an item on one cdi form, with an "item" column 
#' for the name of the item and a "response" column.
#' - "raw": this is the rawest form of the data as saved in BLAB_DATA, with one 
#' row for each CDI form, including demographic columns, items columns, and 
#' CDIcomp, CDIprod. Is not affected by `justWord` parameters.
#' @param justWord Should the data include only vocabulary checklist item? If 
#' `TRUE` (default), returns only `CDIcomp` and `CDIprod` related  for `summary` 
#' table and only vocabulary items for `wordlevel` table. If 
#' `FALSE`, will include gestures-related items.  If you select `raw` table, all 
#' items will be included regardless of this variable. 
#' @param type "feather" or "csv". defaults to "feather"
#' 
#' @return A dataframe of the wrangled CDI output according to the parameters
#' @export
#' 
get_seedlings_cdi <- function(version=NULL, table = c("summary", "wordlevel", "raw"), justWord = TRUE,  type="feather") {

  table <- match.arg(table)
  
  demographic_cols <- c("ResponseID", "SubjectNumber", "subj", "month", 
                     "Date_Completed", "AgeMonthUncorrected", "SeedlingsFinalSample", 
                     "Relation_to_child", "Child_gender") 
                      # Does not include CDIcomp and CDIprod
  if (is.null(version)) {
    cdi_raw <- get_cdi_spreadsheet(version=version, type=type) %>% 
      dplyr::select(dplyr::all_of(demographic_cols), CDIcomp, CDIprod, dplyr::everything())
  } else {
    cdi_raw <- suppressWarnings(get_cdi_spreadsheet(version=version, type=type)) %>% 
      dplyr::select(dplyr::all_of(demographic_cols), CDIcomp, CDIprod, dplyr::everything())
  }
  if (table == "raw") {
    return(cdi_raw)
  }
  
  all_cols <- colnames(cdi_raw)
  item_cols <- all_cols[
    startsWith(all_cols, "Talk_") | 
    startsWith(all_cols, "Understand_") | 
    startsWith(all_cols, "Gestures_")
  ]
  first_signs_cols <- c("Understand_childname", "Understand_nono", "Understand_theresmommy")
  phrases_cols <- all_cols[startsWith(all_cols, "Understand_") & ! all_cols %in% first_signs_cols]
  starting_to_talk_cols <- c("Talk_parroting", "Talk_labeling")
  vocabulary_cols <- all_cols[startsWith(all_cols, "Talk_") & ! all_cols %in% starting_to_talk_cols]
  
  if (table == "wordlevel") {
    if (justWord == TRUE) {
      wrangled_cdi <- cdi_raw %>% 
        dplyr::select(dplyr::all_of(demographic_cols), vocabulary_cols) %>% 
        tidyr::pivot_longer(cols = dplyr::all_of(vocabulary_cols), names_to = "item", values_to = "response")
    } else {
      wrangled_cdi <- cdi_raw %>% 
        dplyr::select(-CDIcomp, CDIprod) %>% 
        tidyr::pivot_longer(cols = dplyr::all_of(item_cols), names_to = "item", values_to = "response")
    }
  } else if (table == "summary") {
    if (justWord == TRUE) {
      wrangled_cdi <- cdi_raw %>%
        dplyr::select(dplyr::all_of(demographic_cols), CDIcomp, CDIprod)
    } else {
      wrangled_cdi <- cdi_raw %>%
        dplyr::mutate(
          dplyr::across(
            dplyr::all_of(first_signs_cols), 
            ~ifelse(.x == "Yes", 1, 0)),
          dplyr::across(
            dplyr::all_of(starting_to_talk_cols), 
            ~ifelse(.x != "Never", 1, 0))
        ) %>% 
        dplyr::mutate(
          phrases = rowSums(
            dplyr::across(dplyr::all_of(phrases_cols), ~.x == "Understands"), 
                            na.rm = TRUE),
          
          first_gestures = rowSums(
            dplyr::across(Gestures_showobject:Gestures_allgone, ~.x != "Not Yet"), 
                                   na.rm = TRUE),
          games_gestures = rowSums(
            dplyr::across(Gestures_peekaboo:Gestures_dance, ~.x == "Yes"), 
                                   na.rm = TRUE),
          object_gestures = rowSums(
            dplyr::across(Gestures_spoonfork:Gestures_pretendstir, ~.x == "Yes"), 
                                    na.rm = TRUE),
          parent_gestures = rowSums(
            dplyr::across(Gestures_puttobed:Gestures_diaper, ~.x == "Yes"), 
                                    na.rm = TRUE),
          adult_gestures = rowSums(
            dplyr::across(Gestures_sweep:Gestures_wearglasses, ~.x == "Yes"), 
                                   na.rm = TRUE),
          
          early_gestures = first_gestures + games_gestures,
          later_gestures = object_gestures + parent_gestures + adult_gestures,
          total_gestures = early_gestures + later_gestures
        ) %>% 
      dplyr::select(
        dplyr::all_of(demographic_cols), dplyr::all_of(first_signs_cols), 
        phrases, dplyr::all_of(starting_to_talk_cols), CDIcomp, CDIprod, 
        first_gestures, games_gestures, object_gestures, 
        parent_gestures, adult_gestures, 
        early_gestures, later_gestures, total_gestures
      )
    }
  }
  
  return(wrangled_cdi)
}
