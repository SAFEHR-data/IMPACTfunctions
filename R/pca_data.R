#' Extract PCA Data
#'
#' Extract PCA flowsheet rows from the measurements table and join with PCA metadata.
#'
#' @param dataset Study dataset with admission_csn.
#' @param flowsheet Measurements flowsheet table.
#' @param pca_flowsheet_lookup PCA flowsheet lookup dictionary.
#' @param verbose Logical. Print progress messages.
#' @param diagnostics Logical. Return diagnostic output (unused).
#'
#' @return Data frame with extracted PCA flowsheet data and joined PCA metadata.
#'
#' @export
fetch_pca_data <- function(dataset,
                             flowsheet = Measurements,
                             pca_flowsheet_lookup = dictionary_flowsheet_pca,
                             verbose=TRUE,
                             diagnostics= FALSE){

  if(verbose){
    cli::cli_h3("Extracting PCA data")
    cli::cli_progress_step(
    "Extracting the PCA rows from the master flowsheet table...",
    msg_done = "PCA data extracted."
  )}

  if(any(is.na(pca_flowsheet_lookup))){
    cli::cli_alert_warning(paste0("Caution: there are NA values in the {.arg pca_flowsheet_lookup}. Some medications may not calcaulte the PCA totals correctly. \n \n Review the relevent sheet of the {.href [dictonary](", dict_url,")} or the custom table if provided. "))
  }


  # Pre-filter for involved patients only
  if(!missing(dataset)){
   # flowsheet <- flowsheet %>%
    #  filter(admission_csn %in% dataset$admission_csn)
    dataset_for_function <- dataset

  }else{
    cli::cli_alert_warning("You have not provided a study dataset. Will retrive and proccess pca flowsheets for all patients... \n 'This little maneuver's gonna cost you 51 years... - Cooper, Intersteller'")
    dataset_for_function <- NULL
    }

  # Gather all of the flowsheet rows for the patients in dataset


  flowsheet <- filter_flowsheet_data(dataset = dataset_for_function,
                                     flowsheet = flowsheet,
                                      search_string = pca_flowsheet_lookup$flowsheet_row_epic_id,
                                      search_column = "flowsheet_row_epic_id",
                                      check_search = FALSE,
                                      timeframe = "whole_flowsheet",
                                      timeframe_csn = "admission_csn",
                                      verbose = verbose)

  flowsheet_df <- flowsheet %>%
    collect() %>%
    mutate(flowsheet_row_epic_id = as.numeric(flowsheet_row_epic_id),
           value = as.numeric(value))

  if (verbose) {cli::cli_progress_done()}

  ### Prep the pca_flowsheet for the conversions by creating the mutipler, which is the value needed to get the mg per ml

  if(verbose){ cli::cli_progress_step(
    "Joining further PCA specific data columns from PCA dictionary...",
    msg_done = "PCA dictonary joined."
  )}

  pca_flowsheet_lookup <- pca_flowsheet_lookup %>%
    rowwise() %>%
    mutate(multiplier = str_extract_all(concentration,"\\(?[0-9,.]+\\)?")[[1]]) %>%
    mutate(multiplier = case_when(
      str_detect(concentration, "mcg") ~ as.numeric(multiplier)/1000,
      .default = as.numeric(multiplier)
    ))


  flowsheet_df <- flowsheet_df %>%
    select(admission_csn,flowsheet_row_epic_id, first_documented_date, recorded_date, value ) %>%
    left_join(pca_flowsheet_lookup, by= "flowsheet_row_epic_id", relationship = "many-to-many")


  if(verbose){
    cli::cli_progress_done()
    cli::cli_alert_success("Returning raw data from flowsheets")
    }

  return(flowsheet_df)

}

#' Process PCA Data
#'
#' Clean, classify, and interpolate PCA flowsheet data.
#'
#' @param pca_data Output from \code{extract_pca_data()}.
#' @param threshold_reset Numeric. Percentage drop threshold to detect resets (default 0.5).
#' @param threshold_cumulative Numeric. Proportion threshold to classify documentation type (default 0.9).
#' @param verbose Logical. Print progress messages.
#' @param diagnostics Logical. Return list for diagnostic dashboard instead of results.
#' @param bolus_candidates A data frame with columns `simple_generic_name` and
#'   `mg_per_dose_candidate` (in **mg**, for every drug). For each admission the
#'   PCA bolus size is chosen from these candidates by least squares against the
#'   mg (or volume-derived mg) curve, and the cumulative dose count is
#'   multiplied by it. The default is morphine 0.5, 1 or 2 mg; fentanyl 0.02 or
#'   0.04 mg (20 or 40 mcg); oxycodone 0.5, 1, 1.5 or 2 mg. Dose counts for a
#'   drug that has no candidates, or for an admission with neither an mg nor a
#'   volume row to fit against, are not used (with a warning).
#'
#' @details
#' Nurse-controlled analgesia (NCA) rows (`flowsheet_type` `"amount_given_nca"`,
#' or the older labels `"doses_given_nca"` / `"dose_given_nca"`) hold the amount
#' delivered in each charting hour (fentanyl in mcg, other drugs in mg). They
#' are not cumulative counters, so they are summed per hour, converted to mg,
#' and returned as separate rows with `delivery = "NCA"`.
#'
#' @return If \code{diagnostics = FALSE}: data frame with cumulative PCA usage and binned totals by admission and hour and drug. All values are given in milligram (mg) regardless of drug.
#'   The `delivery` column is `"PCA"` or `"NCA"`; NCA rows have the same columns, so summing `binned_value` or `binned_value_ome` per admission includes both.
#'   If \code{diagnostics = TRUE}: list containing processed flowsheet data and results.
#'
#' @importFrom zoo na.approx
#' @export
proccess_pca_data <- function(pca_data,
                              threshold_reset = 0.5, # a drop of x percentage will trigger a reset
                              threshold_cumulative = 0.9, # What percentage of data points should be positive or neutral to consider the documentation type as cumulative
                              verbose = TRUE,
                              diagnostics = FALSE,
                              bolus_candidates = pca_bolus_candidates_default){


  if(verbose){
    cli::cli_h3("Proccessing PCA data")
    cli::cli_progress_step(
    "Cleaning and deduplicating rows...",
    msg_done = "PCA data cleaned"
  )}

  # Check duplication, where there is duplication, keep the row with the most recent documented date
  flowsheet_df <- pca_data %>%
    group_by(admission_csn, flowsheet_row_epic_id, recorded_date) %>%
    slice_max(first_documented_date, n= 1, with_ties = FALSE) %>%
    arrange(admission_csn, recorded_date)

  ## Nurse-controlled analgesia (NCA) rows hold the amount given in each
  ## charting hour, not a cumulative counter. Take them out here so they skip
  ## the reset/cumulative logic below, and handle them in pca_nca_hourly().
  nca_df <- flowsheet_df %>%
    ungroup() %>%
    filter(flowsheet_type %in% pca_nca_types, !is.na(value), value > 0)

  ## Convert the volume given to mg given for direct comparison
  flowsheet_df <- flowsheet_df %>%
    mutate(
    value = case_when(
      flowsheet_type == "volume_given" ~ (value * as.numeric(multiplier)),
      flowsheet_type == "mg_given" & simple_generic_name == "fentanyl" ~ (value/1000),
      .default = value
    ))


  flowsheet_df <- flowsheet_df %>% filter(flowsheet_type %in% c("doses_given","mg_given", "volume_given" ))

  ## Admissions with NCA rows only: nothing for the PCA steps below to do.
  if(nrow(flowsheet_df) == 0){
    result <- pca_add_ome(pca_nca_hourly(nca_df))
    if(verbose){cli::cli_progress_done()}
    if(diagnostics){
      cli::cli_alert_warning("Returning the list for diagnostics. Use in {.fn pca_diagnostics} only.")
      return(list(flowsheet_df, result))
    }
    cli::cli_alert_success("Returning pca_dataset")
    return(result)
  }

  if(verbose){
    cli::cli_progress_done()
    cli::cli_progress_step(
      "Generating features...",
      msg_done = "Features generated"
    )}

  ## Assign the shift start time at 7am or pm.
  flowsheet_df <- flowsheet_df %>%
    mutate(shift_start = floor_date(recorded_date - hours(7), "12 hours") + hours(7)) %>%
    arrange(admission_csn, flowsheet_type, recorded_date)

  ## Calculate the delta of the value before (absolute diff) and the Delta (percentage diff)
  ## Calculate the proportion of delta values that are positive
  ## Detect resets
  flowsheet_df <- flowsheet_df %>%
    group_by(admission_csn, flowsheet_type, shift_start) %>%
    mutate(delta_value = if_else(row_number() == 1, 0, value - lag(value)),
           Delta_value = if_else(row_number() == 1, 0, (value - lag(value))/value)) %>%
    ungroup()

  ## Detect resetting values, defined as a drop by over 80%

  flowsheet_df <- flowsheet_df %>%
    group_by(admission_csn, flowsheet_type) %>%
    mutate(reset = ifelse(value < lag(value, 1)*threshold_reset, T, F),
           reset_to_zero = ifelse(value==0, T, F),
           pre_window_avg = (lag(value, 1) + lag(value, 2) + lag(value, 3)) / 3,
           post_window_avg = (lead(value, 1) + lead(value, 2) + lead(value, 3)) / 3,

           reset_true = case_when(
             reset == FALSE ~ NA,
             post_window_avg >= pre_window_avg * 0.8 ~ FALSE,
             post_window_avg < pre_window_avg * 0.8 ~ TRUE,
             .default = NA
           )) %>%
    group_by(admission_csn, flowsheet_type) %>%
    mutate(poportion_positive = sum(delta_value >= 0, na.rm = TRUE) / max(1, n())) %>%
    group_by(admission_csn, flowsheet_type, shift_start) %>%
    mutate(
      shift_poportion_positive = sum(delta_value >= 0, na.rm = TRUE) / max(1, n() - 1),

      ) %>%
    ungroup()

 # flowsheet_df %>% select(value, flowsheet_type, pre_window_avg:last_col()) %>% filter(flowsheet_type=="volume_given")

  if(verbose){
    cli::cli_progress_done()
    cli::cli_progress_step(
      "Classifying documentation type for flowsheets...",
      msg_done = "Flowsheets classifed"
    )}

  flowsheet_df <- flowsheet_df %>%
    group_by(admission_csn, flowsheet_type) %>%
    mutate(
      doc_type = ifelse(shift_poportion_positive>= threshold_cumulative, "Cumulative", "Incremental")) %>%
    ungroup()

  doc_type_guesses <- flowsheet_df %>%
    group_by(admission_csn, flowsheet_type) %>%
    summarize(flowsheet_doc_type =names(which.max(table(doc_type)))) %>%
    ungroup()

  flowsheet_df <- flowsheet_df %>%
    left_join(doc_type_guesses)

  # Correct the flowsheet values.
  # Where the flowsheet type is Incremental we just calculate the cumulative sum of the each subsequent value.
  # Where the flowsheet type is Cumulative,then we look for a reset signal before adding the previous value to all the subsequent values.

  if(verbose){
    cli::cli_progress_done()
    cli::cli_progress_step(
      "Interpolating data for resets and different documentation...",
      msg_done = "Flowsheets interpolated"
    )}


  flowsheet_df <- flowsheet_df %>%
    group_by(admission_csn, flowsheet_type) %>%
    mutate(
      reset_offset = case_when(
        reset == TRUE ~ lag(value, default = 0),
        TRUE ~ 0
      ),
      running_offset = cumsum(reset_offset),
      cumulative_value = case_when(
        flowsheet_doc_type == "Incremental" ~ cumsum(value),
        flowsheet_doc_type == "Cumulative" ~ value + running_offset,
        TRUE ~ value
      )
    ) %>%
    select(-reset_offset, -running_offset) %>%
    ungroup()


    ## Find any missing rows and interpolate them with the previous value (or if not present then the next future value)

    flowsheet_df <- flowsheet_df %>%
      group_by(admission_csn) %>%
      tidyr::complete(flowsheet_type, recorded_date) %>%
      arrange(recorded_date, .by_group = TRUE) %>%
      group_by(admission_csn, flowsheet_type) %>%
      tidyr::fill(cumulative_value, .direction = "downup") %>%
      ungroup()


    ## Correct the doses_given curve with the "mg per dose". This is an unknown quantity set by the prescription and  may change during the course

    # The volume and mg_given are already corrected at an earlier step


      if(!all(c("simple_generic_name", "mg_per_dose_candidate") %in% names(bolus_candidates))){
        cli::cli_abort("{.arg bolus_candidates} must have the columns {.val simple_generic_name} and {.val mg_per_dose_candidate}.")
      }
      candidate_lookup <- bolus_candidates %>%
        select(simple_generic_name, mg_per_dose_candidate)

      # There are some flowsheet types (eg "doses_given" that can be recorded with the same medication but on different flowsheets.
      #Pick the "most common" flowsheet to source this data. )
      flowsheet_df <- flowsheet_df %>%
        mutate(simple_generic_name = first(simple_generic_name),
               .by = c(admission_csn, recorded_date)) %>%
        mutate(n_id = n(), .by = c(admission_csn, flowsheet_type, flowsheet_row_epic_id, recorded_date, simple_generic_name)) %>%
        slice_max(n_id, by = c(admission_csn, flowsheet_type, recorded_date, simple_generic_name), with_ties = FALSE) %>%
        select(-n_id)

      flowsheet_wide <- flowsheet_df %>%
        select(admission_csn, recorded_date, flowsheet_type, cumulative_value, simple_generic_name) %>%
        distinct()

      flowsheet_wide <- flowsheet_wide%>%
        tidyr::pivot_wider(
          id_cols     = c(admission_csn, recorded_date, simple_generic_name),
          names_from  = flowsheet_type,
          values_from = cumulative_value
        )

      # Fit the bolus size against the mg curve, or the volume curve (already
      # converted to mg) where there is no mg row. With neither, no bolus size
      # is fitted (previously the first candidate was taken silently).
      for(col in c("doses_given", "mg_given", "volume_given")){
        if(!col %in% names(flowsheet_wide)){flowsheet_wide[[col]] <- NA_real_}
      }

      increments <- flowsheet_wide %>%
        arrange(admission_csn, recorded_date) %>%
        group_by(admission_csn, simple_generic_name) %>%
        mutate(
          mg_total       = coalesce(mg_given, volume_given),
          dose_increment = doses_given - lag(doses_given),
          mg_increment   = mg_total - lag(mg_total)
        ) %>%
        ungroup() %>%
        filter(!is.na(dose_increment), dose_increment > 0, !is.na(mg_increment))

      increments <- increments %>%
        inner_join(candidate_lookup, by = "simple_generic_name", relationship = "many-to-many") %>%
        mutate(sq_error = (mg_increment - dose_increment * mg_per_dose_candidate)^2) %>%
        group_by(admission_csn, simple_generic_name, mg_per_dose_candidate) %>%
        summarise(total_sq_error = sum(sq_error), .groups = "drop") %>%
        group_by(admission_csn, simple_generic_name) %>%
        slice_min(total_sq_error, n = 1, with_ties = FALSE) %>%
        ungroup() %>%
        rename(mg_per_dose = mg_per_dose_candidate) %>%
        select(admission_csn, simple_generic_name, mg_per_dose)

      flowsheet_df <- flowsheet_df %>%
      left_join(increments, by = c("admission_csn", "simple_generic_name"))

      no_bolus <- flowsheet_df %>%
        filter(flowsheet_type == "doses_given", !is.na(value), is.na(mg_per_dose)) %>%
        distinct(admission_csn, simple_generic_name)
      if(nrow(no_bolus) > 0){
        cli::cli_alert_warning("No PCA bolus size could be fitted for {.val {nrow(no_bolus)}} admission/drug pair{?s} (drug{?s}: {.val {unique(no_bolus$simple_generic_name)}}), so their dose counts are not used. This happens when there is no mg or volume row to fit against, or the drug has no entry in {.arg bolus_candidates}.")
      }

      # Number of doses x mg per dose = mg.
      flowsheet_df <- flowsheet_df%>%
      mutate(cumulative_value = case_when(
        flowsheet_type == "doses_given" ~ cumulative_value * mg_per_dose,
        .default = cumulative_value
      ))

    # Now we have three sheets, calculate the median trajectory

      if(verbose){
        cli::cli_progress_done()
        cli::cli_progress_step(
          "Producing best estimate of true PCA useage...",
          msg_done = "Estimates produced"
        )}

    result <- flowsheet_df %>%
      group_by(admission_csn, recorded_date, simple_generic_name) %>%
      summarise(
        cumulative_sum = median(cumulative_value, na.rm = TRUE),
        .groups = "drop"
      )

    result <- result %>%
      group_by(admission_csn, simple_generic_name) %>%
      tidyr::complete(recorded_date = seq(min(recorded_date), max(recorded_date), by = "1 hour")) %>%
      arrange(admission_csn, simple_generic_name, recorded_date) %>%
      mutate(
        cumulative_sum = zoo::na.approx(cumulative_sum, na.rm = FALSE),
        binned_value = cumulative_sum - lag(cumulative_sum, default = 0)
      ) %>%
      ungroup()

    result <- bind_rows(mutate(result, delivery = "PCA"), pca_nca_hourly(nca_df))


    if(verbose){
      cli::cli_progress_done()
      cli::cli_progress_step(
        "Appending OME values",
        msg_done = "OME values converted"
      )}


    result <- pca_add_ome(result)


    if(verbose){cli::cli_progress_done()}

    if(diagnostics){
      cli::cli_alert_warning("Returning the list for diagnostics. Use in {.fn pca_diagnostics} only.")
      diagnotic_return <- list(flowsheet_df, result)
      return(diagnotic_return)
    }else{
      cli::cli_alert_success("Returning pca_dataset")
      return(result)
    }
}










# Internal helpers for proccess_pca_data() -----------------------------------

# Default PCA bolus sizes to fit against, all in mg.
pca_bolus_candidates_default <- tibble::tribble(
  ~simple_generic_name,       ~mg_per_dose_candidate,
  "morphine sulfate",         0.5,
  "morphine sulfate",         1,
  "morphine sulfate",         2,
  "fentanyl",                 0.02,
  "fentanyl",                 0.04,
  "oxycodone hydrochloride",  0.5,
  "oxycodone hydrochloride",  1,
  "oxycodone hydrochloride",  1.5,
  "oxycodone hydrochloride",  2
)

# flowsheet_type labels for NCA rows: the new label and two older spellings.
pca_nca_types <- c("amount_given_nca", "doses_given_nca", "dose_given_nca")

# NCA values are the amount given in each charting hour. Convert fentanyl
# mcg -> mg, sum per hour, and take the running total as the cumulative sum.
pca_nca_hourly <- function(nca_df) {
  nca_df %>%
    mutate(value = if_else(simple_generic_name == "fentanyl", value / 1000, value),
           recorded_date = floor_date(recorded_date, "hour")) %>%
    group_by(admission_csn, simple_generic_name, recorded_date) %>%
    summarise(binned_value = sum(value), .groups = "drop") %>%
    arrange(admission_csn, simple_generic_name, recorded_date) %>%
    group_by(admission_csn, simple_generic_name) %>%
    mutate(cumulative_sum = cumsum(binned_value)) %>%
    ungroup() %>%
    mutate(delivery = "NCA")
}

# Append parenteral OME columns.
pca_add_ome <- function(result) {
  result %>%
    left_join(dictionary_equivelence %>%
                filter(route_simple == "Parenteral"),
              join_by(simple_generic_name == opioid_name)) %>%
    mutate(
      cumulative_sum_ome = cumulative_sum * equivelence,
      binned_value_ome = binned_value * equivelence
    )
}
