library(dplyr)
library(dbplyr)

get_baseline_lab <- function(cohort, lab_tbl, lab_name, baseline_weeks = 12L) {
  
  # ── Input validation ─────────────────────────────────────────────────────────
  stopifnot(
    "`lab_name` must be a single non-empty string" =
      is.character(lab_name) && length(lab_name) == 1L &&
      !is.na(lab_name) && nchar(trimws(lab_name)) > 0,
    "`baseline_weeks` must be a single positive non-NA number" =
      is.numeric(baseline_weeks) && length(baseline_weeks) == 1L &&
      !is.na(baseline_weeks) && baseline_weeks > 0
  )
  baseline_weeks <- as.integer(baseline_weeks)
  
  # ── Sanitise lab_name for use as a column-name prefix ────────────────────────
  # "LDL Cholesterol" -> "ldl_cholesterol",  "HbA1c (%)" -> "hba1c"
  lab_prefix <- tolower(gsub("[^[:alnum:]]+", "_", trimws(lab_name)))
  lab_prefix <- gsub("^_+|_+$", "", lab_prefix)
  
  # ── Output column name ────────────────────────────────────────────────────────
  # e.g.  baseline_hba1c
  col_value <- paste0("baseline_", lab_prefix)
  
  # ── Trino SQL expressions ─────────────────────────────────────────────────────
  # Window start: baseline_weeks before cohort entry (negative offset).
  # Window end is cohort_entry_date itself — referenced as a plain column in
  # filter(), no sql() needed.
  sql_win_start <- dplyr::sql(
    paste0("date_add('week', -", baseline_weeks, ", cohort_entry_date)")
  )
  
  # Distance (days) from cohort entry. All in-window measurements are on or
  # before entry so this is always non-negative; abs() is kept for safety.
  # Unlike get_followup_lab, no R-side interpolation is needed — the target IS
  # cohort_entry_date, which is already a column in scope.
  sql_days_diff <- dplyr::sql(
    "abs(date_diff('day', cohort_entry_date, measurement_date))"
  )
  
  # ── Step 1: tag the cohort with the baseline window start ────────────────────
  cohort_windowed <- cohort %>%
    dplyr::mutate(.lab_bl_win_start = !!sql_win_start)
  
  # ── Step 2: join lab table and keep only in-window measurements ───────────────
  lab_in_window <- cohort_windowed %>%
    dplyr::inner_join(lab_tbl, by = "person_id") %>%
    dplyr::filter(
      measurement_date >= .lab_bl_win_start,
      measurement_date <= cohort_entry_date      # plain column ref, no sql()
    ) %>%
    dplyr::mutate(.days_diff = !!sql_days_diff)
  
  # ── Step 3: pick the measurement closest to cohort entry ─────────────────────
  # Primary sort:   .days_diff ASC   → smallest distance first (most recent)
  # Tie-break sort: measurement_date DESC → later same-day value wins
  #
  # Generated SQL:
  #   ROW_NUMBER() OVER (PARTITION BY person_id ORDER BY .days_diff, measurement_date DESC)
  closest_lab <- lab_in_window %>%
    dplyr::group_by(person_id) %>%
    dbplyr::window_order(.days_diff, measurement_date) %>%
    dplyr::mutate(.lab_bl_rn = dplyr::row_number()) %>%
    dplyr::ungroup() %>%
    dplyr::filter(.lab_bl_rn == 1L) %>%
    dplyr::select(person_id, value_as_number) %>%
    dplyr::rename(!!col_value := value_as_number)
  
  # ── Step 4: inner-join onto the original cohort ───────────────────────────────
  # • All original cohort columns are preserved.
  # • Patients with no baseline lab are dropped (inner join).
  # • Temporary helper columns (.lab_bl_win_start, etc.) never reach the output
  #   because we start from the unmodified `cohort`.
  cohort %>%
    dplyr::inner_join(closest_lab, by = "person_id")
}






#' Extract the closest follow-up lab value for every patient in a cohort
#'
#' Identical window-and-closest logic as `get_followup_bmi()`, applied to a
#' single lab result table.  `lab_tbl` should already be filtered to the lab of
#' interest (one concept / one analyte); `lab_name` is used purely to label the
#' output column.
#'
#' For each patient, a *target date* is computed as
#' `cohort_entry_date + endpoint_weeks weeks`.  A lab measurement is
#' **eligible** when it falls inside the symmetric window
#' `[target_date − window_weeks weeks,  target_date + window_weeks weeks]`.
#' Among all eligible measurements the one *closest* to the target is kept
#' (ties broken by the earlier `measurement_date`).  Patients with no eligible
#' measurement are dropped from the output (inner join).
#'
#' The function pushes all computation to the Trino backend via dbplyr; nothing
#' is pulled into R until the caller runs `collect()` / `compute()`.
#'
#' @param cohort          A dbplyr lazy `tbl`.  Required columns:
#'   * `person_id`          – patient identifier
#'   * `cohort_entry_date`  – DATE column in the remote database
#'
#'   Any additional columns are preserved unchanged in the output.
#' @param lab_tbl         A dbplyr lazy `tbl` **pre-filtered to one lab**.
#'   Required columns: `person_id`, `measurement_date` (DATE),
#'   `value_as_number`.
#' @param lab_name        Character string naming the lab analyte
#'   (e.g. `"hba1c"`, `"LDL Cholesterol"`).  Used to build the output column
#'   name; non-alphanumeric characters are replaced with underscores and the
#'   result is lowercased.
#' @param endpoint_weeks  Single integer.  Weeks after `cohort_entry_date` that
#'   defines the target follow-up date.
#' @param window_weeks    Single positive integer.  Half-width of the eligible
#'   measurement window in weeks.
#'
#' @return A dbplyr lazy `tbl` with one row per `person_id` that had an
#'   eligible lab measurement.  All original `cohort` columns are present plus:
#'   * `<lab_name>_ep<N>wk_w<M>wk`
#'
#'   where N = `endpoint_weeks` and M = `window_weeks`,  e.g.
#'   `hba1c_ep52wk_w13wk`.
#'
#' @details
#'   **Trino SQL used** (injected via `dplyr::sql()`):
#'   * `date_add('week', n, date)` – shift a DATE by n weeks
#'   * `date_diff('day', date1, date2)` – integer day difference
#'
#'   All week offsets are pre-calculated in R so that no SQL column alias is
#'   ever referenced within the same SELECT level.
get_followup_lab <- function(cohort, lab_tbl, lab_name,
                             endpoint_weeks, window_weeks) {
  
  # ── Input validation ─────────────────────────────────────────────────────────
  stopifnot(
    "`lab_name` must be a single non-empty string" =
      is.character(lab_name) && length(lab_name) == 1L &&
      !is.na(lab_name) && nchar(trimws(lab_name)) > 0,
    "`endpoint_weeks` must be a single non-NA number" =
      is.numeric(endpoint_weeks) && length(endpoint_weeks) == 1L &&
      !is.na(endpoint_weeks),
    "`window_weeks` must be a single positive non-NA number" =
      is.numeric(window_weeks) && length(window_weeks) == 1L &&
      !is.na(window_weeks) && window_weeks > 0
  )
  endpoint_weeks <- as.integer(endpoint_weeks)
  window_weeks   <- as.integer(window_weeks)
  
  # ── Sanitise lab_name for use as a column-name prefix ────────────────────────
  # "LDL Cholesterol" -> "ldl_cholesterol",  "HbA1c (%)" -> "hba1c"
  lab_prefix <- tolower(gsub("[^[:alnum:]]+", "_", trimws(lab_name)))
  lab_prefix <- gsub("^_+|_+$", "", lab_prefix)   # strip leading/trailing _
  
  # ── Output column name ────────────────────────────────────────────────────────
  # e.g.  hba1c_ep52wk_w13wk
  sfx       <- paste0("_ep", endpoint_weeks, "wk_w", window_weeks, "wk")
  col_value <- paste0(lab_prefix, sfx)
  
  # ── Pre-compute scalar offsets in R ──────────────────────────────────────────
  # Both bounds derived directly from cohort_entry_date so no SQL alias is
  # referenced within the same SELECT level (disallowed in Trino).
  offset_start <- endpoint_weeks - window_weeks   # can be ≤ 0
  offset_end   <- endpoint_weeks + window_weeks
  
  # ── Trino SQL expressions ────────────────────────────────────────────────────
  sql_window_start <- dplyr::sql(
    paste0("date_add('week', ", offset_start, ", cohort_entry_date)")
  )
  sql_window_end <- dplyr::sql(
    paste0("date_add('week', ", offset_end, ", cohort_entry_date)")
  )
  sql_days_diff <- dplyr::sql(paste0(
    "abs(date_diff('day', ",
    "date_add('week', ", endpoint_weeks, ", cohort_entry_date), ",
    "measurement_date))"
  ))
  
  # ── Step 1: tag the cohort with window bounds ─────────────────────────────────
  cohort_windowed <- cohort %>%
    dplyr::mutate(
      .lab_win_start = !!sql_window_start,
      .lab_win_end   = !!sql_window_end
    )
  
  # ── Step 2: join lab table and keep only in-window measurements ───────────────
  lab_in_window <- cohort_windowed %>%
    dplyr::inner_join(lab_tbl, by = "person_id") %>%
    dplyr::filter(
      measurement_date >= .lab_win_start,
      measurement_date <= .lab_win_end
    ) %>%
    dplyr::mutate(.days_diff = !!sql_days_diff)
  
  # ── Step 3: rank by proximity to target; tie-break on earlier date ────────────
  # Generated SQL:
  #   ROW_NUMBER() OVER (PARTITION BY person_id ORDER BY .days_diff, measurement_date)
  closest_lab <- lab_in_window %>%
    dplyr::group_by(person_id) %>%
    dbplyr::window_order(.days_diff, measurement_date) %>%
    dplyr::mutate(.lab_rn = dplyr::row_number()) %>%
    dplyr::ungroup() %>%
    dplyr::filter(.lab_rn == 1L) %>%
    dplyr::select(person_id, value_as_number) %>%
    dplyr::rename(!!col_value := value_as_number)
  
  # ── Step 4: inner-join onto the original cohort ───────────────────────────────
  # • All original cohort columns are preserved.
  # • Patients with no eligible lab value are excluded (inner join).
  # • Temporary helper columns (.lab_win_start, etc.) never reach the output
  #   because we start the join from the unmodified `cohort`.
  cohort %>%
    dplyr::inner_join(closest_lab, by = "person_id")
}




get_followup_bmi <- function(cohort, bmi_tbl, endpoint_weeks, window_weeks) {
  endpoint_weeks <- as.integer(endpoint_weeks)
  window_weeks   <- as.integer(window_weeks)
  sfx         <- paste0("_ep", endpoint_weeks, "wk_w", window_weeks, "wk")
  col_bmi     <- paste0("bmi",            sfx)
  col_bmi_z   <- paste0("bmi_z",          sfx)
  col_bmi_pct <- paste0("bmi_percentile", sfx)
  offset_start <- endpoint_weeks - window_weeks   # can be ≤ 0
  offset_end   <- endpoint_weeks + window_weeks
  
  # ── Trino SQL expressions ────────────────────────────────────────────────────
  sql_window_start <- dplyr::sql(
    paste0("date_add('week', ", offset_start, ", cohort_entry_date)")
  )
  sql_window_end <- dplyr::sql(
    paste0("date_add('week', ", offset_end,   ", cohort_entry_date)")
  )
  sql_days_diff <- dplyr::sql(paste0(
    "abs(date_diff('day', ",
    "date_add('week', ", endpoint_weeks, ", cohort_entry_date), ",
    "bmi_date))"
  ))
  
  cohort_windowed <- cohort %>%
    dplyr::mutate(
      .bmi_win_start = !!sql_window_start,
      .bmi_win_end   = !!sql_window_end
    )
  
  bmi_in_window <- cohort_windowed %>%
    dplyr::inner_join(bmi_tbl, by = "person_id") %>%
    dplyr::filter(
      bmi_date >= .bmi_win_start,
      bmi_date <= .bmi_win_end
    ) %>%
    dplyr::mutate(.days_diff = !!sql_days_diff)
  
  # ── Step 3: rank by closeness; tie-break on earlier bmi_date ─────────
  # window_order() sets ORDER BY inside the OVER(...) clause for row_number().
  # Generated SQL:
  #   ROW_NUMBER() OVER (PARTITION BY person_id ORDER BY .days_diff, bmi_date)
  closest_bmi <- bmi_in_window %>%
    dplyr::group_by(person_id) %>%
    dbplyr::window_order(.days_diff, bmi_date) %>%
    dplyr::mutate(.bmi_rn = dplyr::row_number()) %>%
    dplyr::ungroup() %>%
    dplyr::filter(.bmi_rn == 1L) %>%
    dplyr::select(person_id, bmi, bmi_z, bmi_percentile) %>%
    dplyr::rename(
      !!col_bmi     := bmi,
      !!col_bmi_z   := bmi_z,
      !!col_bmi_pct := bmi_percentile
    )
  
  cohort %>%
    dplyr::inner_join(closest_bmi, by = "person_id")
}

get_diabetes_history_rev<-function(cohort,
                                   hba1c_codeset=load_codeset("hba1c", 'cicc'),
                                   diabetes_codeset=load_codeset('diabetes_codeset_final')
){
  diagnoses_t1d_icd<-cohort %>% 
    inner_join(cdm_tbl('condition_occurrence'), by='person_id') %>% 
    inner_join(diabetes_codeset %>% filter(type=='t1d'), by=c('condition_source_concept_id'='concept_id')) %>%
    filter(condition_start_date<cohort_entry_date) %>%
    distinct(person_id) %>% mutate(t1d_flag=1L) #%>% compute_new()
  diagnoses_t1d_snomed<-cohort %>% 
    inner_join(cdm_tbl('condition_occurrence'), by='person_id') %>% 
    inner_join(diabetes_codeset %>% filter(type=='t1d'), by=c('condition_concept_id'='concept_id')) %>%
    filter(condition_start_date<cohort_entry_date) %>%
    distinct(person_id) %>% mutate(t1d_flag=1L) %>% compute_new()
  diagnoses_t1d<-diagnoses_t1d_icd %>% dplyr::union(diagnoses_t1d_snomed) #%>% compute_new()
  
  diagnoses_t2d_icd<-cohort %>% 
    inner_join(cdm_tbl('condition_occurrence'), by='person_id') %>% 
    inner_join(diabetes_codeset %>% filter(type=='t2d'), by=c('condition_source_concept_id'='concept_id')) %>%
    filter(condition_start_date<cohort_entry_date) %>%
    distinct(person_id) %>% mutate(t2d_flag=1L) #%>% compute_new()
  diagnoses_t2d_snomed<-cohort %>% 
    inner_join(cdm_tbl('condition_occurrence'), by='person_id') %>% 
    inner_join(diabetes_codeset %>% filter(type=='t2d'), by=c('condition_concept_id'='concept_id')) %>%
    filter(condition_start_date<cohort_entry_date) %>%
    distinct(person_id) %>% mutate(t2d_flag=1L) %>% compute_new()
  diagnoses_t2d<-diagnoses_t2d_icd %>% dplyr::union(diagnoses_t2d_snomed) #%>% compute_new()
  
  hba1c<-cohort %>%
    get_hba1c() %>%
    filter(measurement_date<cohort_entry_date) %>%
    group_by(person_id) %>% summarize(max_hba1c=max(value_as_number)) %>%
    ungroup %>%
    mutate(hba1c_flag=case_when(
      max_hba1c>=6.5~'diabetes',
      max_hba1c>=5.7~'prediabetes',
      TRUE~'no diabetes'
    )) #%>% compute_new()
  
  cohort %>%
    left_join(diagnoses_t1d, by='person_id') %>%
    left_join(diagnoses_t2d, by='person_id') %>%
    left_join(hba1c, by='person_id') %>%
    mutate(t1d_flag=case_when(is.na(t1d_flag)~0, TRUE~t1d_flag)) %>% 
    mutate(t2d_flag=case_when(is.na(t2d_flag)~0, TRUE~t2d_flag)) %>% 
    mutate(hba1c_flag=case_when(is.na(hba1c_flag)~'no diabetes', TRUE~hba1c_flag)) %>% 
    #compute_new() %>%
    return()
}


get_prediabetes_history_rev<-function(cohort,
                                      hba1c_codeset=load_codeset("hba1c", 'cicc'),
                                      prediabetes_codeset=load_codeset('dx_prediabetes')
){
  diagnoses_prediabetes_icd<-cohort %>% 
    inner_join(cdm_tbl('condition_occurrence'), by='person_id') %>% 
    inner_join(prediabetes_codeset, by=c('condition_source_concept_id'='concept_id')) %>%
    filter(condition_start_date<cohort_entry_date) %>%
    distinct(person_id) %>% mutate(prediabetes_flag=1L) %>% compute_new()
  diagnoses_prediabetes_snomed<-cohort %>% 
    inner_join(cdm_tbl('condition_occurrence'), by='person_id') %>% 
    inner_join(prediabetes_codeset, by=c('condition_concept_id'='concept_id')) %>%
    filter(condition_start_date<cohort_entry_date) %>%
    distinct(person_id) %>% mutate(prediabetes_flag=1L) %>% compute_new()
  diagnoses_prediabetes<-diagnoses_prediabetes_icd %>% dplyr::union(diagnoses_prediabetes_snomed) %>% compute_new()
  hba1c<-cohort %>%
    get_hba1c() %>%
    filter(value_as_number<6.5) %>% 
    filter(measurement_date<cohort_entry_date) %>%
    group_by(person_id) %>% summarize(max_hba1c=max(value_as_number)) %>%
    ungroup %>%
    mutate(hba1c_flag=case_when(
      max_hba1c>=6.5~'diabetes',
      max_hba1c>=5.7~'prediabetes',
      TRUE~'no diabetes'
    )) %>% filter(hba1c_flag=='prediabetes') %>% 
    mutate(prediabetes_flag_temp=1L) %>% dplyr::select(person_id, prediabetes_flag_temp) %>% compute_new()
  
  cohort %>%
    left_join(diagnoses_prediabetes, by='person_id') %>%
    mutate(prediabetes_flag=case_when(is.na(prediabetes_flag)~0, TRUE~prediabetes_flag)) %>% 
    left_join(hba1c, by='person_id') %>%
    mutate(prediabetes_flag_temp=case_when(is.na(prediabetes_flag_temp)~0, TRUE~prediabetes_flag_temp)) %>% 
    mutate(prediabetes_flag=pmax(prediabetes_flag_temp, prediabetes_flag)) %>%
    select(-prediabetes_flag_temp) %>% 
    compute_new() %>%
    return()
  
  
}

get_hba1c<-function(cohort, hba1c_codeset=load_codeset("hba1c", 'cicc') %>% select(concept_id))
{
  cohort %>%
    inner_join(cdm_tbl("measurement_labs") %>% 
                 select("measurement_id", "person_id", "measurement_concept_id", 
                        "measurement_concept_name", "visit_occurrence_id", "unit_concept_name", 
                        "unit_source_value", "measurement_date", "measurement_datetime", 
                        "value_as_number", "value_source_value"),
               by='person_id')%>%
    inner_join(hba1c_codeset, by=c("measurement_concept_id"="concept_id")) %>%
    filter(unit_concept_name %in% c("percent", "percent total") | (unit_source_value %like% 'hgb')) %>% 
    mutate(value_as_number=case_when(
      is.na(value_as_number) & value_source_value %in% c(">14.0", "> 14.0", ">14.00", "> 14", "GREATER THAN 14", ">14", ">15.5", "GREATER THAN 14.0")~14.0,
      TRUE~value_as_number)) %>%
    filter(!is.na(value_as_number)) %>%
    compute_new()
}









make_dx_history_flag<-function(cohort, codeset, flag_colname, days_before=1095L,
                               condition_occurrence=cdm_tbl('condition_occurrence')){
  cohort_icd<-cohort %>%
    inner_join(condition_occurrence, by='person_id') %>%
    inner_join(codeset, by=c('condition_source_concept_id'='concept_id')) %>%
    filter(condition_start_date<=cohort_entry_date, condition_start_date>date_add('day', -!!days_before, cohort_entry_date)) %>%
    compute_new()
  
  cohort_snomed<-cohort %>%
    inner_join(condition_occurrence, by='person_id') %>%
    inner_join(codeset, by=c('condition_concept_id'='concept_id')) %>%
    filter(condition_start_date<=cohort_entry_date, condition_start_date>date_add('day', -!!days_before, cohort_entry_date)) %>%
    compute_new()
  
  with_cond<-cohort_icd %>%
    dplyr::union(cohort_snomed) %>%
    mutate(!!flag_colname:=1) %>%
    distinct(person_id, !!sym(flag_colname)) %>% 
    compute_new()
  
  cohort %>% 
    left_join(with_cond, by='person_id') %>%
    mutate(!!flag_colname:=case_when(
      is.na(!!sym(flag_colname))~0L,
      TRUE~1L
    )) %>%
    compute_new() %>%
    return()
}



make_drug_history_flag<-function(cohort, codeset, flag_colname, days_before=365L,
                                 drug_exposure=cdm_tbl('drug_exposure')){
  cohort_drugs<-cohort %>%
    inner_join(drug_exposure, by='person_id') %>%
    inner_join(codeset, by=c('drug_concept_id'='concept_id')) %>%
    filter(drug_exposure_start_date<=cohort_entry_date, drug_exposure_start_date>date_add('day', -!!days_before, cohort_entry_date)) %>%
    compute_new()
  
  with_drug<-cohort_drugs %>%
    mutate(!!flag_colname:=1) %>%
    distinct(person_id, !!sym(flag_colname)) %>% 
    compute_new()
  
  cohort %>% 
    left_join(with_drug, by='person_id') %>%
    mutate(!!flag_colname:=case_when(
      is.na(!!sym(flag_colname))~0L,
      TRUE~1L
    )) %>%
    compute_new() %>%
    return()
}


classify_diabetes <- function(cohort, metformin_codeset = load_codeset('metformin', col_types = 'cicc')) {
  
  cohort_metformin_flag_ever <- cohort %>%
    inner_join(cdm_tbl('drug_exposure'), by = c('person_id')) %>%
    filter(drug_exposure_start_date<=cohort_entry_date) %>% 
    inner_join(metformin_codeset, by = c('drug_concept_id' = 'concept_id')) %>%
    distinct(person_id) %>%
    mutate(metformin_flag = 1L)
  
  cohort %>% 
    left_join(cohort_metformin_flag_ever, by = 'person_id') %>%
    mutate(metformin_flag = case_when(is.na(metformin_flag) ~ 0L, TRUE ~ metformin_flag)) %>%
    mutate(
      t1d_flag = as.integer(t1d_flag),
      t2d_flag = as.integer(t2d_flag),
      max_hba1c = as.numeric(max_hba1c),
      t1d_dx_date_count = as.integer(t1d_dx_date_count),
      t2d_dx_date_count = as.integer(t2d_dx_date_count)
    ) %>%
    mutate(t1d_dx_date_count = case_when(is.na(t1d_dx_date_count) ~ 0L, TRUE ~ t1d_dx_date_count)) %>%
    mutate(t2d_dx_date_count = case_when(is.na(t2d_dx_date_count) ~ 0L, TRUE ~ t2d_dx_date_count)) %>%
    mutate(both_diabetes_dx_flag = case_when(
      t1d_dx_date_count > 0L & t2d_dx_date_count > 0L ~ 1L,
      TRUE ~ 0L
    )) %>%
    mutate(diabetes_unsure_flag = case_when(
      both_diabetes_dx_flag == 1L &
        t1d_dx_date_count == t2d_dx_date_count &
        metformin_flag == 0L ~ 1L,
      TRUE ~ 0L
    )) %>%
    
    ## Revised T1D classification
    mutate(t1d_flag = case_when(
      ## Both T1D and T2D codes: metformin or more T2D dates resolves to T2D
      both_diabetes_dx_flag == 1L &
        (metformin_flag == 1L | t2d_dx_date_count > t1d_dx_date_count) ~ 0L,
      
      ## Both T1D and T2D codes: more T1D dates resolves to T1D
      both_diabetes_dx_flag == 1L &
        t1d_dx_date_count > t2d_dx_date_count &
        metformin_flag == 0L ~ 1L,
      
      ## Both T1D and T2D codes: equal counts, no metformin, unsure
      both_diabetes_dx_flag == 1L &
        diabetes_unsure_flag == 1L ~ 1L,
      
      ## Original logic for everyone else
      metformin_flag == 1L  ~ 0L,
      
      hba1c_flag == 'diabetes' &
        t2d_flag == 0L &
        metformin_flag == 0L  ~ 1L,
      
      TRUE ~ t1d_flag
    )) %>%
    
    ## Revised T2D classification
    mutate(t2d_flag = case_when(
      ## Both T1D and T2D codes: metformin or more T2D dates resolves to T2D
      both_diabetes_dx_flag == 1L &
        (metformin_flag == 1L | t2d_dx_date_count > t1d_dx_date_count) ~ 1L,
      
      ## Both T1D and T2D codes: more T1D dates resolves to T1D
      both_diabetes_dx_flag == 1L &
        t1d_dx_date_count > t2d_dx_date_count &
        metformin_flag == 0L ~ 0L,
      
      ## Both T1D and T2D codes: equal counts, no metformin, unsure
      both_diabetes_dx_flag == 1L &
        diabetes_unsure_flag == 1L ~ 0L,
      
      ## Original logic for everyone else
      t1d_flag == 1L ~ 0L,
      
      t1d_flag == 0L &
        hba1c_flag == 'diabetes' &
        (metformin_flag == 1L) ~ 1L,
      
      TRUE ~ t2d_flag
    )) %>%
    select(-both_diabetes_dx_flag)
}


get_hba1c<-function(cohort, hba1c_codeset=load_codeset("hba1c", 'cicc') %>% select(concept_id))
{
  cohort %>%
    inner_join(cdm_tbl("measurement_labs") %>% 
                 select("measurement_id", "person_id", "measurement_concept_id", 
                        "measurement_concept_name", "visit_occurrence_id", "unit_concept_name", 
                        "unit_source_value", "measurement_date", "measurement_datetime", 
                        "value_as_number", "value_source_value"),
               by='person_id')%>%
    inner_join(hba1c_codeset, by=c("measurement_concept_id"="concept_id")) %>%
    filter(unit_concept_name %in% c("percent", "percent total") | (unit_source_value %like% 'hgb')) %>% 
    mutate(value_as_number=case_when(
      is.na(value_as_number) & value_source_value %in% c(">14.0", "> 14.0", ">14.00", "> 14", "GREATER THAN 14", ">14", ">15.5", "GREATER THAN 14.0")~14.0,
      TRUE~value_as_number)) %>%
    filter(!is.na(value_as_number)) %>%
    compute_new()
}
get_prediabetes_history_rev<-function(cohort,
                                      hba1c_codeset=load_codeset("hba1c", 'cicc'),
                                      prediabetes_codeset=load_codeset('dx_prediabetes')
){
  diagnoses_prediabetes_icd<-cohort %>% 
    inner_join(cdm_tbl('condition_occurrence'), by='person_id') %>% 
    inner_join(prediabetes_codeset, by=c('condition_source_concept_id'='concept_id')) %>%
    filter(condition_start_date<=cohort_entry_date) %>%
    distinct(person_id) %>% mutate(prediabetes_flag=1L) %>% compute_new()
  diagnoses_prediabetes_snomed<-cohort %>% 
    inner_join(cdm_tbl('condition_occurrence'), by='person_id') %>% 
    inner_join(prediabetes_codeset, by=c('condition_concept_id'='concept_id')) %>%
    filter(condition_start_date<=cohort_entry_date) %>%
    distinct(person_id) %>% mutate(prediabetes_flag=1L) %>% compute_new()
  diagnoses_prediabetes<-diagnoses_prediabetes_icd %>% dplyr::union(diagnoses_prediabetes_snomed) %>% compute_new()
  hba1c<-cohort %>%
    get_hba1c() %>%
    filter(value_as_number<6.5) %>% 
    filter(measurement_date<=cohort_entry_date) %>%
    group_by(person_id) %>% summarize(max_hba1c=max(value_as_number)) %>%
    ungroup %>%
    mutate(hba1c_flag=case_when(
      max_hba1c>=6.5~'diabetes',
      max_hba1c>=5.7~'prediabetes',
      TRUE~'no diabetes'
    )) %>% filter(hba1c_flag=='prediabetes') %>% 
    mutate(prediabetes_flag_temp=1L) %>% dplyr::select(person_id, prediabetes_flag_temp) %>% compute_new()
  
  cohort %>%
    left_join(diagnoses_prediabetes, by='person_id') %>%
    mutate(prediabetes_flag=case_when(is.na(prediabetes_flag)~0, TRUE~prediabetes_flag)) %>% 
    left_join(hba1c, by='person_id') %>%
    mutate(prediabetes_flag_temp=case_when(is.na(prediabetes_flag_temp)~0, TRUE~prediabetes_flag_temp)) %>% 
    mutate(prediabetes_flag=pmax(prediabetes_flag_temp, prediabetes_flag)) %>%
    select(-prediabetes_flag_temp) %>% 
    compute_new() %>%
    return()
  
  
}

get_diabetes_history_rev <- function(cohort,
                                     hba1c_codeset = load_codeset("hba1c", 'cicc'),
                                     diabetes_codeset = load_codeset('diabetes_codeset_final')
) {
  
  ## T1D diagnosis dates
  diagnoses_t1d_icd_dates <- cohort %>% 
    inner_join(cdm_tbl('condition_occurrence'), by = 'person_id') %>% 
    inner_join(
      diabetes_codeset %>% filter(type == 't1d'),
      by = c('condition_source_concept_id' = 'concept_id')
    ) %>%
    filter(condition_start_date <= cohort_entry_date) %>%
    distinct(person_id, condition_start_date)
  
  diagnoses_t1d_snomed_dates <- cohort %>% 
    inner_join(cdm_tbl('condition_occurrence'), by = 'person_id') %>% 
    inner_join(
      diabetes_codeset %>% filter(type == 't1d'),
      by = c('condition_concept_id' = 'concept_id')
    ) %>%
    filter(condition_start_date <= cohort_entry_date) %>%
    distinct(person_id, condition_start_date) %>%
    compute_new()
  
  diagnoses_t1d_dates <- diagnoses_t1d_icd_dates %>%
    dplyr::union(diagnoses_t1d_snomed_dates)
  
  diagnoses_t1d <- diagnoses_t1d_dates %>%
    distinct(person_id) %>%
    mutate(t1d_flag = 1L)
  
  diagnoses_t1d_counts <- diagnoses_t1d_dates %>%
    group_by(person_id) %>%
    summarize(t1d_dx_date_count = n()) %>%
    ungroup()
  
  
  ## T2D diagnosis dates
  diagnoses_t2d_icd_dates <- cohort %>% 
    inner_join(cdm_tbl('condition_occurrence'), by = 'person_id') %>% 
    inner_join(
      diabetes_codeset %>% filter(type == 't2d'),
      by = c('condition_source_concept_id' = 'concept_id')
    ) %>%
    filter(condition_start_date <= cohort_entry_date) %>%
    distinct(person_id, condition_start_date)
  
  diagnoses_t2d_snomed_dates <- cohort %>% 
    inner_join(cdm_tbl('condition_occurrence'), by = 'person_id') %>% 
    inner_join(
      diabetes_codeset %>% filter(type == 't2d'),
      by = c('condition_concept_id' = 'concept_id')
    ) %>%
    filter(condition_start_date <= cohort_entry_date) %>%
    distinct(person_id, condition_start_date) %>%
    compute_new()
  
  diagnoses_t2d_dates <- diagnoses_t2d_icd_dates %>%
    dplyr::union(diagnoses_t2d_snomed_dates)
  
  diagnoses_t2d <- diagnoses_t2d_dates %>%
    distinct(person_id) %>%
    mutate(t2d_flag = 1L)
  
  diagnoses_t2d_counts <- diagnoses_t2d_dates %>%
    group_by(person_id) %>%
    summarize(t2d_dx_date_count = n()) %>%
    ungroup()
  
  
  ## HbA1c history
  hba1c <- cohort %>%
    get_hba1c() %>%
    filter(measurement_date <= cohort_entry_date) %>%
    group_by(person_id) %>%
    summarize(max_hba1c = max(value_as_number)) %>%
    ungroup() %>%
    mutate(hba1c_flag = case_when(
      max_hba1c >= 6.5 ~ 'diabetes',
      max_hba1c >= 5.7 ~ 'prediabetes',
      TRUE ~ 'no diabetes'
    ))
  
  
  cohort %>%
    left_join(diagnoses_t1d, by = 'person_id') %>%
    left_join(diagnoses_t2d, by = 'person_id') %>%
    left_join(diagnoses_t1d_counts, by = 'person_id') %>%
    left_join(diagnoses_t2d_counts, by = 'person_id') %>%
    left_join(hba1c, by = 'person_id') %>%
    mutate(t1d_flag = case_when(is.na(t1d_flag) ~ 0L, TRUE ~ t1d_flag)) %>% 
    mutate(t2d_flag = case_when(is.na(t2d_flag) ~ 0L, TRUE ~ t2d_flag)) %>%
    mutate(t1d_dx_date_count = case_when(is.na(t1d_dx_date_count) ~ 0L, TRUE ~ t1d_dx_date_count)) %>%
    mutate(t2d_dx_date_count = case_when(is.na(t2d_dx_date_count) ~ 0L, TRUE ~ t2d_dx_date_count)) %>%
    mutate(hba1c_flag = case_when(is.na(hba1c_flag) ~ 'no diabetes', TRUE ~ hba1c_flag)) %>% 
    return()
}




make_proc_history_flag<-function(cohort, codeset, flag_colname, days_before=365L,
                                 procedure_occurrence=cdm_tbl('procedure_occurrence')){
  cohort_source_concept<-cohort %>%
    inner_join(procedure_occurrence, by='person_id') %>%
    inner_join(codeset, by=c('procedure_source_concept_id'='concept_id')) %>%
    filter(procedure_date<=cohort_entry_date, procedure_date>date_add('day', -!!days_before, cohort_entry_date)) %>%
    compute_new()
  
  cohort_concept<-cohort %>%
    inner_join(procedure_occurrence, by='person_id') %>%
    inner_join(codeset, by=c('procedure_concept_id'='concept_id')) %>%
    filter(procedure_date<=cohort_entry_date, procedure_date>date_add('day', -!!days_before, cohort_entry_date)) %>%
    compute_new()
  
  with_proc<-cohort_source_concept %>%
    dplyr::union(cohort_concept) %>%
    mutate(!!flag_colname:=1) %>%
    distinct(person_id, !!sym(flag_colname)) %>% 
    compute_new()
  
  cohort %>% 
    left_join(with_proc, by='person_id') %>%
    mutate(!!flag_colname:=case_when(
      is.na(!!sym(flag_colname))~0L,
      TRUE~1L
    )) %>%
    compute_new() %>%
    return()
}



make_dx_history_flag<-function(cohort, codeset, flag_colname, days_before=1095L,
                               condition_occurrence=cdm_tbl('condition_occurrence')){
  cohort_icd<-cohort %>%
    inner_join(condition_occurrence, by='person_id') %>%
    inner_join(codeset, by=c('condition_source_concept_id'='concept_id')) %>%
    filter(condition_start_date<=cohort_entry_date, condition_start_date>date_add('day', -!!days_before, cohort_entry_date)) %>%
    compute_new()
  
  cohort_snomed<-cohort %>%
    inner_join(condition_occurrence, by='person_id') %>%
    inner_join(codeset, by=c('condition_concept_id'='concept_id')) %>%
    filter(condition_start_date<=cohort_entry_date, condition_start_date>date_add('day', -!!days_before, cohort_entry_date)) %>%
    compute_new()
  
  with_cond<-cohort_icd %>%
    dplyr::union(cohort_snomed) %>%
    mutate(!!flag_colname:=1) %>%
    distinct(person_id, !!sym(flag_colname)) %>% 
    compute_new()
  
  cohort %>% 
    left_join(with_cond, by='person_id') %>%
    mutate(!!flag_colname:=case_when(
      is.na(!!sym(flag_colname))~0L,
      TRUE~1L
    )) %>%
    compute_new() %>%
    return()
}


# Fix union issue
patch_rpresto_union <- function() {
  ns <- asNamespace("RPresto")
  
  normalize_tables <- function(x) {
    if (is.null(x)) {
      return(character())
    }
    
    if (is.character(x)) {
      return(unname(x))
    }
    
    if (is.list(x)) {
      return(unlist(lapply(x, normalize_tables), use.names = FALSE))
    }
    
    as.character(x)
  }
  
  patched_lazy_union <- function(query) {
    tables_from_x <- normalize_tables(
      RPresto:::get_tables_from_sql(query$x)
    )
    
    tables_from_y <- query$unions$table |>
      lapply(function(tbl) {
        normalize_tables(RPresto:::get_tables_from_sql(tbl$lazy_query))
      }) |>
      unlist(use.names = FALSE)
    
    unique(c(tables_from_x, tables_from_y))
  }
  
  if (exists("get_tables_from_sql.lazy_union_query", envir = ns, inherits = FALSE)) {
    unlockBinding("get_tables_from_sql.lazy_union_query", ns)
    assign("get_tables_from_sql.lazy_union_query", patched_lazy_union, envir = ns)
    lockBinding("get_tables_from_sql.lazy_union_query", ns)
  } else {
    assign("get_tables_from_sql.lazy_union_query", patched_lazy_union, envir = ns)
  }
  
  registerS3method(
    "get_tables_from_sql",
    "lazy_union_query",
    patched_lazy_union,
    envir = ns
  )
  
  invisible(TRUE)
}

patch_rpresto_union()