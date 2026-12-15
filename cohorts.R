library(dplyr)
library(dbplyr)


join_cohort_demo<-function(cohort_tbl){
  cohort_demo<- cohort_tbl %>%
    inner_join(cdm_tbl("person") %>% dplyr::select(person_id, birth_date,
                                                   gender_concept_id, race_concept_id,
                                                   ethnicity_concept_id), by="person_id") %>%
    mutate(entry_age=date_diff('year', birth_date, cohort_entry_date)) %>% 
    mutate(sex_cat = case_when(gender_concept_id == 8507L ~ 'Male',
                               gender_concept_id == 8532L ~ 'Female',
                               TRUE ~ 'Other/unknown'),
           eth_cat = case_when(ethnicity_concept_id == 38003563L ~ 'Hispanic',
                               race_concept_id == 8516L ~ 'Black/AA',
                               race_concept_id %in% c(8515L, 8557L) ~
                                 'Asian/PI',
                               #                               race_concept_id == 8657L ~ 'Native American',
                               race_concept_id == 8527L ~ 'White',
                               race_concept_id == 44814659L ~ 'Multiple',
                               TRUE ~ 'Other/Unknown')) %>%
    dplyr::select(-gender_concept_id, -race_concept_id, -ethnicity_concept_id) 
}


get_insurance<-function(cohort){
  visit_payer_occurrence<-cdm_tbl("visit_occurrence") %>% inner_join(cdm_tbl("visit_payer"), by="visit_occurrence_id") %>%
    select(person_id, visit_start_date, plan_class)
  
  cohort_insurance_temp<-cohort %>% 
    left_join(visit_payer_occurrence, by=c("person_id", "cohort_entry_date"="visit_start_date")) %>%
    mutate(plan_class_index=case_when(
      plan_class %in% c("Other public", "Medicaid/sCHIP", "Medicare")~2,
      plan_class %in% c("Private/Commercial")~1,
      plan_class %in% c("Self-pay", "Other/Unknown")~0,
      TRUE~0
    )) %>%
    group_by(person_id) %>%
    slice_max(plan_class_index, with_ties=FALSE) %>%
    ungroup %>% 
    mutate(insurance_class=case_when(
      plan_class_index==2~"public",
      plan_class_index==1~"private",
      plan_class_index==0~"other/unknown"
    )) %>%
    select(-plan_class, -plan_class_index) 
  
}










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




get_util<-function(cohort, 
                   visit_occurrence=cdm_tbl('visit_occurrence'), 
                   months_prior=12L){
  cohort_visit_counts_temp<-cohort %>%
    inner_join(visit_occurrence, by='person_id') %>%
    filter(visit_start_date<cohort_entry_date, visit_start_date>date_add('month', -!!months_prior, cohort_entry_date)) %>% 
    compute_new() %>% 
    mutate(
      visit_loc =case_when(
        visit_concept_id %in% c(9201L,2000000088L,2000000048L) ~ 'ip',
        visit_concept_id %in% c(9202L,581399L) ~ 'op',
        visit_concept_id %in% c(9203L) ~ 'ed'
      )
    )%>%
    filter(!is.na(visit_loc)) %>% 
    group_by(person_id, visit_loc) %>%
    summarize(n_visits=n_distinct(visit_start_date)) %>%
    ungroup %>%
    pivot_wider(id_cols=person_id, names_from=visit_loc, values_from=n_visits, values_fill=0) #%>%
  #compute_new()
  
  cohort_visit_counts <- cohort %>% 
    left_join(cohort_visit_counts_temp, by='person_id') %>%
    mutate(
      ed_count=case_when(is.na(ed)~0, TRUE~ed),
      op_count=case_when(is.na(op)~0, TRUE~op),
      ip_count=case_when(is.na(ip)~0, TRUE~ip)) #%>%
  #compute_new()
  
  cohort_visit_quantiles<-cohort_visit_counts %>%
    mutate(
      op_util=case_when(
        op_count<=2~"<=2",
        op_count<=5~"3-5",
        TRUE~"6+"),
      ip_util=case_when(
        ip_count==0~"0",
        #ip_count==1~"1",
        TRUE~"1+"),
      ed_util=case_when(
        ed_count==0~"0",
        #ed_count==1~"1",
        TRUE~"1+")
    ) %>%
    dplyr::select(-ip, -op, -ed)# %>%
  #compute_new()
  
  return(cohort_visit_quantiles)
}

get_specialty_util<-function(cohort, 
                             visit_occurrence=cdm_tbl('visit_occurrence'), 
                             provider=cdm_tbl('provider'),
                             specialty_cats=load_codeset('specialty_cats_categorized'),
                             days_before=365L){
  cohort_visit_counts_temp<-cohort %>%
    inner_join(visit_occurrence , by='person_id') %>%
    filter(visit_start_date<cohort_entry_date, visit_start_date>date_add('day', -!!days_before, cohort_entry_date)) %>% 
    inner_join(provider %>% select(provider_id, specialty_concept_id), by='provider_id') %>%
    inner_join(specialty_cats, by='specialty_concept_id') %>%
    filter(!is.na(specialty_cat), specialty_cat!="other") %>% 
    group_by(person_id, specialty_cat) %>%
    summarize(n_visits=n_distinct(visit_start_date)) %>%
    ungroup %>%
    pivot_wider(id_cols=person_id, names_from=specialty_cat, values_from=n_visits, values_fill=0) #%>%
  #compute_new()
  
  cohort_visit_counts <- cohort %>% 
    left_join(cohort_visit_counts_temp, by='person_id') %>%
    mutate(
      endocrinology_count=case_when(is.na(endocrinology)~0, TRUE~endocrinology),
      GI_count=case_when(is.na(GI)~0, TRUE~GI),
      nutrition_count=case_when(is.na(nutrition)~0, TRUE~nutrition)) #%>%
  #compute_new()
  
  cohort_visit_quantiles<-cohort_visit_counts %>%
    mutate(
      endocrinology_util=case_when(
        endocrinology_count==0~"0",
        TRUE~"1+"),
      gi_util=case_when(
        GI_count==0~"0",
        TRUE~"1+"),
      nutrition_util=case_when(
        nutrition_count==0~"0",
        TRUE~"1+")
    ) %>%
    dplyr::select(-endocrinology, -GI, -nutrition)# %>%
  #compute_new()
  
  return(cohort_visit_quantiles)
}




get_specialty_util_post<-function(cohort, 
                             visit_occurrence=cdm_tbl('visit_occurrence'), 
                             provider=cdm_tbl('provider'),
                             specialty_cats=load_codeset('specialty_cats_categorized'),
                             days_after=365L){
  cohort_visit_counts_temp<-cohort %>%
    inner_join(visit_occurrence , by='person_id') %>%
    filter(visit_start_date>cohort_entry_date, visit_start_date<date_add('day', !!days_after, cohort_entry_date)) %>% 
    inner_join(provider %>% select(provider_id, specialty_concept_id), by='provider_id') %>%
    inner_join(specialty_cats, by='specialty_concept_id') %>%
    filter(!is.na(specialty_cat), specialty_cat!="other") %>% 
    group_by(person_id, specialty_cat) %>%
    summarize(n_visits=n_distinct(visit_start_date)) %>%
    ungroup %>%
    pivot_wider(id_cols=person_id, names_from=specialty_cat, values_from=n_visits, values_fill=0L) 
  
  cohort_visit_counts <- cohort %>% 
    left_join(cohort_visit_counts_temp, by='person_id') %>%
    mutate(
      endocrinology_count_post=case_when(is.na(endocrinology)~0, TRUE~endocrinology),
      GI_count_post=case_when(is.na(GI)~0, TRUE~GI),
      nutrition_count_post=case_when(is.na(nutrition)~0, TRUE~nutrition)) #%>%
  #compute_new()
  
  cohort_visit_quantiles<-cohort_visit_counts %>%
    mutate(
      endocrinology_util_post=case_when(
        endocrinology_count_post==0~"0",
        TRUE~"1+"),
      gi_util_post=case_when(
        GI_count_post==0~"0",
        TRUE~"1+"),
      nutrition_util_post=case_when(
        nutrition_count_post==0~"0",
        TRUE~"1+")
    ) %>%
    dplyr::select(-endocrinology, -GI, -nutrition)# %>%
  #compute_new()
  
  return(cohort_visit_quantiles)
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








### various phenotypes

#' Get records associated with malignant diagnoses & drug exposures
#'
#' @param cohort Cohort of patients for which malignancy cohort should be define
#' @param dx_cancer concept set with cancer diagnosese
#' @param rx_cancer_therapy concept set with cancer therapy drugs
#' @param min_date the minimum date after which records should be identified
#' @param max_date the maximum date before which records should be identified
#' @param endpoint_tbl table with patient-specific endpoints (i.e. USRDS kidney transplant)
#'
#' @returns a table with patients who have evidence of either a cancer diagnosis or a cancer
#' therapy drug, with the IDs and dates associated with these events
#' 
get_cancer_records <- function(cohort,
                               dx_cancer,
                               rx_cancer_therapy,
                               min_date = '2009-01-01',
                               max_date = '2020-12-31',
                               endpoint_tbl) {
  
  cohort_w_endpoints <- cohort %>%
    left_join(select(endpoint_tbl, patid, endpoint_date), by = "patid")
  
  rx_cancer <- get_drug_exposures(cohort = cohort,
                                  drug_codeset = rx_cancer_therapy) %>%
    select(patid, encounterid, record_id = drug_record_id, date = drug_date, table) %>%
    filter(date >= min_date & date <= max_date) %>%
    compute_new()
  
  dx_cond_cancer <- get_dx_conds(cohort = cohort,
                                 dx_codeset = dx_cancer) %>%
    select(patid, encounterid, record_id, date = dx_cond_date, table) %>%
    filter(date >= min_date & date <= max_date) %>%
    compute_new()
  
  rx_cancer %>% dplyr::union(dx_cond_cancer) %>%
    inner_join(select(cohort_w_endpoints, patid, endpoint_date), by = "patid") %>%
    mutate(date_after_endpoint = if_else(!is.na(endpoint_date) &
                                           date > endpoint_date,
                                         TRUE, FALSE)) %>%
    filter(date_after_endpoint == FALSE) %>% 
    return()
  
}

# Malignancy cohort definition (revised)
# Patients can enter the cohort via 3 pathways:
# (A) >=2 cancer diagnoses separated by >=90 days, OR
# (B) (>=2 chemotherapy exposures separated by >=90 days AND
#      >=1 cancer diagnosis associated with a chemotherapy exposure), OR
# (C) (>=1 diagnoses and >=1 chemotherapy exposure separated by >=90 days AND
#      >=1 cancer diagnosis associated with a chemotherapy exposure)
# In the function, pathways are applied hierarchically
# If meets criteria for (A) --> classified as (A)
# If does not meet criteria for (A) and meets criteria for (B) --> classified as (B)
# If does not meet criteria for (A) and (B) and meets criteria for (C) --> classified as (C)
#'
#' @param cohort Cohort of patients for which malignancy cohort should be defined
#' @param cancer_records Precomputed records for cancer diagnoses or chemotherapy exposures
#'
#' @return Cohort of patients meeting criteria, with some metadata about number of qualifying records
#' and pathway into cohort
#' 
apply_cancer_phenotype <- function(cohort,
                                   cancer_records){
  
  # Diagnosis records
  cancer_records_dx <- cancer_records %>%
    inner_join(select(cohort, patid), by = "patid") %>% 
    filter(table %in% c("diagnosis", "condition")) %>% 
    compute_new()
  
  # Chemotherapy records
  cancer_records_rx <- cancer_records %>%
    inner_join(select(cohort, patid), by = "patid") %>% 
    filter(table %in% c("med_admin", "prescribing", "dispensing"))  %>% 
    compute_new()
  
  # (A) >=2 cancer diagnoses separated by >=90 days
  dx2 <- cancer_records_dx %>% 
    group_by(patid) %>% 
    summarize(min_date = min(date, na.rm = TRUE),
              max_date = max(date, na.rm = TRUE),
              days_sep = max(date, na.rm = TRUE) - min(date, na.rm = TRUE),
              n_dates = n_distinct(date)) %>% 
    ungroup() %>% 
    filter(days_sep >= 90) %>% 
    mutate(pathway = "2dx") %>% 
    compute_new()
  
  # Identify diagnoses associated with a chemotherapy exposure (using either same date or encounterid)
  dx_rx_encounterid <- cancer_records_dx %>%
    inner_join(
      cancer_records_rx,
      by = c("patid", "encounterid"), # join on encounterid
      suffix = c("_dx", "_rx")
    ) %>%
    filter(!is.na(encounterid)) %>% # remove missing encounterids (spurious)
    mutate(encounterid_dx = encounterid,
           encounterid_rx = encounterid)
  dx_rx_date <- cancer_records_dx %>%
    inner_join(cancer_records_rx,
               by = c("patid", "date"), # join on date
               suffix = c("_dx", "_rx")) %>%
    filter(!is.na(date)) %>% # remove missing dates (spurious)
    mutate(date_dx = date,
           date_rx = date)
  dx_rx_associated <- dx_rx_encounterid %>% 
    union(dx_rx_date) %>% 
    compute_new()
  
  # (B) (>=2 chemotherapy exposures separated by >=90 days AND
  #      >=1 cancer diagnosis associated with a chemotherapy exposure)
  rx2 <- cancer_records_rx %>%
    anti_join(dx2, by = "patid") %>% # remove patients meeting criteria for (A)
    group_by(patid) %>%
    summarize(min_date = min(date, na.rm = TRUE),
              max_date = max(date, na.rm = TRUE),
              days_sep = max(date, na.rm = TRUE) - min(date, na.rm = TRUE),
              n_dates = n_distinct(date)) %>%
    ungroup() %>%
    filter(days_sep >= 90) %>%
    # require >=1 cancer diagnosis associated with a chemotherapy exposure
    inner_join(select(dx_rx_associated, patid), by = "patid") %>%
    mutate(pathway = "2rx") %>%
    compute_new()
  
  # (C) (>=1 diagnoses and >=1 chemotherapy exposure separated by >=90 days AND
  #      >=1 cancer diagnosis associated with a chemotherapy exposure)
  rxdx <- cancer_records_rx %>%
    union(cancer_records_dx) %>%
    anti_join(dx2, by = "patid") %>% # remove patients meeting criteria for (A)
    anti_join(rx2, by = "patid") %>% # remove patients meeting criteria for (B)
    group_by(patid) %>% 
    summarize(
      min_date = min(date, na.rm = TRUE),
      max_date = max(date, na.rm = TRUE),
      days_sep = max(date, na.rm = TRUE) - min(date, na.rm = TRUE),
      n_dates = n_distinct(date)
    ) %>%
    ungroup() %>%
    filter(days_sep >= 90) %>%
    # require >=1 cancer diagnosis associated with a chemotherapy exposure
    inner_join(select(dx_rx_associated, patid), by = "patid") %>%
    mutate(pathway = "1dx1rx") %>%
    compute_new()
  
  # Combine pathways
  cancer_phenotype <- dx2 %>%
    union(rx2) %>%
    union(rxdx) %>%
    compute_new()
  
  return(cancer_phenotype)
  
}


#' Get diagnoses from diagnosis and condition tables in PCORnet CDM 
#'
#' @param cohort the cohort of patients form whom the diagnosis should be identified
#' @param dx_codeset the diagnosis concept set of interest
#' @param dx_tbl the CDM diagnosis table
#' @param cond_tbl the CDM condition table
#'
#' @returns a table with all occurrences of the diagnosis concepts in both the diagnosis
#' and condition tables for the cohort of interest
#' 
get_dx_conds <- function(cohort,
                         dx_codeset,
                         dx_tbl = cdm_tbl("diagnosis"),
                         cond_tbl = cdm_tbl("condition")) {
  dx <- dx_tbl %>%
    inner_join(cohort, by = "patid") %>%
    inner_join(dx_codeset,
               by = c("dx" = "concept_code",
                      "dx_type" = "pcornet_vocabulary_id")) %>%
    mutate(
      dx_cond = dx,
      dx_cond_type = dx_type,
      dx_cond_date = coalesce(admit_date, dx_date),
      record_id = diagnosisid,
      table = "diagnosis",
      problem_list = FALSE
    ) %>%
    select(patid,
           encounterid,
           record_id,
           dx_cond,
           dx_cond_type,
           dx_cond_date,
           table,
           problem_list) %>%
    compute_new()
  
  cond <- cond_tbl %>%
    inner_join(cohort, by = "patid") %>%
    inner_join(
      dx_codeset,
      by = c("condition" = "concept_code",
             "condition_type" = "pcornet_vocabulary_id")
    ) %>%
    mutate(
      dx_cond = condition,
      dx_cond_type = condition_type,
      dx_cond_date = onset_date, # check
      record_id = conditionid,
      table = "condition",
      problem_list = TRUE
    ) %>%
    select(patid,
           encounterid,
           record_id,
           dx_cond,
           dx_cond_type,
           dx_cond_date,
           table,
           problem_list) %>%
    compute_new()
  
  dx %>% dplyr::union(cond) %>% return()
  
}


#' Get drug exposures within PCORnet CDM using drug codeset
#'
#' This function uses a drug codeset and looks within each drug CDM table for 
#' occurrences of that code for a given cohort. The following logic was used for
#' each drug CDM table in order to determine the field used for `drug_date` in 
#' the returned table.
#' 
#' • Prescribing: RX_ORDER_DATE > RX_START_DATE 
#' • Med_admin: MEDADMIN_START_DATE > MEDADMIN_STOP_DATE  
#' • Dispensing: DISPENSE_DATE 
#' 
#'
#' @param cohort cohort table with `patid`
#' @param drug_codeset drug codeset of interest
#' @param prescribing_tbl PCORnet prescribing CDM table
#' @param med_admin_tbl PCORnet med_admin CDM table
#' @param dispensing_tbl PCORnet dispensing CDM table
#'
#' @return table with all occurrences of drug codes of interest found within 
#'         each drug table for cohort

get_drug_exposures <- function(cohort,
                               drug_codeset,
                               prescribing_tbl = cdm_tbl("prescribing"),
                               med_admin_tbl = cdm_tbl("med_admin"),
                               dispensing_tbl = cdm_tbl("dispensing")) {
  
  # Look within the prescribing table
  prescribing_records <- prescribing_tbl %>%
    inner_join(drug_codeset, by = c("rxnorm_cui" = "concept_code")) %>%
    inner_join(cohort, by = "patid") %>%
    mutate(drug_record_id = prescribingid,
           drug_date = coalesce(rx_order_date, rx_start_date),
           table = "prescribing") %>%
    select(patid, encounterid, drug_record_id, drug_date, starts_with("category"), starts_with("table")) %>%
    compute_new(indexes = list('patid'))
  
  # Look within the med_admin table
  med_admin_records <- med_admin_tbl %>%
    inner_join(drug_codeset, by = c("medadmin_code" = "concept_code",
                                    "medadmin_type" = "pcornet_vocabulary_id")) %>%
    inner_join(cohort, by = "patid")  %>%
    mutate(drug_record_id = medadminid,
           drug_date = coalesce(medadmin_start_date, medadmin_stop_date),
           table = "med_admin") %>%
    select(patid, encounterid, drug_record_id, drug_date, starts_with("category"), starts_with("table")) %>%
    compute_new(indexes = list('patid'))
  
  # Look within the dispensing table
  dispensing_records <- dispensing_tbl %>%
    inner_join(drug_codeset, by = c("ndc" = "concept_code")) %>%
    inner_join(cohort, by = "patid") %>%
    mutate(drug_record_id = dispensingid,
           drug_date = dispense_date,
           table = "dispensing",
           encounterid = NA) %>%
    select(patid, encounterid, drug_record_id, drug_date, starts_with("category"), starts_with("table")) %>%
    compute_new(indexes = list('patid'))
  
  # Combine all occurrences found in each table into one master table
  drug_records <- prescribing_records %>% 
    dplyr::union(med_admin_records) %>% 
    dplyr::union(dispensing_records) %>% 
    distinct() %>% 
    compute_new(indexes = list('patid'))
  
  return(drug_records)
}




#' Identify glomerular disease cohort
#' 
#' Identify glomerular disease cohort
#' 2 broad pathways into the cohort:
#' -- 2 or more glomerular inclusion diagnoses on different dates
#' -- 1 or more glomerular inclusion diagnosis AND 1 or more kidney biopsy which is not post-transplant
#' 2 glomerular inclusion diagnosis groups had special requirements:
#' -- "other_code_req" inclusion diagnoses alone are not sufficient for a patient to meet the computational phenotype:
#' these codes are only included if they have 1 or more other glomerular inclusion diagnoses
#' (i.e. NOT from "other_code_req" list) on a different date or if they have 1 or more kidney biopsy which is not post-transplant
#' -- "neph_req" diagnoses are only included for the algorithm if associated with a nephrology visit
#'
#' @param cohort the cohort with patients who should be evaluated for glomerular disease
#' @param demographic_tbl Demographic table
#' @param diagnosis_tbl Diagnosis table
#' @param condition_tbl Condition table
#' @param procedure_tbl Procedures table
#' @param provider_tbl Provider table
#' @param encounter_tbl Encounter table
#' @param neph_enc_table Nephrology encounter table
#' @param age_ub_years Age upper bound
#' @param min_date_cutoff Date before which visits are excluded
#' @param max_date_cutoff Date after which visits are excluded
#' @param kidney_transplant_proc_codeset Kidney transplant procedure codeset
#' @param kidney_biopsy_proc_codeset Kidney biopsy procedure codeset
#' @param glomerular_disease_codeset Glomerular disease codeset
#' @param other_code_req_codeset List of codes for which another more specific 
#' code is required
#' @param neph_req_codeset List of codes for which the diagnosis must be associated
#' with a nephrology specialty visit
#' 
get_glean_cohort <- function(cohort = cdm_tbl("demographic"), 
                             demographic_tbl = cdm_tbl("demographic"), 
                             diagnosis_tbl = cdm_tbl("diagnosis"),
                             condition_tbl = cdm_tbl("condition"),
                             procedure_tbl = cdm_tbl("procedures"),
                             provider_tbl = cdm_tbl("provider"),
                             encounter_tbl = cdm_tbl("encounter"),
                             neph_enc_table,
                             age_ub_years = 30L,
                             min_date_cutoff = as.Date("2009-01-01"),
                             max_date_cutoff = as.Date("2022-12-31"),
                             endpoint_tbl,
                             kidney_transplant_proc_codeset,
                             kidney_biopsy_proc_codeset,
                             glomerular_disease_codeset,
                             other_code_req_codeset,
                             neph_req_codeset) {
  
  cohort_w_endpoints <- cohort %>%
    left_join(select(endpoint_tbl, patid, endpoint_date), by = "patid")
  
  # get all glomerular disease conditions prior to age 30 using diagnosis tbl
  glomerular_disease_conds_raw_1 <- diagnosis_tbl %>%
    inner_join(select(cohort_w_endpoints, patid, endpoint_date), by = "patid") %>%
    mutate(dx_after_endpoint = if_else(!is.na(endpoint_date) &
                                         coalesce(admit_date, dx_date) > endpoint_date,
                                       TRUE, FALSE)) %>%
    filter(dx_after_endpoint == FALSE) %>% 
    inner_join(distinct(cohort, patid), by = "patid") %>% 
    inner_join(glomerular_disease_codeset, by=c('dx'='concept_code', 'dx_type'='pcornet_vocabulary_id')) %>%
    inner_join(select(demographic_tbl, patid, site, birth_date), by=c('patid', 'site')) %>% 
    mutate(dx_cond = dx,
           dx_cond_type = dx_type,
           dx_cond_date = coalesce(admit_date, dx_date),
           table_source = 'diagnosis',
           problem_list = FALSE) %>% 
    mutate(dx_date_age_in_days= as.numeric(dx_cond_date-birth_date)) %>%
    filter(
      dx_date_age_in_days < age_ub_years * 365.25,
      dx_cond_date >= min_date_cutoff,
      dx_cond_date <= max_date_cutoff
    ) %>%
    compute_new(name = "glomerular_disease_conds_1",
                indexes = list('patid', 'encounterid'))
  
  glomerular_disease_conds_raw_2 <- condition_tbl %>%
    inner_join(select(cohort_w_endpoints, patid, endpoint_date), by = "patid") %>%
    mutate(onset_date_after_endpoint = if_else(!is.na(endpoint_date) &
                                                 onset_date > endpoint_date,
                                               TRUE, FALSE)) %>%
    filter(onset_date_after_endpoint == FALSE) %>% 
    inner_join(glomerular_disease_codeset, by=c('condition'='concept_code', 'condition_type'='pcornet_vocabulary_id')) %>% 
    inner_join(select(demographic_tbl, patid, site, birth_date), by=c('patid', 'site')) %>% 
    mutate(dx_cond = condition,
           dx_cond_type = condition_type,
           dx_cond_date = onset_date,
           table_source = 'condition',
           problem_list = TRUE) %>% 
    mutate(dx_date_age_in_days= as.numeric(dx_cond_date-birth_date)) %>%
    filter(
      dx_date_age_in_days < age_ub_years * 365.25,
      dx_cond_date >= min_date_cutoff,
      dx_cond_date <= max_date_cutoff
    ) %>%
    compute_new(name = "glomerular_disease_conds_2",
                indexes = list('patid', 'encounterid'))
  
  # combine all glomerular disease conditions prior to 30 from diagnosis tbl and condition tbl in one tbl
  glomerular_disease_conds_raw <- glomerular_disease_conds_raw_1 %>% 
    dplyr::union(glomerular_disease_conds_raw_2) %>% 
    mutate(dsct_dx_cond_code = paste(dx_cond_type, dx_cond, sep = '_')) %>%
    compute_new(name = "glomerular_disease_conds",
                indexes = list('patid', 'encounterid')) 
  
  # get all glomerular disease conditions, with exception of codes which require a nephrology visit
  non_neph_req_glomerular_disease_conds <- glomerular_disease_conds_raw %>%
    anti_join(neph_req_codeset, by=c('dx_cond'='concept_code', 'dx_cond_type'='pcornet_vocabulary_id')) %>%
    compute_new(name = "non_neph_req_glomerular_disease_conds",
                indexes = list('patid', 'encounterid'))
  
  # get conditions with nephrology care_site or provider for associated visit_occurrence_id 
  nephrology_visits <- neph_enc_table %>%
    inner_join(distinct(cohort, patid), by = "patid") %>% 
    distinct(encounterid) %>%
    compute_new(name = "nephrology_visits",
                indexes = list('encounterid'))
  
  # get table of conditions with nephrology specialty for codes which require a nephrology visit
  neph_req_conds <- glomerular_disease_conds_raw %>%
    inner_join(neph_req_codeset, by=c('dx_cond'='concept_code', 'dx_cond_type'='pcornet_vocabulary_id')) %>% 
    inner_join(nephrology_visits, by = "encounterid") %>%
    compute_new(name = "neph_req_conds",
                indexes = list('patid'))
  
  # combine all glomerular disease conditions for codes which don't require nephrology specialty
  # and those with nephrology specialty, for those that do require nephrology specialty
  glomerular_disease_conds <- non_neph_req_glomerular_disease_conds %>%
    dplyr::union(neph_req_conds) %>%
    compute_new(name = "glomerular_disease_conds",
                indexes = list('patid'))
  
  # restrict to patients who have 2 or more glomerular disease codes on different days of service
  glean_two_codes <- glomerular_disease_conds %>%
    group_by(patid, site) %>%
    summarize(n_glomerular_dx_dates = n_distinct(dx_cond_date),
              n_glomerular_dx = n_distinct(encounterid), 
              n_distinct_glomerular_dx = n_distinct(dsct_dx_cond_code)) %>% 
    ungroup() %>%
    filter(n_glomerular_dx_dates >= 2) %>%
    mutate(entry = "two_codes") %>%
    distinct(patid, site, entry, n_glomerular_dx,
             n_distinct_glomerular_dx, n_glomerular_dx_dates) %>%
    compute_new(name = "glean_two_codes",
                indexes = list('patid'))
  
  # get patients 1 or more glomerular inclusion diagnosis
  glean_one_code <- glomerular_disease_conds %>%
    group_by(patid, site) %>%
    summarize(n_glomerular_dx_dates = n_distinct(dx_cond_date),  
              n_glomerular_dx = n_distinct(encounterid),
              n_distinct_glomerular_dx = n_distinct(dsct_dx_cond_code),
    ) %>% 
    ungroup() %>%
    filter(n_glomerular_dx_dates >= 1) %>%
    distinct(patid, site, n_glomerular_dx,
             n_distinct_glomerular_dx, n_glomerular_dx_dates) %>%
    compute_new(name = "glean_one_code",
                indexes = list('patid'))
  
  # get patients 1 or more glomerular inclusion diagnosis and kidney
  # biopsy which is not post-transplant
  glean_one_code_w_biopsy <-
    get_kidney_biopsy_not_pt(
      cohort = glean_one_code,
      procedure_tbl = procedure_tbl,
      kidney_transplant_proc_codeset = kidney_transplant_proc_codeset,
      kidney_biopsy_proc_codeset = kidney_biopsy_proc_codeset,
      age_ub_years = age_ub_years 
    ) %>% 
    inner_join(select(cohort_w_endpoints, patid, endpoint_date), by = "patid") %>%
    mutate(px_date_after_endpoint = if_else(!is.na(endpoint_date) &
                                              min_biopsy_date > endpoint_date,
                                            TRUE, FALSE)) %>%
    filter(px_date_after_endpoint == FALSE,
           min_biopsy_date >= min_date_cutoff,
           min_biopsy_date <= max_date_cutoff) %>%
    mutate(entry = "one_code_w_biopsy") %>%
    distinct(patid, site, entry, n_glomerular_dx_dates) %>%
    compute_new(name = "glean_one_code_w_biopsy",
                indexes = list('patid'))
  
  # get patients who only have codes which require the presence of another more specific code
  other_code_req_two_codes <- glomerular_disease_conds %>%
    inner_join(other_code_req_codeset, by=c('dx_cond'='concept_code', 'dx_cond_type'='pcornet_vocabulary_id')) %>% 
    group_by(patid, site) %>%
    summarize(n_other_code_req_dx_dates = n_distinct(dx_cond_date),
              n_other_code_req_dx = n_distinct(encounterid),
              n_distinct_other_code_req_dx = n_distinct(dsct_dx_cond_code)) %>%
    ungroup() %>%
    inner_join(glean_two_codes, by = "patid") %>%
    filter(n_distinct_other_code_req_dx == n_distinct_glomerular_dx) %>%
    compute_new(name = "other_code_req_two_codes",
                indexes = list('patid'))
  
  # get patients who meet criteria via two codes
  glean_patients_two_codes <- glean_two_codes %>%
    anti_join(other_code_req_two_codes, by = "patid") %>%
    compute_new(name = "glean_patients_two_codes",
                indexes = list('patid'))
  
  # get patients who meet criteria via biopsy
  glean_patients_one_code_w_biopsy <- glean_one_code_w_biopsy %>% 
    anti_join(glean_patients_two_codes, by = "patid")  %>%
    compute_new(name = "glean_patients_biopsy",
                indexes = list('patid')) 
  
  # get final glomerular disease cohort
  glean_patients <- glean_patients_two_codes %>%
    dplyr::union(glean_patients_one_code_w_biopsy) %>%
    compute_new(name = "glean_patients",
                indexes = list('patid'))
  
}

#' Get table of procedures in codeset, restricted to cohort if provided,
#' from CDM procedure table
#'
#' @param cohort Cohort
#' @param procedure_codeset procedure codeset
#'
#' @return Table of procedures in codeset, restricted to
#' cohort if provided
#'
get_procedures <- function(cohort,
                           procedure_codeset,
                           procedure_tbl = cdm_tbl('procedures'),
                           demographic_tbl = cdm_tbl('demographic')
) {
  
  if (missing(cohort)) {
    cohort_birth_dates <- demographic_tbl %>% 
      select(patid, birth_date)
  } else {
    cohort_birth_dates <- demographic_tbl %>% 
      inner_join(select(cohort, patid), by = "patid") %>%
      select(patid, birth_date)
  }
  
  procedures <- procedure_tbl %>%
    inner_join(select(cohort_birth_dates, patid, birth_date), by = "patid") %>% 
    inner_join(procedure_codeset, by=c('px'='concept_code', 'px_type'='pcornet_vocabulary_id')) %>% 
    mutate(procedure_age_days = px_date - birth_date) 
  
  return(procedures)
}


#' Get kidney transplants which are not post-transplant
#'
#' @param cohort Cohort
#' @param procedure_tbl PCORnet Procedures CDM table
#' @param kidney_transplant_proc_codeset Kidney transplant procedure codeset
#' @param kidney_biopsy_proc_codeset Kidney biopsy procedure codeset
#' @param biopsy_proc_codeset Biopsy procedure codeset
#' @param age_ub_years Age upper bound
#'
#'
get_kidney_biopsy_not_pt <-
  function(cohort,
           procedure_tbl = cdm_tbl("procedures"),
           kidney_transplant_proc_codeset, 
           kidney_biopsy_proc_codeset,
           age_ub_years) {
    
    # get earliest kidney transplant before age 30
    glean_transplant <- get_procedures(
      cohort = cohort,
      procedure_codeset = kidney_transplant_proc_codeset,
      procedure_tbl = procedure_tbl) %>%  
      filter(procedure_age_days < 365.25 * age_ub_years) %>%
      group_by(patid) %>%
      summarize(min_transplant_date = min(px_date, na.rm = TRUE)) %>%
      ungroup() %>%
      compute_new(name = "glean_transplant",
                  indexes = list('patid'))
    
    # get earliest kidney biopsy before age 30
    glean_biopsy <- get_procedures(
      cohort = cohort,
      procedure_codeset = kidney_biopsy_proc_codeset,
      procedure_tbl = procedure_tbl
    ) %>%
      filter(procedure_age_days < 365.25 * age_ub_years) %>%
      group_by(patid) %>%
      summarize(min_biopsy_date = min(px_date, na.rm = TRUE)) %>%
      ungroup() %>%
      compute_new(name = "glean_biopsy",
                  indexes = list('patid'))
    
    # patients with one glomerular disease code and a kidney biopsy which is not
    # post-transplant
    glean_one_code_w_biopsy <- cohort %>%
      inner_join(glean_biopsy, by = "patid") %>%
      left_join(glean_transplant, by = "patid") %>%
      filter(is.na(min_transplant_date) |
               min_biopsy_date < min_transplant_date) 
  }


#' Get encounters associated with specialties
#'
#' @param cohort the patients for whom specialty encounters should be identified
#' @param faci_type_vs concept set with facility specialties
#' @param prov_spec_primary_vs concept set with provider specialties
#' @param encounter_table CDM encounter table
#' @param provider_table CDM provider table
#' @param min_date the minimum date cutoff for encounters
#' @param max_date the maximum date cutoff for encounters
#'
#' @returns a dataframe with encounters associated with the specialty of interest
#' 
get_spec_encounters <- function(cohort = cdm_tbl("demographic"),
                                faci_type_vs,
                                prov_spec_primary_vs,
                                encounter_table = cdm_tbl("encounter"),
                                provider_table = cdm_tbl("provider"),
                                min_date,
                                max_date) {
  
  # distinct providerids with provider_specialty_primary of interest
  providerids <- provider_table %>%
    filter(toupper(provider_specialty_primary) %in% prov_spec_primary_vs) %>%
    distinct(providerid) %>%
    compute_new()
  
  # subset encounters to cohort and date range
  subset_encounters <- encounter_table %>%
    inner_join(select(cohort, patid), by = "patid") %>%
    filter(admit_date >= min_date,
           admit_date <= max_date)
  
  # encounters with providerids with provider_specialty_primary of interest
  prov_spec_encounters <- subset_encounters %>%
    inner_join(providerids, by = "providerid") %>%
    compute_new()
  
  # encounters where facility_type is specialty of interest
  fac_spec_encounters <- subset_encounters %>%
    filter(facility_type %in% faci_type_vs) %>%
    compute_new()
  
  # combine provider- and facility- based approach to identification
  spec_encounters <- prov_spec_encounters %>%
    dplyr::union(fac_spec_encounters) %>%
    distinct() %>%
    compute_new()
}




#' Identify CKD Etiology Categories for Target Trial Emulation Analysis
#' 
#' @param base_cohort - full cohort of patients with at least site & patid columns
#' @param cancer_cohort - cohort of patients meeting the requirements for the cancer phenotype
#'                        [link to cancer phenotype]
#' @param glom_cohort - cohort of patients meeting the requirements for the glomerular disease phenotype
#'                      [link to glomarular phenotype]
#' @param renal_related_dx - concept set containing renal related diagnoses
#' @param min_date - string identifying the column in base_cohort with the minimum date cutoff
#' @param max_date - string identifying column in base_cohort with the maximum date cutoff
#' @param category_levels - an integer defining the number of levels that should be output in the final
#'                          etiology categorization. accepted values are 2, 3, or 4
#'                          
#'                          *2*
#'                          1. Glomerular Disease
#'                          2. Non-Glomerular
#'                          
#'                          *3*
#'                          1. Malignancy
#'                          2. Glomerular Disease
#'                          3. Other
#'                          
#'                          *4*
#'                          1. Malignancy
#'                          2. Glomerular Disease
#'                          3. Other kidney disease
#'                          4. Other & Non-Specific
#'
#' @return table summarizing which patients meet criteria each hierarchy level, based
#' on the requested summarization level specified by category_levels
#' 
find_ckd_etiology_tte <- function(base_cohort,
                                  cancer_cohort,
                                  glom_cohort,
                                  renal_related_dx = load_codeset('dx_renal_related'),
                                  min_date = 'tte_baseline_date',
                                  max_date = 'fu_minus_one',
                                  category_levels = 2){
  
  # Glomerular disease
  glom <- glom_cohort %>%
    inner_join(base_cohort) %>%
    distinct(patid) %>%
    mutate(glomerular_disease = TRUE)
  
  # Cancer
  cancer <- cancer_cohort %>%
    inner_join(base_cohort) %>%
    distinct(patid) %>%
    mutate(cancer = TRUE)
  
  # Other renal
  dx <- get_dx_conds(cohort = base_cohort,
                     dx_codeset = renal_related_dx) %>%
    left_join(base_cohort) %>%
    filter(dx_cond_date >= !!sym(min_date) & dx_cond_date <= !!sym(max_date))
  
  # Only 1 dx required
  dx_renal <- dx %>%
    distinct(patid) %>%
    mutate(dx_renal_related = TRUE) %>%
    compute_new()
  
  # Combined
  semifinal <- base_cohort %>%
    left_join(glom) %>%
    left_join(dx_renal) %>%
    left_join(cancer) %>%
    collect_new() %>%
    mutate(across(where(is.logical), ~replace(., is.na(.), FALSE))) %>%
    mutate(other = case_when(glomerular_disease == FALSE &
                               cancer == FALSE &
                               dx_renal_related == FALSE ~ TRUE,
                             TRUE ~ FALSE))
  
  if(category_levels == 2){
    
    final <- semifinal %>%
      mutate(final_etiology = case_when(glomerular_disease == TRUE ~ 'Glomerular Disease',
                                        TRUE ~ 'Non-Glomerular'))
  }else if(category_levels == 3){
    
    final <- semifinal %>% 
      mutate(int_etiology = case_when(cancer == TRUE ~ 'Malignancy',
                                      glomerular_disease == TRUE ~ 'Glomerular Disease',
                                      dx_renal_related == TRUE ~ 'Other kidney disease',
                                      other == TRUE ~ 'Other & Non-Specific'),
             final_etiology = case_when(grepl('Other', int_etiology) ~ 'Other',
                                        TRUE ~ int_etiology))
  }else if(category_levels == 4){
    
    final <- semifinal %>% 
      mutate(final_etiology = case_when(cancer == TRUE ~ 'Malignancy',
                                        glomerular_disease == TRUE ~ 'Glomerular Disease',
                                        dx_renal_related == TRUE ~ 'Other kidney disease',
                                        other == TRUE ~ 'Other & Non-Specific'))
    
  }
  
  return(final)
  
}


get_all_variables<-function(cohort_start, tag, acgs_all,
                            antihypertensives=results_tbl('antihypertensives', results_tag=FALSE),
                            systemic_corticosteroids=results_tbl('systemic_corticosteroids', results_tag=FALSE),
                            other_glucose_lowering=results_tbl('other_glucose_lowering', results_tag=FALSE),
                            percentiles_tbl=results_tbl('percentiles_by_year', results_tag=FALSE)){
  

  config('results_name_tag', tag)
  ###### Identifiers and demographics
  # Index year and index quarter
  # age category (each year its own category for now)
  # race/ethnicity
  # insurance type
  cohort_demo<-cohort_start %>%
    mutate(
      index_year = sql("year(cohort_entry_date)"),
      index_quarter = sql("quarter(cohort_entry_date)"),
      index_year_quarter = sql(
        "concat(cast(year(cohort_entry_date) as varchar), '-Q', cast(quarter(cohort_entry_date) as varchar))"
      )
    ) %>% select(-sex_cat, -age_years) %>%
    join_cohort_demo() %>%
    get_insurance() %>% output_tbl('cohort_demo')
  
  #### baseline obesity severity
  cohort_cat_obesity<-results_tbl('cohort_demo') %>%
    mutate(obesity_class=case_when(
      baseline_bmi<1.2*baseline_p95~"<120% of 95th",
      baseline_bmi<1.4*baseline_p95~"<140% of 95th",
      baseline_bmi<1.6*baseline_p95~"<160% of 95th",
      TRUE~">=160% of 95th"
    )) %>%
    mutate(perc_of_p95=100*baseline_bmi/baseline_p95) %>% 
    mutate(days_from_baseline_bmi_to_index=date_diff('day', cohort_entry_date, baseline_bmi_date)) %>%
    output_tbl('cohort_cat_obesity')
  
  ##### utilization
  ## outpatient/inpatient/ed counts and categories
  cohort_util<-results_tbl('cohort_cat_obesity') %>%
    get_util %>%
    mutate(op_count=as.integer(op_count), ip_count=as.integer(ip_count), ed_count=as.integer(ed_count)) %>% 
    get_specialty_util() %>% 
    output_tbl('cohort_util')
  
  
  #### Comordbities
  
  ## hypertension X
  ## dyslipidemia X
  ## nafld X
  ## elevated ALT history?? for now skip
  ## OSA X
  ## PCOS X
  ## depression X 
  ## anxiety X
  ## eating disorder history X
  
  cohort_cond_history<-make_dx_history_flag(
    cohort=results_tbl('cohort_util'),
    codeset=load_codeset('dx_hypertension'),
    flag_colname='hypertension_flag',
    days_before=365L
  ) %>%
    make_dx_history_flag(
      cohort=.,
      codeset=load_codeset('dx_ckd'),
      flag_colname='ckd_flag',
      days_before=365L
    ) %>% 
    make_dx_history_flag(
      cohort=.,
      codeset=load_codeset('dx_dyslipidemia'),
      flag_colname='dyslipidemia_flag',
      days_before=365L
    ) %>% 
    make_dx_history_flag(
      cohort=.,
      codeset=load_codeset('dx_nafld'),
      flag_colname='nafld_flag',
      days_before=365L
    ) %>%
    make_dx_history_flag(
      cohort=.,
      codeset=load_codeset('dx_osa'),
      flag_colname='osa_flag',
      days_before=365L
    ) %>%
    make_dx_history_flag(
      cohort=.,
      codeset=load_codeset('dx_pos'),
      flag_colname='pcos_flag',
      days_before=365L
    ) %>%
    make_dx_history_flag(
      cohort=.,
      codeset=load_codeset('dx_depression'),
      flag_colname='depression_flag',
      days_before=365L
    ) %>%
    make_dx_history_flag(
      cohort=.,
      codeset=load_codeset('dx_anxiety'),
      flag_colname='anxiety_flag',
      days_before=365L
    ) %>%
    make_dx_history_flag(
      cohort=.,
      codeset=load_codeset('dx_eating_disorder'),
      flag_colname='eating_disorder_flag',
      days_before=365L
    ) %>%
    output_tbl('cohort_cond_history')
  
  ## CKD [SKIP FOR NOW]
  
  ## ACG_DXPM score and quintile (come back to this--make output for Qiwei)
  #acgs_all<-results_tbl('acg_output_cohort')
  cohort_acg_output<-results_tbl('cohort_cond_history') %>%
    left_join(acgs_all %>% select(patient_id, unscaled_concurrent_risk), by=c('person_id'='patient_id')) %>%
    mutate(unscaled_concurrent_risk=as.numeric(unscaled_concurrent_risk)) %>% 
    output_tbl('cohort_unscaled_concurrent_risk')

  
  sample_tbl<-results_tbl('cohort_unscaled_concurrent_risk') %>% 
    select(person_id, year=index_year, unscaled_concurrent_risk) %>% 
    inner_join(percentiles_tbl, by=c('year'='acg_cohort_year')) %>%
    mutate(abs_diff=abs(unscaled_concurrent_risk-quantile)) %>%
    group_by(person_id) %>%
    slice_min(abs_diff, with_ties=FALSE) %>% ungroup %>% 
    rename(unscaled_concurrent_risk_percentile=prob) %>%
    select(-quantile, -abs_diff, -year) %>%
    output_tbl('cohort_unscaled_concurrent_risk_percentile_temp')
  #
  results_tbl('cohort_unscaled_concurrent_risk')  %>%
    left_join(results_tbl('cohort_unscaled_concurrent_risk_percentile_temp'), by='person_id') %>%
    mutate(unscaled_concurrent_risk_quintile=case_when(
      unscaled_concurrent_risk_percentile<0.2~"Q1",
      unscaled_concurrent_risk_percentile<0.4~"Q2",
      unscaled_concurrent_risk_percentile<0.6~"Q3",
      unscaled_concurrent_risk_percentile<0.8~"Q4",
      TRUE~"Q5"
    )) %>% 
    output_tbl('cohort_unscaled_concurrent_risk_percentile')
  
  
  ## code remaining variables
  ## get ACG X
  ## define maximal set:
  ## everything in minimal set plus
  ## replace index year by index year+quarter,
  ## insurance, specialty utilization, prediabetes, hypertension, dyslipidemia, NAFLT
  ## OSA, PCOS, depression, anxiety, CKD [skip for now], history of eating disorders,
  ## prior antiobesity medications, metformin, insulin, other glucose lowering agents,
  ## antihypertensives, lipid lowering, systemic corticosteroids, 
  ## try few more options
  
  
  ### MEdication history
  ## prior other obesity medications
  ## metformin (if not present already)
  ## insulin
  ## other glucose lowering agents: sglt2, dpp4, sulfonyluria, tzd
  ## antihypertensive medications
  ## lipid lowering medications
  ## systemic corticosteroids
  
#  antihypertensives=read.csv('./specs/rx_antihypertensives_combined.csv') %>% mutate(batch=row_number()%%100) %>% 
#    output_tbl('antihypertensives', chunk.fields='batch')
#  systemic_corticosteroids=read.csv('./specs/rx_systemic_steroids.csv') %>% mutate(batch=row_number()%%100) %>% 
#    output_tbl('systemic_corticosteroids', chunk.fields='batch')
#  other_glucose_lowering=read.csv('./specs/rx_glucose_lowering.csv') %>% mutate(batch=row_number()%%100) %>% 
#    output_tbl('other_glucose_lowering', chunk.fields='batch')
  cohort_drug_history<-make_drug_history_flag(
    cohort=results_tbl('cohort_unscaled_concurrent_risk_percentile') %>% select(-metformin_flag),
    codeset=load_codeset('obesity_drug_codes'),
    flag_colname='other_obesity_drugs_flag',
    days_before=365L
  ) %>%
    make_drug_history_flag(
      cohort=.,
      codeset=results_tbl('metformin_codeset_temp', results_tag=FALSE),
      flag_colname='metformin_flag',
      days_before=365L
    ) %>%
    make_drug_history_flag(
      cohort=.,
      codeset=load_codeset('insulin'),
      flag_colname='insulin_flag',
      days_before=365L
    ) %>%
    make_drug_history_flag(
      cohort=.,
      codeset=other_glucose_lowering,
      flag_colname='other_glucose_lowering_agents_flag',
      days_before=365L
    ) %>%
    make_drug_history_flag(
      cohort=.,
      codeset=antihypertensives,
      flag_colname='antihypertensives_flag',
      days_before=365L
    ) %>%
    #  make_drug_history_flag(
    #    cohort=.,
    #    codeset=load_codeset('lipid_lowering'),
    #    flag_colname='lipid_lowering_flag',
    #    days_before=365L
    #  ) %>%
    make_drug_history_flag(
      cohort=.,
      codeset=systemic_corticosteroids,
      flag_colname='systemic_corticosteroids_flag',
      days_before=365L
    ) %>%
    output_tbl('cohort_drug_history')
  config('results_name_tag', '')
}



get_binary_results <- function(
    model,
    rd_conf_level = 0.95,
    descriptive_conf_level = 0.95
) {
  
  # Descriptive adjusted risks
  risks <- avg_predictions(
    model,
    variables = "cohort",
    conf_level = descriptive_conf_level
  )
  
  # Treatment effect used in multiplicity adjustment
  rd <- avg_comparisons(
    model,
    variables = "cohort",
    comparison = "difference",
    conf_level = rd_conf_level
  )
  
  # Supportive effect measure
  rr <- avg_comparisons(
    model,
    variables = "cohort",
    comparison = "ratio",
    conf_level = descriptive_conf_level
  )
  
  tibble(
    prop_cohort_0 = risks$estimate[risks$cohort == 0],
    prop0_lcl = risks$conf.low[risks$cohort == 0],
    prop0_ucl = risks$conf.high[risks$cohort == 0],
    
    prop_cohort_1 = risks$estimate[risks$cohort == 1],
    prop1_lcl = risks$conf.low[risks$cohort == 1],
    prop1_ucl = risks$conf.high[risks$cohort == 1],
    
    risk_difference = rd$estimate,
    rd_std.error = rd$std.error,
    rd_statistic = rd$statistic,
    rd_p.value = rd$p.value,
    rd_lcl = rd$conf.low,
    rd_ucl = rd$conf.high,
    
    risk_ratio = rr$estimate,
    rr_std.error = rr$std.error,
    rr_p.value = rr$p.value,
    rr_lcl = rr$conf.low,
    rr_ucl = rr$conf.high
  )
}


get_marginal_results <- function(model){
  
  preds <- avg_predictions(
    model,
    variables = "cohort",
    conf_level = 0.95
  )
  
  tibble(
    cohort0_est = preds$estimate[preds$cohort == 0],
    cohort0_lcl = preds$conf.low[preds$cohort == 0],
    cohort0_ucl = preds$conf.high[preds$cohort == 0],
    
    cohort1_est = preds$estimate[preds$cohort == 1],
    cohort1_lcl = preds$conf.low[preds$cohort == 1],
    cohort1_ucl = preds$conf.high[preds$cohort == 1]
  )
}




prepare_model_data <- function(
    data,
    age_reference = "16",
    race_reference = "Non-Hispanic White",
    quarter_reference = "2022-Q4",
    insurance_reference = "Public",
    obesity_reference = "<120% of 95th",
    site_reference = "Nationwide",
    outpatient_reference = "<=2",
    risk_reference = "Q1",
    sex_reference = "Female",
    cohort_reference = "0",
    filter_nonzero_weights = TRUE,
    strict_references = TRUE
) {
  
  #----------------------------------------------------------
  # 1. Required packages
  #----------------------------------------------------------
  
  if (!requireNamespace("dplyr", quietly = TRUE)) {
    stop("The dplyr package is required.")
  }
  
  if (!requireNamespace("tibble", quietly = TRUE)) {
    stop("The tibble package is required.")
  }
  
  
  #----------------------------------------------------------
  # 2. Collect remote tables; preserve local data frames
  #----------------------------------------------------------
  
  if (inherits(data, c("tbl_sql", "tbl_lazy"))) {
    data <- dplyr::collect(data)
  } else {
    data <- tibble::as_tibble(data)
  }
  
  
  #----------------------------------------------------------
  # 3. Optionally exclude observations with zero weights
  #----------------------------------------------------------
  
  if (
    filter_nonzero_weights &&
    "weights" %in% names(data)
  ) {
    data <- data %>%
      dplyr::filter(
        !is.na(.data$weights),
        .data$weights != 0
      )
  }
  
  
  #----------------------------------------------------------
  # 4. Internal helper: set an explicit reference category
  #----------------------------------------------------------
  
  set_reference <- function(
    x,
    reference,
    variable_name,
    preferred_order = NULL,
    strict = TRUE
  ) {
    
    # Preserve missing values while standardizing to character
    x_character <- as.character(x)
    
    observed_levels <- unique(
      x_character[!is.na(x_character)]
    )
    
    if (!reference %in% observed_levels) {
      
      message_text <- paste0(
        "Reference level '",
        reference,
        "' was not observed for variable '",
        variable_name,
        "'. Observed values are: ",
        paste(sort(observed_levels), collapse = ", "),
        "."
      )
      
      if (strict) {
        stop(message_text, call. = FALSE)
      } else {
        warning(
          paste0(
            message_text,
            " The first observed level will be used instead."
          ),
          call. = FALSE
        )
        
        reference <- sort(observed_levels)[1]
      }
    }
    
    # Use a specified logical order if supplied
    if (!is.null(preferred_order)) {
      
      remaining_levels <- setdiff(
        observed_levels,
        preferred_order
      )
      
      level_order <- c(
        reference,
        setdiff(preferred_order, reference),
        sort(remaining_levels)
      )
      
      # Retain only levels actually observed
      level_order <- level_order[
        level_order %in% observed_levels
      ]
      
    } else {
      
      level_order <- c(
        reference,
        sort(setdiff(observed_levels, reference))
      )
    }
    
    factor(
      x_character,
      levels = unique(level_order)
    )
  }
  
  
  #----------------------------------------------------------
  # 5. Standardize race/ethnicity labels
  #----------------------------------------------------------
  
  if ("eth_cat" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        eth_cat = dplyr::case_when(
          as.character(.data$eth_cat) == "Asian/PI" ~
            "Non-Hispanic Asian/PI",
          
          as.character(.data$eth_cat) == "Black/AA" ~
            "Non-Hispanic Black/AA",
          
          as.character(.data$eth_cat) == "White" ~
            "Non-Hispanic White",
          
          # These labels remain unchanged
          TRUE ~ as.character(.data$eth_cat)
        )
      )
  }
  
  
  #----------------------------------------------------------
  # 6. Standardize capitalization of selected variables
  #----------------------------------------------------------
  
  if ("insurance_class" %in% names(data)) {
    data <- data %>%
      dplyr::mutate(
        insurance_class = dplyr::recode(
          tolower(as.character(.data$insurance_class)),
          "public" = "Public",
          "private" = "Private",
          "other/unknown" = "Other/unknown",
          .default = as.character(.data$insurance_class)
        )
      )
  }
  
  if ("site" %in% names(data)) {
    data <- data %>%
      dplyr::mutate(
        site = dplyr::recode(
          tolower(as.character(.data$site)),
          "cchmc" = "CCHMC",
          "chop" = "CHOP",
          "colorado" = "Colorado",
          "lurie" = "Lurie",
          "national" = "National",
          "nationwide" = "Nationwide",
          "nemours" = "Nemours",
          "seattle" = "Seattle",
          "stanford" = "Stanford",
          "texas" = "Texas",
          .default = as.character(.data$site)
        )
      )
  }
  
  
  #----------------------------------------------------------
  # 7. Set references for main categorical variables
  #----------------------------------------------------------
  
  if ("cohort" %in% names(data)) {
    data$cohort <- set_reference(
      x = data$cohort,
      reference = cohort_reference,
      variable_name = "cohort",
      preferred_order = c("0", "1"),
      strict = strict_references
    )
  }
  
  if ("entry_age" %in% names(data)) {
    data$entry_age <- set_reference(
      x = data$entry_age,
      reference = age_reference,
      variable_name = "entry_age",
      preferred_order = as.character(12:20),
      strict = strict_references
    )
  }
  
  if ("sex_cat" %in% names(data)) {
    data$sex_cat <- set_reference(
      x = data$sex_cat,
      reference = sex_reference,
      variable_name = "sex_cat",
      strict = strict_references
    )
  }
  
  if ("eth_cat" %in% names(data)) {
    data$eth_cat <- set_reference(
      x = data$eth_cat,
      reference = race_reference,
      variable_name = "eth_cat",
      preferred_order = c(
        "Non-Hispanic White",
        "Non-Hispanic Black/AA",
        "Non-Hispanic Asian/PI",
        "Hispanic",
        "Multiple",
        "Other/Unknown"
      ),
      strict = strict_references
    )
  }
  
  if ("index_year_quarter" %in% names(data)) {
    data$index_year_quarter <- set_reference(
      x = data$index_year_quarter,
      reference = quarter_reference,
      variable_name = "index_year_quarter",
      preferred_order = c(
        "2022-Q4",
        "2023-Q1",
        "2023-Q2",
        "2023-Q3",
        "2023-Q4",
        "2024-Q1",
        "2024-Q2",
        "2024-Q3",
        "2024-Q4",
        "2025-Q1"
      ),
      strict = strict_references
    )
  }
  
  if ("insurance_class" %in% names(data)) {
    data$insurance_class <- set_reference(
      x = data$insurance_class,
      reference = insurance_reference,
      variable_name = "insurance_class",
      preferred_order = c(
        "Public",
        "Private",
        "Other/unknown"
      ),
      strict = strict_references
    )
  }
  
  if ("obesity_class" %in% names(data)) {
    data$obesity_class <- set_reference(
      x = data$obesity_class,
      reference = obesity_reference,
      variable_name = "obesity_class",
      preferred_order = c(
        "<120% of 95th",
        "<140% of 95th",
        "<160% of 95th",
        ">=160% of 95th"
      ),
      strict = strict_references
    )
  }
  
  if ("site" %in% names(data)) {
    data$site <- set_reference(
      x = data$site,
      reference = site_reference,
      variable_name = "site",
      preferred_order = c(
        "Nationwide",
        "CCHMC",
        "CHOP",
        "Colorado",
        "Lurie",
        "National",
        "Nemours",
        "Seattle",
        "Stanford",
        "Texas"
      ),
      strict = strict_references
    )
  }
  
  if ("op_util" %in% names(data)) {
    data$op_util <- set_reference(
      x = data$op_util,
      reference = outpatient_reference,
      variable_name = "op_util",
      preferred_order = c(
        "<=2",
        "3-5",
        "6+"
      ),
      strict = strict_references
    )
  }
  
  if (
    "unscaled_concurrent_risk_quintile" %in%
    names(data)
  ) {
    data$unscaled_concurrent_risk_quintile <-
      set_reference(
        x = data$unscaled_concurrent_risk_quintile,
        reference = risk_reference,
        variable_name =
          "unscaled_concurrent_risk_quintile",
        preferred_order = c(
          "Q1",
          "Q2",
          "Q3",
          "Q4",
          "Q5"
        ),
        strict = strict_references
      )
  }
  
  
  #----------------------------------------------------------
  # 8. Set 0 as reference for binary indicator variables
  #
  # any_of-style behavior is implemented by intersecting the
  # desired list with columns actually present in the data.
  # Thus, the function does not require T2D or any other
  # particular indicator to be present.
  #----------------------------------------------------------
  
  binary_indicator_variables <- c(
    "t2d_flag",
    "hypertension_flag",
    "prediabetes_flag",
    "ckd_flag",
    "dyslipidemia_flag",
    "nafld_flag",
    "osa_flag",
    "pcos_flag",
    "depression_flag",
    "anxiety_flag",
    "eating_disorder_flag",
    "other_obesity_drugs_flag",
    "metformin_flag",
    "insulin_flag",
    "other_glucose_lowering_agents_flag",
    "antihypertensives_flag",
    "systemic_corticosteroids_flag"
  )
  
  present_binary_variables <- intersect(
    binary_indicator_variables,
    names(data)
  )
  
  for (variable_name in present_binary_variables) {
    
    observed_values <- unique(
      as.character(
        data[[variable_name]][
          !is.na(data[[variable_name]])
        ]
      )
    )
    
    # Permit common database representations of binary values
    if (all(observed_values %in% c("0", "1"))) {
      
      data[[variable_name]] <- factor(
        as.character(data[[variable_name]]),
        levels = c("0", "1")
      )
      
    } else {
      
      warning(
        paste0(
          "Variable '",
          variable_name,
          "' was not converted to a 0/1 factor because ",
          "its observed values were: ",
          paste(sort(observed_values), collapse = ", "),
          "."
        ),
        call. = FALSE
      )
    }
  }
  
  
  #----------------------------------------------------------
  # 9. Set references for utilization variables
  #
  # These are handled separately because their exposed level
  # may be coded as 1, 1+, or another categorical label.
  #----------------------------------------------------------
  
  utilization_variables <- c(
    "ip_util",
    "ed_util",
    "gi_util",
    "nutrition_util",
    "endocrinology_util"
  )
  
  present_utilization_variables <- intersect(
    utilization_variables,
    names(data)
  )
  
  for (variable_name in present_utilization_variables) {
    
    observed_values <- unique(
      as.character(
        data[[variable_name]][
          !is.na(data[[variable_name]])
        ]
      )
    )
    
    if ("0" %in% observed_values) {
      
      data[[variable_name]] <- set_reference(
        x = data[[variable_name]],
        reference = "0",
        variable_name = variable_name,
        strict = strict_references
      )
      
    } else {
      
      warning(
        paste0(
          "Variable '",
          variable_name,
          "' has no observed level coded as '0'. ",
          "It was left unchanged. Observed values were: ",
          paste(sort(observed_values), collapse = ", "),
          "."
        ),
        call. = FALSE
      )
    }
  }
  
  
  #----------------------------------------------------------
  # 10. Return prepared modeling data
  #----------------------------------------------------------
  
  data
}




#' Baseline HbA1c closest to (on or before) cohort entry, within lookback_weeks.
#' Uses get_hba1c() (same codeset/unit handling as T2D classification) plus a
#' plausibility filter. Left join: patients without a value get NA.
get_baseline_hba1c<-function(cohort, lookback_weeks=52L){
  hba1c_vals<-cohort %>% distinct(person_id) %>%
    get_hba1c() %>%
    filter(value_as_number>2, value_as_number<25) %>%
    select(person_id, measurement_date, value_as_number)
  with_hba1c<-cohort %>% select(person_id, cohort_entry_date) %>%
    get_baseline_lab(lab_tbl=hba1c_vals, lab_name='hba1c', baseline_weeks=lookback_weeks) %>%
    select(person_id, baseline_hba1c)
  cohort %>%
    left_join(with_hba1c, by='person_id')
}
#' Earliest coded T2D diagnosis (ICD source or SNOMED) on or before cohort entry,
#' same codeset as get_diabetes_history_rev. NA if no T2D code (e.g., T2D assigned
#' by classify_diabetes from HbA1c + metformin).
get_first_t2d_dx_date<-function(cohort, diabetes_codeset=load_codeset('diabetes_codeset_final')){
  t2d_codes<-diabetes_codeset %>% filter(type=='t2d') %>% select(concept_id)
  co<-cdm_tbl('condition_occurrence') %>%
    select(person_id, condition_concept_id, condition_source_concept_id, condition_start_date)
  t2d_icd<-cohort %>% select(person_id, cohort_entry_date) %>%
    inner_join(co, by='person_id') %>%
    inner_join(t2d_codes, by=c('condition_source_concept_id'='concept_id')) %>%
    filter(condition_start_date<=cohort_entry_date) %>%
    distinct(person_id, condition_start_date) %>% compute_new()
  t2d_snomed<-cohort %>% select(person_id, cohort_entry_date) %>%
    inner_join(co, by='person_id') %>%
    inner_join(t2d_codes, by=c('condition_concept_id'='concept_id')) %>%
    filter(condition_start_date<=cohort_entry_date) %>%
    distinct(person_id, condition_start_date) %>% compute_new()
  first_dx<-t2d_icd %>% dplyr::union(t2d_snomed) %>%
    group_by(person_id) %>%
    summarize(first_t2d_dx_date=min(condition_start_date), .groups='drop')
  cohort %>%
    left_join(first_dx, by='person_id') %>%
    mutate(t2d_duration_days=date_diff('day', first_t2d_dx_date, cohort_entry_date))
}




#' Comparator construction (steps U2-U15 of the untreated attrition), parameterized.
#' start_tbl: person_id, birth_date, site (+ max_visit_date if restrict_to_max_visit_date=TRUE)
#' prefix:    prefix for all output tables (e.g., 'later_treated')
#' max_step:  stop after this U-step (e.g., 6L for validation runs)
#' Returns list(counts=tibble(step, persons), final_tbl_name=...)
build_comparator<-function(start_tbl, prefix, bmi_tbl,
                           restrict_to_max_visit_date=FALSE,
                           max_step=15L,
                           study_start_date=STUDY_START_DATE,
                           age_min=AGE_MIN, age_max=AGE_MAX){
  counts<-tibble(step=character(), persons=numeric())
  log_step<-function(step, tbl){
    counts<<-bind_rows(counts, tibble(step=step, persons=as.numeric(tbl %>% distinct_ct)))
  }
  tname<-function(x) paste0(prefix, '_', x)
  # U1: starting pool
  log_step('U1', start_tbl)
  # U2: OP visit after study start (and, optionally, strictly before max_visit_date)
  vis_date_res<-start_tbl %>%
    inner_join(cdm_tbl('visit_occurrence') %>% filter(visit_concept_id %in% c(9202L)), by='person_id') %>%
    filter(visit_start_date>!!study_start_date)
  if (restrict_to_max_visit_date) {
    vis_date_res<-vis_date_res %>% filter(visit_start_date<max_visit_date)
  }
  log_step('U2', vis_date_res)
  # U3: age >=12 and <21 at qualifying OP visit
  vis_age_res<-vis_date_res %>%
    mutate(age_mos=date_diff('month', birth_date, visit_start_date),
           age_years=date_diff('year', birth_date, visit_start_date)) %>%
    filter(age_years>=!!age_min, age_years<!!age_max)
  log_step('U3', vis_age_res)
  # U4: OP visit in 12 months strictly prior to qualifying visit
  op_visits<-cdm_tbl('visit_occurrence') %>%
    filter(visit_concept_id %in% c(9202L)) %>%
    select(person_id, second_visit_start_date=visit_start_date)
  w_op_vis_prior<-vis_age_res %>% rename(site=site.x) %>%
    inner_join(op_visits, by='person_id') %>%
    filter(second_visit_start_date<visit_start_date, second_visit_start_date>date_add('month', -12L, visit_start_date)) %>%
    distinct(person_id, visit_occurrence_id, visit_start_date, site, age_mos, age_years, provider_id)
  log_step('U4', w_op_vis_prior)
  # U5: BMI in 90 days prior to or on qualifying visit
  vis_w_bmi_prior<-w_op_vis_prior %>%
    inner_join(bmi_tbl, by='person_id') %>%
    filter(bmi_date<=visit_start_date, bmi_date>date_add('day', -90L, visit_start_date)) %>%
    filter(bmi>=8, bmi<=100) %>%
    group_by(person_id, visit_occurrence_id) %>%
    slice_max(bmi_date) %>%
    ungroup
  log_step('U5', vis_w_bmi_prior)
  # U6: BMI >=95th percentile; random qualifying visit = cohort entry
  vis_w_bmi_prior %>%
    mutate(effective_age_mos=case_when(age_mos>241~241, TRUE~age_mos)) %>%
    inner_join(cdm_tbl('person') %>% select(person_id, gender_concept_id), by=c('person_id')) %>%
    mutate(sex_cat = case_when(gender_concept_id == 8507L ~ 'Male',
                               gender_concept_id == 8532L ~ 'Female')) %>%
    select(-gender_concept_id) %>%
    inner_join(results_tbl('bmi_cdc_full_crosswalk'), by=c('sex_cat', 'effective_age_mos'='age_mos')) %>%
    filter(bmi>=p95) %>%
    group_by(person_id) %>%
    slice_sample(n=1) %>%
    rename(cohort_entry_date=visit_start_date, index_visit_occurrence_id=visit_occurrence_id,
           index_provider_id=provider_id) %>%
    rename(baseline_bmi_z_measurement_id=bmi_z_measurement_id, baseline_bmi_date=bmi_date, baseline_bmi_z=bmi_z,
           baseline_bmi_measurement_id=bmi_measurement_id, baseline_bmi_percentile=bmi_percentile, baseline_bmi=bmi,
           baseline_p95=p95, baseline_p85=p85) %>%
    mutate(drug_type=as.character(NA)) %>%
    output_tbl(tname('w_qual_bmi'))
  log_step('U6', results_tbl(tname('w_qual_bmi')))
  if (max_step<=6L) return(list(counts=counts, final_tbl_name=tname('w_qual_bmi')))
  # U7: no GLP-1 (any, incl. dulaglutide/exenatide/lixisenatide) in 365 days prior
  glp1_prior_exclude<-results_tbl(tname('w_qual_bmi')) %>%
    inner_join(results_tbl('glp_1_rx_all_expanded'), by='person_id') %>%
    filter(drug_exposure_start_date<cohort_entry_date, drug_exposure_start_date>date_add('day', -365L, cohort_entry_date)) %>%
    distinct(person_id)
  results_tbl(tname('w_qual_bmi')) %>%
    anti_join(glp1_prior_exclude, by='person_id') %>%
    output_tbl(tname('w_no_glp1_prior'))
  log_step('U7', results_tbl(tname('w_no_glp1_prior')))
  # U8: no other obesity pharmacotherapy in 90 days prior
  other_obesity_drugs_prior<-results_tbl(tname('w_no_glp1_prior')) %>%
    inner_join(cdm_tbl('drug_exposure'), by='person_id') %>%
    inner_join(load_codeset('obesity_drug_codes'), by=c('drug_concept_id'='concept_id')) %>%
    filter(drug_exposure_start_date<=cohort_entry_date, drug_exposure_start_date>date_add('day', -90L, cohort_entry_date)) %>%
    distinct(person_id)
  results_tbl(tname('w_no_glp1_prior')) %>%
    anti_join(other_obesity_drugs_prior, by='person_id') %>%
    output_tbl(tname('w_no_obesity_rx_prior'))
  log_step('U8', results_tbl(tname('w_no_obesity_rx_prior')))
  # U9: no prior bariatric surgery
  bariatric_exclude<-load_codeset('bariatric_procedures_annotated') %>% filter(exclude_from_treated=='yes')
  make_proc_history_flag(
    cohort=results_tbl(tname('w_no_obesity_rx_prior')),
    codeset=bariatric_exclude,
    flag_colname='bariatric_surgery_flag',
    days_before=10000L
  ) %>%
    filter(bariatric_surgery_flag==0) %>%
    select(-bariatric_surgery_flag) %>%
    output_tbl(tname('w_no_bariatric_px_prior'))
  log_step('U9', results_tbl(tname('w_no_bariatric_px_prior')))
  # U10: no T1D
  results_tbl(tname('w_no_bariatric_px_prior')) %>%
    get_diabetes_history_rev() %>%
    get_prediabetes_history_rev() %>%
    classify_diabetes(metformin_codeset=results_tbl('metformin_codeset_temp')) %>%
    filter(t1d_flag==0) %>% select(-t1d_flag, -diabetes_unsure_flag) %>%
    output_tbl(tname('w_no_t1d'))
  log_step('U10', results_tbl(tname('w_no_t1d')))
  # U11-U15: comorbidity exclusions (same codesets and order as the driver)
  excl<-list(
    list(step='U11', codeset='dx_pancreatitis',                 flag='pancreatitis_flag',                 out='w_no_pancreatitis'),
    list(step='U12', codeset='dx_mtc_men2',                     flag='mtc_men2_flag',                     out='w_no_mtcmen2'),
    list(step='U13', codeset='dx_hypothalamic_causes',          flag='hypothalamic_causes_flag',          out='w_no_hypothalamic_causes'),
    list(step='U14', codeset='dx_uncontrolled_thyroid_disease', flag='uncontrolled_thyroid_disease_flag', out='w_no_uncontrolled_thyroid_disease'),
    list(step='U15', codeset='dx_syndromic_obesity',            flag='syndromic_obesity_flag',            out='w_no_syndromic_obesity')
  )
  prev<-tname('w_no_t1d')
  for (e in excl) {
    results_tbl(prev) %>%
      make_dx_history_flag(cohort=., codeset=load_codeset(e$codeset), flag_colname=e$flag, days_before=10000L) %>%
      filter(!!sym(e$flag)==0) %>% select(-all_of(e$flag)) %>%
      output_tbl(tname(e$out))
    log_step(e$step, results_tbl(tname(e$out)))
    prev<-tname(e$out)
  }
  list(counts=counts, final_tbl_name=prev)
}



#' Treated patients in cohort_68 with >= min_after distinct GLP-1 (sema/lira/tirz)
#' prescription dates strictly after index and on or before day max_day.
#' get_persistent_ids(2L, 179L) reproduces treated_mult_ids.
get_persistent_ids<-function(min_after, max_day){
  results_tbl('cohort_68', results_tag=FALSE) %>% filter(cohort=='treated') %>%
    inner_join(results_tbl('glp_1_rx') %>% distinct(person_id, drug_exposure_start_date), by='person_id') %>%
    filter(date_diff('day', cohort_entry_date, drug_exposure_start_date)>0,
           date_diff('day', cohort_entry_date, drug_exposure_start_date)<=max_day) %>%
    group_by(person_id) %>% summarize(n_after=n(), .groups='drop') %>%
    filter(n_after>=min_after) %>%
    distinct(person_id)
}

#' Factor conversions applied before matching (identical to the
#' cohort_pre_match_mult block in the driver).
prep_pre_match<-function(data){
  data %>%
    mutate(index_year=as.factor(index_year)) %>%
    mutate(cohort=case_when(cohort=='treated'~1L, TRUE~0L)) %>%
    mutate(cohort=as.factor(cohort)) %>%
    mutate(obesity_class=as.factor(obesity_class)) %>%
    mutate(sex_cat=as.factor(sex_cat)) %>%
    mutate(eth_cat=as.factor(eth_cat)) %>%
    mutate(site=as.factor(site)) %>%
    mutate(op_util=as.factor(op_util), ip_util=as.factor(ip_util), ed_util=as.factor(ed_util)) %>%
    mutate(t2d_flag=as.factor(t2d_flag)) %>%
    mutate(unscaled_concurrent_risk_quintile=as.factor(unscaled_concurrent_risk_quintile)) %>%
    mutate(entry_age=as.factor(entry_age)) %>%
    mutate(insurance_class=as.factor(insurance_class)) %>%
    mutate(index_year_quarter=as.factor(index_year_quarter)) %>%
    mutate(gi_util=as.factor(gi_util)) %>%
    mutate(nutrition_util=as.factor(nutrition_util)) %>%
    mutate(endocrinology_util=as.factor(endocrinology_util)) %>%
    mutate(hypertension_flag=as.factor(hypertension_flag)) %>%
    mutate(prediabetes_flag=as.factor(prediabetes_flag)) %>%
    mutate(dyslipidemia_flag=as.factor(dyslipidemia_flag)) %>%
    mutate(nafld_flag=as.factor(nafld_flag)) %>%
    mutate(osa_flag=as.factor(osa_flag)) %>%
    mutate(pcos_flag=as.factor(pcos_flag)) %>%
    mutate(depression_flag=as.factor(depression_flag)) %>%
    mutate(anxiety_flag=as.factor(anxiety_flag)) %>%
    mutate(eating_disorder_flag=as.factor(eating_disorder_flag)) %>%
    mutate(other_obesity_drugs_flag=as.factor(other_obesity_drugs_flag)) %>%
    mutate(metformin_flag=as.factor(metformin_flag)) %>%
    mutate(other_glucose_lowering_agents_flag=as.factor(other_glucose_lowering_agents_flag)) %>%
    mutate(antihypertensives_flag=as.factor(antihypertensives_flag)) %>%
    mutate(systemic_corticosteroids_flag=as.factor(systemic_corticosteroids_flag))
}



