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

classify_diabetes<-function(cohort, metformin_codeset=load_codeset('metformin', col_types='cicc')){
  cohort_metformin_flag_ever<-cohort %>%
    inner_join(cdm_tbl('drug_exposure'), by=c('person_id')) %>%
    inner_join(metformin_codeset, by=c('drug_concept_id'='concept_id')) %>%
    distinct(person_id) %>%
    mutate(metformin_flag=1L)# %>%
  #compute_new()
  
  cohort %>% 
    left_join(cohort_metformin_flag_ever, by='person_id') %>%
    mutate(metformin_flag=case_when(is.na(metformin_flag)~0L, TRUE~metformin_flag)) %>%
    mutate(t1d_flag=as.integer(t1d_flag), t2d_flag=as.integer(t2d_flag), max_hba1c=as.numeric(max_hba1c)) %>% 
    mutate(t1d_flag=case_when(metformin_flag==1 | cohort==1~0, 
                              hba1c_flag=='diabetes' & t2d_flag==0 & metformin_flag==0 & cohort!=1~1,
                              TRUE~t1d_flag)) %>%
    mutate(t2d_flag=case_when((t1d_flag==1)~0, t1d_flag==0 & hba1c_flag=='diabetes' & (metformin_flag==1 | cohort==1)~1, TRUE~t2d_flag)) #%>%
  #compute_new()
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