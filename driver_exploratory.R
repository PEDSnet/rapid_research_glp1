

# Attrition: treated cohort

## (A) Patients included in v61 with at least one in-person visit

in_person_visit_ids<-cdm_tbl('visit_occurrence') %>% 
  filter(visit_concept_id %in% c(9201L,2000000088L,2000000048L, 9202L,581399L, 9203L)) %>%
  distinct(person_id)

init_sum(cohort='(A) Patients in included in v61 with at least one in-person visit', persons=in_person_visit_ids %>% distinct_ct) %>% select(-'TRUE')


## (B) Of (A), Patients with valid birth date and sex
valid_date_and_sex<-cdm_tbl('person') %>% 
  inner_join(in_person_visit_ids, by='person_id') %>%
  filter(gender_concept_id %in% c(8507L, 8532L, 44814649L, 44814664L))

append_sum(cohort='(B) Of (A), patients with valid birth date and sex', persons=valid_date_and_sex %>% distinct_ct, 'TRUE'=TRUE)

semaglutide<-load_codeset('semaglutide_codeset')
liraglutide<-load_codeset('liraglutide_codeset')
dulaglutide<-load_codeset('dulaglutide')
exenatide<-load_codeset('exenatide_codeset')
tirzepatide<-load_codeset('tirzepatide')
lixisenatide<-load_codeset('lixisenatide')


semaglutide_rx<-cdm_tbl('drug_exposure') %>% 
  inner_join(semaglutide, by=c('drug_concept_id'='concept_id')) %>%
  mutate(drug_type='semaglutide')
liraglutide_rx<-cdm_tbl('drug_exposure') %>% 
  inner_join(liraglutide, by=c('drug_concept_id'='concept_id')) %>%
  mutate(drug_type='liraglutide')
dulaglutide_rx<-cdm_tbl('drug_exposure') %>% 
  inner_join(dulaglutide, by=c('drug_concept_id'='concept_id')) %>%
  mutate(drug_type='dulaglutide')
exenatide_rx<-cdm_tbl('drug_exposure') %>% 
  inner_join(exenatide, by=c('drug_concept_id'='concept_id')) %>%
  mutate(drug_type='exenatide')
tirzepatide_rx<-cdm_tbl('drug_exposure') %>% 
  inner_join(tirzepatide, by=c('drug_concept_id'='concept_id')) %>%
  mutate(drug_type='tirzepatide')
lixisenatide_rx<-cdm_tbl('drug_exposure') %>% 
  inner_join(lixisenatide, by=c('drug_concept_id'='concept_id')) %>%
  mutate(drug_type='lixisenatide')

semaglutide_rx %>% 
  dplyr::union_all(liraglutide_rx) %>%
  dplyr::union(dulaglutide_rx) %>%
  dplyr::union(exenatide_rx) %>%
  dplyr::union(tirzepatide_rx) %>%
  dplyr::union(lixisenatide_rx) %>%
  inner_join(valid_date_and_sex %>% dplyr::select(person_id, birth_date), by='person_id') %>%
  output_tbl('glp_1_rx_all_expanded')

## (C1) Of (B), patients treated (ever) with semaglutide
append_sum(cohort='(C1) Of (B), patients treated (ever) with semaglutide', persons=semaglutide_rx %>% distinct_ct, 'TRUE'=TRUE)
## (C2) Of (B), patients treated (ever) with liraglutide
append_sum(cohort='(C2) Of (B), patients treated (ever) with liraglutide', persons=liraglutide_rx %>% distinct_ct, 'TRUE'=TRUE)
## (C3) Of (B), patients treated (ever) with dulagtlutide
append_sum(cohort='(C3) Of (B), patients treated (ever) with dulaglutide', persons=dulaglutide_rx %>% distinct_ct, 'TRUE'=TRUE)
## (C4) Of (B), patients treated (ever) with exenatide
append_sum(cohort='(C4) Of (B), patients treated (ever) with exenatide', persons=exenatide_rx %>% distinct_ct, 'TRUE'=TRUE)
## (C5) Of (B), patients treated (ever) with tirzepatide
append_sum(cohort='(C5) Of (B), patients treated (ever) with tirzepatide', persons=tirzepatide_rx %>% distinct_ct, 'TRUE'=TRUE)
## (C6) Of (B), patients treated (ever) with lixisenatide
append_sum(cohort='(C6) Of (B), patients treated (ever) with lixisenatide', persons=lixisenatide_rx %>% distinct_ct, 'TRUE'=TRUE)
## (C) Of (B), patients treated with any GLP-1 RA (ever)
append_sum(cohort='(C) Of (B), patients treated with any GLP-1 RA (ever)', persons=results_tbl('glp_1_rx_all_expanded') %>% distinct_ct, 'TRUE'=TRUE)

## (D) Of (C), patients of age >=12 and <18 at date of earliest prescription
age_min=12
age_max=18
glp1_rx_earliest<-results_tbl('glp_1_rx_all_expanded') %>%
  group_by(person_id) %>%
  slice_min(drug_exposure_start_date, with_ties=FALSE) %>%
  ungroup %>%
  mutate(age_mos=date_diff('month', birth_date, drug_exposure_start_date),
         age_years=date_diff('year', birth_date, drug_exposure_start_date))  %>%
  filter(age_years>=age_min, age_years<age_max) %>%
  rename(cohort_entry_date=drug_exposure_start_date) %>% 
  output_tbl('glp1_rx_earliest_age_res')
append_sum(cohort='(D) Of (C), patients of age >=12 and <18 years at date of earliest treatment', persons=results_tbl('glp1_rx_earliest_age_res') %>% distinct_ct, 'TRUE'=TRUE)
## (E) Of (D), patients treated in 2019 or later: 
#hypothalamic causesX, uncontrolled thyroid diseaseX, pancreatitisX, mtc_men2X, t1d, 
#bariatric surgery, other weight loss drugsX
glp1_rx_year_res<-results_tbl('glp1_rx_earliest_age_res') %>%
  filter(cohort_entry_date>=as.Date('2019-12-01')) %>%
  output_tbl("glp1_rx_earliest_year_res")
append_sum(cohort='(E) Of (D), patients treated on or after 12/1/2019', persons=results_tbl('glp1_rx_earliest_year_res') %>% distinct_ct, 'TRUE'=TRUE)

## (F) Of (E), patients with no evidence of exclusions
cohort<-results_tbl('glp1_rx_earliest_year_res') %>% select(person_id, cohort_entry_date, drug_type, age_years, site)
cohort_diabetes_history<-cohort %>%
    get_diabetes_history_rev() %>%
    output_tbl('treated_cohort_diabetes_history')
cohort_prediabetes_history=get_prediabetes_history_rev(
  cohort=results_tbl('treated_cohort_diabetes_history'),
  hba1c_codeset=load_codeset("hba1c", 'cicc'),
  prediabetes_codeset=load_codeset('dx_prediabetes')
) %>% output_tbl('treated_cohort_prediabetes_history')

metformin_codeset_local<-read.csv('./specs/metformin.csv')
metformin_codeset<-metformin_codeset_local %>% select(concept_id) %>% output_tbl('metformin_codeset_temp')
bariatric_procedures_annotated<-load_codeset('bariatric_procedures_annotated')
#bariatric_control_codes<-bariatric_procedures_annotated %>% filter(control=='yes')
bariatric_exclude_from_treated<-bariatric_procedures_annotated %>% filter(exclude_from_treated=='yes')
results_tbl('treated_cohort_prediabetes_history') %>% mutate(cohort=1L) %>% 
  mutate(t1d_flag=as.integer(t1d_flag), t2d_flag=as.integer(t2d_flag)) %>% 
  classify_diabetes(metformin_codeset=results_tbl('metformin_codeset_temp')) %>%
  output_tbl('treated_cohort_classified_diabetes')

  cohort_cond_history<-
    make_dx_history_flag(
      cohort=results_tbl('treated_cohort_classified_diabetes'),
      codeset=load_codeset('dx_hypothalamic_causes'),
      flag_colname='hypothalamic_causes_flag'
    ) %>%
    make_dx_history_flag(
      cohort=.,
      codeset=load_codeset('dx_mtc_men2'),
      flag_colname='mtc_men2_flag'
    ) %>%
    make_dx_history_flag(
      cohort=.,
      codeset=load_codeset('dx_pancreatitis'),
      flag_colname='pancreatitis_flag'
    ) %>%
    make_dx_history_flag(
      cohort=.,
      codeset=load_codeset('dx_uncontrolled_thyroid_disease'),
      flag_colname='uncontrolled_thyroid_disease_flag'
    ) %>%
    make_drug_history_flag(
      cohort=.,
      codeset=load_codeset('drug_codes'),
      flag_colname='other_weight_loss_drugs_flag'
    ) %>%
    make_proc_history_flag(
      cohort=.,
      codeset=bariatric_exclude_from_treated,
      flag_colname='bariatric_surgery_flag'
    ) %>%
    output_tbl('treated_cohort_excl_vars')
  
  results_tbl('treated_cohort_excl_vars') %>%
        filter(other_weight_loss_drugs_flag==0,
               bariatric_surgery_flag==0,
               hypothalamic_causes_flag==0,
               uncontrolled_thyroid_disease_flag==0,
               pancreatitis_flag==0,
               mtc_men2_flag==0,
               t1d_flag==0) %>%
    output_tbl('treated_cohort_w_exclusions')
  append_sum(cohort='(F) Of (E), patients with no evidence of exclusions ', persons=results_tbl('treated_cohort_w_exclusions') %>% distinct_ct, 'TRUE'=TRUE)
  

## (G) Of (F), patients with at least one BMI measurement in the 3 months prior to index date
  bmi_cdc_crosswalk=read.csv('./specs/bmi_cdc_crosswalk.csv') %>%
    output_tbl('bmi_cdc_crosswalk')
  bmi_cdc_full_crosswalk<-read.csv('./specs/bmi_cdc_full_crosswalk.csv') %>%
    mutate(sex_cat=case_when(sex==1~"Male", TRUE~"Female"),
           age_mos=ceiling(agemos)) %>% filter(agemos!=240.0) %>% 
    select(sex_cat, age_mos, p95=P95, p85=P85) %>% 
    output_tbl('bmi_cdc_full_crosswalk')
  bmi_tbl<-cdm_tbl('measurement_anthro') %>% 
    filter(measurement_concept_id==2000000043L) %>%
    filter(!is.na(value_as_number), value_as_number>=-4, value_as_number<=8) %>% 
    mutate(bmi_measurement_id=as.integer(regexp_extract(value_source_value, '\\d+'))) %>% 
    select(bmi_z_measurement_id=measurement_id, person_id, bmi_date=measurement_date, bmi_z=value_as_number, bmi_measurement_id) %>%
    mutate(bmi_percentile=normal_cdf(0, 1, bmi_z)) %>%
    inner_join(cdm_tbl("measurement_anthro") %>% filter(measurement_concept_id==3038553L) %>% select(bmi_measurement_id=measurement_id, bmi=value_as_number), by='bmi_measurement_id')
  
  treated_bmis<-results_tbl('treated_cohort_w_exclusions') %>%
    select(person_id, cohort_entry_date, drug_type) %>% 
    inner_join(bmi_tbl, by='person_id') %>% 
    #inner_join(cdm_tbl('measurement_anthro'), by='person_id') %>%
    #compute_new() %>%
    #filter(measurement_concept_id==3038553L) %>%
    #filter(measurement_date<date_add('year', 3L, cohort_entry_date), measurement_date>date_add('year', -3L, cohort_entry_date)) %>% 
    filter(bmi_date<date_add('year', 3L, cohort_entry_date), bmi_date>date_add('year', -3L, cohort_entry_date)) %>% 
    rename(measurement_date=bmi_date)%>% 
    output_tbl('treated_bmis')
  
  treated_bmis_3_months_prior<-results_tbl('treated_bmis') %>%
    filter(measurement_date>date_add('month', -3L,cohort_entry_date), measurement_date<=cohort_entry_date) %>%
    #filter((bmi>10) & (bmi<100)) %>%
    output_tbl('treated_valid_bmis_3_months_prior')
  
  
  append_sum(cohort='(G) Of (F), patients with at least one BMI measurement in the 3 months prior to index date', persons=results_tbl('treated_valid_bmis_3_months_prior') %>% distinct_ct, 'TRUE'=TRUE)
  
## (H) Of (G), patients with at least one outpatient visit in the 12 months prior to index date
  op_visits<-cdm_tbl('visit_occurrence') %>% 
    filter(visit_concept_id %in% c(9202L,9203L))
  treated_w_bmi<-results_tbl('treated_valid_bmis_3_months_prior') %>% 
    group_by(person_id) %>% slice_max(measurement_date, with_ties=FALSE) %>%
    select(-bmi_z_measurement_id, bmi_measurement_id) %>% 
    rename(baseline_bmi=bmi, baseline_bmi_z=bmi_z, baseline_bmi_perc=bmi_percentile) %>%
    ungroup 
  treated_cohort<-treated_w_bmi %>%
    inner_join(op_visits, by='person_id') %>%
    filter(visit_start_date<cohort_entry_date, visit_start_date>date_add('year', -1L, cohort_entry_date)) %>% 
    distinct(person_id, cohort_entry_date, baseline_bmi, baseline_bmi_perc, baseline_bmi_z, drug_type) %>%
    output_tbl('treated_cohort_visit_pre')
  append_sum(cohort='(H) Of (G), patients with at least one outpatient visit in the 12 months prior to index date', persons=results_tbl('treated_cohort_visit_pre') %>% distinct_ct, 'TRUE'=TRUE)
## (I1) Of (H), patients with BMI observed within 12 week window of 52 weeks following index date
  treated_bmi_52_12<-get_followup_bmi(cohort=treated_cohort,
                                      bmi_tbl=bmi_tbl,
                                      endpoint_weeks=52,
                                      window_weeks=12)
  append_sum(cohort='(I1) Of (H), patients with BMI observed within 12 week window of 52 weeks following index date', persons=treated_bmi_52_12 %>% distinct_ct, 'TRUE'=TRUE)
## (J1) Of (I1), patients with BMI observed within 4 week window of 52 weeks following index date.
  treated_bmi_52_4<-get_followup_bmi(cohort=treated_cohort,
                                      bmi_tbl=bmi_tbl,
                                      endpoint_weeks=52,
                                      window_weeks=4)
  append_sum(cohort='(J1) Of (I1), patients with BMI observed within 4 week window of 52 weeks following index date', persons=treated_bmi_52_4 %>% distinct_ct, 'TRUE'=TRUE)
## (I2) Of (H), patients with BMI observed within 12 week window of 26 weeks following index date
  treated_bmi_26_12<-get_followup_bmi(cohort=treated_cohort,
                                      bmi_tbl=bmi_tbl,
                                      endpoint_weeks=26,
                                      window_weeks=12)
  append_sum(cohort='(I2) Of (H), patients with BMI observed within 12 week window of 26 weeks following index date', persons=treated_bmi_26_12 %>% distinct_ct, 'TRUE'=TRUE)
## (J2) Of (I2), patients with BMI observed within 4 week window of 26 weeks following index date.
  treated_bmi_26_4<-get_followup_bmi(cohort=treated_cohort,
                                     bmi_tbl=bmi_tbl,
                                     endpoint_weeks=26,
                                     window_weeks=4)
  append_sum(cohort='(J2) Of (I2), patients with BMI observed within 4 week window of 26 weeks following index date.', persons=treated_bmi_26_4 %>% distinct_ct, 'TRUE'=TRUE)
## (I3) Of (H), patients with BMI observed within 12 week window of 104 weeks following index date
  treated_bmi_104_12<-get_followup_bmi(cohort=treated_cohort,
                                      bmi_tbl=bmi_tbl,
                                      endpoint_weeks=104,
                                      window_weeks=12)
  append_sum(cohort='(I3) Of (H), patients with BMI observed within 12 week window of 104 weeks following index date', persons=treated_bmi_104_12 %>% distinct_ct, 'TRUE'=TRUE)
## (J3) Of (I3), patients with BMI observed within 4 week window of 104 weeks following index date.
  treated_bmi_104_4<-get_followup_bmi(cohort=treated_cohort,
                                     bmi_tbl=bmi_tbl,
                                     endpoint_weeks=104,
                                     window_weeks=4)
  append_sum(cohort='(J3) Of (I3), patients with BMI observed within 4 week window of 104 weeks following index date.', persons=treated_bmi_104_4 %>% distinct_ct, 'TRUE'=TRUE)

  step_log=config('_step_log')
  
  
  step_log %>% select(cohort, persons) %>%  output_tbl(name='exploratory_bmi_attrition')
  
#  ## try within 20 weeks of 52
#  get_followup_bmi(cohort=treated_cohort,
#                                      bmi_tbl=bmi_tbl,
#                                      endpoint_weeks=52,
#                                      window_weeks=20) %>% distinct_ct 
  
  
  ## Now repeat this for labs. Use cohort with BMI within 12 weeks of 52 weeks.
  treated_bmi_52_12 %>% output_tbl('treated_52wk_follow_up')
  # load codesets for labs/vitals
  hba1c<-load_codeset('hba1c') %>% select(concept_id)
  glucose<-load_codeset('glucose_fasting') %>% select(concept_id) %>% mutate(concept_id=as.integer(concept_id))
  glucose_any<-load_codeset('glucose') %>% select(concept_id) %>% mutate(concept_id=as.integer(concept_id))
  lipid_panel<-load_codeset("lab_lipid_panel") 
  total_cholesterol<-lipid_panel %>%  filter(category=='Total cholesterol') %>% select(concept_id)
  ldl_cholesterol<-lipid_panel %>%  filter(category=='LDL') %>% select(concept_id)
  hdl_cholesterol<-lipid_panel %>%  filter(category=='HDL') %>% select(concept_id)
  triglycerides<-load_codeset("triglycerides") %>% select(concept_id)
  alt<-load_codeset("lab_alanine_transaminase") %>% select(concept_id)
  diastolic_bp<-load_codeset('diastolic_bp')
  systolic_bp<-load_codeset('sys_bp')
  
  labs<-cdm_tbl('measurement_labs')
  vitals<-cdm_tbl('measurement_vitals')
  hba1c_tbl<-labs %>% inner_join(hba1c, by=c('measurement_concept_id'='concept_id'))
  glucose_tbl<-labs %>% inner_join(glucose, by=c('measurement_concept_id'='concept_id'))
  glucose_any_tbl<-labs %>% inner_join(glucose_any, by=c('measurement_concept_id'='concept_id'))
  total_cholesterol_tbl<-labs %>% inner_join(total_cholesterol, by=c('measurement_concept_id'='concept_id'))
  ldl_cholesterol_tbl<-labs %>% inner_join(ldl_cholesterol, by=c('measurement_concept_id'='concept_id'))
  hdl_cholesterol_tbl<-labs %>% inner_join(hdl_cholesterol, by=c('measurement_concept_id'='concept_id'))
  triglycerides_tbl<-labs %>% inner_join(triglycerides, by=c('measurement_concept_id'='concept_id'))
  alt_tbl<-labs %>% inner_join(alt, by=c('measurement_concept_id'='concept_id'))
  diastolic_bp_tbl<-vitals %>% inner_join(diastolic_bp, by=c('measurement_concept_id'='concept_id'))
  systolic_bp_tbl<-vitals %>% inner_join(systolic_bp, by=c('measurement_concept_id'='concept_id'))
  
  cohort<-results_tbl('treated_52wk_follow_up')
  init_sum(cohort='(A) Patients meeting inclusion criteria (including BMI within 12 weeks of 52 week endpoint)', persons=cohort %>% distinct_ct) 
  hba1c_baseline<-get_baseline_lab(cohort, hba1c_tbl, "hba1c")
  append_sum(cohort='(B1) Of (A), patients with HbA1C observed within 12 weeks prior to index date', persons=hba1c_baseline %>% distinct_ct, 'TRUE'=TRUE)
  hba1c_1yr <- get_followup_lab(hba1c_baseline, hba1c_tbl, "hba1c", 52L, 12L)
  append_sum(cohort='(B2) Of (B1), patients with HbA1C observed within 12 weeks of 52 week endpoint', persons=hba1c_1yr %>% distinct_ct, 'TRUE'=TRUE)
  
  glucose_baseline<-get_baseline_lab(cohort, glucose_tbl, "glucose")
  append_sum(cohort='(C1) Of (A), patients with fasting glucose observed within 12 weeks prior to index date', persons=glucose_baseline %>% distinct_ct, 'TRUE'=TRUE)
  glucose_1yr <- get_followup_lab(glucose_baseline, glucose_tbl, "glucose", 52L, 12L)
  append_sum(cohort='(C2) Of (C1), patients with fasting glucose observed within 12 weeks of 52 week endpoint', persons=glucose_1yr %>% distinct_ct, 'TRUE'=TRUE)
  
  glucose_any_baseline<-get_baseline_lab(cohort, glucose_any_tbl, "any_glucose")
  append_sum(cohort='(C1\') Of (A), patients with any glucose  observed within 12 weeks prior to index date', persons=glucose_any_baseline %>% distinct_ct, 'TRUE'=TRUE)
  glucose_any_1yr <- get_followup_lab(glucose_any_baseline, glucose_any_tbl, "any_glucose", 52L, 12L)
  append_sum(cohort='(C2\') Of (C1\'), patients with any glucose observed within 12 weeks of 52 week endpoint', persons=glucose_any_1yr %>% distinct_ct, 'TRUE'=TRUE)
  
  total_cholesterol_baseline<-get_baseline_lab(cohort, total_cholesterol_tbl, "total_cholesterol")
  append_sum(cohort='(D1) Of (A), patients with total cholesterol observed within 12 weeks prior to index date', persons=total_cholesterol_baseline %>% distinct_ct, 'TRUE'=TRUE)
  total_cholesterol_1yr <- get_followup_lab(total_cholesterol_baseline, total_cholesterol_tbl, "total_cholesterol", 52L, 12L)
  append_sum(cohort='(D2) Of (D1), patients with total cholesterol observed within 12 weeks of 52 week endpoint', persons=total_cholesterol_1yr %>% distinct_ct, 'TRUE'=TRUE)
  
  ldl_cholesterol_baseline<-get_baseline_lab(cohort, ldl_cholesterol_tbl, "ldl_cholesterol")
  append_sum(cohort='(E1) Of (A), patients with LDL cholesterol observed within 12 weeks prior to index date', persons=ldl_cholesterol_baseline %>% distinct_ct, 'TRUE'=TRUE)
  ldl_cholesterol_1yr <- get_followup_lab(ldl_cholesterol_baseline, ldl_cholesterol_tbl, "ldl_cholesterol", 52L, 12L)
  append_sum(cohort='(E2) Of (E1), patients with LDL cholesterol observed within 12 weeks of 52 week endpoint', persons=ldl_cholesterol_1yr %>% distinct_ct, 'TRUE'=TRUE)
  
  hdl_cholesterol_baseline<-get_baseline_lab(cohort, hdl_cholesterol_tbl, "hdl_cholesterol")
  append_sum(cohort='(F1) Of (A), patients with HDL cholesterol observed within 12 weeks prior to index date', persons=hdl_cholesterol_baseline %>% distinct_ct, 'TRUE'=TRUE)
  hdl_cholesterol_1yr <- get_followup_lab(hdl_cholesterol_baseline, hdl_cholesterol_tbl, "hdl_cholesterol", 52L, 12L)
  append_sum(cohort='(F2) Of (F1), patients with HDL cholesterol observed within 12 weeks of 52 week endpoint', persons=hdl_cholesterol_1yr %>% distinct_ct, 'TRUE'=TRUE)
  
  triglycerides_baseline<-get_baseline_lab(cohort, triglycerides_tbl, "triglycerides")
  append_sum(cohort='(G1) Of (A), patients with triglycerides observed within 12 weeks prior to index date', persons=triglycerides_baseline %>% distinct_ct, 'TRUE'=TRUE)
  triglycerides_1yr <- get_followup_lab(triglycerides_baseline, triglycerides_tbl, "triglycerides", 52L, 12L)
  append_sum(cohort='(G2) Of (G1), patients with triglycerides observed within 12 weeks of 52 week endpoint', persons=triglycerides_1yr %>% distinct_ct, 'TRUE'=TRUE)
  
  
  alt_baseline<-get_baseline_lab(cohort, alt_tbl, "ALT")
  append_sum(cohort='(H1) Of (A), patients with ALT observed within 12 weeks prior to index date', persons=alt_baseline %>% distinct_ct, 'TRUE'=TRUE)
  alt_1yr <- get_followup_lab(alt_baseline, alt_tbl, "ALT", 52L, 12L)
  append_sum(cohort='(H2) Of (H1), patients with ALT observed within 12 weeks of 52 week endpoint', persons=alt_1yr %>% distinct_ct, 'TRUE'=TRUE)
  
  systolic_bp_baseline<-get_baseline_lab(cohort, systolic_bp_tbl, "systolic_bp")
  append_sum(cohort='(I1) Of (A), patients with systolic BP observed within 12 weeks prior to index date', persons=systolic_bp_baseline %>% distinct_ct, 'TRUE'=TRUE)
  systolic_bp_1yr <- get_followup_lab(systolic_bp_baseline, systolic_bp_tbl, "systolic_bp", 52L, 12L)
  append_sum(cohort='(I2) Of (I1), patients with systolic BP observed within 12 weeks of 52 week endpoint', persons=systolic_bp_1yr %>% distinct_ct, 'TRUE'=TRUE)
  
  diastolic_bp_baseline<-get_baseline_lab(cohort, diastolic_bp_tbl, "diastolic_bp")
  append_sum(cohort='(J1) Of (A), patients with diastolic BP observed within 12 weeks prior to index date', persons=diastolic_bp_baseline %>% distinct_ct, 'TRUE'=TRUE)
  diastolic_bp_1yr <- get_followup_lab(diastolic_bp_baseline, diastolic_bp_tbl, "diastolic_bp", 52L, 12L)
  append_sum(cohort='(J2) Of (J1), patients with diastolic BP observed within 12 weeks of 52 week endpoint', persons=diastolic_bp_1yr %>% distinct_ct, 'TRUE'=TRUE)
  
  step_log=config('_step_log')
  
  
  step_log %>% select(cohort, persons) %>%  output_tbl(name='exploratory_labs_attrition')
