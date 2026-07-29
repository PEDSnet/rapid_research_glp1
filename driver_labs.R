### GLOBAL SETTINGS ###
STUDY_START_DATE=as.Date("2022-12-01")
AGE_MIN=12
AGE_MAX=21
LAB_WEEKS_WINDOW=12L

## load codesets and tables

hba1c<-load_codeset('hba1c') %>% select(concept_id) %>% mutate(concept_id=as.integer(concept_id))
#glucose<-load_codeset('glucose_fasting') %>% select(concept_id) %>% mutate(concept_id=as.integer(concept_id))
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
hba1c_tbl<-labs %>% inner_join(hba1c, by=c('measurement_concept_id'='concept_id')) %>%
  mutate(hba1c_date=measurement_date) %>% filter(!is.na(value_as_number), value_as_number<25, value_as_number>2)
#glucose_tbl<-labs %>% inner_join(glucose, by=c('measurement_concept_id'='concept_id'))%>%
#  mutate(hba1c_date=measurement_date)
glucose_any_tbl<-labs %>% inner_join(glucose_any, by=c('measurement_concept_id'='concept_id'))%>%
  mutate(glucose_date=measurement_date)%>% filter(!is.na(value_as_number), value_as_number<2000, value_as_number>10)
total_cholesterol_tbl<-labs %>% inner_join(total_cholesterol, by=c('measurement_concept_id'='concept_id'))%>%
  mutate(total_cholesterol_date=measurement_date)%>% filter(!is.na(value_as_number), value_as_number<1500, value_as_number>25)
ldl_cholesterol_tbl<-labs %>% inner_join(ldl_cholesterol, by=c('measurement_concept_id'='concept_id'))%>%
  mutate(ldl_cholesterol_date=measurement_date)%>% filter(!is.na(value_as_number), value_as_number<1200, value_as_number>5)
hdl_cholesterol_tbl<-labs %>% inner_join(hdl_cholesterol, by=c('measurement_concept_id'='concept_id'))%>%
  mutate(hdl_cholesterol_date=measurement_date)%>% filter(!is.na(value_as_number), value_as_number<250, value_as_number>1)
triglycerides_tbl<-labs %>% inner_join(triglycerides, by=c('measurement_concept_id'='concept_id'))%>%
  mutate(triglycerides_date=measurement_date)%>% filter(!is.na(value_as_number), value_as_number<10000, value_as_number>10)
alt_tbl<-labs %>% inner_join(alt, by=c('measurement_concept_id'='concept_id'))%>%
  mutate(alt_date=measurement_date)%>% filter(!is.na(value_as_number), value_as_number<20000, value_as_number>1)
diastolic_bp_tbl<-vitals %>% inner_join(diastolic_bp, by=c('measurement_concept_id'='concept_id'))%>%
  mutate(dbp_date=measurement_date)%>% filter(!is.na(value_as_number), value_as_number<300, value_as_number>40)
systolic_bp_tbl<-vitals %>% inner_join(systolic_bp, by=c('measurement_concept_id'='concept_id'))%>%
  mutate(sbp_date=measurement_date)%>% filter(!is.na(value_as_number), value_as_number<200, value_as_number>10)



## Treated

## start attrition after T4

start_cohort_treated<-results_tbl('treated_w_no_syndromic_obesity')
init_sum(cohort='(T15) Of (T14), patients with no history of syndromic obesity', persons=start_cohort_treated %>% distinct_ct) %>% select(-'TRUE')


treated_w_hba1c_prior<-start_cohort_treated %>% 
  inner_join(hba1c_tbl %>%
               select(person_id, hba1c_date, value_as_number) %>%
               filter(!is.na(value_as_number))
             , by='person_id') %>%
  filter(hba1c_date<=cohort_entry_date, hba1c_date>date_add('day', -90L, cohort_entry_date)) %>%
  group_by(person_id) %>% 
  slice_max(hba1c_date, with_ties=FALSE) %>%
  ungroup %>%
  output_tbl('treated_w_hba1c_prior')
append_sum(cohort='(HbA1c-T1) Of (T15), patients with HbA1c measurement in the 90 days prior to or on index date', 
           persons=results_tbl('treated_w_hba1c_prior') %>% distinct_ct, 'TRUE'=TRUE)

treated_w_glucose_prior<-start_cohort_treated %>% 
  inner_join(glucose_any_tbl%>%
               select(person_id, glucose_date, value_as_number) %>%
               filter(!is.na(value_as_number)), by='person_id') %>%
  filter(glucose_date<=cohort_entry_date, glucose_date>date_add('day', -90L, cohort_entry_date)) %>%
  group_by(person_id) %>% 
  slice_max(glucose_date, with_ties=FALSE) %>%
  ungroup %>%
  output_tbl('treated_w_glucose_prior')
append_sum(cohort='(Glucose-T1) Of (T15), patients with glucose measurement in the 90 days prior to or on index date', 
           persons=results_tbl('treated_w_glucose_prior') %>% distinct_ct, 'TRUE'=TRUE)

treated_w_total_cholesterol_prior<-start_cohort_treated %>% 
  inner_join(total_cholesterol_tbl%>%
               select(person_id, total_cholesterol_date, value_as_number) %>%
               filter(!is.na(value_as_number)), by='person_id') %>%
  filter(total_cholesterol_date<=cohort_entry_date, total_cholesterol_date>date_add('day', -90L, cohort_entry_date)) %>%
  group_by(person_id) %>% 
  slice_max(total_cholesterol_date, with_ties=FALSE) %>%
  ungroup %>%
  output_tbl('treated_w_total_cholesterol_prior')
append_sum(cohort='(Total cholesterol-T1) Of (T15), patients with total cholesterol measurement in the 90 days prior to or on index date', 
           persons=results_tbl('treated_w_total_cholesterol_prior') %>% distinct_ct, 'TRUE'=TRUE)

treated_w_ldl_cholesterol_prior<-start_cohort_treated %>% 
  inner_join(ldl_cholesterol_tbl%>%
               select(person_id, ldl_cholesterol_date, value_as_number) %>%
               filter(!is.na(value_as_number)), by='person_id') %>%
  filter(ldl_cholesterol_date<=cohort_entry_date, ldl_cholesterol_date>date_add('day', -90L, cohort_entry_date)) %>%
  group_by(person_id) %>% 
  slice_max(ldl_cholesterol_date, with_ties=FALSE) %>%
  ungroup %>%
  output_tbl('treated_w_ldl_cholesterol_prior')
append_sum(cohort='(LDL cholesterol-T1) Of (T15), patients with LDL cholesterol measurement in the 90 days prior to or on index date', 
           persons=results_tbl('treated_w_ldl_cholesterol_prior') %>% distinct_ct, 'TRUE'=TRUE)

treated_w_hdl_cholesterol_prior<-start_cohort_treated %>% 
  inner_join(hdl_cholesterol_tbl%>%
               select(person_id, hdl_cholesterol_date, value_as_number) %>%
               filter(!is.na(value_as_number)), by='person_id') %>%
  filter(hdl_cholesterol_date<=cohort_entry_date, hdl_cholesterol_date>date_add('day', -90L, cohort_entry_date)) %>%
  group_by(person_id) %>% 
  slice_max(hdl_cholesterol_date, with_ties=FALSE) %>%
  ungroup %>%
  output_tbl('treated_w_hdl_cholesterol_prior')
append_sum(cohort='(HDL cholesterol-T1) Of (T15), patients with HDL cholesterol measurement in the 90 days prior to or on index date', 
           persons=results_tbl('treated_w_hdl_cholesterol_prior') %>% distinct_ct, 'TRUE'=TRUE)

treated_w_triglycerides_prior<-start_cohort_treated %>% 
  inner_join(triglycerides_tbl%>%
               select(person_id, triglycerides_date, value_as_number) %>%
               filter(!is.na(value_as_number)), by='person_id') %>%
  filter(triglycerides_date<=cohort_entry_date, triglycerides_date>date_add('day', -90L, cohort_entry_date)) %>%
  group_by(person_id) %>% 
  slice_max(triglycerides_date, with_ties=FALSE) %>%
  ungroup %>%
  output_tbl('treated_w_triglycerides_prior')
append_sum(cohort='(Triglycerides-T1) Of (T15), patients with triglycerides measurement in the 90 days prior to or on index date', 
           persons=results_tbl('treated_w_triglycerides_prior') %>% distinct_ct, 'TRUE'=TRUE)

treated_w_alt_prior<-start_cohort_treated %>% 
  inner_join(alt_tbl%>%
               select(person_id, alt_date, value_as_number) %>%
               filter(!is.na(value_as_number)), by='person_id') %>%
  filter(alt_date<=cohort_entry_date, alt_date>date_add('day', -90L, cohort_entry_date)) %>%
  group_by(person_id) %>% 
  slice_max(alt_date, with_ties=FALSE) %>%
  ungroup %>%
  output_tbl('treated_w_alt_prior')
append_sum(cohort='(ALT-T1) Of (T15), patients with ALT measurement in the 90 days prior to or on index date', 
           persons=results_tbl('treated_w_alt_prior') %>% distinct_ct, 'TRUE'=TRUE)

treated_w_dbp_prior<-start_cohort_treated %>% 
  inner_join(diastolic_bp_tbl%>%
               select(person_id, dbp_date, value_as_number) %>%
               filter(!is.na(value_as_number)), by='person_id') %>%
  filter(dbp_date<=cohort_entry_date, dbp_date>date_add('day', -90L, cohort_entry_date)) %>%
  group_by(person_id) %>% 
  slice_max(dbp_date, with_ties=FALSE) %>%
  ungroup %>%
  output_tbl('treated_w_dbp_prior')
append_sum(cohort='(Diastolic BP-T1) Of (T15), patients with diastolic BP measurement in the 90 days prior to or on index date', 
           persons=results_tbl('treated_w_dbp_prior') %>% distinct_ct, 'TRUE'=TRUE)

treated_w_sbp_prior<-start_cohort_treated %>% 
  inner_join(systolic_bp_tbl%>%
               select(person_id, sbp_date, value_as_number) %>%
               filter(!is.na(value_as_number)), by='person_id') %>%
  filter(sbp_date<=cohort_entry_date, sbp_date>date_add('day', -90L, cohort_entry_date)) %>%
  group_by(person_id) %>% 
  slice_max(sbp_date, with_ties=FALSE) %>%
  ungroup %>%
  output_tbl('treated_w_sbp_prior')
append_sum(cohort='(Systolic BP-T1) Of (T15), patients with systolic BP measurement in the 90 days prior to or on index date', 
           persons=results_tbl('treated_w_sbp_prior') %>% distinct_ct, 'TRUE'=TRUE)

### now get follow-up labs
treated_hba1c_68_12<-results_tbl('treated_w_hba1c_prior') %>%
  select(person_id, cohort_entry_date, drug_type, site, age_mos, age_years, 
         index_visit_occurrence_id, index_provider_id, bmi_z_measurement_id, bmi_date, 
         bmi_z, bmi_measurement_id, bmi_percentile, bmi, effective_age_mos,
         sex_cat, p95, p85, t2d_flag, t1d_dx_date_count, t2d_dx_date_count,
         max_hba1c, hba1c_flag, prediabetes_flag, metformin_flag, 
         hba1c_date, baseline_hba1c=value_as_number) %>%
  get_followup_lab(cohort=., 
                   hba1c_tbl  %>% 
                     select(person_id, hba1c_date, value_as_number)%>% 
                     rename(measurement_date=hba1c_date) %>%
                     filter(!is.na(value_as_number)),
                   "hba1c", 68L, 12L) %>% output_tbl('treated_final_hba1c')
append_sum(cohort='(HbA1c-T2) Of (HbA1c-T1), patients with follow-up HbA1c available within 12 weeks of 68 weeks', 
           persons=results_tbl('treated_final_hba1c') %>% distinct_ct, 'TRUE'=TRUE)


treated_glucose_68_12<-results_tbl('treated_w_glucose_prior') %>%
  select(person_id, cohort_entry_date, drug_type, site, age_mos, age_years, 
         index_visit_occurrence_id, index_provider_id, bmi_z_measurement_id, bmi_date, 
         bmi_z, bmi_measurement_id, bmi_percentile, bmi, effective_age_mos,
         sex_cat, p95, p85, t2d_flag, t1d_dx_date_count, t2d_dx_date_count,
         max_hba1c, hba1c_flag, prediabetes_flag, metformin_flag, 
         glucose_date, baseline_glucose=value_as_number) %>%
  get_followup_lab(cohort=., 
                   glucose_any_tbl  %>% 
                     select(person_id, glucose_date, value_as_number)%>% 
                     rename(measurement_date=glucose_date) %>%
                     filter(!is.na(value_as_number)),
                   "glucose", 68L, 12L) %>% output_tbl('treated_final_glucose')
append_sum(cohort='(Glucose-T2) Of (Glucose-T1), patients with follow-up glucose available within 12 weeks of 68 weeks', 
           persons=results_tbl('treated_final_glucose') %>% distinct_ct, 'TRUE'=TRUE)


treated_total_cholesterol_68_12<-results_tbl('treated_w_total_cholesterol_prior') %>%
  select(person_id, cohort_entry_date, drug_type, site, age_mos, age_years, 
         index_visit_occurrence_id, index_provider_id, bmi_z_measurement_id, bmi_date, 
         bmi_z, bmi_measurement_id, bmi_percentile, bmi, effective_age_mos,
         sex_cat, p95, p85, t2d_flag, t1d_dx_date_count, t2d_dx_date_count,
         max_hba1c, hba1c_flag, prediabetes_flag, metformin_flag, 
         total_cholesterol_date, baseline_total_cholesterol=value_as_number) %>%
  get_followup_lab(cohort=., 
                   total_cholesterol_tbl  %>% 
                     select(person_id, total_cholesterol_date, value_as_number)%>% 
                     rename(measurement_date=total_cholesterol_date) %>%
                     filter(!is.na(value_as_number)),
                   "total_cholesterol", 68L, 12L) %>% output_tbl('treated_final_total_cholesterol')
append_sum(cohort='(Total cholesterol-T2) Of (Total cholesterol-T1), patients with follow-up total cholesterol available within 12 weeks of 68 weeks', 
           persons=results_tbl('treated_final_total_cholesterol') %>% distinct_ct, 'TRUE'=TRUE)


treated_ldl_cholesterol_68_12<-results_tbl('treated_w_ldl_cholesterol_prior') %>%
  select(person_id, cohort_entry_date, drug_type, site, age_mos, age_years, 
         index_visit_occurrence_id, index_provider_id, bmi_z_measurement_id, bmi_date, 
         bmi_z, bmi_measurement_id, bmi_percentile, bmi, effective_age_mos,
         sex_cat, p95, p85, t2d_flag, t1d_dx_date_count, t2d_dx_date_count,
         max_hba1c, hba1c_flag, prediabetes_flag, metformin_flag, 
         ldl_cholesterol_date, baseline_ldl_cholesterol=value_as_number) %>%
  get_followup_lab(cohort=., 
                   ldl_cholesterol_tbl  %>% 
                     select(person_id, ldl_cholesterol_date, value_as_number)%>% 
                     rename(measurement_date=ldl_cholesterol_date) %>%
                     filter(!is.na(value_as_number)),
                   "ldl_cholesterol", 68L, 12L) %>% output_tbl('treated_final_ldl_cholesterol')
append_sum(cohort='(LDL cholesterol-T2) Of (LDL cholesterol-T1), patients with follow-up LDL cholesterol available within 12 weeks of 68 weeks', 
           persons=results_tbl('treated_final_ldl_cholesterol') %>% distinct_ct, 'TRUE'=TRUE)


treated_hdl_cholesterol_68_12<-results_tbl('treated_w_hdl_cholesterol_prior') %>%
  select(person_id, cohort_entry_date, drug_type, site, age_mos, age_years, 
         index_visit_occurrence_id, index_provider_id, bmi_z_measurement_id, bmi_date, 
         bmi_z, bmi_measurement_id, bmi_percentile, bmi, effective_age_mos,
         sex_cat, p95, p85, t2d_flag, t1d_dx_date_count, t2d_dx_date_count,
         max_hba1c, hba1c_flag, prediabetes_flag, metformin_flag, 
         hdl_cholesterol_date, baseline_hdl_cholesterol=value_as_number) %>%
  get_followup_lab(cohort=., 
                   hdl_cholesterol_tbl  %>% 
                     select(person_id, hdl_cholesterol_date, value_as_number)%>% 
                     rename(measurement_date=hdl_cholesterol_date) %>%
                     filter(!is.na(value_as_number)),
                   "hdl_cholesterol", 68L, 12L) %>% output_tbl('treated_final_hdl_cholesterol')
append_sum(cohort='(HDL cholesterol-T2) Of (HDL cholesterol-T1), patients with follow-up HDL cholesterol available within 12 weeks of 68 weeks', 
           persons=results_tbl('treated_final_hdl_cholesterol') %>% distinct_ct, 'TRUE'=TRUE)


treated_triglycerides_68_12<-results_tbl('treated_w_triglycerides_prior') %>%
  select(person_id, cohort_entry_date, drug_type, site, age_mos, age_years, 
         index_visit_occurrence_id, index_provider_id, bmi_z_measurement_id, bmi_date, 
         bmi_z, bmi_measurement_id, bmi_percentile, bmi, effective_age_mos,
         sex_cat, p95, p85, t2d_flag, t1d_dx_date_count, t2d_dx_date_count,
         max_hba1c, hba1c_flag, prediabetes_flag, metformin_flag, 
         triglycerides_date, baseline_triglycerides=value_as_number) %>%
  get_followup_lab(cohort=., 
                   triglycerides_tbl  %>% 
                     select(person_id, triglycerides_date, value_as_number)%>% 
                     rename(measurement_date=triglycerides_date) %>%
                     filter(!is.na(value_as_number)),
                   "triglycerides", 68L, 12L) %>% output_tbl('treated_final_triglycerides')
append_sum(cohort='(Triglycerides-T2) Of (Triglycerides-T1), patients with follow-up triglycerides available within 12 weeks of 68 weeks', 
           persons=results_tbl('treated_final_triglycerides') %>% distinct_ct, 'TRUE'=TRUE)


treated_alt_68_12<-results_tbl('treated_w_alt_prior') %>%
  select(person_id, cohort_entry_date, drug_type, site, age_mos, age_years, 
         index_visit_occurrence_id, index_provider_id, bmi_z_measurement_id, bmi_date, 
         bmi_z, bmi_measurement_id, bmi_percentile, bmi, effective_age_mos,
         sex_cat, p95, p85, t2d_flag, t1d_dx_date_count, t2d_dx_date_count,
         max_hba1c, hba1c_flag, prediabetes_flag, metformin_flag, 
         alt_date, baseline_alt=value_as_number) %>%
  get_followup_lab(cohort=., 
                   alt_tbl  %>% 
                     select(person_id, alt_date, value_as_number)%>% 
                     rename(measurement_date=alt_date) %>%
                     filter(!is.na(value_as_number)),
                   "alt", 68L, 12L) %>% output_tbl('treated_final_alt')
append_sum(cohort='(ALT-T2) Of (ALT-T1), patients with follow-up ALT available within 12 weeks of 68 weeks', 
           persons=results_tbl('treated_final_alt') %>% distinct_ct, 'TRUE'=TRUE)


treated_dbp_68_12<-results_tbl('treated_w_dbp_prior') %>%
  select(person_id, cohort_entry_date, drug_type, site, age_mos, age_years, 
         index_visit_occurrence_id, index_provider_id, bmi_z_measurement_id, bmi_date, 
         bmi_z, bmi_measurement_id, bmi_percentile, bmi, effective_age_mos,
         sex_cat, p95, p85, t2d_flag, t1d_dx_date_count, t2d_dx_date_count,
         max_hba1c, hba1c_flag, prediabetes_flag, metformin_flag, 
         dbp_date, baseline_dbp=value_as_number) %>%
  get_followup_lab(cohort=., 
                   diastolic_bp_tbl  %>% 
                     select(person_id, dbp_date, value_as_number)%>% 
                     rename(measurement_date=dbp_date) %>%
                     filter(!is.na(value_as_number)),
                   "dbp", 68L, 12L) %>% output_tbl('treated_final_dbp')
append_sum(cohort='(Diastolic BP-T2) Of (Diastolic BP-T1), patients with follow-up diastolic BP available within 12 weeks of 68 weeks', 
           persons=results_tbl('treated_final_dbp') %>% distinct_ct, 'TRUE'=TRUE)

treated_sbp_68_12<-results_tbl('treated_w_sbp_prior') %>%
  select(person_id, cohort_entry_date, drug_type, site, age_mos, age_years, 
         index_visit_occurrence_id, index_provider_id, bmi_z_measurement_id, bmi_date, 
         bmi_z, bmi_measurement_id, bmi_percentile, bmi, effective_age_mos,
         sex_cat, p95, p85, t2d_flag, t1d_dx_date_count, t2d_dx_date_count,
         max_hba1c, hba1c_flag, prediabetes_flag, metformin_flag, 
         sbp_date, baseline_sbp=value_as_number) %>%
  get_followup_lab(cohort=., 
                   systolic_bp_tbl  %>% 
                     select(person_id, sbp_date, value_as_number)%>% 
                     rename(measurement_date=sbp_date) %>%
                     filter(!is.na(value_as_number)),
                   "sbp", 68L, 12L) %>% output_tbl('treated_final_sbp')
append_sum(cohort='(Systolic BP-T2) Of (Systolic BP-T1), patients with follow-up systolic BP available within 12 weeks of 68 weeks', 
           persons=results_tbl('treated_final_sbp') %>% distinct_ct, 'TRUE'=TRUE)


### Now untreated

start_cohort_untreated<-results_tbl('untreated_w_no_syndromic_obesity')
append_sum(cohort='(U15) Of (U14), patients with no history of syndromic obesity', persons=start_cohort_untreated %>% distinct_ct, 'TRUE'=TRUE)


untreated_w_hba1c_prior<-start_cohort_untreated %>% 
  inner_join(hba1c_tbl %>%
               select(person_id, hba1c_date, value_as_number) %>%
               filter(!is.na(value_as_number))
             , by='person_id') %>%
  filter(hba1c_date<=cohort_entry_date, hba1c_date>date_add('day', -90L, cohort_entry_date)) %>%
  group_by(person_id) %>% 
  slice_max(hba1c_date, with_ties=FALSE) %>%
  ungroup %>%
  output_tbl('untreated_w_hba1c_prior')
append_sum(cohort='(HbA1c-U1) Of (T15), patients with HbA1c measurement in the 90 days prior to or on index date', 
           persons=results_tbl('untreated_w_hba1c_prior') %>% distinct_ct, 'TRUE'=TRUE)

untreated_w_glucose_prior<-start_cohort_untreated %>% 
  inner_join(glucose_any_tbl%>%
               select(person_id, glucose_date, value_as_number) %>%
               filter(!is.na(value_as_number)), by='person_id') %>%
  filter(glucose_date<=cohort_entry_date, glucose_date>date_add('day', -90L, cohort_entry_date)) %>%
  group_by(person_id) %>% 
  slice_max(glucose_date, with_ties=FALSE) %>%
  ungroup %>%
  output_tbl('untreated_w_glucose_prior')
append_sum(cohort='(Glucose-U1) Of (T15), patients with glucose measurement in the 90 days prior to or on index date', 
           persons=results_tbl('untreated_w_glucose_prior') %>% distinct_ct, 'TRUE'=TRUE)

untreated_w_total_cholesterol_prior<-start_cohort_untreated %>% 
  inner_join(total_cholesterol_tbl%>%
               select(person_id, total_cholesterol_date, value_as_number) %>%
               filter(!is.na(value_as_number)), by='person_id') %>%
  filter(total_cholesterol_date<=cohort_entry_date, total_cholesterol_date>date_add('day', -90L, cohort_entry_date)) %>%
  group_by(person_id) %>% 
  slice_max(total_cholesterol_date, with_ties=FALSE) %>%
  ungroup %>%
  output_tbl('untreated_w_total_cholesterol_prior')
append_sum(cohort='(Total cholesterol-U1) Of (T15), patients with total cholesterol measurement in the 90 days prior to or on index date', 
           persons=results_tbl('untreated_w_total_cholesterol_prior') %>% distinct_ct, 'TRUE'=TRUE)

untreated_w_ldl_cholesterol_prior<-start_cohort_untreated %>% 
  inner_join(ldl_cholesterol_tbl%>%
               select(person_id, ldl_cholesterol_date, value_as_number) %>%
               filter(!is.na(value_as_number)), by='person_id') %>%
  filter(ldl_cholesterol_date<=cohort_entry_date, ldl_cholesterol_date>date_add('day', -90L, cohort_entry_date)) %>%
  group_by(person_id) %>% 
  slice_max(ldl_cholesterol_date, with_ties=FALSE) %>%
  ungroup %>%
  output_tbl('untreated_w_ldl_cholesterol_prior')
append_sum(cohort='(LDL cholesterol-U1) Of (T15), patients with LDL cholesterol measurement in the 90 days prior to or on index date', 
           persons=results_tbl('untreated_w_ldl_cholesterol_prior') %>% distinct_ct, 'TRUE'=TRUE)

untreated_w_hdl_cholesterol_prior<-start_cohort_untreated %>% 
  inner_join(hdl_cholesterol_tbl%>%
               select(person_id, hdl_cholesterol_date, value_as_number) %>%
               filter(!is.na(value_as_number)), by='person_id') %>%
  filter(hdl_cholesterol_date<=cohort_entry_date, hdl_cholesterol_date>date_add('day', -90L, cohort_entry_date)) %>%
  group_by(person_id) %>% 
  slice_max(hdl_cholesterol_date, with_ties=FALSE) %>%
  ungroup %>%
  output_tbl('untreated_w_hdl_cholesterol_prior')
append_sum(cohort='(HDL cholesterol-U1) Of (T15), patients with HDL cholesterol measurement in the 90 days prior to or on index date', 
           persons=results_tbl('untreated_w_hdl_cholesterol_prior') %>% distinct_ct, 'TRUE'=TRUE)

untreated_w_triglycerides_prior<-start_cohort_untreated %>% 
  inner_join(triglycerides_tbl%>%
               select(person_id, triglycerides_date, value_as_number) %>%
               filter(!is.na(value_as_number)), by='person_id') %>%
  filter(triglycerides_date<=cohort_entry_date, triglycerides_date>date_add('day', -90L, cohort_entry_date)) %>%
  group_by(person_id) %>% 
  slice_max(triglycerides_date, with_ties=FALSE) %>%
  ungroup %>%
  output_tbl('untreated_w_triglycerides_prior')
append_sum(cohort='(Triglycerides-U1) Of (T15), patients with triglycerides measurement in the 90 days prior to or on index date', 
           persons=results_tbl('untreated_w_triglycerides_prior') %>% distinct_ct, 'TRUE'=TRUE)

untreated_w_alt_prior<-start_cohort_untreated %>% 
  inner_join(alt_tbl%>%
               select(person_id, alt_date, value_as_number) %>%
               filter(!is.na(value_as_number)), by='person_id') %>%
  filter(alt_date<=cohort_entry_date, alt_date>date_add('day', -90L, cohort_entry_date)) %>%
  group_by(person_id) %>% 
  slice_max(alt_date, with_ties=FALSE) %>%
  ungroup %>%
  output_tbl('untreated_w_alt_prior')
append_sum(cohort='(ALT-U1) Of (T15), patients with ALT measurement in the 90 days prior to or on index date', 
           persons=results_tbl('untreated_w_alt_prior') %>% distinct_ct, 'TRUE'=TRUE)

untreated_w_dbp_prior<-start_cohort_untreated %>% 
  inner_join(diastolic_bp_tbl%>%
               select(person_id, dbp_date, value_as_number) %>%
               filter(!is.na(value_as_number)), by='person_id') %>%
  filter(dbp_date<=cohort_entry_date, dbp_date>date_add('day', -90L, cohort_entry_date)) %>%
  group_by(person_id) %>% 
  slice_max(dbp_date, with_ties=FALSE) %>%
  ungroup %>%
  output_tbl('untreated_w_dbp_prior')
append_sum(cohort='(Diastolic BP-U1) Of (T15), patients with diastolic BP measurement in the 90 days prior to or on index date', 
           persons=results_tbl('untreated_w_dbp_prior') %>% distinct_ct, 'TRUE'=TRUE)

untreated_w_sbp_prior<-start_cohort_untreated %>% 
  inner_join(systolic_bp_tbl%>%
               select(person_id, sbp_date, value_as_number) %>%
               filter(!is.na(value_as_number)), by='person_id') %>%
  filter(sbp_date<=cohort_entry_date, sbp_date>date_add('day', -90L, cohort_entry_date)) %>%
  group_by(person_id) %>% 
  slice_max(sbp_date, with_ties=FALSE) %>%
  ungroup %>%
  output_tbl('untreated_w_sbp_prior')
append_sum(cohort='(Systolic BP-U1) Of (T15), patients with systolic BP measurement in the 90 days prior to or on index date', 
           persons=results_tbl('untreated_w_sbp_prior') %>% distinct_ct, 'TRUE'=TRUE)

### now get follow-up labs
untreated_hba1c_68_12<-results_tbl('untreated_w_hba1c_prior') %>%
  select(person_id, cohort_entry_date, drug_type, site, age_mos, age_years, 
         index_visit_occurrence_id, index_provider_id, baseline_bmi_z_measurement_id, baseline_bmi_date, 
         baseline_bmi_z, baseline_bmi_measurement_id, baseline_bmi_percentile, baseline_bmi, effective_age_mos,
         baseline_p95,
         sex_cat, t2d_flag, t1d_dx_date_count, t2d_dx_date_count,
         max_hba1c, hba1c_flag, prediabetes_flag, metformin_flag, 
         hba1c_date, baseline_hba1c=value_as_number) %>%
  get_followup_lab(cohort=., 
                   hba1c_tbl  %>% 
                     select(person_id, hba1c_date, value_as_number)%>% 
                     rename(measurement_date=hba1c_date) %>%
                     filter(!is.na(value_as_number)),
                   "hba1c", 68L, 12L) %>% output_tbl('untreated_final_hba1c')
append_sum(cohort='(HbA1c-U2) Of (HbA1c-U1), patients with follow-up HbA1c available within 12 weeks of 68 weeks', 
           persons=results_tbl('untreated_final_hba1c') %>% distinct_ct, 'TRUE'=TRUE)


untreated_glucose_68_12<-results_tbl('untreated_w_glucose_prior') %>%
  select(person_id, cohort_entry_date, drug_type, site, age_mos, age_years, 
         index_visit_occurrence_id, index_provider_id, baseline_bmi_z_measurement_id, baseline_bmi_date, 
         baseline_p95,
         baseline_bmi_z, baseline_bmi_measurement_id, baseline_bmi_percentile, baseline_bmi, effective_age_mos,
         sex_cat, t2d_flag, t1d_dx_date_count, t2d_dx_date_count,
         max_hba1c, hba1c_flag, prediabetes_flag, metformin_flag, 
         glucose_date, baseline_glucose=value_as_number) %>%
  get_followup_lab(cohort=., 
                   glucose_any_tbl  %>% 
                     select(person_id, glucose_date, value_as_number)%>% 
                     rename(measurement_date=glucose_date) %>%
                     filter(!is.na(value_as_number)),
                   "glucose", 68L, 12L) %>% output_tbl('untreated_final_glucose')
append_sum(cohort='(Glucose-U2) Of (Glucose-U1), patients with follow-up glucose available within 12 weeks of 68 weeks', 
           persons=results_tbl('untreated_final_glucose') %>% distinct_ct, 'TRUE'=TRUE)


untreated_total_cholesterol_68_12<-results_tbl('untreated_w_total_cholesterol_prior') %>%
  select(person_id, cohort_entry_date, drug_type, site, age_mos, age_years, 
         index_visit_occurrence_id, index_provider_id, baseline_bmi_z_measurement_id, baseline_bmi_date, 
         baseline_p95,
         baseline_bmi_z, baseline_bmi_measurement_id, baseline_bmi_percentile, baseline_bmi, effective_age_mos,
         sex_cat, t2d_flag, t1d_dx_date_count, t2d_dx_date_count,
         max_hba1c, hba1c_flag, prediabetes_flag, metformin_flag, 
         total_cholesterol_date, baseline_total_cholesterol=value_as_number) %>%
  get_followup_lab(cohort=., 
                   total_cholesterol_tbl  %>% 
                     select(person_id, total_cholesterol_date, value_as_number)%>% 
                     rename(measurement_date=total_cholesterol_date) %>%
                     filter(!is.na(value_as_number)),
                   "total_cholesterol", 68L, 12L) %>% output_tbl('untreated_final_total_cholesterol')
append_sum(cohort='(Total cholesterol-U2) Of (Total cholesterol-U1), patients with follow-up total cholesterol available within 12 weeks of 68 weeks', 
           persons=results_tbl('untreated_final_total_cholesterol') %>% distinct_ct, 'TRUE'=TRUE)


untreated_ldl_cholesterol_68_12<-results_tbl('untreated_w_ldl_cholesterol_prior') %>%
  select(person_id, cohort_entry_date, drug_type, site, age_mos, age_years, 
         index_visit_occurrence_id, index_provider_id, baseline_bmi_z_measurement_id, baseline_bmi_date, 
         baseline_p95,
         baseline_bmi_z, baseline_bmi_measurement_id, baseline_bmi_percentile, baseline_bmi, effective_age_mos,
         sex_cat, t2d_flag, t1d_dx_date_count, t2d_dx_date_count,
         max_hba1c, hba1c_flag, prediabetes_flag, metformin_flag, 
         ldl_cholesterol_date, baseline_ldl_cholesterol=value_as_number) %>%
  get_followup_lab(cohort=., 
                   ldl_cholesterol_tbl  %>% 
                     select(person_id, ldl_cholesterol_date, value_as_number)%>% 
                     rename(measurement_date=ldl_cholesterol_date) %>%
                     filter(!is.na(value_as_number)),
                   "ldl_cholesterol", 68L, 12L) %>% output_tbl('untreated_final_ldl_cholesterol')
append_sum(cohort='(LDL cholesterol-U2) Of (LDL cholesterol-U1), patients with follow-up LDL cholesterol available within 12 weeks of 68 weeks', 
           persons=results_tbl('untreated_final_ldl_cholesterol') %>% distinct_ct, 'TRUE'=TRUE)


untreated_hdl_cholesterol_68_12<-results_tbl('untreated_w_hdl_cholesterol_prior') %>%
  select(person_id, cohort_entry_date, drug_type, site, age_mos, age_years, 
         index_visit_occurrence_id, index_provider_id, baseline_bmi_z_measurement_id, baseline_bmi_date, 
         baseline_p95,
         baseline_bmi_z, baseline_bmi_measurement_id, baseline_bmi_percentile, baseline_bmi, effective_age_mos,
         sex_cat, t2d_flag, t1d_dx_date_count, t2d_dx_date_count,
         max_hba1c, hba1c_flag, prediabetes_flag, metformin_flag, 
         hdl_cholesterol_date, baseline_hdl_cholesterol=value_as_number) %>%
  get_followup_lab(cohort=., 
                   hdl_cholesterol_tbl  %>% 
                     select(person_id, hdl_cholesterol_date, value_as_number)%>% 
                     rename(measurement_date=hdl_cholesterol_date) %>%
                     filter(!is.na(value_as_number)),
                   "hdl_cholesterol", 68L, 12L) %>% output_tbl('untreated_final_hdl_cholesterol')
append_sum(cohort='(HDL cholesterol-U2) Of (HDL cholesterol-U1), patients with follow-up HDL cholesterol available within 12 weeks of 68 weeks', 
           persons=results_tbl('untreated_final_hdl_cholesterol') %>% distinct_ct, 'TRUE'=TRUE)


untreated_triglycerides_68_12<-results_tbl('untreated_w_triglycerides_prior') %>%
  select(person_id, cohort_entry_date, drug_type, site, age_mos, age_years, 
         index_visit_occurrence_id, index_provider_id, baseline_bmi_z_measurement_id, baseline_bmi_date, 
         baseline_p95,
         baseline_bmi_z, baseline_bmi_measurement_id, baseline_bmi_percentile, baseline_bmi, effective_age_mos,
         sex_cat, t2d_flag, t1d_dx_date_count, t2d_dx_date_count,
         max_hba1c, hba1c_flag, prediabetes_flag, metformin_flag, 
         triglycerides_date, baseline_triglycerides=value_as_number) %>%
  get_followup_lab(cohort=., 
                   triglycerides_tbl  %>% 
                     select(person_id, triglycerides_date, value_as_number)%>% 
                     rename(measurement_date=triglycerides_date) %>%
                     filter(!is.na(value_as_number)),
                   "triglycerides", 68L, 12L) %>% output_tbl('untreated_final_triglycerides')
append_sum(cohort='(Triglycerides-U2) Of (Triglycerides-U1), patients with follow-up triglycerides available within 12 weeks of 68 weeks', 
           persons=results_tbl('untreated_final_triglycerides') %>% distinct_ct, 'TRUE'=TRUE)


untreated_alt_68_12<-results_tbl('untreated_w_alt_prior') %>%
  select(person_id, cohort_entry_date, drug_type, site, age_mos, age_years, 
         index_visit_occurrence_id, index_provider_id, baseline_bmi_z_measurement_id, baseline_bmi_date, 
         baseline_p95,
         baseline_bmi_z, baseline_bmi_measurement_id, baseline_bmi_percentile, baseline_bmi, effective_age_mos,
         sex_cat, t2d_flag, t1d_dx_date_count, t2d_dx_date_count,
         max_hba1c, hba1c_flag, prediabetes_flag, metformin_flag, 
         alt_date, baseline_alt=value_as_number) %>%
  get_followup_lab(cohort=., 
                   alt_tbl  %>% 
                     select(person_id, alt_date, value_as_number)%>% 
                     rename(measurement_date=alt_date) %>%
                     filter(!is.na(value_as_number)),
                   "alt", 68L, 12L) %>% output_tbl('untreated_final_alt')
append_sum(cohort='(ALT-U2) Of (ALT-U1), patients with follow-up ALT available within 12 weeks of 68 weeks', 
           persons=results_tbl('untreated_final_alt') %>% distinct_ct, 'TRUE'=TRUE)


untreated_dbp_68_12<-results_tbl('untreated_w_dbp_prior') %>%
  select(person_id, cohort_entry_date, drug_type, site, age_mos, age_years, 
         index_visit_occurrence_id, index_provider_id, baseline_bmi_z_measurement_id, baseline_bmi_date, 
         baseline_p95,
         baseline_bmi_z, baseline_bmi_measurement_id, baseline_bmi_percentile, baseline_bmi, effective_age_mos,
         sex_cat, t2d_flag, t1d_dx_date_count, t2d_dx_date_count,
         max_hba1c, hba1c_flag, prediabetes_flag, metformin_flag, 
         dbp_date, baseline_dbp=value_as_number) %>%
  get_followup_lab(cohort=., 
                   diastolic_bp_tbl  %>% 
                     select(person_id, dbp_date, value_as_number)%>% 
                     rename(measurement_date=dbp_date) %>%
                     filter(!is.na(value_as_number)),
                   "dbp", 68L, 12L) %>% output_tbl('untreated_final_dbp')
append_sum(cohort='(Diastolic BP-U2) Of (Diastolic BP-U1), patients with follow-up diastolic BP available within 12 weeks of 68 weeks', 
           persons=results_tbl('untreated_final_dbp') %>% distinct_ct, 'TRUE'=TRUE)

untreated_sbp_68_12<-results_tbl('untreated_w_sbp_prior') %>%
  select(person_id, cohort_entry_date, drug_type, site, age_mos, age_years, 
         index_visit_occurrence_id, index_provider_id, baseline_bmi_z_measurement_id, baseline_bmi_date, 
         baseline_p95,
         baseline_bmi_z, baseline_bmi_measurement_id, baseline_bmi_percentile, baseline_bmi, effective_age_mos,
         sex_cat, t2d_flag, t1d_dx_date_count, t2d_dx_date_count,
         max_hba1c, hba1c_flag, prediabetes_flag, metformin_flag, 
         sbp_date, baseline_sbp=value_as_number) %>%
  get_followup_lab(cohort=., 
                   systolic_bp_tbl  %>% 
                     select(person_id, sbp_date, value_as_number)%>% 
                     rename(measurement_date=sbp_date) %>%
                     filter(!is.na(value_as_number)),
                   "sbp", 68L, 12L) %>% output_tbl('untreated_final_sbp')
append_sum(cohort='(Systolic BP-U2) Of (Systolic BP-U1), patients with follow-up systolic BP available within 12 weeks of 68 weeks', 
           persons=results_tbl('untreated_final_sbp') %>% distinct_ct, 'TRUE'=TRUE)


step_log=config('_step_log')
step_log %>% select(cohort, persons) %>%  output_tbl(name='unmatched_cohort_attrition_labs')



results_tbl('treated_final_hba1c') %>% mutate(cohort='treated') %>% 
  rename(baseline_bmi_z_measurement_id=bmi_z_measurement_id,
         baseline_bmi_date=bmi_date,
         baseline_bmi_z=bmi_z,
         baseline_bmi_measurement_id=bmi_measurement_id,
         baseline_bmi_percentile=bmi_percentile,
         baseline_bmi=bmi, baseline_p95=p95) %>% 
  dplyr::union_all(results_tbl('untreated_final_hba1c') %>% mutate(cohort='untreated')) %>%
  output_tbl('cohort_hba1c')

results_tbl('treated_final_glucose') %>% mutate(cohort='treated') %>% 
  rename(baseline_bmi_z_measurement_id=bmi_z_measurement_id,
         baseline_bmi_date=bmi_date,
         baseline_bmi_z=bmi_z,
         baseline_bmi_measurement_id=bmi_measurement_id,
         baseline_bmi_percentile=bmi_percentile,
         baseline_bmi=bmi, baseline_p95=p95) %>% 
  dplyr::union_all(results_tbl('untreated_final_glucose') %>% mutate(cohort='untreated')) %>%
  output_tbl('cohort_glucose')

results_tbl('treated_final_total_cholesterol') %>% mutate(cohort='treated') %>% 
  rename(baseline_bmi_z_measurement_id=bmi_z_measurement_id,
         baseline_bmi_date=bmi_date,
         baseline_bmi_z=bmi_z,
         baseline_bmi_measurement_id=bmi_measurement_id,
         baseline_bmi_percentile=bmi_percentile,
         baseline_bmi=bmi, baseline_p95=p95) %>% 
  dplyr::union_all(results_tbl('untreated_final_total_cholesterol') %>% mutate(cohort='untreated')) %>%
  output_tbl('cohort_total_cholesterol')

results_tbl('treated_final_ldl_cholesterol') %>% mutate(cohort='treated') %>% 
  rename(baseline_bmi_z_measurement_id=bmi_z_measurement_id,
         baseline_bmi_date=bmi_date,
         baseline_bmi_z=bmi_z,
         baseline_bmi_measurement_id=bmi_measurement_id,
         baseline_bmi_percentile=bmi_percentile,
         baseline_bmi=bmi, baseline_p95=p95) %>% 
  dplyr::union_all(results_tbl('untreated_final_ldl_cholesterol') %>% mutate(cohort='untreated')) %>%
  output_tbl('cohort_ldl_cholesterol')

results_tbl('treated_final_hdl_cholesterol') %>% mutate(cohort='treated') %>% 
  rename(baseline_bmi_z_measurement_id=bmi_z_measurement_id,
         baseline_bmi_date=bmi_date,
         baseline_bmi_z=bmi_z,
         baseline_bmi_measurement_id=bmi_measurement_id,
         baseline_bmi_percentile=bmi_percentile,
         baseline_bmi=bmi, baseline_p95=p95) %>% 
  dplyr::union_all(results_tbl('untreated_final_hdl_cholesterol') %>% mutate(cohort='untreated')) %>%
  output_tbl('cohort_hdl_cholesterol')

results_tbl('treated_final_triglycerides') %>% mutate(cohort='treated') %>% 
  rename(baseline_bmi_z_measurement_id=bmi_z_measurement_id,
         baseline_bmi_date=bmi_date,
         baseline_bmi_z=bmi_z,
         baseline_bmi_measurement_id=bmi_measurement_id,
         baseline_bmi_percentile=bmi_percentile,
         baseline_bmi=bmi, baseline_p95=p95) %>% 
  dplyr::union_all(results_tbl('untreated_final_triglycerides') %>% mutate(cohort='untreated')) %>%
  output_tbl('cohort_triglycerides')

results_tbl('treated_final_alt') %>% mutate(cohort='treated') %>% 
  rename(baseline_bmi_z_measurement_id=bmi_z_measurement_id,
         baseline_bmi_date=bmi_date,
         baseline_bmi_z=bmi_z,
         baseline_bmi_measurement_id=bmi_measurement_id,
         baseline_bmi_percentile=bmi_percentile,
         baseline_bmi=bmi, baseline_p95=p95) %>% 
  dplyr::union_all(results_tbl('untreated_final_alt') %>% mutate(cohort='untreated')) %>%
  output_tbl('cohort_alt')

results_tbl('treated_final_sbp') %>% mutate(cohort='treated') %>% 
  rename(baseline_bmi_z_measurement_id=bmi_z_measurement_id,
         baseline_bmi_date=bmi_date,
         baseline_bmi_z=bmi_z,
         baseline_bmi_measurement_id=bmi_measurement_id,
         baseline_bmi_percentile=bmi_percentile,
         baseline_bmi=bmi, baseline_p95=p95) %>% 
  dplyr::union_all(results_tbl('untreated_final_sbp') %>% mutate(cohort='untreated')) %>%
  output_tbl('cohort_sbp')

results_tbl('treated_final_dbp') %>% mutate(cohort='treated') %>% 
  rename(baseline_bmi_z_measurement_id=bmi_z_measurement_id,
         baseline_bmi_date=bmi_date,
         baseline_bmi_z=bmi_z,
         baseline_bmi_measurement_id=bmi_measurement_id,
         baseline_bmi_percentile=bmi_percentile,
         baseline_bmi=bmi, baseline_p95=p95) %>% 
  dplyr::union_all(results_tbl('untreated_final_dbp') %>% mutate(cohort='untreated')) %>%
  output_tbl('cohort_dbp')



## acg input


results_tbl('cohort_hba1c') %>%
  mutate(index_start_date=date_add('day', -365L, cohort_entry_date),
         index_end_date=cohort_entry_date) %>%
  select(person_id, index_start_date, index_end_date) %>%
  output_tbl('cohort_acg_input_hba1c')


results_tbl('cohort_glucose') %>%
  mutate(index_start_date=date_add('day', -365L, cohort_entry_date),
         index_end_date=cohort_entry_date) %>%
  select(person_id, index_start_date, index_end_date) %>%
  output_tbl('cohort_acg_input_glucose')

results_tbl('cohort_total_cholesterol') %>%
  mutate(index_start_date=date_add('day', -365L, cohort_entry_date),
         index_end_date=cohort_entry_date) %>%
  select(person_id, index_start_date, index_end_date) %>%
  output_tbl('cohort_acg_input_total_cholesterol')

results_tbl('cohort_ldl_cholesterol') %>%
  mutate(index_start_date=date_add('day', -365L, cohort_entry_date),
         index_end_date=cohort_entry_date) %>%
  select(person_id, index_start_date, index_end_date) %>%
  output_tbl('cohort_acg_input_ldl_cholesterol')

results_tbl('cohort_hdl_cholesterol') %>%
  mutate(index_start_date=date_add('day', -365L, cohort_entry_date),
         index_end_date=cohort_entry_date) %>%
  select(person_id, index_start_date, index_end_date) %>%
  output_tbl('cohort_acg_input_hdl_cholesterol')

results_tbl('cohort_triglycerides') %>%
  mutate(index_start_date=date_add('day', -365L, cohort_entry_date),
         index_end_date=cohort_entry_date) %>%
  select(person_id, index_start_date, index_end_date) %>%
  output_tbl('cohort_acg_input_triglycerides')

results_tbl('cohort_alt') %>%
  mutate(index_start_date=date_add('day', -365L, cohort_entry_date),
         index_end_date=cohort_entry_date) %>%
  select(person_id, index_start_date, index_end_date) %>%
  output_tbl('cohort_acg_input_alt')

results_tbl('cohort_sbp') %>%
  mutate(index_start_date=date_add('day', -365L, cohort_entry_date),
         index_end_date=cohort_entry_date) %>%
  select(person_id, index_start_date, index_end_date) %>%
  output_tbl('cohort_acg_input_sbp')

results_tbl('cohort_dbp') %>%
  mutate(index_start_date=date_add('day', -365L, cohort_entry_date),
         index_end_date=cohort_entry_date) %>%
  select(person_id, index_start_date, index_end_date) %>%
  output_tbl('cohort_acg_input_dbp')


### get other variables
acgs_hba1c<-results_tbl('acg_output_cohort_acg_input_hba1c', results_tag=FALSE) %>%
  mutate(patient_id = as.integer(sql("split_part(patient_id, '_', 1)")))
get_all_variables(cohort_start=results_tbl('cohort_hba1c', results_tag=FALSE), 
                  tag='_hba1c', 
                  acgs_all=acgs_hba1c)

acgs_glucose<-results_tbl('acg_output_cohort_acg_input_glucose', results_tag=FALSE) %>%
  mutate(patient_id = as.integer(sql("split_part(patient_id, '_', 1)")))
get_all_variables(cohort_start=results_tbl('cohort_glucose', results_tag=FALSE), 
                  tag='_glucose', 
                  acgs_all=acgs_glucose)

acgs_total_cholesterol<-results_tbl('acg_output_cohort_acg_input_total_cholesterol', results_tag=FALSE) %>%
  mutate(patient_id = as.integer(sql("split_part(patient_id, '_', 1)")))
get_all_variables(cohort_start=results_tbl('cohort_total_cholesterol', results_tag=FALSE), 
                  tag='_total_cholesterol', 
                  acgs_all=acgs_total_cholesterol)

acgs_hdl_cholesterol<-results_tbl('acg_output_cohort_acg_input_hdl_cholesterol', results_tag=FALSE) %>%
  mutate(patient_id = as.integer(sql("split_part(patient_id, '_', 1)")))
get_all_variables(cohort_start=results_tbl('cohort_hdl_cholesterol', results_tag=FALSE), 
                  tag='_hdl_cholesterol', 
                  acgs_all=acgs_hdl_cholesterol)

acgs_ldl_cholesterol<-results_tbl('acg_output_cohort_acg_input_ldl_cholesterol', results_tag=FALSE) %>%
  mutate(patient_id = as.integer(sql("split_part(patient_id, '_', 1)")))
get_all_variables(cohort_start=results_tbl('cohort_ldl_cholesterol', results_tag=FALSE), 
                  tag='_ldl_cholesterol', 
                  acgs_all=acgs_ldl_cholesterol)

acgs_triglycerides<-results_tbl('acg_output_cohort_acg_input_triglycerides', results_tag=FALSE) %>%
  mutate(patient_id = as.integer(sql("split_part(patient_id, '_', 1)")))
get_all_variables(cohort_start=results_tbl('cohort_triglycerides', results_tag=FALSE), 
                  tag='_triglycerides', 
                  acgs_all=acgs_triglycerides)

acgs_alt<-results_tbl('acg_output_cohort_acg_input_alt', results_tag=FALSE) %>%
  mutate(patient_id = as.integer(sql("split_part(patient_id, '_', 1)")))
get_all_variables(cohort_start=results_tbl('cohort_alt', results_tag=FALSE), 
                  tag='_alt', 
                  acgs_all=acgs_alt)

acgs_sbp<-results_tbl('acg_output_cohort_acg_input_sbp', results_tag=FALSE) %>%
  mutate(patient_id = as.integer(sql("split_part(patient_id, '_', 1)")))
get_all_variables(cohort_start=results_tbl('cohort_sbp', results_tag=FALSE), 
                  tag='_sbp', 
                  acgs_all=acgs_sbp)

acgs_dbp<-results_tbl('acg_output_cohort_acg_input_dbp', results_tag=FALSE) %>%
  mutate(patient_id = as.integer(sql("split_part(patient_id, '_', 1)")))
get_all_variables(cohort_start=results_tbl('cohort_dbp', results_tag=FALSE), 
                  tag='_dbp', 
                  acgs_all=acgs_dbp)



require(MatchIt)
match_formula_hba1c=as.formula('cohort~entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+baseline_hba1c_quartile+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag')

cohort_pre_match_hba1c<-results_tbl('cohort_drug_history_hba1c') %>% collect %>% 
  mutate(index_year=as.factor(index_year)) %>% 
  mutate(cohort=case_when(
    cohort=='treated'~1L, 
    TRUE~0L
  )) %>%
  mutate(
    baseline_hba1c_quartile = paste0("Q", ntile(baseline_hba1c, 4))
  ) %>% 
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
  mutate(ckd_flag=as.factor(ckd_flag)) %>%   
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

m.out_final_hba1c<-matchit(data=cohort_pre_match_hba1c, formula=match_formula_hba1c, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
s.out_final_hba1c<-summary(m.out_final_hba1c)
cohort_matched_hba1c<-cohort_pre_match_hba1c
cohort_matched_hba1c$weights=m.out_final_hba1c$weights
cohort_matched_hba1c<-cohort_matched_hba1c %>% filter(weights>0)
cohort_matched_hba1c %>% mutate(batch=row_number()%%10) %>% output_tbl("cohort_matched_hba1c", chunk.fields='batch')
png('./results/matching_final_hba1c.png', height=1200, width=1800, units='px')
plot(s.out_final_hba1c)
dev.off()
## couldn't balance obesity class


match_formula_glucose=as.formula('cohort~entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+baseline_glucose_quartile+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag')

cohort_pre_match_glucose<-results_tbl('cohort_drug_history_glucose') %>% collect %>% 
  mutate(index_year=as.factor(index_year)) %>% 
  mutate(cohort=case_when(
    cohort=='treated'~1L, 
    TRUE~0L
  )) %>%
  mutate(
    baseline_glucose_quartile = paste0("Q", ntile(baseline_glucose, 4))
  ) %>% 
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
  mutate(ckd_flag=as.factor(ckd_flag)) %>%   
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

m.out_final_glucose<-matchit(data=cohort_pre_match_glucose, formula=match_formula_glucose, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
s.out_final_glucose<-summary(m.out_final_glucose)
cohort_matched_glucose<-cohort_pre_match_glucose
cohort_matched_glucose$weights=m.out_final_glucose$weights
cohort_matched_glucose<-cohort_matched_glucose %>% filter(weights>0)
cohort_matched_glucose %>% mutate(batch=row_number()%%10) %>% output_tbl("cohort_matched_glucose", chunk.fields='batch')
png('./results/matching_final_glucose.png', height=1200, width=1800, units='px')
plot(s.out_final_glucose)
dev.off()
## couldn't balance on obesity class



match_formula_total_cholesterol=as.formula('cohort~entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+baseline_total_cholesterol_quartile+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag')

cohort_pre_match_total_cholesterol<-results_tbl('cohort_drug_history_total_cholesterol') %>% collect %>% 
  mutate(index_year=as.factor(index_year)) %>% 
  mutate(cohort=case_when(
    cohort=='treated'~1L, 
    TRUE~0L
  )) %>%
  mutate(
    baseline_total_cholesterol_quartile = paste0("Q", ntile(baseline_total_cholesterol, 4))
  ) %>% 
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
  mutate(ckd_flag=as.factor(ckd_flag)) %>%   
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

m.out_final_total_cholesterol<-matchit(data=cohort_pre_match_total_cholesterol, formula=match_formula_total_cholesterol, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
s.out_final_total_cholesterol<-summary(m.out_final_total_cholesterol)
cohort_matched_total_cholesterol<-cohort_pre_match_total_cholesterol
cohort_matched_total_cholesterol$weights=m.out_final_total_cholesterol$weights
cohort_matched_total_cholesterol<-cohort_matched_total_cholesterol %>% filter(weights>0)
cohort_matched_total_cholesterol %>% mutate(batch=row_number()%%10) %>% output_tbl("cohort_matched_total_cholesterol", chunk.fields='batch')
png('./results/matching_final_total_cholesterol.png', height=1200, width=1800, units='px')
plot(s.out_final_total_cholesterol)
dev.off()
# Couldn't balance on obesity class and one site



match_formula_hdl_cholesterol=as.formula('cohort~entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+baseline_hdl_cholesterol_quartile+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag')

cohort_pre_match_hdl_cholesterol<-results_tbl('cohort_drug_history_hdl_cholesterol') %>% collect %>% 
  mutate(index_year=as.factor(index_year)) %>% 
  mutate(cohort=case_when(
    cohort=='treated'~1L, 
    TRUE~0L
  )) %>%
  mutate(
    baseline_hdl_cholesterol_quartile = paste0("Q", ntile(baseline_hdl_cholesterol, 4))
  ) %>% 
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
  mutate(ckd_flag=as.factor(ckd_flag)) %>%   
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

m.out_final_hdl_cholesterol<-matchit(data=cohort_pre_match_hdl_cholesterol, formula=match_formula_hdl_cholesterol, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
s.out_final_hdl_cholesterol<-summary(m.out_final_hdl_cholesterol)
cohort_matched_hdl_cholesterol<-cohort_pre_match_hdl_cholesterol
cohort_matched_hdl_cholesterol$weights=m.out_final_hdl_cholesterol$weights
cohort_matched_hdl_cholesterol<-cohort_matched_hdl_cholesterol %>% filter(weights>0)
cohort_matched_hdl_cholesterol %>% mutate(batch=row_number()%%10) %>% output_tbl("cohort_matched_hdl_cholesterol", chunk.fields='batch')
png('./results/matching_final_hdl_cholesterol.png', height=1200, width=1800, units='px')
plot(s.out_final_hdl_cholesterol)
dev.off()
## Couldn't balance one site



match_formula_ldl_cholesterol=as.formula('cohort~entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+baseline_ldl_cholesterol_quartile+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag')

cohort_pre_match_ldl_cholesterol<-results_tbl('cohort_drug_history_ldl_cholesterol') %>% collect %>% 
  mutate(index_year=as.factor(index_year)) %>% 
  mutate(cohort=case_when(
    cohort=='treated'~1L, 
    TRUE~0L
  )) %>%
  mutate(
    baseline_ldl_cholesterol_quartile = paste0("Q", ntile(baseline_ldl_cholesterol, 4))
  ) %>% 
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
  mutate(ckd_flag=as.factor(ckd_flag)) %>%   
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

m.out_final_ldl_cholesterol<-matchit(data=cohort_pre_match_ldl_cholesterol, formula=match_formula_ldl_cholesterol, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
s.out_final_ldl_cholesterol<-summary(m.out_final_ldl_cholesterol)
cohort_matched_ldl_cholesterol<-cohort_pre_match_ldl_cholesterol
cohort_matched_ldl_cholesterol$weights=m.out_final_ldl_cholesterol$weights
cohort_matched_ldl_cholesterol<-cohort_matched_ldl_cholesterol %>% filter(weights>0)
cohort_matched_ldl_cholesterol %>% mutate(batch=row_number()%%10) %>% output_tbl("cohort_matched_ldl_cholesterol", chunk.fields='batch')
png('./results/matching_final_ldl_cholesterol.png', height=1200, width=1800, units='px')
plot(s.out_final_ldl_cholesterol)
dev.off()
# Couldn't balance obesity class, unscale dconcurrent risk percentile, race/ethnicity and age



match_formula_triglycerides=as.formula('cohort~entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+baseline_triglycerides_quartile+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag')

cohort_pre_match_triglycerides<-results_tbl('cohort_drug_history_triglycerides') %>% collect %>% 
  mutate(index_year=as.factor(index_year)) %>% 
  mutate(cohort=case_when(
    cohort=='treated'~1L, 
    TRUE~0L
  )) %>%
  mutate(
    baseline_triglycerides_quartile = paste0("Q", ntile(baseline_triglycerides, 4))
  ) %>% 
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
  mutate(ckd_flag=as.factor(ckd_flag)) %>%   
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

m.out_final_triglycerides<-matchit(data=cohort_pre_match_triglycerides, formula=match_formula_triglycerides, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
s.out_final_triglycerides<-summary(m.out_final_triglycerides)
cohort_matched_triglycerides<-cohort_pre_match_triglycerides
cohort_matched_triglycerides$weights=m.out_final_triglycerides$weights
cohort_matched_triglycerides<-cohort_matched_triglycerides %>% filter(weights>0)
cohort_matched_triglycerides %>% mutate(batch=row_number()%%10) %>% output_tbl("cohort_matched_triglycerides", chunk.fields='batch')
png('./results/matching_final_triglycerides.png', height=1200, width=1800, units='px')
plot(s.out_final_triglycerides)
dev.off()
# couldn't balance obesity class and time period of cohort entry



match_formula_alt=as.formula('cohort~entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+baseline_alt_quartile+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag')

cohort_pre_match_alt<-results_tbl('cohort_drug_history_alt') %>% collect %>% 
  mutate(index_year=as.factor(index_year)) %>% 
  mutate(cohort=case_when(
    cohort=='treated'~1L, 
    TRUE~0L
  )) %>%
  mutate(
    baseline_alt_quartile = paste0("Q", ntile(baseline_alt, 4))
  ) %>% 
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
  mutate(ckd_flag=as.factor(ckd_flag)) %>%   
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

m.out_final_alt<-matchit(data=cohort_pre_match_alt, formula=match_formula_alt, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
s.out_final_alt<-summary(m.out_final_alt)
cohort_matched_alt<-cohort_pre_match_alt
cohort_matched_alt$weights=m.out_final_alt$weights
cohort_matched_alt<-cohort_matched_alt %>% filter(weights>0)
cohort_matched_alt %>% mutate(batch=row_number()%%10) %>% output_tbl("cohort_matched_alt", chunk.fields='batch')
png('./results/matching_final_alt.png', height=1200, width=1800, units='px')
plot(s.out_final_alt)
dev.off()
## Successfully balanced



match_formula_sbp=as.formula('cohort~entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+baseline_sbp_quartile+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag')

cohort_pre_match_sbp<-results_tbl('cohort_drug_history_sbp') %>% collect %>% 
  mutate(index_year=as.factor(index_year)) %>% 
  mutate(cohort=case_when(
    cohort=='treated'~1L, 
    TRUE~0L
  )) %>%
  mutate(
    baseline_sbp_quartile = paste0("Q", ntile(baseline_sbp, 4))
  ) %>% 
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
  mutate(ckd_flag=as.factor(ckd_flag)) %>%   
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

m.out_final_sbp<-matchit(data=cohort_pre_match_sbp, formula=match_formula_sbp, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
s.out_final_sbp<-summary(m.out_final_sbp)
cohort_matched_sbp<-cohort_pre_match_sbp
cohort_matched_sbp$weights=m.out_final_sbp$weights
cohort_matched_sbp<-cohort_matched_sbp %>% filter(weights>0)
cohort_matched_sbp %>% mutate(batch=row_number()%%10) %>% output_tbl("cohort_matched_sbp", chunk.fields='batch')
png('./results/matching_final_sbp.png', height=1200, width=1800, units='px')
plot(s.out_final_sbp)
dev.off()
## successfully balanced



match_formula_dbp=as.formula('cohort~entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+baseline_dbp_quartile+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag')

cohort_pre_match_dbp<-results_tbl('cohort_drug_history_dbp') %>% collect %>% 
  mutate(index_year=as.factor(index_year)) %>% 
  mutate(cohort=case_when(
    cohort=='treated'~1L, 
    TRUE~0L
  )) %>%
  mutate(
    baseline_dbp_quartile = paste0("Q", ntile(baseline_dbp, 4))
  ) %>% 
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
  mutate(ckd_flag=as.factor(ckd_flag)) %>%   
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

m.out_final_dbp<-matchit(data=cohort_pre_match_dbp, formula=match_formula_dbp, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
s.out_final_dbp<-summary(m.out_final_dbp)
cohort_matched_dbp<-cohort_pre_match_dbp
cohort_matched_dbp$weights=m.out_final_dbp$weights
cohort_matched_dbp<-cohort_matched_dbp %>% filter(weights>0)
cohort_matched_dbp %>% mutate(batch=row_number()%%10) %>% output_tbl("cohort_matched_dbp", chunk.fields='batch')
png('./results/matching_final_dbp.png', height=1200, width=1800, units='px')
plot(s.out_final_dbp)
dev.off()
## successfully balanced




## ALT, DBP, and SBP successfully balanced
library(broom)
lm_formula_alt<-as.formula('alt_diff~cohort+entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag+insurance_class+gi_util+nutrition_util+
                             endocrinology_util+hypertension_flag+prediabetes_flag+ckd_flag+dyslipidemia_flag+
                             nafld_flag+osa_flag+pcos_flag+depression_flag+anxiety_flag+
                             eating_disorder_flag+other_obesity_drugs_flag+baseline_alt_quartile+
                             metformin_flag+other_glucose_lowering_agents_flag+antihypertensives_flag+systemic_corticosteroids_flag')

cohort_alt=results_tbl("cohort_matched_alt")
lm_alt<-cohort_alt %>% filter(weights!=0) %>% 
  mutate(alt_ep68wk_w12wk=as.numeric(alt_ep68wk_w12wk), baseline_alt=as.numeric(baseline_alt)) %>% 
  mutate(alt_diff=(alt_ep68wk_w12wk-baseline_alt)/baseline_alt) %>% lm(formula=lm_formula_alt)
#lm_alt_min<-cohort_alt %>% filter(weights!=0) %>% 
#  mutate(alt_ep68wk_w12wk=as.numeric(alt_ep68wk_w12wk), baseline_alt=as.numeric(baseline_alt)) %>% 
#  mutate(alt_diff=(alt_ep68wk_w12wk-baseline_alt)/baseline_alt) %>% lm(formula=as.formula('alt_diff~cohort'))
lm_formula_dbp<-as.formula('dbp_diff~cohort+entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag+insurance_class+gi_util+nutrition_util+
                             endocrinology_util+hypertension_flag+prediabetes_flag+ckd_flag+dyslipidemia_flag+
                             nafld_flag+osa_flag+pcos_flag+depression_flag+anxiety_flag+
                             eating_disorder_flag+other_obesity_drugs_flag+baseline_dbp_quartile+
                             metformin_flag+other_glucose_lowering_agents_flag+antihypertensives_flag+systemic_corticosteroids_flag')

cohort_dbp=results_tbl("cohort_matched_dbp")
lm_dbp<-cohort_dbp %>% filter(weights!=0) %>% 
  mutate(dbp_ep68wk_w12wk=as.numeric(dbp_ep68wk_w12wk), baseline_dbp=as.numeric(baseline_dbp)) %>% 
  mutate(dbp_diff=(dbp_ep68wk_w12wk-baseline_dbp)/baseline_dbp) %>% lm(formula=lm_formula_dbp)


lm_formula_sbp<-as.formula('sbp_diff~cohort+entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag+insurance_class+gi_util+nutrition_util+
                             endocrinology_util+hypertension_flag+prediabetes_flag+ckd_flag+dyslipidemia_flag+
                             nafld_flag+osa_flag+pcos_flag+depression_flag+anxiety_flag+
                             eating_disorder_flag+other_obesity_drugs_flag+baseline_sbp_quartile+
                             metformin_flag+other_glucose_lowering_agents_flag+antihypertensives_flag+systemic_corticosteroids_flag')

cohort_sbp=results_tbl("cohort_matched_sbp")
lm_sbp<-cohort_sbp %>% filter(weights!=0) %>% 
  mutate(sbp_ep68wk_w12wk=as.numeric(sbp_ep68wk_w12wk), baseline_sbp=as.numeric(baseline_sbp)) %>% 
  mutate(sbp_diff=(sbp_ep68wk_w12wk-baseline_sbp)/baseline_sbp) %>% lm(formula=lm_formula_sbp)




cohort_dbp=results_tbl("cohort_matched_dbp")
lm_dbp_absolute<-cohort_dbp %>% filter(weights!=0) %>% 
  mutate(dbp_ep68wk_w12wk=as.numeric(dbp_ep68wk_w12wk), baseline_dbp=as.numeric(baseline_dbp)) %>% 
  mutate(dbp_diff=(dbp_ep68wk_w12wk-baseline_dbp)) %>% lm(formula=lm_formula_dbp)


lm_formula_sbp<-as.formula('sbp_diff~cohort+entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag+insurance_class+gi_util+nutrition_util+
                             endocrinology_util+hypertension_flag+prediabetes_flag+ckd_flag+dyslipidemia_flag+
                             nafld_flag+osa_flag+pcos_flag+depression_flag+anxiety_flag+
                             eating_disorder_flag+other_obesity_drugs_flag+baseline_sbp_quartile+
                             metformin_flag+other_glucose_lowering_agents_flag+antihypertensives_flag+systemic_corticosteroids_flag')

cohort_sbp=results_tbl("cohort_matched_sbp")
lm_sbp_absolute<-cohort_sbp %>% filter(weights!=0) %>% 
  mutate(sbp_ep68wk_w12wk=as.numeric(sbp_ep68wk_w12wk), baseline_sbp=as.numeric(baseline_sbp)) %>% 
  mutate(sbp_diff=(sbp_ep68wk_w12wk-baseline_sbp)) %>% lm(formula=lm_formula_sbp)
models=list(lm_alt,
            lm_dbp,
            lm_sbp)
models_ext=list(lm_alt,
            lm_dbp,
            lm_sbp,
            lm_dbp_absolute,
            lm_sbp_absolute)
model_cohort_df<-data.frame(model=seq(1, 3, 1),
                            cohort=c('Patients with baseline ALT and follow-up ALT around 68 week endpoint (outcome: percent difference in ALT from baseline)', 
                                     'Patients with baseline diastolic BP and follow-up diastolic BP around 68 week endpoint (outcome: percent difference in DBP from baseline)', 
                                     'Patients with baseline systolic BP and follow-up systolic BP around 68 week endpoint (outcome: percent difference in SBP from baseline)'
                                     ))
model_cohort_df_ext<-data.frame(model=seq(1, 5, 1),
                            cohort=c('Patients with baseline ALT and follow-up ALT around 68 week endpoint (outcome: percent difference in ALT from baseline)', 
                                     'Patients with baseline diastolic BP and follow-up diastolic BP around 68 week endpoint (outcome: percent difference in DBP from baseline)', 
                                     'Patients with baseline systolic BP and follow-up systolic BP around 68 week endpoint (outcome: percent difference in SBP from baseline)',
                                     'Patients with baseline diastolic BP and follow-up diastolic BP around 68 week endpoint (outcome: absolute difference in DBP from baseline)', 
                                     'Patients with baseline systolic BP and follow-up systolic BP around 68 week endpoint (outcome: absolute difference in SBP from baseline)'
                            ))
summary_table <- imap_dfr(
  models,
  ~ tidy(.x, conf.int = TRUE) %>%
    mutate(model = .y) %>%
    select(
      model,
      term,
      estimate,
      std.error,
      statistic,
      p.value,
      conf.low,
      conf.high
    )
) %>% inner_join(model_cohort_df, by='model')

summary_table_ext <- imap_dfr(
  models_ext,
  ~ tidy(.x, conf.int = TRUE) %>%
    mutate(model = .y) %>%
    select(
      model,
      term,
      estimate,
      std.error,
      statistic,
      p.value,
      conf.low,
      conf.high
    )
) %>% inner_join(model_cohort_df_ext, by='model')

summary_table %>% 
  mutate(p.value=as.numeric(round(p.value, 8))) %>% 
  output_tbl('analysis_summary_table_expanded_labs')


summary_table_ext %>% 
  mutate(p.value=as.numeric(round(p.value, 8))) %>% 
  output_tbl('analysis_summary_table_expanded_labs_ext')




summary_table_final<-summary_table %>%
  filter(term=='cohort1')
library(marginaleffects)
get_marginal<-function(model, cohort_level, coef){
  avg_predictions(
    model,
    variables = "cohort",
    conf_level = 0.95
  ) %>% filter(cohort==!!cohort_level) %>% pull(!!coef)
}

summary_table_final$mean_cohort_0<-sapply(models, get_marginal, cohort_level=0, coef='estimate')
summary_table_final$CI_low_cohort_0<-sapply(models, get_marginal, cohort_level=0, coef='conf.low')
summary_table_final$CI_high_cohort_0<-sapply(models, get_marginal, cohort_level=0, coef='conf.high')
summary_table_final$mean_cohort_1<-sapply(models, get_marginal, cohort_level=1, coef='estimate')
summary_table_final$CI_low_cohort_1<-sapply(models, get_marginal, cohort_level=1, coef='conf.low')
summary_table_final$CI_high_cohort_1<-sapply(models, get_marginal, cohort_level=1, coef='conf.high')


summary_table_final_ext<-summary_table_ext %>%
  filter(term=='cohort1')
summary_table_final_ext$mean_cohort_0<-sapply(models_ext, get_marginal, cohort_level=0, coef='estimate')
summary_table_final_ext$CI_low_cohort_0<-sapply(models_ext, get_marginal, cohort_level=0, coef='conf.low')
summary_table_final_ext$CI_high_cohort_0<-sapply(models_ext, get_marginal, cohort_level=0, coef='conf.high')
summary_table_final_ext$mean_cohort_1<-sapply(models_ext, get_marginal, cohort_level=1, coef='estimate')
summary_table_final_ext$CI_low_cohort_1<-sapply(models_ext, get_marginal, cohort_level=1, coef='conf.low')
summary_table_final_ext$CI_high_cohort_1<-sapply(models_ext, get_marginal, cohort_level=1, coef='conf.high')

########################################################################

cohorts<-c('Patients with baseline HbA1c and follow-up HbA1c around 68 week endpoint', 
           'Patients with baseline glucose and follow-up glucose around 68 week endpoint', 
           'Patients with baseline total cholesterol and follow-up total cholesterol around 68 week endpoint', 
           'Patients with baseline HDL cholesterol and follow-up HDL cholesterol around 68 week endpoint', 
           'Patients with baseline LDL cholesterol and follow-up LDL cholesterol around 68 week endpoint', 
           'Patients with baseline triglycerides and follow-up triglycerides around 68 week endpoint', 
           'Patients with baseline ALT and follow-up ALT around 68 week endpoint', 
           'Patients with baseline diastolic BP and follow-up diastolic BP around 68 week endpoint', 
           'Patients with baseline systolic BP and follow-up systolic BP around 68 week endpoint')

n_treated<-c(
  results_tbl('cohort_matched_hba1c') %>% filter(cohort=="1") %>%  distinct_ct,
  results_tbl('cohort_matched_glucose') %>% filter(cohort=="1") %>%  distinct_ct,
  results_tbl('cohort_matched_total_cholesterol') %>% filter(cohort=="1") %>%  distinct_ct,
  results_tbl('cohort_matched_hdl_cholesterol') %>% filter(cohort=="1") %>%  distinct_ct,
  results_tbl('cohort_matched_ldl_cholesterol') %>% filter(cohort=="1") %>%  distinct_ct,
  results_tbl('cohort_matched_triglycerides') %>% filter(cohort=="1") %>%  distinct_ct,
  results_tbl('cohort_matched_alt') %>% filter(cohort=="1") %>%  distinct_ct,
  results_tbl('cohort_matched_dbp') %>% filter(cohort=="1")%>% distinct_ct,
  results_tbl('cohort_matched_sbp') %>% filter(cohort=="1")%>% distinct_ct)
matching_results<-c('No, SMD>0.1 for obesity class [max SMD 0.15]', 
                    'No, SMDs>0.1 for obesity class and age [max SMD 0.14]',
                    'No, SMDs>0.1 for site and age [max SMD 0.14]', 
                    'No, SMDs>0.1 for obesity class and age [max SMD 0.13]', 
                    'No, SMDs>0.1 for site, obesity class, and cohort entry period [max SMD 0.16]', 
                    'No: SMDs>0.1 for obesity class and cohort entry period [max SMD 0.12]', 
                    'Sucessfully balanced',
                    'Successfully balanced',
                    'Successfully balanced')
matching_df<-as.data.frame(cbind(cohorts, n_treated, matching_results))

summary_table_final<-matching_df %>% left_join(summary_table_final, by=c('cohorts'='cohort'))

summary_table_final %>% 
  mutate(p.value=as.numeric(round(p.value, 8))) %>% 
  output_tbl('analysis_summary_table_labs')






### other outcomes (not matched)

lm_formula_hba1c<-as.formula('hba1c_diff~cohort+entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag+insurance_class+gi_util+nutrition_util+
                             endocrinology_util+hypertension_flag+prediabetes_flag+ckd_flag+dyslipidemia_flag+
                             nafld_flag+osa_flag+pcos_flag+depression_flag+anxiety_flag+
                             eating_disorder_flag+other_obesity_drugs_flag+baseline_hba1c_quartile+
                             metformin_flag+other_glucose_lowering_agents_flag+antihypertensives_flag+systemic_corticosteroids_flag')

cohort_hba1c=results_tbl("cohort_matched_hba1c")
lm_hba1c<-cohort_hba1c %>% filter(weights!=0) %>% 
  mutate(hba1c_ep68wk_w12wk=as.numeric(hba1c_ep68wk_w12wk), baseline_hba1c=as.numeric(baseline_hba1c)) %>% 
  mutate(hba1c_diff=(hba1c_ep68wk_w12wk-baseline_hba1c)/baseline_hba1c) %>% lm(formula=lm_formula_hba1c)


lm_formula_glucose<-as.formula('glucose_diff~cohort+entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag+insurance_class+gi_util+nutrition_util+
                             endocrinology_util+hypertension_flag+prediabetes_flag+ckd_flag+dyslipidemia_flag+
                             nafld_flag+osa_flag+pcos_flag+depression_flag+anxiety_flag+
                             eating_disorder_flag+other_obesity_drugs_flag+baseline_glucose_quartile+
                             metformin_flag+other_glucose_lowering_agents_flag+antihypertensives_flag+systemic_corticosteroids_flag')

cohort_glucose=results_tbl("cohort_matched_glucose")
lm_glucose<-cohort_glucose %>% filter(weights!=0) %>% 
  mutate(glucose_ep68wk_w12wk=as.numeric(glucose_ep68wk_w12wk), baseline_glucose=as.numeric(baseline_glucose)) %>% 
  mutate(glucose_diff=(glucose_ep68wk_w12wk-baseline_glucose)/baseline_glucose) %>% lm(formula=lm_formula_glucose)



lm_formula_total_cholesterol<-as.formula('total_cholesterol_diff~cohort+entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag+insurance_class+gi_util+nutrition_util+
                             endocrinology_util+hypertension_flag+prediabetes_flag+ckd_flag+dyslipidemia_flag+
                             nafld_flag+osa_flag+pcos_flag+depression_flag+anxiety_flag+
                             eating_disorder_flag+other_obesity_drugs_flag+baseline_total_cholesterol_quartile+
                             metformin_flag+other_glucose_lowering_agents_flag+antihypertensives_flag+systemic_corticosteroids_flag')

cohort_total_cholesterol=results_tbl("cohort_matched_total_cholesterol")
lm_total_cholesterol<-cohort_total_cholesterol %>% filter(weights!=0) %>% 
  mutate(total_cholesterol_ep68wk_w12wk=as.numeric(total_cholesterol_ep68wk_w12wk), baseline_total_cholesterol=as.numeric(baseline_total_cholesterol)) %>% 
  mutate(total_cholesterol_diff=(total_cholesterol_ep68wk_w12wk-baseline_total_cholesterol)/baseline_total_cholesterol) %>% lm(formula=lm_formula_total_cholesterol)



lm_formula_hdl_cholesterol<-as.formula('hdl_cholesterol_diff~cohort+entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag+insurance_class+gi_util+nutrition_util+
                             endocrinology_util+hypertension_flag+prediabetes_flag+ckd_flag+dyslipidemia_flag+
                             nafld_flag+osa_flag+pcos_flag+depression_flag+anxiety_flag+
                             eating_disorder_flag+other_obesity_drugs_flag+baseline_hdl_cholesterol_quartile+
                             metformin_flag+other_glucose_lowering_agents_flag+antihypertensives_flag+systemic_corticosteroids_flag')

cohort_hdl_cholesterol=results_tbl("cohort_matched_hdl_cholesterol")
lm_hdl_cholesterol<-cohort_hdl_cholesterol %>% filter(weights!=0) %>% 
  mutate(hdl_cholesterol_ep68wk_w12wk=as.numeric(hdl_cholesterol_ep68wk_w12wk), baseline_hdl_cholesterol=as.numeric(baseline_hdl_cholesterol)) %>% 
  mutate(hdl_cholesterol_diff=(hdl_cholesterol_ep68wk_w12wk-baseline_hdl_cholesterol)/baseline_hdl_cholesterol) %>% lm(formula=lm_formula_hdl_cholesterol)



lm_formula_ldl_cholesterol<-as.formula('ldl_cholesterol_diff~cohort+entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag+insurance_class+gi_util+nutrition_util+
                             endocrinology_util+hypertension_flag+prediabetes_flag+ckd_flag+dyslipidemia_flag+
                             nafld_flag+osa_flag+pcos_flag+depression_flag+anxiety_flag+
                             eating_disorder_flag+other_obesity_drugs_flag+baseline_ldl_cholesterol_quartile+
                             metformin_flag+other_glucose_lowering_agents_flag+antihypertensives_flag+systemic_corticosteroids_flag')

cohort_ldl_cholesterol=results_tbl("cohort_matched_ldl_cholesterol")
lm_ldl_cholesterol<-cohort_ldl_cholesterol %>% filter(weights!=0) %>% 
  mutate(ldl_cholesterol_ep68wk_w12wk=as.numeric(ldl_cholesterol_ep68wk_w12wk), baseline_ldl_cholesterol=as.numeric(baseline_ldl_cholesterol)) %>% 
  mutate(ldl_cholesterol_diff=(ldl_cholesterol_ep68wk_w12wk-baseline_ldl_cholesterol)/baseline_ldl_cholesterol) %>% lm(formula=lm_formula_ldl_cholesterol)



lm_formula_triglycerides<-as.formula('triglycerides_diff~cohort+entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag+insurance_class+gi_util+nutrition_util+
                             endocrinology_util+hypertension_flag+prediabetes_flag+ckd_flag+dyslipidemia_flag+
                             nafld_flag+osa_flag+pcos_flag+depression_flag+anxiety_flag+
                             eating_disorder_flag+other_obesity_drugs_flag+baseline_triglycerides_quartile+
                             metformin_flag+other_glucose_lowering_agents_flag+antihypertensives_flag+systemic_corticosteroids_flag')

cohort_triglycerides=results_tbl("cohort_matched_triglycerides")
lm_triglycerides<-cohort_triglycerides %>% filter(weights!=0) %>% 
  mutate(triglycerides_ep68wk_w12wk=as.numeric(triglycerides_ep68wk_w12wk), baseline_triglycerides=as.numeric(baseline_triglycerides)) %>% 
  mutate(triglycerides_diff=(triglycerides_ep68wk_w12wk-baseline_triglycerides)/baseline_triglycerides) %>% lm(formula=lm_formula_triglycerides)


models_extra=list(lm_hba1c,
            lm_glucose,
            lm_total_cholesterol,
            lm_hdl_cholesterol,
            lm_ldl_cholesterol,
            lm_triglycerides)


model_cohort_df_extra<-data.frame(model=seq(1, 6, 1),
                            cohort=c('Patients with baseline HbA1c and follow-up HbA1c around 68 week endpoint', 
                                     'Patients with baseline glucose and follow-up glucose around 68 week endpoint', 
                                     'Patients with baseline total cholesterol and follow-up total cholesterol around 68 week endpoint', 
                                     'Patients with baseline HDL cholesterol and follow-up HDL cholesterol around 68 week endpoint', 
                                     'Patients with baseline LDL cholesterol and follow-up LDL cholesterol around 68 week endpoint', 
                                     'Patients with baseline triglycerides and follow-up triglycerides around 68 week endpoint'))

summary_table_extra <- imap_dfr(
  models_extra,
  ~ tidy(.x, conf.int = TRUE) %>%
    mutate(model = .y) %>%
    select(
      model,
      term,
      estimate,
      std.error,
      statistic,
      p.value,
      conf.low,
      conf.high
    )
) %>% inner_join(model_cohort_df_extra, by='model')

summary_table_extra %>% 
  mutate(p.value=as.numeric(round(p.value, 8))) %>% 
  output_tbl('analysis_summary_table_expanded_labs_extra')

summary_table_final_extra<-summary_table_extra %>%
  filter(term=='cohort1')


summary_table_final_extra$mean_cohort_0<-sapply(models_extra, get_marginal, cohort_level=0, coef='estimate')
summary_table_final_extra$CI_low_cohort_0<-sapply(models_extra, get_marginal, cohort_level=0, coef='conf.low')
summary_table_final_extra$CI_high_cohort_0<-sapply(models_extra, get_marginal, cohort_level=0, coef='conf.high')
summary_table_final_extra$mean_cohort_1<-sapply(models_extra, get_marginal, cohort_level=1, coef='estimate')
summary_table_final_extra$CI_low_cohort_1<-sapply(models_extra, get_marginal, cohort_level=1, coef='conf.low')
summary_table_final_extra$CI_high_cohort_1<-sapply(models_extra, get_marginal, cohort_level=1, coef='conf.high')

summary_table_final_extra<-matching_df %>%
  filter(cohorts %in% c('Patients with baseline HbA1c and follow-up HbA1c around 68 week endpoint', 
                        'Patients with baseline glucose and follow-up glucose around 68 week endpoint', 
                        'Patients with baseline total cholesterol and follow-up total cholesterol around 68 week endpoint', 
                        'Patients with baseline HDL cholesterol and follow-up HDL cholesterol around 68 week endpoint', 
                        'Patients with baseline LDL cholesterol and follow-up LDL cholesterol around 68 week endpoint', 
                        'Patients with baseline triglycerides and follow-up triglycerides around 68 week endpoint')) %>% 
  left_join(summary_table_final_extra, by=c('cohorts'='cohort'))

summary_table_final_extra %>% 
  mutate(p.value=as.numeric(round(p.value, 8))) %>% 
  output_tbl('analysis_summary_table_labs_extra')





## dbp and sbp absolute

lm_dbp_absolute<-cohort_dbp %>% filter(weights!=0) %>% 
  mutate(dbp_ep68wk_w12wk=as.numeric(dbp_ep68wk_w12wk), baseline_dbp=as.numeric(baseline_dbp)) %>% 
  mutate(dbp_diff=(dbp_ep68wk_w12wk-baseline_dbp)) %>% lm(formula=lm_formula_dbp)


lm_sbp_absolute<-cohort_sbp %>% filter(weights!=0) %>% 
  mutate(sbp_ep68wk_w12wk=as.numeric(sbp_ep68wk_w12wk), baseline_sbp=as.numeric(baseline_sbp)) %>% 
  mutate(sbp_diff=(sbp_ep68wk_w12wk-baseline_sbp)) %>% lm(formula=lm_formula_sbp)

