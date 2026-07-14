### GLOBAL SETTINGS ###
STUDY_START_DATE=as.Date("12-1-2022")
AGE_MIN=12
AGE_MAX=21
BMI_WEEKS_WINDOW=12L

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

semaglutide_rx %>% mutate(drug_type='semaglutide') %>% 
  dplyr::union_all(liraglutide_rx %>% mutate(drug_type='liraglutide')) %>%
  dplyr::union(tirzepatide_rx %>% mutate(drug_type='tirzepatide')) %>%
  inner_join(valid_date_and_sex %>% dplyr::select(person_id, birth_date), by='person_id') %>%
  output_tbl('glp_1_rx')

## (C1) Of (B), patients treated (ever) with semaglutide
append_sum(cohort='(C1) Of (B), patients treated (ever) with semaglutide', persons=semaglutide_rx %>% distinct_ct, 'TRUE'=TRUE)
## (C2) Of (B), patients treated (ever) with liraglutide
append_sum(cohort='(C2) Of (B), patients treated (ever) with liraglutide', persons=liraglutide_rx %>% distinct_ct, 'TRUE'=TRUE)
## (C3) Of (B), patients treated (ever) with tirzepatide
append_sum(cohort='(C3) Of (B), patients treated (ever) with tirzepatide', persons=tirzepatide_rx %>% distinct_ct, 'TRUE'=TRUE)

## (C) Of (B), patients treated with any GLP-1 RA (ever)
append_sum(cohort='(T1) Of (B), patients treated with any of semaglutide/liragtluide/tirzepatide (ever)', persons=results_tbl('glp_1_rx_all_expanded') %>% distinct_ct, 'TRUE'=TRUE)

glp1_rx_date_res<-results_tbl('glp_1_rx') %>%
  group_by(person_id) %>%
  slice_min(drug_exposure_start_date, with_ties=FALSE) %>% 
  ungroup %>% 
  filter(drug_exposure_start_date>STUDY_START_DATE) %>%
  output_tbl('glp1_rx_date_res')

## (D) Of (C), patients with earliest qualifying GLP-1RA rx after 12/1/2022
append_sum(cohort='(T2) Of (T1), patients with earliest qualifying GLP-1RA rx after 12/1/2022', persons=results_tbl('glp1_rx_date_res') %>% distinct_ct, 'TRUE'=TRUE)

glp1_rx_age_res<-results_tbl('glp1_rx_date_res') %>%
  select(person_id, cohort_entry_date=drug_exposure_start_date, drug_type, index_visit_occurrence_id=visit_occurrence_id, site, birth_date, index_provider_id=provider_id) %>%
  mutate(age_mos=date_diff('month', birth_date, cohort_entry_date),
         age_years=date_diff('year', birth_date, cohort_entry_date))  %>%
  filter(age_years>=AGE_MIN, age_years<AGE_MAX) %>%
  output_tbl('glp1_rx_age_res')
  
## (E) Of (D), patients of age >=12 and <21 at earliest qualifying GLP1_RA rx
append_sum(cohort='(T3) Of (T2), patients of age >=12 and <21 at earliest qualifying GLP1_RA rx', persons=results_tbl('glp1_rx_age_res') %>% distinct_ct, 'TRUE'=TRUE)


op_visits<-cdm_tbl('visit_occurrence') %>% 
  filter(visit_concept_id %in% c(9202L,9203L)) %>% select(-site)
treated_w_op_vis_prior<-results_tbl('glp1_rx_age_res') %>%
  inner_join(op_visits, by='person_id') %>%
  filter(visit_start_date<cohort_entry_date, visit_start_date>date_add('month', -12L, cohort_entry_date)) %>% 
  distinct(person_id, cohort_entry_date, drug_type, site, age_mos, age_years, index_visit_occurrence_id, index_provider_id) %>% 
  output_tbl('treated_w_op_vis_prior')

## (F) Of (E), patients with an outpatient visit (excluding non-physician) in the 12 months strictly prior to index date
append_sum(cohort='(T4) Of (T3), patients with an outpatient visit (excluding non-physician) in the 12 months strictly prior to index date', 
           persons=results_tbl('treated_w_op_vis_prior') %>% distinct_ct, 'TRUE'=TRUE)


### get BMI, 95th percenitle, percent of 95th.
bmi_cdc_crosswalk=read.csv('./specs/bmi_cdc_crosswalk.csv') %>%
  output_tbl('bmi_cdc_crosswalk')
bmi_cdc_full_crosswalk<-read.csv('./specs/bmi_cdc_full_crosswalk.csv') %>%
  mutate(sex_cat=case_when(sex==1~"Male", TRUE~"Female"),
         age_mos=ceiling(agemos)) %>% filter(agemos!=240.0) %>% 
  select(sex_cat, age_mos, p95=P95, p85=P85) %>% 
  output_tbl('bmi_cdc_full_crosswalk')
## alt approach:
## get bmi percentiles linked to bmi values
## get bmi values that are not linked to bmi percentiles
## union



bmi_perc_val_tbl<-cdm_tbl('measurement_anthro') %>% 
  inner_join(cdm_tbl('person') %>% select(person_id, birth_date), by='person_id') %>% 
  filter(measurement_concept_id==2000000043L) %>%
#  filter(!is.na(value_as_number), value_as_number>=-4, value_as_number<=8) %>% 
  mutate(bmi_measurement_id=as.integer(regexp_extract(value_source_value, '\\d+'))) %>% 
  select(bmi_z_measurement_id=measurement_id, person_id, bmi_date=measurement_date, bmi_z=value_as_number, bmi_measurement_id) %>%
  mutate(bmi_percentile=normal_cdf(0, 1, bmi_z)) %>%
  inner_join(cdm_tbl("measurement_anthro") %>% filter(measurement_concept_id==3038553L) %>% select(bmi_measurement_id=measurement_id, bmi=value_as_number), by='bmi_measurement_id') 
  #mutate(bmi_date=case_when(is.na(bmi_date)~bmi_alt_date, TRUE~bmi_date)) %>% 
  #select(-bmi_alt_date)
bmi_val_no_perc_tbl<-cdm_tbl("measurement_anthro") %>% filter(measurement_concept_id==3038553L) %>% 
  anti_join(bmi_perc_val_tbl, by=c('measurement_id'='bmi_measurement_id')) %>%
  select(person_id, bmi_date=measurement_date, bmi=value_as_number, bmi_measurement_id=measurement_id) %>%
  mutate(bmi_z_measurement_id=NA, bmi_z=NA, bmi_percentile=NA)


bmi_tbl<-bmi_perc_val_tbl %>%
  dplyr::union_all(bmi_val_no_perc_tbl) 

####### BMI check ########
bmi_values<-cdm_tbl("measurement_anthro") %>% 
  filter(measurement_concept_id==3038553L) %>%
  inner_join(cdm_tbl('person') %>% select(person_id, birth_date), by='person_id') %>% 
  mutate(age_mos=date_diff('month', birth_date, measurement_date),
         age_years=date_diff('year', birth_date, measurement_date))  %>%
  group_by(age_mos) %>%
  summarize(n_measurements=n(), n_persons=n_distinct(person_id)) %>% collect
  



###########################






# patients w plausible BMI in 3 months prior
treated_w_bmi_prior<-results_tbl('treated_w_op_vis_prior') %>% 
  inner_join(bmi_tbl, by='person_id') %>%
  filter(bmi_date<=cohort_entry_date, bmi_date>date_add('day', -90L, cohort_entry_date)) %>%
  filter(bmi>=8, bmi<=100) %>%
  group_by(person_id) %>% 
  slice_max(bmi_date) %>%
  ungroup %>%
  output_tbl('treated_w_bmi_prior')
## (G) Of (F), patients with BMI measurement in the days prior to or on index date.
append_sum(cohort='(T5) Of (T4), patients with BMI measurement in the 90 days prior to or on index date', 
           persons=results_tbl('treated_w_bmi_prior') %>% distinct_ct, 'TRUE'=TRUE)

treated_above_95<-results_tbl('treated_w_bmi_prior') %>%
  mutate(effective_age_mos=case_when(age_mos>241~241, TRUE~age_mos)) %>% 
  inner_join(cdm_tbl('person') %>% select(person_id, gender_concept_id), by=c('person_id')) %>% 
  mutate(sex_cat = case_when(gender_concept_id == 8507L ~ 'Male',
                             gender_concept_id == 8532L ~ 'Female')) %>%
  select(-gender_concept_id) %>% 
  inner_join(results_tbl('bmi_cdc_full_crosswalk'), by=c('sex_cat', 'effective_age_mos'='age_mos')) %>% 
  filter(bmi>=p95) %>%
  output_tbl('treated_w_qual_bmi')
append_sum(cohort='(T6) Of (T5), patients with baseline BMI>=95th percentile', 
           persons=results_tbl('treated_w_qual_bmi') %>% distinct_ct, 'TRUE'=TRUE)

## No other GLP-1 in the 12 months before index date
glp1_prior_exclude<-results_tbl('treated_w_qual_bmi') %>%
  inner_join(results_tbl('glp_1_rx_all_expanded'), by='person_id') %>%
  filter(drug_exposure_start_date<cohort_entry_date, drug_exposure_start_date>date_add('day', -365L, cohort_entry_date)) %>%
  distinct(person_id)

treated_w_no_glp1_prior<-results_tbl('treated_w_qual_bmi') %>%
  anti_join(glp1_prior_exclude, by='person_id') %>%
  output_tbl('treated_w_no_glp1_prior')
append_sum(cohort='(T7) Of (T6), patients with no GLP-1 (including dulaglutide, exenatide, and lixisenatide) in the 365 days prior to (but not including) cohort entry date', 
           persons=results_tbl('treated_w_no_glp1_prior') %>% distinct_ct, 'TRUE'=TRUE)


## no other pharmacologic treatment of obesity in the 90 days prior
other_obesity_drugs_prior<-results_tbl('treated_w_no_glp1_prior') %>%
  inner_join(cdm_tbl('drug_exposure'), by='person_id') %>%
  inner_join(load_codeset('obesity_drug_codes'), by=c('drug_concept_id'='concept_id')) %>%
  filter(drug_exposure_start_date<=cohort_entry_date, drug_exposure_start_date>date_add('day', -90L, cohort_entry_date)) %>%
  distinct(person_id)

treated_w_no_obesity_rx_prior<-results_tbl('treated_w_no_glp1_prior') %>%
  anti_join(other_obesity_drugs_prior, by='person_id') %>%
  output_tbl('treated_w_no_obesity_rx_prior')

append_sum(cohort='(T8) Of (T7), patients with no other pharmacologic treatment of obesity in the 90 days prior to cohort entry date', 
           persons=results_tbl('treated_w_no_obesity_rx_prior') %>% distinct_ct, 'TRUE'=TRUE)

## patients with no bariatric procedures prior
bariatric_procedures_annotated<-load_codeset('bariatric_procedures_annotated')
bariatric_exclude_from_treated<-bariatric_procedures_annotated %>% filter(exclude_from_treated=='yes')
cohort_w_bariatric_flag<-make_proc_history_flag(
  cohort=results_tbl('treated_w_no_obesity_rx_prior'),
  codeset=bariatric_exclude_from_treated,
  flag_colname='bariatric_surgery_flag',
  days_before=10000L
)
treated_w_no_bariatric_px<-cohort_w_bariatric_flag %>% 
  filter(bariatric_surgery_flag==0) %>% 
  select(-bariatric_surgery_flag) %>%
  output_tbl('treated_w_no_bariatric_px_prior')
append_sum(cohort='(T9) Of (T8), patients with no prior surgical obesity treatment', 
           persons=results_tbl('treated_w_no_bariatric_px_prior') %>% distinct_ct, 'TRUE'=TRUE)


## no prior t1d
metformin_codeset_local<-read.csv('./specs/metformin.csv')
metformin_codeset<-metformin_codeset_local %>% select(concept_id) %>% output_tbl('metformin_codeset_temp')

treated_diabetes_history_pre<-results_tbl('treated_w_no_bariatric_px_prior') %>%
  get_diabetes_history_rev() %>%
  get_prediabetes_history_rev()


treated_diabetes_history<-treated_diabetes_history_pre %>%
  #mutate(t1d_flag=as.integer(t1d_flag), t2d_flag=as.integer(t2d_flag)) %>% 
  classify_diabetes(metformin_codeset=results_tbl('metformin_codeset_temp')) 



treated_w_no_t1d<-treated_diabetes_history %>% filter(t1d_flag==0) %>% select(-t1d_flag, -diabetes_unsure_flag) %>%
  output_tbl('treated_w_no_t1d')
append_sum(cohort='(T10) Of (T9), patients with no history of T1D', 
           persons=results_tbl('treated_w_no_t1d') %>% distinct_ct, 'TRUE'=TRUE)

## no pancreatitis
treated_w_no_pancreatitis<-results_tbl('treated_w_no_t1d') %>%
  make_dx_history_flag(cohort=., codeset=load_codeset('dx_pancreatitis'), flag_colname='pancreatitis_flag', days_before=10000L) %>%
  filter(pancreatitis_flag==0) %>% select(-pancreatitis_flag) %>%
  output_tbl('treated_w_no_pancreatitis')
append_sum(cohort='(T11) Of (T10), patients with no history of pancreatitis', 
           persons=results_tbl('treated_w_no_pancreatitis') %>% distinct_ct, 'TRUE'=TRUE)

## no mtc/men2
treated_w_no_mtcmen2<-results_tbl('treated_w_no_pancreatitis') %>%
  make_dx_history_flag(cohort=., codeset=load_codeset('dx_mtc_men2'), flag_colname='mtc_men2_flag', days_before=10000L) %>%
  filter(mtc_men2_flag==0) %>% select(-mtc_men2_flag) %>%
  output_tbl('treated_w_no_mtcmen2')
append_sum(cohort='(T12) Of (T11), patients with no history of MTC/MEN2', 
           persons=results_tbl('treated_w_no_mtcmen2') %>% distinct_ct, 'TRUE'=TRUE)


## no hypothalamic causes
treated_w_no_hypothalamic_causes<-results_tbl('treated_w_no_mtcmen2') %>%
  make_dx_history_flag(cohort=., codeset=load_codeset('dx_hypothalamic_causes'), flag_colname='hypothalamic_causes_flag', days_before=10000L) %>%
  filter(hypothalamic_causes_flag==0) %>% select(-hypothalamic_causes_flag) %>%
  output_tbl('treated_w_no_hypothalamic_causes')
append_sum(cohort='(T13) Of (T12), patients with no history of hypothalamic causes of obesity', 
           persons=results_tbl('treated_w_no_hypothalamic_causes') %>% distinct_ct, 'TRUE'=TRUE)

## no uncontrolled thyroid disease
treated_w_no_uncontrolled_thyroid_disease<-results_tbl('treated_w_no_hypothalamic_causes') %>%
  make_dx_history_flag(cohort=., codeset=load_codeset('dx_uncontrolled_thyroid_disease'), flag_colname='uncontrolled_thyroid_disease_flag', days_before=10000L) %>%
  filter(uncontrolled_thyroid_disease_flag==0) %>% select(-uncontrolled_thyroid_disease_flag) %>%
  output_tbl('treated_w_no_uncontrolled_thyroid_disease')
append_sum(cohort='(T14) Of (T13), patients with no history of uncontrolled thyroid disease', 
           persons=results_tbl('treated_w_no_uncontrolled_thyroid_disease') %>% distinct_ct, 'TRUE'=TRUE)
## no syndromic obesity
treated_w_no_syndromic_obesity<-results_tbl('treated_w_no_uncontrolled_thyroid_disease') %>%
  make_dx_history_flag(cohort=., codeset=load_codeset('dx_syndromic_obesity'), flag_colname='syndromic_obesity_flag', days_before=10000L) %>%
  filter(syndromic_obesity_flag==0) %>% select(-syndromic_obesity_flag) %>%
  output_tbl('treated_w_no_syndromic_obesity')
append_sum(cohort='(T15) Of (T14), patients with no history of syndromic obesity', 
           persons=results_tbl('treated_w_no_syndromic_obesity') %>% distinct_ct, 'TRUE'=TRUE)


## bmi outcome availability at 68 weeks
cohort=results_tbl('treated_w_no_syndromic_obesity') %>%
  rename(baseline_bmi_z_measurement_id=bmi_z_measurement_id, baseline_bmi_date=bmi_date, baseline_bmi_z=bmi_z, 
         baseline_bmi_measurement_id=bmi_measurement_id, baseline_bmi_percentile=bmi_percentile, baseline_bmi=bmi,
         baseline_p95=p95, baseline_p85=p85)
bmi_tbl_plaus<-bmi_tbl %>%   filter(bmi>=8, bmi<=100)
treated_bmi_68_12<-get_followup_bmi(cohort=cohort,
                                    bmi_tbl=bmi_tbl_plaus,
                                    endpoint_weeks=68,
                                    window_weeks=12)

treated_final_68<-treated_bmi_68_12 %>%
  output_tbl('treated_final_68')
append_sum(cohort='(T16) Of (T15), patients with follow-up BMI available within 12 weeks of 68 weeks', 
           persons=results_tbl('treated_final_68') %>% distinct_ct, 'TRUE'=TRUE)


## Now untreated cohort
# U1 No GLP-1 ever
# U2 OP visit after 12/1/2022
# U3  age >=12 and <21 at qualifying op visit
# U4 OP visit prior to qualifying one
# U5 baseline BMI available before qualifying visit
# U6 baseline BMI >=95th percentile
# (select random such visit as cohort entry date)
# U7 No GLP1 treatment prior to qualifying visit
# U8 No other pharmacologic treatment of obesity
# U9 no other surgical treatment
# U10 no T1D
# U11 no pancreatitis
# U12 no MTC/MEN2
# U13 no hypothalamic causes
# U14 no uncontrolled thyroid disease
# U15 no syndromic obesity
# U16 follow-up BMI available

