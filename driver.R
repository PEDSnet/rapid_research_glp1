### GLOBAL SETTINGS ###
STUDY_START_DATE=as.Date("2022-12-01")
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
  filter(visit_concept_id %in% c(9202L)) %>% select(-site)
treated_w_op_vis_prior<-results_tbl('glp1_rx_age_res') %>%
  inner_join(op_visits, by='person_id') %>%
  filter(visit_start_date<cohort_entry_date, visit_start_date>date_add('month', -12L, cohort_entry_date)) %>% 
  distinct(person_id, cohort_entry_date, drug_type, site, age_mos, age_years, index_visit_occurrence_id, index_provider_id) %>% 
  output_tbl('treated_w_op_vis_prior')

## (F) Of (E), patients with an outpatient visit (excluding non-physician) in the 12 months strictly prior to index date
append_sum(cohort='(T4) Of (T3), patients with an outpatient (excluding non-physician) in the 12 months strictly prior to index date', 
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
#bmi_values<-cdm_tbl("measurement_anthro") %>% 
#  filter(measurement_concept_id==3038553L) %>%
#  inner_join(cdm_tbl('person') %>% select(person_id, birth_date), by='person_id') %>% 
#  mutate(age_mos=date_diff('month', birth_date, measurement_date),
#         age_years=date_diff('year', birth_date, measurement_date))  %>%
#  group_by(age_mos) %>%
#  summarize(n_measurements=n(), n_persons=n_distinct(person_id)) %>% collect
###########################

# patients w plausible BMI in 3 months prior
treated_w_bmi_prior<-results_tbl('treated_w_op_vis_prior') %>% 
  inner_join(bmi_tbl, by='person_id') %>%
  filter(bmi_date<=cohort_entry_date, bmi_date>date_add('day', -90L, cohort_entry_date)) %>%
  filter(bmi>=8, bmi<=100) %>%
  group_by(person_id) %>% 
  slice_max(bmi_date, with_ties=FALSE) %>%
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

treated_bmi_42_12<-get_followup_bmi(cohort=cohort,
                                    bmi_tbl=bmi_tbl_plaus,
                                    endpoint_weeks=42,
                                    window_weeks=12)

treated_final_42<-treated_bmi_42_12 %>%
  output_tbl('treated_final_42')
append_sum(cohort='(T17) Of (T15), patients with follow-up BMI available within 12 weeks of 42 weeks', 
           persons=results_tbl('treated_final_42') %>% distinct_ct, 'TRUE'=TRUE)

treated_bmi_104_12<-get_followup_bmi(cohort=cohort,
                                     bmi_tbl=bmi_tbl_plaus,
                                     endpoint_weeks=104,
                                     window_weeks=12)

treated_final_104<-treated_bmi_104_12 %>%
  output_tbl('treated_final_104')
append_sum(cohort='(T18) Of (T15), patients with follow-up BMI available within 12 weeks of 104 weeks', 
           persons=results_tbl('treated_final_104') %>% distinct_ct, 'TRUE'=TRUE)


## Now untreated cohort
# U1 No GLP-1 ever
untreated_start<-valid_date_and_sex %>% select(person_id, birth_date, site) %>% 
  anti_join(results_tbl('glp_1_rx'), by='person_id')
append_sum(cohort='(U1) Of (B), patients with no prescriptions of any of semaglutide/liragtluide/tirzepatide (ever)', persons=untreated_start %>% distinct_ct, 'TRUE'=TRUE)
# U2 OP visit after 12/1/2022
untreated_vis_date_res<-untreated_start %>%
  inner_join(cdm_tbl('visit_occurrence') %>% filter(visit_concept_id %in% c(9202L)), by='person_id') %>% 
  filter(visit_start_date>STUDY_START_DATE)
append_sum(cohort='(U2) Of (U1), patients with outpatient physician visit after 12/1/2022', persons=untreated_vis_date_res %>% distinct_ct, 'TRUE'=TRUE)
# U3  age >=12 and <21 at qualifying op visit
untreated_vis_age_res<-untreated_vis_date_res %>%
  mutate(age_mos=date_diff('month', birth_date, visit_start_date),
         age_years=date_diff('year', birth_date, visit_start_date))  %>%
  filter(age_years>=AGE_MIN, age_years<AGE_MAX)
append_sum(cohort='(U3) Of (U2), patients aged >=12 and <21 years at outpatient physician visit after 12/1/2022', persons=untreated_vis_age_res %>% distinct_ct, 'TRUE'=TRUE)
# U4 OP visit prior to qualifying one
untreated_op_visits<-cdm_tbl('visit_occurrence') %>% 
  filter(visit_concept_id %in% c(9202L)) %>% 
  select(person_id, second_visit_start_date=visit_start_date)
untreated_w_op_vis_prior<-untreated_vis_age_res %>% rename(site=site.x) %>% 
  inner_join(untreated_op_visits, by='person_id') %>%
  filter(second_visit_start_date<visit_start_date, second_visit_start_date>date_add('month', -12L, visit_start_date)) %>% 
  distinct(person_id, visit_occurrence_id, visit_start_date, site, age_mos, age_years, provider_id)
append_sum(cohort='(U4) Of (U3), patients with an outpatient (excluding non-physician) in the 12 months strictly prior to qualifying visit', 
           persons=untreated_w_op_vis_prior %>% distinct_ct, 'TRUE'=TRUE)
# U5 baseline BMI available before qualifying visit
# U6 baseline BMI >=95th percentile
# (select random such visit as cohort entry date)
untreated_vis_w_bmi_prior<-untreated_w_op_vis_prior %>% 
  inner_join(bmi_tbl, by='person_id') %>%
  filter(bmi_date<=visit_start_date, bmi_date>date_add('day', -90L, visit_start_date)) %>%
  filter(bmi>=8, bmi<=100) %>%
  group_by(person_id, visit_occurrence_id) %>% 
  slice_max(bmi_date) %>%
  ungroup
append_sum(cohort='(U5) Of (U4), patients with BMI measurement in the 90 days prior to or on qualifying OP visit date', 
           persons=untreated_vis_w_bmi_prior %>% distinct_ct, 'TRUE'=TRUE)

untreated_vis_w_bmi_above_95<-untreated_vis_w_bmi_prior %>%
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
  output_tbl('untreated_w_qual_bmi')

append_sum(cohort='(U6) Of (U5), patients with baseline BMI>=95th percentile at a qualifying OP visit (CED=date of randomly chosen such visit)', 
           persons=results_tbl('untreated_w_qual_bmi') %>% distinct_ct, 'TRUE'=TRUE)




# U7 No GLP1 treatment prior to qualifying visit
## No other GLP-1 in the 12 months before index date
glp1_prior_exclude<-results_tbl('untreated_w_qual_bmi') %>%
  inner_join(results_tbl('glp_1_rx_all_expanded'), by='person_id') %>%
  filter(drug_exposure_start_date<cohort_entry_date, drug_exposure_start_date>date_add('day', -365L, cohort_entry_date)) %>%
  distinct(person_id)

untreated_w_no_glp1_prior<-results_tbl('untreated_w_qual_bmi') %>%
  anti_join(glp1_prior_exclude, by='person_id') %>%
  output_tbl('untreated_w_no_glp1_prior')
append_sum(cohort='(U7) Of (U6), patients with no GLP-1 (including dulaglutide, exenatide, and lixisenatide) in the 365 days prior to (but not including) cohort entry date', 
           persons=results_tbl('untreated_w_no_glp1_prior') %>% distinct_ct, 'TRUE'=TRUE)


# U8 No other pharmacologic treatment of obesity
## no other pharmacologic treatment of obesity in the 90 days prior
other_obesity_drugs_prior<-results_tbl('untreated_w_no_glp1_prior') %>%
  inner_join(cdm_tbl('drug_exposure'), by='person_id') %>%
  inner_join(load_codeset('obesity_drug_codes'), by=c('drug_concept_id'='concept_id')) %>%
  filter(drug_exposure_start_date<=cohort_entry_date, drug_exposure_start_date>date_add('day', -90L, cohort_entry_date)) %>%
  distinct(person_id)

untreated_w_no_obesity_rx_prior<-results_tbl('untreated_w_no_glp1_prior') %>%
  anti_join(other_obesity_drugs_prior, by='person_id') %>%
  output_tbl('untreated_w_no_obesity_rx_prior')

append_sum(cohort='(U8) Of (U7), patients with no other pharmacologic treatment of obesity in the 90 days prior to cohort entry date', 
           persons=results_tbl('untreated_w_no_obesity_rx_prior') %>% distinct_ct, 'TRUE'=TRUE)

# U9 no other surgical treatment

## patients with no bariatric procedures prior
bariatric_procedures_annotated<-load_codeset('bariatric_procedures_annotated')
bariatric_exclude_from_untreated<-bariatric_procedures_annotated %>% filter(exclude_from_treated=='yes')
cohort_w_bariatric_flag<-make_proc_history_flag(
  cohort=results_tbl('untreated_w_no_obesity_rx_prior'),
  codeset=bariatric_exclude_from_untreated,
  flag_colname='bariatric_surgery_flag',
  days_before=10000L
)
untreated_w_no_bariatric_px<-cohort_w_bariatric_flag %>% 
  filter(bariatric_surgery_flag==0) %>% 
  select(-bariatric_surgery_flag) %>%
  output_tbl('untreated_w_no_bariatric_px_prior')
append_sum(cohort='(U9) Of (U8), patients with no prior surgical obesity treatment', 
           persons=results_tbl('untreated_w_no_bariatric_px_prior') %>% distinct_ct, 'TRUE'=TRUE)

# U10 no T1D
## no prior t1d
metformin_codeset_local<-read.csv('./specs/metformin.csv')
metformin_codeset<-metformin_codeset_local %>% select(concept_id) %>% output_tbl('metformin_codeset_temp')

untreated_diabetes_history_pre<-results_tbl('untreated_w_no_bariatric_px_prior') %>%
  get_diabetes_history_rev() %>%
  get_prediabetes_history_rev()


untreated_diabetes_history<-untreated_diabetes_history_pre %>%
  #mutate(t1d_flag=as.integer(t1d_flag), t2d_flag=as.integer(t2d_flag)) %>% 
  classify_diabetes(metformin_codeset=results_tbl('metformin_codeset_temp')) 



untreated_w_no_t1d<-untreated_diabetes_history %>% filter(t1d_flag==0) %>% select(-t1d_flag, -diabetes_unsure_flag) %>%
  output_tbl('untreated_w_no_t1d')
append_sum(cohort='(U10) Of (U9), patients with no history of T1D', 
           persons=results_tbl('untreated_w_no_t1d') %>% distinct_ct, 'TRUE'=TRUE)


# U11 no pancreatitis
## no pancreatitis
untreated_w_no_pancreatitis<-results_tbl('untreated_w_no_t1d') %>%
  make_dx_history_flag(cohort=., codeset=load_codeset('dx_pancreatitis'), flag_colname='pancreatitis_flag', days_before=10000L) %>%
  filter(pancreatitis_flag==0) %>% select(-pancreatitis_flag) %>%
  output_tbl('untreated_w_no_pancreatitis')
append_sum(cohort='(U11) Of (U10), patients with no history of pancreatitis', 
           persons=results_tbl('untreated_w_no_pancreatitis') %>% distinct_ct, 'TRUE'=TRUE)

# U12 no MTC/MEN2
## no mtc/men2
untreated_w_no_mtcmen2<-results_tbl('untreated_w_no_pancreatitis') %>%
  make_dx_history_flag(cohort=., codeset=load_codeset('dx_mtc_men2'), flag_colname='mtc_men2_flag', days_before=10000L) %>%
  filter(mtc_men2_flag==0) %>% select(-mtc_men2_flag) %>%
  output_tbl('untreated_w_no_mtcmen2')
append_sum(cohort='(U12) Of (U11), patients with no history of MTC/MEN2', 
           persons=results_tbl('untreated_w_no_mtcmen2') %>% distinct_ct, 'TRUE'=TRUE)


# U13 no hypothalamic causes
## no hypothalamic causes
untreated_w_no_hypothalamic_causes<-results_tbl('untreated_w_no_mtcmen2') %>%
  make_dx_history_flag(cohort=., codeset=load_codeset('dx_hypothalamic_causes'), flag_colname='hypothalamic_causes_flag', days_before=10000L) %>%
  filter(hypothalamic_causes_flag==0) %>% select(-hypothalamic_causes_flag) %>%
  output_tbl('untreated_w_no_hypothalamic_causes')
append_sum(cohort='(U13) Of (U12), patients with no history of hypothalamic causes of obesity', 
           persons=results_tbl('untreated_w_no_hypothalamic_causes') %>% distinct_ct, 'TRUE'=TRUE)

# U14 no uncontrolled thyroid disease
untreated_w_no_uncontrolled_thyroid_disease<-results_tbl('untreated_w_no_hypothalamic_causes') %>%
  make_dx_history_flag(cohort=., codeset=load_codeset('dx_uncontrolled_thyroid_disease'), flag_colname='uncontrolled_thyroid_disease_flag', days_before=10000L) %>%
  filter(uncontrolled_thyroid_disease_flag==0) %>% select(-uncontrolled_thyroid_disease_flag) %>%
  output_tbl('untreated_w_no_uncontrolled_thyroid_disease')
append_sum(cohort='(U14) Of (U13), patients with no history of uncontrolled thyroid disease', 
           persons=results_tbl('untreated_w_no_uncontrolled_thyroid_disease') %>% distinct_ct, 'TRUE'=TRUE)
# U15 no syndromic obesity
## no syndromic obesity
untreated_w_no_syndromic_obesity<-results_tbl('untreated_w_no_uncontrolled_thyroid_disease') %>%
  make_dx_history_flag(cohort=., codeset=load_codeset('dx_syndromic_obesity'), flag_colname='syndromic_obesity_flag', days_before=10000L) %>%
  filter(syndromic_obesity_flag==0) %>% select(-syndromic_obesity_flag) %>%
  output_tbl('untreated_w_no_syndromic_obesity')
append_sum(cohort='(U15) Of (U14), patients with no history of syndromic obesity', 
           persons=results_tbl('untreated_w_no_syndromic_obesity') %>% distinct_ct, 'TRUE'=TRUE)


# U16 follow-up BMI available
## bmi outcome availability at 68 weeks
cohort=results_tbl('untreated_w_no_syndromic_obesity')
bmi_tbl_plaus<-bmi_tbl %>%   filter(bmi>=8, bmi<=100)
untreated_bmi_68_12<-get_followup_bmi(cohort=cohort,
                                      bmi_tbl=bmi_tbl_plaus,
                                      endpoint_weeks=68,
                                      window_weeks=12)

untreated_final_68<-untreated_bmi_68_12 %>%
  output_tbl('untreated_final_68')
append_sum(cohort='(U16) Of (U15), patients with follow-up BMI available within 12 weeks of 68 weeks', 
           persons=results_tbl('untreated_final_68') %>% distinct_ct, 'TRUE'=TRUE)

untreated_bmi_42_12<-get_followup_bmi(cohort=cohort,
                                      bmi_tbl=bmi_tbl_plaus,
                                      endpoint_weeks=42,
                                      window_weeks=12)

untreated_final_42<-untreated_bmi_42_12 %>%
  output_tbl('untreated_final_42')
append_sum(cohort='(U17) Of (U15), patients with follow-up BMI available within 12 weeks of 42 weeks', 
           persons=results_tbl('untreated_final_42') %>% distinct_ct, 'TRUE'=TRUE)

untreated_bmi_104_12<-get_followup_bmi(cohort=cohort,
                                       bmi_tbl=bmi_tbl_plaus,
                                       endpoint_weeks=104,
                                       window_weeks=12)

untreated_final_104<-untreated_bmi_104_12 %>%
  output_tbl('untreated_final_104')
append_sum(cohort='(U18) Of (U15), patients with follow-up BMI available within 12 weeks of 104 weeks', 
           persons=results_tbl('untreated_final_104') %>% distinct_ct, 'TRUE'=TRUE)

step_log=config('_step_log')
step_log %>% select(cohort, persons) %>%  output_tbl(name='unmatched_cohort_attrition')



results_tbl('treated_final_68') %>% mutate(cohort='treated') %>%
  dplyr::union_all(results_tbl('untreated_final_68') %>% mutate(cohort='untreated')) %>%
  output_tbl('cohort_68')

results_tbl('treated_final_42') %>% mutate(cohort='treated') %>%
  dplyr::union_all(results_tbl('untreated_final_42') %>% mutate(cohort='untreated')) %>%
  output_tbl('cohort_42')

results_tbl('treated_final_104') %>% mutate(cohort='treated') %>%
  dplyr::union_all(results_tbl('untreated_final_104') %>% mutate(cohort='untreated')) %>%
  output_tbl('cohort_104')




## Get other variables
#### create acg input
results_tbl('cohort_68') %>%
  mutate(index_start_date=date_add('day', -365L, cohort_entry_date),
         index_end_date=cohort_entry_date) %>%
  select(person_id, index_start_date, index_end_date) %>%
  output_tbl('cohort_acg_input_68')
results_tbl('cohort_42') %>%
  mutate(index_start_date=date_add('day', -365L, cohort_entry_date),
         index_end_date=cohort_entry_date) %>%
  select(person_id, index_start_date, index_end_date) %>%
  output_tbl('cohort_acg_input_42')

results_tbl('cohort_104') %>%
  mutate(index_start_date=date_add('day', -365L, cohort_entry_date),
         index_end_date=cohort_entry_date) %>%
  select(person_id, index_start_date, index_end_date) %>%
  output_tbl('cohort_acg_input_104')




######################################################################################
################################## Primary 68 week endpoint ##########################
######################################################################################
###
antihypertensives=read.csv('./specs/rx_antihypertensives_combined.csv') %>% mutate(batch=row_number()%%100) %>% 
  output_tbl('antihypertensives', chunk.fields='batch')
systemic_corticosteroids=read.csv('./specs/rx_systemic_steroids.csv') %>% mutate(batch=row_number()%%100) %>% 
  output_tbl('systemic_corticosteroids', chunk.fields='batch')
other_glucose_lowering=read.csv('./specs/rx_glucose_lowering.csv') %>% mutate(batch=row_number()%%100) %>% 
  output_tbl('other_glucose_lowering', chunk.fields='batch')
acgs_full_distribution<-tbl(config('db_src'), sql("select * from postgres_v61.acg.acg")) #%>%
acgs_dist_query<- "CREATE TABLE rapid_research_glp1_v61.percentiles_by_year AS
    WITH pct AS (
      SELECT
        acg_cohort_year,
        transform(SEQUENCE(0, 1000, 1), i -> CAST(i AS DOUBLE) / 1000.0) AS probs,
        approx_percentile(
          unscaled_concurrent_risk,
          transform(SEQUENCE(0, 1000, 1), i -> CAST(i AS DOUBLE) / 1000.0)
        ) AS quantiles
      FROM postgres_v61.acg.acg
      where acg_code!='5200'
      GROUP BY acg_cohort_year
    )
    SELECT
      acg_cohort_year,
      prob,
      quantile
    FROM pct
    CROSS JOIN UNNEST(probs, quantiles) AS t(prob, quantile)"

test_query<-"SELECT transform(SEQUENCE(0, 10, 1), i -> i / 10.0) AS probs"
tbl(config('db_src'), sql(test_query))
DBI::dbExecute(config('db_src'), sql(acgs_dist_query))
percentiles_tbl<-results_tbl('percentiles_by_year', results_tag=FALSE)

acgs_68<-results_tbl('acg_output_cohort_acg_input_68', results_tag=FALSE) %>%
  mutate(patient_id = as.integer(sql("split_part(patient_id, '_', 1)")))
get_all_variables(cohort_start=results_tbl('cohort_68', results_tag=FALSE), 
                  tag='_68', 
                  acgs_all=acgs_68)



cohort_pre_match_68<-results_tbl('cohort_drug_history_68') %>% collect %>% 
  mutate(index_year=as.factor(index_year)) %>% 
  mutate(cohort=case_when(
    cohort=='treated'~1L, 
    TRUE~0L
  )) %>%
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
  mutate(ckd_flag=as.factor(ckd_flag)) %>%   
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

require(MatchIt)
match_formula_final=as.formula('cohort~entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag')
m.out_final_68<-matchit(data=cohort_pre_match_68, formula=match_formula_final, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
s.out_final_68<-summary(m.out_final_68)
cohort_matched_68<-cohort_pre_match_68
cohort_matched_68$weights=m.out_final_68$weights
cohort_matched_68<-cohort_matched_68 %>% filter(weights>0)
cohort_matched_68 %>% mutate(batch=row_number()%%5) %>% output_tbl("cohort_matched_68", chunk.fields='batch')
png('./results/matching_final_68.png', height=1200, width=1800, units='px')
plot(s.out_final_68)
dev.off()


################################# No T2D ####################
cohort_pre_match_non_t2d<-cohort_pre_match_68 %>% filter(t2d_flag==0L)
match_formula_final_non_t2d=as.formula('cohort~entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util')
m.out_final_non_t2d<-matchit(data=cohort_pre_match_non_t2d, formula=match_formula_final_non_t2d, method="nearest", verbose=TRUE, ratio=1)
s.out_final_non_t2d<-summary(m.out_final_non_t2d)
cohort_matched_non_t2d<-cohort_pre_match_non_t2d
cohort_matched_non_t2d$weights=m.out_final_non_t2d$weights
cohort_matched_non_t2d<-cohort_matched_non_t2d %>% filter(weights>0)
cohort_matched_non_t2d %>% mutate(batch=row_number()%%5) %>% output_tbl("cohort_matched_non_t2d", chunk.fields='batch')
png('./results/matching_final_non_t2d.png', height=1200, width=1800, units='px')
plot(s.out_final_non_t2d)
dev.off()

################################# T2D ####################
cohort_pre_match_t2d<-cohort_pre_match_68 %>% filter(t2d_flag==1L)
match_formula_final_t2d=as.formula('cohort~entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util')
m.out_final_t2d<-matchit(data=cohort_pre_match_t2d, formula=match_formula_final_t2d, method="nearest", verbose=TRUE, ratio=1)
s.out_final_t2d<-summary(m.out_final_t2d)
cohort_matched_t2d<-cohort_pre_match_t2d
cohort_matched_t2d$weights=m.out_final_t2d$weights
cohort_matched_t2d<-cohort_matched_t2d %>% filter(weights>0)
cohort_matched_t2d %>% mutate(batch=row_number()%%5) %>% output_tbl("cohort_matched_t2d", chunk.fields='batch')
png('./results/matching_final_t2d.png', height=1200, width=1800, units='px')
plot(s.out_final_t2d)
dev.off()

################################# Semaglutide only ####################
## just subset from full 68 week cohort
cohort_pre_match_semaglutide=cohort_pre_match_68 %>%
  filter(drug_type=='semaglutide' | cohort==0)
m.out_final_semaglutide<-matchit(data=cohort_pre_match_semaglutide, formula=match_formula_final, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
s.out_final_semaglutide<-summary(m.out_final_semaglutide)
cohort_matched_semaglutide<-cohort_pre_match_semaglutide
cohort_matched_semaglutide$weights=m.out_final_semaglutide$weights
cohort_matched_semaglutide<-cohort_matched_semaglutide %>% filter(weights>0)
cohort_matched_semaglutide %>% mutate(batch=row_number()%%5) %>% output_tbl("cohort_matched_semaglutide", chunk.fields='batch')
png('./results/matching_final_semaglutide.png', height=1200, width=1800, units='px')
plot(s.out_final_semaglutide)
dev.off()

################################# Liraglutide only ####################
## just subset from full 68 week cohort
cohort_pre_match_liraglutide=cohort_pre_match_68 %>%
  filter(drug_type=='liraglutide' | cohort==0)
m.out_final_liraglutide<-matchit(data=cohort_pre_match_liraglutide, formula=match_formula_final, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
s.out_final_liraglutide<-summary(m.out_final_liraglutide)
cohort_matched_liraglutide<-cohort_pre_match_liraglutide
cohort_matched_liraglutide$weights=m.out_final_liraglutide$weights
cohort_matched_liraglutide<-cohort_matched_liraglutide %>% filter(weights>0)
cohort_matched_liraglutide %>% mutate(batch=row_number()%%5) %>% output_tbl("cohort_matched_liraglutide", chunk.fields='batch')
png('./results/matching_final_liraglutide.png', height=1200, width=1800, units='px')
plot(s.out_final_liraglutide)
dev.off()
## imbalanced

cohort_pre_match_liraglutide_non_t2d=cohort_pre_match_68 %>%
  filter(drug_type=='liraglutide' | cohort==0) %>% filter(t2d_flag==0)
m.out_final_liraglutide_non_t2d<-matchit(data=cohort_pre_match_liraglutide_non_t2d, formula=match_formula_final_non_t2d, method="nearest", verbose=TRUE, ratio=1)
s.out_final_liraglutide_non_t2d<-summary(m.out_final_liraglutide_non_t2d)
cohort_matched_liraglutide_non_t2d<-cohort_pre_match_liraglutide_non_t2d
cohort_matched_liraglutide_non_t2d$weights=m.out_final_liraglutide_non_t2d$weights
cohort_matched_liraglutide_non_t2d<-cohort_matched_liraglutide_non_t2d %>% filter(weights>0)
cohort_matched_liraglutide_non_t2d %>% mutate(batch=row_number()%%5) %>% output_tbl("cohort_matched_liraglutide_non_t2d", chunk.fields='batch')
png('./results/matching_final_liraglutide_non_t2d.png', height=1200, width=1800, units='px')
plot(s.out_final_liraglutide_non_t2d)
dev.off()

## imbalanced, but less so

################################# Tirzepatide #########################
## just subset from full 68 week cohort
cohort_pre_match_tirzepatide=cohort_pre_match_68 %>%
  filter(drug_type=='tirzepatide' | cohort==0)
m.out_final_tirzepatide<-matchit(data=cohort_pre_match_tirzepatide, formula=match_formula_final, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
s.out_final_tirzepatide<-summary(m.out_final_tirzepatide)
cohort_matched_tirzepatide<-cohort_pre_match_tirzepatide
cohort_matched_tirzepatide$weights=m.out_final_tirzepatide$weights
cohort_matched_tirzepatide<-cohort_matched_tirzepatide %>% filter(weights>0)
cohort_matched_tirzepatide %>% mutate(batch=row_number()%%5) %>% output_tbl("cohort_matched_tirzepatide", chunk.fields='batch')
png('./results/matching_final_tirzepatide.png', height=1200, width=1800, units='px')
plot(s.out_final_tirzepatide)
dev.off()
## imbalanced



######################################################################################
################################## Primary 42 week endpoint ##########################
######################################################################################
acgs_42<-results_tbl('acg_output_cohort_acg_input_42_new_approach', results_tag=FALSE) %>%
  mutate(patient_id = as.integer(sql("split_part(patient_id, '_', 1)")))
get_all_variables(cohort_start=results_tbl('cohort_42', results_tag=FALSE), 
                  tag='_42', 
                  acgs_all=acgs_42)
cohort_pre_match_42<-results_tbl('cohort_drug_history_42') %>% collect %>% 
  mutate(index_year=as.factor(index_year)) %>% 
  mutate(cohort=case_when(
    cohort=='treated'~1L, 
    TRUE~0L
  )) %>%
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

m.out_final_42<-matchit(data=cohort_pre_match_42, formula=match_formula_final, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
s.out_final_42<-summary(m.out_final_42)
cohort_matched_42<-cohort_pre_match_42
cohort_matched_42$weights=m.out_final_42$weights
cohort_matched_42<-cohort_matched_42 %>% filter(weights>0)
cohort_matched_42 %>% mutate(batch=row_number()%%10) %>% output_tbl("cohort_matched_42", chunk.fields='batch')
png('./results/matching_final_42.png', height=1200, width=1800, units='px')
plot(s.out_final_42)
dev.off()


######################################################################################
################################## SECONDARY 104 week endpoint ##########################
######################################################################################
###
#
acgs_104<-results_tbl('acg_output_cohort_acg_input_104_new_approach', results_tag=FALSE) %>%
  mutate(patient_id = as.integer(sql("split_part(patient_id, '_', 1)")))
get_all_variables(cohort_start=results_tbl('cohort_104', results_tag=FALSE), 
                  tag='_104', 
                  acgs_all=acgs_104)
cohort_pre_match_104<-results_tbl('cohort_drug_history_104') %>% collect %>% 
  mutate(index_year=as.factor(index_year)) %>% 
  mutate(cohort=case_when(
    cohort=='treated'~1L, 
    TRUE~0L
  )) %>%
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

m.out_final_104<-matchit(data=cohort_pre_match_104, formula=match_formula_final, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
s.out_final_104<-summary(m.out_final_104)
cohort_matched_104<-cohort_pre_match_104
cohort_matched_104$weights=m.out_final_104$weights
cohort_matched_104<-cohort_matched_104 %>% filter(weights>0)
cohort_matched_104 %>% mutate(batch=row_number()%%10) %>% output_tbl("cohort_matched_104", chunk.fields='batch')
png('./results/matching_final_104.png', height=1200, width=1800, units='px')
plot(s.out_final_104)
dev.off()

################################# 3 prescriptions in first 6 months ####
## just subset from full 68 week cohort
treated_mult<-results_tbl('cohort_68', results_tag=FALSE) %>% filter(cohort=='treated') %>% 
  inner_join(
    results_tbl('glp_1_rx') %>% distinct(person_id, drug_exposure_start_date), by='person_id'
  ) %>% filter(date_diff('day', cohort_entry_date, drug_exposure_start_date)>0, date_diff('day', cohort_entry_date, drug_exposure_start_date)<180) %>%
  group_by(person_id) %>% mutate(n_prescriptions=n()) %>% ungroup %>%
  filter(n_prescriptions>=2) %>%
  distinct(person_id) %>% 
  output_tbl('treated_mult_ids')
cohort_mult<-(results_tbl('cohort_drug_history_68', results_tag=FALSE) %>% inner_join(results_tbl('treated_mult_ids'), by='person_id')) %>%
  dplyr::union(results_tbl('cohort_drug_history_68', results_tag=FALSE) %>% filter(cohort=='untreated')) %>%
  output_tbl('cohort_drug_history_mult')
cohort_pre_match_mult<-results_tbl('cohort_drug_history_mult') %>% collect %>% 
  mutate(index_year=as.factor(index_year)) %>% 
  mutate(cohort=case_when(
    cohort=='treated'~1L, 
    TRUE~0L
  )) %>%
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
m.out_final_mult<-matchit(data=cohort_pre_match_mult, formula=match_formula_final, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
s.out_final_mult<-summary(m.out_final_mult)
cohort_matched_mult<-cohort_pre_match_mult
cohort_matched_mult$weights=m.out_final_mult$weights
cohort_matched_mult<-cohort_matched_mult %>% filter(weights>0)
cohort_matched_mult %>% mutate(batch=row_number()%%10) %>% output_tbl("cohort_matched_mult", chunk.fields='batch')
png('./results/matching_final_mult.png', height=1200, width=1800, units='px')
plot(s.out_final_mult)
dev.off()

################################# dispensations ########################
## just subset from full 68 week cohort
dispense_type_ids<-c(581373L, 38000175L, 38000180L)
treated_disp<-results_tbl("glp_1_rx") %>% filter(drug_type_concept_id %in% dispense_type_ids) %>%
  distinct(person_id, cohort_entry_date=drug_exposure_start_date)
cohort_disp<-(results_tbl('cohort_drug_history_68', results_tag=FALSE) %>% inner_join(treated_disp, by=c('person_id', 'cohort_entry_date'))) %>%
  dplyr::union(results_tbl('cohort_drug_history_68', results_tag=FALSE) %>% filter(cohort=='untreated')) %>%
  output_tbl('cohort_drug_history_disp')
cohort_pre_match_disp<-results_tbl('cohort_drug_history_disp') %>% collect %>% 
  mutate(index_year=as.factor(index_year)) %>% 
  mutate(cohort=case_when(
    cohort=='treated'~1L, 
    TRUE~0L
  )) %>%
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
m.out_final_disp<-matchit(data=cohort_pre_match_disp, formula=match_formula_final, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
s.out_final_disp<-summary(m.out_final_disp)
cohort_matched_disp<-cohort_pre_match_disp
cohort_matched_disp$weights=m.out_final_disp$weights
cohort_matched_disp<-cohort_matched_disp %>% filter(weights>0)
cohort_matched_disp %>% mutate(batch=row_number()%%10) %>% output_tbl("cohort_matched_disp", chunk.fields='batch')
png('./results/matching_final_disp.png', height=1200, width=1800, units='px')
plot(s.out_final_disp)
dev.off()







################################### effect modeling
library(broom)
lm_formula_max<-as.formula('bmi_diff~cohort+entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag+insurance_class+gi_util+nutrition_util+
                             endocrinology_util+hypertension_flag+prediabetes_flag+ckd_flag+dyslipidemia_flag+
                             nafld_flag+osa_flag+pcos_flag+depression_flag+anxiety_flag+
                             eating_disorder_flag+other_obesity_drugs_flag+
                             metformin_flag+other_glucose_lowering_agents_flag+antihypertensives_flag+systemic_corticosteroids_flag')
make_logm_formula<-function(perc){
  as.formula(paste0('bmi_', perc, '_flag~cohort+entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag+insurance_class+gi_util+nutrition_util+
                             endocrinology_util+hypertension_flag+prediabetes_flag+ckd_flag+dyslipidemia_flag+
                             nafld_flag+osa_flag+pcos_flag+depression_flag+anxiety_flag+
                             eating_disorder_flag+other_obesity_drugs_flag+
                             metformin_flag+other_glucose_lowering_agents_flag+antihypertensives_flag+systemic_corticosteroids_flag'))
}
lm_formula_non_t2d<-as.formula('bmi_diff~cohort+entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+insurance_class+gi_util+nutrition_util+
                             endocrinology_util+hypertension_flag+prediabetes_flag+ckd_flag+dyslipidemia_flag+
                             nafld_flag+osa_flag+pcos_flag+depression_flag+anxiety_flag+
                             eating_disorder_flag+other_obesity_drugs_flag+
                             metformin_flag+other_glucose_lowering_agents_flag+antihypertensives_flag+systemic_corticosteroids_flag')
### cohort 68
cohort_68=results_tbl("cohort_matched_68")
lm_68<-cohort_68 %>% filter(weights!=0) %>% mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>% lm(formula=lm_formula_max)
logm68_5<-cohort_68 %>% filter(weights!=0) %>% collect %>% mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>%
  mutate(bmi_5_flag=case_when(bmi_diff<=-0.05~1L, TRUE~0L)) %>% 
  glm(data=., 
    make_logm_formula(5),
    family = binomial(),
  )
logm68_10<-cohort_68 %>% filter(weights!=0) %>% collect %>% mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>%
  mutate(bmi_10_flag=case_when(bmi_diff<=-0.1~1L, TRUE~0L)) %>% 
  glm(data=., 
      make_logm_formula(10),
      family = binomial(),
  )
logm68_15<-cohort_68 %>% filter(weights!=0) %>% collect %>% mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>%
  mutate(bmi_15_flag=case_when(bmi_diff<=-0.15~1L, TRUE~0L)) %>% 
  glm(data=., 
      make_logm_formula(15),
      family = binomial(),
  )
logm68_20<-cohort_68 %>% filter(weights!=0) %>% collect %>% mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>%
  mutate(bmi_20_flag=case_when(bmi_diff<=-0.2~1L, TRUE~0L)) %>% 
  glm(data=., 
      make_logm_formula(20),
      family = binomial(),
  )


## cohort non-T2D
cohort_non_t2d=results_tbl("cohort_matched_non_t2d")
lm.out_non_t2d<-cohort_non_t2d %>% filter(weights!=0) %>% mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>% 
  lm(formula=lm_formula_non_t2d)
## cohort semaglutide
cohort_semaglutide=results_tbl("cohort_matched_semaglutide")
lm_semaglutide<-cohort_semaglutide %>% filter(weights!=0) %>% mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>% lm(formula=lm_formula_max)

## cohort mult
cohort_mult=results_tbl("cohort_matched_mult")
lm_mult<-cohort_mult %>% filter(weights!=0) %>% mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>% lm(formula=lm_formula_max)

### cohort disp
#cohort_disp=results_tbl("cohort_matched_disp")
#lm_disp<-cohort_disp %>% filter(weights!=0) %>% mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>% lm(formula=lm_formula_max)
#

## cohort 42
cohort_42=results_tbl("cohort_matched_42")
lm_42<-cohort_42 %>% filter(weights!=0) %>% mutate(bmi_ep42wk_w12wk=as.numeric(bmi_ep42wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep42wk_w12wk-baseline_bmi)/baseline_bmi) %>% lm(formula=lm_formula_max)

## cohort 104
cohort_104=results_tbl("cohort_matched_104")
lm_104<-cohort_104 %>% filter(weights!=0) %>% mutate(bmi_ep104wk_w12wk=as.numeric(bmi_ep104wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep104wk_w12wk-baseline_bmi)/baseline_bmi) %>% lm(formula=lm_formula_max)





#library(emmeans)
#emmeans(lm_68, specs="cohort")
#marginal standardization of model-predicted outcomes



models=list(lm_68,
            lm.out_non_t2d,
            lm_semaglutide,
            lm_mult,
            lm_42,
            lm_104)
model_cohort_df<-data.frame(model=seq(1, 6, 1),
                            cohort=c('Primary: 68 week endpoint', 
                                     'Subcohort of primary: Non-T2D', 
                                     'Subcohort of primary: First prescribed semaglutide',
                                     'Subcohort of primary: 3 prescriptions in first 6 months', 
                                     'With follow-up BMI around secondary endpoint--42 weeks', 
                                     'With follow-up BMI around secondary endpoint--104 weeks'))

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

summary_table %>% 
  mutate(p.value=as.numeric(round(p.value, 8))) %>% 
  output_tbl('analysis_summary_table_expanded')

summary_table_final<-summary_table %>%
  filter(term=='cohort1')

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


logistic_models<-list(
  "5%"=logm68_5,
  "10%"=logm68_10,
  "15%"=logm68_15,
  "20%"=logm68_20
    )
binary_results <- purrr::imap_dfr(
  logistic_models,
  \(mod, outcome) {
    
    get_binary_results(mod) %>%
      mutate(outcome = outcome)
    
  }
)

########################################################################

cohorts<-c('Primary: 68 week endpoint', 
           'Subcohort of primary: Non-T2D', 
           'Subcohort of primary: T2D', 
           'Subcohort of primary: First prescribed semaglutide', 
           'Subcohort of primary: First prescribed liraglutide',
           'Subcohort of primary: First prescribed liraglutide and non-T2D', 
           'Subcohort of primary: First prescribed tirzepatide', 
           'Subcohort of primary: 3 prescriptions in first 6 months', 
           'Subcohort of primary: Dispensed (Mainly CHOP, National, and Nemours)', 
           'With follow-up BMI around secondary endpoint--42 weeks', 
           'With follow-up BMI around secondary endpoint--104 weeks')

n_treated<-c(results_tbl('cohort_matched_68') %>% filter(cohort=="1") %>%  distinct_ct,
             results_tbl('cohort_matched_non_t2d') %>% filter(cohort=="1")%>% distinct_ct,
             results_tbl('cohort_matched_t2d') %>% filter(cohort=="1")%>% distinct_ct,
             results_tbl('cohort_matched_semaglutide') %>% filter(cohort=="1")%>% distinct_ct,
             results_tbl('cohort_matched_liraglutide') %>% filter(cohort=="1")%>% distinct_ct,
             results_tbl('cohort_matched_liraglutide_non_t2d') %>% filter(cohort=="1")%>% distinct_ct,
             results_tbl('cohort_matched_tirzepatide')%>% filter(cohort=="1") %>% distinct_ct,
             results_tbl('cohort_matched_mult') %>% filter(cohort=="1")%>% distinct_ct,
             results_tbl('cohort_matched_disp') %>% filter(cohort=="1")%>% distinct_ct,
             results_tbl('cohort_matched_42') %>% filter(cohort=="1")%>% distinct_ct,
             results_tbl('cohort_matched_104') %>% filter(cohort=="1")%>% distinct_ct)
matching_results<-c('Successfully balanced', 
                    'Successfully balanced', 
                    'No, SMDs>0.1 for site and obesity class', 
                    'Successfully balanced', 
                    'No: SMDs>0.1 for age, site, time period of cohort entry, and prior outpatient utilization', 
                    'No: SMDs>0.1 for sex, time period of cohort entry, and unscaled concurrent risk percentile',
                    'No: SMDs>0.1 for age, site, time period of cohort entry, obesity class, unscaled concurrent risk, and outpatient utilization',
                    'Successfully balanced',
                    'No: SMDs>0.1 for age, time period of cohort entry, obesity class, prior ED utilization, and unscaled concurrent risk',
                    'Successfully balanced',
                    'Successfully balanced')
matching_df<-as.data.frame(cbind(cohorts, n_treated, matching_results))
  
summary_table_final<-matching_df %>% left_join(summary_table_final, by=c('cohorts'='cohort'))

summary_table_final %>% 
  mutate(p.value=as.numeric(round(p.value, 8))) %>% 
  output_tbl('analysis_summary_table')





########

#linear_models <- list(
#  lm_68,
#  lm.out_non_t2d,
#  lm_semaglutide,
#  lm_mult,
#  lm_42,
#  lm_104
#)
#
#linear_cohorts <- c(
#  "Primary: 68 week endpoint",
#  "Subcohort of primary: Non-T2D",
#  "Subcohort of primary: First prescribed semaglutide",
#  "Subcohort of primary: 3 prescriptions in first 6 months",
#  "With follow-up BMI around secondary endpoint--42 weeks",
#  "With follow-up BMI around secondary endpoint--104 weeks"
#)
#expanded_linear <- purrr::imap_dfr(
#  linear_models,
#  ~ broom::tidy(.x, conf.int = TRUE) %>%
#    mutate(
#      cohort = linear_cohorts[as.numeric(.y)],
#      outcome = "Percent change in BMI",
#      model_type = "Linear"
#    )
#)


logistic_models <- list(
  "≥5% BMI reduction"  = logm68_5,
  "≥10% BMI reduction" = logm68_10,
  "≥15% BMI reduction" = logm68_15,
  "≥20% BMI reduction" = logm68_20
)

expanded_logistic <- purrr::imap_dfr(
  logistic_models,
  \(mod, outcome_name){
    
    broom::tidy(
      mod,
      conf.int = TRUE,
      exponentiate = FALSE
    ) %>%
      mutate(
        cohort = "Primary: 68 week endpoint",
        outcome = outcome_name,
        model_type = "Logistic"
      )
    
  }
)

analysis_summary_table_expanded <- 
  expanded_logistic %>% mutate(p.value=round(p.value, 8)) %>% 
output_tbl("analysis_summary_table_expanded_logistic")


#linear_treatment <- purrr::map_dfr(
#  linear_models,
#  get_marginal_results
#)
#
#linear_treatment <- bind_cols(
#  tibble(
#    cohort = linear_cohorts,
#    outcome = "Percent change in BMI"
#  ),
#  linear_treatment
#)
#
#linear_coef <- expanded_linear %>%
#  filter(term == "cohort1") %>%
#  transmute(
#    cohort,
#    outcome,
#    
#    effect = estimate,
#    effect_lcl = conf.low,
#    effect_ucl = conf.high,
#    
#    p.value,
#    std.error,
#    
#    effect_type = "Mean Difference",
#    model_type = "Linear"
#  )
#
#linear_treatment <- left_join(
#  linear_treatment,
#  linear_coef,
#  by = c("cohort","outcome")
#)

logistic_treatment <- purrr::imap_dfr(
  logistic_models,
  \(mod, outcome_name){
    
    get_binary_results(mod) %>%
      mutate(
        cohort = "Primary: 68 week endpoint",
        outcome = outcome_name,
        effect_type = "Risk Difference",
        model_type = "Logistic"
      )
    
  }
)

analysis_summary_table_logistic <- logistic_treatment %>%
  left_join(
    matching_df,
    by = c("cohort" = "cohorts")
  ) %>% output_tbl('analysis_summary_table_logistic')

#match_formula=as.formula('cohort~entry_age+sex_cat+eth_cat+
#                         site+index_year+obesity_class+unscaled_concurrent_risk_quintile+
#                         ip_util+op_util+ed_util+t2d_flag')
#
#m.out<-matchit(data=cohort_pre_match, formula=match_formula, method="nearest", verbose=TRUE, ratio=1)
#
#s.out<-summary(m.out)
#matched_df <- match.data(m.out)
#cohort_matched<-cohort_pre_match
#cohort_matched$weights=m.out$weights
#cohort_matched<-cohort_matched %>% filter(weights>0)
#cohort_matched %>% mutate(batch=row_number()%%5) %>% output_tbl("cohort_matched_68", chunk.fields='batch')
##library(cobalt)
##bt <- bal.tab(m.out, 
##              s.d.denom = "pooled",
##              binary = "std",
##              disp.means = TRUE)
#
#png('./results/matching_68.png', height=1200, width=1800, units='px')
#
#plot(s.out)
##love.plot(bt, 
##          stat = "mean.diffs",       # standardized mean differences (default)
##          abs = TRUE,                 # absolute values of SMDs
##          limits=c(0, 1),
##          thresholds = c(m = .1, m2=0.1),     # draw vertical line at |SMD| = 0.1
##          var.order = "unadjusted",   # order vars by pre-match imbalance
##          binary = "std",             # standardize binary vars properly
##           s.d.denom = "pooled",
##          #un=TRUE,
##          colors = c("grey", "blue")) # optional color scheme
#dev.off()
#
#
### exact on t2d
#m.out_exact_t2d<-matchit(data=cohort_pre_match, formula=match_formula, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
#s.out_exact_t2d<-summary(m.out_exact_t2d)
#matched_df_exact_t2d <- match.data(m.out_exact_t2d)
#cohort_matched_exact_t2d<-cohort_pre_match
#cohort_matched_exact_t2d$weights=m.out_exact_t2d$weights
#cohort_matched_exact_t2d<-cohort_matched_exact_t2d %>% filter(weights>0)
##DBI::dbRemoveTable(req_env$db_src, dbplyr::in_schema('glp1_tte_v61', 'cohort_c_aim1_matched_stu_1275_rev'))
#cohort_matched_exact_t2d %>% mutate(batch=row_number()%%5) %>% output_tbl("cohort_matched_exact_t2d_68", chunk.fields='batch')
#png('./results/matching_68_exact_t2d.png', height=1200, width=1800, units='px')
#plot(s.out_exact_t2d)
#dev.off()
### success!
#
### stratified by T2D
### with T2D:
#cohort_t2d<-cohort_pre_match %>% filter(t2d_flag==1L)
#match_formula_wo_t2d<-as.formula('cohort~entry_age+sex_cat+eth_cat+unscaled_concurrent_risk_quintile+
#                         site+index_year+obesity_class+
#                         ip_util+op_util+ed_util')
#m.out_strat_t2d<-matchit(data=cohort_t2d, formula=match_formula_wo_t2d, method="nearest", verbose=TRUE, ratio=1)
#s.out_strat_t2d<-summary(m.out_strat_t2d)
#matched_df_strat_t2d <- match.data(m.out_strat_t2d)
#cohort_strat_t2d<-cohort_pre_match
#cohort_strat_t2d$weights=m.out_strat_t2d$weights
#cohort_strat_t2d<-cohort_strat_t2d %>% filter(weights>0)
#cohort_strat_t2d %>% mutate(batch=row_number()%%5) %>% output_tbl("cohort_strat_t2d_68", chunk.fields='batch')
#png('./results/matching_68_strat_t2d.png', height=1200, width=1800, units='px')
#plot(s.out_strat_t2d)
#dev.off()
### no balance
### with T2D:
#cohort_non_t2d<-cohort_pre_match %>% filter(t2d_flag==0L)
#m.out_strat_non_t2d<-matchit(data=cohort_non_t2d, formula=match_formula_wo_t2d, method="nearest", verbose=TRUE, ratio=1)
#s.out_strat_non_t2d<-summary(m.out_strat_non_t2d)
#matched_df_strat_non_t2d <- match.data(m.out_strat_non_t2d)
#cohort_strat_non_t2d<-cohort_pre_match
#cohort_strat_non_t2d$weights=m.out_strat_non_t2d$weights
#cohort_strat_non_t2d<-cohort_strat_non_t2d %>% filter(weights>0)
#cohort_strat_non_t2d %>% mutate(batch=row_number()%%5) %>% output_tbl("cohort_strat_non_t2d_68", chunk.fields='batch')
#png('./results/matching_68_strat_non_t2d.png', height=1200, width=1800, units='px')
#plot(s.out_strat_non_t2d)
#dev.off()
#
### try maximal
#match_formula_max=as.formula('cohort~entry_age+sex_cat+eth_cat+
#                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
#                         ip_util+op_util+ed_util+t2d_flag+insurance_class+gi_util+nutrition_util+
#                             endocrinology_util+hypertension_flag+prediabetes_flag+dyslipidemia_flag+
#                             nafld_flag+osa_flag+pcos_flag+depression_flag+anxiety_flag+
#                             eating_disorder_flag+other_obesity_drugs_flag+
#                             metformin_flag+other_glucose_lowering_agents_flag+antihypertensives_flag+systemic_corticosteroids_flag')
#m.out_max<-matchit(data=cohort_pre_match, formula=match_formula_max, method="nearest", verbose=TRUE, ratio=1)
#s.out_max<-summary(m.out_max)
#matched_df_max <- match.data(m.out_max)
#cohort_max<-cohort_pre_match
#cohort_max$weights=m.out_max$weights
#cohort_max<-cohort_max %>% filter(weights>0)
#cohort_max %>% mutate(batch=row_number()%%5) %>% output_tbl("cohort_max_68", chunk.fields='batch')
#png('./results/matching_68_max.png', height=1200, width=1800, units='px')
#plot(s.out_max)
#dev.off()
#
#m.out_max_exact_t2d<-matchit(data=cohort_pre_match, formula=match_formula_max, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
#s.out_max_exact_t2d<-summary(m.out_max_exact_t2d)
#matched_df_max_exact_t2d <- match.data(m.out_max_exact_t2d)
#cohort_max_exact_t2d<-cohort_pre_match
#cohort_max_exact_t2d$weights=m.out_max_exact_t2d$weights
#cohort_max_exact_t2d<-cohort_max_exact_t2d %>% filter(weights>0)
#cohort_max_exact_t2d %>% mutate(batch=row_number()%%5) %>% output_tbl("cohort_max_exact_t2d_68", chunk.fields='batch')
#png('./results/matching_68_max_exact_t2d.png', height=1200, width=1800, units='px')
#plot(s.out_max_exact_t2d)
#dev.off()
#
### try maximal without metformin
#match_formula_max_no_metformin=as.formula('cohort~entry_age+sex_cat+eth_cat+
#                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
#                         ip_util+op_util+ed_util+t2d_flag+insurance_class+gi_util+nutrition_util+
#                             endocrinology_util+hypertension_flag+prediabetes_flag+dyslipidemia_flag+
#                             nafld_flag+osa_flag+pcos_flag+depression_flag+anxiety_flag+
#                             eating_disorder_flag+other_obesity_drugs_flag+
#                             other_glucose_lowering_agents_flag+antihypertensives_flag+systemic_corticosteroids_flag')
#
#m.out_max_no_metformin_exact_t2d<-matchit(data=cohort_pre_match, formula=match_formula_max_no_metformin, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
#s.out_max_no_metformin_exact_t2d<-summary(m.out_max_no_metformin_exact_t2d)
#matched_df_max_no_metformin_exact_t2d <- match.data(m.out_max_no_metformin_exact_t2d)
#cohort_max_no_metformin_exact_t2d<-cohort_pre_match
#cohort_max_no_metformin_exact_t2d$weights=m.out_max_no_metformin_exact_t2d$weights
#cohort_max_no_metformin_exact_t2d<-cohort_max_no_metformin_exact_t2d %>% filter(weights>0)
#cohort_max_no_metformin_exact_t2d %>% mutate(batch=row_number()%%5) %>% output_tbl("cohort_max_no_metformin_exact_t2d_68", chunk.fields='batch')
#png('./results/matching_68_max_no_metformin_exact_t2d.png', height=1200, width=1800, units='px')
#plot(s.out_max_no_metformin_exact_t2d)
#dev.off()
#
#
#
#
#match_formula_med=as.formula('cohort~entry_age+sex_cat+eth_cat+
#                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
#                         ip_util+op_util+ed_util+t2d_flag+insurance_class+gi_util+nutrition_util+
#                             endocrinology_util+hypertension_flag+prediabetes_flag+dyslipidemia_flag+
#                             nafld_flag+osa_flag+pcos_flag+depression_flag+anxiety_flag+
#                             eating_disorder_flag')
#m.out_med<-matchit(data=cohort_pre_match, formula=match_formula_med, method="nearest", verbose=TRUE, ratio=1)
#s.out_med<-summary(m.out_med)
#matched_df_med <- match.data(m.out_med)
#cohort_med<-cohort_pre_match
#cohort_med$weights=m.out_med$weights
#cohort_med<-cohort_med %>% filter(weights>0)
#cohort_med %>% mutate(batch=row_number()%%5) %>% output_tbl("cohort_med_68", chunk.fields='batch')
#png('./results/matching_68_med.png', height=1200, width=1800, units='px')
#plot(s.out_med)
#dev.off()
#
#
#m.out_med2<-matchit(data=cohort_pre_match, formula=match_formula_med, method="nearest", verbose=TRUE, ratio=2)
#s.out_med2<-summary(m.out_med2)
### no good--lose balance
#
#
#
#m.out_med_exact_t2d<-matchit(data=cohort_pre_match, formula=match_formula_med, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
#s.out_med_exact_t2d<-summary(m.out_med_exact_t2d)
#matched_df_med_exact_t2d <- match.data(m.out_med_exact_t2d)
#cohort_med_exact_t2d<-cohort_pre_match
#cohort_med_exact_t2d$weights=m.out_med_exact_t2d$weights
#cohort_med_exact_t2d<-cohort_med_exact_t2d %>% filter(weights>0)
#cohort_med_exact_t2d %>% mutate(batch=row_number()%%5) %>% output_tbl("cohort_med_exact_t2d_68", chunk.fields='batch')
#png('./results/matching_68_med_exact_t2d.png', height=1200, width=1800, units='px')
#plot(s.out_med_exact_t2d)
#dev.off()
#
#m.out_med_exact_t2d_bmi<-matchit(data=cohort_pre_match, formula=match_formula_med, method="nearest", exact=c('t2d_flag', 'obesity_class'), verbose=TRUE, ratio=1)
#s.out_med_exact_t2d_bmi<-summary(m.out_med_exact_t2d_bmi)
#cohort_med_exact_t2d_bmi<-cohort_pre_match
#cohort_med_exact_t2d_bmi$weights=m.out_med_exact_t2d_bmi$weights
#cohort_med_exact_t2d_bmi<-cohort_med_exact_t2d_bmi %>% filter(weights>0)
#cohort_med_exact_t2d_bmi %>% mutate(batch=row_number()%%5) %>% output_tbl("cohort_med_exact_t2d_bmi_68", chunk.fields='batch')
#png('./results/matching_68_med_exact_t2d_bmi.png', height=1200, width=1800, units='px')
#plot(s.out_med_exact_t2d)
#dev.off()
### no good-34 treated patients dropped
###########################




## old cohort 68 code before creating function


###### Identifiers and demographics
# Index year and index quarter
# age category (each year its own category for now)
# race/ethnicity
# insurance type







# 
# 
# cohort_demo_68<-results_tbl('cohort_68') %>%
#   mutate(
#     index_year = sql("year(cohort_entry_date)"),
#     index_quarter = sql("quarter(cohort_entry_date)"),
#     index_year_quarter = sql(
#       "concat(cast(year(cohort_entry_date) as varchar), '-Q', cast(quarter(cohort_entry_date) as varchar))"
#     )
#   ) %>% select(-sex_cat, -age_years) %>%
#   join_cohort_demo() %>%
#   get_insurance() %>% output_tbl('cohort_demo_68')
# 
# #### baseline obesity severity
# cohort_cat_obesity<-results_tbl('cohort_demo_68') %>%
#   mutate(obesity_class=case_when(
#     baseline_bmi<1.2*baseline_p95~"<120% of 95th",
#     baseline_bmi<1.4*baseline_p95~"<140% of 95th",
#     baseline_bmi<1.6*baseline_p95~"<160% of 95th",
#     TRUE~">=160% of 95th"
#   )) %>%
#   mutate(perc_of_p95=100*baseline_bmi/baseline_p95) %>% 
#   mutate(days_from_baseline_bmi_to_index=date_diff('day', cohort_entry_date, baseline_bmi_date)) %>%
#   output_tbl('cohort_cat_obesity_68')
# 
# ##### utilization
# ## outpatient/inpatient/ed counts and categories
# cohort_util<-results_tbl('cohort_cat_obesity_68') %>%
#   get_util %>%
#   mutate(op_count=as.integer(op_count), ip_count=as.integer(ip_count), ed_count=as.integer(ed_count)) %>% 
#   get_specialty_util() %>% 
#   output_tbl('cohort_util_68')
# 
# 
# #### Comordbities
# 
# ## hypertension X
# ## dyslipidemia X
# ## nafld X
# ## elevated ALT history?? for now skip
# ## OSA X
# ## PCOS X
# ## depression X 
# ## anxiety X
# ## eating disorder history X
# 
# cohort_cond_history<-make_dx_history_flag(
#   cohort=results_tbl('cohort_util_68'),
#   codeset=load_codeset('dx_hypertension'),
#   flag_colname='hypertension_flag',
#   days_before=365L
# ) %>%
#   make_dx_history_flag(
#     cohort=.,
#     codeset=load_codeset('dx_ckd'),
#     flag_colname='ckd_flag',
#     days_before=365L
#   ) %>% 
#   make_dx_history_flag(
#     cohort=.,
#     codeset=load_codeset('dx_dyslipidemia'),
#     flag_colname='dyslipidemia_flag',
#     days_before=365L
#   ) %>% 
#   make_dx_history_flag(
#     cohort=.,
#     codeset=load_codeset('dx_nafld'),
#     flag_colname='nafld_flag',
#     days_before=365L
#   ) %>%
#   make_dx_history_flag(
#     cohort=.,
#     codeset=load_codeset('dx_osa'),
#     flag_colname='osa_flag',
#     days_before=365L
#   ) %>%
#   make_dx_history_flag(
#     cohort=.,
#     codeset=load_codeset('dx_pos'),
#     flag_colname='pcos_flag',
#     days_before=365L
#   ) %>%
#   make_dx_history_flag(
#     cohort=.,
#     codeset=load_codeset('dx_depression'),
#     flag_colname='depression_flag',
#     days_before=365L
#   ) %>%
#   make_dx_history_flag(
#     cohort=.,
#     codeset=load_codeset('dx_anxiety'),
#     flag_colname='anxiety_flag',
#     days_before=365L
#   ) %>%
#   make_dx_history_flag(
#     cohort=.,
#     codeset=load_codeset('dx_eating_disorder'),
#     flag_colname='eating_disorder_flag',
#     days_before=365L
#   ) %>%
#   output_tbl('cohort_cond_history_68')
# 
# ## CKD [SKIP FOR NOW]
# 
# ## ACG_DXPM score and quintile (come back to this--make output for Qiwei)
# acgs_all<-results_tbl('acg_output_cohort_68')
# cohort_acg_output<-results_tbl('cohort_cond_history_68') %>%
#   left_join(acgs_all %>% select(patient_id, unscaled_concurrent_risk), by=c('person_id'='patient_id')) %>%
#   mutate(unscaled_concurrent_risk=as.numeric(unscaled_concurrent_risk)) %>% 
#   output_tbl('cohort_unscaled_concurrent_risk_68')
# ## come back to this
# #
# #
# acgs_full_distribution<-tbl(config('db_src'), sql("select * from postgres_v61.acg.acg")) #%>%
# #
# #DBI::dbRemoveTable(req_env$db_src, dbplyr::in_schema('glp1_tte_v61', 'percentiles_by_year_rev'))
# #
# acgs_dist_query<- "CREATE TABLE rapid_research_glp1_v61.percentiles_by_year AS
#     WITH pct AS (
#       SELECT
#         acg_cohort_year,
#         transform(SEQUENCE(0, 1000, 1), i -> CAST(i AS DOUBLE) / 1000.0) AS probs,
#         approx_percentile(
#           unscaled_concurrent_risk,
#           transform(SEQUENCE(0, 1000, 1), i -> CAST(i AS DOUBLE) / 1000.0)
#         ) AS quantiles
#       FROM postgres_v61.acg.acg
#       where acg_code!='5200'
#       GROUP BY acg_cohort_year
#     )
#     SELECT
#       acg_cohort_year,
#       prob,
#       quantile
#     FROM pct
#     CROSS JOIN UNNEST(probs, quantiles) AS t(prob, quantile)"
# 
# test_query<-"SELECT transform(SEQUENCE(0, 10, 1), i -> i / 10.0) AS probs"
# 
# tbl(config('db_src'), sql(test_query))
# 
# DBI::dbExecute(config('db_src'), sql(acgs_dist_query))
# #DBI::dbRemoveTable(req_env$db_src, dbplyr::in_schema('glp1_tte_v61', 'cohort_aim1_unscaled_concurrent_risk_percentile_temp_stu_1275_rev'))
# #DBI::dbRemoveTable(req_env$db_src, dbplyr::in_schema('glp1_tte_v61', 'cohort_aim1_unscaled_concurrent_risk_percentile_stu_1275_rev'))
# ##
# percentiles_tbl<-results_tbl('percentiles_by_year', results_tag=FALSE)
# sample_tbl<-results_tbl('cohort_unscaled_concurrent_risk_68') %>% 
#   select(person_id, year=index_year, unscaled_concurrent_risk) %>% 
#   inner_join(percentiles_tbl, by=c('year'='acg_cohort_year')) %>%
#   mutate(abs_diff=abs(unscaled_concurrent_risk-quantile)) %>%
#   group_by(person_id) %>%
#   slice_min(abs_diff, with_ties=FALSE) %>% ungroup %>% 
#   rename(unscaled_concurrent_risk_percentile=prob) %>%
#   select(-quantile, -abs_diff, -year) %>%
#   output_tbl('cohort_unscaled_concurrent_risk_percentile_temp_68')
# #
# results_tbl('cohort_unscaled_concurrent_risk_68')  %>%
#   left_join(results_tbl('cohort_unscaled_concurrent_risk_percentile_temp_68'), by='person_id') %>%
#   mutate(unscaled_concurrent_risk_quintile=case_when(
#     unscaled_concurrent_risk_percentile<0.2~"Q1",
#     unscaled_concurrent_risk_percentile<0.4~"Q2",
#     unscaled_concurrent_risk_percentile<0.6~"Q3",
#     unscaled_concurrent_risk_percentile<0.8~"Q4",
#     TRUE~"Q5"
#   )) %>% 
#   output_tbl('cohort_unscaled_concurrent_risk_percentile_68')
# 
# 
# ## code remaining variables
# ## get ACG X
# ## define maximal set:
# ## everything in minimal set plus
# ## replace index year by index year+quarter,
# ## insurance, specialty utilization, prediabetes, hypertension, dyslipidemia, NAFLT
# ## OSA, PCOS, depression, anxiety, CKD [skip for now], history of eating disorders,
# ## prior antiobesity medications, metformin, insulin, other glucose lowering agents,
# ## antihypertensives, lipid lowering, systemic corticosteroids, 
# ## try few more options
# 
# 
# ### MEdication history
# ## prior other obesity medications
# ## metformin (if not present already)
# ## insulin
# ## other glucose lowering agents: sglt2, dpp4, sulfonyluria, tzd
# ## antihypertensive medications
# ## lipid lowering medications
# ## systemic corticosteroids
# 
# antihypertensives=read.csv('./specs/rx_antihypertensives_combined.csv') %>% mutate(batch=row_number()%%100) %>% 
#   output_tbl('antihypertensives', chunk.fields='batch')
# systemic_corticosteroids=read.csv('./specs/rx_systemic_steroids.csv') %>% mutate(batch=row_number()%%100) %>% 
#   output_tbl('systemic_corticosteroids', chunk.fields='batch')
# other_glucose_lowering=read.csv('./specs/rx_glucose_lowering.csv') %>% mutate(batch=row_number()%%100) %>% 
#   output_tbl('other_glucose_lowering', chunk.fields='batch')
# cohort_drug_history<-make_drug_history_flag(
#   cohort=results_tbl('cohort_unscaled_concurrent_risk_percentile_68') %>% select(-metformin_flag),
#   codeset=load_codeset('obesity_drug_codes'),
#   flag_colname='other_obesity_drugs_flag',
#   days_before=365L
# ) %>%
#   make_drug_history_flag(
#     cohort=.,
#     codeset=results_tbl('metformin_codeset_temp'),
#     flag_colname='metformin_flag',
#     days_before=365L
#   ) %>%
#   make_drug_history_flag(
#     cohort=.,
#     codeset=load_codeset('insulin'),
#     flag_colname='insulin_flag',
#     days_before=365L
#   ) %>%
#   make_drug_history_flag(
#     cohort=.,
#     codeset=other_glucose_lowering,
#     flag_colname='other_glucose_lowering_agents_flag',
#     days_before=365L
#   ) %>%
#   make_drug_history_flag(
#     cohort=.,
#     codeset=antihypertensives,
#     flag_colname='antihypertensives_flag',
#     days_before=365L
#   ) %>%
#   #  make_drug_history_flag(
#   #    cohort=.,
#   #    codeset=load_codeset('lipid_lowering'),
#   #    flag_colname='lipid_lowering_flag',
#   #    days_before=365L
#   #  ) %>%
#   make_drug_history_flag(
#     cohort=.,
#     codeset=systemic_corticosteroids,
#     flag_colname='systemic_corticosteroids_flag',
#     days_before=365L
#   ) %>%
#   output_tbl('cohort_drug_history_68')
# 
# # still need lipid lowering agents
# 
# 
# ### experiment with matching.
# ## minimal set of covariates: age (year as factor), sex, race/ethnicity,
# ### site, year of cohort entry, baseline BMI severity, op/ip/ed util, T2D
# 
# ## everything in minimal set plus
# ## replace index year by index year+quarter,
# ## insurance, specialty utilization, prediabetes, hypertension, dyslipidemia, NAFLT
# ## OSA, PCOS, depression, anxiety, CKD [skip for now], history of eating disorders,
# ## prior antiobesity medications, metformin, insulin, other glucose lowering agents,
# ## antihypertensives, lipid lowering, systemic corticosteroids, 



## investigate specialty visits in year following, primary cohort only
cohort_post_util<-get_specialty_util_post(results_tbl('cohort_matched_68'))
cohort_post_util %>% output_tbl("cohort_matched_68_post_util")
