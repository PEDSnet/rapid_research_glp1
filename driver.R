require(marginaleffects)
require(MatchIt)
require(broom)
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
append_sum(cohort='(T1) Of (B), patients treated with any of semaglutide/liragtluide/tirzepatide (ever)', persons=results_tbl('glp_1_rx') %>% distinct_ct, 'TRUE'=TRUE)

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
#bmi_val_no_perc_tbl<-cdm_tbl("measurement_anthro") %>% filter(measurement_concept_id==3038553L) %>% 
#  anti_join(bmi_perc_val_tbl, by=c('measurement_id'='bmi_measurement_id')) %>%
#  select(person_id, bmi_date=measurement_date, bmi=value_as_number, bmi_measurement_id=measurement_id) %>%
#  mutate(bmi_z_measurement_id=NA, bmi_z=NA, bmi_percentile=NA)

bmi_perc_val_tbl %>% select(all_of(bmi_cols)) %>% output_tbl('bmi_perc_val_rev')
bmi_val_no_perc_tbl<-cdm_tbl("measurement_anthro") %>% filter(measurement_concept_id==3038553L) %>% 
  anti_join(bmi_perc_val_tbl, by=c('measurement_id'='bmi_measurement_id')) %>%
  select(person_id, bmi_date=measurement_date, bmi=value_as_number, bmi_measurement_id=measurement_id) %>%
  mutate(bmi_z_measurement_id=sql("CAST(NULL AS BIGINT)"),
         bmi_z=sql("CAST(NULL AS DOUBLE)"),
         bmi_percentile=sql("CAST(NULL AS DOUBLE)")) %>%
  select(all_of(bmi_cols))
bmi_val_no_perc_tbl %>% output_tbl('bmi_val_no_perc_rev')
bmi_tbl<-results_tbl('bmi_perc_val_rev') %>% dplyr::union_all(results_tbl('bmi_val_no_perc_rev'))


#bmi_tbl<-bmi_perc_val_tbl %>%
#  dplyr::union_all(bmi_val_no_perc_tbl) 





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


################################# persistence subgroups (exploratory; E1) ####
## treated: >=3 (or >=6) distinct prescription dates in the first year, i.e.,
## >=2 (or >=5) after the index date on days 1-364; comparators: all untreated.
## All counted prescriptions precede the outcome window (earliest day 392).
## Run once (RERUN_MATCHING_PERSIST=TRUE), then set to FALSE; tables are frozen.
RERUN_MATCHING_PERSIST=FALSE
persist_specs<-list(
  list(tag='rx3_1y', min_after=2L, max_day=364L, label='3+ prescriptions in first year'),
  list(tag='rx6_1y', min_after=5L, max_day=364L, label='6+ prescriptions in first year')
)
if (RERUN_MATCHING_PERSIST) {
  for (sp in persist_specs) {
    get_persistent_ids(min_after=sp$min_after, max_day=sp$max_day) %>%
      output_tbl(paste0('treated_', sp$tag, '_ids'))
    (results_tbl('cohort_drug_history_68', results_tag=FALSE) %>%
        inner_join(results_tbl(paste0('treated_', sp$tag, '_ids')), by='person_id')) %>%
      dplyr::union(results_tbl('cohort_drug_history_68', results_tag=FALSE) %>% filter(cohort=='untreated')) %>%
      output_tbl(paste0('cohort_drug_history_', sp$tag))
    cohort_pre_match_p<-results_tbl(paste0('cohort_drug_history_', sp$tag)) %>% collect %>%
      prep_pre_match() %>%
      arrange(person_id)
    set.seed(20261214)
    m.out_p<-matchit(data=cohort_pre_match_p, formula=match_formula_final, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
    s.out_p<-summary(m.out_p)
    cohort_matched_p<-cohort_pre_match_p
    cohort_matched_p$weights=m.out_p$weights
    cohort_matched_p<-cohort_matched_p %>% filter(weights>0)
    cohort_matched_p %>% mutate(batch=row_number()%%10) %>% output_tbl(paste0('cohort_matched_', sp$tag), chunk.fields='batch')
    png(paste0('./results/matching_final_', sp$tag, '.png'), height=1200, width=1800, units='px')
    plot(s.out_p)
    dev.off()
  }
}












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
                             eating_disorder_flag+other_obesity_drugs_flag+insulin_flag+
                             metformin_flag+other_glucose_lowering_agents_flag+antihypertensives_flag+systemic_corticosteroids_flag')
make_logm_formula<-function(perc){
  as.formula(paste0('bmi_', perc, '_flag~cohort+entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag+insurance_class+gi_util+nutrition_util+
                             endocrinology_util+hypertension_flag+prediabetes_flag+ckd_flag+dyslipidemia_flag+
                             nafld_flag+osa_flag+pcos_flag+depression_flag+anxiety_flag+
                             eating_disorder_flag+other_obesity_drugs_flag+insulin_flag+
                             metformin_flag+other_glucose_lowering_agents_flag+antihypertensives_flag+systemic_corticosteroids_flag'))
}
lm_formula_non_t2d<-as.formula('bmi_diff~cohort+entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+insurance_class+gi_util+nutrition_util+
                             endocrinology_util+hypertension_flag+prediabetes_flag+ckd_flag+dyslipidemia_flag+
                             nafld_flag+osa_flag+pcos_flag+depression_flag+anxiety_flag+
                             eating_disorder_flag+other_obesity_drugs_flag+
                             insulin_flag+metformin_flag+other_glucose_lowering_agents_flag+antihypertensives_flag+systemic_corticosteroids_flag')
### cohort 68
cohort_68=results_tbl("cohort_matched_68") %>% collect %>% mutate(prediabetes_flag=as.integer(prediabetes_flag)) %>% prepare_model_data()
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
cohort_non_t2d=results_tbl("cohort_matched_non_t2d")%>% collect %>% mutate(prediabetes_flag=as.integer(prediabetes_flag)) %>% prepare_model_data()
lm.out_non_t2d<-cohort_non_t2d %>% filter(weights!=0) %>% mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>% 
  lm(formula=lm_formula_non_t2d)
## cohort semaglutide
cohort_semaglutide=results_tbl("cohort_matched_semaglutide")%>% collect %>% mutate(prediabetes_flag=as.integer(prediabetes_flag)) %>% prepare_model_data()
lm_semaglutide<-cohort_semaglutide %>% filter(weights!=0) %>% mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>% lm(formula=lm_formula_max)

## cohort mult
cohort_mult=results_tbl("cohort_matched_mult")%>% collect %>% mutate(prediabetes_flag=as.integer(prediabetes_flag)) %>% prepare_model_data()
lm_mult<-cohort_mult %>% filter(weights!=0) %>% mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>% lm(formula=lm_formula_max)

### cohort disp
#cohort_disp=results_tbl("cohort_matched_disp")
#lm_disp<-cohort_disp %>% filter(weights!=0) %>% mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>% lm(formula=lm_formula_max)
#

## cohort 42
cohort_42=results_tbl("cohort_matched_42")%>% collect %>% mutate(prediabetes_flag=as.integer(prediabetes_flag)) %>% prepare_model_data()
lm_42<-cohort_42 %>% filter(weights!=0) %>% mutate(bmi_ep42wk_w12wk=as.numeric(bmi_ep42wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep42wk_w12wk-baseline_bmi)/baseline_bmi) %>% lm(formula=lm_formula_max)

## cohort 104
cohort_104=results_tbl("cohort_matched_104")%>% collect %>% mutate(prediabetes_flag=as.integer(prediabetes_flag)) %>% prepare_model_data()
lm_104<-cohort_104 %>% filter(weights!=0) %>% mutate(bmi_ep104wk_w12wk=as.numeric(bmi_ep104wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep104wk_w12wk-baseline_bmi)/baseline_bmi) %>% lm(formula=lm_formula_max)


## persistence subgroups (exploratory; displayed in Figure 1)
cohort_rx3_1y=results_tbl("cohort_matched_rx3_1y")%>% collect %>% mutate(prediabetes_flag=as.integer(prediabetes_flag)) %>% prepare_model_data()
lm_rx3_1y<-cohort_rx3_1y %>% filter(weights!=0) %>% mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>% lm(formula=lm_formula_max)
cohort_rx6_1y=results_tbl("cohort_matched_rx6_1y")%>% collect %>% mutate(prediabetes_flag=as.integer(prediabetes_flag)) %>% prepare_model_data()
lm_rx6_1y<-cohort_rx6_1y %>% filter(weights!=0) %>% mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>% lm(formula=lm_formula_max)






#library(emmeans)
#emmeans(lm_68, specs="cohort")
#marginal standardization of model-predicted outcomes
 
alpha <- 0.05

## Figure 1 models. Model numbers 1-3 and 5-6 are unchanged so eFigures 2, 7, 8,
## 10, 11 still point at the same models; model 4 (was 3+ in 6 months) is now
## 3+ in first year (eFigure 9) and model 7 is 6+ in first year (eFigure 9b).
models=list(lm_68,
            lm.out_non_t2d,
            lm_semaglutide,
            lm_rx3_1y,
            lm_42,
            lm_104,
            lm_rx6_1y)
model_cohort_df<-data.frame(model=seq(1, 7, 1),
                            cohort=c('Primary: 68 week endpoint', 
                                     'Subcohort of primary: Non-T2D', 
                                     'Subcohort of primary: First prescribed semaglutide',
                                     'Exploratory: 3+ prescriptions in first year', 
                                     'With follow-up BMI around secondary endpoint--42 weeks', 
                                     'With follow-up BMI around secondary endpoint--104 weeks',
                                     'Exploratory: 6+ prescriptions in first year'),
                            figure_group=c('Primary',
                                           'Subgroup analyses',
                                           'Subgroup analyses',
                                           'Exploratory',
                                           'Secondary endpoints',
                                           'Secondary endpoints',
                                           'Exploratory'))

## Bonferroni family = every non-primary CI in Figures 1-2 (same rule as the
## original plan): 6 linear (Figure 1) + 4 risk differences (Figure 2) = 10.
## Per-comparison level 1 - 0.05/10 gives 95% family-wise coverage; the report
## labels these as "adjusted for multiple testing" rather than by level.
n_logistic_tests <- 4L
n_tests <- (length(models) - 1L) + n_logistic_tests
bonf_conf_level <- 1 - alpha / n_tests









summary_table_treatment <- purrr::imap_dfr(
  models,
  \(mod, model_number) {
    
    # Primary model gets a 95% CI.
    # Nonprimary models get a 99.44% Bonferroni CI.
    ci_level <- if (model_number == 1L) {
      0.95
    } else {
      bonf_conf_level
    }
    
    broom::tidy(
      mod,
      conf.int = TRUE,
      conf.level = ci_level
    ) %>%
      mutate(
        model = model_number,
        confidence_level = ci_level,
        multiplicity_adjusted = model_number != 1L
      ) %>%
      select(
        model,
        term,
        estimate,
        std.error,
        statistic,
        p.value,
        conf.low,
        conf.high,
        confidence_level,
        multiplicity_adjusted
      )
  }
) %>%
  inner_join(
    model_cohort_df,
    by = "model"
  ) %>% filter(term=='cohort1')




summary_table_final<-summary_table_treatment
require(marginaleffects)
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
#binary_results <- purrr::imap_dfr(
#  logistic_models,
#  \(mod, outcome) {
#    
#    get_binary_results(mod) %>%
#      mutate(outcome = outcome)
#    
#  }
#)

logistic_treatment <- purrr::imap_dfr(
  logistic_models,
  \(mod, outcome_name) {
    
    get_binary_results(
      model = mod,
      rd_conf_level = bonf_conf_level,
      descriptive_conf_level = 0.95
    ) %>%
      mutate(
        cohort = "Primary: 68 week endpoint",
        outcome = outcome_name,
        effect_type = "Adjusted risk difference",
        model_type = "Logistic"
      )
  }
)

########################################################################

persist_bal<-results_tbl('analysis_persistence') %>% collect %>%
  mutate(max_smd_matching=as.numeric(max_smd_matching))
bal_text<-function(tag){
  r<-persist_bal %>% filter(cohort_tag==tag)
  stopifnot(nrow(r)==1)
  if (r$max_smd_matching<0.1) 'Successfully balanced' else
    paste0('Not fully balanced: max SMD ', sprintf('%.3f', r$max_smd_matching), ' (', r$imbalanced_matching, ')')
}
cohorts<-c('Primary: 68 week endpoint', 
           'Subcohort of primary: Non-T2D', 
           'Subcohort of primary: T2D', 
           'Subcohort of primary: First prescribed semaglutide', 
           'Subcohort of primary: First prescribed liraglutide',
           'Subcohort of primary: First prescribed liraglutide and non-T2D', 
           'Subcohort of primary: First prescribed tirzepatide', 
           'Exploratory: 3+ prescriptions in first year', 
           'Exploratory: 6+ prescriptions in first year', 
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
             results_tbl('cohort_matched_rx3_1y') %>% filter(cohort=="1")%>% distinct_ct,
             results_tbl('cohort_matched_rx6_1y') %>% filter(cohort=="1")%>% distinct_ct,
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
                    bal_text('rx3_1y'),
                    bal_text('rx6_1y'),
                    'No: SMDs>0.1 for age, time period of cohort entry, obesity class, prior ED utilization, and unscaled concurrent risk',
                    'Successfully balanced',
                    'Successfully balanced')


matching_df<-as.data.frame(cbind(cohorts, n_treated, matching_results))
  
linear_tests_for_adjustment <- summary_table_final %>%
  filter(multiplicity_adjusted) %>%
  transmute(
    test_id = paste0("linear_", model),
    model_type = "Linear",
    model,
    outcome = NA_character_,
    p.value.raw = p.value
  )

logistic_tests_for_adjustment <- logistic_treatment %>%
  transmute(
    test_id = paste0("logistic_", outcome),
    model_type = "Logistic",
    model = NA_integer_,
    outcome,
    p.value.raw = rd_p.value
  )

all_nonprimary_tests <- bind_rows(
  linear_tests_for_adjustment,
  logistic_tests_for_adjustment
)

all_nonprimary_tests <- all_nonprimary_tests %>%
  mutate(
    p.value.bonferroni = p.adjust(
      p.value.raw,
      method = "bonferroni"
    ),
    adjustment_method = "Bonferroni",
    number_of_tests = n_tests,
    adjusted_confidence_level = bonf_conf_level
  )

linear_p_adjustment <- all_nonprimary_tests %>%
  filter(model_type == "Linear") %>%
  select(
    model,
    p.value.bonferroni
  )

summary_table_final <- summary_table_final %>%
  left_join(
    linear_p_adjustment,
    by = "model"
  ) %>%
  mutate(
    p.value.reported = if_else(
      multiplicity_adjusted,
      p.value.bonferroni,
      p.value
    )
  )


summary_table_expanded <- purrr::imap_dfr(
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
) %>% inner_join(model_cohort_df %>% select(model, cohort), by='model') %>%
  filter(term!='cohort1') %>%
  dplyr::union(
    summary_table_final %>% mutate(p.value=p.value.reported) %>% 
      select(model, term, estimate, std.error, statistic, p.value, conf.low, conf.high, cohort)
  ) %>% arrange(model, term)
summary_table_expanded %>% 
  mutate(p.value=as.numeric(round(p.value, 8))) %>% 
  output_tbl('analysis_summary_table_expanded')

logistic_p_adjustment <- all_nonprimary_tests %>%
  filter(model_type == "Logistic") %>%
  select(
    outcome,
    p.value.bonferroni
  )

logistic_treatment <- logistic_treatment %>%
  left_join(
    logistic_p_adjustment,
    by = "outcome"
  ) %>%
  mutate(
    p.value.reported = p.value.bonferroni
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



summary_table_final<-matching_df %>% left_join(summary_table_final, by=c('cohorts'='cohort'))

summary_table_final %>% 
  mutate(p.value=as.numeric(round(p.value, 8))) %>% 
  output_tbl('analysis_summary_table')





analysis_summary_table_expanded <- 
  expanded_logistic %>% mutate(p.value=round(p.value, 8)) %>% 
output_tbl("analysis_summary_table_expanded_logistic")





analysis_summary_table_logistic <- logistic_treatment %>%
  left_join(
    matching_df,
    by = c("cohort" = "cohorts")
  ) %>% output_tbl('analysis_summary_table_logistic')




## E-values for the primary estimates (R2.5)
require(EValue)
# primary continuous outcome: convert to standardized mean difference using the SD of the
# outcome in the matched cohort (total SD, the more conservative choice vs residual SD)
primary_tidy<-broom::tidy(lm_68) %>% filter(term=='cohort1')
sd_bmi_diff<-sd(model.frame(lm_68)$bmi_diff)
ev_primary<-evalues.OLS(est=primary_tidy$estimate, se=primary_tidy$std.error, sd=sd_bmi_diff)
# >=5% BMI reduction: risk ratio from g-computation (95% CI); common outcome, so use RR, not OR
rr5<-logistic_treatment %>% filter(outcome=='5%')
ev_rr5<-evalues.RR(est=rr5$risk_ratio, lo=rr5$rr_lcl, hi=rr5$rr_ucl)
evalue_rows<-function(ev, label){
  tibble(outcome=label,
         rr_point=ev['RR', 'point'], rr_lower=ev['RR', 'lower'], rr_upper=ev['RR', 'upper'],
         evalue_point=ev['E-values', 'point'],
         # E-value for the CI limit closest to the null (the other limit is NA)
         evalue_ci=coalesce(ev['E-values', 'lower'], ev['E-values', 'upper']))
}
bind_rows(
  evalue_rows(ev_primary, 'Primary: % BMI change at 68 weeks (approximate RR from standardized difference)'),
  evalue_rows(ev_rr5, '>=5% BMI reduction at 68 weeks (risk ratio)')
) %>%
  mutate(sd_bmi_diff=sd_bmi_diff) %>%
  output_tbl('analysis_evalues')





## investigate specialty visits in year following, primary cohort only
cohort_post_util<-get_specialty_util_post(results_tbl('cohort_matched_68'))
cohort_post_util %>% output_tbl("cohort_matched_68_post_util")


## prescribing patterns, primary cohort, treated only (E1/R2.1)
## outcome period = index date through 68 weeks (476 days)
RX_WINDOW_DAYS=476L
treated_68<-results_tbl('cohort_matched_68') %>% filter(cohort=="1") %>%
  select(person_id, cohort_entry_date, drug_type, t2d_flag)
rx_dates_68<-treated_68 %>%
  inner_join(results_tbl('glp_1_rx') %>% distinct(person_id, drug_exposure_start_date), by='person_id') %>%
  filter(drug_exposure_start_date>=cohort_entry_date,
         date_diff('day', cohort_entry_date, drug_exposure_start_date)<=RX_WINDOW_DAYS) %>%
  distinct(person_id, drug_type, drug_exposure_start_date)
rx_dates_68 %>%
  group_by(person_id, drug_type) %>%
  summarize(n_rx_dates=n(),
            first_rx_date=min(drug_exposure_start_date),
            last_rx_date=max(drug_exposure_start_date), .groups='drop') %>%
  mutate(days_first_to_last=date_diff('day', first_rx_date, last_rx_date)) %>%
  output_tbl('rx_patterns_68')
## concepts recorded at the index prescription (for 'Other analyses'), by T2D status
treated_68 %>%
  inner_join(results_tbl('glp_1_rx') %>% select(person_id, drug_exposure_start_date, drug_concept_id),
             by=c('person_id', 'cohort_entry_date'='drug_exposure_start_date')) %>%
  distinct(person_id, drug_type, t2d_flag, drug_concept_id) %>%
  inner_join(vocabulary_tbl('concept') %>% select(concept_id, concept_name, concept_code, vocabulary_id, concept_class_id),
             by=c('drug_concept_id'='concept_id')) %>%
  group_by(drug_type, t2d_flag, drug_concept_id, concept_name, concept_code, vocabulary_id, concept_class_id) %>%
  summarize(n_persons=n_distinct(person_id), .groups='drop') %>%
  output_tbl('index_rx_concepts_68')

## specialty of provider at index (R1.2), primary matched cohort
## source priority: (1) index_provider_id (prescriber for treated; visit provider for untreated)
##                  (2) provider on the index visit
##                  (3) provider on the visit of the baseline BMI measurement
## a source with a missing/uninformative specialty falls through to the next one
NO_INFO_SPECIALTY<-c(0L, 44814650L, 44814653L)  # no matching concept / No information / Unknown
prov_spec<-cdm_tbl('provider') %>% select(provider_id, specialty_concept_id, specialty_concept_name)
index_vis_prov<-cdm_tbl('visit_occurrence') %>%
  select(index_visit_occurrence_id=visit_occurrence_id, index_visit_provider_id=provider_id)
bmi_vis_prov<-cdm_tbl('measurement_anthro') %>%
  select(baseline_bmi_measurement_id=measurement_id, bmi_visit_occurrence_id=visit_occurrence_id) %>%
  inner_join(cdm_tbl('visit_occurrence') %>% select(bmi_visit_occurrence_id=visit_occurrence_id, bmi_visit_provider_id=provider_id),
             by='bmi_visit_occurrence_id') %>%
  select(baseline_bmi_measurement_id, bmi_visit_provider_id)
results_tbl('cohort_matched_68') %>%
  select(person_id, cohort, drug_type, index_provider_id, index_visit_occurrence_id, baseline_bmi_measurement_id) %>%
  left_join(index_vis_prov, by='index_visit_occurrence_id') %>%
  left_join(bmi_vis_prov, by='baseline_bmi_measurement_id') %>%
  left_join(prov_spec %>% rename(index_provider_id=provider_id, spec_id_1=specialty_concept_id, spec_name_1=specialty_concept_name),
            by='index_provider_id') %>%
  left_join(prov_spec %>% rename(index_visit_provider_id=provider_id, spec_id_2=specialty_concept_id, spec_name_2=specialty_concept_name),
            by='index_visit_provider_id') %>%
  left_join(prov_spec %>% rename(bmi_visit_provider_id=provider_id, spec_id_3=specialty_concept_id, spec_name_3=specialty_concept_name),
            by='bmi_visit_provider_id') %>%
  mutate(ok_1=!is.na(spec_id_1) & !(spec_id_1 %in% !!NO_INFO_SPECIALTY),
         ok_2=!is.na(spec_id_2) & !(spec_id_2 %in% !!NO_INFO_SPECIALTY),
         ok_3=!is.na(spec_id_3) & !(spec_id_3 %in% !!NO_INFO_SPECIALTY)) %>%
  mutate(specialty_source=case_when(ok_1~'Index provider',
                                    ok_2~'Index visit provider',
                                    ok_3~'Baseline BMI visit provider',
                                    TRUE~'None available'),
         specialty_concept_id=case_when(ok_1~spec_id_1, ok_2~spec_id_2, ok_3~spec_id_3),
         specialty_concept_name=case_when(ok_1~spec_name_1, ok_2~spec_name_2, ok_3~spec_name_3,
                                          TRUE~'No specialty available')) %>%
  select(person_id, cohort, drug_type, specialty_source, specialty_concept_id, specialty_concept_name) %>%
  output_tbl('index_specialty_68')





## provider specialty group at index (R1.2; coauthor categories)
## crosswalk is keyed on specialty_concept_name ('No specialty available' has no
## concept ID); concept IDs are attached from the data and saved with the crosswalk
spec_grp_levels<-c('General Pediatrics / Adolescent Medicine', 'Endocrinology',
                   'Other relevant specialties', 'Other specialties', 'Unknown / Unclassifiable')
spec_xwalk_names<-read.csv('./specs/specialty_index_crosswalk.csv', stringsAsFactors=FALSE) %>%
  mutate(specialty_concept_name=trimws(specialty_concept_name))
stopifnot(all(spec_xwalk_names$specialty_group %in% spec_grp_levels),
          !any(duplicated(spec_xwalk_names$specialty_concept_name)))
spec_obs<-results_tbl('index_specialty_68') %>%
  distinct(specialty_concept_id, specialty_concept_name) %>% collect %>%
  mutate(specialty_concept_name=trimws(specialty_concept_name))
spec_unmapped<-spec_obs %>% anti_join(spec_xwalk_names, by='specialty_concept_name')
if (nrow(spec_unmapped)>0) {
  print(spec_unmapped)
  stop('Specialties in index_specialty_68 not in the crosswalk: add them to ./specs/specialty_index_crosswalk.csv')
}
# listed in the crosswalk but not observed (informational; e.g., spelling differences)
print(spec_xwalk_names %>% anti_join(spec_obs, by='specialty_concept_name'))
spec_xwalk<-spec_obs %>% inner_join(spec_xwalk_names, by='specialty_concept_name')
stopifnot(nrow(spec_xwalk)==nrow(spec_obs))
spec_xwalk %>% output_tbl('specialty_index_crosswalk')
write.csv(spec_xwalk, './specs/specialty_index_crosswalk_with_ids.csv', row.names=FALSE)


results_tbl('index_specialty_68') %>%
  mutate(specialty_concept_name=trimws(specialty_concept_name)) %>%
  inner_join(results_tbl('specialty_index_crosswalk') %>% distinct(specialty_concept_name, specialty_group),
             by='specialty_concept_name') %>%
  output_tbl('index_specialty_group_68')
stopifnot(results_tbl('index_specialty_group_68') %>% distinct_ct ==
            results_tbl('index_specialty_68') %>% distinct_ct,
          (results_tbl('index_specialty_group_68') %>% summarize(n=n()) %>% collect %>% pull(n)) ==
            results_tbl('index_specialty_68') %>% distinct_ct)




## diabetes characteristics, primary matched cohort (R2.2)
HBA1C_LOOKBACK_WEEKS=52L
results_tbl('cohort_matched_68') %>%
  select(person_id, cohort, drug_type, cohort_entry_date, t2d_flag, prediabetes_flag,
         metformin_flag, insulin_flag, other_glucose_lowering_agents_flag) %>%
  get_baseline_hba1c(lookback_weeks=HBA1C_LOOKBACK_WEEKS) %>%
  get_first_t2d_dx_date() %>%
  output_tbl('baseline_diabetes_68')




### sensitivity analyses

######################################################################################
############################ Revision: new cohorts (C1, C2) ##########################
######################################################################################

## C1.1 eligible cohort regardless of 68-week outcome BMI availability (R2.4)
## T15 and U15 are the eligible treated/untreated cohorts; observed_68 = has outcome BMI
observed_68_ids<-results_tbl('treated_final_68') %>% distinct(person_id) %>%
  dplyr::union(results_tbl('untreated_final_68') %>% distinct(person_id)) %>%
  mutate(observed_68=1L)
treated_elig<-results_tbl('treated_w_no_syndromic_obesity') %>%
  rename(baseline_bmi_z_measurement_id=bmi_z_measurement_id, baseline_bmi_date=bmi_date, baseline_bmi_z=bmi_z,
         baseline_bmi_measurement_id=bmi_measurement_id, baseline_bmi_percentile=bmi_percentile, baseline_bmi=bmi,
         baseline_p95=p95, baseline_p85=p85) %>%
  mutate(cohort='treated')
untreated_elig<-results_tbl('untreated_w_no_syndromic_obesity') %>%
  mutate(cohort='untreated')
treated_elig %>%
  dplyr::union_all(untreated_elig) %>%
  left_join(observed_68_ids, by='person_id') %>%
  mutate(observed_68=coalesce(observed_68, 0L)) %>%
  output_tbl('cohort_elig')

## C1.2 ACG input for the eligible cohort (same definition as cohort_acg_input_68)
results_tbl('cohort_elig') %>%
  mutate(index_start_date=date_add('day', -365L, cohort_entry_date),
         index_end_date=cohort_entry_date) %>%
  select(person_id, index_start_date, index_end_date) %>%
  output_tbl('cohort_acg_input_elig')



VALIDATE_BUILD_COMPARATOR=FALSE
if (VALIDATE_BUILD_COMPARATOR) {
  val_start<-valid_date_and_sex %>% select(person_id, birth_date, site) %>%
    anti_join(results_tbl('glp_1_rx'), by='person_id')
  val<-build_comparator(start_tbl=val_start, prefix='val_untreated', bmi_tbl=bmi_tbl, max_step=6L)
  orig<-results_tbl('unmatched_cohort_attrition') %>% collect %>%
    mutate(step=stringr::str_extract(cohort, "(?<=\\().*?(?=\\))")) %>%
    filter(step %in% paste0('U', 1:6)) %>%
    select(step, persons_original=persons)
  print(val$counts %>% left_join(orig, by='step') %>%
          mutate(match=as.numeric(persons)==as.numeric(persons_original)))
}


## C2.1 later-treated pool (R2.3): persons with a sema/lira/tirz Rx whose first Rx date
## bounds their candidate comparator visits (visits strictly before first Rx only)
results_tbl('glp_1_rx') %>%
  group_by(person_id) %>%
  summarize(first_rx_date=min(drug_exposure_start_date), .groups='drop') %>%
  output_tbl('later_treated_first_rx')
lt_start<-valid_date_and_sex %>% select(person_id, birth_date, site) %>%
  inner_join(results_tbl('later_treated_first_rx') %>% select(person_id, max_visit_date=first_rx_date),
             by='person_id')

## C2.2 apply U2-U15 to the later-treated pool
lt<-build_comparator(start_tbl=lt_start, prefix='later_treated', bmi_tbl=bmi_tbl,
                     restrict_to_max_visit_date=TRUE)
lt$counts %>% output_tbl('later_treated_attrition')

## C2.3 ACG input for the later-treated comparator cohort
## kept separate from cohort_acg_input_elig: the same person can be in both with
## different index dates (control visit before first Rx vs first Rx)
results_tbl(lt$final_tbl_name) %>%
  mutate(index_start_date=date_add('day', -365L, cohort_entry_date),
         index_end_date=cohort_entry_date) %>%
  select(person_id, index_start_date, index_end_date) %>%
  output_tbl('cohort_acg_input_later_treated')

## C1.3 covariates for the eligible cohort (R2.4)
acgs_elig<-results_tbl('acg_output_cohort_acg_input_elig', results_tag=FALSE) %>%
  mutate(patient_id = as.integer(sql("split_part(patient_id, '_', 1)")))
get_all_variables(cohort_start=results_tbl('cohort_elig', results_tag=FALSE),
                  tag='_elig',
                  acgs_all=acgs_elig)
# -> cohort_drug_history_elig (keeps cohort and observed_68)

## C2.4 covariates for the later-treated comparator cohort (R2.3)
acgs_later_treated<-results_tbl('acg_output_cohort_acg_input_later_treated', results_tag=FALSE) %>%
  mutate(patient_id = as.integer(sql("split_part(patient_id, '_', 1)")))
get_all_variables(cohort_start=results_tbl('later_treated_w_no_syndromic_obesity', results_tag=FALSE) %>%
                    mutate(cohort='later_treated'),
                  tag='_later_treated',
                  acgs_all=acgs_later_treated)
# -> cohort_drug_history_later_treated

WINDOW_END_DAYS=560L   # 68 weeks + 12-week window
site_data_end<-cdm_tbl('visit_occurrence') %>%
  filter(visit_concept_id %in% c(9201L, 9202L, 9203L, 581399L)) %>%
  group_by(site) %>%
  summarize(site_data_end=max(visit_start_date, na.rm=TRUE), .groups='drop') %>%
  compute_new()
results_tbl('cohort_elig') %>%
  select(person_id, cohort, site, cohort_entry_date, observed_68) %>%
  inner_join(site_data_end, by='site') %>%
  mutate(window_end_date=date_add('day', WINDOW_END_DAYS, cohort_entry_date),
         window_closed=as.integer(window_end_date<=site_data_end)) %>%
  select(person_id, cohort, site, cohort_entry_date, window_end_date, site_data_end, observed_68, window_closed) %>%
  output_tbl('elig_window_68')


## C2.5 later-treated comparators: timing of first Rx, pre-Rx visits, outcome availability
lt_final<-results_tbl('later_treated_w_no_syndromic_obesity') %>%
  select(person_id, cohort_entry_date) %>% #, birth_date) %>%
  inner_join(results_tbl('later_treated_first_rx'), by='person_id')
# OP physician visits between study start and first Rx (U2-level visits, before age filter)
lt_pre_rx_visits<-lt_final %>%
  inner_join(cdm_tbl('visit_occurrence') %>% filter(visit_concept_id %in% c(9202L)) %>%
               select(person_id, visit_start_date), by='person_id') %>%
  filter(visit_start_date>STUDY_START_DATE, visit_start_date<first_rx_date) %>%
  group_by(person_id) %>%
  summarize(n_pre_rx_op_visit_dates=n_distinct(visit_start_date), .groups='drop')
# 68-week outcome BMI availability (same definition as U16)
lt_obs_68<-get_followup_bmi(cohort=results_tbl('later_treated_w_no_syndromic_obesity'),
                            bmi_tbl=bmi_tbl %>% filter(bmi>=8, bmi<=100),
                            endpoint_weeks=68, window_weeks=12) %>%
  distinct(person_id) %>% mutate(observed_68=1L)
lt_final %>%
  mutate(days_to_first_rx=date_diff('day', cohort_entry_date, first_rx_date)) %>%
  left_join(lt_pre_rx_visits, by='person_id') %>%
  left_join(lt_obs_68, by='person_id') %>%
  left_join(results_tbl('treated_w_no_syndromic_obesity') %>% distinct(person_id) %>% mutate(in_treated_t15=1L), by='person_id') %>%
  left_join(results_tbl('cohort_matched_68') %>% filter(cohort=="1") %>% distinct(person_id) %>% mutate(in_matched_treated=1L), by='person_id') %>%
  mutate(observed_68=coalesce(observed_68, 0L),
         in_treated_t15=coalesce(in_treated_t15, 0L),
         in_matched_treated=coalesce(in_matched_treated, 0L),
         rx_within_68wk=as.integer(days_to_first_rx<=476L)) %>%
  select(person_id, cohort_entry_date, first_rx_date, days_to_first_rx, rx_within_68wk,
         n_pre_rx_op_visit_dates, observed_68, in_treated_t15, in_matched_treated) %>%
  output_tbl('later_treated_desc')


## C2.6 BMI trajectory after the sampled visit (R2.3)
TRAJ_MIN_DAYS=91L
TRAJ_MAX_DAYS=365L
traj_cols<-c('person_id', 'site', 'age_years', 'sex_cat', 'cohort_entry_date',
             'baseline_bmi', 'baseline_bmi_date', 'baseline_p95', 'first_rx_date', 'traj_group')
results_tbl('later_treated_w_no_syndromic_obesity') %>%
  inner_join(results_tbl('later_treated_first_rx'), by='person_id') %>%
  mutate(traj_group='Later-treated') %>%
  select(all_of(traj_cols)) %>%
  output_tbl('traj_base_later_treated')
results_tbl('untreated_w_no_syndromic_obesity') %>%
  mutate(first_rx_date=sql("CAST(NULL AS DATE)"),
         traj_group='Current comparator') %>%
  select(all_of(traj_cols)) %>%
  output_tbl('traj_base_current')
traj_base<-results_tbl('traj_base_later_treated') %>%
  dplyr::union_all(results_tbl('traj_base_current'))
traj_fu<-traj_base %>%
  select(person_id, traj_group, cohort_entry_date, first_rx_date) %>%
  inner_join(bmi_tbl %>% filter(bmi>=8, bmi<=100) %>% select(person_id, fu_bmi_date=bmi_date, fu_bmi=bmi),
             by='person_id') %>%
  filter(fu_bmi_date>=date_add('day', TRAJ_MIN_DAYS, cohort_entry_date),
         fu_bmi_date<=date_add('day', TRAJ_MAX_DAYS, cohort_entry_date)) %>%
  # later-treated: only BMIs strictly before the first prescription
  filter(is.na(first_rx_date) | fu_bmi_date<first_rx_date) %>%
  group_by(person_id, traj_group) %>%
  slice_max(fu_bmi_date, n=1, with_ties=FALSE) %>%
  ungroup() %>%
  select(person_id, traj_group, fu_bmi_date, fu_bmi)
traj_base %>%
  left_join(traj_fu, by=c('person_id', 'traj_group')) %>%
  mutate(has_fu_bmi=as.integer(!is.na(fu_bmi)),
         days_from_baseline_bmi=date_diff('day', baseline_bmi_date, fu_bmi_date)) %>%
  output_tbl('bmi_trajectory_68')










# matched but unadjusted
cohort_68=results_tbl("cohort_matched_68") %>% collect %>% 
  mutate(prediabetes_flag=as.integer(prediabetes_flag)) %>% prepare_model_data()
lm_unadjusted<-cohort_68 %>% filter(weights!=0) %>% mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>% 
  lm(formula=as.formula('bmi_diff~cohort'))
# unmatched:
cohort_unmatched<-results_tbl('cohort_drug_history_68') %>% collect %>% 
  mutate(prediabetes_flag=as.integer(prediabetes_flag))  %>%
  mutate(cohort=case_when(cohort=='treated'~"1",
                          TRUE~"0")) %>% 
  prepare_model_data()
  
# models
# unadjusted
lm_unadjusted<-cohort_68 %>% filter(weights!=0) %>% mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>% 
  lm(formula=as.formula('bmi_diff~cohort'))


# unmatched and unadjusted
lm_unmatched_unadjusted<-cohort_unmatched %>% mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>% 
  lm(formula=as.formula('bmi_diff~cohort'))

# matched on everything and adjusted
match_formula_max=as.formula('cohort~entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag+insurance_class+gi_util+nutrition_util+
                             endocrinology_util+hypertension_flag+prediabetes_flag+ckd_flag+dyslipidemia_flag+
                             nafld_flag+osa_flag+pcos_flag+depression_flag+anxiety_flag+
                             eating_disorder_flag+other_obesity_drugs_flag+
                             insulin_flag+metformin_flag+other_glucose_lowering_agents_flag+antihypertensives_flag+systemic_corticosteroids_flag')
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
  mutate(insulin_flag=as.factor(insulin_flag)) %>%   
  mutate(other_glucose_lowering_agents_flag=as.factor(other_glucose_lowering_agents_flag)) %>%   
  mutate(antihypertensives_flag=as.factor(antihypertensives_flag)) %>%   
  mutate(systemic_corticosteroids_flag=as.factor(systemic_corticosteroids_flag))   
## set to TRUE only to deliberately regenerate the maximal-covariate matched cohort
RERUN_MATCHING_MAX=FALSE
if (RERUN_MATCHING_MAX) {
  require(MatchIt)
  m.out_max<-matchit(data=cohort_pre_match_68, formula=match_formula_max, method="nearest", exact='t2d_flag', verbose=TRUE, ratio=1)
  s.out_max<-summary(m.out_max)
  cohort_matched_max<-cohort_pre_match_68
  cohort_matched_max$weights=m.out_max$weights
  cohort_matched_max<-cohort_matched_max %>% filter(weights>0)
  cohort_matched_max %>% mutate(batch=row_number()%%5) %>% output_tbl("cohort_matched_max", chunk.fields='batch')
  png('./results/matching_max.png', height=1200, width=1800, units='px')
  plot(s.out_max)
  dev.off()
}

## propensity scores for overlap diagnostics (R2.5); no rematching
## MatchIt's default distance is a logistic-regression PS fit on the full formula
## (exact matching on t2d_flag only restricts which pairs are allowed), so refitting
## the same glm on the same pre-match data reproduces the PS used for matching.
ps_glm_primary<-glm(match_formula_final, data=cohort_pre_match_68, family=binomial())
ps_glm_max<-glm(match_formula_max, data=cohort_pre_match_68, family=binomial())
matched_ids_primary<-results_tbl('cohort_matched_68') %>% distinct(person_id) %>% collect %>% mutate(matched_primary=1L)
matched_ids_max<-results_tbl('cohort_matched_max') %>% distinct(person_id) %>% collect %>% mutate(matched_max=1L)
cohort_pre_match_68 %>%
  select(person_id, cohort, t2d_flag) %>%
  mutate(ps_primary=as.numeric(fitted(ps_glm_primary)),
         ps_max=as.numeric(fitted(ps_glm_max))) %>%
  left_join(matched_ids_primary, by='person_id') %>%
  left_join(matched_ids_max, by='person_id') %>%
  mutate(matched_primary=coalesce(matched_primary, 0L),
         matched_max=coalesce(matched_max, 0L),
         cohort=as.character(cohort), t2d_flag=as.character(t2d_flag)) %>%
  mutate(batch=row_number()%%100) %>%
  output_tbl('ps_distance_68', chunk.fields='batch')








lm_formula_max<-as.formula('bmi_diff~cohort+entry_age+sex_cat+eth_cat+
                         site+index_year_quarter+obesity_class+unscaled_concurrent_risk_quintile+
                         ip_util+op_util+ed_util+t2d_flag+insurance_class+gi_util+nutrition_util+
                             endocrinology_util+hypertension_flag+prediabetes_flag+ckd_flag+dyslipidemia_flag+
                             nafld_flag+osa_flag+pcos_flag+depression_flag+anxiety_flag+
                             eating_disorder_flag+other_obesity_drugs_flag+
                             insulin_flag+metformin_flag+other_glucose_lowering_agents_flag+antihypertensives_flag+systemic_corticosteroids_flag')
cohort_max=results_tbl("cohort_matched_max") %>% collect %>% 
  mutate(prediabetes_flag=as.integer(prediabetes_flag)) %>% prepare_model_data()
lm_max<-cohort_max %>% filter(weights!=0) %>% mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>% 
  lm(formula=lm_formula_max)


# additionally adjusted for baseline HbA1c category (incl. not measured)
hba1c_68<-results_tbl('baseline_diabetes_68') %>% select(person_id, baseline_hba1c) %>% collect %>%
  mutate(baseline_hba1c=as.numeric(baseline_hba1c),
         hba1c_cat=factor(case_when(is.na(baseline_hba1c)~"Not measured",
                                    baseline_hba1c<5.7~"<5.7%",
                                    baseline_hba1c<6.5~"5.7-6.4%",
                                    baseline_hba1c<8~"6.5-7.9%",
                                    TRUE~">=8%"),
                          levels=c("<5.7%", "5.7-6.4%", "6.5-7.9%", ">=8%", "Not measured"))) %>%
  select(person_id, hba1c_cat)
lm_formula_hba1c<-update(lm_formula_max, . ~ . + hba1c_cat)
lm_hba1c<-cohort_68 %>% filter(weights!=0) %>%
  inner_join(hba1c_68, by='person_id') %>%
  mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%
  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>%
  lm(formula=lm_formula_hba1c)


# additionally adjusted for continuous baseline BMI (natural spline, 3 df), keeping obesity class
lm_formula_bmi_cont<-update(lm_formula_max, . ~ . + splines::ns(baseline_bmi, df=3))
cohort_68_bmi_cont<-cohort_68 %>% filter(weights!=0) %>%
  mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%
  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>%
  as.data.frame()
lm_bmi_cont<-lm(formula=lm_formula_bmi_cont, data=cohort_68_bmi_cont)



## treatment x T2D interaction (R2.2), primary matched cohort; exploratory, 95% CI
lm_formula_int<-update(lm_formula_max, . ~ . + cohort:t2d_flag)
lm_formula_int_hba1c<-update(lm_formula_hba1c, . ~ . + cohort:t2d_flag)
cohort_68_int<-cohort_68 %>% filter(weights!=0) %>%
  inner_join(hba1c_68, by='person_id') %>%
  mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%
  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi)
lm_int<-lm(formula=lm_formula_int, data=cohort_68_int)
lm_int_hba1c<-lm(formula=lm_formula_int_hba1c, data=cohort_68_int)
get_interaction_results<-function(model, model_label){
  # stratum-specific treatment effects (g-computation within T2D strata)
  strata<-avg_comparisons(model, variables='cohort', by='t2d_flag', conf_level=0.95) %>%
    as.data.frame() %>%
    transmute(model=model_label,
              row_type=paste0('Effect: ', if_else(as.character(t2d_flag)=='1', 'T2D', 'No T2D')),
              estimate, std.error, conf.low, conf.high, p.value)
  # difference between strata = interaction coefficient (linear model)
  int_term<-broom::tidy(model, conf.int=TRUE, conf.level=0.95) %>%
    filter(term=='cohort1:t2d_flag1') %>%
    transmute(model=model_label,
              row_type='Difference (T2D minus no T2D)',
              estimate, std.error, conf.low, conf.high, p.value)
  n_by_stratum<-model.frame(model) %>% count(t2d_flag, cohort) %>% nrow()
  stopifnot(n_by_stratum==4L)
  bind_rows(strata, int_term)
}
interaction_t2d<-bind_rows(
  get_interaction_results(lm_int, 'Primary covariate set'),
  get_interaction_results(lm_int_hba1c, 'Primary covariate set + HbA1c category')
) %>%
  mutate(confidence_level=0.95)
interaction_t2d %>% output_tbl('analysis_interaction_t2d')

## persistence subgroups (E1): exploratory, 95% CI; refits primary and 3+/6-month
## cohorts at 95% so all rows are comparable (published 3+/6-month CI is Bonferroni)
match_vars<-c('entry_age', 'sex_cat', 'eth_cat', 'site', 'index_year_quarter', 'obesity_class',
              'unscaled_concurrent_risk_quintile', 'ip_util', 'op_util', 'ed_util', 't2d_flag')
model_vars<-setdiff(all.vars(lm_formula_max), c('bmi_diff', 'cohort'))
per_level_smd<-function(dat, var){
  lv<-sort(unique(as.character(dat[[var]])))
  purrr::map_dfr(lv, function(l){
    x<-as.integer(as.character(dat[[var]])==l)
    p1<-mean(x[dat$cohort=='1']); p0<-mean(x[dat$cohort=='0'])
    tibble(variable=var, level=l, p_treated=p1, p_untreated=p0,
           smd=ifelse(p1 %in% c(0,1), NA, (p1-p0)/sqrt(p1*(1-p1))))
  })
}
get_smd<-function(dat, vars){
  purrr::map_dfr(vars, function(v){
    if (is.numeric(dat[[v]])) {
      m1<-mean(dat[[v]][dat$cohort=='1'], na.rm=TRUE); m0<-mean(dat[[v]][dat$cohort=='0'], na.rm=TRUE)
      tibble(covariate=v, smd=abs((m1-m0)/sd(dat[[v]][dat$cohort=='1'], na.rm=TRUE)))
    } else {
      per_level_smd(dat, v) %>% filter(!is.na(smd)) %>%
        transmute(covariate=paste0(variable, ': ', level), smd=abs(smd))
    }
  })
}
persist_cohorts<-list(
  list(tag='68',     label='Primary: all prescribed'),
  list(tag='mult',   label='3+ prescriptions in first 6 months'),
  list(tag='rx3_1y', label='3+ prescriptions in first year'),
  list(tag='rx6_1y', label='6+ prescriptions in first year')
)
persist_out<-purrr::imap(persist_cohorts, function(pc, i){
  dat<-results_tbl(paste0('cohort_matched_', pc$tag)) %>% collect %>%
    mutate(prediabetes_flag=as.integer(prediabetes_flag)) %>% prepare_model_data() %>%
    filter(weights!=0) %>%
    mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%
    mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>%
    as.data.frame()
  m<-lm(formula=lm_formula_max, data=dat)
  cmp<-avg_comparisons(m, variables='cohort', conf_level=0.95)
  pred<-avg_predictions(m, variables='cohort', conf_level=0.95)
  smd_match<-get_smd(dat, match_vars)
  smd_all<-get_smd(dat, model_vars)
  list(
    row=tibble(model=i, cohort_tag=pc$tag, cohort=pc$label,
               n_treated=sum(dat$cohort=='1'), n_untreated=sum(dat$cohort=='0'),
               estimate=cmp$estimate, std.error=cmp$std.error, conf.low=cmp$conf.low,
               conf.high=cmp$conf.high, p.value=cmp$p.value, confidence_level=0.95,
               mean_cohort_0=pred$estimate[pred$cohort==0], mean_cohort_1=pred$estimate[pred$cohort==1],
               max_smd_matching=max(smd_match$smd, na.rm=TRUE),
               imbalanced_matching=paste(smd_match$covariate[smd_match$smd>0.1], collapse='; '),
               n_imbalanced_all=sum(smd_all$smd>0.1, na.rm=TRUE),
               n_covariates_all=nrow(smd_all)),
    smd=bind_rows(smd_match %>% mutate(set='matching'), smd_all %>% mutate(set='outcome model')) %>%
      mutate(cohort_tag=pc$tag)
  )
})
purrr::map_dfr(persist_out, 'row') %>% output_tbl('analysis_persistence')
purrr::map_dfr(persist_out, 'smd') %>% output_tbl('analysis_persistence_smd')


## treatment x provider specialty group at index (R1.2); exploratory, 95% CI
## reference group: General Pediatrics / Adolescent Medicine
#spec_68<-results_tbl('index_specialty_group_68') %>% select(person_id, specialty_group) %>% collect %>%
#  mutate(specialty_group=factor(specialty_group, levels=spec_grp_levels))
#cohort_68_spec<-cohort_68 %>% filter(weights!=0) %>%
#  inner_join(spec_68, by='person_id') %>%
#  mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%
#  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>%
#  as.data.frame()
#stopifnot(nrow(cohort_68_spec)==nrow(cohort_68 %>% filter(weights!=0)))
#lm_formula_spec_add<-update(lm_formula_max, . ~ . + specialty_group)
#lm_formula_spec_int<-update(lm_formula_max, . ~ . + specialty_group + cohort:specialty_group)
#lm_spec_add<-lm(formula=lm_formula_spec_add, data=cohort_68_spec)
#lm_spec_int<-lm(formula=lm_formula_spec_int, data=cohort_68_spec)
#spec_cells<-cohort_68_spec %>%
#  count(specialty_group, cohort) %>%
#  pivot_wider(names_from=cohort, values_from=n, values_fill=0L, names_prefix='n_') %>%
#  rename(n_untreated=n_0, n_treated=n_1) %>%
#  mutate(small_cell_flag=as.integer(n_treated<5 | n_untreated<5),
#         estimable=as.integer(n_treated>0 & n_untreated>0))
#spec_strata<-avg_comparisons(lm_spec_int, variables='cohort', by='specialty_group', conf_level=0.95) %>%
#  as.data.frame() %>%
#  transmute(specialty_group=as.character(specialty_group), estimate, std.error, conf.low, conf.high, p.value)
#spec_global<-anova(lm_spec_add, lm_spec_int)
#interaction_spec<-spec_cells %>%
#  mutate(specialty_group=as.character(specialty_group)) %>%
#  left_join(spec_strata, by='specialty_group') %>%
#  # a stratum with no treated or no untreated patients has no stratum-specific effect
#  mutate(across(c(estimate, std.error, conf.low, conf.high, p.value), ~if_else(estimable==1L, .x, NA_real_))) %>%
#  mutate(row_type='Effect within specialty group') %>%
#  bind_rows(tibble(specialty_group='All', row_type='Global interaction test (F)',
#                   p.value=spec_global$`Pr(>F)`[2], statistic=spec_global$F[2],
#                   df=spec_global$Df[2])) %>%
#  mutate(confidence_level=0.95)
#interaction_spec %>% output_tbl('analysis_interaction_specialty')





sensitivity_models<-list(lm_unadjusted, lm_unmatched_unadjusted, lm_max, lm_hba1c, lm_bmi_cont)
model_cohort_df_sens<-data.frame(model=seq(1, 5, 1),
                                 cohort=c('Matched cohort, unadjusted', 
                                          'Unmatched and unadjusted', 
                                          'Matched on maximal set of covariates',
                                          'Additionally adjusted for baseline HbA1c category (incl. not measured)',
                                          'Additionally adjusted for continuous baseline BMI (natural spline, 3 df)'))

summary_table_treatment_sens <- purrr::imap_dfr(
  sensitivity_models,
  \(mod, model_number) {

    ci_level <- 0.95
    
    broom::tidy(
      mod,
      conf.int = TRUE,
      conf.level = ci_level
    ) %>%
      mutate(
        model = model_number,
        confidence_level = ci_level,
        multiplicity_adjusted = 0L
      ) %>%
      select(
        model,
        term,
        estimate,
        std.error,
        statistic,
        p.value,
        conf.low,
        conf.high,
        confidence_level,
        multiplicity_adjusted
      )
  }
) %>%
  inner_join(
    model_cohort_df_sens,
    by = "model"
  ) %>% filter(term=='cohort1')

summary_table_sens<-summary_table_treatment_sens

get_marginal<-function(model, cohort_level, coef){
  avg_predictions(
    model,
    variables = "cohort",
    conf_level = 0.95
  ) %>% filter(cohort==!!cohort_level) %>% pull(!!coef)
}

summary_table_sens$mean_cohort_0<-sapply(sensitivity_models, get_marginal, cohort_level=0, coef='estimate')
summary_table_sens$CI_low_cohort_0<-sapply(sensitivity_models, get_marginal, cohort_level=0, coef='conf.low')
summary_table_sens$CI_high_cohort_0<-sapply(sensitivity_models, get_marginal, cohort_level=0, coef='conf.high')
summary_table_sens$mean_cohort_1<-sapply(sensitivity_models, get_marginal, cohort_level=1, coef='estimate')
summary_table_sens$CI_low_cohort_1<-sapply(sensitivity_models, get_marginal, cohort_level=1, coef='conf.low')
summary_table_sens$CI_high_cohort_1<-sapply(sensitivity_models, get_marginal, cohort_level=1, coef='conf.high')



## IPCW for missing 68-week outcome BMI (R2.4); sensitivity, 95% CI, HC3 SEs
## missingness model: P(outcome BMI observed | arm, baseline covariates), fit separately
## by arm (= full treatment interaction), on the eligible cohort (T15 + U15)
elig_window<-results_tbl('elig_window_68') %>% select(person_id, window_closed) %>% collect %>%
  mutate(window_closed=as.integer(window_closed))
elig_68<-results_tbl('cohort_drug_history_elig') %>% collect %>%
  inner_join(elig_window, by='person_id') %>%
  mutate(prediabetes_flag=as.integer(prediabetes_flag),
         cohort=case_when(cohort=='treated'~"1", TRUE~"0"),
         observed_68=as.integer(observed_68)) %>%
  prepare_model_data()
miss_formula<-update(lm_formula_max, observed_68 ~ . - cohort)
# drop covariates that are constant within an arm (glm cannot estimate them)
drop_constant_terms<-function(formula, data){
  rhs<-attr(terms(formula), 'term.labels')
  keep<-rhs[sapply(rhs, function(v) length(unique(stats::na.omit(data[[v]])))>1)]
  reformulate(keep, response=all.vars(formula)[1])
}
## missingness model fit only on patients whose outcome window had closed
## (patients indexed too recently could not have been observed: administrative
## censoring, not informative missingness). Predictions are made for ALL patients
## in the arm so that every matched observed patient receives a weight.
fit_ipcw_arm<-function(data_arm){
  fit_data<-data_arm %>% filter(window_closed==1L)
  f<-drop_constant_terms(miss_formula, fit_data)
  m<-glm(f, data=fit_data, family=binomial())
  # weights are only needed for patients with an observed outcome BMI
  # index quarters not represented among window-closed patients are mapped to the
  # latest represented quarter (format 'YYYY-QN' sorts correctly as text)
  seen_q<-sort(unique(as.character(fit_data$index_year_quarter)))
  data_arm %>%
    filter(observed_68==1L) %>%
    mutate(quarter_clamped=as.integer(!as.character(index_year_quarter) %in% seen_q),
           index_year_quarter=if_else(quarter_clamped==1L, max(seen_q), as.character(index_year_quarter))) %>%
    mutate(p_obs=as.numeric(predict(m, newdata=., type='response')),
           p_obs_marginal=mean(fit_data$observed_68))
}
ipcw_all<-bind_rows(
  fit_ipcw_arm(elig_68 %>% filter(cohort=="1")),
  fit_ipcw_arm(elig_68 %>% filter(cohort=="0"))
) %>%
  mutate(sw=p_obs_marginal/p_obs)
# truncate at the 1st/99th percentiles among observed patients (pooled across arms)
sw_bounds<-quantile(ipcw_all$sw[ipcw_all$observed_68==1L], c(0.01, 0.99), na.rm=TRUE)
ipcw_all<-ipcw_all %>%
  mutate(sw_trunc=pmin(pmax(sw, sw_bounds[[1]]), sw_bounds[[2]]))
ipcw_all %>%
  select(person_id, cohort, observed_68, p_obs, p_obs_marginal, sw, sw_trunc) %>%
  mutate(cohort=as.character(cohort)) %>%
  mutate(batch=row_number()%%100) %>%
  output_tbl('ipcw_weights_68', chunk.fields='batch')
# weighted outcome model on the primary matched cohort
cohort_68_ipcw<-cohort_68 %>% filter(weights!=0) %>%
  inner_join(ipcw_all %>% filter(observed_68==1L) %>% select(person_id, ipcw=sw_trunc), by='person_id') %>%
  mutate(bmi_ep68wk_w12wk=as.numeric(bmi_ep68wk_w12wk), baseline_bmi=as.numeric(baseline_bmi)) %>%
  mutate(bmi_diff=(bmi_ep68wk_w12wk-baseline_bmi)/baseline_bmi) %>%
  as.data.frame()
stopifnot(nrow(cohort_68_ipcw)==nrow(cohort_68 %>% filter(weights!=0)))   # every matched patient has a weight
lm_ipcw<-lm(formula=lm_formula_max, data=cohort_68_ipcw, weights=ipcw)
# g-computation averaged (unweighted) over the matched cohort; HC3 robust SEs
ipcw_cmp<-avg_comparisons(lm_ipcw, variables='cohort', vcov='HC3', conf_level=0.95)
ipcw_pred<-avg_predictions(lm_ipcw, variables='cohort', vcov='HC3', conf_level=0.95)
ipcw_row<-tibble(
  model=6L, term='cohort1',
  estimate=ipcw_cmp$estimate, std.error=ipcw_cmp$std.error, statistic=ipcw_cmp$statistic,
  p.value=ipcw_cmp$p.value, conf.low=ipcw_cmp$conf.low, conf.high=ipcw_cmp$conf.high,
  confidence_level=0.95, multiplicity_adjusted=0L,
  cohort='Inverse probability of censoring weighted for missing 68-week BMI (baseline covariates; robust SEs)',
  mean_cohort_0=ipcw_pred$estimate[ipcw_pred$cohort==0],
  CI_low_cohort_0=ipcw_pred$conf.low[ipcw_pred$cohort==0],
  CI_high_cohort_0=ipcw_pred$conf.high[ipcw_pred$cohort==0],
  mean_cohort_1=ipcw_pred$estimate[ipcw_pred$cohort==1],
  CI_low_cohort_1=ipcw_pred$conf.low[ipcw_pred$cohort==1],
  CI_high_cohort_1=ipcw_pred$conf.high[ipcw_pred$cohort==1]
)
summary_table_sens<-bind_rows(summary_table_sens, ipcw_row)

#sens_tmp<-results_tbl('summary_table_treatment_sens') %>% collect %>%
#  filter(as.integer(model)!=7L)
#stopifnot(nrow(sens_tmp)==6L)
#sens_tmp %>% output_tbl('summary_table_treatment_sens')

## additionally adjusted for provider specialty group at index (E2); 95% CI
#spec_tidy<-broom::tidy(lm_spec_add, conf.int=TRUE, conf.level=0.95) %>% filter(term=='cohort1')
#spec_row<-spec_tidy %>%
#  transmute(model=7L, term, estimate, std.error, statistic, p.value, conf.low, conf.high,
#            confidence_level=0.95, multiplicity_adjusted=0L,
#            cohort='Additionally adjusted for provider specialty group at index',
#            mean_cohort_0=get_marginal(lm_spec_add, cohort_level=0, coef='estimate'),
#            ci_low_cohort_0=get_marginal(lm_spec_add, cohort_level=0, coef='conf.low'),
#            ci_high_cohort_0=get_marginal(lm_spec_add, cohort_level=0, coef='conf.high'),
#            mean_cohort_1=get_marginal(lm_spec_add, cohort_level=1, coef='estimate'),
#            ci_low_cohort_1=get_marginal(lm_spec_add, cohort_level=1, coef='conf.low'),
#            ci_high_cohort_1=get_marginal(lm_spec_add, cohort_level=1, coef='conf.high'))
#summary_table_sens<-summary_table_sens %>% filter(model!=7L) %>% bind_rows(spec_row)


summary_table_sens %>% output_tbl('summary_table_treatment_sens')







