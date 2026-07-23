source('./site/run.R')

get_concepts_and_descendants<-function(codes){
  vocabulary_tbl("concept") %>% 
    filter(concept_code %in% codes) %>%
    distinct(concept_id) %>%
    inner_join(vocabulary_tbl('concept_ancestor'), by=c('concept_id'='ancestor_concept_id')) %>%
    distinct(descendant_concept_id) %>%
    rename(concept_id=descendant_concept_id) %>%
    inner_join(vocabulary_tbl('concept') %>% 
                 select(concept_id, concept_name, concept_code, vocabulary_id), 
               by='concept_id') %>%
    compute_new()
}

get_icd<-function(snomed_codes){
  icd_codes<-snomed_codes %>%
    select(concept_id) %>%
    inner_join(vocabulary_tbl('concept_relationship') %>% filter(relationship_id=='Mapped from'), by=c('concept_id'='concept_id_1')) %>%
    distinct(concept_id_2) %>% rename(concept_id=concept_id_2) %>%
    inner_join(vocabulary_tbl('concept'), by=c('concept_id')) %>%
    filter(vocabulary_id=='ICD10CM') %>%
    distinct(concept_id, concept_name, concept_code, vocabulary_id) %>%
    compute_new()
  
  snomed_codes %>% dplyr::union(icd_codes) %>% compute_new()
}


## drug codes
phentermine_codes<-as.character(c(1112981, 373349, 373351, 1302825, 
                                  1295002, 1157568, 1157569, 1302823, 1302824))
phentermine<-get_concepts_and_descendants(phentermine_codes)


dulaglutide_codes<-as.character(c(1551293, 1649584))
dulaglutide<-get_concepts_and_descendants(dulaglutide_codes)
dulaglutide %>% collect %>% write.csv("./specs/dulaglutide.csv", row.names=FALSE)


orlistat_codes<-as.character(c(373151, 1159582, 1159583))
orlistat<-get_concepts_and_descendants(orlistat_codes)

bupropion_codes<-as.character(c(378354, 378233, 1551466, 1151365, 
                               1151366, 1151464, 1151465,   2611259, 
                               2611257, 2611258, 2660229, 2660303)) #includes naltrexone+bupropion
bupropion<-get_concepts_and_descendants(bupropion_codes)

topiramate_codes<-as.character(c(1436238, 374165, 2586426, 374166, 1302825, 
                                 2586425, 1162749, 1162750, 1302823, 1302824))
topiramate<-get_concepts_and_descendants(topiramate_codes)


tirzepatide_codes<-as.character(c('2601730'))
tirzepatide<-get_concepts_and_descendants(tirzepatide_codes)

setmelanotide_codes<-as.character(c(2469344, 2469345))
setmelanotide<-get_concepts_and_descendants(setmelanotide_codes)

vyvanse_codes<-as.character(c(1871454, 2661071, 2663335, 2660535, 1164687, 1164688))
vyvanse<-get_concepts_and_descendants(vyvanse_codes)

drug_codes<-phentermine %>% mutate(drug_type='phentermine') %>%
  dplyr::union(orlistat %>% mutate(drug_type='orlistat')) %>%
  dplyr::union(bupropion %>% mutate(drug_type='bupropion')) %>%
  dplyr::union(topiramate %>% mutate(drug_type='topiramate')) %>%
  dplyr::union(setmelanotide %>% mutate(drug_type='setmelanotide')) %>%
  dplyr::union(vyvanse %>% mutate(drug_type='vyvanse')) %>% 
  collect %>%
  write.csv('./specs/obesity_drug_codes.csv', row.names=FALSE)

tirzepatide_codes<-as.character(c(2601730, 2601731, 2732436, 2644395, 27334622))
tirzepatide<-get_concepts_and_descendants(tirzepatide_codes)
tirzepatide %>% collect %>% write.csv("./specs/tirzepatide.csv", row.names=FALSE)

lixisenatide_codes<-as.character(c(1858993, 1440053, 1858992))
lixisenatide<-get_concepts_and_descendants(lixisenatide_codes)
lixisenatide %>% collect %>% write.csv("./specs/lixisenatide.csv", row.names=FALSE)



## condition codes
hypothalamic_causes_codes<-as.character(c(89392001, 5619004, 785722006, 717269008))
hypothalamic_causes<-get_concepts_and_descendants(hypothalamic_causes_codes) %>% get_icd()
hypothalamic_causes %>% collect %>% write.csv('./specs/dx_hypothalamic_causes.csv', row.names=FALSE)

hypothalamic_w_icd<-hypothalamic_causes %>% get_icd() # no new ones

uncontrolled_thyroid_disease_codes<-as.character(c(353295004, 21983002, 66944004))
uncontrolled_thyroid_disease<-get_concepts_and_descendants(uncontrolled_thyroid_disease_codes) %>% get_icd()
uncontrolled_thyroid_disease %>% collect %>% write.csv('./specs/dx_uncontrolled_thyroid_disease.csv', row.names=FALSE)

pancreatitis_codes<-as.character(c(197456007 , 235494005))
pancreatitis<-get_concepts_and_descendants(pancreatitis_codes) %>% get_icd()
pancreatitis %>% collect %>% write.csv('./specs/dx_pancreatitis.csv', row.names=FALSE)

pancreatitis_w_icd<-pancreatitis %>% get_icd() # no new ones


mtc_men2_codes<-as.character(c(255032005 , 721188000, 61530001))
mtc_men2<-get_concepts_and_descendants(mtc_men2_codes) %>% get_icd()
mtc_men2 %>% collect %>% write.csv('./specs/dx_mtc_men2.csv', row.names=FALSE)

nafld_codes<-as.character(c(1231824009))
nafld<-get_concepts_and_descendants(nafld_codes) %>% get_icd()
nafld %>% collect %>% write.csv('./specs/dx_nafld.csv', row.names=FALSE)


dyslipidemia_codes<-as.character(c(370992007 ))
dyslipidemia<-get_concepts_and_descendants(dyslipidemia_codes) %>% get_icd()
dyslipidemia %>% collect %>% write.csv('./specs/dx_dyslipidemia.csv', row.names=FALSE)


syndromic_obesity_codes<-as.character(c(89392001, 5619004, 63702009, 56604005, 58976002, 45582004, 700150001, 
                                        401315004))
syndromic_obesity<-get_concepts_and_descendants(syndromic_obesity_codes) %>% get_icd()
additional_syndromic_obesity_icd<-vocabulary_tbl('concept') %>% filter(vocabulary_id=="ICD10CM") %>%
  filter(
    regexp_like(concept_code, "^Q87.89")|
      regexp_like(concept_code, "^Q92")|
      regexp_like(concept_code, "^Q93")|
      regexp_like(concept_code, "^Q94")|
      regexp_like(concept_code, "^Q95")|
      regexp_like(concept_code, "^Q96")|
      regexp_like(concept_code, "^Q97")|
      regexp_like(concept_code, "^Q98")|
      regexp_like(concept_code, "^Q99")|
      regexp_like(concept_code, "^E88.89")|
      regexp_like(concept_code, "^Q90")
    ) %>%
  select(concept_id, concept_name, concept_code, vocabulary_id)

syndromic_obesity_final<-syndromic_obesity %>%
  dplyr::union(additional_syndromic_obesity_icd) %>%
  collect %>%
  write.csv('./specs/dx_syndromic_obesity.csv', row.names=FALSE)
  
  


pos_codes<-as.character(c(
  237055002))
pos<-get_concepts_and_descendants(pos_codes) %>% get_icd()
pos %>% collect %>% write.csv('./specs/dx_pos2.csv', row.names=FALSE)

prediabetes_codes<-as.character(c(714628002))
prediabetes<-get_concepts_and_descendants(prediabetes_codes) %>% get_icd()
prediabetes %>% collect %>% write.csv('./specs/dx_prediabetes.csv', row.names=FALSE)

eating_disorders<-read.csv('./specs/cluster_master_outcomes.csv') %>% 
  filter(cluster %in% c("avoidant and restrictive food intake", "feeding and eating disorders")) %>%
  write.csv('./specs/dx_eating_disorder.csv', row.names=FALSE)

read.csv('./specs/cluster_master_outcomes.csv') %>% 
  filter(cluster %in% c("hypothyroidism")) %>%
  write.csv('./specs/dx_hypothyroidism.csv', row.names=FALSE)

read.csv('./specs/cluster_master_outcomes.csv') %>% 
  filter(cluster %in% c("thyroid disorders")) %>%
  anti_join(read.csv('./specs/dx_uncontrolled_thyroid_disease.csv'), by='concept_id') %>% 
  write.csv('./specs/dx_other_thyroid_disorders.csv', row.names=FALSE)


read.csv('./specs/cluster_master_outcomes.csv') %>% 
  filter(cluster %in% c("other specified and unspecified endocrine disorders")) %>%
  write.csv('./specs/dx_other_endocrine_disorders.csv', row.names=FALSE)

read.csv('./specs/cluster_master_outcomes.csv') %>% 
  filter(cluster %in% c("other specified and unspecified skin disorders", "other specified inflammatory condition of skin")) %>%
  write.csv('./specs/dx_skin_conditions.csv', row.names=FALSE)

read.csv('./specs/cluster_master_outcomes.csv') %>% 
  filter(cluster %in% c("nutritional deficiencies")) %>%
  write.csv('./specs/dx_nutritional_deficiencies.csv', row.names=FALSE)

read.csv('./specs/cluster_master_outcomes.csv') %>% 
  filter(cluster %in% c("disorders of lipid metabolism")) %>%
  anti_join(read.csv('./specs/dx_dyslipidemia.csv'), by='concept_id') %>% 
  write.csv('./specs/dx_lipid_metabolism_disorders.csv', row.names=FALSE)

read.csv('./specs/cluster_master_outcomes.csv') %>% 
  filter(cluster %in% c("other specified and unspecified nutritional and metabolic disorders")) %>%
  write.csv('./specs/dx_other_nutritional_metabolic_disorders.csv', row.names=FALSE)

read.csv('./specs/cluster_master_outcomes.csv') %>% 
  filter(cluster %in% c("abnormal liver enzymes")) %>%
  write.csv('./specs/dx_abnormal_liver_enzymes.csv', row.names=FALSE)

read.csv('./specs/cluster_master_outcomes.csv') %>% 
  filter(cluster %in% c("other specified and unspecified liver disease")) %>%
  write.csv('./specs/dx_other_liver_disease.csv', row.names=FALSE)

read.csv('./specs/cluster_master_outcomes.csv') %>% 
  filter(cluster %in% c("menstrual disorders")) %>%
  write.csv('./specs/dx_menstrual_disorders.csv', row.names=FALSE)

read.csv('./specs/cluster_master_outcomes.csv') %>% 
  filter(cluster %in% c("sleep-wake disorders")) %>%
  write.csv('./specs/dx_sleep_wake_disorders.csv', row.names=FALSE)

read.csv('./specs/cluster_master_outcomes.csv') %>% 
  filter(cluster %in% c("cardiorespiratory signs and symptoms")) %>%
  write.csv('./specs/dx_cardiorespiratory_symptoms.csv', row.names=FALSE)

read.csv('./specs/cluster_master_outcomes.csv') %>% 
  filter(cluster %in% c("fatigue and malaise")) %>%
  write.csv('./specs/dx_fatigue.csv', row.names=FALSE)

read.csv('./specs/cluster_master_outcomes.csv') %>% 
  filter(cluster_category %in% c("Gastrointestinal")) %>%
  write.csv('./specs/dx_gastrointestinal.csv', row.names=FALSE)

read.csv('./specs/cluster_master_outcomes.csv') %>% 
  filter(cluster %in% c("disorders of teeth and gingiva")) %>%
  write.csv('./specs/dx_teeth_disorders.csv', row.names=FALSE)

read.csv('./specs/cluster_master_outcomes.csv') %>% filter(cluster_category=='Mental health') %>%
  write.csv('./specs/dx_mental_health.csv', row.names=FALSE)

read.csv('./specs/cluster_master_outcomes.csv') %>% filter(cluster_category=='Neurodevelopment') %>%
  write.csv('./specs/dx_neurodevelopmental_disorders.csv', row.names=FALSE)





# ear wax for RECOVER study:

ear_wax_codes<-as.character(c(271739002))
ear_wax<-get_concepts_and_descendants(ear_wax_codes) %>% get_icd()
ear_wax %>% collect %>% write.csv('/Users/lormanv/Documents/dx_ear_wax.csv', row.names=FALSE)
#check:
#ear_wax_cluster<-read.csv('/Users/lormanv/Documents/GitHub/hazard_hosp_severity/specs/cluster_master.csv')  %>%
#  filter(grepl('ear_wax|cerumen', concept_name, ignore.case=TRUE))

# chalazion for RECOVER study
chalazion_codes<-as.character(c(1482004))
chalazion<-get_concepts_and_descendants(chalazion_codes) %>% get_icd()
chalazion %>% collect %>% write.csv('/Users/lormanv/Documents/dx_chalazion.csv', row.names=FALSE)
#chalazion_cluster<-read.csv('/Users/lormanv/Documents/GitHub/hazard_hosp_severity/specs/cluster_master.csv')  %>%
# filter(grepl('chalazion|meibomian', concept_name, ignore.case=TRUE))
#chalazion_cluster %>% anti_join(chalazion %>% collect, by='concept_id')

# ankle sprain for RECOVER study
ankle_sprain_codes<-as.character(c(44465007))
ankle_sprain<-get_concepts_and_descendants(ankle_sprain_codes) %>% get_icd()
ankle_sprain %>% collect %>% write.csv('/Users/lormanv/Documents/dx_ankle_sprain.csv', row.names=FALSE)
ankle_sprain_cluster<-read.csv('/Users/lormanv/Documents/GitHub/hazard_hosp_severity/specs/cluster_master.csv')  %>%
 filter(grepl('ankle', concept_name, ignore.case=TRUE) & grepl('sprain', concept_name, ignore.case=TRUE))
ankle_sprain_cluster %>% anti_join(ankle_sprain %>% collect, by='concept_id') %>% 
  select(concept_id, concept_name, concept_code, vocabulary_id) %>%
  dplyr::union(
    ankle_sprain %>% collect
  ) %>% 
  write.csv('/Users/lormanv/Documents/dx_ankle_sprain.csv', row.names=FALSE)


# acne for RECOVER study
acne_codes<-as.character(c(11381005))
acne<-get_concepts_and_descendants(acne_codes) %>% get_icd()
acne %>% collect %>% write.csv('/Users/lormanv/Documents/dx_acne.csv', row.names=FALSE)
#acne_cluster<-read.csv('/Users/lormanv/Documents/GitHub/hazard_hosp_severity/specs/cluster_master.csv')  %>%
  filter(grepl('acne', concept_name, ignore.case=TRUE) & grepl('sprain', concept_name, ignore.case=TRUE))
#acne_cluster %>% anti_join(acne %>% collect, by='concept_id') %>% 
#  select(concept_id, concept_name, concept_code, vocabulary_id) %>%
#  dplyr::union(
#    acne %>% collect
#  ) %>% 
#  write.csv('/Users/lormanv/Documents/dx_acne.csv', row.names=FALSE)

  # myopia for RECOVER study
  myopia_codes<-as.character(c(57190000))
  myopia<-get_concepts_and_descendants(myopia_codes) %>% get_icd()
  myopia %>% collect %>% write.csv('/Users/lormanv/Documents/dx_myopia.csv', row.names=FALSE)
  myopia_cluster<-read.csv('/Users/lormanv/Documents/GitHub/hazard_hosp_severity/specs/cluster_master.csv')  %>%
  filter(grepl('myopia', concept_name, ignore.case=TRUE))
  myopia_cluster %>% anti_join(myopia %>% collect, by='concept_id') %>% 
   select(concept_id, concept_name, concept_code, vocabulary_id) %>%
    dplyr::union(
      myopia %>% collect
    ) %>% 
    write.csv('/Users/lormanv/Documents/dx_myopia.csv', row.names=FALSE)
  
  
antihypertensives<-read.csv('/Users/lormanv/Documents/GitHub/rapid_research_glp1/specs/rx_ace_inhibitor_no_iv.csv') %>%
  dplyr::union(read.csv('/Users/lormanv/Documents/GitHub/rapid_research_glp1/specs/rx_bb_no_iv.csv')) %>% 
  dplyr::union(read.csv('/Users/lormanv/Documents/GitHub/rapid_research_glp1/specs/rx_arb_no_iv_V2.csv')) %>% 
  dplyr::union(read.csv('/Users/lormanv/Documents/GitHub/rapid_research_glp1/specs/rx_ccb_no_iv_V2.csv')) %>%
  write.csv('../specs/rx_antihypertensives_combined.csv', row.names=FALSE)


other_glucose_lowering_codes<-read.csv('/Users/lormanv/Documents/GitHub/rapid_research_glp1/specs/dicaya_codes.csv') %>%
  filter(med_class %in% c("DPP-4 inhibitors", " SGLT2 inhibitors", "Sulfonylureas", " Thiazolidinediones")) %>%
  distinct(code) %>% pull(code) %>% as.character()
other_glucose_lowering<-get_concepts_and_descendants(other_glucose_lowering_codes)
other_glucose_lowering %>% collect %>% write.csv('/Users/lormanv/Documents/GitHub/rapid_research_glp1/specs/rx_other_glucose_lowering.csv')
#dx_hypertension<-read.csv('./specs/dx_hypertension.csv') 
#
#cluster_hypertension<-read.csv('./specs/cluster_master_outcomes.csv') %>% 
#  filter(cluster %in% c("hypertension")) #%>%
  #write.csv('./specs/dx_sleep_wake_disorders.csv', row.names=FALSE)


glucose_lowering_ingredients<-read.csv('/Users/lormanv/Documents/GitHub/rapid_research_glp1/specs/glucose_lowering_ingredients.csv')$ingredient
ingredients_regex <- paste(glucose_lowering_ingredients, collapse = "|")
drug_vocab<-cdm_tbl('concept') %>% filter(vocabulary_id=='RxNorm', concept_class_id=='Clinical Dose Group' | concept_class_id=='Clinical Drug Form')
drug_vocab_glucose_lowering<-drug_vocab %>%
  filter(regexp_like(concept_name, ingredients_regex)) %>%
  distinct(concept_code) %>% pull(concept_code) %>%
  get_concepts_and_descendants()
drug_vocab_glucose_lowering %>% write.csv('./specs/rx_glucose_lowering.csv', row.names=FALSE)


