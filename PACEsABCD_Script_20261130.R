##### Creating PACEs-ABCD Score in ABCD Release 5.1
################
#Unconditional Love
ce_y_crpbi <- read.csv("abcd-data-release-5.1/core/culture-environment/ce_y_crpbi.csv", 
                       stringsAsFactors = TRUE, na.strings = "NA")
crpbi_parent_yr_B <- ce_y_crpbi %>%
  dplyr::select(src_subject_id, eventname, crpbi_parent1_y:crpbi_parent5_y, crpbi_studycaregiver_id, crpbi_y_ss_parent:crpbi_y_ss_parent_nt) %>%
  mutate(acceptance_raw=crpbi_y_ss_parent) %>%
  filter(eventname=='baseline_year_1_arm_1')%>%
  mutate(acceptance_scaled=(acceptance_raw-1)/2) 

#Best Friend
mh_p_ksads_bg <- read.csv("abcd-data-release-5.1/core/mental-health/mh_p_ksads_bg.csv", 
                          stringsAsFactors = TRUE, na.strings = "NA")
ksads_bff_pr <- mh_p_ksads_bg %>%
  dplyr::select(src_subject_id, eventname, kbi_p_c_best_friend) %>%
  mutate(bff_scaled=if_else(kbi_p_c_best_friend==1, 1, (if_else(kbi_p_c_best_friend==2, 0, NA)))) %>% #Binary coding the Best Friend item, 1=1, 2=0, 3=NA
  filter(eventname=='baseline_year_1_arm_1')

#Sports
ph_p_saiq <- read.csv("abcd-data-release-5.1/core/physical-health/ph_p_saiq.csv",
                      stringsAsFactors = TRUE, na.strings = "NA")
saiq_sports_pr <- ph_p_saiq %>%
  dplyr::select(src_subject_id, eventname, sai_p_activities___0:sai_p_activities___22, sai_p_dance_p12, sai_p_base_p12, sai_p_basket_p12, sai_p_climb_p12, sai_p_fhock_p12, sai_p_fball_p12, 
                sai_p_gym_p12, sai_p_ihock_p12, sai_p_polo_p12, sai_p_iskate_p12, sai_p_m_arts_p12, sai_p_lax_p12, sai_p_rugby_p12, sai_p_skate_p12___1, sai_p_sboard_p12___1,
                sai_p_soc_p12, sai_p_surf_p12, sai_p_wpolo_p12, sai_p_tennis_p12, sai_p_run_p12, sai_p_mma_p12, sai_p_vball_p12, sai_p_yoga_p12) %>%
  dplyr::mutate(num_sports_p12=rowSums(across(sai_p_dance_p12:sai_p_yoga_p12), na.rm = TRUE)) %>%
  mutate(sports_binary_p12_scaled=if_else(num_sports_p12==0, 0, if_else(num_sports_p12>=1, 1, NA))) %>%
  filter(eventname=='baseline_year_1_arm_1')

#Hobby
saiq_hobby_pr <- ph_p_saiq %>%
  dplyr::select(src_subject_id, eventname, sai_p_music_p12, sai_p_art_p12, sai_p_drama_p12,
                sai_p_crafts_p12, sai_p_chess_p12, sai_p_collect_p12) %>%
  dplyr::mutate(num_hobby_p12=rowSums(across(sai_p_music_p12:sai_p_collect_p12), na.rm = TRUE)) %>%
  mutate(hobby_binary_p12_scaled=if_else(num_hobby_p12==0, 0,
                                         if_else(num_hobby_p12>=1, 1, NA))) %>%
  filter(eventname=='baseline_year_1_arm_1')

## Safe Neighborhood
ce_p_nsc <- read.csv("abcd-data-release-5.1/core/culture-environment/ce_p_nsc.csv",
                     stringsAsFactors = TRUE, na.strings = "NA")
nsc_safety_pr <- ce_p_nsc %>%
  dplyr::select(src_subject_id, eventname, neighborhood3r_p) %>%
  mutate(safety_raw=neighborhood3r_p) %>%
  mutate(safety_scaled=(safety_raw-1)/4) %>%
  filter(eventname=='baseline_year_1_arm_1')

#Education
ce_y_srpf <- read.csv("/Users/jennywatrous/Library/CloudStorage/OneDrive-OklahomaAandMSystem/Documents - STW_PACE_ABCD//ABCD_data/abcd-data-release-5.1/core/culture-environment/ce_y_srpf.csv",
                      stringsAsFactors = TRUE, na.strings = "NA")
srpf_education_yr <- ce_y_srpf %>%
  dplyr::select(src_subject_id, eventname, school_2_y:school_7_y, srpf_y_ss_ses:srpf_y_ss_ses_nt) %>%
  mutate(education_raw=srpf_y_ss_ses) %>%
  mutate(education_mean=education_raw/(srpf_y_ss_ses_nt-srpf_y_ss_ses_nm)) %>%
  mutate(education_scaled=(education_mean-1)/4) %>%
  filter(eventname=='baseline_year_1_arm_1')

## Rules & Expectations
ce_y_pm <- read.csv("abcd-data-release-5.1/core/culture-environment/ce_y_pm.csv",
                    stringsAsFactors = TRUE, na.strings = "NA")
pmq_rules_yr <- ce_y_pm %>%
  dplyr::select(src_subject_id, eventname, parent_monitor_q1_y:parent_monitor_q5_y, pmq_y_ss_mean:pmq_y_ss_mean_nt) %>%
  filter(eventname=='baseline_year_1_arm_1') %>%
  mutate(rules_scaled=(pmq_y_ss_mean-1)/4) 

#Combining Data
pace1_2 <- full_join(crpbi_parent_yr_B, ksads_bff_pr, by=c('src_subject_id', 'eventname'))
pace4_6 <- full_join(saiq_sports_pr, saiq_hobby_pr, by=c('src_subject_id', 'eventname'))
pace7_9 <- full_join(nsc_safety_pr, srpf_education_yr, by=c('src_subject_id', 'eventname'))
pace1_6 <- full_join(pace1_2, pace4_6, by=c('src_subject_id', 'eventname'))
pace7_10 <- full_join(pace7_9, pmq_rules_yr, by=c('src_subject_id', 'eventname')) 
PACEs.df <- full_join(pace1_6, pace7_10, by=c('src_subject_id', 'eventname'))

PACEs_final.df <- PACEs.df %>% 
  dplyr::mutate(PACE_score=rowSums(across(ends_with("_scaled")))) 

describe(PACEs_final.df$PACE_score)

rm("ce_p_nsc", "ce_y_crpbi", "ce_y_pm", "ce_y_srpf", "mh_p_ksads_bg", "nsc_safety_pr", "ph_p_saiq", "pmq_rules_yr", "pace1_2", 
   "pace4_6", "pace1_6",  "pace7_9", "pace7_10", "crpbi_parent_yr_B", "ksads_bff_pr", "nsc_safety_pr", "pmq_rules_yr", "saiq_hobby_pr", 
   "saiq_sports_pr", "srpf_education_yr", "PACEs.df")

