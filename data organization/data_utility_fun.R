# library(lubridate)
# library(data.table)
# library(cdcanthro) # install.packages( 'https://raw.github.com/CDC-DNPAO/CDCAnthro/master/cdcanthro_0.1.3.tar.gz', type='source', repos=NULL )
# library(purrr)
# library(ABCDscores) #remotes::install_github("nbdc-datahub/ABCDscores")

# source("configurations/path_config.R")

# this function is based on code from ABCDscores::compute_ab_g_stc__cohort_race__nih 
# combine base + long data to create race options. 
# doesn't create one sum variable
# ABCD function masks other selection in case one of them was other [priorities longitudinal on other baseline selection]
compute_stc__cohort_race = function(data){
  
  tmp_data <- purrr::map2_dfc(
    ABCDscores::vars_ab_g_stc__cohort_race__nih$baseline_choice,
    ABCDscores::vars_ab_g_stc__cohort_race__nih$longitudinal_choice,
    # combine baseline and longitudinal data
    function(x, y) {
      ABCDscores::combine_cols(
        data = data,
        col_1 = x,
        col_2 = y,
        keep_other = F
      )
    }
  ) |>
    mutate(
      participant_id = data[["participant_id"]],
      session_id = data[["session_id"]],
      .before = 1
    ) |>
    mutate(
      across(
        ABCDscores::vars_ab_g_stc__cohort_race__nih$baseline_choice,
        ~ as.numeric(as.character(.x))
      )
    ) |>
    mutate(
      # intermediate columns
      tmp_unknown = if_else(
        rowSums(
          across(matches("^ab_p_demo__race_001___[7|9]{3}$"))
        ) >= 1 |
          ab_p_demo__race_001___0 == 1,
        1,
        0
      ),
      race_multi = if_else(
        rowSums(
          across(matches("^ab_p_demo__race_001___(1[0-9]|2[0-4])$"))
        ) >= 2,
        1,
        0
      ),
      race_white = if_else(
        ab_p_demo__race_001___10 == 1,
        1,
        0
      ),
      race_black = if_else(
        ab_p_demo__race_001___11 == 1,
        1,
        0
      ),
      race_asian = if_else(
        ab_p_demo__race_001___18 == 1 |
          ab_p_demo__race_001___19 == 1 |
          ab_p_demo__race_001___20 == 1 |
          ab_p_demo__race_001___21 == 1 |
          ab_p_demo__race_001___22 == 1 |
          ab_p_demo__race_001___23 == 1 |
          ab_p_demo__race_001___24 == 1,
        1,
        0
      ),
      race_haw_pac = if_else(
        ab_p_demo__race_001___14 == 1 |
          ab_p_demo__race_001___15 == 1 |
          ab_p_demo__race_001___16 == 1 |
          ab_p_demo__race_001___17 == 1,
        1,
        0
      ),
      race_aian = if_else(
        ab_p_demo__race_001___12 == 1 |
          ab_p_demo__race_001___13 == 1,
        1,
        0
      ),
      race_other = if_else(
        ab_p_demo__race_001___25 == 1 | tmp_unknown == 1,
        1,
        0
      )
    )
  
  
  #ABCDscores::make_static doesnt work. takes only first value
  data_ss = tmp_data %>%
    group_by(participant_id) %>%
    summarise(
      across(starts_with("race"), ~ if_else(any(. == 1, na.rm = TRUE), 1, 0)),
      .groups = "drop"
    )
  
  return(data_ss)
  
}

# TODO: replace this function with ABCD function
# Function to combine baseline and longitudinal columns for each variable
# coalesce_2var <- function(data , var_long) {
#   var_bl <- sub("_l$", "", var_long)
#   new_var <- paste0(var_bl, "_br", sep = "")
#   
#   if(var_bl %in% colnames(data)){
#     data = data %>% mutate({{new_var}} := coalesce(get(var_bl), get(var_long))) %>% 
#       select(-all_of(c(var_bl, var_long)))
#   }else{
#     warning(paste0("No baseline for long variable: ", var_long))
#   }
#   
#   return(data)
# }


get_income_to_needs_ratio <- function(df) {

  ########### income to needs ratio
  # SES was estimated using the income-to-needs ratio (INR).
  # The INR was calculated by dividing reported household income by the federal poverty threshold for a given household size.
  # A lower INR ratio indicated higher SES.
  # Income was reported in bins and was adjusted to the median for each income bin.
  # We used the 2017 federal poverty level for the corresponding household sizes
  # The U.S. Census Bureau defines “deep poverty” as living in a household with a total cash income below 50 percent of its poverty threshold.

  df_ = df[,c("participant_id", "session_id", "visit_date_br", "household_income", "ab_p_demo__roster_br") ]
  df_$year = year(df_$visit_date_br)

  df_ <- df_ %>%
    mutate(median_income = case_when(
      household_income == 1 ~ median(seq(1, 4999, 1)),
      household_income == 2 ~ median(seq(5000, 11999, 1)),
      household_income == 3 ~ median(seq(12000, 15999, 1)),
      household_income == 4 ~ median(seq(16000, 24999, 1)),
      household_income == 5 ~ median(seq(25000, 34999, 1)),
      household_income == 6 ~ median(seq(35000, 49999, 1)),
      household_income == 7 ~ median(seq(50000, 74999, 1)),
      household_income == 8 ~ median(seq(75000, 99999, 1)),
      household_income == 9 ~ median(seq(100000, 199999, 1)),
      household_income == 10 ~ median(seq(200000, 299999, 1)),
      .default = NA
      # 200000 is higher than the threshold of a household of 20 people (maximum number of household members in ABCD study is 19) (41320 + 12*4180 = 91480)
      # assume the max of group 10 is 299999 so that median is 249999.5 (higher than 200k
    ))

  df_ <- df_ %>%
    # add poverty threshold according to the number of hh members (FPL)
    # https://aspe.hhs.gov/topics/poverty-economic-mobility/poverty-guidelines/prior-hhs-poverty-guidelines-federal-register-references/2017-poverty-guidelines till 21
    # https://aspe.hhs.gov/topics/poverty-economic-mobility/poverty-guidelines
     mutate(pov_threshold = case_when(
      year <= 2017 ~ 12060 + (ab_p_demo__roster_br -1)*4180,
      year == 2018 ~ 12140 + (ab_p_demo__roster_br -1)*4320,
      year == 2019 ~ 12490 + (ab_p_demo__roster_br -1)*4420,
      year == 2020 ~ 12760 + (ab_p_demo__roster_br -1)*4480,
      year == 2021 ~ 12880 + (ab_p_demo__roster_br -1)*4540,
      year == 2022 ~ 13590 + (ab_p_demo__roster_br -1)*4720,
      year == 2023 ~ 14580 + (ab_p_demo__roster_br -1)*5140,
      year == 2024 ~ 15060 + (ab_p_demo__roster_br -1)*5380,
      year >= 2025 ~ 15650 + (ab_p_demo__roster_br -1)*5500,
    .default = NA
    ))

  df_ <- df_ %>%
    mutate(
      income_to_needs_ratio_br = median_income/pov_threshold,
      fam_under_poverty_line_br = case_when(
        median_income < pov_threshold ~ 1,
        median_income >= pov_threshold ~ 0,
        .default = NA
        ))

  df = merge(df, df_[,c("participant_id", "session_id", "income_to_needs_ratio_br", "fam_under_poverty_line_br")])

  return(df)
}


get_BMI_percentiles <- function(df){

  setDT(df)
  # https://www.cdc.gov/growth-chart-training/hcp/computer-programs/sas.html?CDC_AAref_Val=https://www.cdc.gov/nccdphp/dnpao/growthcharts/resources/sas.htm
  df[, bmi_age_months := ph_y_anthr_age*12]

  # BMI
  df[, weight_kg := ph_y_anthr__weight_mean / 2.20462]
  df[, height_cm := ph_y_anthr__height_mean * 2.54]
  df[, bmi := weight_kg / (height_cm /100)^2]


  df_bmi = cdcanthro(df, age = bmi_age_months, wt = weight_kg, ht = height_cm, bmi = bmi, all = F)
  df = merge(df, df_bmi[, c("participant_id", "session_id", "bmip", "bmiz", "bmip95", "mod_bmiz")], all.x = T)
  df[, c("bmi_age_months", "seq_") := NULL]
  
  #TODO: remove outliers based on bmi/mod_bmiz


  df[,bmi_overweight := (bmip >= 85) * 1  ] # TODO check with researcher whether obesity should be part of overweight or not
  df[,bmi_obesity := (bmip >= 95) * 1  ]
  df[,bmi_sever_obesity := (bmip95 >= 120) * 1  ]

  return(setDF(df))
}


# get_geneder_minority <- function(df){
#   
#   df = df %>%
#     mutate(GM_y_br = case_when(
#       kbi_gender == 1 & sex == "M" ~ 0, 
#       kbi_gender == 2 & sex == "F" ~ 0,
#       !is.na(kbi_gender) & !is.na(sex) ~ 1,
#       .default = NA))
#            
#   df$kbi_gender = NULL
#   return(df)
# }


# create_ever_var <- function(data, search_term, new_col_name, NA0is0 = T) { # NA0is0 = F for like suicide
#   matching_cols <- grepl(search_term, colnames(data))
#   
#   data_df <- data %>%
#     mutate(!!new_col_name := as.integer(apply(data[, matching_cols], 1, \(x) any(x == 1))))
#   
#   if(NA0is0) {
#     data_df <- data_df %>%
#       mutate(!!new_col_name := ifelse(is.na(get(new_col_name)) & apply(data[, matching_cols], 1, \(x) any(x == 0)), 0, get(new_col_name)))
#   }
#   
#   return(data_df)
# }




# get_ACE_score <- function(df) {
#   # ACEs in ABCD - Nagata et al. 2022
#   
#   # A yes response to any of the following nine ACEs at any timepoint was counted as one-point.
#   
#   ## 1. Physical abuse: ksads_ptsd_raw_762_p, ksads_ptsd_raw_763_p
#   ## 2. Sexual abuse: ksads_ptsd_raw_767_p, ksads_ptsd_raw_768_p
#   ## 3. Mother treated violently: ksads_ptsd_raw_766_p, fam_enviro6_p, fam_enviro3_p, fes_youth_q6, fes_youth_q3
#   ## 4. Substance abuse in the household: famhx_4_p - one-point given if blood relative was mother or father
#   ### --> famhx_ss_momdad_alc_p is not similar to the questions in the paper where consequences of AB
#   ## 5. Household mental illness: famhx_ss_momdad_scd_p, famhx_ss_momdad_dprs_p
#   ## 6. Divorce/separation: separated_or_divorced
#   ## 7. Criminal household member: fam_history_9_yes_no
#   ## 8. Emotional neglect: crpbi_parent4_y - one-point if not like him/her for primary caregiver
#   ## 9. Physical neglect: parent_monitor_q1_y, parent_monitor_q3_y - one-point if never/almost never
#   
#   df <- df %>%
#     
#     mutate(
#       # one-point given if blood relative was mother or father: ACE_sub_abuse_hh, ACE_MH_hh (fam_history_13_yes_no, fam_history_6_yes_no)
#       ## famhx_4_p is 1 and famhx4a_p___0 or famhx_4d_p___0 (No problem 0=No (No of no problem is Yes), 1=Yes) is 1 then 1
#       ACE_sub_abuse_hh = case_when((famhx_4_p == 1 & (famhx4a_p___0 == 0 | famhx_4d_p___0 == 0)) ~ 1,
#                                    (famhx4a_p___0 == 1 &  famhx_4d_p___0 == 1) ~ 0,
#                                    TRUE ~ NA_real_),
#       # one-point if not like him/her for primary caregiver: crpbi_parent4_y == 1 is 1, crpbi_parent4_y > 1 is 0
#       crpbi_parent4_y = case_when(crpbi_parent4_y > 1 ~ 0, TRUE ~ as.numeric(crpbi_parent4_y)),
#       # one-point if never/almost never # parent_monitor_q1_y, parent_monitor_q3_y
#       ##1 = Never; 2 = Almost Never; 3 = Sometimes; 4 = Often; 5 = Always or Almost Always
#       across(c(parent_monitor_q1_y, parent_monitor_q3_y), ~ case_when(.x <= 2 ~ 1, .x > 2 ~ 0, TRUE ~ NA_real_))
#     )
#   
#   df <- create_ever_var(data = df, search_term = "76[23]", new_col_name = "ACE_physical_abuse")
#   df <- create_ever_var(data = df, search_term = "76[78]", new_col_name = "ACE_sex_abuse")
#   df <- create_ever_var(data = df, search_term = "766|enviro[36]|youth_q[36]", new_col_name = "ACE_mom_violent")
#   df <- create_ever_var(data = df, search_term = "famhx_ss_momdad_scd_p|famhx_ss_momdad_dprs_p", new_col_name = "ACE_MH_hh")
#   df <- create_ever_var(data = df, search_term = "monitor_q[13]", new_col_name = "ACE_physical_neglect")
#   
#   
#   # rename items for convenience
#   df <- df %>% 
#     rename(
#       ACE_sub_abuse_hh = "famhx_4_p",
#       ACE_divorce_sep = "separated_or_divorced",
#       ACE_crim_hh = "fam_history_9_yes_no",
#       ACE_emot_neglect = "crpbi_parent4_y"
#     )
#   
#   # Calculate number of ACEs 
#   ## Might want to recode into 0, 1, 2, 3, >= 4 later
#   df <- df %>% 
#     mutate(ACE_sum = rowSums(data.frame(df %>% select(matches("^ACE_"))), na.rm = T))
#   
#   return(df)
#   
# }


# create_diagnosis_var = function(data, matching_cols, NA0is0 ){
#   apply(data[, matching_cols], 1,
#         \(x){
#           res = any(x == 1)*1
#           if(NA0is0 & is.na(res) & any(!is.na(x)) ){
#             res = 0
#           }
#           return(res)
#         }
#   )
# }
