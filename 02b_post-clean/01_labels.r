library(tidyverse)

####################################################################
# CREATE LABELED DATAFRAME FROM NUMERIC DATA
# Takes df_num from 02_variable_prep.r and converts to labeled factors
####################################################################

# Define label mappings for each variable type
ce_labels <- c("0" = "Never", "1" = "Rarely", "2" = "Sometimes", "3" = "Often")
likert4_labels <- c("1" = "Totally disagree", "2" = "Disagree", "3" = "Agree", "4" = "Totally agree")
mini_labels <- c("0" = "No kids", "1" = "Few", "2" = "Enough", "3" = "Excess")
yesno_labels <- c("0" = "No", "1" = "Yes")

# Define variable groups
ce_vars <- c('ce1_reduce', 'ce2_2hand', 'ce3_repair', 'ce4_share', 'ce5_donate', 'ce6_recycle')
prod_char_vars <- c("prod1_price", "prod2_eol1", "prod3_repair", "prod4_durable", "prod5_mantain", "prod6_materials", "prod7_package", "prod8_eol2")
att_vars <- c("att1_need", "att2_2hand", "att3_value_neg", "att4_care", "att5_donate")
norm_vars <- c("norm1_enviro", "norm2_waste", "norm3_climate", "norm4_lifestyle", "norm5_minimalist_neg")
mini_vars <- c("minimalistic_clothes", "minimalistic_furnitures", "minimalistic_tools", "minimalistic_electronics", "minimalistic_sports", "minimalistic_kid_clothes", "minimalistic_kid_toy")

yes_no_var <- c(
"ce_know_test1" ,            "ce_know_test2"     ,        "ce_know_test3"      ,      
"ce_know_test4"  ,           "ce_know_test5"      ,       "ce_know_test6"       ,     
"s2hand_clothes"  ,          "s2hand_furnitures"   ,      "s2hand_electronics"   ,    
"s2hand_kids"      ,         "s2hand_sports"        ,     "s2hand_none"           ,   
"motiv_2hand_cheap" ,        "motiv_2hand_easy"      ,    "motiv_2hand_enviro"     ,  
"motiv_2hand_social" ,       "motiv_2hand_peer"       ,   "motiv_2hand_none"        , 
"barrier_2hand_expensive",   "barrier_2hand_effort"    ,  "barrier_2hand_available"  ,
"barrier_2hand_peer"      ,  "barrier_2hand_secure" ,     "barrier_2hand_trust"      ,
"barrier_2hand_none"       , "repair_items_clothes"  ,    "repair_items_furnitures"  ,
"repair_items_electronics"  ,"repair_items_kids"      ,   "repair_items_sports"      ,
"repair_items_none"       ,  "motiv_repair_convinient" ,  "motiv_repair_easy"        ,
"motiv_repair_enviro"      , "motiv_repair_social"    ,   "motiv_repair_peer"        ,
"motiv_repair_none"         ,"barrier_repair_expensive" , "barrier_repair_effort"    ,
"barrier_repair_available" , "barrier_repair_peer"  ,     "barrier_repair_secure"    ,
"barrier_repair_trust"     , "barrier_repair_none"   ,    "recycle_clothes"          ,
"recycle_furnitures"       , "recycle_electronics"    ,   "recycle_kids"             ,
"recycle_sports"           , "recycle_none"       ,       "motiv_recycle_cheap"      ,
"motiv_recycle_easy"       , "motiv_recycle_enviro",      "motiv_recycle_social"     ,
"motiv_recycle_peer"       , "motiv_recycle_none"   ,     "barrier_recycle_expensive",
"barrier_recycle_effort"   , "barrier_recycle_time"  ,    "barrier_recycle_available",
"barrier_recycle_trust"    , "barrier_recycle_none"   ,   "policy_2hand_shops"       ,
"policy_repair_shops"      , "policy_DIY"       ,         "policy_recycle-centers"   ,
"policy_apps"              , "policy_upcycling"  ,        "policy_books"             ,
"policy_flee_markets"      , "pol_inctiv_price"   ,       "pol_inctiv_chash"         ,
"pol_inctiv_discout"       , "pol_inctiv_waste_fee",      "pol_inctiv_sharing"       ,
"pol_inctiv_tax"           , "pol_action_training"  ,     "pol_action_invest"        ,
"pol_action_labels"        , "pol_action_DIY"       ,     "pol_action_finance-hh" )


# Create labeled dataframe from df_num
df <- df_num %>%
  # Circular Economy variables (0-3 scale)
  mutate(across(
    all_of(ce_vars),
    ~ factor(as.character(.), levels = names(ce_labels), labels = ce_labels)
  )) %>%
  
  # Product characteristics (0-3 scale)
  mutate(across(
    all_of(prod_char_vars),
    ~ factor(as.character(.), levels = names(ce_labels), labels = ce_labels)
  )) %>%
  
  # Attitudes and Norms (1-4 scale)
  mutate(across(
    all_of(c(att_vars, norm_vars)),
    ~ factor(as.character(.), levels = names(likert4_labels), labels = likert4_labels)
  )) %>%
  
  # Minimalism variables (0-3 scale)
  mutate(across(
    all_of(mini_vars),
    ~ factor(as.character(.), levels = names(mini_labels), labels = mini_labels)
  )) %>%
  
  # Demographics - male
  mutate(
    male = factor(as.character(male), 
                  levels = c("0", "1"), 
                  labels = c("Female", "Male"))
  ) %>%
  
  # Demographics - age
  mutate(
    age = factor(as.character(age), 
                 levels = c("30", "50", "70"), 
                 labels = c("18 & 39", "40 & 59", "60 & 80"))
  ) %>%
  
  # Demographics - urban
  mutate(
    urban = factor(as.character(urban), 
                   levels = c("0", "1"), 
                   labels = c("Rural", "Urban"))
  ) %>%
  
  # Demographics - edu
  mutate(
    edu = factor(as.character(edu), 
                 levels = c("1", "2", "3", "4"), 
                 labels = c("Mandatory education", "Professional", "High School", "Beyond HighS"))
  ) %>%
  
  # Demographics - job
  mutate(
    job = factor(as.character(job), 
                 levels = c("0", "0.5", "1"), 
                 labels = c("Unemployed", "Part-time", "Full"))
  ) %>%
  
  # Demographics - know
  mutate(
    know = factor(as.character(know), 
                  levels = c("0", "1", "2", "3"), 
                  labels = c("Absent", "Limited", "Good", "Very good"))
  ) %>%
  
  # Kids
  mutate(
    kids_13 = factor(as.character(kids_13), 
                     levels = c("1", "0"), 
                     labels = c("Yes", "No"))
  ) %>%
  
    # YES NO
  mutate(across(
    all_of(yes_no_var),
    ~ factor(as.character(.), levels = names(yesno_labels), labels = yesno_labels)
  )) %>%
  
  # Security variables - yes/no
  mutate(across(
    c(sec_home_owner, sec_social_net),
    ~ factor(as.character(.), levels = names(yesno_labels), labels = yesno_labels)
  )) %>%
  


  
  # Security - sec_income (Yes, No, Maybe)
  mutate(
    sec_income = factor(as.character(sec_income), 
                        levels = c("0", "0.5", "1"), 
                        labels = c("No", "Maybe", "Yes"))
  )

####################################################################
df_num$age_50 <- ifelse(df_num$age == 50, 1, 0)


df_num$dummy_ce1 <- ifelse(df_num$ce1_reduce == 3, 1, 0)
df_num$dummy_ce2 <- ifelse(df_num$ce2_2hand == 3, 1, 0)
df_num$dummy_ce3 <- ifelse(df_num$ce3_repair == 3, 1, 0)
df_num$dummy_ce4 <- ifelse(df_num$ce4_share == 3, 1, 0)
df_num$dummy_ce5 <- ifelse(df_num$ce5_donate == 3, 1, 0)
df_num$dummy_ce6 <- ifelse(df_num$ce6_recycle == 3, 1, 0)
