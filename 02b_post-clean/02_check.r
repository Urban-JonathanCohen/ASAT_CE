
df_num <- df_num %>%
  mutate(
    # make sure these are 0/1 numeric (handles factor/character safely)
    across(all_of(barrier_2hand_var), ~ as.integer(as.character(.))),
    barrier_2hand_sum = rowSums(across(all_of(barrier_2hand_var)), na.rm = TRUE)
  )


df_num <- df_num %>%
  mutate(
    # make sure these are 0/1 numeric (handles factor/character safely)
    across(all_of(barrier_recycle_var), ~ as.integer(as.character(.))),
    barrier_recycle_sum = rowSums(across(all_of(barrier_recycle_var)), na.rm = TRUE)
  )




df_num <- df_num %>%
  mutate(
    # make sure these are 0/1 numeric (handles factor/character safely)
    across(all_of(barrier_repair_var), ~ as.integer(as.character(.))),
    barrier_repair_sum = rowSums(across(all_of(barrier_repair_var)), na.rm = TRUE)
  )


df_num <- df_num %>%
  mutate(
    # make sure these are 0/1 numeric (handles factor/character safely)
    across(all_of(motiv_repair_var), ~ as.integer(as.character(.))),
    motiv_2hand_sum = rowSums(across(all_of(motiv_repair_var)), na.rm = TRUE)
  )


df_num <- df_num %>%
  mutate(
    # make sure these are 0/1 numeric (handles factor/character safely)
    across(all_of(motiv_2hand_var), ~ as.integer(as.character(.))),
    motiv_recycle_sum = rowSums(across(all_of(motiv_2hand_var)), na.rm = TRUE)
  )




df_num <- df_num %>%
  mutate(
    # make sure these are 0/1 numeric (handles factor/character safely)
    across(all_of(motiv_recycle_var), ~ as.integer(as.character(.))),
    motiv_repair_sum = rowSums(across(all_of(motiv_recycle_var)), na.rm = TRUE)
  )





###################################################################################################

pol_service_var <-  c("policy_2hand_shops" ,"policy_repair_shops"   ,    "policy_DIY"     ,           "policy_recycle-centers" ,   "policy_apps"  ,            
 "policy_upcycling"      ,    "policy_books"   ,           "policy_flee_markets")   

pol_incenti_var <- c("pol_inctiv_price"    ,      "pol_inctiv_chash"   ,       "pol_inctiv_discout"  ,      "pol_inctiv_waste_fee",      "pol_inctiv_sharing"     ,  "pol_inctiv_tax"    )    

pol_actions_var <- c("pol_action_training"   ,    "pol_action_invest"  ,      "pol_action_labels"   ,   "pol_action_DIY"   ,         "pol_action_finance-hh")


df_num <- df_num %>%
  mutate(
    # make sure these are 0/1 numeric (handles factor/character safely)
    across(all_of(pol_service_var), ~ as.integer(as.character(.))),
    pol_service_sum = rowSums(across(all_of(pol_service_var)), na.rm = TRUE)
  )


df_num <- df_num %>%
  mutate(
    # make sure these are 0/1 numeric (handles factor/character safely)
    across(all_of(pol_incenti_var), ~ as.integer(as.character(.))),
    pol_incentiv_sum = rowSums(across(all_of(pol_incenti_var)), na.rm = TRUE)
  )




df_num <- df_num %>%
  mutate(
    # make sure these are 0/1 numeric (handles factor/character safely)
    across(all_of(pol_actions_var), ~ as.integer(as.character(.))),
    pol_action_sum = rowSums(across(all_of(pol_actions_var)), na.rm = TRUE)
  )


