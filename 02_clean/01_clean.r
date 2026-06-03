
library(readxl)
library(dplyr)
library(ggplot2)


path_2_db <- './01_data/'
db_file <- 'test_data.xlsx'


df <- read_excel(paste0(path_2_db,db_file))




names(df) <- c(
"id",
"male", 
"age", 
"urban",
"edu", 
"lang", 
"job",
"know", 
"ce_know_test1", 
"ce_know_test2", 
"ce_know_test3", 
"ce_know_test4", 
"ce_know_test5", 
"ce_know_test6", 
"purchase_clothes", 
"purchase_furnitures", 
"purchase_electronics", 
"purchase_kids",
"purchase_sports", 
"ce1_reduce", 
"ce2_2hand", 
"s2hand_clothes", 
"s2hand_furnitures",
"s2hand_electronics", 
"s2hand_kids", 
"s2hand_sports", 
"s2hand_none",
"motiv_2hand_cheap", 
"motiv_2hand_easy", 
"motiv_2hand_enviro", 
"motiv_2hand_social", 
"motiv_2hand_peer",
"motiv_2hand_none", 
"barrier_2hand_expensive", 
"barrier_2hand_effort", 
"barrier_2hand_available", 
"barrier_2hand_peer", 
"barrier_2hand_secure", 
"barrier_2hand_trust", 
"barrier_2hand_none", 
"ce3_repair", 
"ce4_share", 
"repair_items_clothes", 
"repair_items_furnitures", 
"repair_items_electronics", 
"repair_items_kids", 
"repair_items_sports", 
"repair_items_none",
"motiv_repair_convinient", 
"motiv_repair_easy", 
"motiv_repair_enviro", 
"motiv_repair_social", 
"motiv_repair_peer", 
"motiv_repair_none", 
"barrier_repair_expensive", 
"barrier_repair_effort", 
"barrier_repair_available", 
"barrier_repair_peer", 
"barrier_repair_secure", 
"barrier_repair_trust", 
"barrier_repair_none", 
"ce5_donate", 
"ce6_recycle", 
"recycle_clothes", 
"recycle_furnitures", 
"recycle_electronics", 
"recycle_kids", 
"recycle_sports", 
"recycle_none",
"motiv_recycle_cheap", 
"motiv_recycle_easy", 
"motiv_recycle_enviro", 
"motiv_recycle_social", 
"motiv_recycle_peer", 
"motiv_recycle_none",
"barrier_recycle_expensive", 
"barrier_recycle_effort", 
"barrier_recycle_time", 
"barrier_recycle_available", 
"barrier_recycle_trust", 
"barrier_recycle_none",  
"att1_need", 
"att2_2hand", 
"att3_value_neg", 
"att4_care", 
"att5_donate", 
"norm1_enviro", 
"norm2_waste", 
"norm3_climate", 
"norm4_lifestyle", 
"norm5_minimalist_neg", 
"prod1_price", 
"prod2_eol1", 
"prod3_repair", 
"prod4_durable", 
"prod5_mantain", 
"prod6_materials", 
"prod7_package", 
"prod8_eol2", 
"minimalistic_clothes", 
"minimalistic_furnitures", 
"minimalistic_tools", 
"minimalistic_electronics", 
"minimalistic_sports", 
"kids_13", 
"minimalistic_kid_clothes", 
"minimalistic_kid_toy", 
"policy_2hand_shops",
"policy_repair_shops",
"policy_DIY",
"policy_recycle-centers",
"policy_apps",
"policy_upcycling",
"policy_books",
"policy_flee_markets",
"pol_inctiv_price",
"pol_inctiv_chash",
"pol_inctiv_discout",
"pol_inctiv_waste_fee",
"pol_inctiv_sharing",
"pol_inctiv_tax",
"pol_action_training",
"pol_action_invest",
"pol_action_labels",
"pol_action_DIY",
"pol_action_finance-hh",
"sec_home_owner",
"sec_social_net",
"sec_income",
"weights")

colnames(df)

pop <- sum(df$weights)

pop
##############################
yes_no_var <- df %>%
  summarise(across(everything(), ~ any(. == "Y", na.rm = TRUE))) %>%
  select(where(~ .)) %>%
  names()


df <- df %>%
  mutate(
    across(
      all_of(yes_no_var),
      ~ factor(ifelse(tidyr::replace_na(., "N") == "Y", 1, 0),
               levels = c(0,1),
               labels = c("No","Yes"))
    )
  )




###############################################

setdiff(names(df), yes_no_var)

###############################################
#> setdiff(names(df), yes_no_var)
df$male
# [2] "male"
df <- df %>%
  mutate(
    male = factor(
      recode(male,
             "M" = 1,
             "F" = 0),
      levels = c(1,0),
      labels = c("Male", "Female")
    )
  )


#  [3] "age"  
df <- df %>%
  mutate(
    age = factor(
      recode(age,
             "A" = 1,
             "B" = 2,
             "C" = 3),
      levels = c(1,2,3),
      labels = c("18 & 39", "40 & 59", "60 & 80")
    )
  )


#  [4] "urban"   
df <- df %>%
  mutate(
    urban = factor(
      recode(urban,
             "RU" = 0,
             "BZ" = 1),
      levels = c(0, 1),
      labels = c("Rural", "Urban")
    )
  )


#  [5] "edu"    
df <- df %>%
  mutate(
    edu = factor(
      recode(edu,
             "OB" = 1,
             "I2" = 2,
             "I3" = 3,
             "I4" = 4),
      levels = c(1,2,3,4),
      labels = c("Mandatory education", "Professional", "High School", "Beyond HighS")
    )
  )




#  [7] "job" 
unique(df$job)
df <- df %>%
  mutate(
    job = factor(
      recode(job,
             "AO01" = 1,
             "AO02" = 2,
             "AO03" = 3),
      levels = c(1,2,3),
      labels = c("Full", "Part-time", "Unemployed")
    )
  ) 


#  [8] "know"   
unique(df$know)
df <- df %>%
  mutate(
    know = factor(
      recode(know,
             "AO01" = 1,
             "AO02" = 2,
             "AO03" = 3,
             "AO04" = 4),
      levels = c(1,2,3,4),
      labels = c("Very good", "Good", "Limited", "Absent")
    )
  ) 
           

#  [9] "purchase_clothes"
# [10] "purchase_furnitures"     
# [11] "purchase_electronics"    
# [12] "purchase_kids"           
# [13] "purchase_sports"     

##################################################

ce_vars <- c('ce1_reduce', 'ce2_2hand')

unique(df$ce1_reduce)
df <- df %>%
  mutate(
    across(
      all_of(ce_vars),
      ~ factor(
        recode(.x,
               "Mai1" = 0,
               "Mai2" = 1,
               "Mai3" = 2,
               "Mai4" = 3),
               levels =c(0,1,2,3),
        labels = c("Never", "Rarely", "Sometimes", "Often")
      )
    )
  )




ce_vars <- c('ce3_repair', 'ce4_share', 'ce5_donate', 'ce6_recycle')
unique(df$ce3_repair)
df <- df %>%
  mutate(
    across(
      all_of(ce_vars),
      ~ factor(
        recode(.x,
               "AO01" = 0,
               "AO02" = 1,
               "AO03" = 2,
               "AO04" = 3),
               levels =c(0,1,2,3),
        labels = c("Never", "Rarely", "Sometimes", "Often")
      )
    )
  )




ce_vars <- c('ce1_reduce', 'ce2_2hand', 'ce3_repair', 'ce4_share', 'ce5_donate', 'ce6_recycle')
prod_char_vars <- c("prod1_price", "prod2_eol1", "prod3_repair", "prod4_durable", "prod5_mantain", "prod6_materials", "prod7_package",  "prod8_eol2")


unique(df$prod3_repair)
df <- df %>%
  mutate(
    across(
      all_of(prod_char_vars),
      ~ factor(
        recode(.x,
               "AO01" = 0,
               "AO02" = 1,
               "AO03" = 2,
               "AO04" = 3),
               levels =c(0,1,2,3),
        labels = c("Never", "Rarely", "Sometimes", "Often")
      )
    )
  )




#############################################


# [20] "att1 

att_vars <- c("att1_need",
 "att2_2hand", 
 "att3_value_neg", 
 "att4_care",
 "att5_donate")

unique(df$att1_need)

df <- df %>%
  mutate(
    across(
      all_of(att_vars),
      ~ factor(
        recode(.x,
               "AO01" = 1,
               "AO02" = 2,
               "AO04" = 3,
               "AO05" = 4),
               levels =c(1,2,3,4),
        labels = c("Totally disagree", "Disagree", "Agree", "Totally agree")
      )
    )
  )

likert_levels <- c(
  "Totally disagree",
  "Disagree",
  "Agree",
  "Totally agree"
)



df <- df %>%
  mutate(
    across(
      all_of(att_vars),
    ~ factor(as.character(.), levels = likert_levels)
  ))




# [25] "norm  

norm_vars <- c("norm1_enviro",
 "norm2_waste", 
 "norm3_climate", 
 "norm4_lifestyle", 
 "norm5_minimalist_neg")

unique(df$norm4_lifestyle)

df <- df %>%
  mutate(
    across(
      all_of(norm_vars),
      ~ factor(
        recode(.x,
               "AO01" = 1,
               "AO02" = 2,
               "AO04" = 3,
               "AO05" = 4),
               levels =c(1,2,3,4),
        labels = c("Totally disagree", "Disagree", "Agree", "Totally agree")
      )
    )
  )



df <- df %>%
  mutate(
    across(
      all_of(norm_vars),
    ~ factor(as.character(.), levels = likert_levels)
  ))

#############

unique(df$kids_13)

df <- df %>%
  mutate(
    across(
      all_of('kids_13'),
      ~ factor(
        recode(.x,
               "AO01" = 1,
               "AO02" = 0),
        levels =c(1,0),
        labels = c("Yes", "No")
      )
    )
  )


############

          
# [38] "minimalistic

mini_vars <- c("minimalistic_clothes",
 "minimalistic_furnitures", 
 "minimalistic_tools", 
 "minimalistic_electronics", 
 "minimalistic_sports",
  "minimalistic_kid_clothes",  
  "minimalistic_kid_toy")



unique(df$minimalistic_tools)

unique(df$minimalistic_furnitures)

unique(df$minimalistic_kid_clothes)
unique(df$minimalistic_kid_toy)




df <- df %>%
  mutate(
    across(
      all_of(mini_vars),
      ~ factor(
        recode(.x,
               "NA" = 0,
               "AO01" = 1,
               "AO02" = 2,
               "AO03" = 3),
               levels =c(0,1,2,3),
        labels = c("No kids","Few", "Enough", "Excess")
      )
    )
  )





# [46] "sec_home_owner"          
# [47] "sec_social_net"     

unique(df$sec_home_owner)
df <- df %>%
  mutate(
    sec_home_owner = factor(
      recode(sec_home_owner,
             "AO01" = 1,
             "AO02" = 0),
      levels = c(1,0),
      labels = c("Yes", "No")
    )
  ) 
       

df <- df %>%
  mutate(
    sec_social_net = factor(
      recode(sec_social_net,
             "AO01" = 1,
             "AO02" = 0),
      levels = c(1,0),
      labels = c("Yes", "No")
    )
  ) 
       
       



# [48] "sec_income" 
df <- df %>%
  mutate(
    sec_income = factor(
      recode(sec_income,
             "AO01" = 1,
             "AO02" = 0,
             "AO03" = 3),
      levels = c(1,0,3),
      labels = c("Yes", "No", "Maybe")
    )
  ) 



       

