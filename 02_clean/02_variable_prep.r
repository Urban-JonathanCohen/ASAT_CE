library(tidyverse)
library(ggplot2)
library(corrplot)
library(psych)
library(semTools)
library(texreg)




####################################################################
ce_vars <- c('ce1_reduce', 'ce2_2hand', 'ce3_repair', 'ce4_share', 'ce5_donate', 'ce6_recycle')


ce_buy_vars <- c('ce1_reduce', 'ce2_2hand')
ce_extend_vars <- c('ce3_repair', 'ce4_share')
ce_eol_vars <- c( 'ce5_donate', 'ce6_recycle')

likert_map <- c(
  "Never" = 0,
  "Rarely" = 1,
  "Sometimes" = 2,
  "Often" = 3
)

# df_num <- df |>
#   dplyr::mutate(
#     dplyr::across(all_of(ce_vars),
#       ~ as.numeric(likert_map[as.character(.)])
#     )
#   )

df_num <- df |>
  dplyr::mutate(
    dplyr::across(all_of(ce_vars),
      ~ as.numeric(factor(.,
          levels = c("Never", "Rarely", "Sometimes", "Often")
      )) - 1
    )
  )



df_num$ce_purchase <- rowMeans(df_num[, ce_buy_vars, drop = FALSE], na.rm = TRUE)
df_num$ce_use      <- rowMeans(df_num[, ce_extend_vars, drop = FALSE], na.rm = TRUE)
df_num$ce_eol      <- rowMeans(df_num[, ce_eol_vars, drop = FALSE], na.rm = TRUE)
df_num$ce_overall  <- rowMeans(df_num[, ce_vars, drop = FALSE], na.rm = TRUE)




df_num <- df_num %>%
  mutate(across(
    c(ce_purchase, ce_use, ce_eol, ce_overall),
    ~ round(as.numeric(scale(.)),3),
    .names = "{.col}_z"
  ))


###########################

df_num <- df_num |>
  dplyr::mutate(
    dplyr::across(all_of(prod_char_vars),
      ~ as.numeric(likert_map[as.character(.)])
    )
  )



#########################################################

likert_map_mini <- c(
  "No kids" = 0,
  "Few" = 1,
  "Enough" = 2,
  "Excess" = 3)


df_num <- df_num |>
  dplyr::mutate(
    dplyr::across(all_of(mini_vars),
      ~ as.numeric(likert_map_mini[as.character(.)])
    )
  )

####################################################################

likert_map_tpb <- c(
  "Totally disagree" = 1,
  "Disagree" = 2,
  "Agree" = 3,
  "Totally agree" = 3)


df_num <- df_num |>
  dplyr::mutate(
    dplyr::across(all_of(c(norm_vars,att_vars)),
      ~ as.numeric(likert_map_tpb[as.character(.)])
    )
  )



####################################################################
likert_map_yes <- c(
  "Yes" = 1,
  "No" = 0)


df_num <- df_num |>
  dplyr::mutate(
    dplyr::across(all_of(c(yes_no_var,"sec_home_owner", "sec_social_net", "kids_13" )),
      ~ as.numeric(likert_map_yes[as.character(.)])
    )
  )


####################################################################
likert_map_maybe <- c(
  "Yes" = 1,
  "Maybe" = 0.5,
  "No" = 0)


df_num <- df_num |>
  dplyr::mutate(
    dplyr::across(all_of('sec_income'),
      ~ as.numeric(likert_map_maybe[as.character(.)])
    )
  )


############################
likert_map_var <- c(
  "Female" = 0,
  "Male" = 1)


df_num <- df_num |>
  dplyr::mutate(
    dplyr::across(all_of('male'),
      ~ as.numeric(likert_map_var[as.character(.)])
    )
  )

##################

likert_map_var <- c(
  "Rural" = 0,
  "Urban" = 1)


df_num <- df_num |>
  dplyr::mutate(
    dplyr::across(all_of('urban'),
      ~ as.numeric(likert_map_var[as.character(.)])
    )
  )


##################################
unique(df_num$job)
likert_map_var <- c(
  "Unemployed" = 0,
  "Part-time" = 0.5,
  "Full" = 1)


df_num <- df_num |>
  dplyr::mutate(
    dplyr::across(all_of('job'),
      ~ as.numeric(likert_map_var[as.character(.)])
    )
  )



##################################
unique(df_num$age)
likert_map_var <- c(
  "18 & 39" = 30,
  "40 & 59" = 50,
  "60 & 80" = 70)


df_num <- df_num |>
  dplyr::mutate(
    dplyr::across(all_of('age'),
      ~ as.numeric(likert_map_var[as.character(.)])
    )
  )


##################################
unique(df_num$know)
likert_map_var <- c(
  "Absent" = 0,
  "Limited" = 1,
  "Good" = 2,
  "Very good" = 3)


df_num <- df_num |>
  dplyr::mutate(
    dplyr::across(all_of('know'),
      ~ as.numeric(likert_map_var[as.character(.)])
    )
  )


##################################
unique(df_num$edu)
likert_map_var <- c(
  "Mandatory education" = 1,
  "High School" = 2,
  "Professional" = 3,
  "Beyond HighS" = 4)


df_num <- df_num |>
  dplyr::mutate(
    dplyr::across(all_of('edu'),
      ~ as.numeric(likert_map_var[as.character(.)])
    )
  )



colSums(is.na(df_num))
colSums(is.na(df_num))[colSums(is.na(df_num)) > 0]


################################################################


mini_vars_w_kids <- 
c("minimalistic_clothes"  ,   "minimalistic_furnitures" ,
"minimalistic_tools"   ,    "minimalistic_electronics",
"minimalistic_sports"   ,   "minimalistic_kid_clothes",
"minimalistic_kid_toy" )

mini_vars <- 
c("minimalistic_clothes"  ,   "minimalistic_furnitures" ,
"minimalistic_tools"   ,    "minimalistic_electronics",
"minimalistic_sports" )


df_num$minimal_sum <- rowSums(df_num[, mini_vars], na.rm = TRUE)
df_num$minimal_sum_kids <- rowSums(df_num[, mini_vars_w_kids], na.rm = TRUE)
