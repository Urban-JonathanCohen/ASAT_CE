
library(ggplot2)
library(corrplot)
library(psych)
library(semTools)
library(texreg)
library(readxl)
library(dplyr)
library(ggplot2)
library(tidyverse)


###############################################

plots_dir <- file.path("./04_plots")
results_dir <- file.path("./05_results")   

###############################################

mini_vars <- c("minimalistic_clothes",
 "minimalistic_furnitures", 
 "minimalistic_tools", 
 "minimalistic_electronics", 
 "minimalistic_sports",
  "minimalistic_kid_clothes",  
  "minimalistic_kid_toy")



att_vars <- c("att1_need",
 "att2_2hand", 
 "att3_value_neg", 
 "att4_care",
 "att5_donate")


ce_vars <- c('ce1_reduce', 'ce2_2hand', 
'ce3_repair', 'ce4_share', 
'ce5_donate', 'ce6_recycle')

prod_char_vars <- c("prod1_price", "prod2_eol1", "prod3_repair",
 "prod4_durable", "prod5_mantain", "prod6_materials", "prod7_package",  "prod8_eol2")



purchases <- c("purchase_clothes", 
"purchase_furnitures", 
"purchase_electronics", 
"purchase_kids",
"purchase_sports")


############################################

motiv_2hand_var <- c("motiv_2hand_cheap", 
"motiv_2hand_easy", 
"motiv_2hand_enviro", 
"motiv_2hand_social", 
"motiv_2hand_peer",
"motiv_2hand_none")

barrier_2hand_var <-c(
"barrier_2hand_expensive", 
"barrier_2hand_effort", 
"barrier_2hand_available", 
"barrier_2hand_peer", 
"barrier_2hand_secure", 
"barrier_2hand_trust", 
"barrier_2hand_none")



motiv_recycle_var  <- c("motiv_recycle_cheap", 
"motiv_recycle_easy", 
"motiv_recycle_enviro", 
"motiv_recycle_social", 
"motiv_recycle_peer", 
"motiv_recycle_none")

barrier_recycle_var  <- c("barrier_recycle_expensive", 
"barrier_recycle_effort", 
"barrier_recycle_time", 
"barrier_recycle_available", 
"barrier_recycle_trust", 
"barrier_recycle_none")

motiv_repair_var  <- c("motiv_repair_convinient", 
"motiv_repair_easy", 
"motiv_repair_enviro", 
"motiv_repair_social", 
"motiv_repair_peer", 
"motiv_repair_none")

barrier_repair_var  <- c(
"barrier_repair_expensive", 
"barrier_repair_effort", 
"barrier_repair_available", 
"barrier_repair_peer", 
"barrier_repair_secure", 
"barrier_repair_trust", 
"barrier_repair_none")

pol_service_var <-  c("policy_2hand_shops" ,"policy_repair_shops"   ,    "policy_DIY"     ,           "policy_recycle-centers" ,   "policy_apps"  ,            
 "policy_upcycling"      ,    "policy_books"   ,           "policy_flee_markets")   

pol_incenti_var <- c("pol_inctiv_price"    ,      "pol_inctiv_chash"   ,       "pol_inctiv_discout"  ,      "pol_inctiv_waste_fee",      "pol_inctiv_sharing"     ,  "pol_inctiv_tax"    )    

pol_actions_var <- c("pol_action_training"   ,    "pol_action_invest"  ,      "pol_action_labels"   ,   "pol_action_DIY"   ,         "pol_action_finance-hh")


#saveRDS(df_num, '01_data/df_tpb.rds')
##############################################
#df_num <- readRDS('01_data/df_tpb.rds')
##############################################


########################################################################

df_num$total_purchase<- rowSums(df_num[, purchases], na.rm = TRUE)


df_num$minimal_sum <- rowSums(df_num[, mini_vars], na.rm = TRUE)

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



df_num$minimal_sum_kids <- rowSums(df_num[, mini_vars_w_kids], na.rm = TRUE)


#######################################
### Invert
######################################
unique(df_num$att3_value_neg)

unique(df_num$norm5_minimalist_neg)
unique(df_num$norm2_waste)

table(df_num$att3_value_neg)

df_num$att3_value_neg <- 5 - df_num$att3_value_neg
df_num$norm2_waste <- 5 - df_num$norm2_waste
df_num$norm5_minimalist_neg <- 5 - df_num$norm5_minimalist_neg

table(df_num$att3_value_neg)

###############

lapply(df_num[ce_vars], function(x) sort(unique(x))[1:10])



# -------------------------
# Dummy creator for CE items
# -------------------------
make_ce_dummies <- function(data, ce_vars,
                            dummy_prefix = "c",
                            rule = c("often", "sometimes_or_often", "any"),
                            na_as = NA_integer_) {

  rule <- match.arg(rule)

  # Ensure numeric (0-3)
  X <- data[ce_vars]
  X <- as.data.frame(lapply(X, function(x) as.integer(as.character(x))))

  # Create binary according to rule
  bin <- switch(
    rule,
    often             = as.data.frame(lapply(X, function(x) ifelse(is.na(x), na_as, as.integer(x == 3)))),
    sometimes_or_often= as.data.frame(lapply(X, function(x) ifelse(is.na(x), na_as, as.integer(x >= 2)))),
    any               = as.data.frame(lapply(X, function(x) ifelse(is.na(x), na_as, as.integer(x >= 1))))
  )

  # Name as c1..cK
  names(bin) <- paste0(dummy_prefix, seq_along(ce_vars))

  # Bind back
  cbind(data, bin)
}

# Example usage:
ce_vars <- c("ce1_reduce","ce2_2hand","ce3_repair","ce4_share","ce5_donate","ce6_recycle")

df_num <- make_ce_dummies(df_num, ce_vars, dummy_prefix = "c", rule = "often")


############################################


df_num <- df_num %>%
  mutate(
    edu2 = case_when(
      edu %in% c(1, 2) ~ 0,
      edu %in% c(3, 4) ~ 1
    ),
    know2 = case_when(
      know %in% c(0, 1) ~ 0,
      know %in% c(2, 3) ~ 1
    )
  )



c_vars <- paste0("c", 1:6)




##################################################


ce_weights <- c(
  ce1_reduce  = 3.0,  # R0 – Refuse / Reduce
  ce2_2hand   = 2.5,  # R2 – Reuse (purchase)
  ce3_repair  = 2.5,  # R3 – Repair / maintain
  ce4_share   = 2.2,  # R2 – Use intensification
  ce5_donate  = 1.5,  # R4–R6 – Redistribution / recycling
  ce6_recycle = 2.0   # R5 – Repurpose / creative reuse
)


# Ensure variables exist and are numeric
vars_ce <- names(ce_weights)
stopifnot(all(vars_ce %in% names(df_num)))

df_num[vars_ce] <- lapply(df_num[vars_ce], as.numeric)

# Overall Circularity Index (R-weighted)
df_num$ce_circularity_index <- as.numeric(
  as.matrix(df_num[vars_ce]) %*% ce_weights
)


# Theoretical maximum (all practices = Often = 3)
ce_max <- sum(3 * ce_weights)

df_num$ce_circularity_100 <- 100 * df_num$ce_circularity_index / ce_max



##################################################

summary(df_num$ce_circularity_100)
range(df_num$ce_circularity_100, na.rm = TRUE)
sum(is.na(df_num$ce_circularity_100))


ggplot(df_num, aes(x = ce_circularity_100, weight = weights)) +
  geom_histogram(bins = 30, fill = "grey75", color = "white") +
  labs(x = "Circularity index (0–100)", y = "Weighted population (Σw)") +
  theme_minimal()


wtd_quantile <- function(x, w, probs = c(.25, .5, .75), na.rm = TRUE) {
  if (na.rm) {
    ok <- !is.na(x) & !is.na(w)
    x <- x[ok]; w <- w[ok]
  }
  o <- order(x)
  x <- x[o]; w <- w[o]
  cw <- cumsum(w) / sum(w)
  sapply(probs, function(p) x[which(cw >= p)[1]])
}

cuts3 <- wtd_quantile(df_num$ce_circularity_100, df_num$weights, probs = c(1/3, 2/3))
cuts4 <- wtd_quantile(df_num$ce_circularity_100, df_num$weights, probs = c(.25, .50, .75))

cuts3
cuts4

df_num <- df_num %>%
  mutate(
    ce_group3 = cut(
      ce_circularity_100,
      breaks = c(-Inf, cuts3, Inf),
      labels = c("Low CE", "Average CE", "High CE"),
      right = TRUE
    ),
    ce_group4 = cut(
      ce_circularity_100,
      breaks = c(-Inf, cuts4, Inf),
      labels = c("Very low", "Low", "High", "Very high"),
      right = TRUE
    )
  )




# Weighted totals per group
df_num %>%
  filter(!is.na(ce_group4), !is.na(weights)) %>%
  group_by(ce_group4) %>%
  summarise(pop = sum(weights), .groups = "drop")

df_num$ce_group4 <- factor(df_num$ce_group4, ordered = TRUE)



# Weighted totals per group
df_num %>%
  filter(!is.na(ce_group3), !is.na(weights)) %>%
  group_by(ce_group3) %>%
  summarise(pop = sum(weights), .groups = "drop")

df_num$ce_group3 <- factor(df_num$ce_group3, ordered = TRUE)
