library(dplyr)
library(ggplot2)
library(ggalluvial)



pol_short <- c(
  "pol_action_training"   = "Education & training",
  "pol_action_invest"     = "Invest local circular services",
  "pol_action_labels"     = "Repairability labels",
  "pol_action_DIY"        = "Hands-on initiatives",
  "pol_action_finance-hh" = "Household financial incentives"
)



ce_labels <- c("0"="Never", "1"="Rarely", "2"="Sometimes", "3"="Often")

#######################################

df0 <- df_num %>%
  select(weights, ce2_2hand, all_of(pol_actions_var)) %>%
  mutate(

    # first node: ce2_2hand with your 0–3 CE labels
    ce2_2hand = factor(as.character(ce2_2hand),
                       levels = names(ce_labels),
                       labels = unname(ce_labels),
                       ordered = TRUE),

    across(all_of(pol_actions_var), ~ as.integer(as.character(.)))
  ) %>%
  rowwise() %>%
  mutate(n_selected = sum(c_across(all_of(pol_actions_var)) == 1, na.rm = TRUE)) %>%
  ungroup()

df_sel <- df0 %>%
  pivot_longer(all_of(pol_actions_var), names_to = "policy", values_to = "chosen") %>%
  filter(chosen == 1) %>%
  mutate(
    policy  = dplyr::recode(policy, !!!pol_short, .default = policy),
    w_split = weights / n_selected
  ) %>%
  select(ce2_2hand, policy, w_split)

df_none <- df0 %>%
  filter(n_selected == 0) %>%
  transmute( ce2_2hand, policy = "None selected", w_split = weights)

df_alluv <- bind_rows(df_sel, df_none)

stopifnot(abs(sum(df_alluv$w_split, na.rm = TRUE) - sum(df_num$weights, na.rm = TRUE)) < 1e-6)


policy_cols <- c(
  "Education & training"           = "#4C78A8",
  "Invest local circular services" = "#F58518",
  "Repairability labels"           = "#54A24B",
  "Hands-on initiatives"           = "#E45756",
  "Household financial incentives" = "#B279A2",
  "None selected"                  = "grey70"
)


ggplot(df_alluv, aes(axis1 = ce2_2hand, axis2 = policy, y = w_split)) +
  geom_alluvium(aes(fill = policy), alpha = 0.75, width = 1/10) +
  geom_stratum(width = 0.121, color = "grey40") +
  geom_text(stat = "stratum", aes(label = after_stat(stratum)), size = 3) +
  scale_x_discrete(expand = c(.05, .05)) +
  labs(x = NULL, y = "Weighted population (Σw)", fill = "Policy") +
  scale_fill_manual(values = policy_cols) +
  theme_minimal() +
  theme(legend.position = "bottom", panel.grid.major.x = element_blank())

##############################################################################















###############################################################################

ce_vars <- c("ce1_reduce", "ce2_2hand", "ce3_repair", "ce4_share", "ce5_donate", "ce6_recycle")

# ---- labels for CE frequency ----
ce_labels <- c("0"="Never", "1"="Rarely", "2"="Sometimes", "3"="Often")

# ---- 1) prep: factorize CE vars + male ----
df_alluv6 <- df_num %>%
  transmute(
    male = factor(as.character(male), levels = c("0","1"), labels = c("Female","Male")),
    weights = weights,
    across(all_of(ce_vars), ~ factor(as.character(.),
                                    levels = names(ce_labels),
                                    labels = unname(ce_labels),
                                    ordered = TRUE))
  )

# ---- If you want to DROP missing rows (simplest) ----
df_alluv6 <- df_alluv6 %>% filter(if_all(all_of(ce_vars), ~ !is.na(.)), !is.na(male), !is.na(weights))

# ---- 2) aggregate: one row per (male × ce1..ce6) ----
df_plot6 <- df_alluv6 %>%
  group_by(male, across(all_of(ce_vars))) %>%
  summarise(w = sum(weights, na.rm = TRUE), .groups = "drop") %>%
  mutate(male = factor(male, levels = c("Female","Male")))  # controls stacking order if used

# ---- 3) plot: 6 axes ----
node_w <- 0.12  # increase to 0.15–0.20 if you need wider nodes

p <- ggplot(
  df_plot6,
  aes(
    axis1 = ce1_reduce,
    axis2 = ce2_2hand,
    axis3 = ce3_repair,
    axis4 = ce4_share,
    axis5 = ce5_donate,
    axis6 = ce6_recycle,
    y = w,
    fill = male,
    order = male
  )
) +
  geom_alluvium(alpha = 0.7, width = node_w) +
  geom_stratum(width = .3, color = "grey40", fill = "grey90") + #NA
  geom_text(stat = "stratum",
            aes(label = after_stat(stratum)),
            size = 8) +
  scale_x_discrete(
    limits = c("Reduce", "Second-hand", "Repair", "Share", "Donate", "Creative reuse"),
    expand = c(.03, .03)
  ) +
  scale_fill_manual(values = c("Female"="#c54a56", "Male"="#2680ca"), na.translate = FALSE) +
  labs(x = NULL, y = "Weighted population (Σw)", fill = "Sex") +
  theme_minimal() +
  theme(
  axis.text.x  = element_text(size = 14, face = "bold"),
   legend.title = element_text(size = 22),
   legend.text  = element_text(size = 20),
  legend.key.size = unit(0.8, "cm")  ,

  axis.title.x = element_text(size = 14) ,
    legend.position = "bottom",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  ) +
  coord_cartesian(clip = "off")

print(p)




########################################################################################

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(ggalluvial)
  library(stringr)
})

# =========================
# 0) VARNAMES

# CE labels for 0-3 frequency variables
ce_labels <- c("0" = "Never", "1" = "Rarely", "2" = "Sometimes", "3" = "Often")

# Barrier dummies (multi-response)
barrier_2hand_var <- c(
  "barrier_2hand_expensive",
  "barrier_2hand_effort",
  "barrier_2hand_available",
  "barrier_2hand_peer",
  "barrier_2hand_secure",
  "barrier_2hand_trust",
  "barrier_2hand_none"
)

# Policy action dummies (multi-response)
pol_actions_var <- c(
  "pol_action_training",
  "pol_action_invest",
  "pol_action_labels",
  "pol_action_DIY",
  "pol_action_finance-hh"
)

# ---- SHORT LABEL MAPS (IMPORTANT: use plain '&', not '&amp;')
bar_short <- c(
  "barrier_2hand_expensive" = "Too expensive",
  "barrier_2hand_effort"    = "Too much effort",
  "barrier_2hand_available" = "Not available",
  "barrier_2hand_peer"      = "Peer pressure",
  "barrier_2hand_secure"    = "Safety/hygiene",
  "barrier_2hand_trust"     = "Lack of trust",
  "barrier_2hand_none"      = "No barriers"
)

pol_short <- c(
  "pol_action_training"   = "Education & awareness",
  "pol_action_invest"     = "Investments in local businesses",
  "pol_action_labels"     = "Repairability labeling",
  "pol_action_DIY"        = "Hands-on initiatives",
  "pol_action_finance-hh" = "Household financial incentives"
)

# =========================
# 1) ROBUST HELPERS
# =========================

# Robust coercion to 0/1 for dummies (handles 0/1, TRUE/FALSE, Yes/No)
to01 <- function(x) {
  if (is.logical(x)) return(as.integer(x))
  x_chr <- as.character(x)
  case_when(
    x_chr %in% c("1","TRUE","True","true","Yes","yes","Y","y") ~ 1L,
    x_chr %in% c("0","FALSE","False","false","No","no","N","n") ~ 0L,
    is.na(x_chr) ~ NA_integer_,
    TRUE ~ suppressWarnings(as.integer(x_chr))  # last chance
  )
}

# Robustly label a 0-3 CE variable whether it's codes (0/1/2/3) or already labeled
recode_ce4 <- function(x, ce_labels) {
  x_chr <- as.character(x)

  # case A: coded as 0/1/2/3
  if (all(na.omit(x_chr) %in% names(ce_labels))) {
    return(factor(x_chr, levels = names(ce_labels), labels = unname(ce_labels), ordered = TRUE))
  }

  # case B: already labeled Never/Rarely/Sometimes/Often
  if (all(na.omit(x_chr) %in% unname(ce_labels))) {
    return(factor(x_chr, levels = unname(ce_labels), ordered = TRUE))
  }

  stop(
    paste0(
      "ce2_2hand has unexpected values. Example values: ",
      paste(head(unique(x_chr), 10), collapse = ", ")
    )
  )
}

# =========================
# 2) BASE DATA (NO male)
# =========================

df_base <- df_num %>%
  select(id, weights, ce2_2hand, all_of(barrier_2hand_var), all_of(pol_actions_var)) %>%
  mutate(
    ce2_2hand = recode_ce4(ce2_2hand, ce_labels),
    across(all_of(barrier_2hand_var), to01),
    across(all_of(pol_actions_var),   to01)
  )

# =========================
# 3) ENFORCE "NO BARRIERS" LOGIC
# =========================
bar_no_none <- setdiff(barrier_2hand_var, "barrier_2hand_none")

df_base <- df_base %>%
  mutate(
    barrier_2hand_none = ifelse(is.na(barrier_2hand_none), 0L, barrier_2hand_none),
    across(all_of(bar_no_none), ~ ifelse(barrier_2hand_none == 1, 0L, .))
  )

# =========================
# 4) COUNT MULTI-RESPONSE SELECTIONS
# =========================
df_base <- df_base %>%
  rowwise() %>%
  mutate(
    n_bar = sum(c_across(all_of(barrier_2hand_var)) == 1, na.rm = TRUE),
    n_pol = sum(c_across(all_of(pol_actions_var))   == 1, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  mutate(
    # effective counts for weight splitting (at least 1)
    n_bar_eff = ifelse(n_bar == 0, 1L, n_bar),
    n_pol_eff = ifelse(n_pol == 0, 1L, n_pol)
  )

# =========================
# 5) LONG BARRIERS (with labels)
# =========================
df_bar <- df_base %>%
  pivot_longer(all_of(barrier_2hand_var), names_to = "barrier", values_to = "chosen_bar") %>%
  filter(chosen_bar == 1) %>%
  mutate(barrier = dplyr::recode(barrier, !!!bar_short, .default = barrier)) %>%
  select(id, ce2_2hand, barrier, weights, n_bar_eff, n_pol_eff, n_bar)

# If no barrier selected at all (rare), add "No barriers"
df_bar_none_fix <- df_base %>%
  filter(n_bar == 0) %>%
  transmute(
    id, ce2_2hand,
    barrier = "No barriers",
    weights,
    n_bar_eff = 1L,
    n_pol_eff,
    n_bar = 0L
  )

df_bar <- bind_rows(df_bar, df_bar_none_fix)

# =========================
# 6) LONG POLICIES (with labels)
# =========================
df_pol <- df_base %>%
  pivot_longer(all_of(pol_actions_var), names_to = "policy", values_to = "chosen_pol") %>%
  filter(chosen_pol == 1) %>%
  mutate(policy = dplyr::recode(policy, !!!pol_short, .default = policy)) %>%
  select(id, policy)

# Add "None selected" for respondents with no policy checked
df_pol_none <- df_base %>%
  filter(n_pol == 0) %>%
  transmute(id, policy = "None selected")

df_pol <- bind_rows(df_pol, df_pol_none)

# =========================
# 7) BARRIER × POLICY JOIN + WEIGHT SPLITTING
# =========================
df_alluv3 <- df_bar %>%
  inner_join(df_pol, by = "id") %>%
  mutate(
    w_split = weights / (n_bar_eff * n_pol_eff)
  ) %>%
  select(ce2_2hand, barrier, policy, w_split)

# Sanity check: totals match population Σw
stopifnot(abs(sum(df_alluv3$w_split, na.rm = TRUE) - sum(df_num$weights, na.rm = TRUE)) < 1e-6)

# Aggregate flows (removes per-person rows)
df_plot3 <- df_alluv3 %>%
  group_by(ce2_2hand, barrier, policy) %>%
  summarise(w = sum(w_split, na.rm = TRUE), .groups = "drop")

# =========================
# 8) FACTOR ORDERING (NO NA CREATION)
# =========================

barrier_levels <- c(
  "No barriers",
  "Too expensive",
  "Too much effort",
  "Not available",
  "Peer pressure",
  "Safety/hygiene",
  "Lack of trust"
)

policy_levels <- c(
  "Education & awareness",
  "Investments in local businesses",
  "Repairability labeling",
  "Hands-on initiatives",
  "Household financial incentives",
  "None selected"
)

# Keep only levels that actually exist to avoid NA coercion
barrier_levels <- barrier_levels[barrier_levels %in% unique(df_plot3$barrier)]
policy_levels  <- policy_levels[policy_levels %in% unique(df_plot3$policy)]

df_plot3 <- df_plot3 %>%
  mutate(
    ce2_2hand = factor(ce2_2hand, levels = unname(ce_labels), ordered = TRUE),
    barrier   = factor(barrier, levels = barrier_levels),
    policy    = factor(policy,  levels = policy_levels)
  )

# Debug if anything still NA
na_counts <- colSums(is.na(df_plot3[, c("ce2_2hand","barrier","policy","w")]))
if (any(na_counts > 0)) {
  message("NA counts in df_plot3:"); print(na_counts)
  message("Unique policy values:"); print(sort(unique(as.character(df_plot3$policy))))
  message("Unique barrier values:"); print(sort(unique(as.character(df_plot3$barrier))))
  stop("NAs found after factor recoding. Check label mappings.")
}

# =========================
# 9) COLORS (POLICY-COLORED RIBBONS)
# =========================
policy_cols <- c(
  "Education & awareness"            = "#4C78A8",
  "Investments in local businesses"  = "#F58518",
  "Repairability labeling"           = "#54A24B",
  "Hands-on initiatives"             = "#E45756",
  "Household financial incentives"   = "#B279A2",
  "None selected"                    = "grey70"
)

# Keep only colors that match levels
policy_cols <- policy_cols[names(policy_cols) %in% levels(df_plot3$policy)]

# =========================
# 10) PLOT (3-node alluvial)
# =========================
node_w <- 0.18  # try 0.15–0.25

alluvia <- ggplot(df_plot3,
       aes(axis1 = ce2_2hand, axis2 = barrier, axis3 = policy, y = w,
           fill = policy, order = policy)) +
  geom_alluvium(alpha = 0.75, width = node_w) +
  geom_stratum(width = node_w, color = "grey40", fill = "grey90") +
  geom_text(stat = "stratum",
            aes(label = str_wrap(after_stat(stratum), 18)),
            size = 3) +
  scale_x_discrete(limits = c("Second-hand frequency", "Barriers", "Policy actions"),
                   expand = c(.05, .05)) +
  scale_fill_manual(values = policy_cols) +
  labs(x = NULL, y = "Weighted population (Σw)", fill = "Policy") +
  theme_minimal() +
  theme(legend.position = "bottom") +
  coord_cartesian(clip = "off")


print(alluvia)

#############################



df0 <- df_num %>%
  select(weights, male, ce2_2hand, all_of(pol_actions_var)) %>%
  mutate(
    male = factor(as.character(male), levels = c("0","1"), labels = c("Female","Male")),

    # first node: ce2_2hand with your 0–3 CE labels
    ce2_2hand = factor(as.character(ce2_2hand),
                       levels = names(ce_labels),
                       labels = unname(ce_labels),
                       ordered = TRUE),

    across(all_of(pol_actions_var), ~ as.integer(as.character(.)))
  ) %>%
  rowwise() %>%
  mutate(n_selected = sum(c_across(all_of(pol_actions_var)) == 1, na.rm = TRUE)) %>%
  ungroup()

df_sel <- df0 %>%
  pivot_longer(all_of(pol_actions_var), 
names_to = "policy", values_to = "chosen") %>%
  filter(chosen == 1) %>%
  mutate(
    policy  =  dplyr::recode(policy, !!!pol_short),
    w_split = weights / n_selected
  ) %>%
  select(male, ce2_2hand, policy, w_split)

df_none <- df0 %>%
  filter(n_selected == 0) %>%
  transmute(male, ce2_2hand, policy = "None selected", w_split = weights)

df_alluv <- bind_rows(df_sel, df_none)

stopifnot(abs(sum(df_alluv$w_split, na.rm = TRUE) - sum(df_num$weights, na.rm = TRUE)) < 1e-6)





ggplot(df_alluv, aes(axis1 = ce2_2hand, axis2 = policy, y = w_split)) +
  geom_alluvium(aes(fill = male), alpha = 0.75, width = 1/10) +
  geom_stratum(width = 1/10, color = "grey40") +
  geom_text(stat = "stratum", aes(label = after_stat(stratum)), size = 3) +
  scale_x_discrete(limits = c("Second-hand frequency", "Policy actions"), expand = c(.05, .05)) +
  labs(x = NULL, y = "Weighted population (Σw)", fill = "Male") +
  theme_minimal() +
  theme(legend.position = "bottom", panel.grid.major.x = element_blank())











##########################################################################################


df_plot <- df_alluv %>%
  group_by(male, ce2_2hand, policy) %>%
  summarise(w = sum(w_split, na.rm = TRUE), .groups = "drop")

df_plot <- df_plot %>%
  mutate(
    male = factor(male, levels = c("Female", "Male"))
  )


library(ggplot2)
library(ggalluvial)

ggplot(df_plot,
       aes(axis1 = ce2_2hand, axis2 = policy, y = w,
           fill = male, order = male)) +
  geom_alluvium(alpha = 0.75, width = 1/10) +
  geom_stratum(width = 1/10, color = "grey40") +
  geom_text(stat = "stratum", aes(label = after_stat(stratum)), size = 3) +
  scale_x_discrete(limits = c("Second-hand frequency", "Policy actions"), expand = c(.05, .05)) +
  labs(x = NULL, y = "Weighted population (Σw)", fill = "Male") +
  scale_fill_manual(values = c("Female" = "#4C78A8", "Male" = "#F58518")) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )


#########################

ce_labels <- c("0" = "Never", "1" = "Rarely", "2" = "Sometimes", "3" = "Often")

barrier_2hand_var <- c(
  "barrier_2hand_expensive",
  "barrier_2hand_effort",
  "barrier_2hand_available",
  "barrier_2hand_peer",
  "barrier_2hand_secure",
  "barrier_2hand_trust",
  "barrier_2hand_none"
)

# short barrier labels
bar_short <- c(
  "barrier_2hand_expensive" = "Too expensive",
  "barrier_2hand_effort"    = "Too much effort",
  "barrier_2hand_available" = "Not available",
  "barrier_2hand_peer"      = "Peer pressure",
  "barrier_2hand_secure"    = "Safety/hygiene",
  "barrier_2hand_trust"     = "Lack of trust",
  "barrier_2hand_none"      = "No barriers"
)

pol_actions_var <- c(
  "pol_action_training",
  "pol_action_invest",
  "pol_action_labels",
  "pol_action_DIY",
  "pol_action_finance-hh"
)

# short policy labels
pol_short <- c(
  "pol_action_training"   = "Education & training",
  "pol_action_invest"     = "Invest local services",
  "pol_action_labels"     = "Repairability labels",
  "pol_action_DIY"        = "Hands-on initiatives",
  "pol_action_finance-hh" = "Household incentives"
)




df_base <- df_num %>%
  select(id, weights, male, ce2_2hand, all_of(barrier_2hand_var), all_of(pol_actions_var)) %>%
  mutate(
    male = factor(as.character(male), levels = c("0","1"), labels = c("Female","Male")),

    # Node 1: CE second-hand frequency with your 4 labels
    ce2_2hand = factor(as.character(ce2_2hand),
                       levels = names(ce_labels),
                       labels = unname(ce_labels),
                       ordered = TRUE),

    # ensure 0/1 numeric for dummies (handles factor/character)
    across(all_of(barrier_2hand_var), ~ as.integer(as.character(.))),
    across(all_of(pol_actions_var),   ~ as.integer(as.character(.)))
  )

# ----- handle "none" logic for barriers (recommended)
# If barrier_2hand_none==1, force other barriers to 0 (mutual exclusion)
bar_no_none <- setdiff(barrier_2hand_var, "barrier_2hand_none")

df_base <- df_base %>%
  mutate(
    barrier_2hand_none = ifelse(is.na(barrier_2hand_none), 0L, barrier_2hand_none),
    across(all_of(bar_no_none),
           ~ ifelse(barrier_2hand_none == 1, 0L, .))
  )

# ----- count selected barriers and policies (with minimum 1 for "None selected" handling)
df_base <- df_base %>%
  rowwise() %>%
  mutate(
    n_bar = sum(c_across(all_of(barrier_2hand_var)) == 1, na.rm = TRUE),
    n_pol = sum(c_across(all_of(pol_actions_var))   == 1, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  mutate(
    # if no policy selected, we'll add "None selected" as a policy category
    n_pol_eff = ifelse(n_pol == 0, 1L, n_pol),
    # if no barrier selected AND barrier_none is 0 (inconsistent), still treat as "No barriers"
    n_bar_eff = ifelse(n_bar == 0, 1L, n_bar)
  )

# ----- long barriers
df_bar <- df_base %>%
  pivot_longer(all_of(barrier_2hand_var), names_to = "barrier", values_to = "chosen_bar") %>%
  filter(chosen_bar == 1) %>%
  mutate(barrier =  dplyr::recode(barrier, !!!bar_short)) %>%
  select(id, male, ce2_2hand, barrier, weights, n_bar_eff, n_pol_eff, n_pol)

# if a respondent has no barrier selected (should be rare after forcing none logic),
# create "No barriers" row
df_bar_none_fix <- df_base %>%
  filter(n_bar == 0) %>%
  transmute(
    id, male, ce2_2hand,
    barrier = "No barriers",
    weights, n_bar_eff = 1L, n_pol_eff, n_pol
  )

df_bar <- bind_rows(df_bar, df_bar_none_fix)

# ----- long policies
df_pol <- df_base %>%
  pivot_longer(all_of(pol_actions_var), names_to = "policy", values_to = "chosen_pol") %>%
  filter(chosen_pol == 1) %>%
  mutate(policy =  dplyr::recode(policy, !!!pol_short)) %>%
  select(id, policy)

# add "None selected" policy for those with n_pol == 0
df_pol_none <- df_base %>%
  filter(n_pol == 0) %>%
  transmute(id, policy = "None selected")

df_pol <- bind_rows(df_pol, df_pol_none)

# ----- Cartesian product: join barriers × policies by id
df_alluv3 <- df_bar %>%
  inner_join(df_pol, by = "id") %>%
  mutate(
    # split weight across (barriers × policies)
    w_split = weights / (n_bar_eff * n_pol_eff)
  ) %>%
  select(male, ce2_2hand, barrier, policy, w_split)

# sanity check: totals should match population weights
stopifnot(abs(sum(df_alluv3$w_split, na.rm = TRUE) - sum(df_num$weights, na.rm = TRUE)) < 1e-6)

# aggregate to avoid one row per person-product
df_plot3 <- df_alluv3 %>%
  group_by(male, ce2_2hand, barrier, policy) %>%
  summarise(w = sum(w_split, na.rm = TRUE), .groups = "drop")


# order factors (optional but helps readability)
df_plot3 <- df_plot3 %>%
  mutate(
    male = factor(male, levels = c("Female","Male")),
    ce2_2hand = factor(ce2_2hand, levels = c("Never","Rarely","Sometimes","Often"), ordered = TRUE),
    barrier = factor(barrier, levels = c(
      "No barriers",
      "Too expensive",
      "Too much effort",
      "Not available",
      "Peer pressure",
      "Safety/hygiene",
      "Lack of trust"
    )),
    policy = factor(policy, levels = c(
      "Education & training",
      "Invest local services",
      "Repairability labels",
      "Hands-on initiatives",
      "Household incentives",
      "None selected"
    ))
  )

policy_cols <- c(
  "Education & training"    = "#4C78A8",
  "Invest local services"   = "#F58518",
  "Repairability labels"    = "#54A24B",
  "Hands-on initiatives"    = "#E45756",
  "Household incentives"    = "#B279A2",
  "None selected"           = "grey70"
)

ggplot(df_plot3,
       aes(axis1 = ce2_2hand, axis2 = barrier, axis3 = policy, y = w,
           fill = policy, order = male)) +     # fill by policy; stack by male
  geom_alluvium(alpha = 0.75, width = 1/12) +
  geom_stratum(width = 1/12, color = "grey40", fill = "grey90") +
  geom_text(stat = "stratum",
            aes(label = str_wrap(after_stat(stratum), 18)),
            size = 3) +
  scale_x_discrete(limits = c("Second-hand frequency", "Second-hand barriers", "Policy actions"),
                   expand = c(.05, .05)) +
  scale_fill_manual(values = policy_cols, na.translate = FALSE) +
  labs(x = NULL, y = "Weighted population (Σw)", fill = "Policy") +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  ) +
  coord_cartesian(clip = "off")



#########################################################################

prod_char_vars <-  c("prod1_price",     "prod2_eol1"  ,    "prod3_repair"  ,  "prod4_durable"  ,
 "prod5_mantain" ,  "prod6_materials", "prod7_package"  , "prod8_eol2")

# ---- labels for CE frequency ----
ce_labels <- c("0"="Never", "1"="Rarely", "2"="Sometimes", "3"="Often")

# ---- 1) prep: factorize CE vars + male ----
df_alluv6 <- df_num %>%
  transmute(
    male = factor(as.character(male), levels = c("0","1"), labels = c("Female","Male")),
    weights = weights,
    across(all_of(prod_char_vars), ~ factor(as.character(.),
                                    levels = names(ce_labels),
                                    labels = unname(ce_labels),
                                    ordered = TRUE))
  )

# ---- If you want to DROP missing rows (simplest) ----
df_alluv6 <- df_alluv6 %>% filter(if_all(all_of(prod_char_vars),
 ~ !is.na(.)), !is.na(male), !is.na(weights))

# ---- 2) aggregate: one row per (male × ce1..ce6) ----
df_plot6 <- df_alluv6 %>%
  group_by(male, across(all_of(prod_char_vars))) %>%
  summarise(w = sum(weights, na.rm = TRUE), .groups = "drop") %>%
  mutate(male = factor(male, levels = c("Female","Male")))  # controls stacking order if used

# ---- 3) plot: 6 axes ----
node_w <- 0.12  # increase to 0.15–0.20 if you need wider nodes

p <- ggplot(
  df_plot6,
  aes(
    axis1 = prod1_price,
    axis2 = prod2_eol1,
    axis3 = prod3_repair,
    axis4 = prod4_durable,
    axis5 = prod5_mantain,
    axis6 = prod6_materials,
    axis7 = prod7_package,
    axis8 = prod8_eol2,
    y = w,
    fill = male,
    order = male
  )
) +
  geom_alluvium(alpha = 0.7, width = node_w) +
  geom_stratum(width = .3, color = "grey40", fill = "grey90") + #NA
  geom_text(stat = "stratum",
            aes(label = after_stat(stratum)),
            size = 8) +
  scale_x_discrete(
    limits = c("Price", "Recyclability", 
    "Repairability", "Durability", 
    "Maintenance", "Matrials", 
    "Package", "Disassembly"),
    expand = c(.03, .03)
  ) +
  scale_fill_manual(values = c("Female"="#c54a56", "Male"="#2680ca"), na.translate = FALSE) +
  labs(x = NULL, y = "Weighted population (Σw)", fill = "Sex") +
  theme_minimal() +
  theme(
  axis.text.x  = element_text(size = 14, face = "bold"),
   legend.title = element_text(size = 22),
   legend.text  = element_text(size = 20),
  legend.key.size = unit(0.8, "cm")  ,

  axis.title.x = element_text(size = 14) ,
    legend.position = "bottom",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  ) +
  coord_cartesian(clip = "off")

print(p)



#########################################################################

prod_char_vars <- c(
  "prod1_price","prod2_eol1","prod3_repair","prod4_durable",
  "prod5_mantain","prod6_materials","prod7_package","prod8_eol2"
)

ce_labels <- c("0"="Never", "1"="Rarely", "2"="Sometimes", "3"="Often")

# 1) prep
df_alluv6 <- df_num %>%
  transmute(
    ce_circularity_100 = as.numeric(ce_circularity_100),
    weights = as.numeric(weights),
    across(all_of(prod_char_vars),
           ~ factor(as.character(.),
                    levels = names(ce_labels),
                    labels = unname(ce_labels),
                    ordered = TRUE))
  ) %>%
  filter(
    if_all(all_of(prod_char_vars), ~ !is.na(.)),
    !is.na(weights),
    !is.na(ce_circularity_100)
  )

# 2) aggregate: one row per product-profile + weighted mean circularity
df_plot6 <- df_alluv6 %>%
  group_by(across(all_of(prod_char_vars))) %>%
  summarise(
    w = sum(weights, na.rm = TRUE),
    circ = weighted.mean(ce_circularity_100, w = weights, na.rm = TRUE),
    .groups = "drop"
  )

# 3) plot (use circ for fill)
node_w <- 0.12

p <- ggplot(
  df_plot6,
  aes(
    axis1 = prod1_price,
    axis2 = prod2_eol1,
    axis3 = prod3_repair,
    axis4 = prod4_durable,
    axis5 = prod5_mantain,
    axis6 = prod6_materials,
    # axis7 = prod7_package,
    # axis8 = prod8_eol2,
    y = w,
    fill = circ,
    order = circ
  )
) +
  geom_alluvium(alpha = 0.70, width = node_w) +
  geom_stratum(width = 0.30, color = "grey40", fill = "grey90") +
  geom_text(stat = "stratum", aes(label = after_stat(stratum)), size = 6) +
  scale_x_discrete(
    limits = c("Price","Recyclability","Repairability","Durability","Maintenance","Materials"),
    expand = c(.03, .03)
  ) +
  scale_fill_gradient(
    low = "#615e5e",
    high = "#453ae2",
    limits = c(0, 100),
    oob = scales::squish,
    name = "Circularity"
  ) +
  labs(x = NULL, y = "Weighted population (Σw)") +
  theme_minimal() +
  theme(
    axis.text.x = element_text(size = 14, face = "bold"),
    legend.title = element_text(size = 18),
    legend.text = element_text(size = 14),
    legend.key.size = unit(0.6, "cm"),
    legend.position = "bottom",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  ) +
  coord_cartesian(clip = "off")

print(p)


##################################################################


pal3 <- colorRampPalette(c("#c54a56", "#2680ca"))(3)
pal4 <- colorRampPalette(c("#c54a56", "#2680ca"))(4)

pal4_MANUAL <- c("#C54A56" ,"#905C7C" ,"#a0d1e7d0", "#3321d6")

cols3 <- setNames(pal3, c("Low CE","Average CE","High CE"))
cols4 <- setNames(pal4_MANUAL, c("Very low","Low","High","Very high"))

cols4
################################

prod_char_vars <- c(
  "prod1_price","prod2_eol1","prod3_repair","prod4_durable",
  "prod5_mantain","prod6_materials","prod7_package","prod8_eol2"
)

ce_labels <- c("0"="Never", "1"="Rarely", "2"="Sometimes", "3"="Often")

cols4 <- c(
  "Very low"  = "#C54A56",
  "Low"       = "#905C7C",
  "High"      = "#a0d1e7d0",
  "Very high" = "#3321d6"
)

df_alluv <- df_num %>%
  transmute(
    ce_group4 = factor(as.character(ce_group4), levels = names(cols4), ordered = TRUE),
    weights   = as.numeric(weights),
    across(all_of(prod_char_vars), ~ factor(as.character(.),
                                           levels = names(ce_labels),
                                           labels = unname(ce_labels),
                                           ordered = TRUE))
  ) %>%
  filter(!is.na(ce_group4), !is.na(weights),
         if_all(all_of(prod_char_vars), ~ !is.na(.)))

df_plot <- df_alluv %>%
  group_by(ce_group4, across(all_of(prod_char_vars))) %>%
  summarise(w = sum(weights, na.rm = TRUE), .groups = "drop")

node_w <- 0.12

p <- ggplot(
  df_plot,
  aes(
    axis1 = prod1_price,
    axis2 = prod2_eol1,
    axis3 = prod3_repair,
    axis4 = prod4_durable,
    axis5 = prod5_mantain,
    axis6 = prod6_materials,
    axis7 = prod7_package,
    axis8 = prod8_eol2,
    y = w
  )
) +
  # 1) FLOWS FIRST
  geom_alluvium(aes(fill = ce_group4), alpha = 0.70, width = node_w) +

  # 2) STRATA SECOND
  geom_stratum(width = 0.30, color = "grey40", fill = "grey90") +

  # 3) TEXT LAST (ON TOP)
  geom_text(
    stat = "stratum",
    aes(label = after_stat(stratum)),
    size = 8,
    color = "black"
  ) +

  scale_x_discrete(
    limits = c("Price","Recyclability","Repairability","Durability",
               "Maintenance","Materials","Package","Disassembly"),
    expand = c(.03, .03)
  ) +
  scale_fill_manual(values = cols4, name = "Level of Circularity", na.translate = FALSE) +
  labs(x = NULL, y = "Weighted population (Σw)") +
  theme_minimal() +
  theme(
    axis.text.x = element_text(size = 14, face = "bold"),
    legend.position = "bottom",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  ) +
  coord_cartesian(clip = "off")

print(p)


p2 <- p + geom_alluvium(aes(fill = ce_group4), alpha = 0.10, width = node_w)
print(p2)















#################

library(dplyr)
library(tidyr)
library(ggplot2)
library(ggalluvial)
library(stringr)

# CE labels for 0-3 frequency variables
ce_labels <- c("0" = "Never", "1" = "Rarely", "2" = "Sometimes", "3" = "Often")

# --- NEW: Repair barrier dummies
barrier_repair_var <- c(
  "barrier_repair_expensive",
  "barrier_repair_effort",
  "barrier_repair_available",
  "barrier_repair_peer",
  "barrier_repair_secure",
  "barrier_repair_trust",
  "barrier_repair_none"
)

# Policies stay the same
pol_actions_var <- c(
  "pol_action_training",
  "pol_action_invest",
  "pol_action_labels",
  "pol_action_DIY",
  "pol_action_finance-hh"
)

# Short label maps (use '&' not '&amp;')
bar_repair_short <- c(
  "barrier_repair_expensive" = "Cost is too high",
  # your questionnaire has "skills" + "time" but you only have one dummy -> keep it broad
  "barrier_repair_effort"    = "Too much effort / skills / time",
  "barrier_repair_available" = "No repair services nearby",
  "barrier_repair_peer"      = "People I know don’t repair",
  "barrier_repair_secure"    = "Safety / hygiene concerns",
  "barrier_repair_trust"     = "Lack of trust",
  "barrier_repair_none"      = "No barriers"
)

pol_short <- c(
  "pol_action_training"   = "Education & awareness",
  "pol_action_invest"     = "Investments in local businesses",
  "pol_action_labels"     = "Repairability labeling",
  "pol_action_DIY"        = "Hands-on initiatives",
  "pol_action_finance-hh" = "Household financial incentives"
)

policy_cols <- c(
  "Education & awareness"           = "#4C78A8",
  "Investments in local businesses" = "#F58518",
  "Repairability labeling"          = "#54A24B",
  "Hands-on initiatives"            = "#E45756",
  "Household financial incentives"  = "#B279A2",
  "None selected"                   = "grey70"
)

to01 <- function(x) {
  if (is.logical(x)) return(as.integer(x))
  x_chr <- as.character(x)
  dplyr::case_when(
    x_chr %in% c("1","TRUE","True","true","Yes","yes","Y","y")  ~ 1L,
    x_chr %in% c("0","FALSE","False","false","No","no","N","n") ~ 0L,
    is.na(x_chr) ~ NA_integer_,
    TRUE ~ suppressWarnings(as.integer(x_chr))
  )
}

recode_ce4 <- function(x, ce_labels) {
  x_chr <- as.character(x)

  if (all(stats::na.omit(x_chr) %in% names(ce_labels))) {
    return(factor(x_chr, levels = names(ce_labels),
                  labels = unname(ce_labels), ordered = TRUE))
  }
  if (all(stats::na.omit(x_chr) %in% unname(ce_labels))) {
    return(factor(x_chr, levels = unname(ce_labels), ordered = TRUE))
  }

  stop("CE variable has unexpected values: ", paste(head(unique(x_chr), 10), collapse = ", "))
}


plot_ce_barrier_policy_alluvial <- function(
  data,
  id_var      = "id",
  weight_var  = "weights",
  ce_var,                          # e.g., "ce3_repair"
  barrier_vars,                    # e.g., barrier_repair_var
  barrier_labels,                  # e.g., bar_repair_short
  policy_vars  = pol_actions_var,
  policy_labels = pol_short,
  ce_labels    = ce_labels,
  policy_cols  = policy_cols,
  x_titles = c("CE frequency", "Barriers", "Policy actions"),
  node_w = 0.18,
  wrap = 18
) {

  # detect the "none" barrier (assumes exactly one *_none)
  none_bar <- barrier_vars[grepl("_none$", barrier_vars)]
  if (length(none_bar) != 1) stop("Expected exactly one *_none barrier variable. Found: ", paste(none_bar, collapse=", "))

  bar_no_none <- setdiff(barrier_vars, none_bar)

  df_base <- data %>%
    dplyr::select(dplyr::all_of(c(id_var, weight_var, ce_var, barrier_vars, policy_vars))) %>%
    dplyr::mutate(
      # CE 0-3 -> labeled ordered factor
      !!ce_var := recode_ce4(.data[[ce_var]], ce_labels),
      dplyr::across(dplyr::all_of(barrier_vars), to01),
      dplyr::across(dplyr::all_of(policy_vars),  to01)
    ) %>%
    # enforce "none" logic for barriers
    dplyr::mutate(
      !!none_bar := ifelse(is.na(.data[[none_bar]]), 0L, .data[[none_bar]]),
      dplyr::across(dplyr::all_of(bar_no_none), ~ ifelse(.data[[none_bar]] == 1, 0L, .))
    ) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      n_bar = sum(c_across(dplyr::all_of(barrier_vars)) == 1, na.rm = TRUE),
      n_pol = sum(c_across(dplyr::all_of(policy_vars))  == 1, na.rm = TRUE)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      n_bar_eff = ifelse(n_bar == 0, 1L, n_bar),
      n_pol_eff = ifelse(n_pol == 0, 1L, n_pol)
    )

  # Long barriers
  df_bar <- df_base %>%
    tidyr::pivot_longer(dplyr::all_of(barrier_vars), names_to = "barrier", values_to = "chosen_bar") %>%
    dplyr::filter(chosen_bar == 1) %>%
    dplyr::mutate(
      barrier = dplyr::recode(barrier, !!!barrier_labels, .default = barrier)
    ) %>%
    dplyr::select(
      id = dplyr::all_of(id_var),
      ce = dplyr::all_of(ce_var),
      barrier,
      w = dplyr::all_of(weight_var),
      n_bar_eff, n_pol_eff, n_bar
    )

  # If literally nothing selected as barrier (rare), force a "No barriers"
  df_bar_none <- df_base %>%
    dplyr::filter(n_bar == 0) %>%
    dplyr::transmute(
      id = .data[[id_var]],
      ce = .data[[ce_var]],
      barrier = "No barriers",
      w = .data[[weight_var]],
      n_bar_eff = 1L,
      n_pol_eff = .data$n_pol_eff,
      n_bar = 0L
    )

  df_bar <- dplyr::bind_rows(df_bar, df_bar_none)

  # Long policies
  df_pol <- df_base %>%
    tidyr::pivot_longer(dplyr::all_of(policy_vars), names_to = "policy", values_to = "chosen_pol") %>%
    dplyr::filter(chosen_pol == 1) %>%
    dplyr::mutate(
      policy = dplyr::recode(policy, !!!policy_labels, .default = policy)
    ) %>%
    dplyr::select(id = dplyr::all_of(id_var), policy)

  df_pol_none <- df_base %>%
    dplyr::filter(n_pol == 0) %>%
    dplyr::transmute(id = .data[[id_var]], policy = "None selected")

  df_pol <- dplyr::bind_rows(df_pol, df_pol_none)

  # Join barrier × policy and split weights across both multi-responses
  df_alluv <- df_bar %>%
    dplyr::inner_join(df_pol, by = "id") %>%
    dplyr::mutate(w_split = w / (n_bar_eff * n_pol_eff)) %>%
    dplyr::select(ce, barrier, policy, w_split)

  # sanity check: totals match Σweights
  stopifnot(abs(sum(df_alluv$w_split, na.rm = TRUE) - sum(df_base[[weight_var]], na.rm = TRUE)) < 1e-6)

  # Aggregate flows
  df_plot <- df_alluv %>%
    dplyr::group_by(ce, barrier, policy) %>%
    dplyr::summarise(w = sum(w_split, na.rm = TRUE), .groups = "drop")

  # factor ordering (keep only existing levels)
  ce_levels <- unname(ce_labels)

  barrier_levels <- unique(df_plot$barrier)
  # optional: put "No barriers" first if present
  barrier_levels <- c(intersect("No barriers", barrier_levels),
                      setdiff(barrier_levels, "No barriers"))

  policy_levels <- unique(df_plot$policy)
  # ensure "None selected" last if present
  policy_levels <- c(setdiff(policy_levels, "None selected"),
                     intersect("None selected", policy_levels))

  df_plot <- df_plot %>%
    dplyr::mutate(
      ce      = factor(ce, levels = ce_levels, ordered = TRUE),
      barrier = factor(barrier, levels = barrier_levels),
      policy  = factor(policy, levels = policy_levels)
    )

  # colors: keep only matching
  policy_cols2 <- policy_cols[names(policy_cols) %in% levels(df_plot$policy)]

  p <- ggplot(df_plot,
              aes(axis1 = ce, axis2 = barrier, axis3 = policy, y = w,
                  fill = policy, order = policy)) +
    ggalluvial::geom_alluvium(alpha = 0.75, width = node_w) +
    ggalluvial::geom_stratum(width = node_w, color = "grey40", fill = "grey90") +
    ggplot2::geom_text(stat = "stratum",
                       aes(label = stringr::str_wrap(after_stat(stratum), wrap)),
                       size = 3) +
    ggplot2::scale_x_discrete(limits = x_titles, expand = c(.05, .05)) +
    ggplot2::scale_fill_manual(values = policy_cols2, drop = FALSE, na.translate = FALSE)  +
    ggplot2::labs(x = NULL, y = "Weighted population (Σw)", fill = "Policy") +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "bottom") +
    ggplot2::coord_cartesian(clip = "off")

  list(data = df_plot, plot = p)
}

res_repair <- plot_ce_barrier_policy_alluvial(
  data = df_num,
  ce_var = "ce3_repair",
  barrier_vars = barrier_repair_var,
  barrier_labels = bar_repair_short,
  policy_vars = pol_actions_var,
  policy_labels = pol_short,
  x_titles = c("Repair frequency", "Repair barriers", "Policy actions"),
  node_w = 0.18,
  wrap = 18
)

print(res_repair$plot)
