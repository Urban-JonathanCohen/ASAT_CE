

##############################
##### PROFILES
################################


# 1) Pick the indicators used to DEFINE profiles (categorical)
sec_vars <- c("male","age","edu","job","kids_13","sec_home_owner","sec_social_net","sec_income")

# 2) Prepare data for poLCA:
#    poLCA wants integer categories 1..K for each indicator
lca_df <- df_reg %>%
  select(all_of(sec_vars), weights) %>%
  mutate(across(all_of(sec_vars), ~ as.integer(as.factor(.)))) %>%
  filter(if_all(all_of(sec_vars), ~ !is.na(.)))  # simplest: complete cases

# 3) LCA formula: indicators only (no covariates)
f_lca <- as.formula(paste0("cbind(", paste(sec_vars, collapse=", "), ") ~ 1"))

# 4) Fit multiple K and pick by BIC
set.seed(123)
fits <- lapply(2:7, function(K) {
  poLCA(f_lca, data=lca_df, nclass=K,
        weights=lca_df$weights,  # case weights
        nrep=30, maxiter=5000, verbose=FALSE)
})
names(fits) <- paste0("K", 2:7)

BICs <- sapply(fits, `[[`, "bic")
BICs
best <- fits[[ which.min(BICs) ]]
best$nclass
