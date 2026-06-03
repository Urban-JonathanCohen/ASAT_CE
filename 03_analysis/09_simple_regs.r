# -------------------------
# Inputs
# -------------------------
ce_vars <- c("ce1_reduce","ce2_2hand","ce3_repair","ce4_share","ce5_donate","ce6_recycle")
ce_dummies_vars <- c('dummy_ce1', 'dummy_ce2', 'dummy_ce3', 'dummy_ce4', 'dummy_ce5', 'dummy_ce6')

norm_pred <- c("norm1_enviro","norm2_waste","norm3_climate","norm4_lifestyle","norm5_minimalist_neg")
att_pred  <- c("att1_need","att2_2hand","att3_value_neg","att4_care","att5_donate")
pbc_pred  <- c("pbc_sustainability","pbc_durability")
prod_char_vars

barrier_vars1 <- c("barrier_2hand_expensive", "barrier_2hand_effort" ,   "barrier_2hand_available",
 "barrier_2hand_peer" ,     "barrier_2hand_secure" ,   "barrier_2hand_trust")

barrier_vars2 <- c(
"barrier_repair_expensive", "barrier_repair_effort" ,   "barrier_repair_available",
"barrier_repair_peer"  ,    "barrier_repair_secure"  ,  "barrier_repair_trust"  )  

barrier_vars3 <- c(
"barrier_recycle_expensive", "barrier_recycle_effort"   , "barrier_recycle_time" ,    
 "barrier_recycle_available", "barrier_recycle_trust")


motiv_vars1 <- c(
  "motiv_2hand_cheap", #It's convenient
  "motiv_2hand_easy", # It's easy and convenient
  "motiv_2hand_enviro", # They contribute to a more sustainable environment
  "motiv_2hand_social", #  It allows me to socialize with other people
  "motiv_2hand_peer" # People I know buy used products
)

motiv_vars2 <- c(
  "motiv_repair_convinient",     #It's convenient
  "motiv_repair_easy",      #oIt's easy and convenient
  "motiv_repair_enviro",   #o	I contribute to a more sustainable environment
  "motiv_repair_social",   #o	It allows me to socialize with other people
  "motiv_repair_peer"        #People I know repair or have repaired used items
   )  

motiv_vars3 <- c(
   "motiv_recycle_cheap", 
"motiv_recycle_easy", 
"motiv_recycle_enviro", 
"motiv_recycle_social",  "motiv_recycle_peer"        
)







out_dir <- "05_results/blocks"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# -------------------------
# Run the 3 block tables (ordered logit)
# -------------------------
run_ordinal_models(
  model_name = "Ordered logit (svyolr): Norms block across CE behaviors",
  outcomes   = ce_vars,
  predictors = norm_pred,
  data       = df_reg,              # or df_num, but you used df_reg originally
  folder     = out_dir,
  file       = "08A_olr_norms.html"
)

run_ordinal_models(
  model_name = "Ordered logit (svyolr): Attitudes block across CE behaviors",
  outcomes   = ce_vars,
  predictors = att_pred,
  data       = df_reg,
  folder     = out_dir,
  file       = "08A_olr_attitudes.html"
)

run_ordinal_models(
  model_name = "Ordered logit (svyolr): PBC block across CE behaviors",
  outcomes   = ce_vars,
  predictors = pbc_pred,
  data       = df_reg,
  folder     = out_dir,
  file       = "08A_olr_pbc.html"
)


run_ordinal_models(
  model_name = "Ordered logit (svyolr): PBC block across CE behaviors",
  outcomes   = ce_vars,
  predictors = prod_char_vars,
  data       = df_reg,
  folder     = out_dir,
  file       = "08A_olr_pbc_full.html"
)

run_ordinal_models(
  model_name = "Ordered logit (svyolr): barrier 2hand block across CE behaviors",
  outcomes   = ce_vars,
  predictors = barrier_vars1,
  data       = df_reg,
  folder     = out_dir,
  file       = "08A_olr_barrier2hand.html"
)

run_ordinal_models(
  model_name = "Ordered logit (svyolr): barrier 2hand block across CE behaviors",
  outcomes   = ce_vars,
  predictors = barrier_vars2,
  data       = df_reg,
  folder     = out_dir,
  file       = "08A_olr_barrierrepair.html"
)

run_ordinal_models(
  model_name = "Ordered logit (svyolr): barrier 2hand block across CE behaviors",
  outcomes   = ce_vars,
  predictors = barrier_vars3,
  data       = df_reg,
  folder     = out_dir,
  file       = "08A_olr_barrierrecycle.html"
)

barrier_vars_best <- c("barrier_2hand_effort" ,   "barrier_2hand_secure" ,   "barrier_2hand_trust",
"barrier_repair_effort" ,   "barrier_repair_available", "barrier_repair_trust" ,
 "barrier_recycle_effort"   , "barrier_recycle_time" ,    "barrier_recycle_available", "barrier_recycle_trust")



run_ordinal_models(
  model_name = "Ordered logit (svyolr): barrier best block across CE behaviors",
  outcomes   = ce_vars,
  predictors = barrier_vars_best,
  data       = df_reg,
  folder     = out_dir,
  file       = "08A_olr_barrier_best.html"
)




run_ordinal_models(
  model_name = "Ordered logit (svyolr): motiv best block across CE behaviors",
  outcomes   = ce_vars,
  predictors = motiv_vars1,
  data       = df_reg,
  folder     = out_dir,
  file       = "08A_olr_motiv_1.html"
)




run_ordinal_models(
  model_name = "Ordered logit (svyolr): motiv best block across CE behaviors",
  outcomes   = ce_vars,
  predictors = motiv_vars2,
  data       = df_reg,
  folder     = out_dir,
  file       = "08A_olr_motiv_2.html"
)




run_ordinal_models(
  model_name = "Ordered logit (svyolr): motiv best block across CE behaviors",
  outcomes   = ce_vars,
  predictors = motiv_vars3,
  data       = df_reg,
  folder     = out_dir,
  file       = "08A_olr_motiv_3.html"
)


####################

ce_cont_vars <- c("ce_overall", "CE_factor1", "CE_factor2", "CE_fa_index", "ce_circularity_100")


run_cont_models <- function(
  model_name,
  outcomes,
  predictors,
  data = df_num,
  weights_var = "weights",
  file,
  folder = "."
) {

  suppressPackageStartupMessages({
    library(dplyr)
    library(survey)
    library(modelsummary)
  })

  # ---- 0) Validate + output path ----
  stopifnot(is.character(folder), length(folder) == 1, nzchar(folder))
  stopifnot(is.character(file),   length(file)   == 1, nzchar(file))
  if (!grepl("\\.html?$", file, ignore.case = TRUE)) file <- paste0(file, ".html")
  dir.create(folder, showWarnings = FALSE, recursive = TRUE)
  output_path <- normalizePath(file.path(folder, file), mustWork = FALSE)
  message("Saving table to: ", output_path)

  # ---- 1) Checks ----
  must_exist <- unique(c(outcomes, predictors, weights_var))
  missing <- setdiff(must_exist, names(data))
  if (length(missing) > 0) stop("Missing columns in data: ", paste(missing, collapse = ", "))

  # ---- 2) Coerce outcomes to numeric (robust) ----
  df <- data
  for (y in outcomes) df[[y]] <- suppressWarnings(as.numeric(as.character(df[[y]])))

  # ---- 3) Survey design ----
  des <- svydesign(ids = ~1, weights = as.formula(paste0("~", weights_var)), data = df)

  # ---- 4) Fit svyglm models ----
  make_formula <- function(y) as.formula(paste0(y, " ~ ", paste(predictors, collapse = " + ")))

  models <- lapply(outcomes, function(y) {
    fml <- make_formula(y)
    m <- svyglm(formula = fml, design = des, family = gaussian())
    m$call$formula <- fml
    m
  })
  names(models) <- outcomes

  # ---- 5) GOF helpers (manual; stable) ----
  weighted_R2 <- function(model) {
    w <- tryCatch(weights(model), error = function(e) NULL)
    y <- tryCatch(model.response(model.frame(model)), error = function(e) NULL)
    f <- tryCatch(fitted(model), error = function(e) NULL)
    if (is.null(w) || is.null(y) || is.null(f)) return(NA_real_)

    ybar <- sum(w * y) / sum(w)
    sst  <- sum(w * (y - ybar)^2)
    sse  <- sum(w * (y - f)^2)
    if (!is.finite(sst) || sst <= 0) return(NA_real_)
    1 - (sse / sst)
  }

  # design-based global Wald F (all slopes jointly; excludes intercept)
  gof_one <- function(m) {
    n_sample   <- NROW(m$fitted.values)
    n_weighted <- round(sum(weights(des)), 0)

    b <- coef(m)
    b <- b[!names(b) %in% "(Intercept)"]
    df2 <- survey::degf(des)

    if (length(b) == 0) {
      return(c(n_sample, n_weighted, NA, paste0(NA, ", ", df2), NA, sprintf("%.3f", weighted_R2(m))))
    }

    V <- vcov(m)
    V <- V[names(b), names(b), drop = FALSE]
    Vinv <- tryCatch(solve(V), error = function(e) NULL)
    df1 <- length(b)

    if (is.null(Vinv)) {
      return(c(n_sample, n_weighted, NA, paste0(df1, ", ", df2), NA, sprintf("%.3f", weighted_R2(m))))
    }

    W <- as.numeric(t(b) %*% Vinv %*% b)
    Fval <- W / df1
    pval <- pf(Fval, df1 = df1, df2 = df2, lower.tail = FALSE)

    c(
      n_sample,
      n_weighted,
      sprintf("%.2f", Fval),
      paste0(df1, ", ", df2),
      format.pval(pval, digits = 3, eps = 1e-16),
      sprintf("%.3f", weighted_R2(m))
    )
  }

  gof_mat <- do.call(cbind, lapply(models, gof_one))
  gof_rows <- data.frame(
    term = c("N (sample)", "N (weighted, Σw)", "Global F (Wald)", "Global df", "Global p-value", "R² (weighted)"),
    gof_mat,
    stringsAsFactors = FALSE
  )
  colnames(gof_rows)[-1] <- names(models)

  # ---- 6) Write HTML (no modelsummary GOF extraction; we add ours) ----
  modelsummary(
    models,
    estimate  = "{estimate}{stars}",
    statistic = "({std.error})",
    stars     = c("*"=.05,"**"=.01,"***"=.001),
    gof_omit  = ".*",
    add_rows  = gof_rows,
    output    = output_path,
    title     = model_name,
    notes     = c(
      "Survey-weighted linear models (svyglm, Gaussian).",
      "Design-based standard errors.",
      "GOF: Wald-type global F computed from coef/vcov; Σw is sum of survey weights; R² is weighted."
    )
  )

  invisible(models)
}

# =========================================================
# RUN: extended continuous outcomes (3 tables)
# =========================================================

ce_cont_vars <- c("ce_overall", "CE_factor1", "CE_factor2", "CE_fa_index", "ce_circularity_100")

# safety: no duplicates + columns exist
stopifnot(anyDuplicated(ce_cont_vars) == 0)
stopifnot(all(ce_cont_vars %in% names(df_num)))

out_dir <- "05_results/blocks"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

run_cont_models(
  model_name = "Linear (svyglm): Norms block across continuous circularity outcomes",
  outcomes   = ce_cont_vars,
  predictors = norm_pred,
  data       = df_num,
  folder     = out_dir,
  file       = "08B_glm_norms.html"
)

run_cont_models(
  model_name = "Linear (svyglm): Attitudes block across continuous circularity outcomes",
  outcomes   = ce_cont_vars,
  predictors = att_pred,
  data       = df_num,
  folder     = out_dir,
  file       = "08B_glm_attitudes.html"
)

run_cont_models(
  model_name = "Linear (svyglm): PBC block across continuous circularity outcomes",
  outcomes   = ce_cont_vars,
  predictors = pbc_pred,
  data       = df_num,
  folder     = out_dir,
  file       = "08B_glm_pbc.html"
)

run_cont_models(
  model_name = "Linear (svyglm): PBC block across continuous circularity outcomes",
  outcomes   = ce_cont_vars,
  predictors = prod_char_vars,
  data       = df_num,
  folder     = out_dir,
  file       = "08B_glm_pbc_full.html"
)



run_cont_models(
  model_name = "Linear (svyglm): barrier1 block across continuous circularity outcomes",
  outcomes   = ce_cont_vars,
  predictors = barrier_vars1,
  data       = df_num,
  folder     = out_dir,
  file       = "08B_glm_barr1.html"
)



run_cont_models(
  model_name = "Linear (svyglm): barrier 2block across continuous circularity outcomes",
  outcomes   = ce_cont_vars,
  predictors = barrier_vars2,
  data       = df_num,
  folder     = out_dir,
  file       = "08B_glm_barr2.html"
)


run_cont_models(
  model_name = "Linear (svyglm): barrier 3block across continuous circularity outcomes",
  outcomes   = ce_cont_vars,
  predictors = barrier_vars3,
  data       = df_num,
  folder     = out_dir,
  file       = "08B_glm_barr3.html"
)


run_cont_models(
  model_name = "Linear (svyglm): barrier best across continuous circularity outcomes",
  outcomes   = ce_cont_vars,
  predictors = barrier_vars_best,
  data       = df_num,
  folder     = out_dir,
  file       = "08B_glm_barr_best.html"
)


barrier_vars_best2 <- c("barrier_2hand_effort" ,   "barrier_2hand_secure" ,   "barrier_2hand_trust",
   "barrier_repair_available", "barrier_repair_trust" ,
 "barrier_recycle_effort"   ,  "barrier_recycle_available")



ce_cont_vars <- c("ce_overall", "ce_circularity_100")


run_cont_models(
  model_name = "Linear (svyglm): barrier best across continuous circularity outcomes",
  outcomes   = ce_cont_vars,
  predictors = barrier_vars_best2,
  data       = df_num,
  folder     = out_dir,
  file       = "08B_glm_barr_best2.html"
)



#######################################################################

# -------------------------
# SOCIO-ECONOMIC BLOCK
# -------------------------
soc_eco_vars2 <- c(
  "male", "age", "urban", "edu2", "job", "know2", "kids_13",
  "sec_home_owner", "sec_social_net", "sec_income"
)

# Outcomes
ce_vars <- c("ce1_reduce","ce2_2hand","ce3_repair","ce4_share","ce5_donate","ce6_recycle")

# Extended continuous outcomes (as you confirmed)
ce_cont_vars <- c("ce_overall", "CE_factor1", "CE_factor2", "CE_fa_index", "ce_circularity_100")

# Output folder
out_dir <- "05_results/blocks"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# -------------------------
# SAFETY CHECKS
# -------------------------
stopifnot(exists("run_ordinal_models"))
stopifnot(exists("run_cont_models"))

# Choose the data source for the socio-economic block
# Preferred: df_reg (because edu2/know2 are created there)
data_sec <- df_reg

missing_sec <- setdiff(c(ce_vars, ce_cont_vars, soc_eco_vars2, "weights"), names(data_sec))
if (length(missing_sec) > 0) {
  stop("Missing columns in data_sec (df_reg): ", paste(missing_sec, collapse = ", "))
}

stopifnot(anyDuplicated(ce_cont_vars) == 0)

# -------------------------
# 1) ORDERED LOGIT TABLE (svyolr) — socio-economic block
# -------------------------
run_ordinal_models(
  model_name = "Ordered logit (svyolr): Socio-economic block across CE behaviors",
  outcomes   = ce_vars,
  predictors = soc_eco_vars2,
  data       = data_sec,
  folder     = out_dir,
  file       = "08A_olr_soc_eco.html"
)

# -------------------------
# 2) CONTINUOUS REGRESSION TABLE (svyglm Gaussian) — socio-economic block
# -------------------------
# This suppresses the harmless logLik warnings (svyglm is not ML).
suppressWarnings(
  run_cont_models(
    model_name = "Linear models (svyglm): Socio-economic block across continuous circularity outcomes",
    outcomes   = ce_cont_vars,
    predictors = soc_eco_vars2,
    data       = data_sec,
    folder     = out_dir,
    file       = "08B_glm_soc_eco.html"
  )
)

message("DONE  Saved:\n",
        file.path(out_dir, "08A_olr_soc_eco.html"), "\n",
        file.path(out_dir, "08B_glm_soc_eco.html"))










#######################################################################

# -------------------------
# SOCIO-ECONOMIC BLOCK - clean 
# -------------------------


soc_eco_keep <- c("male","age","urban","edu2","know2","kids_13")
# Outcomes
ce_vars <- c("ce1_reduce","ce2_2hand","ce3_repair","ce4_share","ce5_donate","ce6_recycle")

# Extended continuous outcomes (as you confirmed)
ce_cont_vars <- c("ce_overall", "CE_factor1", "CE_factor2", "CE_fa_index", "ce_circularity_100")

# Output folder
out_dir <- "05_results/blocks"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# -------------------------
# SAFETY CHECKS
# -------------------------
stopifnot(exists("run_ordinal_models"))
stopifnot(exists("run_cont_models"))

# Choose the data source for the socio-economic block
# Preferred: df_reg (because edu2/know2 are created there)
data_sec <- df_reg

missing_sec <- setdiff(c(ce_vars, ce_cont_vars, soc_eco_keep, "weights"), names(data_sec))
if (length(missing_sec) > 0) {
  stop("Missing columns in data_sec (df_reg): ", paste(missing_sec, collapse = ", "))
}

stopifnot(anyDuplicated(ce_cont_vars) == 0)

# -------------------------
# 1) ORDERED LOGIT TABLE (svyolr) — socio-economic block
# -------------------------
run_ordinal_models(
  model_name = "Ordered logit (svyolr): Socio-economic block across CE behaviors",
  outcomes   = ce_vars,
  predictors = soc_eco_keep,
  data       = data_sec,
  folder     = out_dir,
  file       = "08A_olr_soc_eco2.html"
)

# -------------------------
# 2) CONTINUOUS REGRESSION TABLE (svyglm Gaussian) — socio-economic block
# -------------------------
# This suppresses the harmless logLik warnings (svyglm is not ML).
suppressWarnings(
  run_cont_models(
    model_name = "Linear models (svyglm): Socio-economic block across continuous circularity outcomes",
    outcomes   = ce_cont_vars,
    predictors = soc_eco_keep,
    data       = data_sec,
    folder     = out_dir,
    file       = "08B_glm_soc_eco2.html"
  )
)

message("DONE  Saved:\n",
        file.path(out_dir, "08A_olr_soc_eco2.html"), "\n",
        file.path(out_dir, "08B_glm_soc_eco2.html"))






