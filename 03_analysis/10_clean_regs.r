


soc_eco_vars2 <- c(  "male", "age", "urban", "edu2", "job", "know2", "kids_13",
  "sec_home_owner", "sec_social_net", "sec_income") 
norm_pred <- c("norm1_enviro","norm2_waste","norm3_climate","norm4_lifestyle","norm5_minimalist_neg")
att_pred  <- c("att1_need","att2_2hand","att3_value_neg","att4_care","att5_donate")
pbc_pred  <- c("pbc_sustainability","pbc_durability")


soc_eco_keep <- c("male","age","urban","edu2","know2","kids_13")


model_ols_1 <- ce_overall ~ male + age_50 + know2 + kids_13 + urban


model_ols_2 <- ce_circularity_100 ~ male + age_50 + know2 + kids_13 + urban

barrier_vars_best
# =========================================================
# RUN: extended continuous outcomes (3 tables)
# =========================================================

ce_cont_vars <- c("ce_overall", "ce_circularity_100")

# safety: no duplicates + columns exist


out_dir <- "05_results/blocks"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

run_cont_models(
  model_name = "Linear (svyglm): Norms block across continuous circularity outcomes",
  outcomes   = ce_cont_vars,
  predictors = c('male',   'kids_13',
   'norm2_waste', 'norm4_lifestyle',
   'pbc_sustainability','pbc_durability', 'att3_value_neg'),
  data       = df_num,
  folder     = out_dir,
  file       = "glm_clean_1.html"
)




barrier_vars_best2 <- c("barrier_2hand_effort" ,   "barrier_2hand_secure" ,   "barrier_2hand_trust",
   "barrier_repair_available", "barrier_repair_trust" ,
 "barrier_recycle_effort"   ,  "barrier_recycle_available")



run_cont_models(
  model_name = "Linear (svyglm): circularity outcomes",
  outcomes   = ce_cont_vars,
  predictors = c('male',   'kids_13',
   'norm2_waste', 
   'pbc_sustainability','pbc_durability', 'att3_value_neg', 

  "barrier_2hand_effort" ,   "barrier_2hand_secure" ,   
 "barrier_recycle_effort"   ,  "barrier_recycle_available"),
  data       = df_num,
  folder     = out_dir,
  file       = "glm_clean_2.html"
)


run_cont_models(
  model_name = "Linear (svyglm): Norms block across continuous circularity outcomes",
  outcomes   = ce_cont_vars,
  predictors = c('male' , 'age_50' , 'edu2','know2' , 'kids_13' , 'urban',
    'pbc_sustainability','pbc_durability',
    'att3_value_neg'),
  data       = df_num,
  folder     = out_dir,
  file       = "glm_clean_3.html"
)



    


run_cont_models_diag <- function(
  model_name,
  outcomes,
  predictors,
  data = df_num,
  weights_var = "weights",
  file,
  folder = ".",
  run_diagnostics = TRUE
) {

  suppressPackageStartupMessages({
    library(dplyr)
    library(survey)
    library(modelsummary)
    library(car)
  })

  # ---- 0) Validate + output path ----
  if (!grepl("\\.html?$", file, ignore.case = TRUE)) file <- paste0(file, ".html")
  dir.create(folder, showWarnings = FALSE, recursive = TRUE)
  output_path <- normalizePath(file.path(folder, file), mustWork = FALSE)

  message("Saving table to: ", output_path)

  # ---- 1) Checks ----
  must_exist <- unique(c(outcomes, predictors, weights_var))
  missing <- setdiff(must_exist, names(data))
  if (length(missing) > 0) stop("Missing columns in data: ", paste(missing, collapse = ", "))

  # ---- 2) Coerce outcomes ----
  df <- data
  for (y in outcomes) df[[y]] <- suppressWarnings(as.numeric(as.character(df[[y]])))

  # ---- 3) Survey design ----
  des <- svydesign(ids = ~1, weights = as.formula(paste0("~", weights_var)), data = df)

  # ---- 4) Fit models ----
  make_formula <- function(y) as.formula(paste0(y, " ~ ", paste(predictors, collapse = " + ")))

  models <- lapply(outcomes, function(y) {
    fml <- make_formula(y)
    m <- svyglm(formula = fml, design = des, family = gaussian())
    m$call$formula <- fml
    m
  })
  names(models) <- outcomes

  # -----------------------------
  # ✅ DIAGNOSTICS BLOCK
  # -----------------------------
  diagnostics <- list()

  if (run_diagnostics) {
    cat("\n================ DIAGNOSTICS ================\n")

    for (y in outcomes) {
      cat("\n--- Outcome:", y, "---\n")

      fml <- make_formula(y)

      # Unweighted model (for diagnostics)
      lm_mod <- lm(fml, data = df)

      # ---- VIF ----
      vif_vals <- car::vif(lm_mod)
      cat("\nVIF:\n")
      print(round(vif_vals, 2))

      # ---- Correlation ----
      X <- model.matrix(lm_mod)[, -1]
      cor_mat <- cor(X, use = "pairwise.complete.obs")

      high_cor <- which(abs(cor_mat) > 0.8 & abs(cor_mat) < 1, arr.ind = TRUE)

      if (nrow(high_cor) > 0) {
        cat("\n⚠️ High correlations (>0.8):\n")
        print(high_cor)
      } else {
        cat("\n✅ No problematic correlations\n")
      }

      # ---- Condition number ----
      kappa_val <- kappa(X)
      cat("\nKappa:", round(kappa_val, 2), "\n")

      # ---- Compare weighted vs unweighted ----
      svy_mod <- models[[y]]

      coef_compare <- cbind(
        svy = coef(svy_mod),
        lm  = coef(lm_mod)
      )

      cat("\nCoefficient comparison (svy vs lm):\n")
      print(round(coef_compare, 3))

      diagnostics[[y]] <- list(
        vif = vif_vals,
        kappa = kappa_val,
        cor = cor_mat,
        coef_compare = coef_compare
      )
    }

    # ---- Weight diagnostics (global) ----
    w <- weights(des)
    ratio <- max(w, na.rm = TRUE) / median(w, na.rm = TRUE)

    cat("\n--- Weight diagnostics ---\n")
    print(summary(w))
    cat("Max/Median ratio:", round(ratio, 2), "\n")

    if (ratio > 20) {
      cat("⚠️ Highly skewed weights\n")
    } else if (ratio > 10) {
      cat("⚠️ Moderate skew\n")
    } else {
      cat("✅ Weights look fine\n")
    }

    diagnostics$weights <- list(summary = summary(w), ratio = ratio)
  }

  # -----------------------------
  # GOF (your original code unchanged)
  # -----------------------------
  weighted_R2 <- function(model) {
    w <- weights(model)
    y <- model.response(model.frame(model))
    f <- fitted(model)
    ybar <- sum(w * y) / sum(w)
    sst <- sum(w * (y - ybar)^2)
    sse <- sum(w * (y - f)^2)
    1 - (sse / sst)
  }

  gof_one <- function(m) {
    n_sample <- NROW(m$fitted.values)
    n_weighted <- round(sum(weights(des)), 0)

    b <- coef(m)
    b <- b[names(b) != "(Intercept)"]

    df2 <- survey::degf(des)

    V <- vcov(m)[names(b), names(b)]
    df1 <- length(b)

    W <- as.numeric(t(b) %*% solve(V) %*% b)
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
    gof_mat
  )
  colnames(gof_rows)[-1] <- names(models)

  # ---- Output table ----
  modelsummary(
    models,
    estimate = "{estimate}{stars}",
    statistic = "({std.error})",
    stars = c("*"=.05,"**"=.01,"***"=.001),
    gof_omit = ".*",
    add_rows = gof_rows,
    output = output_path,
    title = model_name
  )

  return(list(
    models = models,
    diagnostics = diagnostics
  ))
}



run_cont_models(
  model_name = "Linear (svyglm): circularity outcomes",
  outcomes   = ce_cont_vars,
  predictors = c(
    'male','kids_13',
    'norm2_waste',
    'pbc_sustainability','pbc_durability',
    'att3_value_neg',
    "barrier_2hand_effort",
    "barrier_2hand_secure",
    "barrier_recycle_effort",
    "barrier_recycle_available"
  ),
  data   = df_num,
  folder = out_dir,
  file   = "glm_clean_diag.html"
)
 

library(survey)
library(car)

# design (same as your function)
des <- svydesign(ids = ~1, weights = ~weights, data = df_num)

# weighted model
m_svy <- svyglm(
  ce_overall ~ male + kids_13 +
    norm2_waste +
    pbc_sustainability + pbc_durability +
    att3_value_neg +
    barrier_2hand_effort + barrier_2hand_secure +
    barrier_recycle_effort + barrier_recycle_available,
  design = des
)

# unweighted model (for diagnostics!)
m_lm <- lm(
  ce_overall ~ male + kids_13 +
    norm2_waste +
    pbc_sustainability + pbc_durability +
    att3_value_neg +
    barrier_2hand_effort + barrier_2hand_secure +
    barrier_recycle_effort + barrier_recycle_available,
  data = df_num
)


vif(m_lm)

summary(weights(des))
max(weights(des)) / median(weights(des))

cbind(
  svy = coef(m_svy),
  lm  = coef(m_lm)
)

plot(m_lm)


# results from survey-weighted linear regression models predicting circular economy behavior 
# (ce_overall and ce_circularity_100). All models are estimated using design-based standard 
# errors and population weights.
# Across both outcome measures, the models are highly statistically significant (Wald F ≈ 46–47, p < 0.001) 
# and explain a substantial proportion of variance (weighted R² ≈ 0.31–0.32). The consistency of coefficient 
# signs and magnitudes across both dependent variables indicates robust findings that are not sensitive to 
# outcome scaling.
# Perceived behavioral control (PBC) emerges as a central driver of circular behavior. Both pbc_durability 
# and pbc_sustainability display strong positive associations with circularity outcomes, with durability-related 
# control showing the largest effect sizes. Similarly, attitudinal evaluations (att3_value_neg) and perceived 
# social norms regarding waste (norm2_waste) are positively and significantly associated with circular practices.
# Household structure also plays a role: respondents with children (kids_13) report significantly higher 
# levels of circular behavior. In contrast, gender differences are observed, with male respondents exhibiting 
# lower levels of circular engagement.
# Perceived barriers consistently reduce circular behavior. Effort-related and trust-related barriers 
# to second-hand consumption, as well as effort and availability constraints in recycling, all show 
# significant negative associations. Among these, availability barriers in recycling and security concerns 
# in second-hand markets display particularly strong effects, highlighting the importance of reducing 
# practical friction in circular systems.

# A series of diagnostic tests were conducted to assess model validity and potential over-specification.
# First, multicollinearity is negligible, with all variance inflation factors (VIFs) falling between 1.01 and 
# 1.35, well below conventional thresholds. This indicates that the included predictors capture distinct constructs 
# and do not exhibit problematic redundancy.
# Second, survey weights are well-behaved, with a maximum-to-median ratio of 1.44, suggesting no undue influence
# from heavily weighted observations.
# Third, robustness to weighting was confirmed by comparing weighted (svyglm) and unweighted (lm) estimates. C
# oefficient signs and magnitudes are highly consistent across specifications, indicating that results 
# are not driven by the weighting scheme.
# Finally, inspection of residuals did not reveal systematic deviations from linear model assumptions.




#################################################################################
#### probits
###########


run_multiple_ordinal_models <- function(
  model_list,
  data = df_reg,
  weights_var = "weights",
  base_folder = "05_results/probits",
  outcome_levels = c("Never","Rarely","Sometimes","Often")
) {

  dir.create(base_folder, recursive = TRUE, showWarnings = FALSE)

  results <- list()

  for (name in names(model_list)) {

    cat("\n=====================================\n")
    cat("Running model:", name, "\n")
    cat("=====================================\n")

    spec <- model_list[[name]]

    outcome    <- spec$outcome
    predictors <- spec$predictors

    file_name <- paste0(name, ".html")

    # Run YOUR existing function
    res <- run_ordinal_models(
      model_name = paste("Ordinal model:", name),
      outcomes   = outcome,
      predictors = predictors,
      data       = data,
      weights_var = weights_var,
      folder     = base_folder,
      file       = file_name,
      outcome_levels = outcome_levels
    )

    results[[name]] <- res
  }

  return(invisible(results))
}


run_ordinal_models_full <- function(
  model_list,
  data,
  weights_var = "weights",
  base_folder = "05_results/probits",
  outcome_levels = c("Never","Rarely","Sometimes","Often")
) {

  suppressPackageStartupMessages({
    library(dplyr)
    library(survey)
    library(modelsummary)
    library(car)
    library(MASS)
  })

  dir.create(base_folder, recursive = TRUE, showWarnings = FALSE)

  all_models <- list()
  gof_list <- list()

  make_outcome_ordered <- function(x) {
    ordered(as.integer(x), levels = 0:3, labels = outcome_levels)
  }

  df <- data
  df[[weights_var]] <- as.numeric(df[[weights_var]])

  des <- svydesign(ids = ~1, weights = as.formula(paste0("~", weights_var)), data = df)

  for (name in names(model_list)) {

    cat("\n====", name, "====\n")

    outcome <- model_list[[name]]$outcome
    predictors <- model_list[[name]]$predictors

    df[[outcome]] <- make_outcome_ordered(df[[outcome]])

    fml <- as.formula(paste(outcome, "~", paste(predictors, collapse = " + ")))

    # ✅ model
    m_svy <- svyolr(fml, design = des)
    all_models[[name]] <- m_svy

    # -----------------------------
    # ✅ DIAGNOSTICS
    # -----------------------------
    y_num <- as.numeric(df[[outcome]])
    m_lm <- lm(as.formula(paste("y_num ~", paste(predictors, collapse = " + "))), data = df)

    vif_vals <- car::vif(m_lm)
    max_vif <- if (is.matrix(vif_vals)) max(vif_vals[, ncol(vif_vals)]) else max(vif_vals)

    X <- model.matrix(m_lm)[, -1]
    kappa_val <- kappa(X)

    cat("Max VIF:", round(max_vif,2), "| Kappa:", round(kappa_val,2), "\n")

    # -----------------------------
    # ✅ GOF: pseudo R²
    # -----------------------------
    m_null <- svyolr(as.formula(paste(outcome, "~ 1")), design = des)
    pseudo_r2 <- 1 - (m_svy$deviance / m_null$deviance)

    # -----------------------------
    # ✅ GOF: Wald F (NEW)
    # -----------------------------
    b <- coef(m_svy)
    b <- b[!grepl("\\|", names(b))]

    V <- vcov(m_svy)[names(b), names(b), drop = FALSE]

    df1 <- length(b)
    df2 <- survey::degf(des)

    W <- as.numeric(t(b) %*% solve(V) %*% b)
    Fval <- W / df1
    pval <- pf(Fval, df1, df2, lower.tail = FALSE)

    cat("Pseudo R2:", round(pseudo_r2,3),
        "| Wald F:", round(Fval,2),
        "| p:", format.pval(pval, digits=3), "\n")

    # -----------------------------
    # ✅ ROBUSTNESS
    # -----------------------------
    m_unw <- polr(fml, data = df, Hess = TRUE)

    coef_svy <- coef(m_svy)
    coef_unw <- coef(m_unw)

    common <- intersect(names(coef_svy), names(coef_unw))
    mean_diff <- mean(abs(coef_svy[common] - coef_unw[common]), na.rm = TRUE)

    cat("Robustness:", round(mean_diff,3), "\n")

    # ✅ store ALL GOF
    gof_list[[name]] <- list(
      F = Fval,
      df = paste0(df1, ", ", df2),
      p  = format.pval(pval, digits=3),
      r2 = pseudo_r2
    )

    # -----------------------------
    # SAVE individual
    # -----------------------------
    modelsummary(
      list(name = m_svy),
      estimate = "{estimate}{stars}",
      statistic = "({std.error})",
      coef_omit = "\\|",
      stars = c("*"=.05,"**"=.01,"***"=.001),
      output = file.path(base_folder, paste0(name, ".html")),
      title = name,
      notes = paste0(
        "R²=", round(pseudo_r2,3),
        " | F=", round(Fval,2),
        " | p=", format.pval(pval, digits=3),
        " | Robust=", round(mean_diff,3)
      )
    )
  }

  # -----------------------------
  # ✅ COMPARISON TABLE (FIXED)
  # -----------------------------
  gof_mat <- do.call(cbind, lapply(gof_list, function(x) {
    c(
      sprintf("%.2f", x$F),
      x$df,
      x$p,
      sprintf("%.3f", x$r2)
    )
  }))

  gof_rows <- data.frame(
    term = c("Global F (Wald)", "Global df", "Global p-value", "Pseudo R²"),
    gof_mat,
    stringsAsFactors = FALSE
  )

  colnames(gof_rows)[-1] <- names(gof_list)

  modelsummary(
    all_models,
    estimate = "{estimate}{stars}",
    statistic = "({std.error})",
    coef_omit = "\\|",
    stars = c("*"=.05,"**"=.01,"***"=.001),
    gof_omit = ".*",
    add_rows = gof_rows,   # ✅ KEY
    output = file.path(base_folder, "MODEL_COMPARISON.html"),
    title = "Model comparison"
  )
  return(invisible(all_models))

}
##################################################

run_odds_models <- function(
  models,
  folder = "05_results/probits",
  file = "MODEL_ODDS.html"
) {

  suppressPackageStartupMessages({
    library(modelsummary)
  })

  # transform coefficients → odds ratios
  tidy_or <- function(model) {
    est <- coef(model)
    se  <- sqrt(diag(vcov(model)))

    df <- data.frame(
      term = names(est),
      OR   = exp(est),
      SE   = se
    )

    df
  }

  # build list with exponentiated models
  models_or <- lapply(models, function(m) {
    m_or <- m
    m_or$coefficients <- exp(coef(m))  # key step
    m_or
  })


  modelsummary(
    models,
    exponentiate = TRUE,   # ✅ KEY FIX
    estimate  = "{estimate}{stars}",
    statistic = "({std.error})",
    coef_omit = "\\|",
    stars = c("*"=.05,"**"=.01,"***"=.001),
    output = file.path(folder, "MODEL_ODDS.html"),
    title = "Ordered logit (odds ratios)",
    notes = "Odds ratios reported (exp(coef))"
  )

  

}




#################
ce_vars <- c("ce1_reduce","ce2_2hand","ce3_repair","ce4_share","ce5_donate","ce6_recycle")



soc_eco_vars2 <- c(  "male", "age", "urban", "edu2", "job", "know2", "kids_13",
  "sec_home_owner", "sec_social_net", "sec_income") 
norm_pred <- c("norm1_enviro","norm2_waste","norm3_climate","norm4_lifestyle","norm5_minimalist_neg")
att_pred  <- c("att1_need","att2_2hand","att3_value_neg","att4_care","att5_donate")
pbc_pred  <- c("pbc_sustainability","pbc_durability")


soc_eco_keep <- c("male","age","urban","edu2","know2","kids_13")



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

#######################################################################


model_list <- list(

  ce1 = list(
    outcome = "ce1_reduce",
    predictors = c(
      "male", "age", "edu2", "urban", "kids_13", "norm2_waste" , 'norm4_lifestyle',
      "norm5_minimalist_neg",
      "pbc_sustainability", "pbc_durability"
    )
  ),

  ce2 = list(
    outcome = "ce2_2hand",
    predictors = c(
      "male", "age", "edu2", "urban", "kids_13", "norm2_waste" ,
      "norm4_lifestyle", "norm5_minimalist_neg",
      "pbc_sustainability", "pbc_durability"
    )
  ),
  
  ce3 = list(
    outcome = "ce3_repair",
    predictors = c(
      "male", "age", "edu2", "urban", "kids_13",
      "norm2_waste" , "norm4_lifestyle", "norm5_minimalist_neg",
      "pbc_sustainability", "pbc_durability"
    )
  ),

  ce4 = list(
    outcome = "ce4_share",
    predictors = c(
      "male", "age", "edu2", "urban", "kids_13",
      "norm2_waste","norm4_lifestyle", "norm5_minimalist_neg",
      "pbc_sustainability", "pbc_durability"
    )
  ),

  ce5 = list(
    outcome = "ce5_donate",
    predictors = c(
      "male", "age", "edu2", "urban", "kids_13",
      "norm2_waste","norm4_lifestyle", "norm5_minimalist_neg",
      "pbc_sustainability", "pbc_durability"
        )
  ),

  ce6 = list(
    outcome = "ce6_recycle",
    predictors = c(
      "male", "age", "edu2", "urban", "kids_13",
      "norm2_waste","norm4_lifestyle", "norm5_minimalist_neg",
      "pbc_sustainability", "pbc_durability"
  )

)

)

run_multiple_ordinal_models(
  model_list = model_list,
  base_folder = "05_results/probits_basic",
  data = df_reg
)




res <- run_ordinal_models_full(
  model_list = model_list,
  
  base_folder = "05_results/probits_basic",
  data = df_reg
)



mods <- run_ordinal_models_full(model_list, df_reg,
  
  base_folder = "05_results/probits_basic")

run_odds_models(mods, folder = "05_results/probits_basic")



# 1. Extract ORs manually (IMPORTANT)
# ======================================
extract_or_olr <- function(model, model_name) {

  coefs <- coef(model)
  vc <- vcov(model)

  se <- sqrt(diag(vc))

  df <- data.frame(
    term = names(coefs),
    estimate = coefs,
    se = se
  ) %>%
    dplyr::filter(!grepl("\\|", term))  # remove intercept thresholds

  df <- df %>%
    dplyr::mutate(
      OR = exp(estimate),
      CI_low = exp(estimate - 1.96 * se),
      CI_high = exp(estimate + 1.96 * se),
      model = model_name
    )

  return(df)
}

# ======================================
# 2. Combine all models
# ======================================
df_plot <- bind_rows(
  lapply(names(mods), function(n) {
    extract_or_olr(mods[[n]], n)
  })
)

# ======================================
# 3. Rename models (important)
# ======================================
df_plot$model <- dplyr::recode(df_plot$model,
  ce1 ="Reduce",
  ce2 = "Second hand",
  ce3 = "Repair",
  ce4 = "Share",
  ce5 = "Donate",
  ce6 = "Upcycle"
)

# ======================================
# 4. Clean variable labels
# ======================================
df_plot <- df_plot %>%
  mutate(
    label = case_when(

      term == "maleMale" ~ "Gender (Male ==1)",

      term == "age40 & 59" ~ "Age 40-59",
      term == "age60 & 80" ~ "Age 60-80",

      term == "edu2High+" ~ "High education",
      term == "urbanUrban" ~ "Urban",

      term == "kids_13Children <13" ~ "Kids",

      term == "norm2_waste" ~ "Waste sort norm",
      term == "norm4_lifestyle" ~ "Lifestyle norm",
      term == "norm5_minimalist_neg" ~ "Minimalist norm",

      term == "pbc_sustainability" ~ "Environmental product",
      term == "pbc_durability" ~ "Durable product",

      TRUE ~ term
    )
  )

# ======================================
# 5. Order variables (same across models)
# ======================================
df_plot$label <- factor(df_plot$label,
  levels = rev(unique(df_plot$label))
)


df_plot$model <- factor(df_plot$model,
  levels = c(
    "Reduce",
    "Second hand",
    "Repair",
    "Share",
    "Donate",
    "Upcycle"
  )
)


# ======================================
# 6. Plot (ONE LINE PER VARIABLE)
# ======================================
ggplot(df_plot, aes(x = OR, y = label, color = model)) +

  geom_vline(xintercept = 1, linetype = "dashed") +

  geom_errorbarh(
    aes(xmin = CI_low, xmax = CI_high),
    height = 0.2,
    position = position_dodge(width = 0.6)
  ) +

  geom_point(
    size = 3,
    position = position_dodge(width = 0.6)
  ) +

  scale_x_log10() +

  scale_color_manual(values = c(
    "Reduce" = "#0e10ac",
    "Second hand" = "#29abc2",
    "Repair" = "#9e1b72",
    "Share" = "#b3a670",
    "Donate" = "#29e798",
    "Upcycle" = "#32a61e"
  )) +

  theme_bw(base_size = 14) +
  theme(
    panel.grid.minor = element_blank(),
    axis.text.y = element_text(size = 13),
    strip.text = element_text(size = 14, face = "bold"),
    legend.position = "bottom",
    plot.title = element_text(size = 16, face = "bold")
  ) +

  labs(
    x = "Proportional odds ratio (log scale)",
    y = "",
    color = "",
    title = "Determinants across circular behaviours"
  )




############
ggplot(df_plot, aes(x = OR, y = label)) +

  geom_vline(xintercept = 1, linetype = "dashed") +

  geom_errorbarh(
    aes(xmin = CI_low, xmax = CI_high),
    height = 0.2,
    color = "gray50"
  ) +

  geom_point(
    aes(color = model),
    size = 3
  ) +

  scale_x_log10() +

  facet_wrap(~model, scales = "free_y") +

  scale_color_manual(values = c(
    "Reduce" = "#0e10ac",
    "Second hand" = "#070a0a",
    "Repair" = "#9e1b72",
    "Share" = "#db8652",
    "Donate" = "#0c922c",
    "Upcycle" = "#491ea6"
  )) +

  theme_bw(base_size = 14) +
  theme(
    panel.grid.minor = element_blank(),
    axis.text.y = element_text(size = 13),
    strip.text = element_text(size = 14, face = "bold"),
    legend.position = "none",   # ✅ legend not needed now
    plot.title = element_text(size = 16, face = "bold")
  ) +

  labs(
    x = "Proportional odds ratio (log scale)",
    y = "",
    color = "",
    title = "Determinants across circular behaviours"
  )


###############################################
library(dplyr)
library(ggplot2)
library(scales)

# -----------------------------
# 1. Significance
# -----------------------------
df_plot <- df_plot %>%
  mutate(
    z = estimate / se,
    p.value = 2 * pnorm(-abs(z)),
    sig = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      TRUE ~ ""
    ),
    significant = p.value < 0.05
  )

# -----------------------------
# 2. Colors
# -----------------------------
base_colors <- c(
  "Reduce"      = "#0e10ac",
  "Second hand" = "#070a0a",
  "Repair"      = "#9e1b72",
  "Share"       = "#db8652",
  "Donate"      = "#0c922c",
  "Upcycle"     = "#491ea6"
)

light_colors <- scales::alpha(base_colors, 0.4)

df_plot <- df_plot %>%
  mutate(color_group = paste(model, significant))

color_map <- c()
for (m in names(base_colors)) {
  color_map[paste(m, TRUE)]  <- base_colors[m]
  color_map[paste(m, FALSE)] <- light_colors[m]
}

# -----------------------------
# 3. Keep your original label order
# -----------------------------
label_order <- unique(df_plot$label)

model_order <- c(
  "Reduce",
  "Second hand",
  "Repair",
  "Share",
  "Donate",
  "Upcycle"
)

df_plot$model <- factor(df_plot$model, levels = model_order)

# -----------------------------
# 4. Build starred labels
# -----------------------------
df_plot <- df_plot %>%
  mutate(label_star = paste0(label, sig))

# -----------------------------
# 5. Create facet-specific y variable
# -----------------------------
# This preserves order within each facet/model
y_levels <- unlist(lapply(model_order, function(m) {
  subdat <- df_plot %>% filter(model == m)

  unlist(lapply(label_order, function(lbl) {
    vals <- unique(subdat$label_star[subdat$label == lbl])
    paste(m, vals, sep = "___")
  }))
}))

df_plot <- df_plot %>%
  mutate(y_facet = paste(model, label_star, sep = "___"),
         y_facet = factor(y_facet, levels = rev(y_levels)))

# -----------------------------
# 6. Plot
# -----------------------------
ggplot(df_plot, aes(x = OR, y = y_facet)) +

  geom_vline(xintercept = 1, linetype = "dashed") +

  geom_errorbarh(
    aes(xmin = CI_low, xmax = CI_high),
    height = 0.2,
    color = "gray50"
  ) +

  geom_point(
    aes(color = color_group),
    size = 3
  ) +

  scale_x_log10() +

  facet_wrap(~model, scales = "free_y") +

  scale_y_discrete(
    labels = function(x) sub("^.*?___", "", x)
  ) +

  scale_color_manual(values = color_map) +

  theme_bw(base_size = 14) +
  theme(
    panel.grid.minor = element_blank(),
    axis.text.y = element_text(size = 13),
    strip.text = element_text(size = 14, face = "bold"),
    legend.position = "none",
    plot.title = element_text(size = 16, face = "bold"))




######################################################################################
model_list <- list(

  ce1 = list(
    outcome = "ce1_reduce",
    predictors = c(
      "male", "age", "edu2", "urban", "kids_13", "norm2_waste" , 'norm4_lifestyle',
      "norm5_minimalist_neg",
      "pbc_sustainability", "pbc_durability"
    )
  ),

  ce2 = list(
    outcome = "ce2_2hand",
    predictors = c(
      "male", "age", "edu2", "urban", "kids_13", "norm2_waste" ,
      "norm4_lifestyle", "norm5_minimalist_neg",
      "pbc_sustainability", "pbc_durability",
      "barrier_2hand_effort",
      "barrier_2hand_available",
      "barrier_2hand_secure",
      "barrier_2hand_trust"
    )
  ),
  
  ce3 = list(
    outcome = "ce3_repair",
    predictors = c(
      "male", "age", "edu2", "urban", "kids_13",
      "norm2_waste" , "norm4_lifestyle", "norm5_minimalist_neg",
      "pbc_sustainability", "pbc_durability",
      "barrier_repair_effort" , 
        "barrier_repair_available",      
        "barrier_repair_peer", 
           "barrier_repair_trust"
    )
  ),

  ce4 = list(
    outcome = "ce4_share",
    predictors = c(
      "male", "age", "edu2", "urban", "kids_13",
      "norm2_waste","norm4_lifestyle", "norm5_minimalist_neg",
      "pbc_sustainability", "pbc_durability"
    )
  ),

  ce5 = list(
    outcome = "ce5_donate",
    predictors = c(
      "male", "age", "edu2", "urban", "kids_13",
      "norm2_waste","norm4_lifestyle", "norm5_minimalist_neg",
      "pbc_sustainability", "pbc_durability"
        )
  ),

  ce6 = list(
    outcome = "ce6_recycle",
    predictors = c(
      "male", "age", "edu2", "urban", "kids_13",
      "norm2_waste","norm4_lifestyle", "norm5_minimalist_neg",
      "pbc_sustainability", "pbc_durability",
      "barrier_recycle_effort"   , "barrier_recycle_time" 
    )
  )

)



run_multiple_ordinal_models(
  model_list = model_list,
  data = df_reg
)



###################


res <- run_ordinal_models_full(
  model_list = model_list,
  data = df_reg
)


mods <- run_ordinal_models_full(model_list, df_reg)




run_odds_models(mods)



# Diagnostic checks indicate no evidence of problematic multicollinearity. 
# Pairwise correlations remain below conventional thresholds, and condition indices fall within 
# acceptable ranges, with only one model showing moderate collinearity. Survey weights are well-behaved
#  (max/median ratio = 1.44), suggesting no undue influence from highly weighted observations


# “Multicollinearity diagnostics were conducted using auxiliary linear regressions on the set of predictors,
# as is standard practice for nonlinear models. Results indicate no evidence of problematic collinearity, 
# with all variance inflation factors well below conventional thresholds.”
# https://doi.org/10.1007/s11135-006-9018-6
# https://doi.org/10.7551/mitpress/9780262232586.001.0001

# Diagnostic checks indicate no evidence of problematic multicollinearity. 
# Variance inflation factors (VIFs) remain very low across all model specifications (all < 1.30), 
# well below conventional thresholds. Pairwise correlations do not exceed standard cutoffs, suggesting 
# that included predictors capture distinct conceptual dimensions.
# Condition indices are within acceptable ranges for most models, with one specification (ce3) showing 
# moderately elevated values, likely reflecting the inclusion of multiple theoretically related constructs. 
# However, given the absence of high VIFs or strong pairwise correlations, this does not indicate a substantive 
# collinearity concern.
# Survey weights are well-behaved, with a maximum-to-median ratio of 1.44, indicating no undue influence 
# from heavily weighted observations. Overall, the models are stable, well-specified, and robust to potential 
# estimation concerns.



# All six models are statistically well-specified and exhibit excellent diagnostic properties. 
# Multicollinearity is negligible (all VIFs ≈ 1.2–1.3), indicating that predictors capture distinct
# conceptual dimensions. Condition numbers are within acceptable ranges (≈ 24–26), suggesting no structural
# issues in model estimation. Model fit is moderate across specifications, with pseudo R² values ranging from 
# 0.06 to 0.13, which is typical for individual-level behavioural models.

# Six separate ordered regression models were estimated for different circular economy behaviours. 
# Diagnostic tests indicate excellent model quality across all specifications, with no evidence of multicollinearity
# and well-behaved predictors. Model fit is moderate but meaningful, with pseudo R² values ranging from 0.06 to 0.13,
# consistent with behavioural research.
# Substantial variation emerges across behaviours. Repair-related practices are most strongly explained by the model, 
# followed by second-hand and reduction behaviours, suggesting that these are closely tied to attitudes, norms, 
# and perceived capabilities. In contrast, recycling and other routine behaviours exhibit lower explanatory power, 
# indicating a greater role for contextual and infrastructural factors. Overall, the results highlight that circular
# economy behaviours are not homogeneous, and their determinants vary systematically across domains.

# The explanatory power of the models varies notably across circular economy behaviours. 
# Repair activities are most strongly explained by the model, suggesting that these behaviours are 
# closely linked to perceived behavioural control, social norms, and practical barriers. Similarly, second-hand 
# consumption and reduction-oriented behaviours show relatively high explanatory power, indicating that they are 
# structured by both social influence and individual capabilities.
# In contrast, recycling and climate-related behaviours exhibit more moderate explanatory power, suggesting a greater
# role for contextual or infrastructural factors beyond individual-level determinants. Finally, one behavioural
# domain shows comparatively weak explanatory power, indicating that certain everyday circular practices may be 
# more habitual or situational and less responsive to attitudinal or normative drivers.
# Overall, these findings highlight that circular economy behaviours differ substantially in their underlying 
# mechanisms, and that psychological models such as the theory of planned behaviour are more effective in explaining
# some behavioural domains than others.



# All models are statistically significant based on Wald tests of joint significance (F ≈ 12–16, p < 0.001). 
# Diagnostic checks indicate no evidence of multicollinearity, with variance inflation factors close to unity 
# and acceptable condition indices across all specifications. Model fit is moderate, with pseudo R² values ranging 
# from 0.06 to 0.13, consistent with expectations for individual-level behavioural models.
# Explanatory power varies across behaviours, with repair-related practices showing the highest fit, followed by 
# second-hand and reduction behaviours. Recycling and other routine practices exhibit lower explanatory power, 
# suggesting a greater influence of contextual or situational factors. Robustness checks comparing weighted and 
# unweighted estimates indicate broadly consistent results across specifications.

###########################################################





######################################################################################
model_list <- list(

  ce2 = list(
    outcome = "ce2_2hand",
    predictors = c(
      "male", "age", "edu2", "urban", "kids_13", "norm2_waste" ,
      "norm4_lifestyle", "norm5_minimalist_neg",
      "pbc_sustainability", "pbc_durability",
      "motiv_2hand_cheap", #It's convenient
  "motiv_2hand_easy", # It's easy and convenient
  "motiv_2hand_enviro", # They contribute to a more sustainable environment
  "motiv_2hand_social"
    )
  ),
  
  ce3 = list(
    outcome = "ce3_repair",
    predictors = c(
      "male", "age", "edu2", "urban", "kids_13",
      "norm2_waste" , "norm4_lifestyle", "norm5_minimalist_neg",
      "pbc_sustainability", "pbc_durability",
        "motiv_repair_enviro",   #o	I contribute to a more sustainable environment
  "motiv_repair_social"   #o	It allows me to socialize with other peop
    )
  ),

  ce6 = list(
    outcome = "ce6_recycle",
    predictors = c(
      "male", "age", "edu2", "urban", "kids_13",
      "norm2_waste","norm4_lifestyle", "norm5_minimalist_neg",
      "pbc_sustainability", "pbc_durability",
        "motiv_recycle_enviro",   #o	I contribute to a more sustainable environment
  "motiv_recycle_social"   #o	It allows me to socialize with other people
    )
  )

)



run_multiple_ordinal_models(
  model_list = model_list,
  
  base_folder = "05_results/probits_motiv",
  data = df_reg
)



res <- run_ordinal_models_full(
  model_list = model_list,
  
  base_folder = "05_results/probits_motiv",
  data = df_reg
)




mods <- run_ordinal_models_full(model_list, df_reg,

  base_folder = "05_results/probits_motiv")

run_odds_models(mods, 
  folder = "05_results/probits_motiv")






#####################################################################################

run_binary_models <- function(
  model_name,
  outcomes,
  predictors,
  data,
  weights_var = "weights",
  file,
  folder = "."
) {

  suppressPackageStartupMessages({
    library(survey)
    library(modelsummary)
  })

  # ---- 0) Validate & output path ----
  stopifnot(is.character(folder), length(folder) == 1, nzchar(folder))
  stopifnot(is.character(file),   length(file)   == 1, nzchar(file))
  if (!grepl("\\.html?$", file, ignore.case = TRUE)) file <- paste0(file, ".html")

  dir.create(folder, showWarnings = FALSE, recursive = TRUE)
  output_path <- normalizePath(file.path(folder, file), mustWork = FALSE)
  message("Saving table to: ", output_path)

  # ---- 1) Checks ----
  must_exist <- unique(c(outcomes, predictors, weights_var))
  missing <- setdiff(must_exist, names(data))
  if (length(missing) > 0) {
    stop("Missing columns in data: ", paste(missing, collapse = ", "))
  }

  # ---- 2) Coerce outcomes to binary 0/1 robustly ----
  as_binary01 <- function(x) {
    if (is.logical(x)) return(as.numeric(x))

    if (is.factor(x)) x <- as.character(x)
    if (is.character(x)) {
      xl <- tolower(trimws(x))
      if (all(na.omit(xl) %in% c("0","1"))) return(as.numeric(xl))
      if (all(na.omit(xl) %in% c("yes","no"))) return(ifelse(xl=="yes", 1, ifelse(xl=="no", 0, NA)))
      if (all(na.omit(xl) %in% c("y","n"))) return(ifelse(xl=="y", 1, ifelse(xl=="n", 0, NA)))
      suppressWarnings(xn <- as.numeric(xl))
      return(xn)
    }

    if (is.numeric(x) || is.integer(x)) return(as.numeric(x))

    stop("Unsupported binary outcome type.")
  }

  df <- data
  for (y in outcomes) {
    df[[y]] <- as_binary01(df[[y]])
    vals <- unique(na.omit(df[[y]]))
    if (!all(vals %in% c(0, 1))) {
      stop("Outcome '", y, "' is not binary 0/1. Found values: ", paste(head(vals, 20), collapse = ", "))
    }
  }

  # ---- 3) Survey design ----
  des <- svydesign(ids = ~1, weights = as.formula(paste0("~", weights_var)), data = df)

  # ---- 4) Fit svyglm (binary logit) models ----
  make_formula <- function(y) as.formula(paste0(y, " ~ ", paste(predictors, collapse = " + ")))

  models <- lapply(outcomes, function(y) {
    fml <- make_formula(y)
    m <- svyglm(formula = fml, design = des, family = quasibinomial())
    m$call$formula <- fml
    m
  })
  names(models) <- outcomes

  # ---- 5) GOF helpers ----
  pseudoR2_dev <- function(m, yname) {
    m0 <- svyglm(as.formula(paste0(yname, " ~ 1")), design = des, family = quasibinomial())
    1 - (deviance(m) / deviance(m0))
  }

  gof_one <- function(m, yname) {
    n_sample   <- NROW(m$fitted.values)
    n_weighted <- round(sum(weights(des)), 0)

    b <- coef(m)
    b_slopes <- b[!names(b) %in% "(Intercept)"]
    df2 <- survey::degf(des)

    # Wald F for all slopes jointly
    if (length(b_slopes) == 0) {
      return(c(n_sample, n_weighted, NA, paste0(NA, ", ", df2), NA, sprintf("%.3f", pseudoR2_dev(m, yname))))
    }

    V <- vcov(m)
    V <- V[names(b_slopes), names(b_slopes), drop = FALSE]
    Vinv <- tryCatch(solve(V), error = function(e) NULL)
    df1 <- length(b_slopes)

    if (is.null(Vinv)) {
      return(c(n_sample, n_weighted, NA, paste0(df1, ", ", df2), NA, sprintf("%.3f", pseudoR2_dev(m, yname))))
    }

    W <- as.numeric(t(b_slopes) %*% Vinv %*% b_slopes)
    Fval <- W / df1
    pval <- pf(Fval, df1 = df1, df2 = df2, lower.tail = FALSE)

    c(
      n_sample,
      n_weighted,
      sprintf("%.2f", Fval),
      paste0(df1, ", ", df2),
      format.pval(pval, digits = 3, eps = 1e-16),
      sprintf("%.3f", pseudoR2_dev(m, yname))
    )
  }

  gof_mat <- do.call(cbind, lapply(names(models), function(y) gof_one(models[[y]], y)))
  gof_rows <- data.frame(
    term = c("N (sample)", "N (weighted, Σw)", "Global F (Wald)", "Global df", "Global p-value", "Pseudo R² (deviance)"),
    gof_mat,
    stringsAsFactors = FALSE
  )
  colnames(gof_rows)[-1] <- names(models)

  # ---- 6) Write HTML ----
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
      "Survey-weighted binary logit models (svyglm, quasibinomial).",
      "Design-based standard errors.",
      "GOF: Wald-type global F computed from coef/vcov; Σw is sum of survey weights; Pseudo R² is deviance-based vs intercept-only."
    )
  )

  invisible(models)
}


####################################
run_binary_models_full <- function(
  model_list,
  data,
  weights_var = "weights",
  base_folder = "05_results/probits_basic_dummies"
) {

  suppressPackageStartupMessages({
    library(survey)
    library(modelsummary)
    library(car)
  })

  dir.create(base_folder, recursive = TRUE, showWarnings = FALSE)

  # -----------------------------
  # Helpers
  # -----------------------------
  as_binary01 <- function(x) {
    if (is.null(x)) return(NULL)
    if (is.logical(x)) return(as.numeric(x))
    if (is.factor(x)) x <- as.character(x)

    if (is.character(x)) {
      xl <- tolower(trimws(x))
      if (all(na.omit(xl) %in% c("0","1"))) return(as.numeric(xl))
      if (all(na.omit(xl) %in% c("yes","no"))) return(ifelse(xl=="yes", 1, ifelse(xl=="no", 0, NA)))
      suppressWarnings(xn <- as.numeric(xl))
      return(xn)
    }

    if (is.numeric(x) || is.integer(x)) return(as.numeric(x))
    stop("Unsupported binary outcome type.")
  }

  # deviance-based pseudo R² vs null model
  pseudoR2_dev <- function(m, yname, des) {
    m0 <- svyglm(as.formula(paste0(yname, " ~ 1")),
                 design = des,
                 family = quasibinomial(),
                 control = glm.control(maxit = 50))
    1 - (deviance(m) / deviance(m0))
  }

  # global Wald F for all slopes
  wald_global <- function(m, des) {
    b <- coef(m)
    b <- b[names(b) != "(Intercept)"]

    df2 <- survey::degf(des)
    if (length(b) == 0) return(list(F = NA, df = paste0(NA, ", ", df2), p = NA))

    V <- vcov(m)[names(b), names(b), drop = FALSE]
    Vinv <- tryCatch(solve(V), error = function(e) NULL)

    df1 <- length(b)
    if (is.null(Vinv)) return(list(F = NA, df = paste0(df1, ", ", df2), p = NA))

    W <- as.numeric(t(b) %*% Vinv %*% b)
    Fval <- W / df1
    pval <- pf(Fval, df1 = df1, df2 = df2, lower.tail = FALSE)

    list(F = Fval, df = paste0(df1, ", ", df2), p = pval)
  }

  # -----------------------------
  # Prep data + survey design
  # -----------------------------
  df <- data
  if (!weights_var %in% names(df)) stop("weights_var not found: ", weights_var)
  df[[weights_var]] <- as.numeric(df[[weights_var]])

  des <- svydesign(ids = ~1,
                   weights = as.formula(paste0("~", weights_var)),
                   data = df)

  # -----------------------------
  # Fit models + save individual tables
  # -----------------------------
  all_models <- list()
  gof_list <- list()

  for (name in names(model_list)) {

    cat("\n====", name, "====\n")

    outcome    <- model_list[[name]]$outcome
    predictors <- model_list[[name]]$predictors

    if (!outcome %in% names(df)) {
      stop("Outcome not found in data: ", outcome,
           "\n(You likely forgot to create dummy variables.)")
    }

    # coerce to 0/1
    df[[outcome]] <- as_binary01(df[[outcome]])
    vals <- unique(na.omit(df[[outcome]]))
    if (!all(vals %in% c(0, 1))) stop("Outcome ", outcome, " is not binary 0/1. Found: ", paste(vals, collapse = ", "))
    if (length(vals) < 2) stop("Outcome ", outcome, " has no variation (all 0 or all 1).")

    # keep design synced (important)
    des$variables[[outcome]] <- df[[outcome]]

    fml <- as.formula(paste(outcome, "~", paste(predictors, collapse = " + ")))

    # main model (survey-weighted binary logit)
    m_svy <- svyglm(fml, design = des, family = quasibinomial(),
                    control = glm.control(maxit = 50))
    all_models[[name]] <- m_svy

    # diagnostics (predictor structure only)
    m_lm <- lm(fml, data = df)
    vif_vals <- car::vif(m_lm)
    max_vif  <- if (is.matrix(vif_vals)) max(vif_vals[, ncol(vif_vals)], na.rm = TRUE) else max(vif_vals, na.rm = TRUE)
    kappa_val <- kappa(model.matrix(m_lm)[, -1, drop = FALSE])

    # GOF
    pseudo_r2 <- pseudoR2_dev(m_svy, outcome, des)
    wald <- wald_global(m_svy, des)

    n_sample   <- NROW(m_svy$fitted.values)
    n_weighted <- round(sum(weights(des)), 0)

    cat("Max VIF:", round(max_vif, 2),
        "| Kappa:", round(kappa_val, 2),
        "| Pseudo R2:", round(pseudo_r2, 3),
        "| Wald F:", round(wald$F, 2),
        "| p:", format.pval(wald$p, digits = 3, eps = 1e-16), "\n")

    gof_list[[name]] <- list(
      N      = n_sample,
      WN     = n_weighted,
      F      = wald$F,
      df     = wald$df,
      p      = wald$p,
      r2     = pseudo_r2
    )

    # individual HTML
    modelsummary(
      list(name = m_svy),
      estimate  = "{estimate}{stars}",
      statistic = "({std.error})",
      stars     = c("*"=.05,"**"=.01,"***"=.001),
      output    = file.path(base_folder, paste0(name, ".html")),
      title     = paste("Binary logit model:", name),
      notes     = paste0(
        "N=", n_sample,
        " | Σw=", n_weighted,
        " | Pseudo R²=", round(pseudo_r2, 3),
        " | Wald F=", round(wald$F, 2),
        " | p=", format.pval(wald$p, digits = 3, eps = 1e-16)
      )
    )
  }

  # -----------------------------
  # Comparison HTML (side-by-side) + GOF rows
  # -----------------------------
  gof_mat <- do.call(cbind, lapply(gof_list, function(x) {
    c(
      as.character(x$N),
      as.character(x$WN),
      sprintf("%.2f", x$F),
      x$df,
      format.pval(x$p, digits = 3, eps = 1e-16),
      sprintf("%.3f", x$r2)
    )
  }))

  gof_rows <- data.frame(
    term = c("N (sample)", "N (weighted, Σw)", "Global F (Wald)", "Global df", "Global p-value", "Pseudo R² (deviance)"),
    gof_mat,
    stringsAsFactors = FALSE
  )
  colnames(gof_rows)[-1] <- names(gof_list)

  modelsummary(
    all_models,
    estimate  = "{estimate}{stars}",
    statistic = "({std.error})",
    stars     = c("*"=.05,"**"=.01,"***"=.001),
    gof_omit  = ".*",
    add_rows  = gof_rows,
    output    = file.path(base_folder, "MODEL_COMPARISON.html"),
    title     = "Binary model comparison",
    notes     = c(
      "Survey-weighted binary logit models (svyglm, quasibinomial).",
      "Design-based standard errors.",
      "GOF: Wald-type global F from coef/vcov; Σw is sum of survey weights; Pseudo R² is deviance-based vs intercept-only."
    )
  )

  return(invisible(all_models))
}



################################################



model_list <- list(

  ce1 = list(
    outcome = "dummy_ce1",
    predictors = c(
      "male", "age", "edu2", "urban", "kids_13","sec_home_owner", "norm2_waste" , 'norm4_lifestyle',
      "norm5_minimalist_neg",
      "pbc_sustainability", "pbc_durability"
    )
  ),

  ce2 = list(
    outcome = "dummy_ce2",
    predictors = c(
      "male", "age", "edu2", "urban", "kids_13","norm2_waste" , "sec_home_owner",
      "norm4_lifestyle", "norm5_minimalist_neg",
      "pbc_sustainability", "pbc_durability"
    )
  ),
  
  ce3 = list(
    outcome = "dummy_ce3",
    predictors = c(
      "male", "age", "edu2", "urban", "kids_13","sec_home_owner",
      "norm2_waste", "norm4_lifestyle", "norm5_minimalist_neg",
      "pbc_sustainability", "pbc_durability"
    )
  ),

  ce4 = list(
    outcome = "dummy_ce4",
    predictors = c(
      "male", "age", "edu2", "urban", "kids_13","sec_home_owner",
      "norm2_waste","norm4_lifestyle", "norm5_minimalist_neg",
      "pbc_sustainability", "pbc_durability"
    )
  ),

  ce5 = list(
    outcome = "dummy_ce5",
    predictors = c(
      "male", "age", "edu2", "urban", "kids_13","sec_home_owner",
      "norm2_waste","norm4_lifestyle", "norm5_minimalist_neg",
      "pbc_sustainability", "pbc_durability"
        )
  ),

  ce6 = list(
    outcome = "dummy_ce6",
    predictors = c(
      "male", "age", "edu2", "urban", "kids_13", "sec_home_owner",
      "norm2_waste","norm4_lifestyle", "norm5_minimalist_neg",
      "pbc_sustainability", "pbc_durability"
  )

)

)







# run_multiple_binary_models(
#   model_list = model_list,
#   base_folder = "05_results/probits_basic_dummies",
#   data = df_reg
# )


mods_bin <- run_binary_models_full(
  model_list  = model_list,
  data        = df_reg,
  base_folder = "05_results/probits_basic_dummies"
)


modelsummary(
  mods_bin,
  exponentiate = TRUE,
  estimate  = "{estimate}{stars}",
  statistic = "({std.error})",
  stars     = c("*"=.05,"**"=.01,"***"=.001),
  gof_omit  = ".*",
  output    = file.path("05_results/probits_basic_dummies", "MODEL_COMPARISON_OR.html"),
  title     = "Binary logit model comparison (odds ratios)",
  notes     = "Odds ratios reported (exp(coef)). OR>1 increases odds of Y=1; OR<1 decreases odds."
)



# Your comparison suggests two behavioural mechanisms:

# Some predictors affect both adoption and intensity 
# (e.g., durability PBC in several models).
# Some predictors mainly affect adoption (e.g., lifestyle norm for ce2 
# looks far larger in the binary model).

# That’s a strong story: CE behaviours have adoption drivers and 
# intensity drivers.




#####################


model_list <- list(

  

  ce2 = list(
    outcome = "dummy_ce2",
    predictors = c(
      "male", "age", "urban",
      "norm4_lifestyle", 
      "pbc_sustainability", "pbc_durability",
      'barrier_2hand_effort','barrier_2hand_available',
      'barrier_2hand_secure','barrier_2hand_trust',
      
'motiv_2hand_cheap',

'motiv_2hand_easy',

'motiv_2hand_enviro',

'motiv_2hand_social'
    )
  ),
  
  ce3 = list(
    outcome = "dummy_ce3",
    predictors = c(
      "male", "age",  "urban", "norm4_lifestyle", 
      "pbc_sustainability", "pbc_durability", 

'barrier_repair_effort',

'barrier_repair_available',

'barrier_repair_peer',

'barrier_repair_trust','motiv_repair_enviro', 'motiv_repair_social'

    )
  ),

  ce6 = list(
    outcome = "dummy_ce6",
    predictors = c(
      "male", "age", "urban", "norm4_lifestyle", 
      "pbc_sustainability", "pbc_durability", 'barrier_recycle_effort',
      'barrier_recycle_time', 'motiv_recycle_enviro',
      

'motiv_recycle_social'


  )

)

)







# run_multiple_binary_models(
#   model_list = model_list,
#   base_folder = "05_results/probits_barr_motiv",
#   data = df_reg
# )


mods_bin <- run_binary_models_full(
  model_list  = model_list,
  data        = df_reg,
  base_folder = "05_results/probits_barr_motiv"
)


modelsummary(
  mods_bin,
  exponentiate = TRUE,
  estimate  = "{estimate}{stars}",
  statistic = "({std.error})",
  stars     = c("*"=.05,"**"=.01,"***"=.001),
  gof_omit  = ".*",
  output    = file.path("05_results/probits_barr_motiv", "MODEL_COMPARISON_OR.html"),
  title     = "Binary logit model comparison (odds ratios)",
  notes     = "Odds ratios reported (exp(coef)). OR>1 increases odds of Y=1; OR<1 decreases odds."
)



# Survey-weighted binary logit models indicate that adoption of circular 
# behaviours is strongly shaped 
# by perceived barriers and motivations. For second-hand adoption (ce2), 
# trust/security and availability barriers show 
# large negative associations, while convenience motivation and lifestyle norms are 
# strongly positive; this model exhibits 
# high explanatory power (pseudo R² = 0.326). For repair adoption (ce3), durability-related
#  perceived behavioural control is 
# a major positive predictor alongside environmental motivation, whereas effort,
#  availability, peer, and trust barriers
# significantly reduce adoption (pseudo R² = 0.166). For recycling adoption (ce6),
#  time and effort barriers strongly
# suppress adoption, while social motivation and durability-related control increase 
# it; men and older respondents 
# show lower adoption (pseudo R² = 0.204). Overall, the results highlight that reducing 
# practical and trust-related 
# frictions may be more effective than targeting general pro-sustainability dispositions.




# ================================
# 1. Load packages (safe order)
# ================================
library(dplyr)
library(ggplot2)
library(broom)
library(stringr)

# ================================
# 2. Function: extract OR + CI
# ================================
extract_or_df <- function(model, model_name, keep_terms = NULL) {
  
  df <- broom::tidy(model, conf.int = TRUE) %>%
    dplyr::filter(term != "(Intercept)") %>%
    dplyr::mutate(
      OR = exp(estimate),
      CI_low = exp(conf.low),
      CI_high = exp(conf.high),
      model = model_name
    )

  # optional filtering
  if (!is.null(keep_terms)) {
    df <- df %>% dplyr::filter(term %in% keep_terms)
  }

  return(df)
}

# ================================
# 3. CHOOSE VARIABLES TO PLOT
# ================================

vars_to_plot <- c(
  "maleMale", 
  "age40 & 59",
  "age60 & 80",
  "urbanUrban",
  "norm4_lifestyle",
  "pbc_sustainability",
  "pbc_durability",

  # CE2 (2nd hand)
  "barrier_2hand_effort",
  "barrier_2hand_available",
  "barrier_2hand_secure",
  "barrier_2hand_trust",
  "motiv_2hand_cheap",
  "motiv_2hand_easy",
  "motiv_2hand_enviro",
  "motiv_2hand_social",

  # CE3 (repair)
  "barrier_repair_effort",
  "barrier_repair_available",
  "barrier_repair_peer",
  "barrier_repair_trust",
  "motiv_repair_convinient",  
   "motiv_repair_easy", 
  "motiv_repair_enviro",
  "motiv_repair_social",
  

  # CE6 (recycle)
  "barrier_recycle_effort",
  "barrier_recycle_time",
  'barrier_recycle_available',
  'barrier_recycle_trust',
  "motiv_recycle_cheap", 
  "motiv_recycle_easy",
  "motiv_recycle_enviro",
  "motiv_recycle_social"
)











# ================================
# 4. Combine all models
# ================================
df_plot <- bind_rows(
  lapply(names(mods_bin), function(n) {
    extract_or_df(mods_bin[[n]], n, keep_terms = vars_to_plot)
  })
)

# ================================
# 5. Clean labels (EDIT as needed)
# ================================
df_plot <- df_plot %>%
  dplyr::mutate(
    label = dplyr::case_when(

      term == "maleMale" ~ "Gender (Male ==1)",

      term == "age40 & 59" ~ "Age 40-59",
      term == "age60 & 80" ~ "Age 60-80",

      term == "edu2High+" ~ "High education",
      term == "urbanUrban  " ~ "Urban ",

      term == "kids_13Children <13" ~ "Kids",

      term == "norm2_waste" ~ "Waste srot norm",
      term == "norm4_lifestyle" ~ "Lifestyle norm",
      term == "norm5_minimalist_neg" ~ "Minimalist norm",

      term == "pbc_sustainability" ~ "Prod sustainability",
      term == "pbc_durability" ~ "Prod durability",

      str_detect(term, "barrier_") ~ str_replace(term, "barrier_", "Barrier: "),
      str_detect(term, "motiv_") ~ str_replace(term, "motiv_", "Motivator: "),

      TRUE ~ term
    )
  )

# ================================
# 6. Classify type (optional color)
# ================================
df_plot <- df_plot %>%
  dplyr::mutate(
    type = dplyr::case_when(
      grepl("^barrier", term) ~ "Barrier",
      grepl("^motiv", term) ~ "Motivator",
      TRUE ~ "Core"
    )
  )

# ================================
# 7. Order y-axis nicely
# ================================
df_plot <- df_plot %>%
  dplyr::arrange(type, desc(OR)) %>%
  dplyr::mutate(
    label = factor(label, levels = rev(unique(label))),
    yAxis = as.numeric(label)
  )

df_plot$model <- dplyr::recode(df_plot$model,
  ce2 = "Second Hand",
  ce3 = "Repair",
  ce6 = "Upcycle"
)

df_plot$label <- factor(df_plot$label,
  levels = rev(unique(df_plot$label))
)


df_plot$model <- factor(df_plot$model,
  levels = c(
    "Second Hand",
    "Repair",
    "Upcycle"
  )
)




# ================================
# 8. Plot (FACETED FOREST PLOT)
# ================================
p <- ggplot(df_plot, aes(x = OR, y = label, color = type))

p +
  geom_vline(xintercept = 1, linetype = "dashed", size = 0.3) +
  geom_errorbarh(aes(xmin = CI_low, xmax = CI_high),
                 height = 0.25, size = 0.5) +
  geom_point(size = 5) +

  facet_wrap(~model, scales = "free_y") +

  scale_x_log10() +

  scale_color_manual(values = c(
    "Barrier" = "#b6155d",
    "Motivator" = "#3457d6",
    "Core" ="#d68d34"
  )) +

theme_bw(base_size = 14) +   # global size increase


theme(
  panel.grid.minor = element_blank(),
    legend.position = "bottom",

  # axis text
  axis.text.y = element_text(size = 13),
  axis.text.x = element_text(size = 12),

  # axis titles
  axis.title.x = element_text(size = 14),

  # facet strip (THIS is the panel titles)
  strip.text = element_text(size = 14, face = "bold"),

  # legend
  legend.text = element_text(size = 12),
  legend.title = element_text(size = 13),

  # main title
  plot.title = element_text(size = 16, face = "bold")
) +

  labs(
    x = "Odds ratio (log scale)",
    y = "",
    title = "Determinants of circular economy behaviours",
    color = ""
  )


#################




# ================================
# 1. CLEAN LABELS
# ================================
df_plot <- df_plot %>%
  dplyr::mutate(
    label = dplyr::case_when(

      term == "maleMale" ~ "Gender (Male = 1)",

      term == "age40 & 59" ~ "Age 40–59",
      term == "age60 & 80" ~ "Age 60–80",

      term == "edu2High+" ~ "High education",
      term == "urbanUrban" ~ "Urban",
      term == "kids_13Children <13" ~ "Kids",

      term == "norm2_waste" ~ "Waste norm",
      term == "norm4_lifestyle" ~ "Lifestyle norm",
      term == "norm5_minimalist_neg" ~ "Minimalist norm",

      term == "pbc_sustainability" ~ "Product sustainability",
      term == "pbc_durability" ~ "Product durability",

      str_detect(term, "^barrier_") ~ str_replace(term, "barrier_", "Barrier: "),
      str_detect(term, "^motiv_") ~ str_replace(term, "motiv_", "Motivator: "),

      TRUE ~ term
    )
  )

# ================================
# 2. CLASSIFY TYPE
# ================================
df_plot <- df_plot %>%
  dplyr::mutate(
    type = dplyr::case_when(
      grepl("^barrier", term) ~ "Barrier",
      grepl("^motiv", term) ~ "Motivator",
      TRUE ~ "Core"
    )
  )

# ================================
# 3. DEFINE FIXED CORE ORDER
# ================================
core_order <- rev(c(
  "Gender (Male = 1)",
  "Age 40–59",
  "Age 60–80",
  "High education",
  "Urban",
  "Kids",
  "Waste norm",
  "Lifestyle norm",
  "Minimalist norm",
  "Product sustainability",
  "Product durability"
))

# ================================
# 4. COMPUTE EFFECT SIZES FOR ORDERING
# ================================
order_df <- df_plot %>%
  dplyr::group_by(label, type) %>%
  dplyr::summarise(mean_OR = mean(OR, na.rm = TRUE), .groups = "drop")

# ================================
# 5. ORDER EACH GROUP
# ================================

# --- CORE (fixed order, ignore OR)
core_df <- order_df %>%
  dplyr::filter(type == "Core") %>%
  dplyr::mutate(order = match(label, core_order)) %>%
  dplyr::arrange(order)

# --- MOTIVATORS (sorted by effect size)
motiv_df <- order_df %>%
  dplyr::filter(type == "Motivator") %>%
  dplyr::arrange(desc(mean_OR))

# --- BARRIERS (sorted by effect size)
bar_df <- order_df %>%
  dplyr::filter(type == "Barrier") %>%
  dplyr::arrange(desc(mean_OR))

# ================================
# 6. COMBINE FINAL ORDER
# ================================
final_order <- c(
    bar_df$label,
  motiv_df$label,
  core_df$label
)

# apply ordering
df_plot$label <- factor(df_plot$label, levels = final_order)

# ================================
# 7. FORMAT MODEL NAMES
# ================================
df_plot$model <- dplyr::recode(df_plot$model,
  ce2 = "Second Hand",
  ce3 = "Repair",
  ce6 = "Upcycle"
)

df_plot$model <- factor(df_plot$model,
  levels = c(
    "Second Hand",
    "Repair",
    "Upcycle"
  )
)

# ================================
# 8. PLOT (FACETED FOREST PLOT)
# ================================
p <- ggplot(df_plot, aes(x = OR, y = label, color = type))

p +
  geom_vline(xintercept = 1, linetype = "dashed", size = 0.3) +

  geom_errorbarh(
    aes(xmin = CI_low, xmax = CI_high),
    height = 0.25,
    size = 0.5
  ) +

  geom_point(size = 5) +

  facet_wrap(~model, scales = "free_y") +

  scale_x_log10() +

  scale_color_manual(values = c(
    "Core" = "#d68d34",
    "Motivator" = "#3457d6",
    "Barrier" = "#b6155d"
  )) +

  theme_bw(base_size = 14) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "bottom",

    axis.text.y = element_text(size = 13),
    axis.text.x = element_text(size = 12),
    axis.title.x = element_text(size = 14),

    strip.text = element_text(size = 14, face = "bold"),

    legend.text = element_text(size = 12),
    legend.title = element_text(size = 13),

    plot.title = element_text(size = 16, face = "bold")
  ) +

  labs(
    x = "Odds ratio (log scale)",
    y = "",
    title = "Determinants of circular economy behaviours",
    color = ""
  )


#################################################################

#####################


model_list <- list( 

  ce2 = list(
    outcome = "dummy_ce2",
    predictors = c(
      "male", "age", "urban",
      "norm4_lifestyle", 
      "pbc_sustainability", "pbc_durability",
      "barrier_2hand_effort",
      "barrier_2hand_available",
      "barrier_2hand_secure",
      "barrier_2hand_trust",

      "motiv_2hand_cheap",
      "motiv_2hand_easy",
      "motiv_2hand_enviro",
      "motiv_2hand_social"
    )
  ),
  
  ce3 = list(
    outcome = "dummy_ce3",
    predictors = c(
      "male", "age",  "urban", "norm4_lifestyle", 
      "pbc_sustainability", "pbc_durability", 
      "barrier_repair_effort",
      "barrier_repair_available",
      "barrier_repair_peer",
      "barrier_repair_trust",

      "motiv_repair_convinient",  
      "motiv_repair_easy", 
      "motiv_repair_enviro",
      "motiv_repair_social"

    )
  ),

  ce6 = list(
    outcome = "dummy_ce6",
    predictors = c(
      "male", "age", "urban", "norm4_lifestyle", 
      "pbc_sustainability", "pbc_durability", 'barrier_recycle_effort',
      "barrier_recycle_effort",
      "barrier_recycle_time",
      "barrier_recycle_available",
      "barrier_recycle_trust",

      "motiv_recycle_cheap", 
      "motiv_recycle_easy",
      "motiv_recycle_enviro",
      "motiv_recycle_social"
  )

)

)







# run_multiple_binary_models(
#   model_list = model_list,
#   base_folder = "05_results/probits_barr_motiv",
#   data = df_reg
# )


mods_bin <- run_binary_models_full(
  model_list  = model_list,
  data        = df_reg,
  base_folder = "05_results/probits_barr_motiv"
)


modelsummary(
  mods_bin,
  exponentiate = TRUE,
  estimate  = "{estimate}{stars}",
  statistic = "({std.error})",
  stars     = c("*"=.05,"**"=.01,"***"=.001),
  gof_omit  = ".*",
  output    = file.path("05_results/probits_barr_motiv", "MODEL_COMPARISON_OR.html"),
  title     = "Binary logit model comparison (odds ratios)",
  notes     = "Odds ratios reported (exp(coef)). OR>1 increases odds of Y=1; OR<1 decreases odds."
)








vars_to_plot <- c(
  "maleMale", 
  "age40 & 59",
  "age60 & 80",
  "urbanUrban",
  "norm4_lifestyle",
  "pbc_sustainability",
  "pbc_durability",

  # CE2 (2nd hand)
  "barrier_2hand_effort",
  "barrier_2hand_available",
  "barrier_2hand_secure",
  "barrier_2hand_trust",
  "motiv_2hand_cheap",
  "motiv_2hand_easy",
  "motiv_2hand_enviro",
  "motiv_2hand_social",

  # CE3 (repair)
  "barrier_repair_effort",
  "barrier_repair_available",
  "barrier_repair_peer",
  "barrier_repair_trust",
  "motiv_repair_convinient",  
   "motiv_repair_easy", 
  "motiv_repair_enviro",
  "motiv_repair_social",
  

  # CE6 (recycle)
  "barrier_recycle_effort",
  "barrier_recycle_time",
  'barrier_recycle_available',
  'barrier_recycle_trust',
  "motiv_recycle_cheap", 
  "motiv_recycle_easy",
  "motiv_recycle_enviro",
  "motiv_recycle_social"
)








# ================================
# 4. Combine all models
# ================================
df_plot <- bind_rows(
  lapply(names(mods_bin), function(n) {
    extract_or_df(mods_bin[[n]], n, keep_terms = vars_to_plot)
  })
)

unique(df_plot$term)



df_plot <- df_plot %>%
  dplyr::mutate(
    label = dplyr::case_when(

      term == "maleMale" ~ "Gender (Male=1)",

      term == "age40 & 59" ~ "Age 40–59",
      term == "age60 & 80" ~ "Age 60–80",

      term == "edu2High+" ~ "High education",
      term == "urbanUrban  " ~ "Urban",

      term == "kids_13Children <13" ~ "Kids",

      term == "norm2_waste" ~ "Waste norm",
      term == "norm4_lifestyle" ~ "Lifestyle norm",
      term == "norm5_minimalist_neg" ~ "Minimalist norm",

      term == "pbc_sustainability" ~ "Product sustainability",
      term == "pbc_durability" ~ "Product durability",

      # ========================
      # 2nd hand motivations
      # ========================
      term == "motiv_2hand_cheap"  ~ "Motivation: Cost",
      term == "motiv_2hand_easy"   ~ "Motivation: Easy",
      term == "motiv_2hand_enviro" ~ "Motivation: Environment",
      term == "motiv_2hand_social" ~ "Motivation: Social",
      term == "motiv_2hand_peer"   ~ "Motivation: Peer",

      # ========================
      # 2nd hand barriers
      # ========================
      term == "barrier_2hand_expensive" ~ "Barrier: Cost",
      term == "barrier_2hand_effort"    ~ "Barrier: Effort",
      term == "barrier_2hand_available" ~ "Barrier: Availability",
      term == "barrier_2hand_peer"      ~ "Barrier: Peer",
      term == "barrier_2hand_secure"    ~ "Barrier: Safety",
      term == "barrier_2hand_trust"     ~ "Barrier: Trust",

      # ========================
      # Repair motivations
      # ========================
      term == "motiv_repair_convinient" ~ "Motivation: Cost",
      term == "motiv_repair_easy"       ~ "Motivation: Easy",
      term == "motiv_repair_enviro"     ~ "Motivation: Environment",
      term == "motiv_repair_social"     ~ "Motivation: Social",
      term == "motiv_repair_peer"       ~ "Motivation: Peer",
      term == "motiv_repair_none"       ~ "Motivation: None",

      # ========================
      # Repair barriers
      # ========================
      term == "barrier_repair_expensive" ~ "Barrier: Cost",
      term == "barrier_repair_effort"    ~ "Barrier: Skills",
      term == "barrier_repair_available" ~ "Barrier: Time",
      term == "barrier_repair_peer"      ~ "Barrier: Availability",
      term == "barrier_repair_secure"    ~ "Barrier: Peer",
      term == "barrier_repair_trust"     ~ "Barrier: Safety",
      term == "barrier_repair_none"      ~ "Barrier: None",

      # ========================
      # Recycle motivations
      # ========================
      term == "motiv_recycle_cheap"  ~ "Motivation: Cost",
      term == "motiv_recycle_easy"   ~ "Motivation: Easy",
      term == "motiv_recycle_enviro" ~ "Motivation: Environment",
      term == "motiv_recycle_social" ~ "Motivation: Social",
      term == "motiv_recycle_peer"   ~ "Motivation: Peer",
      term == "motiv_recycle_none"   ~ "Motivation: None",

      # ========================
      # Recycle barriers
      # ========================
      term == "barrier_recycle_expensive" ~ "Barrier: Cost",
      term == "barrier_recycle_effort"    ~ "Barrier: Skills",
      term == "barrier_recycle_time"      ~ "Barrier: Time",
      term == "barrier_recycle_available" ~ "Barrier: Availability",
      term == "barrier_recycle_trust"     ~ "Barrier: Social norm",
      term == "barrier_recycle_none"      ~ "Barrier: None",

      TRUE ~ term
    )
  )


# ================================
# 6. Classify type (optional color)
# ================================
df_plot <- df_plot %>%
  dplyr::mutate(
    type = dplyr::case_when(
      grepl("^barrier", term) ~ "Barrier",
      grepl("^motiv", term) ~ "Motivation",
      TRUE ~ "Core"
    )
  )

# ================================
# 7. Order y-axis nicely
# ================================
df_plot <- df_plot %>%
  dplyr::arrange(type, desc(OR)) %>%
  dplyr::mutate(
    label = factor(label, levels = rev(unique(label))),
    yAxis = as.numeric(label)
  )

df_plot$model <- dplyr::recode(df_plot$model,
  ce2 = "Second Hand",
  ce3 = "Repair",
  ce6 = "Upcycle"
)

df_plot$label <- factor(df_plot$label,
  levels = rev(unique(df_plot$label))
)


df_plot$model <- factor(df_plot$model,
  levels = c(
    "Second Hand",
    "Repair",
    "Upcycle"
  )
)




# ================================
# 8. Plot (FACETED FOREST PLOT)
# ================================
p <- ggplot(df_plot, aes(x = OR, y = label, color = type))

p +
  geom_vline(xintercept = 1, linetype = "dashed", size = 0.3) +
  geom_errorbarh(aes(xmin = CI_low, xmax = CI_high),
                 height = 0.25, size = 0.5) +
  geom_point(size = 5) +

  facet_wrap(~model, scales = "free_y") +

  scale_x_log10() +

  scale_color_manual(values = c(
    "Barrier" = "#b6155d",
    "Motivation" = "#3457d6",
    "Core" ="#d68d34"
  )) +

theme_bw(base_size = 14) +   # global size increase


theme(
  panel.grid.minor = element_blank(),
    legend.position = "bottom",

  # axis text
  axis.text.y = element_text(size = 13),
  axis.text.x = element_text(size = 12),

  # axis titles
  axis.title.x = element_text(size = 14),

  # facet strip (THIS is the panel titles)
  strip.text = element_text(size = 14, face = "bold"),

  # legend
  legend.text = element_text(size = 12),
  legend.title = element_text(size = 13),

  # main title
  plot.title = element_text(size = 16, face = "bold")
) +

  labs(
    x = "Odds ratio (log scale)",
    y = "",
    title = "Determinants of circular economy behaviours",
    color = ""
  )


#################




# ================================
# 1. CLEAN LABELS
# ================================

df_plot <- df_plot %>%
  dplyr::mutate(
    label = dplyr::case_when(

      term == "maleMale" ~ "Gender (Male=1)",

      term == "age40 & 59" ~ "Age 40–59",
      term == "age60 & 80" ~ "Age 60–80",

      term == "edu2High+" ~ "High education",
      term == "urbanUrban  " ~ "Urban",

      term == "kids_13Children <13" ~ "Kids",

      term == "norm2_waste" ~ "Waste norm",
      term == "norm4_lifestyle" ~ "Lifestyle norm",
      term == "norm5_minimalist_neg" ~ "Minimalist norm",

      term == "pbc_sustainability" ~ "Product sustainability",
      term == "pbc_durability" ~ "Product durability",

      # ========================
      # 2nd hand motivations
      # ========================
      term == "motiv_2hand_cheap"  ~ "Motivation: Cost",
      term == "motiv_2hand_easy"   ~ "Motivation: Easy",
      term == "motiv_2hand_enviro" ~ "Motivation: Environment",
      term == "motiv_2hand_social" ~ "Motivation: Social",
      term == "motiv_2hand_peer"   ~ "Motivation: Peer",

      # ========================
      # 2nd hand barriers
      # ========================
      term == "barrier_2hand_expensive" ~ "Barrier: Cost",
      term == "barrier_2hand_effort"    ~ "Barrier: Effort",
      term == "barrier_2hand_available" ~ "Barrier: Availability",
      term == "barrier_2hand_peer"      ~ "Barrier: Peer",
      term == "barrier_2hand_secure"    ~ "Barrier: Safety",
      term == "barrier_2hand_trust"     ~ "Barrier: Trust",

      # ========================
      # Repair motivations
      # ========================
      term == "motiv_repair_convinient" ~ "Motivation: Cost",
      term == "motiv_repair_easy"       ~ "Motivation: Easy",
      term == "motiv_repair_enviro"     ~ "Motivation: Environment",
      term == "motiv_repair_social"     ~ "Motivation: Social",
      term == "motiv_repair_peer"       ~ "Motivation: Peer",
      term == "motiv_repair_none"       ~ "Motivation: None",

      # ========================
      # Repair barriers
      # ========================
      term == "barrier_repair_expensive" ~ "Barrier: Cost",
      term == "barrier_repair_effort"    ~ "Barrier: Skills",
      term == "barrier_repair_available" ~ "Barrier: Time",
      term == "barrier_repair_peer"      ~ "Barrier: Availability",
      term == "barrier_repair_secure"    ~ "Barrier: Peer",
      term == "barrier_repair_trust"     ~ "Barrier: Safety",
      term == "barrier_repair_none"      ~ "Barrier: None",

      # ========================
      # Recycle motivations
      # ========================
      term == "motiv_recycle_cheap"  ~ "Motivation: Cost",
      term == "motiv_recycle_easy"   ~ "Motivation: Easy",
      term == "motiv_recycle_enviro" ~ "Motivation: Environment",
      term == "motiv_recycle_social" ~ "Motivation: Social",
      term == "motiv_recycle_peer"   ~ "Motivation: Peer",
      term == "motiv_recycle_none"   ~ "Motivation: None",

      # ========================
      # Recycle barriers
      # ========================
      term == "barrier_recycle_expensive" ~ "Barrier: Cost",
      term == "barrier_recycle_effort"    ~ "Barrier: Skills",
      term == "barrier_recycle_time"      ~ "Barrier: Time",
      term == "barrier_recycle_available" ~ "Barrier: Availability",
      term == "barrier_recycle_trust"     ~ "Barrier: Social norm",
      term == "barrier_recycle_none"      ~ "Barrier: None",

      TRUE ~ term
    )
  )


# ================================
# 2. CLASSIFY TYPE
# ================================
df_plot <- df_plot %>%
  dplyr::mutate(
    type = dplyr::case_when(
      grepl("^barrier", term) ~ "Barrier",
      grepl("^motiv", term) ~ "Motivation",
      TRUE ~ "Core"
    )
  )

  
df_plot <- df_plot %>%
  dplyr::mutate(
    label = dplyr::case_when(

      term == "maleMale" ~ "Gender (Male=1)",

      term == "age40 & 59" ~ "Age 40–59",
      term == "age60 & 80" ~ "Age 60–80",

      term == "edu2High+" ~ "High education",
      term == "urbanUrban  " ~ "Urban",

      term == "kids_13Children <13" ~ "Kids",

      term == "norm2_waste" ~ "Waste norm",
      term == "norm4_lifestyle" ~ "Lifestyle norm",
      term == "norm5_minimalist_neg" ~ "Minimalist norm",

      term == "pbc_sustainability" ~ "Environmental product",
      term == "pbc_durability" ~ "Durable product",

      # ========================
      # 2nd hand motivations
      # ========================
      term == "motiv_2hand_cheap"  ~ "Motivation: Cost",
      term == "motiv_2hand_easy"   ~ "Motivation: Easy",
      term == "motiv_2hand_enviro" ~ "Motivation: Environment",
      term == "motiv_2hand_social" ~ "Motivation: Social",
      term == "motiv_2hand_peer"   ~ "Motivation: Peer",

      # ========================
      # 2nd hand barriers
      # ========================
      term == "barrier_2hand_expensive" ~ "Barrier: Cost",
      term == "barrier_2hand_effort"    ~ "Barrier: Effort",
      term == "barrier_2hand_available" ~ "Barrier: Availability",
      term == "barrier_2hand_peer"      ~ "Barrier: Peer",
      term == "barrier_2hand_secure"    ~ "Barrier: Safety",
      term == "barrier_2hand_trust"     ~ "Barrier: Trust",

      # ========================
      # Repair motivations
      # ========================
      term == "motiv_repair_convinient" ~ "Motivation: Cost",
      term == "motiv_repair_easy"       ~ "Motivation: Easy",
      term == "motiv_repair_enviro"     ~ "Motivation: Environment",
      term == "motiv_repair_social"     ~ "Motivation: Social",
      term == "motiv_repair_peer"       ~ "Motivation: Peer",
      term == "motiv_repair_none"       ~ "Motivation: None",

      # ========================
      # Repair barriers
      # ========================
      term == "barrier_repair_expensive" ~ "Barrier: Cost",
      term == "barrier_repair_effort"    ~ "Barrier: Skills",
      term == "barrier_repair_available" ~ "Barrier: Time",
      term == "barrier_repair_peer"      ~ "Barrier: Availability",
      term == "barrier_repair_secure"    ~ "Barrier: Peer",
      term == "barrier_repair_trust"     ~ "Barrier: Safety",
      term == "barrier_repair_none"      ~ "Barrier: None",

      # ========================
      # Recycle motivations
      # ========================
      term == "motiv_recycle_cheap"  ~ "Motivation: Cost",
      term == "motiv_recycle_easy"   ~ "Motivation: Easy",
      term == "motiv_recycle_enviro" ~ "Motivation: Environment",
      term == "motiv_recycle_social" ~ "Motivation: Social",
      term == "motiv_recycle_peer"   ~ "Motivation: Peer",
      term == "motiv_recycle_none"   ~ "Motivation: None",

      # ========================
      # Recycle barriers
      # ========================
      term == "barrier_recycle_expensive" ~ "Barrier: Cost",
      term == "barrier_recycle_effort"    ~ "Barrier: Skills",
      term == "barrier_recycle_time"      ~ "Barrier: Time",
      term == "barrier_recycle_available" ~ "Barrier: Availability",
      term == "barrier_recycle_trust"     ~ "Barrier: Social norm",
      term == "barrier_recycle_none"      ~ "Barrier: None",

      TRUE ~ term
    )
  )


# ================================
# 3. DEFINE FIXED CORE ORDER
# ================================
core_order <- rev(c(
  "Gender (Male = 1)",
  "Age 40–59",
  "Age 60–80",
  "High education",
  "Urban",
  "Kids",
  "Waste norm",
  "Lifestyle norm",
  "Minimalist norm",
  "Product sustainability",
  "Product durability"
))

df_plot <- df_plot %>%
  dplyr::mutate(
    signif = dplyr::case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      TRUE ~ ""
    )
  )

  
df_plot <- df_plot %>%
  dplyr::mutate(
    label = paste0(label, signif)
  )

df_plot <- df_plot %>%
  dplyr::mutate(
    color_type = dplyr::case_when(
      p.value >= 0.05 ~ "Not significant",
      TRUE ~ type
    )
  )


# ================================
# 4. COMPUTE EFFECT SIZES FOR ORDERING
# ================================
order_df <- df_plot %>%
  dplyr::group_by(label, type) %>%
  dplyr::summarise(mean_OR = mean(OR, na.rm = TRUE), .groups = "drop")

# ================================
# 5. ORDER EACH GROUP
# ================================

# --- CORE (fixed order, ignore OR)
core_df <- order_df %>%
  dplyr::filter(type == "Core") %>%
  dplyr::mutate(order = match(label, core_order)) %>%
  dplyr::arrange(order)

# --- MOTIVATORS (sorted by effect size)
motiv_df <- order_df %>%
  dplyr::filter(type == "Motivation") %>%
  dplyr::arrange(desc(mean_OR))

# --- BARRIERS (sorted by effect size)
bar_df <- order_df %>%
  dplyr::filter(type == "Barrier") %>%
  dplyr::arrange(desc(mean_OR))

# ================================
# 6. COMBINE FINAL ORDER
# ================================
final_order <- c(
    bar_df$label,
  motiv_df$label,
  core_df$label
)

# apply ordering
df_plot$label <- factor(df_plot$label, levels = final_order)

# ================================
# 7. FORMAT MODEL NAMES
# ================================
df_plot$model <- dplyr::recode(df_plot$model,
  ce2 = "Second Hand",
  ce3 = "Repair",
  ce6 = "Upcycle"
)

df_plot$model <- factor(df_plot$model,
  levels = c(
    "Second Hand",
    "Repair",
    "Upcycle"
  )
)

# ================================
# 8. PLOT (FACETED FOREST PLOT)
# ================================
p <- ggplot(df_plot, aes(x = OR, y = label, color = color_type))

p +
  geom_vline(xintercept = 1, linetype = "dashed", size = 0.3) +

  geom_errorbarh(
    aes(xmin = CI_low, xmax = CI_high),
    height = 0.25,
    size = 0.5
  ) +

  geom_point(
    aes(alpha = color_type),
    size = 5
  ) +

  facet_wrap(~model, scales = "free_y") +

  scale_x_log10() +

  scale_color_manual(values = c(
    "Core" = "#d68d34",
    "Motivation" = "#3457d6",
    "Barrier" = "#b6155d",
    "Not significant" = "grey70"
  )) +

  scale_alpha_manual(values = c(
    "Core" = 1,
    "Motivation" = 1,
    "Barrier" = 1,
    "Not significant" = 0.6
  ), guide = "none") +

  theme_bw(base_size = 14) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "bottom",

    axis.text.y = element_text(size = 13),
    axis.text.x = element_text(size = 12),
    axis.title.x = element_text(size = 14),

    strip.text = element_text(size = 14, face = "bold"),

    legend.text = element_text(size = 12),
    legend.title = element_text(size = 13),

    plot.title = element_text(size = 16, face = "bold")
  ) +

  labs(
    x = "Odds ratio (log scale)",
    y = "",
    title = "Determinants of circular economy behaviours",
    color = ""
  )