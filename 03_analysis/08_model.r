## -------------------------
## 0) Packages + settings
## -------------------------
suppressPackageStartupMessages({
  library(dplyr)
  library(survey)
  library(broom)
  library(modelsummary)
})


## -------------------------
## 1) Define variable sets
## -------------------------
ce_vars <- c("ce1_reduce", "ce2_2hand", "ce3_repair",
             "ce4_share", "ce5_donate", "ce6_recycle")

ce_extra <- c("ce_purchase", "ce_use", "ce_eol", "ce_overall",
              "ce_purchase_z", "ce_use_z", "ce_eol_z",   
                "CE_factor1",    "CE_factor2",    "CE_fa_index")

# If you also want ce_overall_z in the indices table, add it:
# ce_extra <- c(ce_extra, "ce_overall_z")

# Predictors (your extended set)
soc_eco_vars <- c("male", "age", "urban", "edu", "job", "know", "kids_13",
                  "sec_home_owner", "sec_social_net", "sec_income")

# Pretty column labels for CE item models
ce_item_labels <- c("Reduce", "Second-hand", "Repair", "Share", "Donate", "Creative reuse")

## -------------------------
## 2) Ensure CE indices exist (compute if missing)
##     IMPORTANT: do this on numeric versions (before converting ce_vars to ordered factors)
## -------------------------
if (!all(c("ce_purchase", "ce_use", "ce_eol", "ce_overall") %in% names(df_num))) {

  message("CE indices not found -> computing ce_purchase/ce_use/ce_eol/ce_overall from ce_vars ...")

  ce_buy_vars    <- c("ce1_reduce", "ce2_2hand")
  ce_extend_vars <- c("ce3_repair", "ce4_share")
  ce_eol_vars    <- c("ce5_donate", "ce6_recycle")

  # make sure numeric for rowMeans
  df_num <- df_num %>%
    mutate(across(all_of(ce_vars), ~ as.numeric(as.character(.))))

  df_num$ce_purchase <- rowMeans(df_num[, ce_buy_vars, drop = FALSE], na.rm = TRUE)
  df_num$ce_use      <- rowMeans(df_num[, ce_extend_vars, drop = FALSE], na.rm = TRUE)
  df_num$ce_eol      <- rowMeans(df_num[, ce_eol_vars, drop = FALSE], na.rm = TRUE)
  df_num$ce_overall  <- rowMeans(df_num[, ce_vars, drop = FALSE], na.rm = TRUE)
}

# z-scores (compute if missing)
if (!all(c("ce_purchase_z","ce_use_z","ce_eol_z") %in% names(df_num))) {
  message("CE z-score indices not found -> computing *_z ...")
  df_num <- df_num %>%
    mutate(across(
      c(ce_purchase, ce_use, ce_eol, ce_overall),
      ~ as.numeric(scale(.)),
      .names = "{.col}_z"
    ))
}

## -------------------------
## 3) Build df_reg: convert outcomes + recode predictors
## -------------------------
df_reg <- df_num

# 3a) Convert ONLY the 6 CE items to ordered factors for svyolr
df_reg <- df_reg %>%
  mutate(across(
    all_of(ce_vars),
    ~ factor(
      as.integer(as.character(.)),
      levels = c(0, 1, 2, 3),
      labels = c("Never", "Rarely", "Sometimes", "Often"),
      ordered = TRUE
    )
  ))



# 3b) Recode predictors (exact labels matter for coef_map term names)
df_reg <- df_reg %>%
  mutate(
    male = factor(as.character(male),
                  levels = c("0","1"),
                  labels = c("Female","Male")),

    age = factor(as.character(age),
                 levels = c("30","50","70"),
                 labels = c("18 & 39","40 & 59","60 & 80")),

    urban = factor(as.character(urban),
                   levels = c("0","1"),
                   labels = c("Rural","Urban")),

    edu = factor(as.character(edu),
                 levels = c("1","2","3","4"),
                 labels = c("Mandatory education","Professional","High School","Beyond HighS")),

    job = factor(as.character(job),
                 levels = c("0","0.5","1"),
                 labels = c("Unemployed","Part-time","Full")),

    know = factor(as.character(know),
                  levels = c("0","1","2","3"),
                  labels = c("Absent","Limited","Good","Very good")),

    kids_13 = factor(as.character(kids_13),
                     levels = c("0","1"),
                     labels = c("none","Children <13")),

    sec_home_owner = factor(as.character(sec_home_owner),
                            levels = c("0","1"),
                            labels = c("No Owner","Owner")),

    sec_social_net = factor(as.character(sec_social_net),
                            levels = c("0","1"),
                            labels = c("No social net","ok social net")),

    sec_income = factor(as.character(sec_income),
                        levels = c("0","0.5","1"),
                        labels = c("Insufficient","Sometimes","Sufficient"))
  )


df_reg <- df_reg %>%
  mutate(
    edu2 = fct_collapse(
      edu,
      "Mandatory/Professional" = c("Mandatory education", "Professional"),
      "High+" = c("High School", "Beyond HighS")
    ),
    know2 = fct_collapse(
      know,
      "Low" = c("Absent", "Limited"),
      "High" = c("Good", "Very good")
    )
  )

soc_eco_vars <- c("male", "age", "urban", "edu2", "job", "know2", "kids_13",
                  "sec_home_owner", "sec_social_net", "sec_income")




## -------------------------
## 4) Survey design (weights)
## -------------------------
des <- svydesign(ids = ~1, weights = ~weights, data = df_reg)

make_formula <- function(y, xvars) {
  as.formula(paste0(y, " ~ ", paste(xvars, collapse = " + ")))
}

## -------------------------
## 5) Fit survey-weighted ordered logit models for CE items
## -------------------------
models_ce_items <- lapply(ce_vars, function(y) {
  svyolr(make_formula(y, soc_eco_vars), design = des)
})
models_ce_items <- setNames(models_ce_items, ce_item_labels)

## -------------------------
## 6) GOF block for svyolr (design-based global test)
## -------------------------
gof_one_svyolr <- function(model, xvars, design) {

  w <- survey::regTermTest(model, as.formula(paste("~", paste(xvars, collapse = " + "))))

  # Stat can be χ² or F depending on internals
  if (!is.null(w$chisq) && length(w$chisq) > 0) {
    stat_label <- "χ²"
    stat_value <- as.numeric(w$chisq)
  } else if (!is.null(w$Ftest) && length(w$Ftest) > 0) {
    stat_label <- "F"
    stat_value <- as.numeric(w$Ftest[1])
  } else {
    stat_label <- NA_character_
    stat_value <- NA_real_
  }

  list(
    N_sample   = NROW(model$fitted.values),
    N_weighted = sum(weights(design)),
    StatType   = stat_label,
    Stat       = stat_value,
    df         = as.numeric(w$df),
    p          = as.numeric(w$p)
  )
}

gof_list <- setNames(
  lapply(names(models_ce_items), function(nm) gof_one_svyolr(models_ce_items[[nm]], soc_eco_vars, des)),
  names(models_ce_items)
)

make_gof_rows <- function(gof_list, model_order) {
  row <- function(label, fun) {
    c(term = label, setNames(lapply(model_order, function(m) fun(gof_list[[m]])), model_order))
  }

  out <- rbind(
    row("N (sample)", \(g) format(g$N_sample, big.mark = ",")),
    row("N (weighted, Σw)", \(g) format(round(g$N_weighted, 0), big.mark = ",")),
    row("Global test", \(g) paste0(g$StatType, " = ", sprintf("%.1f", g$Stat))),
    row("Global test df", \(g) sprintf("%.0f", g$df)),
    row("Global test p-value", \(g) sprintf("%.3f", g$p))
  )

  as.data.frame(out, stringsAsFactors = FALSE)
}

gof_add_rows <- make_gof_rows(gof_list, names(models_ce_items))



## -------------------------
## 7) coef_map (match term names exactly)
## -------------------------
coef_map_full <- c(
  "maleMale" = "Male (ref: Female)",

  "age40 & 59" = "Age 40–59 (ref: 18–39)",
  "age60 & 80" = "Age 60–80 (ref: 18–39)",

  "urbanUrban" = "Urban (ref: Rural)",

  "eduProfessional" = "Education: Professional (ref: Mandatory)",
  "eduHigh School"  = "Education: High School (ref: Mandatory)",
  "eduBeyond HighS" = "Education: Beyond High School (ref: Mandatory)",

  "jobPart-time" = "Employment: Part-time (ref: Unemployed)",
  "jobFull"      = "Employment: Full (ref: Unemployed)",

  "knowLimited"   = "Knowledge: Limited (ref: Absent)",
  "knowGood"      = "Knowledge: Good (ref: Absent)",
  "knowVery good" = "Knowledge: Very good (ref: Absent)",

  "kids_13Children <13" = "Children <13 (ref: none)",

  "sec_home_ownerOwner" = "Home owner (ref: not)",
  "sec_social_netok social net" = "With social network (ref: none)",
  "sec_incomeSometimes" = "Sometimes sufficient (ref: Insufficient)",
  "sec_incomeSufficient" = "Income sufficient (ref: Insufficient)"
)


## -------------------------
## 7) coef_map (match term names exactly)
## -------------------------
coef_map <- c(
  "maleMale" = "Male (ref: Female)",

  "age40 & 59" = "Age 40–59 (ref: 18–39)",
  "age60 & 80" = "Age 60–80 (ref: 18–39)",

  "urbanUrban" = "Urban (ref: Rural)",

  "edu2High+" = "High School and more (ref: Mandatory/Proff)",

  "jobPart-time" = "Employment: Part-time (ref: Unemployed)",
  "jobFull"      = "Employment: Full (ref: Unemployed)",

  "know2High"   = "Knowledge: Good and Vgood (ref: Absent/Limited)",

  "kids_13Children <13" = "Children <13 (ref: none)",

  "sec_home_ownerOwner" = "Home owner (ref: not)",
  "sec_social_netok social net" = "With social network (ref: none)",
  "sec_incomeSometimes" = "Sometimes sufficient (ref: Insufficient)",
  "sec_incomeSufficient" = "Income sufficient (ref: Insufficient)"
)

## -------------------------
## 8) TABLE 1: CE items (svyolr) - log-odds
## -------------------------
modelsummary(
  models_ce_items,
  coef_map  = coef_map,
  estimate  = "{estimate}{stars}",
  statistic = "({std.error})",
  stars     = c("*"=.05, "**"=.01, "***"=.001),
  coef_omit = "\\|",
  gof_omit  = ".*",
  add_rows  = gof_add_rows,
  output    = file.path(results_dir, "CE_items_svyolr_logodds.html"),
  title     = "Survey-weighted ordered logit models (Log-odds; CE items ~ socio-economics)",
  notes     = paste(
    "Coefficients are log-odds (svyolr). SEs are design-based (survey-weighted). Thresholds omitted.",
    "GOF block is design-based global test from regTermTest.",
    "'N (weighted, Σw)' is the sum of survey weights (population expansion), not the sample size."
  )
)

## -------------------------
## 9) TABLE 2: CE items (svyolr) - Odds Ratios (NUMERIC, not exp(...))
## -------------------------
tidy_svyolr_or <- function(x, ...) {
  tt <- broom::tidy(x, ...)
  tt$estimate <- exp(tt$estimate)
  tt
}

modelsummary(
  models_ce_items,
  tidy_fun = tidy_svyolr_or,
  coef_map  = coef_map,
  estimate  = "{estimate}{stars}",
  statistic = "({std.error})",  # SE remains on log-odds scale
  stars     = c("*"=.05, "**"=.01, "***"=.001),
  coef_omit = "\\|",
  gof_omit  = ".*",
  add_rows  = gof_add_rows,
  output    = file.path(results_dir, "CE_items_svyolr_OR.html"),
  title     = "Survey-weighted ordered logit models (Odds Ratios; CE items ~ socio-economics)",
  notes     = paste(
    "Odds ratios shown (exp(beta)); SEs are on log-odds scale.",
    "Design-based inference from survey-weighted svyolr. Thresholds omitted.",
    "GOF uses design-based global test (regTermTest). N(weighted, Σw) is sum of survey weights (population expansion)."
  )
)




## -------------------------
## 10) Fit survey-weighted linear models for CE indices/z (svyglm)
## -------------------------

des <- svydesign(ids = ~1, weights = ~weights, data = df_reg)


models_ce_extra <- lapply(ce_extra, function(y) {
  svyglm(make_formula(y, soc_eco_vars), design = des)
})

# Rename columns (match length of ce_extra!)
names(models_ce_extra) <- c("Purchase idx", "Use idx", "EoL idx", 
                            "Overall idx",
                            "Purchase z", "Use z", "EoL z", 
                            "CE factor 1", 'CE factor 2', 'CE fa')

## -------------------------
## 10b) Diagnostics for svyglm models
##     - Weighted RMSE
##     - Weighted R² and adjusted weighted R² (descriptive)
##     - Global design-based F test (regTermTest) + df + p
## -------------------------
gof_one_svyglm <- function(model, xvars, design) {

  # sample N (svyglm fitted values are a vector)
  n_sample <- length(model$fitted.values)

  # weighted N (population expansion)
  n_weighted <- sum(weights(design))

  # response y may not always be stored
  y <- model$y
  if (is.null(y)) {
    mf <- model.frame(model)
    y <- model.response(mf)
  }

  yhat <- model$fitted.values
  w <- weights(design)

  # Weighted RMSE
  rmse_w <- sqrt(sum(w * (y - yhat)^2, na.rm = TRUE) / sum(w, na.rm = TRUE))

  # Weighted R² (descriptive)
  ybar_w <- sum(w * y, na.rm = TRUE) / sum(w, na.rm = TRUE)
  sse_w <- sum(w * (y - yhat)^2, na.rm = TRUE)
  sst_w <- sum(w * (y - ybar_w)^2, na.rm = TRUE)
  r2_w <- 1 - sse_w / sst_w

  # Adjusted weighted R² (descriptive)
  p <- if (!is.null(model$rank)) model$rank else length(coef(model))
  r2_adj_w <- 1 - (1 - r2_w) * ((n_sample - 1) / (n_sample - p))

  # Global design-based F test for full predictor block
  wtest <- survey::regTermTest(model, as.formula(paste("~", paste(xvars, collapse = " + "))))

  # F statistic
  F_val <- if (!is.null(wtest$Ftest) && length(wtest$Ftest) >= 1) as.numeric(wtest$Ftest[1]) else NA_real_

  # df extraction (robust): prefer wtest$df and wtest$ddf; fall back safely
  df1 <- if (!is.null(wtest$df)  && !is.na(wtest$df))  as.numeric(wtest$df)  else NA_real_
  df2 <- if (!is.null(wtest$ddf) && !is.na(wtest$ddf)) as.numeric(wtest$ddf) else NA_real_

  if (is.na(df1)) df1 <- max(1, length(coef(model)) - 1)
  if (is.na(df2)) df2 <- survey::degf(design)

  # p-value: prefer wtest$p, else compute
  p_val <- wtest$p
  if (is.null(p_val) || length(p_val) == 0 || is.na(p_val)) {
    p_val <- if (!is.na(F_val)) pf(F_val, df1 = df1, df2 = df2, lower.tail = FALSE) else NA_real_
  } else {
    p_val <- as.numeric(p_val)
  }

  list(
    N_sample   = n_sample,
    N_weighted = n_weighted,
    RMSE_w     = rmse_w,
    R2_w       = r2_w,
    R2_adj_w   = r2_adj_w,
    Global_F   = F_val,
    Global_df  = paste0(df1, ", ", df2),
    Global_p   = p_val
  )
}

# Build GOF list for ALL svyglm models
gof_list_extra <- setNames(
  lapply(names(models_ce_extra), function(nm) gof_one_svyglm(models_ce_extra[[nm]], soc_eco_vars, des)),
  names(models_ce_extra)
)

# Convert GOF list to modelsummary add_rows format
make_gof_rows_svyglm <- function(gof_list, model_order) {

  row <- function(label, fun) {
    c(term = label, setNames(lapply(model_order, function(m) fun(gof_list[[m]])), model_order))
  }

  out <- rbind(
    row("N (sample)", \(g) format(g$N_sample, big.mark = ",")),
    row("N (weighted, Σw)", \(g) format(round(g$N_weighted, 0), big.mark = ",")),
    row("RMSE (weighted)", \(g) sprintf("%.3f", g$RMSE_w)),
    row("R² (weighted, descriptive)", \(g) sprintf("%.3f", g$R2_w)),
    row("Adj. R² (weighted, descriptive)", \(g) sprintf("%.3f", g$R2_adj_w)),
    row("Global F (all predictors)", \(g) sprintf("%.2f", g$Global_F)),
    row("Global df", \(g) g$Global_df),
    row("Global p-value", \(g) sprintf("%.3f", g$Global_p))
  )

  as.data.frame(out, stringsAsFactors = FALSE)
}

gof_add_rows_extra <- make_gof_rows_svyglm(gof_list_extra, names(models_ce_extra))

## -------------------------
## 11) TABLE 3: CE indices svyglm + diagnostics
## -------------------------
modelsummary(
  models_ce_extra,
  coef_map  = coef_map,
  estimate  = "{estimate}{stars}",
  statistic = "({std.error})",
  stars     = c("*"=.05, "**"=.01, "***"=.001),
  gof_omit  = ".*",                     # suppress default GOF
  add_rows  = gof_add_rows_extra,       # add our diagnostics
  output    = file.path(results_dir, "CE_indices_svyglm_plus_diagnostics.html"),
  title     = "Survey-weighted linear models (CE indices/z ~ socio-economics) with diagnostics",
  notes     = paste(
    "Design-based SEs from svyglm.",
    "RMSE and weighted R² metrics are descriptive (computed using survey weights).",
    "Global F test is design-based (regTermTest).",
    "'N (weighted, Σw)' is sum of survey weights (population expansion), not the sample size."
  )
)

