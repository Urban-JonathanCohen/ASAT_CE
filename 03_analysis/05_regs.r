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




# -------------------------
# Helper: ensure ordered factors for ordinal outcomes (0-3)
# -------------------------
ensure_ordered_0_3 <- function(data, outcomes,
                              labels = c("Never","Rarely","Sometimes","Often")) {
  data %>%
    mutate(across(
      all_of(outcomes),
      ~ factor(as.integer(as.character(.)),
               levels = c(0,1,2,3),
               labels = labels,
               ordered = TRUE)
    ))
}

# -------------------------
# Helper: tidy_fun to exponentiate ORs in table
# Works for svyolr + svyglm binomial
# -------------------------
tidy_or <- function(x, ...) {
  tt <- broom::tidy(x, ...)
  tt$estimate <- exp(tt$estimate)
  tt
}


###############################################################################################################


# =========================
# Packages (load once)
# =========================
suppressPackageStartupMessages({
  library(dplyr)
  library(survey)
  library(modelsummary)
})

# =========================
# Helper: always make formula string length-1
# (fixes vapply/deparse length>1 problem)
# =========================
f_to_string <- function(f) {
  paste(deparse(f, width.cutoff = 500), collapse = " ")
}



# =========================
# Robust single-model runner
# =========================
run_ordinal_model <- function(
  fml,
  data = df_reg,
  weights_var = "weights",
  outcome_levels = c("Never","Rarely","Sometimes","Often"),
  file = NULL,
  folder = ".",
  model_name = NULL
) {

  suppressPackageStartupMessages({
    library(dplyr)
    library(survey)
    library(modelsummary)
  })

  # 1) Outcome name (LHS)
  outcome <- all.vars(fml)[1]

  # Helper: ensure ordered factor outcome with correct labels
  make_outcome_ordered <- function(x, labels = outcome_levels) {

    # If already ordered factor with desired labels: keep it
    if (is.ordered(x) && identical(levels(x), labels)) return(x)

    # If factor/character with those labels: coerce to ordered with same levels
    if (is.factor(x) || is.character(x)) {
      x_chr <- as.character(x)

      # case A: already "Never/Rarely/Sometimes/Often"
      if (all(na.omit(x_chr) %in% labels)) {
        return(ordered(x_chr, levels = labels))
      }

      # case B: factor levels are "0","1","2","3" (or numeric in character form)
      suppressWarnings(x_int <- as.integer(x_chr))
      if (all(is.na(x_chr) | x_int %in% 0:3)) {
        return(ordered(x_int, levels = 0:3, labels = labels))
      }

      stop(paste0("Outcome '", outcome, "' is factor/character but not recognizable as 0-3 or labeled levels."))
    }

    # If numeric/integer: assume 0-3
    if (is.numeric(x) || is.integer(x)) {
      return(ordered(as.integer(x), levels = 0:3, labels = labels))
    }

    stop(paste0("Outcome '", outcome, "' has unsupported type: ", class(x)[1]))
  }

  # 2) Prepare dataframe with outcome fixed
  df <- data
  df[[outcome]] <- make_outcome_ordered(df[[outcome]], labels = outcome_levels)

  # 3) Survey design (AFTER any mutation)
  des <- svydesign(
    ids = ~1,
    weights = as.formula(paste0("~", weights_var)),
    data = df
  )

  # 4) Fit ordered logit
  model <- svyolr(formula = fml, design = des)
  model$call$formula <- fml  # avoid closure issues in downstream code

  # 5) GOF: Wald-type global F from coef/vcov (robust)
  b <- coef(model)
  b <- b[!grepl("\\|", names(b))]

  V <- vcov(model)
  V <- V[names(b), names(b), drop = FALSE]

  Vinv <- tryCatch(solve(V), error = function(e) NULL)
  df2 <- survey::degf(des)

  if (is.null(Vinv) || length(b) == 0) {
    Fval <- NA_real_
    df1  <- length(b)
    pval <- NA_real_
  } else {
    W   <- as.numeric(t(b) %*% Vinv %*% b)
    df1 <- length(b)
    Fval <- W / df1
    pval <- pf(Fval, df1 = df1, df2 = df2, lower.tail = FALSE)
  }

  gof <- data.frame(
    statistic = c("N (sample)", "N (weighted, Σw)", "Global F (Wald)", "Global df", "Global p-value"),
    value = c(
      NROW(model$fitted.values),            # <-- FIX: NROW, not length
      round(sum(weights(des)), 0),
      ifelse(is.na(Fval), "NA", sprintf("%.2f", Fval)),
      paste0(df1, ", ", df2),
      ifelse(is.na(pval), "NA", format.pval(pval, digits = 3))
    ),
    stringsAsFactors = FALSE
  )

  # 6) Optional HTML output
  if (!is.null(file)) {
    dir.create(folder, showWarnings = FALSE, recursive = TRUE)
    output_path <- file.path(folder, file)

    modelsummary(
      list(Model = model),
      estimate  = "{estimate}{stars}",
      statistic = "({std.error})",
      stars     = c("*" = .05, "**" = .01, "***" = .001),
      coef_omit = "\\|",
      gof_omit  = ".*",
      add_rows  = data.frame(term = gof$statistic, Model = gof$value, stringsAsFactors = FALSE),
      output    = output_path,
      title     = if (!is.null(model_name)) model_name else paste(deparse(fml), collapse = " "),
      notes     = c(
        "Survey-weighted ordered logit model (svyolr).",
        "Design-based standard errors.",
        "GOF: Wald-type global F computed from coef/vcov (robust in loops)."
      )
    )
  }

  list(model = model, gof = gof, formula = fml)
}

# =========================
# formula set
# =========================
formulas <- list(
  ce1_reduce ~ male,
  ce1_reduce ~ age,
  ce1_reduce ~ urban,
  ce1_reduce ~ edu,
  ce1_reduce ~ job,
  ce1_reduce ~ know,
  ce1_reduce ~ kids_13,
  ce1_reduce ~ sec_home_owner,
  ce1_reduce ~ sec_social_net,
  ce1_reduce ~ sec_income,
  ce1_reduce ~ motiv_2hand_cheap + motiv_2hand_easy + motiv_2hand_enviro +
    motiv_2hand_social + motiv_2hand_peer + motiv_2hand_none,
  ce1_reduce ~ barrier_2hand_expensive + barrier_2hand_effort + barrier_2hand_available +
    barrier_2hand_peer + barrier_2hand_secure + barrier_2hand_trust + barrier_2hand_none,
  ce1_reduce ~ mca_refuse_dim1_w + mca_refuse_dim2_w,
  ce1_reduce ~ mca_repair_dim1_w + mca_repair_dim2_w,
  ce1_reduce ~ mca_recycle_dim1_w + mca_recycle_dim2_w

)

# Safe 1-line model names (no vapply error)
model_names <- vapply(formulas, f_to_string, character(1))

# =========================
# Run once (no duplicate loop)
# =========================
results <- vector("list", length(formulas))

for (i in seq_along(formulas)) {
  results[[i]] <- run_ordinal_model(
    fml        = formulas[[i]],
    model_name = model_names[[i]],
    folder     = "05_results/c1",
    file       = sprintf("model_%02d.html", i)
  )
}


# =========================
# formula set
# =========================
formulas <- list(
  ce2_2hand ~ male,
  ce2_2hand ~ age,
  ce2_2hand ~ urban,
  ce2_2hand ~ edu,
  ce2_2hand ~ job,
  ce2_2hand ~ know,
  ce2_2hand ~ kids_13,
  ce2_2hand ~ sec_home_owner,
  ce2_2hand ~ sec_social_net,
  ce2_2hand ~ sec_income,
  ce2_2hand ~ motiv_2hand_cheap + motiv_2hand_easy + motiv_2hand_enviro +
    motiv_2hand_social + motiv_2hand_peer + motiv_2hand_none,
  ce2_2hand ~ barrier_2hand_expensive + barrier_2hand_effort + barrier_2hand_available +
    barrier_2hand_peer + barrier_2hand_secure + barrier_2hand_trust + barrier_2hand_none,
  ce2_2hand ~ mca_refuse_dim1_w + mca_refuse_dim2_w,
  ce2_2hand ~ mca_repair_dim1_w + mca_repair_dim2_w,
  ce2_2hand ~ mca_recycle_dim1_w + mca_recycle_dim2_w
)


# Safe 1-line model names (no vapply error)
model_names <- vapply(formulas, f_to_string, character(1))

# =========================
# Run once (no duplicate loop)
# =========================
results <- vector("list", length(formulas))

for (i in seq_along(formulas)) {
  results[[i]] <- run_ordinal_model(
    fml        = formulas[[i]],
    model_name = model_names[[i]],
    folder     = "05_results/c2",
    file       = sprintf("model_%02d.html", i)
  )
}



# =========================
# formula set
# =========================
formulas <- list(
  ce3_repair ~ male,
  ce3_repair ~ age,
  ce3_repair ~ urban,
  ce3_repair ~ edu,
  ce3_repair ~ job,
  ce3_repair ~ know,
  ce3_repair ~ kids_13,
  ce3_repair ~ sec_home_owner,
  ce3_repair ~ sec_social_net,
  ce3_repair ~ sec_income,
  ce3_repair ~ motiv_repair_convinient  + motiv_repair_easy + motiv_repair_enviro + 
  motiv_repair_social + motiv_repair_peer + motiv_repair_none,
  ce3_repair ~ barrier_repair_expensive + barrier_repair_effort  + barrier_repair_available + 
  barrier_repair_peer + barrier_repair_secure +  barrier_repair_trust  +
    barrier_repair_none,
  ce3_repair ~ mca_refuse_dim1_w + mca_refuse_dim2_w,
  ce3_repair ~ mca_repair_dim1_w + mca_repair_dim2_w,
  ce3_repair ~ mca_recycle_dim1_w + mca_recycle_dim2_w
)





# Safe 1-line model names (no vapply error)
model_names <- vapply(formulas, f_to_string, character(1))

# =========================
# Run once (no duplicate loop)
# =========================
results <- vector("list", length(formulas))

for (i in seq_along(formulas)) {
  results[[i]] <- run_ordinal_model(
    fml        = formulas[[i]],
    model_name = model_names[[i]],
    folder     = "05_results/c3",
    file       = sprintf("model_%02d.html", i)
  )
}




# =========================
# formula set
# =========================
formulas <- list(
  ce4_share ~ male,
  ce4_share ~ age,
  ce4_share ~ urban,
  ce4_share ~ edu,
  ce4_share ~ job,
  ce4_share ~ know,
  ce4_share ~ kids_13,
  ce4_share ~ sec_home_owner,
  ce4_share ~ sec_social_net,
  ce4_share ~ sec_income,
  ce4_share ~ motiv_repair_convinient  + motiv_repair_easy + motiv_repair_enviro + 
  motiv_repair_social + motiv_repair_peer + motiv_repair_none,
  ce4_share ~ barrier_repair_expensive + barrier_repair_effort  + barrier_repair_available + 
  barrier_repair_peer + barrier_repair_secure +  barrier_repair_trust  +
    barrier_repair_none,
  ce4_share ~ mca_refuse_dim1_w + mca_refuse_dim2_w,
  ce4_share ~ mca_repair_dim1_w + mca_repair_dim2_w,
  ce4_share ~ mca_recycle_dim1_w + mca_recycle_dim2_w
)





# Safe 1-line model names (no vapply error)
model_names <- vapply(formulas, f_to_string, character(1))

# =========================
# Run once (no duplicate loop)
# =========================
results <- vector("list", length(formulas))

for (i in seq_along(formulas)) {
  results[[i]] <- run_ordinal_model(
    fml        = formulas[[i]],
    model_name = model_names[[i]],
    folder     = "05_results/c4",
    file       = sprintf("model_%02d.html", i)
  )
}




# =========================
# formula set
# =========================
formulas <- list(
  ce5_donate ~ male,
  ce5_donate ~ age,
  ce5_donate ~ urban,
  ce5_donate ~ edu,
  ce5_donate ~ job,
  ce5_donate ~ know,
  ce5_donate ~ kids_13,
  ce5_donate ~ sec_home_owner,
  ce5_donate ~ sec_social_net,
  ce5_donate ~ sec_income,
  ce5_donate ~  motiv_recycle_cheap + motiv_recycle_easy + motiv_recycle_enviro +
motiv_recycle_social + motiv_recycle_peer + motiv_recycle_none,
  ce5_donate ~ barrier_recycle_expensive + barrier_recycle_effort + barrier_recycle_time + 
  barrier_recycle_available + barrier_recycle_trust + barrier_recycle_none,
  ce5_donate ~ mca_refuse_dim1_w + mca_refuse_dim2_w,
  ce5_donate ~ mca_repair_dim1_w + mca_repair_dim2_w,
  ce5_donate ~ mca_recycle_dim1_w + mca_recycle_dim2_w
)







# Safe 1-line model names (no vapply error)
model_names <- vapply(formulas, f_to_string, character(1))

# =========================
# Run once (no duplicate loop)
# =========================
results <- vector("list", length(formulas))

for (i in seq_along(formulas)) {
  results[[i]] <- run_ordinal_model(
    fml        = formulas[[i]],
    model_name = model_names[[i]],
    folder     = "05_results/c5",
    file       = sprintf("model_%02d.html", i)
  )
}





# =========================
# formula set
# =========================
formulas <- list(
  ce6_recycle ~ male,
  ce6_recycle ~ age,
  ce6_recycle ~ urban,
  ce6_recycle ~ edu,
  ce6_recycle ~ job,
  ce6_recycle ~ know,
  ce6_recycle ~ kids_13,
  ce6_recycle ~ sec_home_owner,
  ce6_recycle ~ sec_social_net,
  ce6_recycle ~ sec_income,
  ce6_recycle ~  motiv_recycle_cheap + motiv_recycle_easy + motiv_recycle_enviro +
motiv_recycle_social + motiv_recycle_peer + motiv_recycle_none,
  ce6_recycle ~ barrier_recycle_expensive + barrier_recycle_effort + barrier_recycle_time + 
  barrier_recycle_available + barrier_recycle_trust + barrier_recycle_none,
  ce6_recycle ~ mca_refuse_dim1_w + mca_refuse_dim2_w,
  ce6_recycle ~ mca_repair_dim1_w + mca_repair_dim2_w,
  ce6_recycle ~ mca_recycle_dim1_w + mca_recycle_dim2_w
)


# Safe 1-line model names (no vapply error)
model_names <- vapply(formulas, f_to_string, character(1))

# =========================
# Run once (no duplicate loop)
# =========================
results <- vector("list", length(formulas))

for (i in seq_along(formulas)) {
  results[[i]] <- run_ordinal_model(
    fml        = formulas[[i]],
    model_name = model_names[[i]],
    folder     = "05_results/c6",
    file       = sprintf("model_%02d.html", i)
  )
}




############################################


formulas <- list(
  ce1_reduce ~ male + age + edu + sec_home_owner + 
    mca_repair_dim1_w  + mca_repair_dim2_w,

  ce2_2hand ~ age + urban + job + kids_13 + 
    motiv_2hand_cheap + motiv_2hand_easy + motiv_2hand_enviro + motiv_2hand_social + 
    motiv_2hand_none +  barrier_2hand_expensive + barrier_2hand_trust + barrier_2hand_none,

    ce3_repair ~ age + know + sec_home_owner + sec_income +
      barrier_repair_expensive + barrier_repair_available +  barrier_repair_none + 
      motiv_repair_convinient + motiv_repair_easy + motiv_repair_enviro + 
      motiv_repair_peer + motiv_repair_none,

    ce4_share  ~ male + age + edu + job + know + motiv_repair_enviro + motiv_repair_peer + 
     barrier_repair_peer +  barrier_repair_none + mca_refuse_dim1_w + mca_repair_dim1_w + 
      mca_repair_dim2_w + mca_recycle_dim1_w,

    ce5_donate  ~ male + age + urban + edu + know + kids_13 + motiv_recycle_enviro + 
      barrier_recycle_effort + barrier_recycle_none + mca_refuse_dim1_w + 
      mca_repair_dim1_w  + mca_repair_dim2_w +  mca_recycle_dim1_w,

    ce6_recycle ~ male + urban + edu + motiv_recycle_enviro + motiv_recycle_cheap +
      motiv_recycle_peer +    barrier_recycle_none + mca_refuse_dim1_w + mca_refuse_dim2_w +
      mca_repair_dim1_w +   mca_recycle_dim1_w

)



# Safe 1-line model names (no vapply error)
model_names <- vapply(formulas, f_to_string, character(1))

# =========================
# Run once (no duplicate loop)
# =========================
results <- vector("list", length(formulas))

for (i in seq_along(formulas)) {
  results[[i]] <- run_ordinal_model(
    fml        = formulas[[i]],
    model_name = model_names[[i]],
    folder     = "05_results/all",
    file       = sprintf("model_%02d.html", i)
  )
}

########################################################


# helper: 0-3 outcome -> ordered factor (robust to numeric or already-labeled)
make_outcome_ordered <- function(x, labels = c("Never","Rarely","Sometimes","Often")) {
  if (is.ordered(x) && identical(levels(x), labels)) return(x)

  if (is.factor(x) || is.character(x)) {
    x_chr <- as.character(x)

    # already labeled
    if (all(na.omit(x_chr) %in% labels)) {
      return(ordered(x_chr, levels = labels))
    }

    suppressWarnings(x_int <- as.integer(x_chr))
    if (all(is.na(x_chr) | x_int %in% 0:3)) {
      return(ordered(x_int, levels = 0:3, labels = labels))
    }

    stop("Outcome not recognized as 0-3 or labeled Never..Often")
  }

  if (is.numeric(x) || is.integer(x)) {
    return(ordered(as.integer(x), levels = 0:3, labels = labels))
  }

  stop("Unsupported outcome type")
}

fit_svyolr_one <- function(fml, data, weights_var = "weights",
                           outcome_levels = c("Never","Rarely","Sometimes","Often")) {
  outcome <- all.vars(fml)[1]

  df <- data
  df[[outcome]] <- make_outcome_ordered(df[[outcome]], labels = outcome_levels)

  des <- survey::svydesign(ids = ~1, weights = as.formula(paste0("~", weights_var)), data = df)

  m <- survey::svyolr(formula = fml, design = des)
  m$call$formula <- fml  # avoid formula evaluation problems later
  m
}

gof_svyolr_wald <- function(model, design) {
  b <- coef(model)
  b <- b[!grepl("\\|", names(b))]               # remove thresholds
  if (length(b) == 0) return(list(F=NA, df1=NA, df2=survey::degf(design), p=NA))

  V <- vcov(model)
  V <- V[names(b), names(b), drop = FALSE]
  Vinv <- tryCatch(solve(V), error = function(e) NULL)

  df2 <- survey::degf(design)

  if (is.null(Vinv)) return(list(F=NA, df1=length(b), df2=df2, p=NA))

  W <- as.numeric(t(b) %*% Vinv %*% b)
  df1 <- length(b)
  Fval <- W / df1
  pval <- pf(Fval, df1 = df1, df2 = df2, lower.tail = FALSE)

  list(F = Fval, df1 = df1, df2 = df2, p = pval)
}

# We need the design used inside each model; easiest is to rebuild once per model
# (since your df_reg already contains weights)
get_design <- function(model, data, weights_var="weights") {
  survey::svydesign(ids = ~1, weights = as.formula(paste0("~", weights_var)), data = data)
}

# build add_rows for modelsummary
gof_rows <- data.frame(
  term = c("N (sample)", "N (weighted, Σw)", "Global F (Wald)", "Global df", "Global p-value"),
  stringsAsFactors = FALSE
)


formulas <- list(
  Reduce = ce1_reduce ~ male + age + edu + sec_home_owner + 
    mca_repair_dim1_w + mca_repair_dim2_w,

  `Second-hand` = ce2_2hand ~ age + urban + job + kids_13 + 
    motiv_2hand_cheap + motiv_2hand_easy + motiv_2hand_enviro + motiv_2hand_social + 
    motiv_2hand_none + barrier_2hand_expensive + barrier_2hand_trust + barrier_2hand_none,

  Repair = ce3_repair ~ age + know + sec_home_owner + sec_income +
    barrier_repair_expensive + barrier_repair_available + barrier_repair_none + 
    motiv_repair_convinient + motiv_repair_easy + motiv_repair_enviro + 
    motiv_repair_peer + motiv_repair_none,

  Share = ce4_share ~ male + age + edu + job + know + motiv_repair_enviro + motiv_repair_peer + 
    barrier_repair_peer + barrier_repair_none + mca_refuse_dim1_w + mca_repair_dim1_w + 
    mca_repair_dim2_w + mca_recycle_dim1_w,

  Donate = ce5_donate ~ male + age + urban + edu + know + kids_13 + motiv_recycle_enviro + 
    barrier_recycle_effort + barrier_recycle_none + mca_refuse_dim1_w + 
    mca_repair_dim1_w + mca_repair_dim2_w + mca_recycle_dim1_w,

  `Creative reuse` = ce6_recycle ~ male + urban + edu + motiv_recycle_enviro + motiv_recycle_cheap +
    motiv_recycle_peer + barrier_recycle_none + mca_refuse_dim1_w + mca_refuse_dim2_w +
    mca_repair_dim1_w + mca_recycle_dim1_w
)



# Fit all models
models <- lapply(formulas, fit_svyolr_one, data = df_reg, weights_var = "weights")

des_all <- survey::svydesign(ids = ~1, weights = ~weights, data = df_reg)

gof_list <- lapply(models, function(m) gof_svyolr_wald(m, des_all))



for (nm in names(models)) {
  m <- models[[nm]]
  g <- gof_list[[nm]]
  gof_rows[[nm]] <- c(
    NROW(m$fitted.values),
    round(sum(weights(des_all)), 0),
    ifelse(is.na(g$F), NA, sprintf("%.2f", g$F)),
    paste0(g$df1, ", ", g$df2),
    ifelse(is.na(g$p), NA, format.pval(g$p, digits = 3))
  )
}



modelsummary(
  models,
  estimate  = "{estimate}{stars}",
  statistic = "({std.error})",
  stars     = c("*"=.05, "**"=.01, "***"=.001),
  coef_omit = "\\|",     # remove thresholds
  gof_omit  = ".*",      # remove default GOF (we add our own)
  add_rows  = gof_rows,
  output    = "05_results/all/CE_specs_side_by_side.html",
  title     = "CE ordered logit models (one specification per outcome)",
  notes     = c(
    "Survey-weighted ordered logit models (svyolr).",
    "Rows are the union of all predictors across specifications; blanks indicate predictors not included in that model.",
    "GOF: Wald-type global F computed from coef/vcov; Σw is sum of survey weights."
  )
)

#####################


formulas <- list(
  Reduce = ce1_reduce ~ male + age + edu + sec_home_owner + 
    mca_repair_dim1_w + mca_repair_dim2_w,

  `Second-hand` = ce2_2hand ~ age + urban + job + kids_13 + 
    motiv_2hand_cheap + motiv_2hand_easy + motiv_2hand_enviro + motiv_2hand_social + 
    motiv_2hand_none + barrier_2hand_expensive + barrier_2hand_trust + barrier_2hand_none,

  Repair = ce3_repair ~ age + know + sec_home_owner + sec_income +
    barrier_repair_expensive + barrier_repair_available + barrier_repair_none + 
    motiv_repair_convinient + motiv_repair_easy + motiv_repair_enviro + 
    motiv_repair_peer + motiv_repair_none,

  Share = ce4_share ~ male + age + edu + job + know + motiv_repair_enviro + motiv_repair_peer + 
    barrier_repair_peer + barrier_repair_none + mca_refuse_dim1_w + mca_repair_dim1_w + 
    mca_repair_dim2_w + mca_recycle_dim1_w,

  Donate = ce5_donate ~ male + age + urban + edu + know + kids_13 + motiv_recycle_enviro + 
    barrier_recycle_effort + barrier_recycle_none + mca_refuse_dim1_w + 
    mca_repair_dim1_w + mca_repair_dim2_w + mca_recycle_dim1_w,

  `Creative reuse` = ce6_recycle ~ male + urban + edu + motiv_recycle_enviro + motiv_recycle_cheap +
    motiv_recycle_peer + barrier_recycle_none + mca_refuse_dim1_w + mca_refuse_dim2_w +
    mca_repair_dim1_w + mca_recycle_dim1_w
)



# Fit all models
models <- lapply(formulas, fit_svyolr_one, data = df_reg, weights_var = "weights")

des_all <- survey::svydesign(ids = ~1, weights = ~weights, data = df_reg)

gof_list <- lapply(models, function(m) gof_svyolr_wald(m, des_all))



for (nm in names(models)) {
  m <- models[[nm]]
  g <- gof_list[[nm]]
  gof_rows[[nm]] <- c(
    NROW(m$fitted.values),
    round(sum(weights(des_all)), 0),
    ifelse(is.na(g$F), NA, sprintf("%.2f", g$F)),
    paste0(g$df1, ", ", g$df2),
    ifelse(is.na(g$p), NA, format.pval(g$p, digits = 3))
  )
}



modelsummary(
  models,
  estimate  = "{estimate}{stars}",
  statistic = "({std.error})",
  stars     = c("*"=.05, "**"=.01, "***"=.001),
  coef_omit = "\\|",     # remove thresholds
  gof_omit  = ".*",      # remove default GOF (we add our own)
  add_rows  = gof_rows,
  output    = "05_results/all/CE_specs_side_by_side.html",
  title     = "CE ordered logit models (one specification per outcome)",
  notes     = c(
    "Survey-weighted ordered logit models (svyolr).",
    "Rows are the union of all predictors across specifications; blanks indicate predictors not included in that model.",
    "GOF: Wald-type global F computed from coef/vcov; Σw is sum of survey weights."
  )
)





###########################################################################################################
### Simple model function
#############################

run_ordinal_models <- function(
  model_name,
  outcomes,
  predictors,
  data = df_reg,
  weights_var = "weights",
  file,
  folder = ".",
  outcome_levels = c("Never","Rarely","Sometimes","Often")
) {

  suppressPackageStartupMessages({
    library(dplyr)
    library(survey)
    library(modelsummary)
  })

  # ---- 0) Validate & build output path ----
  stopifnot(is.character(folder), length(folder) == 1, nzchar(folder))
  stopifnot(is.character(file),   length(file)   == 1, nzchar(file))

  if (!grepl("\\.html?$", file, ignore.case = TRUE)) file <- paste0(file, ".html")
  dir.create(folder, showWarnings = FALSE, recursive = TRUE)

  output_path <- normalizePath(file.path(folder, file), mustWork = FALSE)
  message("Saving table to: ", output_path)

  # ---- 1) Ensure outcomes are ordered factors ----
  make_outcome_ordered <- function(x) {
    if (is.ordered(x) && identical(levels(x), outcome_levels)) return(x)

    if (is.factor(x) || is.character(x)) {
      x_chr <- as.character(x)
      if (all(na.omit(x_chr) %in% outcome_levels)) return(ordered(x_chr, levels = outcome_levels))

      suppressWarnings(x_int <- as.integer(x_chr))
      if (all(is.na(x_chr) | x_int %in% 0:3)) return(ordered(x_int, levels = 0:3, labels = outcome_levels))

      stop("Outcome not recognized as 0-3 or labeled Never..Often.")
    }

    if (is.numeric(x) || is.integer(x)) return(ordered(as.integer(x), levels = 0:3, labels = outcome_levels))
    stop("Unsupported outcome type.")
  }

  df <- data
  for (y in outcomes) df[[y]] <- make_outcome_ordered(df[[y]])

  # ---- 2) Survey design ----
  des <- svydesign(ids = ~1, weights = as.formula(paste0("~", weights_var)), data = df)

  # ---- 3) Fit svyolr models ----
  make_formula <- function(y) as.formula(paste0(y, " ~ ", paste(predictors, collapse = " + ")))

  models <- lapply(outcomes, function(y) {
    fml <- make_formula(y)
    m <- svyolr(formula = fml, design = des)
    m$call$formula <- fml
    m
  })
  names(models) <- outcomes

  # ---- 4) GOF (robust Wald F from coef/vcov) ----
  gof_one <- function(m) {
    n_sample   <- NROW(m$fitted.values)
    n_weighted <- round(sum(weights(des)), 0)

    b <- coef(m); b <- b[!grepl("\\|", names(b))]
    df2 <- survey::degf(des)

    if (length(b) == 0) return(c(n_sample, n_weighted, NA, paste0(NA,", ",df2), NA))

    V <- vcov(m); V <- V[names(b), names(b), drop = FALSE]
    Vinv <- tryCatch(solve(V), error = function(e) NULL)
    df1 <- length(b)

    if (is.null(Vinv)) return(c(n_sample, n_weighted, NA, paste0(df1,", ",df2), NA))

    W <- as.numeric(t(b) %*% Vinv %*% b)
    Fval <- W / df1
    pval <- pf(Fval, df1=df1, df2=df2, lower.tail=FALSE)

    c(n_sample, n_weighted, sprintf("%.2f", Fval), paste0(df1,", ",df2), format.pval(pval, digits=3))
  }

  gof_mat <- do.call(cbind, lapply(models, gof_one))
  gof_rows <- data.frame(
    term = c("N (sample)", "N (weighted, Σw)", "Global F (Wald)", "Global df", "Global p-value"),
    gof_mat,
    stringsAsFactors = FALSE
  )
  colnames(gof_rows)[-1] <- names(models)

  # ---- 5) Write the HTML file ----
  modelsummary(
    models,
    estimate  = "{estimate}{stars}",
    statistic = "({std.error})",
    stars     = c("*"=.05,"**"=.01,"***"=.001),
    coef_omit = "\\|",
    gof_omit  = ".*",
    add_rows  = gof_rows,
    output    = output_path,
    title     = model_name,
    notes     = c(
      "Survey-weighted ordered logit models (svyolr).",
      "Design-based standard errors.",
      "GOF: Wald-type global F computed from coef/vcov."
    )
  )

  # ---- 6) Assert save succeeded ----
  if (!file.exists(output_path)) {
    stop("File was NOT created. Check folder permissions / working directory.")
  } else {
    message("Saved OK : ", output_path)
  }

  invisible(models)
}



soc_eco_vars <- c("male", "age", "urban", "edu", "job", "know", "kids_13",
                  "sec_home_owner", "sec_social_net", "sec_income")

soc_eco_vars2 <- c("male", "age", "urban", "edu2", "job", "know2", "kids_13",
                  "sec_home_owner", "sec_social_net", "sec_income")

##############################################

run_ordinal_models(
  model_name = "SEC only",
  outcomes   = ce_vars,
  predictors = soc_eco_vars,
  data       = df_reg,
  folder     = "05_results/blocks",
  file       = "sec_full.html"
)



run_ordinal_models(
  model_name = "SEC only simple",
  outcomes   = ce_vars,
  data       = df_reg,
  predictors = soc_eco_vars2,
  file       = "sec_simple_full.html",
  folder = paste0(results_dir,'/blocks')
)

run_ordinal_models(
  model_name = "Attitudes only",
  outcomes   = ce_vars,
  predictors = c(att_vars),
  file       = "att_full.html",
  folder = paste0(results_dir,'/blocks')
)

run_ordinal_models(
  model_name = "Norms only",
  outcomes   = ce_vars,
  predictors = norm_vars,
  file       = "norm.html",
  folder = paste0(results_dir,'/blocks')
)

run_ordinal_models(
  model_name = "Product characteristics",
  outcomes   = ce_vars,
  predictors = prod_char_vars,
  file       = "prod.html",
  folder = paste0(results_dir,'/blocks')
)

run_ordinal_models(
  model_name = "TPB full specification",
  outcomes   = ce_vars,
  predictors = c(att_vars, norm_vars, prod_char_vars),
  file       = "tpb_full.html",
  folder = paste0(results_dir,'/blocks')
)


















