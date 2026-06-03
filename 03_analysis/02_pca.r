library(Hmisc)
library(tidyverse)
library(ggplot2)
library(corrplot)
library(psych)
library(factoextra)
library(FactoMineR)
library(likert) 
library(ggridges)
library(GGally)

##########################################################
weighted_alpha_cov <- function(cov_mat) {
  
  k <- ncol(cov_mat)
  
  item_variances <- diag(cov_mat)
  
  total_variance <- sum(cov_mat)
  
  alpha <- (k / (k - 1)) * (1 - sum(item_variances) / total_variance)
  
  return(list(
    alpha_raw = alpha,
    n_items = k,
    sum_item_variances = sum(item_variances),
    total_scale_variance = total_variance
  ))
}


weighted_alpha_from_items <- function(data, items, weight_var="weights") {

  d <- data[, c(items, weight_var)]
  d <- d[complete.cases(d), ]

  X <- as.matrix(d[, items])
  w <- as.numeric(d[[weight_var]])
  w <- w / sum(w)

  mu <- colSums(X * w)
  Xc <- sweep(X, 2, mu, "-")
  cov_w <- t(Xc) %*% (Xc * w)

  k <- ncol(cov_w)

  # Raw alpha
  alpha_raw <- (k/(k-1)) * (1 - sum(diag(cov_w))/sum(cov_w))

  # Correlation matrix + standardized alpha
  sd_w <- sqrt(diag(cov_w))
  cor_w <- cov_w / (sd_w %o% sd_w)

  r_bar <- mean(cor_w[lower.tri(cor_w)], na.rm = TRUE)
  alpha_std <- (k * r_bar) / (1 + (k - 1) * r_bar)

  # If 2 items, also return inter-item r
  r_2item <- if (k == 2) cor_w[1,2] else NA

  list(
    items = items,
    n_items = k,
    alpha_raw = alpha_raw,
    alpha_standardized = alpha_std,
    avg_interitem_r = r_bar,
    interitem_r_if_2items = r_2item
  )
}


###########################################################
#####
######## NORMS
#####
#######################################################

###############################
### Norms
#######################################

#######################################################################

fa_norm <- fa(df_num[, norm_vars], 
  nfactors = 1, fm = "ml", rotate = "oblimin")

X <- df_num[, norm_vars]
keep <- complete.cases(X) & !is.na(df_num$weights)

X_cc <- X[keep, ]
w_cc <- df_num$weights[keep]

pc <- polychoric(X_cc, weight = w_cc)  # returns $rho

fa_norm_0 <- fa(
  pc$rho,
  nfactors = 1,
  fm       = "minres",
  rotate   = "oblimin",
  n.obs    = nrow(X_cc)                
)
fa_norm_0


fa_norm_1 <- fa(df_num[, norm_vars], 
          nfactors=1, fm="minres", 
          rotate="oblimin", cor="poly")

fa_norm_2 <- fa(df_num[, norm_vars], 
          nfactors=2, fm="minres", 
          rotate="oblimin", cor="poly")

fa_norm_1; fa_norm_2



##################################
fa_norm_all <- fa(df_num[, 
  c("norm1_enviro", "norm2_waste", "norm3_climate",
 "norm4_lifestyle", "norm5_minimalist_neg")], 
          nfactors=1, fm="minres", rotate="oblimin", cor="poly")

fa_norm_a <- fa(df_num[, 
  c(#"norm1_enviro",
     "norm2_waste", "norm3_climate",
 "norm4_lifestyle", "norm5_minimalist_neg")], 
          nfactors=1, fm="minres", rotate="oblimin", cor="poly")


fa_norm_b <- fa(df_num[, 
  c("norm1_enviro", 
  #"norm2_waste", 
  "norm3_climate",
 "norm4_lifestyle", "norm5_minimalist_neg")], 
          nfactors=1, fm="minres", rotate="oblimin", cor="poly")

fa_norm_c <- fa(df_num[, 
  c("norm1_enviro", 
  "norm2_waste", 
  #"norm3_climate",
 "norm4_lifestyle", "norm5_minimalist_neg")], 
          nfactors=1, fm="minres", rotate="oblimin", cor="poly")

fa_norm_c <- fa(df_num[, 
  c("norm1_enviro", 
  "norm2_waste", 
  "norm3_climate",
 #"norm4_lifestyle", 
 "norm5_minimalist_neg")], 
          nfactors=1, fm="minres", rotate="oblimin", cor="poly")

fa_norm_d <- fa(df_num[, 
  c("norm1_enviro", 
  "norm2_waste", 
  "norm3_climate",
 "norm4_lifestyle"
 #"norm5_minimalist_neg"
 )], 
          nfactors=1, fm="minres", rotate="oblimin", cor="poly")

fa_norm_all; fa_norm_a; fa_norm_b; fa_norm_c; fa_norm_d

#######################################

fa_norm <- fa(df_num[, c("norm1_enviro",
                       "norm2_waste", 
                       "norm3_climate",
                       "norm4_lifestyle")], 
  nfactors = 1, fm = "ml", rotate = "oblimin")

X <- df_num[, c("norm1_enviro",
                       "norm2_waste", 
                       "norm3_climate",
                       "norm4_lifestyle")]
keep <- complete.cases(X) & !is.na(df_num$weights)

X_cc <- X[keep, ]
w_cc <- df_num$weights[keep]

pc <- polychoric(X_cc, weight = w_cc)  # returns $rho

fa_norm_0 <- fa(
  pc$rho,
  nfactors = 1,
  fm       = "minres",
  rotate   = "oblimin",
  n.obs    = nrow(X_cc)                
)
fa_norm_0

weighted_alpha_from_items(df_num, c("norm1_enviro",
                       "norm2_waste", 
                       "norm3_climate",
                       "norm4_lifestyle"))

norm_vars_tight <- c(
  "norm1_enviro",
  "norm3_climate",
  "norm4_lifestyle"
)

weighted_alpha_from_items(df_num, norm_vars_tight)

df_num <- df_num %>%
  mutate(
    norm_index = rowMeans(across(all_of(norm_vars_tight)), na.rm = TRUE)
  )


weighted_alpha_from_items(df_num, c("norm1_enviro","norm3_climate"))
weighted_alpha_from_items(df_num, c("norm4_lifestyle","norm2_waste"))



###############################
### Attitudes
#######################################
fa_att <- fa(df_num[, att_vars], 
  nfactors = 1, fm = "ml", rotate = "oblimin")

X <- df_num[, att_vars]
keep <- complete.cases(X) & !is.na(df_num$weights)

X_cc <- X[keep, ]
w_cc <- df_num$weights[keep]

pc <- polychoric(X_cc, weight = w_cc)  # returns $rho

fa_att_0 <- fa(
  pc$rho,
  nfactors = 1,
  fm       = "minres",
  rotate   = "oblimin",
  n.obs    = nrow(X_cc)                
)
fa_att_0


fa_att_1 <- fa(df_num[, att_vars], 
          nfactors=1, fm="minres", 
          rotate="oblimin", cor="poly")

fa_att_2 <- fa(df_num[, att_vars],
          nfactors=2, fm="minres", 
          rotate="oblimin", cor="poly")

fa_att_1; fa_att_2


##################################
fa_att_all <- fa(df_num[, 
  c("att2_2hand", 
    "att3_value_neg", 
    "att4_care" ,   
      "att5_donate")], 
          nfactors=1, fm="minres", rotate="oblimin", cor="poly")

fa_att_a <- fa(df_num[, 
  c(#"att2_2hand", 
    "att3_value_neg", 
    "att4_care" ,   
      "att5_donate")], 
          nfactors=1, fm="minres", rotate="oblimin", cor="poly")


fa_att_b <- fa(df_num[, 
  c("att2_2hand", 
    #"att3_value_neg", 
    "att4_care" ,   
      "att5_donate")], 
          nfactors=1, fm="minres", rotate="oblimin", cor="poly")


fa_att_c <- fa(df_num[, 
  c("att2_2hand", 
    "att3_value_neg", 
    #"att4_care" ,   
      "att5_donate")], 
          nfactors=1, fm="minres", rotate="oblimin", cor="poly")


fa_att_d <- fa(df_num[, 
  c("att2_2hand", 
    "att3_value_neg", 
    "att4_care" #,   
      #"att5_donate"
       )], 
          nfactors=1, fm="minres", rotate="oblimin", cor="poly")



fa_att_all; fa_att_a ; fa_att_b ; fa_att_c ; fa_att_d
############################################################3

X <- df_num[, c("att2_2hand" ,   "att4_care"  ,    "att5_donate"   )]
keep <- complete.cases(X) & !is.na(df_num$weights)

X_cc <- X[keep, ]
w_cc <- df_num$weights[keep]

pc <- polychoric(X_cc, weight = w_cc)  # returns $rho

fa_att_0 <- fa(
  pc$rho,
  nfactors = 1,
  fm       = "minres",
  rotate   = "oblimin",
  n.obs    = nrow(X_cc)                
)
fa_att_0


weighted_alpha_from_items(df_num, c(
  "att2_2hand","att4_care","att5_donate"
))


#############################################################
################ PRODS
###########################################



###############################
### PBCs
#######################################

fa_prod <- fa(df_num[, prod_char_vars], 
  nfactors = 1, fm = "ml", rotate = "oblimin")

X <- df_num[, prod_char_vars]
keep <- complete.cases(X) & !is.na(df_num$weights)

X_cc <- X[keep, ]
w_cc <- df_num$weights[keep]


pc <- polychoric(X_cc, weight = w_cc)  # returns $rho

fa_prod_0 <- fa(
  pc$rho,
  nfactors = 1,
  fm       = "minres",
  rotate   = "oblimin",
  n.obs    = nrow(X_cc)                
)
fa_prod_0


fa_prod_1 <- fa(df_num[, prod_char_vars], 
          nfactors=1, fm="minres", 
          rotate="oblimin", cor="poly")

fa_prod_2 <- fa(df_num[, prod_char_vars], 
          nfactors=2, fm="minres", 
          rotate="oblimin", cor="poly")

fa_prod_3 <- fa(df_num[, prod_char_vars], 
          nfactors=3, fm="minres", 
          rotate="oblimin", cor="poly")

fa_prod_1; fa_prod_2; fa_prod_3
  
  
##################################
fa_prod_all <- fa(df_num[, 
  c("prod1_price", "prod2_eol1", "prod3_repair", 
  "prod4_durable", "prod5_mantain", "prod6_materials",
   "prod7_package", "prod8_eol2")], 
          nfactors=2, fm="minres", rotate="oblimin", cor="poly")


########################################

fa_prod_a <- fa(df_num[, 
  c(#"prod1_price", 
  "prod2_eol1", "prod3_repair", 
  "prod4_durable", "prod5_mantain", "prod6_materials",
   "prod7_package", "prod8_eol2")], 
          nfactors=2, fm="minres", rotate="oblimin", cor="poly")


fa_prod_b <- fa(df_num[, 
  c("prod1_price", 
  #"prod2_eol1", 
  "prod3_repair", 
  "prod4_durable", "prod5_mantain", "prod6_materials",
   "prod7_package", "prod8_eol2")], 
          nfactors=2, fm="minres", rotate="oblimin", cor="poly")



fa_prod_c <- fa(df_num[, 
  c("prod1_price", 
  "prod2_eol1", 
  #"prod3_repair", 
  "prod4_durable", "prod5_mantain", "prod6_materials",
   "prod7_package", "prod8_eol2")], 
          nfactors=2, fm="minres", rotate="oblimin", cor="poly")



fa_prod_d <- fa(df_num[, 
  c("prod1_price", 
  "prod2_eol1", 
  "prod3_repair", 
  #"prod4_durable", 
  "prod5_mantain", "prod6_materials",
   "prod7_package", "prod8_eol2")], 
          nfactors=2, fm="minres", rotate="oblimin", cor="poly")



fa_prod_e <- fa(df_num[, 
  c("prod1_price", 
  "prod2_eol1", 
  "prod3_repair", 
  "prod4_durable", 
  #"prod5_mantain",
   "prod6_materials",
   "prod7_package", "prod8_eol2")], 
          nfactors=2, fm="minres", rotate="oblimin", cor="poly")



fa_prod_f <- fa(df_num[, 
  c("prod1_price", 
  "prod2_eol1", 
  "prod3_repair", 
  "prod4_durable", 
  "prod5_mantain", 
  #"prod6_materials",
   "prod7_package", "prod8_eol2")], 
          nfactors=2, fm="minres", rotate="oblimin", cor="poly")



fa_prod_g <- fa(df_num[, 
  c("prod1_price", 
  "prod2_eol1", 
  "prod3_repair", 
  "prod4_durable", "prod5_mantain", "prod6_materials",
   #"prod7_package", 
   "prod8_eol2")], 
          nfactors=2, fm="minres", rotate="oblimin", cor="poly")



fa_prod_h <- fa(df_num[, 
  c("prod1_price", 
  "prod2_eol1", 
  "prod3_repair", 
  "prod4_durable", "prod5_mantain", "prod6_materials",
   "prod7_package" 
   #"prod8_eol2"
   )], 
          nfactors=2, fm="minres", rotate="oblimin", cor="poly")


fa_prod_all;fa_prod_a;fa_prod_b;fa_prod_c;fa_prod_d;fa_prod_e;fa_prod_f;fa_prod_g;fa_prod_h


###############################
weighted_alpha_from_items(df_num, c("prod2_eol1","prod6_materials","prod7_package"))
weighted_alpha_from_items(df_num, c("prod4_durable","prod5_mantain","prod3_repair"))


#####################


X <- df_num[, c("prod2_eol1","prod6_materials","prod7_package")]
keep <- complete.cases(X) & !is.na(df_num$weights)

X_cc <- X[keep, ]
w_cc <- df_num$weights[keep]


pc <- polychoric(X_cc, weight = w_cc)  # returns $rho

fa_prod_1 <- fa(
  pc$rho,
  nfactors = 1,
  fm       = "minres",
  rotate   = "oblimin",
  n.obs    = nrow(X_cc)                
)
fa_prod_1


X <- df_num[, c("prod4_durable","prod5_mantain","prod3_repair")]
keep <- complete.cases(X) & !is.na(df_num$weights)

X_cc <- X[keep, ]
w_cc <- df_num$weights[keep]


pc <- polychoric(X_cc, weight = w_cc)  # returns $rho

fa_prod_2 <- fa(
  pc$rho,
  nfactors = 1,
  fm       = "minres",
  rotate   = "oblimin",
  n.obs    = nrow(X_cc)                
)
fa_prod_2
#######################################################
##  Diagnosis
##3


make_pbc_construct_diagnostics_table <- function(
  fa_sust, alpha_sust,
  fa_dur,  alpha_dur,
  items_sust = c("prod2_eol1","prod6_materials","prod7_package"),
  items_dur  = c("prod4_durable","prod5_mantain","prod3_repair"),
  labels = c(
    prod2_eol1      = "Recyclability",
    prod6_materials = "Made with recycled materials",
    prod7_package   = "Sustainable packaging",
    prod4_durable   = "Durability",
    prod5_mantain   = "Ease of maintenance",
    prod3_repair    = "Repairability"
  ),
  file  = "05_results/probits/PBC_construct_diagnostics.html",
  title = "Construct diagnostics for product-characteristics PBC indices",
  digits_load = 2,
  digits_val  = 3
) {
  suppressPackageStartupMessages({
    library(modelsummary)
  })

  # ---- helper: pull alpha + avg inter-item r from your alpha object ----
  parse_alpha <- function(a) {
    if (is.list(a) && !is.null(a$alpha_standardized)) {
      list(alpha = a$alpha_standardized, avg_r = a$avg_interitem_r)
    } else {
      list(alpha = as.numeric(a), avg_r = NA_real_)
    }
  }

  # ---- helper: build one panel (items + summary stats) ----
  build_panel <- function(fa_obj, alpha_obj, items, panel_name) {

    L <- as.matrix(unclass(fa_obj$loadings))
    if (ncol(L) != 1) stop("Expected a 1-factor fa object.")

    # reorder to match items vector
    L  <- L[items, , drop = FALSE]
    h2 <- as.numeric(fa_obj$communality[items])

    # variance accounted
    ss   <- if (!is.null(fa_obj$Vaccounted)) fa_obj$Vaccounted["SS loadings", 1] else NA_real_
    prop <- if (!is.null(fa_obj$Vaccounted)) fa_obj$Vaccounted["Proportion Var", 1] else NA_real_

    a <- parse_alpha(alpha_obj)

    # item rows
    item_names <- unname(ifelse(items %in% names(labels), labels[items], items))

    items_df <- data.frame(
      Construct = panel_name,
      Item      = item_names,
      Loading   = sprintf(paste0("%.", digits_load, "f"), as.numeric(L[, 1])),
      h2        = sprintf(paste0("%.", digits_load, "f"), h2),
      Value     = "",
      stringsAsFactors = FALSE
    )

    # summary rows (Value column only)
    summary_df <- data.frame(
      Construct = panel_name,
      Item      = c("Alpha (standardized)",
                    "Average inter-item r",
                    "SS loadings",
                    "Proportion variance explained"),
      Loading   = "",
      h2        = "",
      Value     = c(
        ifelse(is.na(a$alpha), "", sprintf(paste0("%.", digits_val, "f"), a$alpha)),
        ifelse(is.na(a$avg_r), "", sprintf(paste0("%.", digits_val, "f"), a$avg_r)),
        ifelse(is.na(ss),      "", sprintf(paste0("%.", digits_load, "f"), ss)),
        ifelse(is.na(prop),    "", sprintf(paste0("%.", digits_load, "f"), prop))
      ),
      stringsAsFactors = FALSE
    )

    rbind(items_df, summary_df)
  }

  panelA <- build_panel(fa_sust, alpha_sust, items_sust, "PBC – Sustainability")
  panelB <- build_panel(fa_dur,  alpha_dur,  items_dur,  "PBC – Durability")

  # spacer row
  spacer <- panelA[1, , drop = FALSE]
  spacer[,] <- ""
  spacer$Construct <- ""
  spacer$Item <- ""

  out_tbl <- rbind(panelA, spacer, panelB)

  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)

  # write HTML
  modelsummary::datasummary_df(
    out_tbl,
    output = file,
    title = title,
    notes = c(
      "Items are ordinal (0–3). Loadings and communalities (h²) are from 1-factor EFA using polychoric correlations (minres).",
      "For 3-item one-factor models, global fit indices (e.g., RMSEA/TLI) are not informative (df = 0); construct quality is assessed via loadings, h², and reliability/summary statistics."
    )
  )

  message("Saved: ", normalizePath(file, mustWork = FALSE))
  invisible(out_tbl)
}


a_s <- weighted_alpha_from_items(df_num, c("prod2_eol1","prod6_materials","prod7_package"))
a_d <- weighted_alpha_from_items(df_num, c("prod4_durable","prod5_mantain","prod3_repair"))

make_pbc_construct_diagnostics_table(
  fa_sust = fa_prod_1,
  alpha_sust = a_s,
  fa_dur = fa_prod_2,
  alpha_dur = a_d,
  file = "05_results/probits/PBC_construct_diagnostics.html"
)






############################
df_num <- df_num %>%
  mutate(

    pbc_sustainability = rowMeans(
      scale(across(c(
        prod2_eol1,
        prod6_materials,
        prod7_package
      ))),
      na.rm = TRUE
    ),

    pbc_durability = rowMeans(
      scale(across(c(
        prod4_durable,
        prod5_mantain,
        prod3_repair
      ))),
      na.rm = TRUE
    )

  )


########################################################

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


wtd_rescale_0_100 <- function(x, w, trim = 0.01) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  xx <- x[ok]; ww <- w[ok]

  if (length(xx) == 0) return(rep(NA_real_, length(x)))

  lo_q <- if (trim > 0) trim else 0
  hi_q <- if (trim > 0) (1 - trim) else 1

  lo <- wtd_quantile(xx, ww, probs = lo_q)
  hi <- wtd_quantile(xx, ww, probs = hi_q)

  # avoid divide-by-zero
  if (!is.finite(lo) || !is.finite(hi) || hi == lo) {
    out <- rep(NA_real_, length(x))
    out[ok] <- 50
    return(out)
  }

  z <- (x - lo) / (hi - lo)
  z <- pmin(1, pmax(0, z))     # clamp
  100 * z
}


make_wtd_groups <- function(x100, w,
                            labels2 = c("Low","High"),
                            labels3 = c("Low","Average","High"),
                            labels4 = c("Very low","Low","High","Very high"),
                            labels5 = c("Very low","Low","Medium","High","Very high")) {

  cuts2 <- wtd_quantile(x100, w, probs = c(.50))
  cuts3 <- wtd_quantile(x100, w, probs = c(1/3, 2/3))
  cuts4 <- wtd_quantile(x100, w, probs = c(.25, .50, .75))
  cuts5 <- wtd_quantile(x100, w, probs = c(.20, .40, .60, .80))

  list(
    cuts = list(cuts2 = cuts2, cuts3 = cuts3, cuts4 = cuts4, cuts5 = cuts5),

    g2 = cut(x100, breaks = c(-Inf, cuts2, Inf), labels = labels2, right = TRUE),
    g3 = cut(x100, breaks = c(-Inf, cuts3, Inf), labels = labels3, right = TRUE),
    g4 = cut(x100, breaks = c(-Inf, cuts4, Inf), labels = labels4, right = TRUE),
    g5 = cut(x100, breaks = c(-Inf, cuts5, Inf), labels = labels5, right = TRUE)
  )
}

# --- 0-100 scaling (trim=0.01 is robust; set trim=0 for strict min/max) ---
df_num <- df_num %>%
  mutate(
    pbc_sustainability_100 = wtd_rescale_0_100(pbc_sustainability, weights, trim = 0.01),
    pbc_durability_100     = wtd_rescale_0_100(pbc_durability,     weights, trim = 0.01)
  )

# --- make weighted groups for sustainability ---
grp_s <- make_wtd_groups(df_num$pbc_sustainability_100, df_num$weights,
                         labels2 = c("Low","High"),
                         labels3 = c("Low","Medium","High"),
                         labels4 = c("Very low","Low","High","Very high"),
                         labels5 = c("Very low","Low","Medium","High","Very high"))

df_num <- df_num %>%
  mutate(
    pbc_sust_g2 = grp_s$g2,
    pbc_sust_g3 = grp_s$g3,
    pbc_sust_g4 = grp_s$g4,
    pbc_sust_g5 = grp_s$g5
  )

# --- make weighted groups for durability ---
grp_d <- make_wtd_groups(df_num$pbc_durability_100, df_num$weights,
                         labels2 = c("Low","High"),
                         labels3 = c("Low","Medium","High"),
                         labels4 = c("Very low","Low","High","Very high"),
                         labels5 = c("Very low","Low","Medium","High","Very high"))

df_num <- df_num %>%
  mutate(
    pbc_dur_g2 = grp_d$g2,
    pbc_dur_g3 = grp_d$g3,
    pbc_dur_g4 = grp_d$g4,
    pbc_dur_g5 = grp_d$g5
  )

# optional: print the cutpoints used (useful for reporting)
grp_s$cuts
grp_d$cuts

################
summary(df_num$pbc_sustainability_100)
summary(df_num$pbc_durability_100)

table(df_num$pbc_sust_g4, useNA="ifany")
table(df_num$pbc_dur_g4, useNA="ifany")



#######################################################################################

fa_prod <- fa(df_num[, prod_char_vars], 
  nfactors = 1, fm = "ml", rotate = "oblimin")

X <- df_num[, prod_char_vars]
keep <- complete.cases(X) & !is.na(df_num$weights)

X_cc <- X[keep, ]
w_cc <- df_num$weights[keep]


pc <- polychoric(X_cc, weight = w_cc)  # returns $rho

fa_prod_0 <- fa(
  pc$rho,
  nfactors = 2,
  fm       = "minres",
  rotate   = "oblimin",
  n.obs    = nrow(X_cc)                
)
fa_prod_0


loadings <- as.data.frame(unclass(fa_prod_0$loadings))
loadings$variable <- rownames(loadings)

# Rename columns clearly
colnames(loadings)[1:2] <- c("Factor1", "Factor2")

ggplot(loadings, aes(x = Factor1, y = Factor2)) +
  geom_hline(yintercept = 0, color = "gray70") +
  geom_vline(xintercept = 0, color = "gray70") +
  
  geom_point(size = 3, color = "#2C7FB8") +
  
  geom_text(aes(label = variable),
            size = 4,
            vjust = -0.7) +
  
  coord_equal() +
  
  labs(
    title = "Factor Loadings (Polychoric FA)",
    x = "Factor 1",
    y = "Factor 2"
  ) +
  
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )


ggplot(loadings, aes(x = 0, y = 0)) +
  geom_segment(aes(xend = Factor1, yend = Factor2),
               arrow = arrow(length = unit(0.25, "cm")),
               color = "#2C7FB8") +
  
  geom_text(aes(x = Factor1, y = Factor2, label = variable),
            size = 4,
            vjust = -0.5) +
  
  geom_hline(yintercept = 0, color = "gray70") +
  geom_vline(xintercept = 0, color = "gray70") +
  
  coord_equal() +
  
  labs(
    title = "Factor Structure (2-Factor Solution)",
    x = "Factor 1",
    y = "Factor 2"
  ) +
  
  theme_minimal(base_size = 14)



loadings <- as.data.frame(unclass(fa_prod_0$loadings))
loadings$variable <- rownames(loadings)

colnames(loadings)[1:2] <- c("Factor1", "Factor2")

loadings <- loadings %>%
  filter(abs(Factor1) > 0.3 | abs(Factor2) > 0.3)

library(grid)

ggplot(loadings) +
  
  # arrows from origin
  geom_segment(aes(x = 0, y = 0, xend = Factor1, yend = Factor2),
               arrow = arrow(length = unit(0.25, "cm")),
               linewidth = 0.7,
               color = "black") +
  
  # labels
  geom_text(aes(x = Factor1, y = Factor2, label = variable),
            size = 4,
            vjust = -0.6) +
  
  # reference lines
  geom_hline(yintercept = 0, color = "gray70", linewidth = 0.5) +
  geom_vline(xintercept = 0, color = "gray70", linewidth = 0.5) +
  
  coord_equal() +
  
  labs(
    title = "Factor Structure (Polychoric FA)",
    subtitle = "2-factor solution with oblimin rotation",
    x = "Factor 1",
    y = "Factor 2"
  ) +
  
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(size = 11),
    panel.grid.minor = element_blank()
  )

##############################################################
pc <- prcomp(df_num[, prod_char_vars],
             center = TRUE,
            scale. = TRUE)
attributes(pc)

# library(ggbiplot)
# ggbiplot(pc,
#               obs.scale = 1,
#               var.scale = 1,
#               groups = df_num$ce_group3,
#               ellipse = TRUE,
#               circle = TRUE,
#               ellipse.prob = 0.68)
# g <- g + scale_color_discrete(name = '')
# g <- g + theme(legend.direction = 'horizontal',
#                legend.position = 'top')


#############################################################



ce_vars <- c('ce1_reduce', 'ce2_2hand', 'ce3_repair',
             'ce4_share', 'ce5_donate', 'ce6_recycle')

ce_weights <- df_num[, c(ce_vars, "weights")]

ce_weights[ce_vars] <- lapply(ce_weights[ce_vars], as.numeric)
ce_weights$weights <- as.numeric(ce_weights$weights)

ce_weights <- dplyr::rename(ce_weights,
  Reduce  = ce1_reduce,
  Reuse   = ce2_2hand,
  Repair  = ce3_repair,
  Share   = ce4_share,
  Donate  = ce5_donate,
  Recycle = ce6_recycle
)

ce_vars_lab <- c("Reduce","Reuse","Repair","Share","Donate","Recycle")


#################

X <- as.matrix(ce_weights[, ce_vars_lab])
w <- ce_weights$weights

# normalize weights
w <- w / sum(w)

# weighted mean
mu <- colSums(X * w)

# center data
Xc <- sweep(X, 2, mu, "-")

# weighted covariance
cov_w <- t(Xc) %*% (Xc * w)

# convert to correlation
sd_w <- sqrt(diag(cov_w))
cor_w <- cov_w / (sd_w %o% sd_w)


##################
fa_rot_obli <- fa(
  r = cor_w,
  nfactors = 3,
  rotate = "oblimin",
  fm = "ml"
)


# fa_rot_vari <- fa(
#   r = cor_w,
#   nfactors = 2,
#   rotate = "varimax",
#   fm = "ml"
# )

fa_rot_obli
# fa_rot_vari

# print(fa_rot_vari$loadings, cutoff = 0.3)
print(fa_rot_obli$loadings, cutoff = 0.3)

##########################################


scores <- factor.scores(
  ce_weights[, ce_vars_lab],
  fa_rot_obli,
  method = "regression"
)


ce_weights$CE_factor1 <- scores$scores[,1]
ce_weights$CE_factor2 <- scores$scores[,2]



ce_weights$CE_index <- rowMeans(
  scale(cbind(ce_weights$CE_factor1,
              ce_weights$CE_factor2))
)



ce_weights$ce_overall <- df_num$ce_overall

df_num$CE_factor1<- scores$scores[,1]
df_num$CE_factor2<- scores$scores[,2]

df_num$CE_fa_index<- df_num$CE_factor2

###################################################################

vars_ce_pca <- ce_weights %>%
  select(
    CE_factor1,
    CE_factor2,
    CE_index,
    ce_overall,
    weights
  )

scatter_matrix <- ggpairs(
  vars_ce_pca,

  columns = 1:4, 

  mapping = aes(weight = weights),

  columnLabels = c(
    "CE Factor 1",
    "CE Factor 2",
    "CE index",
    "CE Mean"
  ),

  lower = list(
    continuous = wrap(
      "smooth",
      method = "lm",
      se = FALSE,
      alpha = 0.5,
      size = 0.3
    )
  ),

  diag = list(
    continuous = wrap(
      "densityDiag",
      alpha = 0.6
    )
  ),

  upper = list(
    continuous = wrap(
      "cor",
      size = 5
    )
  )
) +

theme_minimal() +

theme(
  strip.text = element_text(size = 12),
  axis.text = element_text(size = 8)
)

scatter_matrix <- scatter_matrix +
  theme(
    strip.text = element_text(size = 14),
    axis.text = element_text(size = 11),
    axis.title = element_text(size = 13),
    legend.position = "bottom"
  )

scatter_matrix




ggsave(
  filename = file.path(plots_dir, "20_pca_ce_matrix.png"),
  plot = scatter_matrix,
  width = 16,
  height = 8
)

#####################################################

att_vars
norm_vars
prod_char_vars

####################################################################

all_vars <- c(att_vars, 
    c( "norm1_enviro",
    "norm2_waste",
    "norm3_climate",
    "norm4_lifestyle" )) #prod_char_vars and norm5_minimalist_neg

pca_weights <- df_num[, c(all_vars, "weights")]

pca_weights[all_vars] <- lapply(pca_weights[all_vars], as.numeric)
pca_weights$weights <- as.numeric(pca_weights$weights)



ce_pca <- PCA(
  pca_weights %>% 
  select(-weights),
  row.w = pca_weights$weights,
  scale.unit = TRUE,
  graph = TRUE
)


plot(ce_pca, choix = "ind")   # individuals
plot(ce_pca, choix = "var", col.var = "red")



fviz_pca_biplot(ce_pca)

fviz_pca_biplot(ce_pca,
  col.ind = "grey70",
  col.var = "red",
  repel = TRUE
)

fviz_eig(ce_pca)


###############################3
## Analysis
######################

ce_pca$eig

factoextra::fviz_eig(ce_pca)

factoextra::fviz_pca_var(
  ce_pca,
  repel = TRUE
)

round(ce_pca$var$coord[,1:5], 3)

factoextra::fviz_contrib(
  ce_pca,
  choice = "var",
  axes = 1
)

factoextra::fviz_contrib(
  ce_pca,
  choice = "var",
  axes = 2
)


factoextra::fviz_contrib(
  ce_pca,
  choice = "var",
  axes = 3
)



factoextra::fviz_contrib(
  ce_pca,
  choice = "var",
  axes = 4
)


factoextra::fviz_contrib(
  ce_pca,
  choice = "var",
  axes = 5
)



#####################################
#################
att_vars
all_vars <- c(
  "att1_need" ,
       #"att2_2hand" ,
        "att4_care"   ,
           "att5_donate"   ,            "att3_value_neg",
    c( "norm1_enviro",  'norm2_waste',
        "norm3_climate",
    "norm4_lifestyle",'norm5_minimalist_neg' ),
  
  c("prod1_price", "prod2_eol1", "prod3_repair",
 "prod4_durable", "prod5_mantain", "prod6_materials", "prod7_package",  "prod8_eol2")  
  
  ) #prod_char_vars and norm5_minimalist_neg

pca_weights <- df_num[, c(all_vars, "weights")]

pca_weights[all_vars] <- lapply(pca_weights[all_vars], as.numeric)
pca_weights$weights <- as.numeric(pca_weights$weights)


##########################################################

X <- as.matrix(pca_weights %>% 
  select(-weights))

w <- pca_weights$weights

# normalize weights
w <- w / sum(w)

# weighted mean
mu <- colSums(X * w)

# center data
Xc <- sweep(X, 2, mu, "-")

# weighted covariance
cov_w <- t(Xc) %*% (Xc * w)

# convert to correlation
sd_w <- sqrt(diag(cov_w))
cor_w <- cov_w / (sd_w %o% sd_w)


##################
fa_rot_obli <- fa(
  r = cor_w,
  nfactors = 5,
  rotate = "oblimin",
  fm = "ml"
)


# fa_rot_vari <- fa(
#   r = cor_w,
#   nfactors = 3,
#   rotate = "varimax",
#   fm = "ml"
# )

fa_rot_obli



print(fa_rot_obli$loadings, cutoff = 0.2)
################################################################

att_all<- weighted_alpha_from_items(df_num, att_vars)
att3 <- weighted_alpha_from_items(df_num, c("att2_2hand", "att4_care", "att5_donate"))
att2 <- weighted_alpha_from_items(df_num, c("att2_2hand", "att5_donate"))


norm_all<- weighted_alpha_from_items(df_num, norm_vars)
norm3 <- weighted_alpha_from_items(df_num, c("norm1_enviro", "norm3_climate", "norm4_lifestyle"))
norm2 <- weighted_alpha_from_items(df_num, c("norm1_enviro", "norm3_climate"))


prod_all<- weighted_alpha_from_items(df_num, prod_char_vars)


att_all;norm_all; att3; att2; norm3; norm2;prod_all

##########################

items <- c("att2_2hand","att4_care","att5_donate",
           "norm1_enviro","norm3_climate","norm4_lifestyle")

lapply(df_num[items], table, useNA = "ifany")
lapply(df_num[items], function(x) prop.table(table(x)))



###############################
### PBCs
#######################################

fa_prod <- fa(df_num[, prod_char_vars], 
  nfactors = 1, fm = "ml", rotate = "oblimin")

X <- df_num[, prod_char_vars]
keep <- complete.cases(X) & !is.na(df_num$weights)

X_cc <- X[keep, ]
w_cc <- df_num$weights[keep]


pc <- polychoric(X_cc, weight = w_cc)  # returns $rho

fa_prod_0 <- fa(
  pc$rho,
  nfactors = 1,
  fm       = "minres",
  rotate   = "oblimin",
  n.obs    = nrow(X_cc)                
)
fa_prod_0


fa_prod_1 <- fa(df_num[, prod_char_vars], 
          nfactors=1, fm="minres", 
          rotate="oblimin", cor="poly")

fa_prod_2 <- fa(df_num[, prod_char_vars], 
          nfactors=2, fm="minres", 
          rotate="oblimin", cor="poly")

fa_prod_3 <- fa(df_num[, prod_char_vars], 
          nfactors=3, fm="minres", 
          rotate="oblimin", cor="poly")

fa_prod_1; fa_prod_2; fa_prod_3
  
  
##################################
fa_prod_all <- fa(df_num[, 
  c("prod1_price", "prod2_eol1", "prod3_repair", 
  "prod4_durable", "prod5_mantain", "prod6_materials",
   "prod7_package", "prod8_eol2")], 
          nfactors=2, fm="minres", rotate="oblimin", cor="poly")


########################################

fa_prod_a <- fa(df_num[, 
  c(#"prod1_price", 
  "prod2_eol1", "prod3_repair", 
  "prod4_durable", "prod5_mantain", "prod6_materials",
   "prod7_package", "prod8_eol2")], 
          nfactors=2, fm="minres", rotate="oblimin", cor="poly")


fa_prod_b <- fa(df_num[, 
  c("prod1_price", 
  #"prod2_eol1", 
  "prod3_repair", 
  "prod4_durable", "prod5_mantain", "prod6_materials",
   "prod7_package", "prod8_eol2")], 
          nfactors=2, fm="minres", rotate="oblimin", cor="poly")



fa_prod_c <- fa(df_num[, 
  c("prod1_price", 
  "prod2_eol1", 
  #"prod3_repair", 
  "prod4_durable", "prod5_mantain", "prod6_materials",
   "prod7_package", "prod8_eol2")], 
          nfactors=2, fm="minres", rotate="oblimin", cor="poly")



fa_prod_d <- fa(df_num[, 
  c("prod1_price", 
  "prod2_eol1", 
  "prod3_repair", 
  #"prod4_durable", 
  "prod5_mantain", "prod6_materials",
   "prod7_package", "prod8_eol2")], 
          nfactors=2, fm="minres", rotate="oblimin", cor="poly")



fa_prod_e <- fa(df_num[, 
  c("prod1_price", 
  "prod2_eol1", 
  "prod3_repair", 
  "prod4_durable", 
  #"prod5_mantain",
   "prod6_materials",
   "prod7_package", "prod8_eol2")], 
          nfactors=2, fm="minres", rotate="oblimin", cor="poly")



fa_prod_f <- fa(df_num[, 
  c("prod1_price", 
  "prod2_eol1", 
  "prod3_repair", 
  "prod4_durable", 
  "prod5_mantain", 
  #"prod6_materials",
   "prod7_package", "prod8_eol2")], 
          nfactors=2, fm="minres", rotate="oblimin", cor="poly")



fa_prod_g <- fa(df_num[, 
  c("prod1_price", 
  "prod2_eol1", 
  "prod3_repair", 
  "prod4_durable", "prod5_mantain", "prod6_materials",
   #"prod7_package", 
   "prod8_eol2")], 
          nfactors=2, fm="minres", rotate="oblimin", cor="poly")



fa_prod_h <- fa(df_num[, 
  c("prod1_price", 
  "prod2_eol1", 
  "prod3_repair", 
  "prod4_durable", "prod5_mantain", "prod6_materials",
   "prod7_package" 
   #"prod8_eol2"
   )], 
          nfactors=2, fm="minres", rotate="oblimin", cor="poly")


fa_prod_all;fa_prod_a;fa_prod_b;fa_prod_c;fa_prod_d;fa_prod_e;fa_prod_f;fa_prod_g;fa_prod_h







###############################
### BARRIER 2HAND
#######################################
barrier_vars <- c("barrier_2hand_expensive", "barrier_2hand_effort" ,   "barrier_2hand_available",
 "barrier_2hand_peer" ,     "barrier_2hand_secure" ,   "barrier_2hand_trust")

fa_2_hand_barrier <- fa(df_num[, 
  c("barrier_2hand_expensive", "barrier_2hand_effort" ,   "barrier_2hand_available",
 "barrier_2hand_peer" ,     "barrier_2hand_secure" ,   "barrier_2hand_trust") ], 
  nfactors = 1, fm = "ml", rotate = "oblimin")

X <- df_num[, c("barrier_2hand_expensive", "barrier_2hand_effort" ,   "barrier_2hand_available",
 "barrier_2hand_peer" ,     "barrier_2hand_secure" ,   "barrier_2hand_trust") ]

keep <- complete.cases(X) & !is.na(df_num$weights)

X_cc <- X[keep, ]
w_cc <- df_num$weights[keep]


pc <- polychoric(X_cc, weight = w_cc)  # returns $rho

fa_barrier_0 <- fa(
  pc$rho,
  nfactors = 1,
  fm       = "minres",
  rotate   = "oblimin",
  n.obs    = nrow(X_cc)                
)
fa_barrier_0


fa_barrier_1 <- fa(df_num[, barrier_vars], 
          nfactors=1, fm="minres", 
          rotate="oblimin", cor="poly")

fa_barrier_2 <- fa(df_num[, barrier_vars], 
          nfactors=2, fm="minres", 
          rotate="oblimin", cor="poly")



fa_barrier_0; fa_barrier_1; fa_barrier_2;


#####################################
##
#####  pca_effort
##
###################################

pca_effort <- c(
'barrier_2hand_effort',
'barrier_repair_effort',
'barrier_recycle_effort')


fa_effort <- fa(df_num[, pca_effort ], 
  nfactors = 1, fm = "ml", rotate = "oblimin")

X <- df_num[, pca_effort ]

keep <- complete.cases(X) & !is.na(df_num$weights)

X_cc <- X[keep, ]
w_cc <- df_num$weights[keep]


pc <- polychoric(X_cc, weight = w_cc)  # returns $rho

fa_effort_0 <- fa(
  pc$rho,
  nfactors = 1,
  fm       = "minres",
  rotate   = "oblimin",
  n.obs    = nrow(X_cc)                
)



fa_effort_1 <- fa(df_num[, pca_effort], 
          nfactors=1, fm="minres", 
          rotate="oblimin", cor="poly")


fa_effort_0; fa_effort_1

