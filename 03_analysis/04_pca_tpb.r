library(FactoMineR)
library(factoextra)
library(lavaan)
att_norm_vars <- c(
  "att2_2hand", "att4_care", "att5_donate",
  "norm1_enviro", "norm2_waste", "norm3_climate", "norm4_lifestyle"
)

pca_attnorm_data <- df_num[, c(att_norm_vars, "weights")]

# safer numeric conversion (keeps NA)
pca_attnorm_data[att_norm_vars] <- lapply(pca_attnorm_data[att_norm_vars], function(x) as.numeric(as.character(x)))
pca_attnorm_data$weights <- as.numeric(pca_attnorm_data$weights)

keep_attnorm <- complete.cases(pca_attnorm_data[, att_norm_vars]) & !is.na(pca_attnorm_data$weights)

X <- pca_attnorm_data[keep_attnorm, att_norm_vars]
w <- pca_attnorm_data$weights[keep_attnorm]

# normalize weights to sum to N (FactoMineR expects relative weights)
w <- w / sum(w) * nrow(X)

pca_attnorm <- PCA(X, row.w = w, scale.unit = TRUE, graph = FALSE)

# inspect
pca_attnorm$eig
round(pca_attnorm$var$coord[, 1:3], 3)
round(pca_attnorm$var$contrib[, 1:3], 3)
round(pca_attnorm$var$cos2[, 1:3], 3)

fviz_eig(pca_attnorm)
fviz_pca_var(pca_attnorm, repel = TRUE)
fviz_pca_biplot(pca_attnorm, col.ind = "grey70", col.var = "red", repel = TRUE)

# store scores
df_num$attnorm_pc1 <- NA_real_
df_num$attnorm_pc2 <- NA_real_

df_num$attnorm_pc1[keep_attnorm] <- pca_attnorm$ind$coord[, 1]
df_num$attnorm_pc2[keep_attnorm] <- pca_attnorm$ind$coord[, 2]

# z-scores
df_num$attnorm_pc1_z <- NA_real_
df_num$attnorm_pc2_z <- NA_real_
df_num$attnorm_pc1_z[keep_attnorm] <- scale(df_num$attnorm_pc1[keep_attnorm])[,1]
df_num$attnorm_pc2_z[keep_attnorm] <- scale(df_num$attnorm_pc2[keep_attnorm])[,1]

#PCA does not test “attitudes ≠ norms”. It just gives components.


library(psych)

att_vars  <- c("att2_2hand", "att4_care", "att5_donate")
norm_vars <- c("norm1_enviro", "norm2_waste", "norm3_climate", "norm4_lifestyle")
all_vars  <- c(att_vars, norm_vars)

X <- df_num[, all_vars]

# 1-factor vs 2-factor EFA using polychorics
fa1 <- fa(X, nfactors = 1, fm = "minres", rotate = "oblimin", cor = "poly")
fa2 <- fa(X, nfactors = 2, fm = "minres", rotate = "oblimin", cor = "poly")

fa1
fa2

# Look at:
# - RMSEA, TLI, RMSR improvement
# - whether factor 1 corresponds mostly to attitudes and factor 2 to norms (simple structure)



att_vars  <- c("att1_need", "att2_2hand", "att3_value_neg","att4_care", "att5_donate")
norm_vars <- c("norm1_enviro", "norm2_waste", "norm3_climate", "norm4_lifestyle", "norm5_minimalist_neg")
all_vars  <- c(att_vars, norm_vars)

# Keep complete cases for the items + weight
dat <- df_num[, c(all_vars, "weights")]
dat <- dat[complete.cases(dat[, all_vars]) & !is.na(dat$weights), ]

# Declare as ordered (recommended)
dat[all_vars] <- lapply(dat[all_vars], ordered)

# Model 1: one factor
m1 <- '
CE_orient =~ att1_need + att2_2hand + att3_value_neg+att4_care + att5_donate +
             norm1_enviro + norm2_waste + norm3_climate + norm4_lifestyle + norm5_minimalist_neg
'

# Model 2: two correlated factors
m2 <- '
Att =~ att1_need + att2_2hand +att3_value_neg+ att4_care + att5_donate
Norm =~ norm1_enviro + norm2_waste + norm3_climate + norm4_lifestyle + norm5_minimalist_neg
Att ~~ Norm
'

fit1 <- cfa(m1, data = dat, ordered = all_vars,
            estimator = "WLSMV", sampling.weights = "weights")

fit2 <- cfa(m2, data = dat, ordered = all_vars,
            estimator = "WLSMV", sampling.weights = "weights")

summary(fit1, fit.measures = TRUE, standardized = TRUE)
summary(fit2, fit.measures = TRUE, standardized = TRUE)

# Compare nested models (difference test for scaled statistics)
anova(fit1, fit2)
# or explicitly:
lavTestLRT(fit1, fit2)



