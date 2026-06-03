library(FactoMineR)
library(factoextra)

## ------------------------------------------------------
## 1. Create MCA dataset
## ------------------------------------------------------

dummy_refuse <- df_num[, c(motiv_2hand_var,
                           barrier_2hand_var)]

dummy_refuse <- as.data.frame(dummy_refuse)

dummy_refuse[] <- lapply(dummy_refuse, function(x) {
  factor(x, levels = c(0, 1))
})

#######################################################

dummy_repair <- df_num[, c(motiv_repair_var,
                barrier_repair_var)]

dummy_repair <- as.data.frame(dummy_repair)

dummy_repair[] <- lapply(dummy_repair, function(x) {
  factor(x, levels = c(0, 1))
})

#######################################################

dummy_recycle<- df_num[, c(motiv_recycle_var,
                barrier_recycle_var)]

dummy_recycle <- as.data.frame(dummy_recycle)

dummy_recycle[] <- lapply(dummy_recycle, function(x) {
  factor(x, levels = c(0, 1))
})


#########################################################

dummy_sec<- df_num[, c('sec_home_owner', 'sec_social_net')]

dummy_sec <- as.data.frame(dummy_sec)

dummy_sec[] <- lapply(dummy_sec, function(x) {
  factor(x, levels = c(0, 1))
})



dummy_sec1<- df_num[, c('sec_income')]

dummy_sec1 <- as.data.frame(dummy_sec1)

dummy_sec1[] <- lapply(dummy_sec1, function(x) {
  factor(x, levels = c(0,  0.5, 1))
})

dummy_sec$sec_income <- dummy_sec1$sec_income




dummy_sec2<- df_num[, c('job')]

dummy_sec2 <- as.data.frame(dummy_sec2)

dummy_sec2[] <- lapply(dummy_sec2, function(x) {
  factor(x, levels = c(0,  0.5, 1))
})

dummy_sec$job <- dummy_sec2$job




dummy_sec3<- df_num[, c('edu')]

dummy_sec3 <- as.data.frame(dummy_sec3)

dummy_sec3[] <- lapply(dummy_sec3, function(x) {
  factor(x, levels = c(1,2,3,4))
})

dummy_sec$edu <- dummy_sec3$edu




##########################################################3
### SECOND HAND
################################

weights_refuse <- df_num$weights
weights_refuse <- weights_refuse / sum(weights_refuse) * nrow(dummy_refuse)

mca_refuse <- MCA(
  dummy_refuse,
  row.w = weights_refuse,
  graph = TRUE
)

mca_refuse$eig


mca_refuse$var$contrib
mca_refuse$var$cos2
mca_refuse$var$coord


df_num$mca_refuse_dim1_w <- NA
df_num$mca_refuse_dim2_w <- NA
df_num$mca_refuse_dim3_w <- NA

df_num$mca_refuse_dim1_w  <- mca_refuse$ind$coord[, 1]
df_num$mca_refuse_dim2_w  <- mca_refuse$ind$coord[, 2]
df_num$mca_refuse_dim3_w  <- mca_refuse$ind$coord[, 3]


var_barrier_refuse2 <- c('mca_refuse_dim1_w', 'mca_refuse_dim2_w')
var_barrier_refuse2 <- c('mca_refuse_dim1_w', 'mca_refuse_dim2_w', 'mca_refuse_dim3_w')


##########################################################3
###  REPAIR
################################
weights_refuse <- df_num$weights
weights_refuse <- weights_refuse / sum(weights_refuse) * nrow(dummy_refuse)

mca_repair <- MCA(
  dummy_repair,
  row.w = weights_refuse,
  graph = TRUE
)

mca_repair$eig


mca_repair$var$contrib
mca_repair$var$cos2
mca_repair$var$coord


df_num$mca_repair_dim1_w <- NA
df_num$mca_repair_dim2_w <- NA
df_num$mca_repair_dim3_w <- NA

df_num$mca_repair_dim1_w  <- mca_repair$ind$coord[, 1]
df_num$mca_repair_dim2_w  <- mca_repair$ind$coord[, 2]
df_num$mca_repair_dim3_w  <- mca_repair$ind$coord[, 3]


var_barrier_repair2 <- c('mca_repair_dim1_w', 'mca_repair_dim2_w')
var_barrier_repair2 <- c('mca_repair_dim1_w', 'mca_repair_dim2_w', 'mca_repair_dim3_w')



##########################################################3
###  RECYCLE
################################
weights_refuse <- df_num$weights
weights_refuse <- weights_refuse / sum(weights_refuse) * nrow(dummy_refuse)

mca_recycle <- MCA(
  dummy_recycle,
  row.w = weights_refuse,
  graph = TRUE
)

mca_recycle$eig


mca_recycle$var$contrib
mca_recycle$var$cos2
mca_recycle$var$coord


df_num$mca_recycle_dim1_w <- NA
df_num$mca_recycle_dim2_w <- NA
df_num$mca_recycle_dim3w <- NA

df_num$mca_recycle_dim1_w  <- mca_recycle$ind$coord[, 1]
df_num$mca_recycle_dim2_w  <- mca_recycle$ind$coord[, 2]
df_num$mca_recycle_dim3_w  <- mca_recycle$ind$coord[, 3]




var_barrier_recycle2 <- c('mca_recycle_dim1_w', 'mca_recycle_dim2_w')
var_barrier_recycle2 <- c('mca_recycle_dim1_w', 'mca_recycle_dim2_w', 'mca_recycle_dim3_w')


##############################
## sec
#################################

# mca_sec <- MCA(
#   dummy_sec,
#   row.w = weights_refuse,
#   graph = TRUE
# )


# mca_sec$eig


# mca_sec$var$contrib
# mca_sec$var$cos2
# mca_sec$var$coord


# df_num$mca_sec_dim1_w <- NA

# df_num$mca_sec_dim1_w  <- mca_sec$ind$coord[, 1]


# var_barrier_refuse2 <- c('mca_sec_dim1_w')




########################################################

dummy_pol1 <- df_num[, c(pol_actions_var)]

dummy_pol1 <- as.data.frame(dummy_pol1)

dummy_pol1[] <- lapply(dummy_pol1, function(x) {
  factor(x, levels = c(0, 1))
})



dummy_pol2 <- df_num[, c(pol_incenti_var)]

dummy_pol2 <- as.data.frame(dummy_pol2)

dummy_pol2[] <- lapply(dummy_pol2, function(x) {
  factor(x, levels = c(0, 1))
})


dummy_pol3 <- df_num[, c(pol_service_var)]

dummy_pol3 <- as.data.frame(dummy_pol3)

dummy_pol3[] <- lapply(dummy_pol3, function(x) {
  factor(x, levels = c(0, 1))
})



##########################################################3
### poli
################################

mca_rpol1 <- MCA(
  dummy_pol1,
  row.w = weights_refuse,
  graph = TRUE
)

mca_rpol2 <- MCA(
  dummy_pol2,
  row.w = weights_refuse,
  graph = TRUE
)



mca_rpol3 <- MCA(
  dummy_pol3,
  row.w = weights_refuse,
  graph = TRUE
)

mca_rpol1$eig
mca_rpol2$eig
mca_rpol3$eig


mca_rpol1$var$contrib[,1:3]
mca_rpol2$var$contrib[,1:3]
mca_rpol3$var$contrib[,1:3]


mca_rpol1$var$coord[, 1:3]
mca_rpol1$var$cos2[, 1:3]

mca_rpol2$var$coord[, 1:3]
mca_rpol2$var$cos2[, 1:3]

mca_rpol3$var$coord[, 1:3]
mca_rpol3$var$cos2[, 1:3]



df_num$mca_mca_rpol1_w <- NA
df_num$mca_mca_rpol1_w <- NA
df_num$mca_mca_rpol1_w <- NA

df_num$mca_mca_rpol1_w  <- mca_rpol1$ind$coord[, 1]
df_num$mca_mca_rpol1_w  <- mca_rpol2$ind$coord[, 1]
df_num$mca_mca_rpol1_w  <- mca_rpol3$ind$coord[, 1]


var_pol <- c('mca_mca_rpol1_w', 'mca_mca_rpol1_w','mca_mca_rpol1_w')

