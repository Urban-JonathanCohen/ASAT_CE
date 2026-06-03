############################################################
# WEIGHTED ANALYSIS OF BARRIERS AND POLICY COHERENCE
# FOR SECOND-HAND PRODUCT DATA
############################################################


#############################
# 1. PACKAGES
#############################

packages <- c(
  "tidyverse",
  "survey",
  "FactoMineR",
  "factoextra",
  "weights",
  "igraph",
  "ggraph"
)

installed <- packages %in% installed.packages()

if(any(!installed)){
  install.packages(packages[!installed])
}

lapply(packages, library, character.only = TRUE)



############################################################
# 2. VARIABLES
############################################################

# ---- SECOND-HAND BEHAVIOR ----
# 0 = Never
# 1 = Rarely
# 2 = Sometimes
# 3 = Often

behavior_var <- "ce2_2hand"

# ---- BARRIERS ----

barrier_2hand_var <- c(
  "barrier_2hand_expensive",
  "barrier_2hand_effort",
  "barrier_2hand_available",
  "barrier_2hand_peer",
  "barrier_2hand_secure",
  "barrier_2hand_trust"
)

# ---- POLICIES ----

pol_actions_var <- c(
  "pol_action_training",
  "pol_action_invest",
  "pol_action_labels",
  "pol_action_DIY",
  "pol_action_finance-hh"
)

# ---- WEIGHTS ----

weight_var <- "weights"



############################################################
# 3. CHECK VARIABLES
############################################################

all_vars <- c(
  behavior_var,
  barrier_2hand_var,
  pol_actions_var,
  weight_var
)

missing_vars <- all_vars[
  !all_vars %in% names(df_num)
]

if(length(missing_vars) > 0){

  stop(
    paste(
      "Missing variables:",
      paste(missing_vars, collapse = ", ")
    )
  )
}



############################################################
# 4. CONVERT VARIABLES
############################################################

# barriers and policies as numeric

df_num[barrier_2hand_var] <-
  lapply(
    df_num[barrier_2hand_var],
    as.numeric
  )

df_num[pol_actions_var] <-
  lapply(
    df_num[pol_actions_var],
    as.numeric
  )

# behavior variable as factor

df_num[[behavior_var]] <- factor(
  df_num[[behavior_var]],
  levels = c(0,1,2,3),
  labels = c(
    "Never",
    "Rarely",
    "Sometimes",
    "Often"
  )
)



############################################################
# 5. SURVEY DESIGN
############################################################

library(survey)

des <- svydesign(
  ids = ~1,
  weights = ~weights,
  data = df_num
)



############################################################
# PART A — WEIGHTED PROPORTIONS
############################################################

cat("\n")
cat("=================================================\n")
cat("WEIGHTED PROPORTIONS\n")
cat("=================================================\n")

weighted_props <- sapply(

  c(barrier_2hand_var,
    pol_actions_var),

  function(v){

    svymean(
      as.formula(
        paste0("~", v)
      ),
      design = des,
      na.rm = TRUE
    )
  }
)

print(weighted_props)



############################################################
# PART B — WEIGHTED CHI-SQUARE TESTS
############################################################

cat("\n")
cat("=================================================\n")
cat("WEIGHTED CHI-SQUARE TESTS\n")
cat("=================================================\n")

chi_results <- list()

for(b in barrier_2hand_var){

  for(p in pol_actions_var){

    formula_test <- as.formula(
      paste0("~", b, " + ", p)
    )

    test <- svychisq(
      formula_test,
      design = des
    )

    chi_results[[paste(b, p, sep = "_")]] <- test

    cat("\n")
    cat("--------------------------------------\n")
    cat("Barrier:", b, "\n")
    cat("Policy :", p, "\n")

    print(test)
  }
}



############################################################
# PART C — WEIGHTED LOGISTIC REGRESSIONS
############################################################

cat("\n")
cat("=================================================\n")
cat("WEIGHTED LOGISTIC REGRESSIONS\n")
cat("=================================================\n")

regression_results <- list()

for(p in pol_actions_var){

  predictors <- paste(
    barrier_2hand_var,
    collapse = " + "
  )

  formula_reg <- as.formula(
    paste0(
      "`", p, "`",
      " ~ ",
      predictors
    )
  )

  model <- svyglm(
    formula_reg,
    design = des,
    family = quasibinomial()
  )

  regression_results[[p]] <- model

  cat("\n")
  cat("#########################################\n")
  cat("POLICY:", p, "\n")
  cat("#########################################\n")

  print(summary(model))
}



############################################################
# PART D — COHERENCE INDEX
############################################################

# THEORY-DRIVEN MATCHES

df_num <- df_num %>%

  mutate(

    coherence_expensive =
      ifelse(
        barrier_2hand_expensive == 1 &
          `pol_action_finance-hh` == 1,
        1, 0
      ),

    coherence_effort =
      ifelse(
        barrier_2hand_effort == 1 &
          pol_action_DIY == 1,
        1, 0
      ),

    coherence_available =
      ifelse(
        barrier_2hand_available == 1 &
          pol_action_invest == 1,
        1, 0
      ),

    coherence_peer =
      ifelse(
        barrier_2hand_peer == 1 &
          pol_action_training == 1,
        1, 0
      ),

    coherence_secure =
      ifelse(
        barrier_2hand_secure == 1 &
          pol_action_labels == 1,
        1, 0
      ),

    coherence_trust =
      ifelse(
        barrier_2hand_trust == 1 &
          pol_action_labels == 1,
        1, 0
      )
  )



############################################################
# COUNT BARRIERS
############################################################

df_num$barrier_count <- rowSums(

  df_num[, barrier_2hand_var],

  na.rm = TRUE
)



############################################################
# COUNT COHERENT MATCHES
############################################################

coherence_vars <- c(
  "coherence_expensive",
  "coherence_effort",
  "coherence_available",
  "coherence_peer",
  "coherence_secure",
  "coherence_trust"
)

df_num$coherent_matches <- rowSums(
  df_num[, coherence_vars],
  na.rm = TRUE
)



############################################################
# COHERENCE INDEX
############################################################

df_num$coherence_index <- ifelse(
  df_num$barrier_count > 0,
  df_num$coherent_matches /
    df_num$barrier_count,
  NA
)



############################################################
# UPDATE SURVEY DESIGN
############################################################

des <- update(
  des,
  coherence_index =
    df_num$coherence_index
)



############################################################
# WEIGHTED MEAN COHERENCE
############################################################

cat("\n")
cat("=================================================\n")
cat("WEIGHTED COHERENCE INDEX\n")
cat("=================================================\n")

svymean(
  ~coherence_index,
  design = des,
  na.rm = TRUE
)



############################################################
# PART E — WEIGHTED MCA
############################################################

cat("\n")
cat("=================================================\n")
cat("WEIGHTED MCA\n")
cat("=================================================\n")

mca_vars <- c(
  barrier_2hand_var,
  pol_actions_var
)

mca_data <- df_num[, mca_vars]

# convert to factors

mca_data[] <- lapply(
  mca_data,
  factor
)

# normalize weights

weights_norm <-
  df_num$weights /
  sum(df_num$weights) *
  nrow(df_num)

mca_res <- MCA(
  mca_data,
  row.w = weights_norm,
  graph = FALSE
)



############################################################
# EIGENVALUES
############################################################

print(mca_res$eig)



############################################################
# MCA VARIABLE PLOT
############################################################

fviz_mca_var(
  mca_res,
  repel = TRUE
)



############################################################
# MCA BIPLOT
############################################################

fviz_mca_biplot(
  mca_res,
  repel = TRUE
)



############################################################
# PART F — WEIGHTED NETWORK ANALYSIS
############################################################

cat("\n")
cat("=================================================\n")
cat("WEIGHTED NETWORK ANALYSIS\n")
cat("=================================================\n")

network_vars <- c(
  barrier_2hand_var,
  pol_actions_var
)



############################################################
# WEIGHTED CORRELATION MATRIX
############################################################

wcor <- wtd.cor(

  x = df_num[, network_vars],

  weight = df_num$weights
)

cor_mat <- wcor$correlation

print(cor_mat)



############################################################
# KEEP ONLY BARRIER-POLICY RELATIONS
############################################################

bp_mat <- cor_mat[
  barrier_2hand_var,
  pol_actions_var
]



############################################################
# CONVERT TO EDGE LIST
############################################################

edges <- as.data.frame(
  as.table(bp_mat)
)

colnames(edges) <- c(
  "barrier",
  "policy",
  "weight"
)



############################################################
# REMOVE WEAK EDGES
############################################################

threshold <- 0.10

edges <- edges %>%
  filter(
    abs(weight) >= threshold
  )

print(edges)



############################################################
# BUILD NETWORK
############################################################

g <- graph_from_data_frame(
  edges,
  directed = FALSE
)



############################################################
# SIMPLE NETWORK PLOT
############################################################

plot(
  g,
  edge.width =
    abs(E(g)$weight) * 10,
  vertex.size = 30,
  vertex.label.cex = 0.8
)



############################################################
# ADVANCED NETWORK PLOT
############################################################

ggraph(g, layout = "fr") +

  geom_edge_link(
    aes(width = abs(weight)),
    alpha = 0.7
  ) +

  geom_node_point(
    size = 8
  ) +

  geom_node_text(
    aes(label = name),
    repel = TRUE
  ) +

  theme_void()



############################################################
# PART G — OPTIONAL:
# RELATIONSHIP WITH SECOND-HAND FREQUENCY
############################################################

cat("\n")
cat("=================================================\n")
cat("SECOND-HAND BEHAVIOR VS COHERENCE\n")
cat("=================================================\n")

coherence_behavior_model <- svyglm(
  coherence_index ~ ce2_2hand,
  design = des
)

summary(coherence_behavior_model)



############################################################
# END
############################################################