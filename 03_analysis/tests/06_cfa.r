# model <- '
# ATT  =~ att1_need + att2_2hand + att3_value_neg + att4_care + att5_donate
# NORM =~ norm1_enviro + norm2_waste + norm3_climate + norm4_lifestyle + norm5_minimalist_neg
# PROD =~ prod1_price + prod2_eol1 + prod3_repair + prod4_durable +
#    prod5_mantain + prod6_materials + prod7_package + prod8_eol2
# '

# model <- '
# ATT  =~  att2_2hand  + att4_care + att5_donate
# NORM =~ norm1_enviro + norm2_waste + norm3_climate + norm4_lifestyle
# PROD_1 =~  prod2_eol1 + prod6_materials +  prod7_package + prod3_repair 
# PROD_2 =~  prod4_durable +     prod5_mantain + prod8_eol2
# '

# fit_w <- cfa(
#   model,
#   data = df_num,
#   estimator = "MLR",
#   sampling.weights = "weights",
#   missing = "fiml",
#   std.lv = TRUE
# )

# summary(fit_w,
#         fit.measures = TRUE,
#         standardized = TRUE,
#         rsquare = TRUE)





# fitMeasures(fit_w, c("cfi", "tli", "rmsea", "srmr"))

# inspect(fit_w, "std")$lambda

# inspect(fit_w, "std")$psi


# reliability(fit_w)




# library(semTools)




# fit_uw <- cfa(model, data = df_num, estimator = "MLR")

# anova(fit_uw, fit_w)




# ######################################














