library(likert) 
library(ggridges)
library(GGally)
library(ggplot2)
library(corrplot)
library(psych)
library(semTools)
library(texreg)
library(readxl)
library(dplyr)
library(ggplot2)
library(tidyverse)

################################################################

ce_gender <- ggplot(
  df_num,
  aes(
    x = factor(male),
    y = ce_overall,
    weight = weights,
    fill = factor(male)
  )
) +
  geom_boxplot() +
  scale_fill_manual(
    values = c(
      "0" = "#db4750",  # Female
      "1" = "#24a079"   # Male
    ),
    labels = c(
      "0" = "Female",
      "1" = "Male"
    ),
    name = "Gender"
  ) +
  scale_x_discrete(
    labels = c(
      "0" = "Female",
      "1" = "Male"
    )  
  ) +
  scale_y_continuous(limits = c(0, NA)) + 
  theme_minimal() +
  labs(
    title = 'Circular Economy practices and sex',
    x = "Gender",
    y = "CE Overall"
  ) + 
  theme(legend.position = "none",
    title = element_text(size = 20),
    axis.text = element_text(size = 14),      # axis labels
    axis.title = element_text(size = 16),     # axis titles
    legend.text = element_text(size = 14),    # legend labels
    legend.title = element_text(size = 16)    # legend title
  )




ce_gender



ggsave(
  filename = file.path(plots_dir, "00_ce_gender.png"),
  plot = ce_gender,
  width = 16,
  height = 8
)

################################################################

ce_gender1 <- ggplot(
  df_num,
  aes(
    x = factor(male),
    y = ce_circularity_100,
    weight = weights,
    fill = factor(male)
  )
) +
  geom_boxplot() +
  scale_fill_manual(
    values = c(
      "0" = "#db4750",  # Female
      "1" = "#24a079"   # Male
    ),
    labels = c(
      "0" = "Female",
      "1" = "Male"
    ),
    name = "Gender"
  ) +
  scale_x_discrete(
    labels = c(
      "0" = "Female",
      "1" = "Male"
    )  
  ) +
  scale_y_continuous(limits = c(0, NA)) + 
  theme_minimal() +
  labs(
    title = 'Circular Economy practices and sex',
    x = "Gender",
    y = "CE Overall"
  ) + 
  theme(legend.position = "none",
    title = element_text(size = 20),
    axis.text = element_text(size = 14),      # axis labels
    axis.title = element_text(size = 16),     # axis titles
    legend.text = element_text(size = 14),    # legend labels
    legend.title = element_text(size = 16)    # legend title
  )




ce_gender1



ggsave(
  filename = file.path(plots_dir, "00_ce_gender_ce_index.png"),
  plot = ce_gender1,
  width = 16,
  height = 8
)




############################################################################

df_plot <- df_num %>%
  filter(total_purchase <= 20) %>%
  select(
    male,
    ce_overall,
    ce_purchase,
    ce_use,
    ce_eol,
    minimal_sum,
    total_purchase,
    weights
  ) %>%
  pivot_longer(
    cols = c(
      ce_overall,
      ce_purchase,
      ce_use,
      ce_eol,
      minimal_sum,
      total_purchase
    ),
    names_to = "variable",
    values_to = "value"
  ) %>%
  mutate(
    gender = factor(male, levels = c(0, 1), labels = c("Female", "Male")),
    variable = factor(
      variable,
      levels = c(
        "ce_overall",
        "ce_purchase",
        "ce_use",
        "ce_eol",
        "minimal_sum",
        "total_purchase"
      ),
      labels = c(
        "Mean overall CE",
        "CE Purchase",
        "CE Use",
        "CE EOL",
        "Ownership level",
        "Purchase"
      )
    )
  )

ce_gender2 <- ggplot(
  df_plot,
  aes(
    x = gender,
    y = value,
    weight = weights,
    fill = gender
  )
) +
  geom_boxplot() +
  facet_wrap(~ variable, scales = "free_y") +
  
  scale_fill_manual(
    values = c(
      "Female" = "#db4750",
      "Male" = "#24a079"
    ),
    name = "Gender"
  ) +
  
  scale_y_continuous(limits = c(0, NA)) +
  
  theme_minimal() +
  
  labs(
    title = "Circular Economy practices by gender",
    x = "Gender",
    y = "Value"
  ) +
  
  theme(
    title = element_text(size = 20),
    axis.text = element_text(size = 14),
    axis.title = element_text(size = 16),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 16),
    strip.text = element_text(size = 14)
  )



ce_gender2



ggsave(
  filename = file.path(plots_dir, "01_ce_gender.png"),
  plot = ce_gender2,
  width = 16,
  height = 8
)


#############################################################################

vars_scatter <- df_num %>%

  # remove purchase outliers
  filter(total_purchase <= 60) %>%

  select(
    ce_circularity_100,
    ce_overall,
    ce_purchase,
    ce_use,
    ce_eol,
    minimal_sum,
    total_purchase,
    weights
  )

scatter_matrix <- ggpairs(
  vars_scatter,

  columns = 1:7,  # ONLY plot variables (exclude weights)

  mapping = aes(weight = weights),

  columnLabels = c(
    "CE index",
    "Mean overall CE",
    "CE Purchase",
    "CE Use",
    "CE EOL",
    "Ownership level",
    "Purchase"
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
  filename = file.path(plots_dir, "02_scatter_matrix.png"),
  plot = scatter_matrix,
  width = 14,
  height = 14
)

##############################################

vars_scatter <- df_num %>%

  # remove purchase outliers
  filter(total_purchase <= 60) %>%

  select(
    ce_circularity_100,
    ce_overall,
    ce_purchase,
    ce_use,
    ce_eol,
    minimal_sum,
    total_purchase,
    age,
    weights
  ) %>%

  mutate(
    age_group = factor(
      age,
      levels = c(30, 50, 70),
      labels = c("Young", "Middle", "Older")
    )
  )

scatter_matrix2 <- ggpairs(
  vars_scatter,

  columns = 1:7,

  mapping = aes(color = age_group, weight = weights),

  columnLabels = c(
    "CE index",
    "Mean overall CE",
    "CE Purchase",
    "CE Use",
    "CE EOL",
    "Ownership level",
    "Purchase"
  ),

  lower = list(
    continuous = wrap(
      "smooth",
      method = "lm",
      se = FALSE,
      alpha = 0.35,
      size = 0.3
    )
  ),

  diag = list(
    continuous = wrap("densityDiag", alpha = 0.35)
  ),

  upper = list(
    continuous = wrap("cor", size = 4)
  )
) +

theme_minimal()


scatter_matrix2 <- scatter_matrix2 +
  theme(
    strip.text = element_text(size = 14),
    axis.text = element_text(size = 11),
    axis.title = element_text(size = 13),
    legend.position = "bottom"
  )

scatter_matrix2

ggsave(
  filename = file.path(plots_dir, "03_scatter_matrix2.png"),
  plot = scatter_matrix2,
  width = 14,
  height = 14
)


#####################################################################

complex_plot <- ggplot(df_num,
       aes(x = ce_overall,
           y = minimal_sum,
           weight = weights,
           color = as.factor(male),
           shape = as.factor(know))) +

  geom_point(aes(size = weights), alpha = 0.6) +

  geom_smooth(
    data = df_num,
    aes(x = ce_overall, y = minimal_sum,
        weight = weights,
        linetype = "Weighted"),
    method = "lm",
    se = FALSE,
    color = "#0c9a63",
    inherit.aes = FALSE
  ) +

  geom_smooth(
    data = df_num,
    aes(x = ce_overall, y = minimal_sum,
        linetype = "Unweighted"),
    method = "lm",
    se = FALSE,
    color = "#877d7b",
    inherit.aes = FALSE
  ) +

  scale_color_manual(
    values = c("0" = "#f16647",
               "1" = "#4a7fe1"),
    labels = c("Female", "Male"),
    name = "Gender"
  ) +

  scale_shape_manual(
    values = c(16, 17, 15, 3),
    labels = c("None", "Limited", "Moderate", "High"),
    name = "Knowledge level"
  ) +

  scale_size_continuous(
    name = "Population weight"
  ) +

  scale_linetype_manual(
    name = "Regression lines",
    values = c("Weighted" = "solid",
               "Unweighted" = "dashed")
  ) +

  guides(
    color = guide_legend(order = 1),
    shape = guide_legend(order = 2),
    size = guide_legend(order = 3, override.aes = list(alpha = 1)),
    linetype = guide_legend(order = 4    )
  ) +
  
  
  scale_y_continuous(limits = c(0, NA)) + 
  
  scale_x_continuous(limits = c(0, NA)) + 

  labs(
    title = 'Circular Economy and ownership', 
    x = "Overall Circular Economy",
    y = "Minimalism Index"
  ) +

  theme_minimal() + 
  theme(
    title = element_text(size = 20),
    axis.text = element_text(size = 14),      # axis labels
    axis.title = element_text(size = 16),     # axis titles
    legend.text = element_text(size = 14),    # legend labels
    legend.title = element_text(size = 16)    # legend title
  )



complex_plot



ggsave(
  filename = file.path(plots_dir, "04_gg_complex_plot.png"),
  plot = complex_plot,
  width = 16,
  height = 8
)




#######################

complex_plot2 <- ggplot(df_num,
       aes(x = ce_overall,
        weight = weights,
           y = minimal_sum,
           shape = as.factor(male),
           color = as.factor(know))) +

  geom_point(aes(size = weights), alpha = 0.6) +

  geom_smooth(
    data = df_num,
    aes(x = ce_overall, y = minimal_sum,
        weight = weights,
        linetype = "Weighted"),
    method = "lm",
    se = FALSE,
    color = "#0c9a63",
    inherit.aes = FALSE
  ) +
    
  scale_y_continuous(limits = c(0, NA)) + 
  
  scale_x_continuous(limits = c(0, NA)) + 

  geom_smooth(
    data = df_num,
    aes(x = ce_overall, y = minimal_sum,
        linetype = "Unweighted"),
    method = "lm",
    se = FALSE,
    color = "#877d7b",
    inherit.aes = FALSE
  ) +
  
  scale_shape_manual(
    values = c(16,  3),
    labels = c("Female", "Male"),
    name = "Gender"
  ) +

  scale_color_manual(
    values = c("0" = "#df2258",
               "1" = "#efe93b",
               "2" = "#2f9b6a",
               "3" = "#4a7fe1"),
    labels =  c("None", "Limited", "Moderate", "High"),
    name = "Knowledge level"
  ) +



  scale_size_continuous(
    name = "Population weight"
  ) +

  scale_linetype_manual(
    name = "Regression lines",
    values = c("Weighted" = "solid",
               "Unweighted" = "dashed")
  ) +

  guides(
    color = guide_legend(order = 1),
    shape = guide_legend(order = 2),
    size = guide_legend(order = 3, override.aes = list(alpha = 1)),
    linetype = guide_legend(order = 4
    )
  ) +

  labs(
    title = "Circular Economy and ownership", 
    x = "Overall Circular Economy",
    y = "Minimalism Index"
  ) +

  theme_minimal() + 
  theme(
    title = element_text(size = 20),
    axis.text = element_text(size = 14),      # axis labels
    axis.title = element_text(size = 16),     # axis titles
    legend.text = element_text(size = 14),    # legend labels
    legend.title = element_text(size = 16)    # legend title
  )

complex_plot2



ggsave(
  filename = file.path(plots_dir, "05_gg_complex_plot2.png"),
  plot = complex_plot2,
  width = 16,
  height = 8
)




#######################

complex_plot3 <- ggplot(df_num,
       aes(x = ce_circularity_100,
        weight = weights,
           y = minimal_sum,
           shape = as.factor(male),
           color = as.factor(know))) +

  geom_point(aes(size = weights), alpha = 0.6) +

  geom_smooth(
    data = df_num,
    aes(x = ce_circularity_100, y = minimal_sum,
        weight = weights,
        linetype = "Weighted"),
    method = "lm",
    se = FALSE,
    color = "#0c9a63",
    inherit.aes = FALSE
  ) +
    
  scale_y_continuous(limits = c(0, NA)) + 
  
  scale_x_continuous(limits = c(0, NA)) + 

  geom_smooth(
    data = df_num,
    aes(x = ce_circularity_100, y = minimal_sum,
        linetype = "Unweighted"),
    method = "lm",
    se = FALSE,
    color = "#877d7b",
    inherit.aes = FALSE
  ) +
  
  scale_shape_manual(
    values = c(16,  3),
    labels = c("Female", "Male"),
    name = "Gender"
  ) +

  scale_color_manual(
    values = c("0" = "#df2258",
               "1" = "#efe93b",
               "2" = "#2f9b6a",
               "3" = "#4a7fe1"),
    labels =  c("None", "Limited", "Moderate", "High"),
    name = "Knowledge level"
  ) +



  scale_size_continuous(
    name = "Population weight"
  ) +

  scale_linetype_manual(
    name = "Regression lines",
    values = c("Weighted" = "solid",
               "Unweighted" = "dashed")
  ) +

  guides(
    color = guide_legend(order = 1),
    shape = guide_legend(order = 2),
    size = guide_legend(order = 3, override.aes = list(alpha = 1)),
    linetype = guide_legend(order = 4
    )
  ) +

  labs(
    title = "Circular Economy and ownership", 
    x = "Overall Circular Economy",
    y = "Minimalism Index"
  ) +

  theme_minimal() + 
  theme(
    title = element_text(size = 20),
    axis.text = element_text(size = 14),      # axis labels
    axis.title = element_text(size = 16),     # axis titles
    legend.text = element_text(size = 14),    # legend labels
    legend.title = element_text(size = 16)    # legend title
  )

complex_plot3



ggsave(
  filename = file.path(plots_dir, "05_gg_complex_plot3.png"),
  plot = complex_plot3,
  width = 16,
  height = 8
)




########################################################
sample(df_num$male)

plot_ce_sex_1<- ggplot(df_num,
       aes(x = ce_overall,
           fill = as.factor(male),
           weight = weights)) +

  geom_density(alpha = 0.6) +

  scale_fill_manual(
    values = c("0" = "#f16647",
               "1" = "#4a7fe1"),
    labels = c("Women", "Men"),
    name = "Sex"
  ) +

  labs(
    title = "Distribution of Circular Economy Awareness by Sex",
    x = "Overall Circular Economy",
    y = "Density"
  ) +

  theme_minimal() +

  theme(
    plot.title = element_text(size = 20),
    legend.position = "bottom",
    axis.text = element_text(size = 14),
    axis.title = element_text(size = 16),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 16)
  )

plot_ce_sex_1

ggsave(
  filename = file.path(plots_dir, "06_gg_ce_sex_1.png"),
  plot = plot_ce_sex_1,
  width = 16,
  height = 8
)

#######################################

plot_ce_sex_index<- ggplot(df_num,
       aes(x = ce_circularity_100,
           fill = as.factor(male),
           weight = weights)) +

  geom_density(alpha = 0.6) +

  scale_fill_manual(
    values = c("0" = "#f16647",
               "1" = "#4a7fe1"),
    labels = c("Women", "Men"),
    name = "Sex"
  ) +

  labs(
    title = "Distribution of Circular Economy by Sex",
    x = "Overall Circular Economy",
    y = "Density"
  ) +

  theme_minimal() +

  theme(
    plot.title = element_text(size = 20),
    legend.position = "bottom",
    axis.text = element_text(size = 14),
    axis.title = element_text(size = 16),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 16)
  )

plot_ce_sex_index

ggsave(
  filename = file.path(plots_dir, "06_gg_ce_sex_index.png"),
  plot = plot_ce_sex_index,
  width = 16,
  height = 8
)



##########################################
plot_ce_know_1 <- ggplot(df_num,
       aes(x = ce_overall,
           fill = as.factor(know),
           weight = weights)) +

  geom_density(alpha = 0.6) +
  
  
  scale_fill_manual(
    values = c("0" = "#df2258",
               "1" = "#efe93b",
               "2" = "#2f9b6a",
               "3" = "#4a7fe1"),
    labels =  c("None", "Limited", "Moderate", "High"),
    name = "Knowledge level"
  ) +


  labs(
    title = "Distribution of Circular Economy by Knowledge",
    x = "Overall Circular Economy",
    y = "Density"
  ) +

  theme_minimal() +

  theme(
    plot.title = element_text(size = 20),
    legend.position = "bottom",
    axis.text = element_text(size = 14),
    axis.title = element_text(size = 16),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 16)
  )

plot_ce_know_1

ggsave(
  filename = file.path(plots_dir, "07_gg_ce_know_1.png"),
  plot = plot_ce_know_1,
  width = 16,
  height = 8
)

##########################################
plot_ce_know_1_box <- ggplot(
  df_num,
  aes(
    x = factor(know),
    y = ce_overall,
    fill = as.factor(know),
    weight = weights
  )
) +

  geom_boxplot(alpha = 0.8) +

  scale_fill_manual(
    values = c(
      "0" = "#df2258",
      "1" = "#efe93b",
      "2" = "#2f9b6a",
      "3" = "#4a7fe1"
    ),
    labels = c(
      "0" = "None",
      "1" = "Limited",
      "2" = "Moderate",
      "3" = "High"
    ),
    name = "Knowledge level"
  ) +

  scale_x_discrete(
    labels = c(
      "0" = "None",
      "1" = "Limited",
      "2" = "Moderate",
      "3" = "High"
    )
  ) +

  scale_y_continuous(limits = c(0, NA)) +

  labs(
    title = "Circular Economy  by Knowledge Level",
    x = "Knowledge level",
    y = "Overall Circular Economy"
  ) +

  theme_minimal() +

  theme(
    plot.title = element_text(size = 20),
    legend.position = "none",
    axis.text = element_text(size = 14),
    axis.title = element_text(size = 16)
  )

plot_ce_know_1_box

ggsave(
  filename = file.path(plots_dir, "08_gg_ce_know_1_box.png"),
  plot = plot_ce_know_1_box,
  width = 16,
  height = 8
)

########################################################
plot_mini_know_1_box <- ggplot(
  df_num,
  aes(
    x = factor(know),
    y = minimal_sum,
    fill = as.factor(know),
    weight = weights
  )
) +

  geom_boxplot(alpha = 0.8) +

  scale_fill_manual(
    values = c(
      "0" = "#df2258",
      "1" = "#efe93b",
      "2" = "#2f9b6a",
      "3" = "#4a7fe1"
    ),
    labels = c(
      "0" = "None",
      "1" = "Limited",
      "2" = "Moderate",
      "3" = "High"
    ),
    name = "Knowledge level"
  ) +

  scale_x_discrete(
    labels = c(
      "0" = "None",
      "1" = "Limited",
      "2" = "Moderate",
      "3" = "High"
    )
  ) +

  scale_y_continuous(limits = c(0, NA)) +

  labs(
    title = "Product ownership by Knowledge Level",
    x = "Knowledge level",
    y =  "Total Ownership"
  ) +

  theme_minimal() +

  theme(
    plot.title = element_text(size = 20),
    legend.position = "none",
    axis.text = element_text(size = 14),
    axis.title = element_text(size = 16)
  )

plot_mini_know_1_box

ggsave(
  filename = file.path(plots_dir, "09_gg_plot_mini_know_1_box.png"),
  plot = plot_mini_know_1_box,
  width = 16,
  height = 8
)

#############################################################
##################################
plot_buy_know__box <- ggplot(
  df_num,
  aes(
    x = factor(know),
    y = total_purchase,
    fill = as.factor(know),
    weight = weights
  )
) +

  geom_boxplot(alpha = 0.8) +

  scale_fill_manual(
    values = c(
      "0" = "#df2258",
      "1" = "#efe93b",
      "2" = "#2f9b6a",
      "3" = "#4a7fe1"
    ),
    labels = c(
      "0" = "None",
      "1" = "Limited",
      "2" = "Moderate",
      "3" = "High"
    ),
    name = "Knowledge level"
  ) +

  scale_x_discrete(
    labels = c(
      "0" = "None",
      "1" = "Limited",
      "2" = "Moderate",
      "3" = "High"
    )
  ) +

  scale_y_continuous(limits = c(0, 30)) +

  labs(
    title = "Total purchases by Knowledge Level",
    x = " Knowledge Level",
    y = "Total consumption"
  ) +

  theme_minimal() +

  theme(
    plot.title = element_text(size = 20),
    legend.position = "none",
    axis.text = element_text(size = 14),
    axis.title = element_text(size = 16)
  )

plot_buy_know__box

ggsave(
  filename = file.path(plots_dir, "10_gg_plot_buy_know__boxx.png"),
  plot = plot_buy_know__box,
  width = 16,
  height = 8
)


########################################################
sample(df_num$male)


plot_ce_male <- ggplot(df_num,
       aes(x = ce_overall,
           y = as.factor(know),
           fill = as.factor(male),
           weight = weights,
           group = interaction(know, male))) +

  geom_density_ridges(alpha = 0.6, scale = 2, rel_min_height = 0.01) +

  scale_fill_manual(
    values = c("0" = "#f16647",  
               "1" = "#4a7fe1"), 
    labels = c("Women", "Men"),
    name = 'Sex'
  ) +

  labs(
    title = "Distribution of Circular Economy by Knowledge Level",
    x = "Overall Circular Economy",
    y = "Knowledge level") +

  theme_minimal() +

  theme(
    plot.title  = element_text(size = 20),
    legend.position = "bottom", 
    axis.text = element_text(size = 14),      # axis labels
    axis.title = element_text(size = 16),     # axis titles
    legend.text = element_text(size = 14),    # legend labels
    legend.title = element_text(size = 16)    # legend title
  
  )

plot_ce_male

ggsave(
  filename = file.path(plots_dir, "11_gg_plot_ce_male.png"),
  plot = plot_ce_male,
  width = 16,
  height = 8
)


##########################################

plot_ce_kids <- ggplot(df_num,
       aes(x = ce_overall,
           y = as.factor(know),
           fill = as.factor(kids_13),
           weight = weights,
           group = interaction(know, kids_13))) +

  geom_density_ridges(alpha = 0.6, scale = 2, rel_min_height = 0.01) +

  scale_fill_manual(
    values = c("0" = "#f16647",  
               "1" = "#4a7fe1"), 
    labels = c("Children", "With children"),
    name = 'Children'
  ) +

  labs(
    title = "Distribution of Circular Economy by Knowledge Level",
    x = "Overall Circular Economy",
    y = "Knowledge level"
  ) +

  theme_minimal() +

  theme(
    plot.title  = element_text(size = 20),
    legend.position = "bottom", 
    axis.text = element_text(size = 14),      # axis labels
    axis.title = element_text(size = 16),     # axis titles
    legend.text = element_text(size = 14),    # legend labels
    legend.title = element_text(size = 16)    # legend title
  
  )

plot_ce_kids

ggsave(
  filename = file.path(plots_dir, "12_gg_plot_ce_kids.png"),
  plot = plot_ce_kids,
  width = 16,
  height = 8
)

##########################################

plot_ce_rent <- ggplot(df_num,
       aes(x = ce_overall,
           y = as.factor(know),
           fill = as.factor(sec_home_owner),
           weight = weights,
           group = interaction(know, sec_home_owner))) +

  geom_density_ridges(alpha = 0.6, scale = 2, rel_min_height = 0.01) +

  scale_fill_manual(
    values = c("0" = "#f16647",  
               "1" = "#4a7fe1"), 
    labels = c("Rent", "Owner"),
    name = 'Home owner'
  ) +

  labs(
    title = "Distribution of Circular Economy by Knowledge Level",
    x = "Overall Circular Economy",
    y = "Knowledge level"
  ) +

  theme_minimal() +

  theme(
    plot.title  = element_text(size = 20),
    legend.position = "bottom", 
    axis.text = element_text(size = 14),      # axis labels
    axis.title = element_text(size = 16),     # axis titles
    legend.text = element_text(size = 14),    # legend labels
    legend.title = element_text(size = 16)    # legend title
  
  )
plot_ce_rent

ggsave(
  filename = file.path(plots_dir, "13_gg_plot_ce_rent.png"),
  plot = plot_ce_rent,
  width = 16,
  height = 8
)


####################################


plot_ce_urban <- ggplot(df_num,
       aes(x = ce_overall,
           y = as.factor(know),
           fill = as.factor(urban),
           weight = weights,
           group = interaction(know, urban))) +

  geom_density_ridges(alpha = 0.6, scale = 2, rel_min_height = 0.01) +

  scale_fill_manual(
    values = c("0" = "#28a050",  
               "1" = "#4a7fe1"), 
    labels = c("Rural", "Urban"),
    name = 'Rural/Urban'
  ) +

  labs(
    title = "Distribution of Circular Economy by Knowledge Level",
    x = "Overall Circular Economy",
    y = "Knowledge level"
  ) +

  theme_minimal() +

  theme(
    plot.title  = element_text(size = 20),
    legend.position = "bottom", 
    axis.text = element_text(size = 14),      # axis labels
    axis.title = element_text(size = 16),     # axis titles
    legend.text = element_text(size = 14),    # legend labels
    legend.title = element_text(size = 16)    # legend title
  
  )

plot_ce_urban

ggsave(
  filename = file.path(plots_dir, "13_gg_plot_plot_ce_urban.png"),
  plot = plot_ce_urban,
  width = 16,
  height = 8
)

##########################################

plot_ce_sec <- ggplot(df_num,
       aes(x = ce_overall,
           y = as.factor(know),
           fill = as.factor(sec_income),
           weight = weights,
           group = interaction(know, sec_income))) +

  geom_density_ridges(alpha = 0.6, scale = 2, rel_min_height = 0.01) +

  scale_fill_manual(
    values = c("0" = "#f16647",  
               "0.5" = "#e1d94a",  
               "1" = "#4a7fe1"), 
    labels = c("No", "Not always", "Always"),
    name = NULL
  ) +

  labs(
    title = "Distribution of Circular Economy by Knowledge Level",
    x = "Overall Circular Economy",
    y = "Knowledge level"
  ) +

  theme_minimal() +


  theme(
    plot.title  = element_text(size = 20),
    legend.position = "bottom", 
    axis.text = element_text(size = 14),      # axis labels
    axis.title = element_text(size = 16),     # axis titles
    legend.text = element_text(size = 14),    # legend labels
    legend.title = element_text(size = 16)    # legend title
  
  )

ggsave(
  filename = file.path(plots_dir, "14_gg_plot_ce_kinds.png"),
  plot = plot_ce_rent,
  width = 16,
  height = 8
)

#################################################################
df$att1_need
df$att2_2hand
df$att3_value_neg
df$att4_care


###############################

detach("package:ggbiplot", unload = TRUE)
detach("package:likert", unload = TRUE)
detach("package:reshape2", unload = TRUE)
detach("package:plyr", unload = TRUE)

# ---------------------------
# 1. Reshape
# ---------------------------
ATT_long <- df %>%
  select(all_of(att_vars), weights) %>%
  pivot_longer(
    cols = -weights,
    names_to = "item",
    values_to = "response"
  )

# ---------------------------
# 2. Summarise weighted proportions
# ---------------------------
ATT_summary <- ATT_long %>%
  group_by(item, response) %>%
  summarise(w = sum(weights), .groups = "drop") %>%
  group_by(item) %>%
  mutate(prop = w / sum(w)) %>%
  ungroup()

# ---------------------------
# 3. Response order
# ---------------------------
ATT_summary$response <- factor(
  ATT_summary$response,
  levels = c("Totally agree", "Agree", "Disagree", "Totally disagree")
)

# ---------------------------
# 4. Item ordering (robust weighted score)
# ---------------------------
score_map <- c(
  "Totally agree" = 4,
  "Agree" = 3,
  "Disagree" = 2,
  "Totally disagree" = 1
)

item_order <- ATT_summary %>%
  mutate(score = score_map[as.character(response)]) %>%
  group_by(item) %>%
  summarise(mean_score = sum(prop * score, na.rm = TRUE)) %>%
  arrange((mean_score)) %>%
  pull(item)

ATT_summary$item <- factor(ATT_summary$item, levels = item_order)

# ---------------------------
# 5. Labels
# ---------------------------
att_labels <- c(
  att1_need = "ATT1: Evaluate need",
  att2_2hand = "ATT2: Choose second-hand/refurbish",
  att3_value_neg = "ATT3: New is not better",
  att4_care = "ATT4: Care and repair",
  att5_donate = "ATT5: Donate or sell"
)

# ---------------------------
# 6. Plot
# ---------------------------
atts_weight <- ggplot(ATT_summary,
                      aes(x = item, y = prop, fill = response)) +
  geom_col(position = "fill") +
  coord_flip() +

  scale_x_discrete(labels = att_labels) +


        
  scale_fill_manual(
    values = c("Totally agree" = "#0c7656",
      "Agree" = "#83dfc3",
      "Disagree" = "#f0b576",
      "Totally disagree" = "#c67626"

      # "Totally agree" = "#1b7837",
      # "Agree" = "#99d594",
      # "Disagree" = "#ef8a62",
      # "Totally disagree" = "#b2182b"
    ),
    limits = c("Totally agree", "Agree", "Disagree", "Totally disagree"),
    breaks = c("Totally agree", "Agree", "Disagree", "Totally disagree")
  ) +

  labs(x = "", y = "Proportion", fill = "") +

  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 14),
    axis.title = element_text(size = 16),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 16),
    plot.title = element_text(size = 20)
  )

atts_weight

ggsave(
  filename = file.path(plots_dir, "15_atts_weight.png"),
  plot = atts_weight,
  width = 16,
  height = 8
)

#################################################################
df$norm1_enviro

###############################
norm_vars

# ---------------------------
# Reshape data
# ---------------------------
NORM_long <- df %>%
  select(all_of(norm_vars), weights) %>%
  pivot_longer(
    cols = -weights,
    names_to = "item",
    values_to = "response"
  )

# ---------------------------
# Summary (weighted proportions)
# ---------------------------
NORM_summary <- NORM_long %>%
  group_by(item, response) %>%
  summarise(w = sum(weights), .groups = "drop") %>%
  group_by(item) %>%
  mutate(prop = w / sum(w)) %>%
  ungroup()

# ---------------------------
# Labels
# ---------------------------
norm_labels <- c(
  norm1_enviro = "NORM1: Protect env. is important",
  norm2_waste = "NORM2: Separete waste is useful",
  norm3_climate = "NORM3: Concern about climate change",
  norm4_lifestyle = "NORM4: Buy sustainable is a lifestyle",
  norm5_minimalist_neg = "NORM5: Having stuff is not important"
)

# ---------------------------
# Response order (IMPORTANT)
# ---------------------------
NORM_summary$response <- factor(
  NORM_summary$response,
  levels = c("Totally agree", "Agree", "Disagree", "Totally disagree")
)

# ---------------------------
# ORDERING (ADDED FIX)
# ---------------------------
score_map <- c(
  "Totally agree" = 4,
  "Agree" = 3,
  "Disagree" = 2,
  "Totally disagree" = 1
)

item_order <- NORM_summary %>%
  mutate(score = score_map[as.character(response)]) %>%
  group_by(item) %>%
  summarise(mean_score = sum(prop * score, na.rm = TRUE)) %>%
  arrange((mean_score)) %>%
  pull(item)

NORM_summary$item <- factor(NORM_summary$item, levels = item_order)

# ---------------------------
# Plot
# ---------------------------
norms_weight <- ggplot(NORM_summary, aes(x = item, y = prop, fill = response)) +
  geom_col(position = "fill") +
  coord_flip() +

  scale_x_discrete(labels = norm_labels) +

  scale_fill_manual(
    values = c(
      "Totally agree" = "#0c7656",
      "Agree" = "#83dfc3",
      "Disagree" = "#f0b576",
      "Totally disagree" = "#c67626"
    ),
    limits = c("Totally agree", "Agree", "Disagree", "Totally disagree"),
    breaks = c("Totally agree", "Agree", "Disagree", "Totally disagree")
  ) +

  labs(x = "", y = "Proportion", fill = "") +

  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 14),
    axis.title = element_text(size = 16),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 16)
  )

norms_weight

ggsave(
  filename = file.path(plots_dir, "16_norms_weight.png"),
  plot = norms_weight,
  width = 16,
  height = 8
)




#################################################################
df$prod1_price

###############################
prod_char_vars

# ---------------------------
# 1. Reshape data
# ---------------------------
PROD_long <- df %>%
  select(all_of(prod_char_vars), weights) %>%
  pivot_longer(
    cols = -weights,
    names_to = "item",
    values_to = "response"
  )

# ---------------------------
# 2. Summarise weighted proportions
# ---------------------------
PROD_summary <- PROD_long %>%
  group_by(item, response) %>%
  summarise(w = sum(weights), .groups = "drop") %>%
  group_by(item) %>%
  mutate(prop = w / sum(w)) %>%
  ungroup()

# ---------------------------
# 3. Response ordering (IMPORTANT)
# ---------------------------
response_levels <- c("Often", "Sometimes", "Rarely", "Never")

PROD_summary$response <- factor(PROD_summary$response,
                                levels = response_levels)

# ---------------------------
# 4. Order items by "Often" proportion
# ---------------------------
item_order <- PROD_summary %>%
  filter(response == "Often") %>%
  arrange((prop)) %>%
  pull(item)

PROD_summary$item <- factor(PROD_summary$item, levels = item_order)

# ---------------------------
# 5. Labels
# ---------------------------
prod_labels <- c(
  prod1_price = "PROD1: Price",
  prod2_eol1 = "PROD2: Recyclability",  
  prod3_repair ="PROD3: Reparability",
  prod4_durable =  "PROD4: Durability",
  prod5_mantain ="PROD5: Maintainence",
  prod6_materials =  "PROD6: Recycled materials",
  prod7_package = "PROD7: Sustainable package",
  prod8_eol2 = "PROD8: Disassembly"
)

# ---------------------------
# 6. Plot
# ---------------------------
prod_weight <- ggplot(PROD_summary,
                      aes(x = item, y = prop, fill = response)) +
  geom_col(position = "fill") +
  coord_flip() +

  scale_x_discrete(labels = prod_labels) +

  scale_fill_manual(
    values = c(
      "Often" = "#0c7656",
      "Sometimes" = "#83dfc3",
      "Rarely" = "#f0b576",
      "Never" = "#c67626"
    ),
    limits = response_levels,
    breaks = response_levels
  ) +

  labs(x = "", y = "Proportion", fill = "") +

  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 14),
    axis.title = element_text(size = 16),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 16),
    plot.title = element_text(size = 20)
  )

prod_weight

ggsave(
  filename = file.path(plots_dir, "17_prod_weight.png"),
  plot = prod_weight,
  width = 16,
  height = 8
)



##############################################################################


ce_vars <- c('ce1_reduce', 'ce2_2hand', 'ce3_repair', 'ce4_share', 'ce5_donate', 'ce6_recycle')


ce_buy_vars <- c('ce1_reduce', 'ce2_2hand')
ce_extend_vars <- c('ce3_repair', 'ce4_share')
ce_eol_vars <- c( 'ce5_donate', 'ce6_recycle')


ce_numeric <- df[, ce_vars] %>%
  mutate(across(everything(), ~ as.numeric(.)))

ce_numeric <- as.data.frame(ce_numeric)


cor(ce_numeric[, ce_vars], use = "complete.obs")



datamatrix <- cor(ce_numeric)
corrplot(datamatrix, method="number")


ce_numeric <- rename(ce_numeric,
                    c("Reduce"='ce1_reduce', 
                      "Reuse"='ce2_2hand',
                      "Repair"='ce3_repair',
                      "Share"='ce4_share', 
                      "Donate"='ce5_donate', 
                      "Recycle"='ce6_recycle'))
                      
                      


#

#####################
theme_set(theme_grey())
corrplot(cor(ce_numeric, use="complete.obs"), order = "original", tl.col='black', tl.cex=.75,pch.col='black',diag = FALSE ) 
corrplot(cor(ce_numeric, use="complete.obs"), order = "original", tl.col='black', tl.cex=.75,pch.col='black',diag = FALSE, method="number" ) 


#############

main_cor_vars <- c(
  "ce1_reduce",
  "ce2_2hand",
  "ce3_repair",
  "ce4_share",
  "ce5_donate",
  "ce6_recycle",
  "ce_overall",
  "ce_circularity_100",
  "CE_factor1",
  "CE_factor2",
  "CE_fa_index",
  "mca_refuse_dim1_w",
  "mca_refuse_dim2_w",
  "mca_refuse_dim3_w",
  "mca_repair_dim1_w",
  "mca_repair_dim2_w",
  "mca_repair_dim3_w",
  "mca_recycle_dim1_w",
  "mca_recycle_dim2_w",
  "mca_recycle_dim3_w",
  #"mca_sec_dim1_w",
  "total_purchase",
  "minimal_sum",
  "know",        
  "know2",       
  "edu",
  "edu2",
  "kids_13",
  "sec_home_owner",
  "sec_social_net",
  "sec_income"
)


colnames(df_num)

setdiff(colnames(df_num),main_cor_vars)
ce_numeric <- df_num[, main_cor_vars] %>%
  mutate(across(everything(), ~ as.numeric(.)))

ce_numeric <- as.data.frame(ce_numeric)


#cor(ce_numeric[, main_cor_vars], use = "complete.obs")



datamatrix <- cor(ce_numeric)
corrplot(datamatrix, method="number")

ce_numeric <- rename(ce_numeric,
                    c("Reduce"='ce1_reduce', 
                      "Reuse"='ce2_2hand',
                      "Repair"='ce3_repair',
                      "Share"='ce4_share', 
                      "Donate"='ce5_donate', 
                      "Recycle"='ce6_recycle',
                      "CE overall "='ce_overall',                      
                      "CE index" = "ce_circularity_100",
                      "CE FA1" = "CE_factor1"        ,       
                      "CE FA2" = "CE_factor2"         ,   
                      "CE FA" = "CE_fa_index"  ,
                      "MCA Reduce 1" ="mca_refuse_dim1_w"    ,    
                      "MCA Reduce 2" ="mca_refuse_dim2_w" ,
                      "MCA Reduce 3" ="mca_refuse_dim3_w"  , 
                      "MCA Repair 1" ="mca_repair_dim1_w"   ,     
                      "MCA Repair 2" ="mca_repair_dim2_w"  ,
                      "MCA Repair 3" ="mca_repair_dim3_w"  ,
                      "MCA Recycle 1" ="mca_recycle_dim1_w"  ,     
                      "MCA Recycle 2" ="mca_recycle_dim2_w" ,
                      "MCA Recycle 3" ="mca_recycle_dim3_w"   ,
                      #"MACE SEC" ="mca_sec_dim1_w",
                      "Total purchase" = "total_purchase",
                      "Minimalistic" = "minimal_sum",
                      "Knowledge levels" = "know",
                      "Knowledge 0/1" = "know2",
                      "Education levels" = "edu",
                      "Education 1/0" = "edu2",
                      "Kids" = "kids_13",
                      "Home Owned" = "sec_home_owner",
                      "Social network" = "sec_social_net",
                      "Income security" = "sec_income"  ))
                      


#####################
theme_set(theme_grey())
corrplot(cor(ce_numeric, use="complete.obs"), order = "original", tl.col='black', tl.cex=.75,pch.col='black',diag = FALSE ) 
corrplot(cor(ce_numeric, use="complete.obs"), method="number", order = "original", tl.col='black', tl.cex=.75, pch.col='black',diag = FALSE,number.cex = 0.6)


corrplot(
  cor(ce_numeric, use = "pairwise.complete.obs"),
  order = "original",
  tl.col = "black",
  tl.cex = 0.9,        # label size
  tl.srt = 45,         # rotate labels
  diag = FALSE
)


corrplot(
  cor(ce_numeric, use = "pairwise.complete.obs"),
  order = "original",
  tl.col = "black",
  tl.cex = 0.8,
  tl.srt = 45,
  diag = FALSE,
  method = "number",
  number.cex = 0.7
)


corrplot.mixed(
  cor(ce_numeric, use="pairwise.complete.obs"),
  upper = "ellipse",
  lower = "number",
  tl.col = "black",
  tl.cex = 0.8,
  tl.srt = 45,
  diag = 'n'
)


####################
ce_numeric <- df_num[, c(main_cor_vars, 'weights')] %>%
  mutate(across(everything(), ~ as.numeric(.)))

ce_numeric <- as.data.frame(ce_numeric)


ce_numeric <- rename(ce_numeric,
                    c("Reduce"='ce1_reduce', 
                      "Reuse"='ce2_2hand',
                      "Repair"='ce3_repair',
                      "Share"='ce4_share', 
                      "Donate"='ce5_donate', 
                      "Recycle"='ce6_recycle',
                      "CE overall "='ce_overall',                      
                      "CE index" = "ce_circularity_100",
                      "CE FA1" = "CE_factor1"        ,       
                      "CE FA2" = "CE_factor2"         ,   
                      "CE FA" = "CE_fa_index"  ,
                      "MCA Reduce 1" ="mca_refuse_dim1_w"    ,    
                      "MCA Reduce 2" ="mca_refuse_dim2_w" ,
                      "MCA Reduce 3" ="mca_refuse_dim3_w"  , 
                      "MCA Repair 1" ="mca_repair_dim1_w"   ,     
                      "MCA Repair 2" ="mca_repair_dim2_w"  ,
                      "MCA Repair 3" ="mca_repair_dim3_w"  ,
                      "MCA Recycle 1" ="mca_recycle_dim1_w"  ,     
                      "MCA Recycle 2" ="mca_recycle_dim2_w" ,
                      "MCA Recycle 3" ="mca_recycle_dim3_w"   ,
                      #"MACE SEC" ="mca_sec_dim1_w",
                      "Total purchase" = "total_purchase",
                      "Minimalistic" = "minimal_sum",
                      "Knowledge levels" = "know",
                      "Knowledge 0/1" = "know2",
                      "Education levels" = "edu",
                      "Education 1/0" = "edu2",
                      "Kids" = "kids_13",
                      "Home Owned" = "sec_home_owner",
                      "Social network" = "sec_social_net",
                      "Income security" = "sec_income"  ))
                      



library(survey)


des_cor <- svydesign(
  ids = ~1,
  weights = ~weights,
  data = ce_numeric
)

V <- svyvar(~ ., design = des_cor, na.rm = TRUE)

sd_vec <- sqrt(diag(V))
cor_w <- sweep(sweep(V, 1, sd_vec, FUN = "/"), 2, sd_vec, FUN = "/")
cor_w <- as.matrix(cor_w)


cor_w_plot <- cor_w[!rownames(cor_w) %in% "weights",
                    !colnames(cor_w) %in% "weights"]



corrplot(
  cor_w_plot,
  method     = "number",
  order      = "original",
  tl.col     = "black",
  tl.cex     = 0.75,
  tl.srt     = 45,
  diag       = FALSE,
  number.cex = 0.6
)




corrplot(
  cor_w_plot,
  method     = "number",
  order      = "original",
  tl.col     = "black",
  tl.cex     = 0.75,
  tl.srt     = 45,
  diag       = FALSE,
  number.cex = 0.6
)


corrplot(
  cor_w,
  method     = "number",
  order      = "original",
  tl.col     = "black",
  tl.cex     = 0.75,
  tl.srt     = 45,
  diag       = FALSE,
  number.cex = 0.6
)

corrplot.mixed(
  cor_w,
  upper      = "ellipse",
  lower      = "number",
  tl.col     = "black",
  tl.cex     = 0.7,
  tl.srt     = 45,
  number.cex = 0.6,
  diag       = 'n'
)


png(file.path(plots_dir, "18_ce_corr_plot.png"),
    width = 16, height = 8, units = "in", res = 300)

corrplot( cor(ce_numeric), method = "number")

dev.off()

#####################################

cor_vars <- c('ce_circularity_100','ce_overall', 'ce1_reduce', 'ce2_2hand', 'ce3_repair', 'ce4_share', 'ce5_donate', 'ce6_recycle', 'total_purchase', 'minimal_sum', 'know')


ce_numeric <- df_num[, cor_vars] %>%
  mutate(across(everything(), ~ as.numeric(.)))


ce_numeric <- as.data.frame(ce_numeric)


cor(ce_numeric[, cor_vars], use = "complete.obs")



datamatrix <- cor(ce_numeric)
corrplot(datamatrix, method="number")


ce_numeric <- rename(ce_numeric,
                    c('CE Score' = 'ce_circularity_100',
                      'CE Mean' = 'ce_overall',
                      "Reduce"='ce1_reduce', 
                      "Reuse"='ce2_2hand',
                      "Repair"='ce3_repair',
                      "Share"='ce4_share', 
                      "Donate"='ce5_donate', 
                      "Recycle"='ce6_recycle',
                      "Purchases"='total_purchase', 
                      "Ownership"='minimal_sum', 
                      "Kknowledge"='know'))
                      


#####################
theme_set(theme_grey())
corrplot(cor(ce_numeric, use="complete.obs"), order = "original", tl.col='black', tl.cex=.75,pch.col='black',diag = FALSE ) 



#### make  plot 
ce_corr_plot <- corrplot(datamatrix, method="number", order = "original", tl.col='black', tl.cex=.75, pch.col='black',diag = FALSE,number.cex = 0.6)


png(file.path(plots_dir, "19_ce_corr_plot.png"),
    width = 16, height = 8, units = "in", res = 300)

corrplot( cor(ce_numeric), method = "number")

dev.off()



####################################################################################################


suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(viridis)   # if not installed, use scale_color_gradient instead
})

# ---- 1) prep data (drop missings) ----
plot_df <- df_num %>%
  transmute(
    pbc_sustainability = as.numeric(pbc_sustainability),
    pbc_durability     = as.numeric(pbc_durability),
    ce_circularity_100 = as.numeric(ce_circularity_100),
    weights            = as.numeric(weights)
  ) %>%
  filter(
    is.finite(pbc_sustainability),
    is.finite(pbc_durability),
    is.finite(ce_circularity_100),
    is.finite(weights),
    weights > 0
  )

# optional: rescale weights for nicer point sizing
plot_df <- plot_df %>%
  mutate(w_size = sqrt(weights / mean(weights)))  # relative weight scaling

# ---- 2) plot ----
p_scatter <- ggplot(
  plot_df,
  aes(x = pbc_sustainability, y = pbc_durability, color = ce_circularity_100)
) +
  # points: show weights visually via size (optional but useful)
  geom_point(aes(size = w_size), alpha = 0.55) +

  # weighted smoother (THIS is where weights matter statistically)
  geom_smooth(
    aes(weight = weights),
    method = "loess",
    se = FALSE,
    linewidth = 0.8,
    color = "black"
  ) +

  scale_color_viridis_c(option = "C", name = "CE circularity (0–100)") +
  scale_size_continuous(range = c(0.6, 4), guide = "none") +

  labs(
    x = "PBC: Sustainability",
    y = "PBC: Durability",
    title = "Weighted scatter: PBC sustainability vs durability",
    subtitle = "Point size reflects survey weights; smoother is weighted LOESS"
  ) +
  theme_minimal(base_size = 20) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

p_scatter

# ---- 3) save ----
ggsave(
  filename = file.path(plots_dir, "scatter_pbc_sust_vs_dur_by_circularity_weighted.png"),
  plot = p_scatter,
  width = 9,
  height = 6,
  dpi = 300
)



####################################################################################################
suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(viridis)
})

plot_df <- df_num %>%
  transmute(
    pbc_sustainability = as.numeric(pbc_sustainability),
    pbc_durability     = as.numeric(pbc_durability),
    ce_group4          = factor(
      ce_group4,
      levels = c("Very low","Low","High","Very high"),
      ordered = TRUE
    ),
    weights            = as.numeric(weights)
  ) %>%
  filter(
    is.finite(pbc_sustainability),
    is.finite(pbc_durability),
    !is.na(ce_group4),
    is.finite(weights),
    weights > 0
  ) %>%
  mutate(w_size = sqrt(weights / mean(weights)))

p_scatter <- ggplot(
  plot_df,
  aes(x = pbc_sustainability, y = pbc_durability, color = ce_group4)
) +
  geom_point(aes(size = w_size), alpha = 0.55) +
  geom_smooth(
    aes(weight = weights),
    method = "loess",
    se = FALSE,
    linewidth = 0.8,
    color = "black"
  ) +
  scale_color_viridis_d(option = "C", end = 0.95, name = "CE circularity group") +
  scale_size_continuous(range = c(0.6, 4), guide = "none") +
  labs(
    x = "PBC: Sustainability",
    y = "PBC: Durability",
    title = "Weighted scatter: PBC sustainability vs durability",
    subtitle = "Color = CE circularity group; point size reflects survey weights; smoother is weighted LOESS"
  ) +
  theme_minimal(base_size = 20) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

p_scatter

ggsave(
  filename = file.path(plots_dir, "scatter_pbc_sust_vs_dur_by_cegroup4_weighted.png"),
  plot = p_scatter,
  width = 9,
  height = 6,
  dpi = 300
)

#############################

p_scatter_group <- ggplot(
  plot_df,
  aes(x = pbc_sustainability, y = pbc_durability, color = ce_group4)
) +
  geom_point(aes(size = w_size), alpha = 0.45) +
  geom_smooth(
    aes(weight = weights, group = ce_group4),
    method = "loess",
    se = FALSE,
    linewidth = 0.9
  ) +
  scale_color_viridis_d(option = "C", end = 0.95, name = "CE circularity group") +
  scale_size_continuous(range = c(0.6, 4), guide = "none") +
  labs(
    x = "PBC: Sustainability",
    y = "PBC: Durability",
    title = "Weighted scatter with group-specific trends",
    subtitle = "Separate weighted LOESS per CE group"
  ) +
  theme_minimal(base_size = 20) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

p_scatter_group


 ######################

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(Hmisc)     # wtd.quantile
  library(viridis)
})

library(ggplot2)
library(corrplot)
library(psych)
library(semTools)
library(texreg)
library(readxl)
library(dplyr)
library(ggplot2)
library(tidyverse)

# -----------------------------
# 0) Choose variables
# -----------------------------
y_vars <- c("pbc_sustainability", "pbc_durability")

# If you know the intended order of groups, set it here.
# Otherwise the code will keep existing factor order or use sorted unique values.
group4_levels <- c("Very low","Low","High","Very high")
group3_levels <- c("Low CE" ,"Average CE", "High CE")

# -----------------------------
# 1) Prep data (robust factor handling)
# -----------------------------
prep_box_df <- function(df, group_var, group_levels = NULL) {

  out <- df %>%
    transmute(
      group = .data[[group_var]],
      pbc_sustainability = as.numeric(.data[["pbc_sustainability"]]),
      pbc_durability     = as.numeric(.data[["pbc_durability"]]),
      weights            = as.numeric(.data[["weights"]])
    ) %>%
    filter(
      is.finite(weights), weights > 0,
      is.finite(pbc_sustainability),
      is.finite(pbc_durability),
      !is.na(group)
    )

  # Turn group into an ordered factor in a safe way
  if (!is.null(group_levels)) {
    out$group <- factor(out$group, levels = group_levels, ordered = TRUE)
  } else {
    # If numeric-like, order by numeric; else order by existing levels/unique
    if (is.numeric(out$group)) {
      lev <- sort(unique(out$group))
      out$group <- factor(out$group, levels = lev, ordered = TRUE)
    } else {
      out$group <- as.factor(out$group)
      # keep existing factor order if already factor; otherwise unique order
      if (!is.factor(df[[group_var]])) {
        out$group <- factor(out$group, levels = unique(out$group), ordered = TRUE)
      }
    }
  }

  out %>%
    pivot_longer(
      cols = all_of(y_vars),
      names_to = "measure",
      values_to = "value"
    ) %>%
    mutate(
      # weight -> point size (optional for jitter)
      w_size = sqrt(weights / mean(weights))
    )
}

# -----------------------------
# 2) Compute WEIGHTED boxplot stats per group and measure
# -----------------------------
weighted_box_stats <- function(d, probs = c(.25,.5,.75)) {

  # weighted quartiles
  q <- Hmisc::wtd.quantile(d$value, weights = d$weights, probs = probs, na.rm = TRUE)

  q1 <- unname(q[1]); med <- unname(q[2]); q3 <- unname(q[3])
  iqr <- q3 - q1

  # weighted min/max (as weighted quantiles at 0 and 1)
  qmin <- unname(Hmisc::wtd.quantile(d$value, weights = d$weights, probs = 0, na.rm = TRUE))
  qmax <- unname(Hmisc::wtd.quantile(d$value, weights = d$weights, probs = 1, na.rm = TRUE))

  # whiskers using the classic 1.5*IQR rule, bounded by weighted min/max
  lower_whisker <- max(qmin, q1 - 1.5 * iqr)
  upper_whisker <- min(qmax, q3 + 1.5 * iqr)

  tibble(
    ymin   = lower_whisker,
    lower  = q1,
    middle = med,
    upper  = q3,
    ymax   = upper_whisker
  )
}

box_stats_by_group <- function(plot_df) {
  plot_df %>%
    group_by(group, measure) %>%
    group_modify(~ weighted_box_stats(.x)) %>%
    ungroup()
}

# -----------------------------
# 3) Plot function (weighted box + optional weighted jitter)
# -----------------------------
plot_weighted_box <- function(plot_df, stats_df, title) {

  ggplot() +
    # weighted boxplot (precomputed)
    geom_boxplot(
      data = stats_df,
      aes(x = group, ymin = ymin, lower = lower, middle = middle, upper = upper, ymax = ymax, fill = group),
      stat = "identity",
      width = 0.65,
      alpha = 0.65,
      color = "grey30"
    ) +
    # optional: raw points (weighted size)
    geom_jitter(
      data = plot_df,
      aes(x = group, y = value, size = w_size),
      width = 0.18,
      alpha = 0.20,
      color = "grey15"
    ) +
    scale_fill_viridis_d(option = "C", end = 0.95, guide = "none") +
    scale_size_continuous(range = c(0.3, 2.8), guide = "none") +
    facet_wrap(~ measure, scales = "free_y",
               labeller = as_labeller(c(
                 pbc_sustainability = "PBC: Sustainability",
                 pbc_durability     = "PBC: Durability"
               ))) +
    labs(
      x = NULL,
      y = NULL,
      title = title,
      subtitle = "Weighted boxplots (quartiles/median use survey weights). Points jittered; size reflects weights."
    ) +
    theme_minimal(base_size = 20) +
    theme(
      strip.text = element_text(face = "bold"),
      axis.text.x = element_text(angle = 20, hjust = 1)
    )
}

# =========================================================
# A) GROUP4
# =========================================================
plot_df_g4 <- prep_box_df(df_num, "ce_group4", group_levels = group4_levels)
stats_g4   <- box_stats_by_group(plot_df_g4)

p_g4 <- plot_weighted_box(
  plot_df_g4, stats_g4,
  title = "Weighted boxplots of PBC constructs across CE group4"
)
p_g4

ggsave(
  filename = file.path(plots_dir, "box_weighted_pbc_by_ce_group4.png"),
  plot = p_g4, width = 10, height = 6, dpi = 300
)

# =========================================================
# B) GROUP3
# =========================================================
plot_df_g3 <- prep_box_df(df_num, "ce_group3", group_levels = group3_levels)
stats_g3   <- box_stats_by_group(plot_df_g3)

p_g3 <- plot_weighted_box(
  plot_df_g3, stats_g3,
  title = "Weighted boxplots of PBC constructs across CE group3"
)
p_g3

ggsave(
  filename = file.path(plots_dir, "box_weighted_pbc_by_ce_group3.png"),
  plot = p_g3, width = 10, height = 6, dpi = 300
)

######################

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(scales)
})

pol_incenti_var <- c(
  "pol_inctiv_price","pol_inctiv_chash","pol_inctiv_discout",
  "pol_inctiv_waste_fee","pol_inctiv_sharing","pol_inctiv_tax"
)

# Make sure group order is correct (edit levels if your labels differ)
df_pol <- df_num %>%
  transmute(
    ce_group4 = factor(ce_group4, levels = c("Very low","Low","High","Very high"), ordered = TRUE),
    weights   = as.numeric(weights),
    across(all_of(pol_incenti_var), ~ as.numeric(as.character(.)))
  ) %>%
  filter(!is.na(ce_group4), is.finite(weights), weights > 0) %>%
  pivot_longer(cols = all_of(pol_incenti_var), names_to = "policy", values_to = "yes") %>%
  filter(!is.na(yes)) %>%
  mutate(yes = ifelse(yes > 0, 1, 0))

# weighted % yes
summ_pol <- df_pol %>%
  group_by(ce_group4, policy) %>%
  summarise(
    pct_yes = 100 * weighted.mean(yes, w = weights, na.rm = TRUE),
    .groups = "drop"
  )

# nicer labels (optional)
policy_labs <- c(
  pol_inctiv_price = "Price incentive",
  pol_inctiv_chash = "Cash incentive",
  pol_inctiv_discout = "Discount",
  pol_inctiv_waste_fee = "Waste fee",
  pol_inctiv_sharing = "Sharing incentive",
  pol_inctiv_tax = "Tax incentive"
)

p <- ggplot(summ_pol, aes(x = policy, y = pct_yes, fill = ce_group4)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  scale_x_discrete(labels = policy_labs) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 100)) +
  labs(
    x = NULL,
    y = "Weighted % selecting policy (Yes)",
    fill = "CE group (4)",
    title = "Policy incentive support by circularity group (weighted)"
  ) +
  coord_flip() +
  theme_minimal(base_size = 20) +
  theme(legend.position = "bottom")

p

ggsave(
  filename = file.path(plots_dir, "bar_policy_incentives_by_ce_group4_weighted.png"),
  plot = p, width = 10, height = 6, dpi = 300
)


##########################

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(survey)
})

pol_incenti_var <- c(
  "pol_inctiv_price","pol_inctiv_chash","pol_inctiv_discout",
  "pol_inctiv_waste_fee","pol_inctiv_sharing","pol_inctiv_tax"
)

df_pol_w <- df_num %>%
  transmute(
    ce_group4 = factor(ce_group4, levels = c("Very low","Low","High","Very high"), ordered = TRUE),
    weights   = as.numeric(weights),
    across(all_of(pol_incenti_var), ~ as.numeric(as.character(.)))
  ) %>%
  filter(!is.na(ce_group4), is.finite(weights), weights > 0)

# survey design
des_pol <- svydesign(ids = ~1, weights = ~weights, data = df_pol_w)

# svyby for each policy -> returns mean (= proportion yes) + SE by group
out_list <- lapply(pol_incenti_var, function(v) {
  f <- as.formula(paste0("~", v))
  g <- svyby(f, ~ce_group4, des_pol, svymean, na.rm = TRUE, vartype = "se")
  # standardize names
  names(g)[names(g) == v] <- "prop"
  names(g)[grepl("^se\\.", names(g))] <- "se"
  g$policy <- v
  g
})

summ_ci <- bind_rows(out_list) %>%
  mutate(
    pct_yes = 100 * prop,
    lo = 100 * pmax(0, prop - 1.96 * se),
    hi = 100 * pmin(1, prop + 1.96 * se)
  )

policy_labs <- c(
  pol_inctiv_price = "Price incentive",
  pol_inctiv_chash = "Cash incentive",
  pol_inctiv_discout = "Discount",
  pol_inctiv_waste_fee = "Waste fee",
  pol_inctiv_sharing = "Sharing incentive",
  pol_inctiv_tax = "Tax incentive"
)

p_ci <- ggplot(summ_ci, aes(x = policy, y = pct_yes, fill = ce_group4)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_errorbar(
    aes(ymin = lo, ymax = hi),
    position = position_dodge(width = 0.8),
    width = 0.2,
    linewidth = 0.5
  ) +
  scale_x_discrete(labels = policy_labs) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 100)) +
  labs(
    x = NULL,
    y = "Weighted % selecting policy (Yes) ± 95% CI",
    fill = "CE group (4)",
    title = "Policy incentive support by circularity group (weighted, 95% CI)"
  ) +
  coord_flip() +
  theme_minimal(base_size = 20) +
  theme(legend.position = "bottom")

p_ci

ggsave(
  filename = file.path(plots_dir, "bar_policy_incentives_by_ce_group4_weighted_CI.png"),
  plot = p_ci, width = 10, height = 6, dpi = 300
)


###########################################################3

detach("package:TH.data", unload = TRUE)
detach("package:quantreg", unload = TRUE)
detach("package:FactoMineR", unload = TRUE)

detach("package:MASS", unload = TRUE)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(survey)
  library(viridis)
})

library(car)
library(dplyr)
# -------------------------
# Inputs
# -------------------------
pol_actions_var <- c(
  "pol_action_training",
  "pol_action_invest",
  "pol_action_labels",
  "pol_action_DIY",
  "pol_action_finance-hh"
)

group4_levels <- c("Very low","Low","High","Very high")  # edit if needed
group3_levels <- NULL                                   # set if you want a specific order

# Nice labels for plotting (use plain & — not HTML)
policy_labs <- c(
  "pol_action_training"     = "Training & awareness",
  "pol_action_invest"       = "Public investment",
  "pol_action_labels"       = "Product labels",
  "pol_action_DIY"          = "DIY / repair support",
  "pol_action_finance-hh"   = "Financial support (households)"
)

# output
if (!exists("plots_dir")) plots_dir <- "05_results/plots"
dir.create(plots_dir, recursive = TRUE, showWarnings = FALSE)

# -------------------------
# Core function (refactored)
# -------------------------
plot_pol_actions_by_group <- function(df, group_var, group_levels = NULL,
                                      file_stub = "pol_actions", make_tests = TRUE,
                                      verbose = TRUE) {

  df_pol <- df %>%
    transmute(
      group   = .data[[group_var]],
      weights = as.numeric(weights),
      across(all_of(pol_actions_var), ~ suppressWarnings(as.numeric(as.character(.))))
    ) %>%
    filter(!is.na(group), is.finite(weights), weights > 0)

  if (!is.null(group_levels)) {
    df_pol$group <- factor(df_pol$group, levels = group_levels, ordered = TRUE)
  } else {
    df_pol$group <- as.factor(df_pol$group)
  }

  for (v in pol_actions_var) {
    df_pol[[v]] <- ifelse(is.na(df_pol[[v]]), NA_real_, ifelse(df_pol[[v]] > 0, 1, 0))
  }

  des <- svydesign(ids = ~1, weights = ~weights, data = df_pol)

  # ---- FIXED svyby extractor ----
  out_list <- lapply(pol_actions_var, function(v) {

    f <- as.formula(paste0("~`", v, "`"))

    g <- svyby(
      f, ~group,
      design = des,
      FUN = svymean,
      na.rm = TRUE,
      vartype = "se"
    )

    # SE column can be "se" OR "se.<var>"
    se_col  <- grep("^se(\\.|$)", names(g), value = TRUE)
    est_col <- setdiff(names(g), c("group", se_col))

    if (length(est_col) != 1 || length(se_col) != 1) {
      stop(
        "Could not uniquely identify estimate/SE columns for ", v, "\n",
        "Returned columns: ", paste(names(g), collapse = ", "), "\n",
        "est_col: ", paste(est_col, collapse = ", "), "\n",
        "se_col: ", paste(se_col, collapse = ", ")
      )
    }

    names(g)[names(g) == est_col] <- "prop"
    names(g)[names(g) == se_col]  <- "se"

    g %>%
      select(group, prop, se) %>%
      mutate(policy = v)
  })

  summ_ci <- bind_rows(out_list) %>%
    mutate(
      policy  = factor(policy, levels = pol_actions_var),
      pct_yes = 100 * prop,
      lo = 100 * pmax(0, prop - 1.96 * se),
      hi = 100 * pmin(1, prop + 1.96 * se)
    )

  if (verbose) {
    cat("\n[DEBUG] NA pct_yes by policy:\n")
    print(summ_ci %>% group_by(policy) %>% summarise(n_NA = sum(is.na(pct_yes)), .groups="drop"))
    cat("\n[DEBUG] Finance-hh rows:\n")
    print(summ_ci %>% filter(policy == "pol_action_finance-hh") %>% select(group, prop, se, pct_yes, lo, hi))
  }

  p <- ggplot(summ_ci, aes(x = policy, y = pct_yes, fill = group)) +
    geom_col(position = position_dodge(width = 0.80), width = 0.72) +
    geom_errorbar(
      aes(ymin = lo, ymax = hi),
      position = position_dodge(width = 0.80),
      width = 0.18,
      linewidth = 0.5
    ) +
    scale_x_discrete(labels = policy_labs) +
    scale_fill_viridis_d(option = "C", end = 0.95, name = group_var) +
    scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
    coord_flip() +
    labs(
      x = NULL,
      y = "Weighted % selecting policy action (Yes)",
      title = paste0("Policy action support by ", group_var, " (weighted)"),
      subtitle = "Bars = weighted proportions; error bars = 95% CI (svymean)"
    ) +
    theme_minimal(base_size = 20) +
    theme(legend.position = "bottom")

  out_png <- file.path(plots_dir, paste0("bar_", file_stub, "_by_", group_var, "_weighted_CI.png"))
  ggsave(out_png, p, width = 10, height = 6, dpi = 300)

  tests <- NULL
  if (make_tests) {
    tests <- lapply(pol_actions_var, function(v) {
      f <- as.formula(paste0("~`", v, "` + group"))
      chi <- svychisq(f, des)
      data.frame(
        policy = v,
        statistic = unname(chi$statistic),
        p_value = unname(chi$p.value),
        p_fmt = format.pval(unname(chi$p.value), digits = 3, eps = 1e-16),
        stringsAsFactors = FALSE
      )
    }) %>% bind_rows()
  }

  list(plot = p, summary = summ_ci, tests = tests, file = out_png)
}



res_g4 <- plot_pol_actions_by_group(df_num, "ce_group4", group_levels = group4_levels,
                                   file_stub="pol_actions", make_tests=TRUE, verbose=TRUE)

res_g3 <- plot_pol_actions_by_group(df_num, "ce_group3", group_levels = group3_levels,
                                   file_stub="pol_actions", make_tests=TRUE, verbose=TRUE)

message("\n--- Group4 tests ---"); print(res_g4$tests)
message("\n--- Group3 tests ---"); print(res_g3$tests)
message("\nSaved plots:\n", res_g4$file, "\n", res_g3$file)

