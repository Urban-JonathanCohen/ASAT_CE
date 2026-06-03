
# Amount of consumption
prods_puchases <-  c("purchase_clothes", 
                    "purchase_furnitures", 
                    "purchase_electronics", 
                    "purchase_kids",
                    "purchase_sports")



prods_2hand <-    c("s2hand_clothes", 
                    "s2hand_furnitures",
                    "s2hand_electronics", 
                    "s2hand_kids",  
                    "s2hand_sports")


prods_reapir <- c("repair_items_clothes", 
                  "repair_items_furnitures", 
                  "repair_items_electronics", 
                  "repair_items_kids", 
                  "repair_items_sports")


prods_recycle <- c("recycle_clothes", 
                  "recycle_furnitures", 
                  "recycle_electronics", 
                  "recycle_kids", 
                  "recycle_sports", 
                  "recycle_none")





make_3x3_table <- function(data, item_var) {

  data %>%
    group_by(pbc_sust_g3, pbc_dur_g3) %>%
    summarise(
      yes_pct = weighted.mean(
        .data[[item_var]] == 1,
        w = weights,
        na.rm = TRUE
      ) * 100,
      .groups = "drop"
    ) %>%
    mutate(
      yes_pct = round(yes_pct, 1)
    ) %>%
    pivot_wider(
      names_from = pbc_dur_g3,
      values_from = yes_pct
    )
}
##        sus 1   sus 2   sus 3
## dur 1
## dur 2
## dur 3


make_3x3_table(df_num, 's2hand_none')
make_3x3_table(df_num, 's2hand_clothes')
make_3x3_table(df_num, 's2hand_furnitures')
make_3x3_table(df_num, 's2hand_electronics')
make_3x3_table(df_num, 's2hand_kids')
make_3x3_table(df_num, 's2hand_sports')



make_3x3_multi_long <- function(data, items) {

  bind_rows(lapply(items, function(v) {

    data %>%
      group_by(pbc_sust_g3, pbc_dur_g3) %>%
      summarise(
        pct_yes = weighted.mean(.data[[v]] == 1, w = weights, na.rm = TRUE) * 100,
        .groups = "drop"
      ) %>%
      mutate(
        indicator = v,
        pct_yes = round(pct_yes, 1)
      )
  }))
}

items1 <- c(
  "s2hand_none",
  "s2hand_clothes",
  "s2hand_furnitures",
  "s2hand_electronics",
  "s2hand_kids",
  "s2hand_sports"
)

View(make_3x3_multi_long(df_num, items1))

items2<- c('repair_items_none',
  "repair_items_clothes", 
                  "repair_items_furnitures", 
                  "repair_items_electronics", 
                  #"repair_items_kids", 
                  "repair_items_sports")

View(make_3x3_multi_long(df_num, items2))



items3 <- c('recycle_none',
"recycle_clothes", 
                  "recycle_furnitures", 
                  "recycle_electronics", 
                 # "recycle_kids", 
                  "recycle_sports")

View(make_3x3_multi_long(df_num, items3))




barr_1 <- c(
"barrier_2hand_expensive" ,
"barrier_2hand_effort"  ,  
"barrier_2hand_available",
"barrier_2hand_peer"   , 
"barrier_2hand_secure"   ,
"barrier_2hand_trust" )


View(make_3x3_multi_long(df_num, barr_1))



barr_2<- c( 
"barrier_repair_expensive",
"barrier_repair_effort" ,
"barrier_repair_available",
"barrier_repair_peer"  ,
"barrier_repair_secure"  ,
"barrier_repair_trust"  )

View(make_3x3_multi_long(df_num, barr_2))


barr_3<- c( 
"barrier_recycle_expensive",
"barrier_recycle_effort"  ,
"barrier_recycle_time"    ,
"barrier_recycle_available",
"barrier_recycle_trust"  )

View(make_3x3_multi_long(df_num, barr_3))



################################################################

make_3x3_mean_table <- function(data, value_var) {

  data %>%
    group_by(pbc_sust_g3, pbc_dur_g3) %>%
    summarise(
      mean_value = weighted.mean(
        .data[[value_var]],
        w = weights,
        na.rm = TRUE
      ),
      .groups = "drop"
    ) %>%
    mutate(
      mean_value = round(mean_value, 2)
    ) %>%
    pivot_wider(
      names_from = pbc_dur_g3,
      values_from = mean_value
    )
}

make_3x3_mean_table(df_num, 'ce_circularity_100')


make_3x3_mean_table(df_num, 'ce2_2hand')
make_3x3_mean_table(df_num, 'ce3_repair')
make_3x3_mean_table(df_num, 'ce6_recycle')


make_3x3_mean_table(df_num, 'male')
make_3x3_mean_table(df_num, 'kids_13')
make_3x3_mean_table(df_num, 'edu2')
make_3x3_mean_table(df_num, 'age')
make_3x3_mean_table(df_num, 'age_50')
make_3x3_mean_table(df_num, 'total_purchase')


make_3x3_mean_table(df_num, 'minimal_sum')


# This should de treated different ->"s2hand_none"
# This should de treated different ->"repair_items_none"
# This should de treated different ->"recycle_none"


########################################################

print_3x3_profile <- function(data, vars, labels = NULL) {

  # default labels = variable names
  if (is.null(labels)) {
    labels <- vars
  }

  # create one big long table
  long <- bind_rows(lapply(seq_along(vars), function(i) {

    v <- vars[i]

    data %>%
      group_by(pbc_sust_g3, pbc_dur_g3) %>%
      summarise(
        value = weighted.mean(
          .data[[v]],
          w = weights,
          na.rm = TRUE
        ),
        .groups = "drop"
      ) %>%
      mutate(
        variable = labels[i],
        value = round(value, 2)
      )

  }))






  

  # iterate cell by cell
  sust_levels <- unique(long$pbc_sust_g3)
  dur_levels  <- unique(long$pbc_dur_g3)

  for (s in sust_levels) {

    for (d in dur_levels) {

      cat("\n")
      cat("====================================\n")
      cat("Sustainability:", s,
          "- Durability:", d, "\n")
      cat("====================================\n")

      tmp <- long %>%
        filter(
          pbc_sust_g3 == s,
          pbc_dur_g3 == d
        )

      for (i in 1:nrow(tmp)) {

        cat(
          tmp$variable[i],
          ": ",
          tmp$value[i],
          "\n",
          sep = ""
        )
      }
    }
  }
}




########################################################

print_3x3_profile_100 <- function(data, vars, labels = NULL) {

  # default labels = variable names
  if (is.null(labels)) {
    labels <- vars
  }

  # create one big long table
  long <- bind_rows(lapply(seq_along(vars), function(i) {

    v <- vars[i]

    data %>%
      group_by(pbc_sust_g3, pbc_dur_g3) %>%
      summarise(
        value = weighted.mean(
          .data[[v]],
          w = weights,
          na.rm = TRUE
        ),
        .groups = "drop"
      ) %>%
      mutate(
        variable = labels[i],
        value = round(value, 2)*100
      )

  }))






  

  # iterate cell by cell
  sust_levels <- unique(long$pbc_sust_g3)
  dur_levels  <- unique(long$pbc_dur_g3)

  for (s in sust_levels) {

    for (d in dur_levels) {

      cat("\n")
      cat("====================================\n")
      cat("Sustainability:", s,
          "- Durability:", d, "\n")
      cat("====================================\n")

      tmp <- long %>%
        filter(
          pbc_sust_g3 == s,
          pbc_dur_g3 == d
        )

      for (i in 1:nrow(tmp)) {

        cat(
          tmp$variable[i],
          ": ",
          tmp$value[i],
          "\n",
          sep = ""
        )
      }
    }
  }
}



vars <- c(
  "ce_circularity_100",
  "male",
  "kids_13",
  "edu2",
  "age_50",
  "total_purchase"
)

labels <- c(
  "CE",
  "Male",
  "Kids",
  "High education",
  "Age 40s",
  "Total purchase"
)

print_3x3_profile(df_num, vars, labels)


# s2hand_none ~ ce2_2hand


# s2hand_clothes
# s2hand_furnitures
# s2hand_electronics
# s2hand_kids
# s2hand_sports



# "ce2_2hand", 

# "motiv_2hand_cheap", 
# "motiv_2hand_easy", 
# "motiv_2hand_enviro", 
# "motiv_2hand_social", 
# "motiv_2hand_peer",
# "motiv_2hand_none", 
# "barrier_2hand_expensive", 
# "barrier_2hand_effort", 
# "barrier_2hand_available", 
# "barrier_2hand_peer", 
# "barrier_2hand_secure", 
# "barrier_2hand_trust", 
# "barrier_2hand_none", 


# "ce3_repair", 

# "motiv_repair_convinient", 
# "motiv_repair_easy", 
# "motiv_repair_enviro", 
# "motiv_repair_social", 
# "motiv_repair_peer", 
# "motiv_repair_none", 
# "barrier_repair_expensive", 
# "barrier_repair_effort", 
# "barrier_repair_available", 
# "barrier_repair_peer", 
# "barrier_repair_secure", 
# "barrier_repair_trust", 
# "barrier_repair_none", 



# "ce6_recycle", 

# "motiv_recycle_cheap", 
# "motiv_recycle_easy", 
# "motiv_recycle_enviro", 
# "motiv_recycle_social", 
# "motiv_recycle_peer", 
# "motiv_recycle_none",
# "barrier_recycle_expensive", 
# "barrier_recycle_effort", 
# "barrier_recycle_time", 
# "barrier_recycle_available", 
# "barrier_recycle_trust", 
# "barrier_recycle_none",  


#########################


vars <- c('dummy_ce1','dummy_ce2','dummy_ce3','dummy_ce4','dummy_ce5','dummy_ce6')
labels <- c(
  "Reduce",
  "Second-hand",
  "Repair",
  "Share",
  "Donate",
  "Up-cycle"
)

print_3x3_profile_100(df_num, vars, labels)

#####################################################################


vars <- c(
"barrier_2hand_expensive" ,
"barrier_2hand_effort"  ,  
"barrier_2hand_available",
"barrier_2hand_peer"   , 
"barrier_2hand_secure"   ,
"barrier_2hand_trust" )

labels <- c(
  "Cost",         # Too expensive
  "Effort",
  "Access",   #It requires too much effort
  "Social", 
  "Safety/Hygiene",   # There are no dedicated services near me that allow me to do this
  "Trust"       # People I know don't buy used products
)


print_3x3_profile_100(df_num, vars, labels)





vars<- c( 
"barrier_repair_expensive",
"barrier_repair_effort" ,
"barrier_repair_available",
"barrier_repair_peer"  ,
"barrier_repair_secure"  ,
"barrier_repair_trust"  )


labels <- c(
  "Cost",         # Too expensive
  "Skill",
  "Effort",   #It requires too much effort
  "Access", 
  "Social",   # There are no dedicated services near me that allow me to do this
  "Safety/Hygiene"       # People I know don't buy used products
)

print_3x3_profile_100(df_num, vars, labels)



vars<- c( 
"barrier_recycle_expensive",
"barrier_recycle_effort"  ,
"barrier_recycle_time"    ,
"barrier_recycle_available",
"barrier_recycle_trust"  )



labels <- c(
  "Cost",         # Too expensive
  "Skills",
  "Effort",   #It requires too much effort
  "Access",   # There are no dedicated services near me that allow me to do this
  "Social"       # People I know don't buy used products
)

print_3x3_profile_100(df_num, vars, labels)















#############################################################
  vars <- c(
  "motiv_2hand_cheap", #It's convenient
  "motiv_2hand_easy", # It's easy and convenient
  "motiv_2hand_enviro", # They contribute to a more sustainable environment
  "motiv_2hand_social", #  It allows me to socialize with other people
  "motiv_2hand_peer" # People I know buy used products
)


labels <- c(
  "Cost",         # Too expensive
  "Convenience",   #It requires too much effort
  "Environment",   # There are no dedicated services near me that allow me to do this
  "Social",       # People I know don't buy used products
  "Norms"          # I'm concerned about safety or hygiene
)

print_3x3_profile_100(df_num, vars, labels)


########################################



vars <- c(
  "motiv_repair_convinient",     #It's convenient
  "motiv_repair_easy",      #oIt's easy and convenient
  "motiv_repair_enviro",   #o	I contribute to a more sustainable environment
  "motiv_repair_social",   #o	It allows me to socialize with other people
  "motiv_repair_peer"        #People I know repair or have repaired used items
)
labels <- c(
  "Cost",
  "Convenience",
  "Environment",
  "Social",
  "Norms"
)

print_3x3_profile_100(df_num, vars, labels)


######################################
vars <- c(
   "motiv_recycle_cheap", 
"motiv_recycle_easy", 
"motiv_recycle_enviro", 
"motiv_recycle_social",  "motiv_recycle_peer"        
)
labels <- c(
  "Cost",
  "Convenience",
  "Environment",
  "Social",
  "Norms"
)



print_3x3_profile_100(df_num, vars, labels)
######################################


##################################


items1 <- c(
  "s2hand_clothes",
  "s2hand_furnitures",
  "s2hand_electronics",
  "s2hand_sports"
)



items2<- c(
  "repair_items_clothes", 
                  "repair_items_furnitures", 
                  "repair_items_electronics", 
                  "repair_items_sports")



items3 <- c(
"recycle_clothes", 
                  "recycle_furnitures", 
                  "recycle_electronics", 
                  "recycle_sports")



labels <- c(
  "Clothes",
  "Furniture",
  "Electronics",
  "Sport"
)




make_3x3_mean_table(df_num, 'ce2_2hand')
print_3x3_profile(df_num, items1, labels)

make_3x3_mean_table(df_num, 'ce3_repair')
print_3x3_profile(df_num, items2, labels)

make_3x3_mean_table(df_num, 'ce6_recycle')
print_3x3_profile(df_num, items3, labels)


make_3x3_mean_table(df_num, 'ce6_recycle')
print_3x3_profile(df_num, items3, labels)



make_3x3_mean_table(df_num, 'age')
