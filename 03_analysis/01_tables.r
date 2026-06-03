

#####################################
#### not weighted
#####################################
table(df$ce1_reduce, df$ce2_2hand)




###########################################################
#### Weigthed tables
##########################################################
xtabs(weights ~ ce1_reduce + ce2_2hand, data = df)

xtabs(weights ~ motiv_2hand_none + ce2_2hand, data = df)

xtabs(weights ~ s2hand_none + ce2_2hand, data = df)
xtabs(weights ~ s2hand_none + motiv_2hand_none, data = df)

xtabs(weights ~ motiv_2hand_easy + ce2_2hand, data = df)



xtabs(weights ~ ce2_2hand , data = df)

#####################################################################

# How is the second hand behaviour distirbuted?

## Who is buyng second-hand?


## What are the motivation of the ones that do it?

## What are the barriers 