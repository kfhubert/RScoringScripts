#KDocs
#Kent Hubert
getwd()
setwd("C:/Users/Kent/Downloads")

library(tidyverse)
#Import file
df <- read.csv("Ending_Survey.csv")

glimpse(df)
#only look at KDOCS questions, make everything numeric
KDOCS <- select(df, c("Pnum"), contains("K_DOCS"))
KDOCS <- KDOCS[-c(1,2),]
KDOCS <- as.data.frame(sapply(KDOCS, as.numeric))
KDOCS <- KDOCS %>% rename(pnum = Pnum)
glimpse(KDOCS)

#Score for each subscale & sum score
subscales <- KDOCS %>% mutate(KDOCS_Everyday = rowSums(across(K_DOCS_1:K_DOCS_11), na.rm = T)) %>% 
  mutate(KDOCS_Scholarly = rowSums(across(K_DOCS_12:K_DOCS_22), na.rm = T)) %>% 
  mutate(KDOCS_Performance = rowSums(across(K_DOCS_23:K_DOCS_32), na.rm = T)) %>% 
  mutate(KDOCS_Science = rowSums(across(K_DOCS_33:K_DOCS_41), na.rm = T)) %>% 
  mutate(KDOCS_Artistic = rowSums(across(K_DOCS_42:K_DOCS_50), na.rm = T)) %>% 
  select(c(pnum, KDOCS_Everyday, KDOCS_Scholarly, KDOCS_Performance, KDOCS_Science, KDOCS_Artistic))

#Create a sum score
KDOCS_Done = subscales %>% mutate(KDOCS_Sum = rowSums(across(KDOCS_Everyday:KDOCS_Artistic), na.rm = T))

#Make 1 df with all the data (easy to merge)
    #Reduce(function(x, y) merge(x, y, by = 'pnum', all = TRUE), list(_____)) <- if combining multiple dataframes
    #OR
    #merge(__, __, by = 'pnum', all = TRUE) <- if only combining 2 data frames