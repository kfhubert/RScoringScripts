#KDOCS Function Scoring
#Kent Hubert

score_KDOCS <- function(df) {
  KDOCS <- KDOCS %>% rename(pnum = Pnum)
  KDOCS <- select(df, c("pnum"), contains("K_DOCS"))
  KDOCS <- KDOCS[-c(1,2),]
  KDOCS <- as.data.frame(sapply(KDOCS, as.numeric))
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
  return(KDOCS_Done)
}