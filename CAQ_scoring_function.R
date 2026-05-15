#CAQ Scoring Function
#Kent Hubert

sumRow <- function(Crow){
  sum <- sum(as.numeric(unlist(strsplit(Crow, ','))))
  return(sum)
}

checkRow <- function(Crow){
  return(unlist(strsplit(Crow, ',')))
}

maxRow <- function(Crow){
  maxim <- max(as.numeric(unlist(strsplit(Crow, ','))))
  return(maxim)
}


manualCheck_CAQ <- function(df){
  CAQ_prime <- select(df, c("Pnum"), contains("CAQ"))
  CAQ_prime <- CAQ_prime[-c(1,2),]
  CAQ_prime <- CAQ_prime %>% rename(pnum = Pnum)
  glimpse(CAQ_prime)
  
  #Write CAQ df into CSV, manually edit '_text' sections to all be numbers
  write.csv(CAQ_prime, file = "CAQ_Read.csv")
}


score_CAQ <- function(CAQ){
  CAQ[is.na(CAQ)] <- 0
  #classic CAQ scoring
  
  #Scoring eqch subscale and giving variable neames
  CAQ = CAQ %>% group_by(pnum) %>% 
    mutate(CAQsub_Art = ifelse('7' %in% checkRow(CAQ_art), (sumRow(CAQ_art) - 7) + (7 * as.numeric(CAQ_art_7_TEXT)), sumRow(CAQ_art)),
           CAQsub_Music = ifelse('7' %in% checkRow(CAQ_music), (sumRow(CAQ_music) - 7) + (7 * as.numeric(CAQ_music_7_TEXT)), sumRow(CAQ_music)),
           CAQsub_Dance = ifelse('7' %in% checkRow(CAQ_dance), (sumRow(CAQ_dance) - 7) + (7 * as.numeric(CAQ_dance_7_TEXT)), sumRow(CAQ_dance)),
           CAQsub_Architecture = ifelse('7' %in% checkRow(CAQ_architecture), (sumRow(CAQ_architecture) - 7) + (7 * as.numeric(CAQ_architecture_7_TEXT)), sumRow(CAQ_architecture)),
           CAQsub_Writing = ifelse('7' %in% checkRow(CAQ_writing), (sumRow(CAQ_writing) - 7) + (7 * as.numeric(CAQ_writing_7_TEXT)), sumRow(CAQ_writing)),
           CAQsub_Humor = sumRow(CAQ_humor),
           CAQsub_Film = ifelse('7' %in% checkRow(CAQ_film), (sumRow(CAQ_film) - 7) + (7 * as.numeric(CAQ_film_7_TEXT)), sumRow(CAQ_film)),
           CAQsub_Culinary = ifelse('7' %in% checkRow(CAQ_culinary), (sumRow(CAQ_culinary) - 7) + (7 * as.numeric(CAQ_culinary_7_TEXT)), sumRow(CAQ_culinary)))
  
  CAQ_writing = select(CAQ, c(pnum, CAQ_writing, CAQ_writing_7_TEXT, CAQsub_Writing))
  
  
  #Science (5,6) and Invention (6,7) need case_when() addition
  CAQ = CAQ %>% mutate(CAQsub_Science = case_when(('5' %in% checkRow(CAQ_science)) && !('6' %in% checkRow(CAQ_science)) ~ (sumRow(CAQ_science) - 5) + (5 * as.numeric(CAQ_science_5_TEXT)),
                                                  !('5' %in% checkRow(CAQ_science)) && ('6' %in% checkRow(CAQ_science)) ~ (sumRow(CAQ_science) - 6) + (6 * as.numeric(CAQ_science_6_TEXT)),
                                                  ('5' %in% checkRow(CAQ_science)) && ('6' %in% checkRow(CAQ_science)) ~ (sumRow(CAQ_science) - 11) + (5 * as.numeric(CAQ_science_5_TEXT)) + (6 * as.numeric(CAQ_science_6_TEXT)),
                                                  TRUE ~ sumRow(CAQ_science))) %>% 
    mutate(CAQsub_Invention = case_when((('6' %in% checkRow(CAQ_invention)) && ('7' %in% checkRow(CAQ_invention))) ~ (sumRow(CAQ_science) - 6) + (6 * as.numeric(CAQ_invention_6_TEXT)),
                                        ('6' %in% checkRow(CAQ_invention)) && ('7' %in% checkRow(CAQ_invention)) ~ (sumRow(CAQ_science) - 7) + (7 * as.numeric(CAQ_invention_7_TEXT)),
                                        ('6' %in% checkRow(CAQ_invention)) && ('7' %in% checkRow(CAQ_invention)) ~ (sumRow(CAQ_science) - 13) + (6 * as.numeric(CAQ_invention_6_TEXT)) + (7 * as.numeric(CAQ_invention_7_TEXT)),
                                        TRUE ~ sumRow(CAQ_invention)))
  
  #Make 1 
  CAQ_sub <- select(CAQ, c("pnum"), contains("CAQsub"))
  #Sum all subscales of CAQ
  CAQ_Done <- CAQ_sub %>% mutate(CAQ_total = rowSums(across(CAQsub_Art:CAQsub_Invention), na.rm = T))
  return(CAQ_Done)
}


score_CAQ2 <- function(CAQ){
  CAQ[is.na(CAQ)] <- 0
  #just adding 1-7 not adding additional multiplication part
  
  #Scoring eqch subscale and giving variable names
  CAQ = CAQ %>% group_by(pnum) %>% 
    mutate(CAQsub_Art = sumRow(CAQ_art),
           CAQsub_Music = sumRow(CAQ_music),
           CAQsub_Dance = sumRow(CAQ_dance),
           CAQsub_Architecture = sumRow(CAQ_architecture),
           CAQsub_Writing = sumRow(CAQ_writing),
           CAQsub_Humor = sumRow(CAQ_humor),
           CAQsub_Film = sumRow(CAQ_film),
           CAQsub_Culinary = sumRow(CAQ_culinary),
           CAQsub_Science = sumRow(CAQ_science),
           CAQsub_Invention = sumRow(CAQ_invention))
  
  #Make 1 
  CAQ_sub <- select(CAQ, c("pnum"), contains("CAQsub"))
  
  #Sum all subscales of CAQ as new row and make final dataframe
  CAQ_Done <- CAQ_sub %>% mutate(CAQ_total = rowSums(across(CAQsub_Art:CAQsub_Invention), na.rm = T))
  return(CAQ_Done)
}


score_CAQ3 <- function(CAQ){
  CAQ[is.na(CAQ)] <- 0
  #dumb scoring - just take the max
  
  
  #Scoring eqch subscale and giving variable names
  CAQ = CAQ %>% group_by(pnum) %>% 
    mutate(CAQsub_Art = maxRow(CAQ_art),
           CAQsub_Music = maxRow(CAQ_music),
           CAQsub_Dance = maxRow(CAQ_dance),
           CAQsub_Architecture = maxRow(CAQ_architecture),
           CAQsub_Writing = maxRow(CAQ_writing),
           CAQsub_Humor = maxRow(CAQ_humor),
           CAQsub_Film = maxRow(CAQ_film),
           CAQsub_Culinary = maxRow(CAQ_culinary),
           CAQsub_Science = maxRow(CAQ_science),
           CAQsub_Invention = maxRow(CAQ_invention))
  
  #Make 1 
  CAQ_sub <- select(CAQ, c("pnum"), contains("CAQsub"))
  
  #Sum all subscales of CAQ as new row and make final dataframe
  CAQ_Done <- CAQ_sub %>% mutate(CAQ_total = rowMeans(across(CAQsub_Art:CAQsub_Invention), na.rm = T))
  return(CAQ_Done)
}
