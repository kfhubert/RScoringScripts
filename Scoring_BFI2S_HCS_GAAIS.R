scoreBFI2S <- function(df) {
  BFI <- df %>% dplyr::select("ID", contains("BFI2S"))
  #overall scores dataframe
  BFIscores <- BFI %>% mutate(BFI_Extraversion = (6-BFI2S_1) + BFI2S_6 + BFI2S_11 + BFI2S_16 + (6 - BFI2S_21) + (6-BFI2S_26)) %>% 
    mutate(BFI_Agreeableness = BFI2S_2 + (6-BFI2S_7) + BFI2S_12 + (6-BFI2S_17) + BFI2S_22 + (6-BFI2S_27)) %>% 
    mutate(BFI_Conscientiousness = (6-BFI2S_3) + (6-BFI2S_8) + BFI2S_13 + BFI2S_18 + BFI2S_23 + (6-BFI2S_28)) %>% 
    mutate(BFI_NegEmotionality = BFI2S_4 + BFI2S_9 + (6-BFI2S_14) + (6-BFI2S_19) + (6-BFI2S_24) + BFI2S_29) %>% 
    mutate(BFI_OpenMindedness = BFI2S_5 + (6-BFI2S_10) + BFI2S_15 + (6-BFI2S_20) + BFI2S_25 + (6-BFI2S_30)) %>% 
    dplyr::select(c(ID, BFI_Extraversion, BFI_Agreeableness, BFI_Conscientiousness, BFI_NegEmotionality, BFI_OpenMindedness))
  
  #Extraversion
  BFI_Extraversion <- BFI %>% 
    dplyr::select(BFI2S_1, BFI2S_6, BFI2S_11, BFI2S_16, BFI2S_21, BFI2S_26) %>% 
    mutate(
      BFI2S_1 = (6-BFI2S_1),
      BFI2S_21 = (6-BFI2S_21),
      BFI2S_26 = (6-BFI2S_26)
    )
  cronbach_alpha_result <- psych::alpha(BFI_Extraversion)
  print(paste("Cronbach Alpha for BFI_Extraversion:", cronbach_alpha_result$total$raw_alpha))
  omega_result <- psych::omega(BFI_Extraversion)
  print(paste("McDonalds Omega for BFI_Extraversion:", omega_result$omega.tot))
  rm(BFI_Extraversion, cronbach_alpha_result, omega_result)
  
  #Agreeableness
  BFI_Agreeableness <- BFI %>% 
    dplyr::select(BFI2S_2, BFI2S_7, BFI2S_12, BFI2S_17, BFI2S_22, BFI2S_27) %>% 
    mutate(
      BFI2S_7 = (6-BFI2S_7),
      BFI2S_17 = (6-BFI2S_17),
      BFI2S_27 = (6-BFI2S_27)
    )
  cronbach_alpha_result <- psych::alpha(BFI_Agreeableness)
  print(paste("Cronbach Alpha for BFI_Agreeableness:", cronbach_alpha_result$total$raw_alpha))
  omega_result <- psych::omega(BFI_Agreeableness)
  print(paste("McDonalds Omega for BFI_Agreeableness:", omega_result$omega.tot))
  rm(BFI_Agreeableness, cronbach_alpha_result, omega_result)
  
  #conscientiousness
  BFI_Conscientiousness <- BFI %>% 
    dplyr::select(BFI2S_3, BFI2S_8, BFI2S_13, BFI2S_18, BFI2S_23, BFI2S_28) %>% 
    mutate(
      BFI2S_3 = (6-BFI2S_3),
      BFI2S_8 = (6-BFI2S_8),
      BFI2S_28 = (6-BFI2S_28)
    )
  cronbach_alpha_result <- psych::alpha(BFI_Conscientiousness)
  print(paste("Cronbach Alpha for BFI_Conscientiousness:", cronbach_alpha_result$total$raw_alpha))
  omega_result <- psych::omega(BFI_Conscientiousness)
  print(paste("McDonalds Omega for BFI_Conscientiousness:", omega_result$omega.tot))
  rm(BFI_Conscientiousness, cronbach_alpha_result, omega_result)
  
  #NegEmotionality
  BFI_NegEmotionality <- BFI %>% 
    dplyr::select(BFI2S_4, BFI2S_9, BFI2S_14, BFI2S_19, BFI2S_24, BFI2S_29) %>% 
    mutate(
      BFI2S_14 = (6-BFI2S_14),
      BFI2S_19 = (6-BFI2S_19),
      BFI2S_24 = (6-BFI2S_24)
    )
  cronbach_alpha_result <- psych::alpha(BFI_NegEmotionality)
  print(paste("Cronbach Alpha for BFI_NegEmotionality:", cronbach_alpha_result$total$raw_alpha))
  omega_result <- psych::omega(BFI_NegEmotionality)
  print(paste("McDonalds Omega for BFI_NegEmotionality:", omega_result$omega.tot))
  rm(BFI_NegEmotionality, cronbach_alpha_result, omega_result)
  
  #OpenMindedness
  BFI_OpenMindedness <- BFI %>% 
    dplyr::select(BFI2S_5, BFI2S_10, BFI2S_15, BFI2S_20, BFI2S_25, BFI2S_30) %>% 
    mutate(
      BFI2S_10 = (6-BFI2S_10),
      BFI2S_20 = (6-BFI2S_20),
      BFI2S_30 = (6-BFI2S_30)
    )
  cronbach_alpha_result <- psych::alpha(BFI_OpenMindedness)
  print(paste("Cronbach Alpha for BFI_OpenMindedness:", cronbach_alpha_result$total$raw_alpha))
  omega_result <- psych::omega(BFI_OpenMindedness)
  print(paste("McDonalds Omega for BFI_OpenMindedness:", omega_result$omega.tot))
  rm(BFI_OpenMindedness, cronbach_alpha_result, omega_result)
  
  
  return(BFIscores)
}

scoreHCS <- function(df) {
  HCS <- df %>% dplyr::select("ID", contains("HCS"))
  HCSscores <- HCS %>% 
    mutate(HCS = HCS_1 + HCS_2 + HCS_3 + HCS_4 +
             HCS_5 + HCS_6 + HCS_7 + HCS_8 +
             (8-HCS_9) + (8-HCS_10) + (8-HCS_11) + (8-HCS_12) +
             (8-HCS_13) + (8-HCS_14) + (8-HCS_15) + (8-HCS_16)) %>% 
    dplyr::select(c(ID, HCS))
  
  names(HCS)
  HCS_selected <- HCS %>%
    dplyr::select(HCS_1, HCS_2, HCS_3, HCS_4, HCS_5, HCS_6, HCS_7, HCS_8,
                  HCS_9, HCS_10, HCS_11, HCS_12, HCS_13, HCS_14, HCS_15, HCS_16) %>% 
    mutate(
      HCS_9 = (8-HCS_9),
      HCS_10 = (8-HCS_10),
      HCS_11 = (8-HCS_11),
      HCS_12 = (8-HCS_12),
      HCS_13 = (8-HCS_13),
      HCS_14 = (8-HCS_14),
      HCS_15 = (8-HCS_15),
      HCS_16 = (8-HCS_16)
    )
  cronbach_alpha_result <- psych::alpha(HCS_selected, check.keys=TRUE)
  print(paste("Cronbach Alpha for HCS:", cronbach_alpha_result$total$raw_alpha))
  omega_result <- psych::omega(HCS_selected)
  print(paste("McDonalds Omega for HCS:", omega_result$omega.tot))
  rm(HCS_selected, cronbach_alpha_result, omega_result)
  return(HCSscores)
}


scoreGAAIS <- function(df) {
  GAAIS <- dplyr::select(df, c("ID"), contains("GAAIS"))
  GAAISscores <- GAAIS %>% mutate(
    GAAISpos = GAAIS_1 + GAAIS_2 + GAAIS_4 + GAAIS_5 + GAAIS_7 + GAAIS_11 + GAAIS_12 + GAAIS_13 + GAAIS_14 + GAAIS_16 + GAAIS_17 + GAAIS_18,
    GAAISneg = GAAIS_3 + GAAIS_6 + GAAIS_8 + GAAIS_9 + GAAIS_10 + GAAIS_15 + GAAIS_19 + GAAIS_20) %>% 
    dplyr::select(c(ID, GAAISpos, GAAISneg))
  
  GAAISpos <- GAAIS %>% 
    dplyr::select(GAAIS_1, GAAIS_2, GAAIS_4, GAAIS_5, GAAIS_7, GAAIS_11, GAAIS_12, GAAIS_13, GAAIS_14, GAAIS_16, GAAIS_17, GAAIS_18)
  cronbach_alpha_result <- psych::alpha(GAAISpos)
  print(paste("Cronbach Alpha for GAAISpos:", cronbach_alpha_result$total$raw_alpha))
  omega_result <- psych::omega(GAAISpos)
  print(paste("McDonalds Omega for GAAISpos:", omega_result$omega.tot))
  rm(GAAISpos, cronbach_alpha_result, omega_result)
  
  GAAISneg <- GAAIS %>% 
    dplyr::select(GAAIS_3, GAAIS_6, GAAIS_8, GAAIS_9, GAAIS_10, GAAIS_15, GAAIS_19, GAAIS_20)
  cronbach_alpha_result <- psych::alpha(GAAISneg)
  print(paste("Cronbach Alpha for GAAISneg:", cronbach_alpha_result$total$raw_alpha))
  omega_result <- psych::omega(GAAISneg)
  print(paste("McDonalds Omega for GAAISneg:", omega_result$omega.tot))
  rm(GAAISneg, cronbach_alpha_result, omega_result)
  
  return(GAAISscores)
}
