#AUT scoring
#code by Kent

library(tidyverse)

getwd()
setwd("C:/Users/kent6/Downloads")

AUT_hooman <- read.csv("scored_AUT_Hooman.csv")
head(AUT_hooman)
colnames(AUT_hooman)
#subset 1 in Darya_final

AUT_hooman1 <- subset(AUT_hooman, AUT_hooman$Darya_final == 1)
AUT_hooman_scores <- AUT_hooman1 %>% group_by(Q1, prompt) %>% summarize(fluency = n(),
                                                                        mean(originality_SemanticDistance), mean(originality_LLM),
                                                                        mean(elaboration_stoplist), mean(elaboration_whitespace))
AUT_hooman_scores['Group'] = as.factor('hooman')

AUT_GPT <- read.csv("GPT_AUT_Long_Scored.csv")
#keep all
head(AUT_GPT)
colnames(AUT_GPT)

AUT_GPT_scores <- AUT_GPT %>% group_by(Q1, prompt) %>% summarize(fluency = n(),
                                                                 mean(originality_SemanticDistance), mean(originality_LLM),
                                                                 mean(elaboration_stoplist), mean(elaboration_whitespace))

AUT_GPT_scores['Group'] = as.factor('AI')

write.csv(AUT_GPT_scores, '4Kim_AUT_GPT_meanScores.csv')
write.csv(AUT_hooman_scores, '4Kim_AUT_hooman_meanScores.csv')
