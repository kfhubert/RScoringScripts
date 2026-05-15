#CAQ Scoring Code
#By Kent Hubert
getwd()
setwd()
#####
#Function used below#
#####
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
#####
#Import file
#IN PAST CODE
df <- read.csv("Ending_Survey.csv")


#ONly look at CAQ questions
#IN PAST CODE
CAQ_prime <- select(df, c("Pnum"), contains("CAQ"))
CAQ_prime <- CAQ_prime[-c(1,2),]
CAQ_prime <- CAQ_prime %>% rename(pnum = Pnum)
glimpse(CAQ_prime)

#Write CAQ df into CSV, manually edit '_text' sections to all be numbers
##write.csv(CAQ_prime, file = "CAQ_Read.csv")

#Re-read in CAQ file
CAQ <- read.csv('CAQ_Read.csv', na.strings=c("","NA"))
CAQ[is.na(CAQ)] <- 0

#Scoring eqch subscale and giving variable neames
#LONGEST PART

CAQ = CAQ %>% group_by(pnum) %>% 
  mutate(CAQsub_Art = ifelse('7' %in% checkRow(CAQ_art), (sumRow(CAQ_art) - 7) + (7 * as.numeric(CAQ_art_7_TEXT)), sumRow(CAQ_art)),
         CAQsub_Music = ifelse('7' %in% checkRow(CAQ_music), (sumRow(CAQ_music) - 7) + (7 * as.numeric(CAQ_music_7_TEXT)), sumRow(CAQ_music)),
         CAQsub_Dance = ifelse('7' %in% checkRow(CAQ_dance), (sumRow(CAQ_dance) - 7) + (7 * as.numeric(CAQ_dance_7_TEXT)), sumRow(CAQ_dance)),
         CAQsub_Architecture = ifelse('7' %in% checkRow(CAQ_architecture), (sumRow(CAQ_architecture) - 7) + (7 * as.numeric(CAQ_architecture_7_TEXT)), sumRow(CAQ_architecture)),
         CAQsub_Writing = ifelse('7' %in% checkRow(CAQ_writing), (sumRow(CAQ_writing) - 7) + (7 * as.numeric(CAQ_writing_7_TEXT)), sumRow(CAQ_writing)),
         CAQsub_Humor = sumSub(CAQ_humor),
         CAQsub_Film = ifelse('7' %in% checkRow(CAQ_film), (sumRow(CAQ_film) - 7) + (7 * as.numeric(CAQ_film_7_TEXT)), sumRow(CAQ_film)),
         CAQsub_Culinary = ifelse('7' %in% checkRow(CAQ_culinary), (sumRow(CAQ_culinary) - 7) + (7 * as.numeric(CAQ_culinary_7_TEXT)), sumRow(CAQ_culinary)))

CAQ_writing = select(CAQ, c(pnum, CAQ_writing, CAQ_writing_7_TEXT, CAQsub_Writing))


#Science (5,6) and Invention (6,7) need case_when() addition
CAQ = CAQ %>% mutate(CAQsub_Science = case_when(('5' %in% checkRow(CAQ_science)) && !('6' %in% checkRow(CAQ_science)) ~ (sumRow(CAQ_science) - 5) + (5 * as.numeric(CAQ_science_5_TEXT)),
                                          !('5' %in% checkRow(CAQ_science)) && ('6' %in% checkRow(CAQ_science)) ~ (sumRow(CAQ_science) - 6) + (6 * as.numeric(CAQ_science_6_TEXT)),
                                          ('5' %in% checkRow(CAQ_science)) && ('6' %in% checkRow(CAQ_science)) ~ (sumRow(CAQ_science) - 11) + (5 * as.numeric(CAQ_science_5_TEXT)) + (6 * as.numeric(CAQ_science_6_TEXT)),
                                          TRUE ~ sumSub(CAQ_science))) %>% 
  mutate(CAQsub_Invention = case_when((('6' %in% checkRow(CAQ_invention)) && ('7' %in% checkRow(CAQ_invention))) ~ (sumRow(CAQ_science) - 6) + (6 * as.numeric(CAQ_invention_6_TEXT)),
                                      ('6' %in% checkRow(CAQ_invention)) && ('7' %in% checkRow(CAQ_invention)) ~ (sumRow(CAQ_science) - 7) + (7 * as.numeric(CAQ_invention_7_TEXT)),
                                      ('6' %in% checkRow(CAQ_invention)) && ('7' %in% checkRow(CAQ_invention)) ~ (sumRow(CAQ_science) - 13) + (6 * as.numeric(CAQ_invention_6_TEXT)) + (7 * as.numeric(CAQ_invention_7_TEXT)),
                                    TRUE ~ sumSub(CAQ_invention)))

#Make 1 
CAQ_sub <- select(CAQ, c("pnum"), contains("CAQsub"))
#Sum all subscales of CAQ
CAQ_Done <- CAQ_sub %>% mutate(CAQ_total = rowSums(across(CAQsub_Art:CAQsub_Invention), na.rm = T))



#new test
#Scoring eqch subscale and giving variable names
colnames(CAQ)
CAQ <- CAQ %>% group_by(pnum) %>% 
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


CAQ %>% group_by(pnum) %>% summarize(test = maxRow(CAQ_humor))
CAQ %>% group_by(pnum) %>% summarize(test = maxRow(CAQ_film))
CAQ %>% group_by(pnum) %>% summarize(test = maxRow(CAQ_science))

write.csv(CAQ, "test.csv")
#####
#Testing splitting char that is actually a string of numbers
#####
t <- CAQ %>% select(c(pnum, CAQ_art, CAQ_art_7_TEXT))
glimpse(t)
t2 = t %>% group_by(pnum) %>% mutate(music = ifelse('7' %in% checkRow(CAQ_music), (sumRow(CAQ_music) - 7) + (7 * as.numeric(CAQ_music_7_TEXT)), sumRow(CAQ_music)))
t[is.na(t)] <- 0
write.csv(CAQ, file = "CAQ_Read.csv")
select(strsplit(t$CAQ_art[1], ','), contains('3'))
'4' %in% unlist(strsplit(t$CAQ_art[1], ','))
'3' %in% checkRow(t$CAQ_art[1])

max(as.numeric(unlist(strsplit(t$CAQ_art[1], ','))))
t_test <- t %>% group_by(pnum) %>% mutate(tester = maxRow(CAQ_art))


t <- CAQ[CAQ$pnum == 328,]$CAQ_film
t
typeof(t)
t
t2 = " "
t == t2
t == ""
?read.csv()
