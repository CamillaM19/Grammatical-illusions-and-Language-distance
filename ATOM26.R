#Packages
library(dplyr) #for easily working with the data
library(lme4) #to perform linear mixed effects models
library(lmerTest) #to calculate the p value of the linear mixed effects models
library(ggeffects) # to plot the predictions of the model
library(ggplot2) #for plotting
library(PerformanceAnalytics) #for correlations
library(tidyr) #data curation
library(car) #function vif multicolinearity
library(rstatix) #data stats
library(sjPlot) #beautiful tables outcome
library(emmeans) #marginal means
library(readxl)
library(effects)#marginal means
library(stringr)#to detect strings in databases
library(writexl)
library(ordinal)
options( scipen=999) #to avoid scientific notation


#Upload all experimental data 
data <- read_xlsx("atom2026.xlsx")

#Recoding the data
data = data %>% mutate(sub_id = as.factor(subject_id),
                       spok_lang = as.numeric(spoken_langs),
                       group = as.factor(group),
                       edu = as.factor(newedu),
                       oldedu = as.factor(education),
                       gender = as.factor(gender),
                       age = as.numeric(age),
                       lang1 = as.factor(firstlang_recoded),
                       AoASp = as.numeric(SpanishAoA),
                       ProfSpeakSpanish = as.numeric(SpanishProfSpeak),
                       ProfUnderSpanish = as.numeric(SpanishProfUnd),
                       ProfReadSpanish = as.numeric(SpanishProfRead),
                       SpanExpFri = as.numeric(SpanishExpFr),
                       SpanExpFam = as.numeric(SpanishExpFam), 
                       SpanExpLearn = as.numeric(SpanishExpLearn), 
                       SpanExpRadio = as.numeric(SpanishExpRadio),
                       SpanExpRead = as.numeric(SpanishExpRead), 
                       SpanExpTv = as.numeric (SpanishExpTv),
                       item_id = as.factor(item2),
                       illusion = as.factor(illusion),
                       type = as.factor(stimulustype),
                       response = as.factor(Response),
                       rt = as.numeric (RT))
                       
data = data %>% select(sub_id, spok_lang, group, oldedu, edu, gender, age, lang1, AoASp, ProfSpeakSpanish, ProfUnderSpanish, ProfReadSpanish, SpanExpFri, SpanExpFam, SpanExpLearn, SpanExpRadio, SpanExpRead, SpanExpTv, item_id, illusion, type, response, rt)

summary(data)

length(unique(data$sub_id)) #328
#Participants: uesgji0w, w60max8j,d4xq3c1x, 4aibt5sm, tq832eng, pahn2bwk, wn91wfks, ww75nhu3
#already excluded for sociolinguistic background
length(unique(data$group)) #4

data %>%
  group_by(group) %>%
  summarise(n_subjects = n_distinct(sub_id))
#96 monolinguals, 98 Catalans, 99 Basque, 35 Greek

#Setting proper contrasts

#Sum contrast per group
data$group<- ordered (data$group, levels = c("basque", "catalan", "greek", "monolingual"))
contrasts(data$group) <-contr.sum(4)

#Sum contrast per illusion type
data$illusion<- ordered (data$illusion, levels = c("Attraction", "Comparative", "Missing", "Implausible", "Optical"))
contrasts(data$illusion) <-contr.sum(5)

#Sum contrast for gender
data$gender<- ordered (data$gender, levels = c("Hombre", "Mujer", "Otro"))
contrasts(data$gender) <-contr.sum(3)

#Sum contrast for type
summary(data$type)
data$type<- ordered (data$type, levels = c("C", "T")) #C is control #T is test item
contrasts(data$type) <-contr.sum(2)

#Sum contrast per education
data$edu<- ordered (data$edu, levels = c("Primary", "Secondary", "Tertiary", "Other"))
contrasts(data$edu) <-contr.sum(4)

#Transforming continuous variables

#Age
data = data %>% mutate(age.log = log(age),
                       age.s = scale(age),
                       age_s = scale(age.log))

hist(data$age.s)
hist(data$age_s) #we will use this
hist(data$age.log)
hist(data$age)


#N. of spoken languages
data$spoklang_ord <- factor(data$spok_lang, 
                    levels = c(1, 2, 3, 4, 5, 6, 8), 
                    ordered = TRUE)

print(data$spoklang_ord)
data = data %>% mutate(spok.s = scale(spok_lang))

hist(data$spok_lang)
hist(data$spok.s) 

#RTs
hist(data$rt)
data = data %>% mutate(RT.log = log(rt)) #natural logarithmic transformation
hist(data$RT.log)

#Remove participants for accuracy < 70% in control items

dataf <- data 
summary(dataf)
length(unique(dataf$sub_id))

#Create a distinction between linguistic and non-linguistic illusions
unique(dataf$illusion)

dataf$general_illusion <- ifelse(dataf$illusion %in% c("Attraction", "Comparative", "Missing", "Implausible"), "linguistic_illusion",
                                 ifelse(dataf$illusion == "Optical", "Nonlinguistic_illusion", NA))

#Explore control items and define outliers for accuracy
cdata <- dataf %>%
  filter(type == "C")

#For accuracy check, we code "not sure" as incorrect in both linguistic and optical illusions
cdata <- cdata %>%
  mutate(
    accuracy = case_when(
      # Condizione per sentence = "linguistic"
      general_illusion == "linguistic_illusion" & response %in% c("Muy mal", "Mal", "Ni bien ni mal") ~ 0,
      general_illusion == "linguistic_illusion" & response %in% c("Muy bien", "Bien") ~ 1,
      # Condizione per sentence = "optical"
      general_illusion == "Nonlinguistic_illusion" & response%in% c("Sí", "Not sure") ~ 0,
      general_illusion == "Nonlinguistic_illusion" & response == "No" ~ 1,
    )
  )

correct_per_subject <- cdata %>%
  mutate(accuracy = as.numeric(as.character(accuracy))) %>%
  group_by(sub_id, group, illusion) %>%
  summarise(
    totali = n(),
    corrette = sum(accuracy, na.rm = TRUE),  #Sum of correct responses
    percentuale_corrette = (sum(accuracy, na.rm = TRUE) / n()) * 100  #Percentage of correct responses
  )

#High percentages of errors are reported for missing VP illusions across all groups, 
#so we check the percentage of fillers without them

cdata2 <- cdata %>%
  filter(illusion != "Missing")

correct_per_subject2 <- cdata2 %>%
  mutate(accuracy = as.numeric(as.character(accuracy))) %>%
  group_by(sub_id, group) %>%
  summarise(
    totali = n(),
    corrette = sum(accuracy, na.rm = TRUE),  #Sum of correct responses
    percentuale_corrette = (sum(accuracy, na.rm = TRUE) / n()) * 100  #Percentage of correct responses
  )

#Exclude participants with less than 70% acc considering all controls (optical + linguistic) without Missing VP
exclude_c <- correct_per_subject2 %>%
  filter(percentuale_corrette < 70) %>%
  pull(sub_id)

exclude_c 
length(exclude_c) #31

#Remove from dataset
dataf_clean <- dataf %>%
  filter(!sub_id %in% exclude_c)

length(unique(dataf$sub_id))- length(unique(dataf_clean$sub_id)) #31 excluded

exclude_info <- correct_per_subject2 %>%
  filter(percentuale_corrette < 70) %>%
  select(sub_id, group, percentuale_corrette) #of which:#13 from Basque,
                                                        #7 from Catalan
                                                        #7 from Greek
                                                        #5 from Monolingual

#Let's check the % of errors in linguistic illusions only, excluding Optical illusions
cdata3 <- cdata2 %>%
  filter(illusion != "Optical")

correct_per_subject3 <- cdata3 %>%
  mutate(accuracy = as.numeric(as.character(accuracy))) %>%
  group_by(sub_id, group) %>%
  summarise(
    totali = n(),
    corrette = sum(accuracy, na.rm = TRUE),  #Sum of correct responses
    percentuale_corrette = (sum(accuracy, na.rm = TRUE) / n()) * 100  #Percentage of correct responses
  )

#Exclude participants with less than 70% accuracy considering only linguistic controls, without Missing VP
exclude_c2 <- correct_per_subject3 %>%
  filter(percentuale_corrette < 70) %>%
  pull(sub_id)

exclude_c2
length(exclude_c2) #29 should be excluded, if we consider accuracy in fillers of linguistic illusion only

#Let's consider outliers for all fillers (linguistic + optical WHITOUT missing VP), so 31 outliers

#Analyses on test items (dataset without 31 outliers in optical and linguistic illusions)
datat <- dataf_clean %>%
  filter(type == "T" & illusion != "Missing") #consider only test items, no Missing VP

length(unique(datat$sub_id)) #297 participants
summary(datat)

datat %>%
  group_by(group) %>%
  summarise(n_subjects = n_distinct(sub_id)) 

#Check items x subject
item_counts <- datat %>%
  group_by(sub_id, illusion, type) %>%  
  summarise(n_items = n(), .groups = "drop") 

item_counts
unique(datat$illusion)

#Some Descriptives 
#First, let's code three new variables: AoA, Proficiency in Spanish and Exposure to Spanish
#and see whether the groups differ according to these variables

#AoA of Spanish
datat = datat %>% mutate(AoA.log = log(AoASp),
                         AoA.s = scale(AoASp),
                         AoA_s = scale(AoA.log))

hist(datat$AoA.log)
hist(datat$AoA.s) #use this for analyses

datat %>%
  group_by(group) %>%
  summarise(
    mean_AoASp = mean(AoASp, na.rm = TRUE),
    sd_AoASp = sd(AoASp, na.rm = TRUE)
  )

ggplot(datat, aes(x = group, y = AoASp)) +
  geom_violin(trim = FALSE, alpha = 0.3, color = NA) +
  geom_jitter(width = 0.1, size = 2, alpha = 0.6) +
  stat_summary(fun = mean, geom = "point", size = 4, color = "red") +
  theme_classic() +
  labs(
    x = "Group",
    y = "Age of Acquisition (AoA)"
  )

#There is something strange going on with Spanish monolinguals, since
#They should have a low AoA of Spanish since it's their first and native language 

tabella <- datat[, c("sub_id", "AoASp", "age", "lang1", "group")]
not_mono <- unique(datat$sub_id[datat$AoASp > 8 & datat$group == "monolingual"])
print(not_mono) #According to their responses, these subjects are not monolingual
#because they have a different L1 (Greek, Italian, Valencian)

#Reassign participants to the correct linguistic group
unique(not_mono)
datat$group[datat$sub_id %in% c("zibnh2e3")] <- "greek"
datat$group[datat$sub_id %in% c("hnfuso3w")] <- "catalan"
datat$group[datat$sub_id %in% c("arn9aogy")] <- "catalan"
datat <- datat[!datat$sub_id %in% c("260lnow4", "lazwvxfj", "jgcq7afp"), ] #Excluded from the database
#because their L1 was either Italian or English

length(unique(datat$sub_id)) #294 participants, 9996 observations
summary(datat)

datat %>%
  group_by(group) %>%
  summarise(n = n()) %>%
  print(n = Inf) #84 stimuli x participant

datat %>%
  group_by(group) %>%
  summarise(n_subjects = n_distinct(sub_id)) 

#After AoO Spanish check:
# basque              85
# catalan             94
# greek               29
# monolingual         86

datat %>%
  group_by(group) %>%
  summarise(n_participants = n_distinct(sub_id))

#Chart for Spanish AoA
datat_participant <- datat %>%
  group_by(sub_id, group) %>%
  summarise(AoASp_mean = mean(AoASp, na.rm = TRUE), .groups = "drop")
ggplot(datat_participant, aes(x = group, y = AoASp_mean)) +
  geom_violin(trim = FALSE, alpha = 0.3, color = NA) +
  geom_jitter(width = 0.1, size = 2, alpha = 0.6) +
  stat_summary(fun = mean, geom = "point", size = 4, color = "red") +
  scale_x_discrete(labels = stringr::str_to_title) +
  
  theme_classic() +
  theme(
    axis.text.x = element_text(color = "black", size = 11),
    axis.text.y = element_text(color = "black", size = 11),
    axis.title.x = element_text(color = "black", face = "bold"),
    axis.title.y = element_text(color = "black", face = "bold")
  ) +
  theme_classic() +
  labs(
    x = "Group",
    y = "Spanish Age of Acquisition (AoA)"
  ) 


datat %>%
  group_by(group) %>%
  summarise(
    media = mean(age, na.rm = TRUE),
    dev_std = sd(age), na.rm = TRUE)
  

#Proficiency
#Mean between speaking, listening and reading in Spanish
datat <- datat %>%
  mutate(GlobProf = rowMeans(select(., ProfSpeakSpanish, ProfReadSpanish, ProfUnderSpanish), na.rm = TRUE))


hist(datat$GlobProf)

datat = datat %>% mutate(Prof.log = log(GlobProf),
                         Prof.s = scale(GlobProf),
                         Prof_s = scale(Prof.log))

hist(datat$Prof.log)
hist(datat$Prof.s) 

#Chart for Spanish Proficiency
datat_participant <- datat %>%
  group_by(sub_id, group) %>%
  summarise(GlobProf_mean = mean(GlobProf, na.rm = TRUE), .groups = "drop")
ggplot(datat_participant, aes(x = group, y = GlobProf_mean)) +
  geom_violin(trim = FALSE, alpha = 0.3, color = NA) +
  geom_jitter(width = 0.1, size = 2, alpha = 0.6) +
  stat_summary(fun = mean, geom = "point", size = 4, color = "red") +
  theme_classic() +
  scale_x_discrete(labels = stringr::str_to_title) +
  
  theme_classic() +
  
  # Imposta il testo di tutti gli assi in nero nitido
  theme(
    axis.text.x = element_text(color = "black", size = 11),
    axis.text.y = element_text(color = "black", size = 11),
    axis.title.x = element_text(color = "black", face = "bold"),
    axis.title.y = element_text(color = "black", face = "bold")
  ) +
  labs(
    x = "Group",
    y = "Spanish Proficiency"
  )

#Exposure 
#Mean between exposure with friends, family, reading, learning, TV and Radio 
datat <- datat %>%
  mutate(GlobExp = rowMeans(select(., SpanExpFri, SpanExpFam, SpanExpLearn, SpanExpRadio, SpanExpRead, SpanExpTv), na.rm = TRUE))


hist(datat$GlobExp)

datat = datat %>% mutate(Exp.log = log(GlobExp),
                         Exp.s = scale(GlobExp),
                         Exp_s = scale(Prof.log))

hist(datat$Exp.log)
hist(datat$Exp.s)

#Chart for Spanish Exposure
datat_participant <- datat %>%
  group_by(sub_id, group) %>%
  summarise(GlobExp_mean = mean(GlobExp, na.rm = TRUE), .groups = "drop")
ggplot(datat_participant, aes(x = group, y = GlobExp_mean)) +
  geom_violin(trim = FALSE, alpha = 0.3, color = NA) +
  geom_jitter(width = 0.1, size = 2, alpha = 0.6) +
  stat_summary(fun = mean, geom = "point", size = 4, color = "red") +
  # 1. Modifica i nomi delle etichette (sostituisci "Basque", "Greek", ecc. con i tuoi gruppi)
  scale_x_discrete(labels = c(
    "basque" = "Basque", 
    "greek" = "Greek", 
    "catalan" = "Catalan", 
    "monolingual" = "Monolingual"
  )) +
  
  theme_classic() +
  
  # 2. Imposta il testo dell'asse X in nero
  theme(
    axis.text.x = element_text(color = "black", size = 11)
  ) +
  
  labs(
    x = "Group",
    y = "Spanish Exposure"
  )
  theme_classic() +
  labs(
    x = "Group",
    y = "Spanish Exposure"
  )

#Descriptives for language groups

qqnorm(datat$AoASp)#not normal distribution
qqnorm(datat$GlobProf) #not normal distribution
qqnorm(datat$GlobExp) #not normal distribution

datat %>%
  group_by(group) %>%
  summarise(
    mean_AoASp = mean(AoASp, na.rm = TRUE),
    sd_AoASp = sd(AoASp, na.rm = TRUE),
    mean_GlobProf = mean(GlobProf, na.rm = TRUE), #0-10 scale
    sd_GlobProf = sd(GlobProf, na.rm = TRUE),
    mean_GlobExp = mean(GlobExp, na.rm = TRUE), #0-10 scale
    sd_GlobExp = sd(GlobExp, na.rm = TRUE)
  )

#Kruskal test is used to compare distribution of not-normally distributed
#Data across groups

#Age
kruskal.test(age ~ group, data = datat) 
datat %>% dunn_test(age ~ group, p.adjust.method = "holm")
#Significant difference across all groups

#AoA
kruskal.test(AoASp ~ group, data = datat) 
datat %>% dunn_test(AoASp ~ group, p.adjust.method = "holm")
#Significant difference across all groups

#Proficiency
kruskal.test(GlobProf ~ group, data = datat)
datat %>% dunn_test(GlobProf ~ group, p.adjust.method = "holm")
#Significant difference across all groups

#Exposure
kruskal.test(GlobExp ~ group, data = datat)
datat %>% dunn_test(GlobExp ~ group, p.adjust.method = "holm")
#significant difference across all groups except from Basque vs. Catalan

#Education
chisq.test(datat$group, droplevels(datat$edu), simulate.p.value = TRUE, B = 10000) 

#The groups differ in terms of all the considered variables of the bilingual experience
#except for the Basque and Catalan bilingual groups which do not differ in terms of exposure

#Check correlation between variables
cor.test(datat$AoASp, datat$GlobExp, method = "spearman") #weak negative correlation
#The higher AoA, the lower the exposure
plot(datat$AoASp, datat$GlobExp)
abline(lm(datat$GlobExp ~ datat$AoASp), col = "blue")

cor.test(datat$AoASp, datat$GlobProf, method = "spearman") #moderate negative correlation
#When AoA is higher, proficiency tends to be lower
plot(datat$AoASp, datat$GlobProf)
abline(lm(datat$GlobProf ~ datat$AoASp), col = "blue")

cor.test(datat$GlobExp, datat$GlobProf, method = "spearman") #moderate positive correlation
#The more exposed to Spanish, the higher the proficiency
plot(datat$GlobExp, datat$GlobProf)
abline(lm(datat$GlobProf ~ datat$GlobExp), col = "blue")

#Since exposure and proficiency are positively correlated, we only choose one of them in the analyses
#Given the more variable distribution of exposure compared to proficiency, we select exposure

#Preparing data: compare "not sure" responses across groups in test items
#First, we want to see whether the percentage of 3 (i.e. "not sure") responses differ across groups

#Sum contrast per group
datat$group<- ordered (datat$group, levels = c("basque", "catalan", "greek", "monolingual"))
contrasts(datat$group) <-contr.sum(4)

count_neutral <- datat %>%
  group_by(group) %>%
  summarise(count_notsure = sum(response == "Ni bien ni mal"| response == "Not sure"))

print(count_neutral)

datat %>%
  group_by(group) %>%
  summarise(total_responses = n())

prop_data_neutral <- datat %>%
  group_by(group) %>%
  summarise(
    total = n(),
    count_notsure = sum(response %in% c("Ni bien ni mal", "Not sure")),
    proportion = count_notsure / total
  )

print(prop_data_neutral)

#Compare the proportions
prop.test(
  x = prop_data_neutral$count_notsure,
  n = prop_data_neutral$total,
)

pairwise.prop.test(
  x = prop_data_neutral$count_notsure,
  n = prop_data_neutral$total,
  p.adjust.method = "holm"
)

#Chart neutral responses
ggplot(prop_data_neutral, aes(x = group, y = proportion, fill = group)) +
  geom_col(width = 0.6) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    title = "Neutral responses x Group",
    x = "Group",
    y = "Proportion of Ni bien ni mal/Not sure responses"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

#The only significant difference is between the monolingual and the Basque group.
#We shouldn't exclude the neutral values "3" from the dataset, since there is a significant difference
#in how groups behave in relation to neutral responses. So we can code them as "0" in accuracy.


#Main analyses
#1. Analysis for linguistic illusions on the whole sample

dataling <- datat %>% filter(general_illusion != "Nonlinguistic_illusion")
length(unique(dataling$sub_id))

#Add columns for LD measures
dataling <- dataling %>%
  mutate(
    #Lexical distance
    lexLD = case_when(
      group == "monolingual" ~ "0",
      group == "basque"   ~ "86.4",
      group == "catalan"  ~ "23.5",
      group == "greek"  ~ "70.6",
      TRUE        ~ NA_character_ 
    ),
    
    #Morphosyntactic distance
    gramLD = case_when(
    group == "monolingual" ~ "0",
    group == "basque"   ~ "32.71",
    group == "catalan"  ~ "7",
    group == "greek"  ~ "39.4",
      TRUE        ~ NA_character_
    ),
    
    #Composite LD
    compLD = case_when(
      group == "monolingual" ~ "0",
      group == "basque"   ~ "59.6",
      group == "catalan"  ~ "15.3",
      group == "greek"  ~ "55",
      TRUE        ~ NA_character_
    )
  )

dataling = dataling %>% mutate(lexLD = as.numeric(lexLD),
                       gramLD = as.numeric(gramLD),
                       compLD = as.numeric(compLD))

#Remove RT outliers
fRT <- dataling %>%
  group_by(sub_id) %>%  #±2.5 SD filter is applied x subject
  filter(
    RT.log > mean(RT.log, na.rm = TRUE) - 2.5 * sd(RT.log, na.rm = TRUE) &
      RT.log < mean(RT.log, na.rm = TRUE) + 2.5 * sd(RT.log, na.rm = TRUE)
  ) %>%
  ungroup()

length((fRT$RT.log))
length((dataling$RT.log))

#Compare datasets after outliers removal
length((dataling$RT.log)) - length((fRT$RT.log)) #removed 148 RTs and respective judgements

#Removed RTs per subject
removed_per_subject <- dataling %>%
  group_by(sub_id) %>%
  summarise(total_RT = n_distinct(RT.log)) %>%
  left_join(
    fRT %>%
      group_by(sub_id) %>%
      summarise(kept_RT = n_distinct(RT.log)),
    by = "sub_id"
  ) %>%
  mutate(removed_RT = total_RT - kept_RT) %>%
  print(n = Inf)

removed_per_subject #The maximum of removed RTs x Subject is 2, so no participants
#need to be removed for RTs

dataling <- fRT #consider only the dataset without outliers in RTs
length(unique(dataling$sub_id)) #294
length(unique(dataling$group)) #4

dataling <- dataling %>% #create binary variable for accuracy
  mutate(response_b = case_when(
    response == "Muy mal" ~ 1,
    response == "Mal" ~ 1,
    response == "Ni bien ni mal" ~ 0, #neutral value "3" coded as inaccurate
    response == "Bien" ~ 0,
    response == "Muy bien" ~ 0
  ))

dataling = dataling %>% mutate(response_b = as.factor(response_b))
#We also code the neutral value, as we saw there is a difference between Basque and monolinguals

#Model for accuracy 
#Sum contrast per group
dataling$group<- ordered (dataling$group, levels = c("greek", "catalan", "basque", "monolingual"))
contrasts(dataling$group) <-contr.sum(4)

#Sum contrast for gender
dataling$gender<- ordered (dataling$gender, levels = c("Hombre", "Mujer", "Otro"))
contrasts(dataling$gender) <-contr.sum(3)

#Sum contrast per education
table(dataling$group, dataling$edu) #no prticipants with primary education
dataling$edu<- ordered (dataling$edu, levels = c("Secondary", "Tertiary", "Other"))
contrasts(dataling$edu) <-contr.sum(3)

#Sum contrast per illusion type
dataling$illusion<- ordered (dataling$illusion, levels =  c("Implausible", "Attraction", "Comparative"))
contrasts(dataling$illusion) <-contr.sum(3)
 

modelaccb2 = glmer(response_b ~ group + illusion + spok.s + #accuracy binary
                    + age_s + edu + gender +
                    (1 | sub_id) + 
                    (1 | item_id), control=glmerControl(calc.derivs = FALSE),family=binomial, dataling)

summary(modelaccb2)
vif(modelaccb2)

plot(ggeffect(modelaccb2, terms = c( "illusion", "group"))) 

#Create Excel tables to export the models with different contrast coding
fixedeffects = as.data.frame(summary(modelaccb2)$coefficients)
# write.table(fixedeffects,file = "ModelAJs_comparative_baseline.csv", sep = ";", col.names = NA,
#             qmethod = "double")

#Other contrast coding
#ModelAJs_basquebaseline.csv; levels = c("greek", "catalan", "monolingual", "basque")), ("Comparative", "Attraction", "Implausible"))
#ModelAJs_monobaseline.csv; levels = c("greek", "catalan", "basque", "monolingual")), ("Comparative", "Attraction", "Implausible"))
#ModelAJs_catabaseline.csv; levels = c("greek", "basque", "monolingual", "catalan")), ("Comparative", "Attraction", "Implausible"))
#ModelAJs_comparative_baseline.csv; levels = c("Implausible", "Attraction", "Comparative"))

#Charting the effects
#Chart
library(stringr)
library(scales)

#Group
plot(ggeffect(modelaccb2, terms = c("illusion"))) 
plot(ggeffect(modelaccb2, terms = c("group"))) 
plot(ggeffect(modelaccb2, terms = c("age_s"))) 


#Illusion
#Calculate effects (i.e., for illusion type)
pred_df <- ggeffect(modelaccb2, terms = c("illusion"))

#Modify names for title of the chart
pred_df$x <- stringr::str_to_title(as.character(pred_df$x))

ggplot(pred_df, aes(x = x, y = predicted)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.15) +
  
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
  ) +
  theme_bw() +
  #colors
  theme(
    axis.text.x = element_text(color = "black", size = 15),
    axis.text.y = element_text(color = "black", size = 15),
    axis.title.x = element_text(color = "black", face = "bold"),
    axis.title.y = element_text(color = "black", face = "bold")
  ) +
  
  labs(
    x = "Illusion",
    y = "Accuracy (%)",
    title = "Predicted Accuracy by linguistic illusion"
  )+
  theme(
    axis.title.x = element_text(size = 16), 
    axis.title.y = element_text(size = 16)
  )

#Model for RTs
#Sum contrast per group
dataling$group<- ordered (dataling$group, levels = c("greek", "catalan", "basque", "monolingual"))
contrasts(dataling$group) <-contr.sum(4)

#Sum contrast per illusion type
dataling$illusion<- ordered (dataling$illusion, levels =   c("Comparative", "Attraction", "Implausible"))
contrasts(dataling$illusion) <-contr.sum(3)

modelRTr = lmer(RT.log ~ group * response_b + illusion + spok.s + #accuracy binary
                 + age_s + edu + gender +
                 (1 | sub_id) + 
                 (1 | item_id), dataling)

summary(modelRTr)
vif(modelRTr)

#Charts
plot(ggeffect(modelRTr , terms = c("group", "response_b")))
plot(ggeffect(modelRTr, terms = c("age_s")))


fixedeffects = as.data.frame(summary(modelRTr)$coefficients)
# write.table(fixedeffects,file = "ModelRT_implausible_baseline.csv", sep = ";", col.names = NA,
#             qmethod = "double")

#ModelRT_monobaseline.csv; levels = c("greek", "catalan", "basque", "monolingual")), c("Implausible", "Attraction", "Comparative"))
#ModelRT_basquebaseline.csv; levels = c("greek", "catalan", "monolingual", "basque")), c("Implausible", "Attraction", "Comparative"))
#ModelRT_catabaseline.csv; levels = c("greek", "basque", "monolingual", "catalan")), c("Implausible", "Attraction", "Comparative"))
#ModelRT_attraction_baseline.csv; levels = c("Implausible", "Comparative", "Attraction"))
#ModelRT_implausible_baseline.csv = levels = c("Comparative", "Attraction", "Implausible"))

#Other charts
pred_rt <- ggeffect(modelRTr, terms = c("group"))

#Values back to the original scale (ms)
pred_rt$predicted <- exp(pred_rt$predicted)
pred_rt$conf.low  <- exp(pred_rt$conf.low)
pred_rt$conf.high <- exp(pred_rt$conf.high)

#Capital letter in the chart
pred_rt$x <- stringr::str_to_title(as.character(pred_rt$x))


ggplot(pred_rt, aes(x = x, y = predicted)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.15) +
  theme_bw() +
  theme(
    axis.text.x = element_text(color = "black", size = 15),
    axis.text.y = element_text(color = "black", size = 15),
    axis.title.x = element_text(color = "black", face = "bold"),
    axis.title.y = element_text(color = "black", face = "bold"),
    panel.grid.minor = element_blank() 
  ) +
  labs(
    x = "Group",
    y = "Reaction Time (ms)",
    title = "Predicted Reaction Times by group"
  )

#Other chart (blue dots)
df_pred_sub <- dataling %>%
  mutate(pred_ms = exp(predict(modelRTr, newdata = ., re.form = NULL))) %>% 
  group_by(sub_id, group) %>%
  summarise(pred_rt = mean(pred_ms, na.rm = TRUE), .groups = "drop")

df_pred_group <- df_pred_sub %>%
  group_by(group) %>%
  summarise(mean_group_RT = mean(pred_rt, na.rm = TRUE))

ggplot() +
  geom_jitter(
    data = df_pred_sub, 
    aes(x = group, y = pred_rt), 
    width = 0.15, alpha = 0.4, size = 2.5, color = "darkblue"
  ) +
  scale_y_continuous(
    breaks = seq(from =1500, to = 12500, by = 2500)
  ) +
  geom_point(
    data = df_pred_group, 
    aes(x = group, y = mean_group_RT), 
    size = 4, color = "black"
  ) +
  scale_x_discrete(
    limits = c("basque", "catalan", "greek", "monolingual"),
    labels = c("Basque", "Catalan", "Greek",  "Monolingual")
  ) +
  labs(
    title = "Predicted Reaction Times by group",
    x = "Group",
    y = "Reaction Time (ms)"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(size = 14, face = "plain"),
    axis.title = element_text(size = 16, face = "bold"),
    axis.text = element_text(size = 16, color = "black")
  )

#Chart for illusion
df_pred_sub <- dataling %>%
  mutate(pred_ms = exp(predict(modelRTr, newdata = ., re.form = NULL))) %>% 
  group_by(sub_id, group, response_b, illusion) %>%
  summarise(pred_rt = mean(pred_ms, na.rm = TRUE), .groups = "drop")

df_pred_illusion <- df_pred_sub %>%
  group_by(illusion) %>%
  summarise(mean_illusion_RT = mean(pred_rt, na.rm = TRUE))

ggplot() +
  geom_jitter(
    data = df_pred_sub, 
    aes(x = illusion, y = pred_rt), 
    width = 0.15, alpha = 0.4, size = 2.5, color = "darkblue"
  ) +
  geom_point(
    data = df_pred_illusion, 
    aes(x = illusion, y = mean_illusion_RT), 
    size = 4, color = "black"
  ) +
  scale_y_continuous(
    breaks = seq(from = 2000, to = 12500, by = 5000)
  ) +
  
  labs(
    title = "Predicted Reaction Times by Illusion",
    x = "Illusion",
    y = "Reaction Time (ms)"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(size = 14, face = "plain"),
    axis.title = element_text(size = 16, face = "bold"),
    axis.text = element_text(size = 16, color = "black")
  )

#Chart for Group*response
eff <- ggpredict(modelRTr, terms = c("group", "response_b")) %>%
  as.data.frame() %>%
  mutate(
    pred_ms = exp(predicted),
    conf_low_ms = exp(conf.low),
    conf_high_ms = exp(conf.high)
  )


df_pred_sub <- dataling %>%
  mutate(pred_ms = exp(predict(modelRTr, newdata = ., re.form = NULL))) %>%
  group_by(sub_id, group, response_b) %>%
  summarise(pred_rt = mean(pred_ms, na.rm = TRUE), .groups = "drop")

dodge_width <- 0.4

ggplot() +
  geom_point(
    data = df_pred_sub,
    aes(x = group, y = pred_rt, color = factor(response_b)),
    position = position_jitterdodge(jitter.width = 0.12, dodge.width = dodge_width),
    alpha = 0.3, size = 2
  ) +
  geom_errorbar(
    data = eff,
    aes(x = x, ymin = conf_low_ms, ymax = conf_high_ms, color = group),
    position = position_dodge(width = dodge_width),
    width = 0.15, linewidth = 0.8
  ) +
  geom_point(
    data = eff,
    aes(x = x, y = pred_ms, color = group),
    position = position_dodge(width = dodge_width),
    size = 4
  ) +
  scale_x_discrete(
    limits = c("basque", "catalan", "greek", "monolingual"),
    labels = c("Basque", "Catalan", "Greek", "Monolingual")
  ) +
  scale_color_manual(
    values = c("0" = "#e41a1c", "1" = "#377eb8"),
    labels = c("0" = "Inaccurate", "1" = "Accurate"),
    name = "Accuracy" # Oppure "Response Accuracy"
  ) +
  labs(
    title = "Predicted Reaction Times by Group and Response",
    x = "Group",
    y = "Reaction Time (ms)"
  ) +
  theme_bw() +
  theme(
    axis.title = element_text(size = 15, face = "bold"),
    axis.text = element_text(size = 15, color = "black"),
    legend.title = element_text(size = 16, face = "bold"), 
    legend.text = element_text(size = 15)                  
  )

#Other plots
#Group
plot(ggeffect(modelRTr, terms = c("group"))) 

#Illusion
plot(ggeffect(modelRTr, terms = c("illusion")))

#Age
plot(ggeffect(modelRTr, terms = c("age_s")))

eff <- ggeffect(modelRTr, terms = "age_s")

#Back to ms
mean_age <- mean(dataling$age, na.rm = TRUE)
sd_age   <- sd(dataling$age, na.rm = TRUE)
eff$x <- (eff$x * sd_age) + mean_age

eff$predicted <- exp(eff$predicted)
eff$conf.low  <- exp(eff$conf.low)
eff$conf.high <- exp(eff$conf.high)

plot(eff) +
  labs(
    title = "Predicted Reaction Times by Age",
    x = "Age (years)",
    y = "Reaction Time (ms)"
  ) +
  theme_bw() +
  theme(
    axis.title = element_text(size = 16, face = "bold"),
    axis.text = element_text(size = 16, color = "black")
  )


#2. Analysis for linguistic illusions on bilinguals only

datalingb = dataling %>% filter(group != "monolingual")
length(unique(datalingb$sub_id)) #208, because we exclude the 86 monolinguals

datalingb = datalingb %>% mutate(lexLD = as.numeric(lexLD),
                               gramLD = as.numeric(gramLD),
                               compLD = as.numeric(compLD))

datalingb$group<- ordered (datalingb$group, levels = c("catalan", "greek","basque"))
contrasts(datalingb$group) <-contr.sum(3)
contrasts(datalingb$illusion)

#Transforming measures of LD
#lexLD
datalingb = datalingb %>% mutate(lexld.log = log(lexLD),
                       lexld.s = scale(lexLD),
                       lexld_s = scale(lexld.log))

hist(datalingb$lexld.log)
hist(datalingb$lexld.s) #we will use this for the analysis
hist(datalingb$lexld_s)
hist(datalingb$lexLD)

#gramLD
datalingb = datalingb %>% mutate(gramld.log = log(gramLD),
                                 gramld.s = scale(gramLD),
                                 gramld_s = scale(gramld.log))

hist(datalingb$gramld.log)
hist(datalingb$gramld.s) #we will use this for the analysis
hist(datalingb$gramld_s)
hist(datalingb$gramLD)

#compLD
datalingb = datalingb %>% mutate(compld.log = log(compLD),
                                 compld.s = scale(compLD),
                                 compld_s = scale(compld.log))

hist(datalingb$compld.log)
hist(datalingb$compld.s) #we will use this for the analysis
hist(datalingb$compld_s)
hist(datalingb$compLD)

#Sum contrast per illusion type
datalingb$illusion<- ordered (datalingb$illusion, levels =  c("Attraction",  "Comparative", "Implausible"))
contrasts(datalingb$illusion) <-contr.sum(3)

#Accuracy and RTs models for each LD measure

#Lexical LD
#Accuracy
modelaccbillex2 = glmer(response_b ~ lexld.s * (AoA.s + Exp.s + illusion) + spok.s + #accuracy binary
                         + age_s + edu + gender +
                         (1 | sub_id) +
                         (1 | item_id), control=glmerControl(calc.derivs = FALSE),family=binomial, datalingb)

summary(modelaccbillex2)
vif(modelaccbillex2)

fixedeffects = as.data.frame(summary(modelaccbillex2)$coefficients)
# write.table(fixedeffects,file = "modelaccbillex_impl_baseline.csv", sep = ";", col.names = NA,
#             qmethod = "double")

plot(ggeffect(modelaccbillex2, terms = c("lexld.s", "illusion")))

#Chart
mean_lexld <- mean(datalingb$lexLD, na.rm = TRUE)
sd_lexld   <- sd(datalingb$lexLD, na.rm = TRUE)

eff <- ggeffect(modelaccbillex2, terms = c("lexld.s", "illusion"))
eff$x <- (eff$x * sd_lexld) + mean_lexld

plot(eff) + 
  labs(x = "Lexical LD",
       y = "Accuracy (%)",
       color = "Illusion")+
  theme(
    axis.title = element_text(size = 15, face = "bold", color = "black"),
    axis.text = element_text(size = 15, color = "black"),
    legend.title = element_text(size = 16, face = "bold", , color = "black"), 
    legend.text = element_text(size = 15, color = "black")                  
  )


#Chart lexical LD*Exposure
eff <- ggeffect(modelaccbillex2, terms = c("Exp.s", "lexld.s"))

mean_exp <- mean(datalingb$GlobExp, na.rm = TRUE)
sd_exp   <- sd(datalingb$GlobExp, na.rm = TRUE)

mean_lex <- mean(datalingb$lexLD, na.rm = TRUE)
sd_lex   <- sd(datalingb$lexLD, na.rm = TRUE)

eff$x <- (eff$x * sd_exp) + mean_exp

lexld_valori_reali <- as.numeric(as.character(eff$group)) * sd_lex + mean_lex
eff$group <- factor(round(lexld_valori_reali, 1))

plot(eff) +
  scale_x_continuous(breaks = seq(0, 10, by = 2), limits = c(0, 10)) +
  labs(
    x = "Daily exposure to Spanish (0-10)",
    y = "Accuracy (%)",
    color = "Lexical LD (0-100)"
  ) +
  theme_bw() +
  theme(
    axis.title = element_text(size = 15, face = "bold", color = "black"),
    axis.text = element_text(size = 15, color = "black"),
    legend.title = element_text(size = 16, face = "bold", , color = "black"), 
    legend.text = element_text(size = 15, color = "black")                  
  )

#RTs

#Sum contrast per illusion type
datalingb$illusion<- ordered (datalingb$illusion, levels =  c("Attraction", "Implausible", "Comparative"))
contrasts(datalingb$illusion) <-contr.sum(3)

modelRTlexld2 = lmer(RT.log ~ lexld.s * (AoA.s + Exp.s + illusion) + response_b + spok.s + #accuracy binary
                      + age_s + edu + gender +
                      (1 | sub_id) + 
                      (1 | item_id), datalingb)

summary(modelRTlexld2)
vif(modelRTlexld2)

fixedeffects = as.data.frame(summary(modelRTlexld2)$coefficients)
# write.table(fixedeffects,file = "modelRTlexld_impl_baseline.csv", sep = ";", col.names = NA,
#             qmethod = "double")


plot(ggeffect(modelRTlexld2, terms = c( "lexld.s", "response_b")))
plot(ggeffect(modelRTlexld2, terms = c( "AoA.s")))

#Chart for age of onset of Spanish
eff_aoa <- ggeffect(modelRTlexld2, terms = "AoA.s [all]")

aoa_mean <- mean(datalingb$AoASp, na.rm = TRUE)
aoa_sd   <- sd(datalingb$AoASp, na.rm = TRUE)

eff_aoa$aoa_orig <- (eff_aoa$x * aoa_sd) + aoa_mean
eff_aoa$rt_ms    <- exp(eff_aoa$predicted)
eff_aoa$low_ms   <- exp(eff_aoa$conf.low)
eff_aoa$high_ms  <- exp(eff_aoa$conf.high)

ggplot(eff_aoa, aes(x = aoa_orig, y = rt_ms)) +
  geom_ribbon(aes(ymin = low_ms, ymax = high_ms), alpha = 0.2, fill = "black") +
  geom_line(color = "black", linewidth = 1.2) +
  labs(
    title = "Predicted Reaction Times by Age of Acquisition",
    x = "AoA of Spanish (years)",
    y = "Reaction Time (ms)"
  ) +
  theme_bw() +
  theme(
    axis.title = element_text(size = 15, face = "bold", color = "black"),
    axis.text = element_text(size = 15, color = "black")
  )

#Morphosyntactic LD
#Accuracy

modelaccbilmorph2 = glmer(response_b ~ gramld.s * (AoA.s + Exp.s + illusion) + spok.s + #accuracy binary
                           + age_s + edu + gender +
                           (1 | sub_id) +
                           (1 | item_id), control=glmerControl(calc.derivs = FALSE),family=binomial, datalingb)

summary(modelaccbilmorph2)
vif(modelaccbilmorph2)

fixedeffects = as.data.frame(summary(modelaccbilmorph2)$coefficients)
# write.table(fixedeffects,file = "modelaccbilmorph.csv", sep = ";", col.names = NA,
#             qmethod = "double")


#RTs
modelRTmorphld2 = lmer(RT.log ~ gramld.s * (AoA.s + Exp.s + illusion) + response_b + spok.s + #accuracy binary
                        + age_s + edu + gender +
                        (1 | sub_id) + 
                        (1 | item_id), datalingb)



summary(modelRTmorphld2)
vif(modelRTmorphld2)

fixedeffects = as.data.frame(summary(modelRTmorphld2)$coefficients)
# write.table(fixedeffects,file = "modelrtbilmorph.csv", sep = ";", col.names = NA,
#             qmethod = "double")


plot(ggeffect(modelRTmorphld2, terms = c( "gramld.s", "illusion")))

#Chart
mean_gramld <- mean(datalingb$gramLD, na.rm = TRUE)
sd_gramld   <- sd(datalingb$gramLD, na.rm = TRUE)

eff <- ggeffect(modelRTmorphld2, terms = c("gramld.s", "illusion"))

eff$x <- (eff$x * sd_gramld) + mean_gramld

eff$predicted <- exp(eff$predicted)
eff$conf.low  <- exp(eff$conf.low)
eff$conf.high <- exp(eff$conf.high)

plot(eff) +
  labs(
    x = "Mrphosyntactic LD",
    y = "Reaction Time (ms)",
    color = "Illusion"
  )+
  theme_bw() +
  theme(
    axis.title = element_text(size = 15, face = "bold", color = "black"),
    axis.text = element_text(size = 15, color = "black"),
    legend.title = element_text(size = 16, face = "bold", , color = "black"), 
    legend.text = element_text(size = 15, color = "black")                  
  )

fixedeffects = as.data.frame(summary(modelRTmorphld2)$coefficients)
# write.table(fixedeffects,file = "modelRTmorphld.csv", sep = ";", col.names = NA,
#             qmethod = "double")

#Composite LD
#Accuracy

modelaccbilcomp2 = glmer(response_b ~ compld.s * (AoA.s + Exp.s + illusion) + spok.s + #accuracy binary
                          + age_s + edu + gender +
                          (1 | sub_id) +
                          (1 | item_id), control=glmerControl(calc.derivs = FALSE),family=binomial, datalingb)

summary(modelaccbilcomp2)
vif(modelaccbilcomp2)

fixedeffects = as.data.frame(summary(modelaccbilcomp2)$coefficients)
# write.table(fixedeffects,file = "modelaccbilcomp.csv", sep = ";", col.names = NA,
#             qmethod = "double")

#RTs
modelRTcompld2 = lmer(RT.log ~ compld.s * (AoA.s + Exp.s + illusion) + response_b + spok.s + #accuracy binary
                       + age_s + edu + gender +
                       (1 | sub_id) + 
                       (1 | item_id), datalingb)



summary(modelRTcompld2)
vif(modelRTcompld2)

fixedeffects = as.data.frame(summary(modelRTcompld2)$coefficients)
# write.table(fixedeffects,file = "modelcompldRT.csv", sep = ";", col.names = NA,
#             qmethod = "double")

plot(ggeffect(modelRTcompld, terms = c("illusion")))
