##### MEXICO AND PERU MARGINAL MEANS
##### Last Edited: June 26, 2024

#Packages
library(cregg)
library(dplyr)
library(tidyverse)
library(ggplot2)
library(cjoint)

#attributes: elect, anticor, press, health, elect

#variables I need to keep from mexico:
#Q9: respondentID
#Q18: age
#Q19: gender
#Q21: living (needs to be binary, city/not city)
#Q22: education (needs to be binned??)
#Q23: income
#Q24: ideology
#Q25: party
#Q27: econ text
#Q28: vio text
#Q47, 49, 51, 53, 55: conjoint something
#Q46, 48, 50, 52, 54: conjoint responses

##### MEXICO EDITING #####
#manipulate data to make it easier to work with
#import data (include conjoint responses, respondentID, and any covariates/controls)
mexico = read.qualtrics("mexico_raw.csv", response = c("Q46", "Q48", "Q50", "Q52", "Q54"), letter = "F", respondentID = "Q9", new.format = F, covariates = c("Q18", "Q19", "Q21", "Q22", "Q23", "Q24", "Q25", "Q47", "Q49", "Q51", "Q53", "Q55"))

#create new conjoint variables according to attribute level
mexico$judges[mexico$Posicion.politica.1 == "Planea impedir que el presidente obtenga el poder de destituir a los jueces"] = "Positive Judges"
mexico$judges[mexico$Posicion.politica.1 == "Planea dar al presidente el poder de destituir a los jueces"] = "Negative Judges"
mexico$anticor[mexico$Posicion.politica.2 == "Planea fortalecer El Sistema Nacional Anticorrupcion"] = "Positive Corruption"
mexico$anticor[mexico$Posicion.politica.2 == "Planea debilitar El Sistema Nacional Anticorrupcion"] = "Negative Corruption"
mexico$press[mexico$Posicion.politica.3 == "Planea impedir que el presidente obtenga el poder para arrestar a la periodistas"] = "Positive Press"
mexico$press[mexico$Posicion.politica.3 == "Planea dar al presidente el poder para arrestar a la periodistas"] = "Negative Press"
mexico$health[mexico$Posicion.politica.4 == "Planea aumentar los fondos para INSABI"] = "Positive Healthcare"
mexico$health[mexico$Posicion.politica.4 == "Planea reducir los fondos para INSABI"] = "Negative Healthcare"
mexico$elect[mexico$Posicion.politica.5 == "Planea impedir que el presidente obtenga el poder de nombrar copartidarios para supervisar el conteo de votos"] = "Positive Elections"
mexico$elect[mexico$Posicion.politica.5 == "Planea dar al presidente el poder de nombrar copartidarios para supervisar el conteo de votos"] = "Negative Elections"

#rename other covariates/controls, including covariates from conjoint (spanish to english)
mexico = mexico %>%
  rename(age = Q18) %>%
  rename(gender = Q19) %>%
  rename(living = Q21) %>%
  rename(edu = Q22) %>%
  rename(income = Q23) %>%
  rename(ideo = Q24)%>%
  rename(party = Q25)

mexico = mexico %>%
  rename(race_prof = `Etnicidad/Raza`) %>%
  rename(party_prof = Partido) %>%
  rename(profession_prof = Profesion) %>%
  rename(gender_prof = Sexo)
  

#recode control variables
#living
mexico$living_bin[mexico$living == "Ciudad"] = "City"
mexico$living_bin[mexico$living %in% c("Barrios fuera del area/los suburbios", "En una \xe1rea rural/zona rural", "En un pueblo cerca de una \xe1rea rural/zona rural", "Barrios fuera del area/los suburbios\n", "No se", "Prefiero no responder")] = "Not City"
mexico$living_bin = as.factor(mexico$living_bin)

#income
mexico$income_binned[mexico$income %in% c("Entre $0 y $2,900 pesos", "Inaplicable", "No se", "Prefiero no responder")] = "Low"
mexico$income_binned[mexico$income %in% c("Entre $2,901 y $3,600 pesos", "Entre $3,601 y $5,800 pesos")] = "Medium"
mexico$income_binned[mexico$income %in% c("Entre $5,801 y $8,700 pesos", "M\xe1s de $8,700 pesos")] = "High"
mexico$income_binned = as.factor(mexico$income_binned) %>%
  relevel(ref = "Low")

#education
mexico$edu_binned[mexico$edu %in% c("Ningun", "Prefiero no responder")] = "None"
mexico$edu_binned[mexico$edu %in% c("Primaria (incompleta o completa)", "Secundaria (incompleta o completa)")] = "Some"
mexico$edu_binned[mexico$edu %in% c("Superior, tecnica o universitaria (incompleta o completa)")] = "Lots"
mexico$edu_binned = as.factor(mexico$edu_binned) %>%
  relevel(ref = "None")

#party
mexico$party_bin[mexico$party == "MORENA"] = "Incumbent"
mexico$party_bin[mexico$party %in% c("No se", "PAN", "PRD", "Prefiero no responder", "PRI", "Otro (\xbfCu\xe1l?)")] = "Opposition"
mexico$party_bin = as.factor(mexico$party_bin) %>%
  relevel(ref = "Opposition")

#party_prof
mexico$party_prof_bin[mexico$party_prof == "MORENA"] = "Incumbent Candidate"
mexico$party_prof_bin[mexico$party_prof %in% c("Independiente", "PAN", "PRI")] = "Opposition Candidate"
mexico$party_prof_bin = as.factor(mexico$party_prof_bin) %>%
  relevel(ref = "Opposition Candidate")

#age
mexico$age_binned[mexico$age %in% c(18, 19, 20, 21, 22, 23, 24, 25)] = "Ages 18-25"
mexico$age_binned[mexico$age %in% c(26, 27, 28, 29, 30, 31, 32, 33, 34, 35)] = "Ages 26-35"
mexico$age_binned[mexico$age %in% c(36, 37, 38, 39, 40, 41, 42, 43, 44, 45)] = "Ages 36-45"
mexico$age_binned[mexico$age %in% c(46, 47, 48, 49, 50, 51, 52, 53, 54, 55)] = "Ages 46-55"
mexico$age_binned[mexico$age >= 56] = "Ages 56+"
mexico$age_binned = factor(mexico$age_binned, levels = c("Ages 18-25", "Ages 26-35", "Ages 36-45", "Ages 46-55", "Ages 56+"))

#ideology
mexico$ideo_binned[mexico$ideo %in% c(0, 1, 2, 3)] = "Liberal"
mexico$ideo_binned[mexico$ideo %in% c(4, 5, 6)] = "Independent"
mexico$ideo_binned[mexico$ideo %in% c(7, 8, 9, 10)] = "Conservative"
mexico$ideo_binned = as.factor(mexico$ideo_binned) %>%
  relevel(ref = "Independent")

#make sure all variables are factor
mexico$judges = as.factor(mexico$judges)
mexico$anticor = as.factor(mexico$anticor)
mexico$press = as.factor(mexico$press)
mexico$health = as.factor(mexico$health)
mexico$elect = as.factor(mexico$elect)
mexico = subset(mexico, gender == "Mujer/femenino"| gender == "Hombre/masculino")
mexico$gender = as.factor(mexico$gender)


##### MEXICO ANALYSIS (MM) #####

#these are the labels of the attribute levels; will be needed for making pretty charts
mexico$label[mexico$judges == "Positive Judges"] = "Pro-Judges"
mexico$label[mexico$judges == "Negative Judges"] = "Anti-Judges"
mexico$label[mexico$anticor == "Positive Corruption"] = "Anti-Corruption"
mexico$label[mexico$anticor == "Negative Corruption"] = "Pro-Corruption"
mexico$label[mexico$press == "Positive Press"] = "Free Press"
mexico$label[mexico$press == "Negative Press"] = "Restricted Press"
mexico$label[mexico$elect == "Positive Elections"] = "Clean Elections"
mexico$label[mexico$elect == "Negative Elections"] = "Corrupt Elections"
mexico$label[mexico$health == "Positive Healthcare"] = "Pro-Healthcare"
mexico$label[mexico$health == "Negative Healthcare"] = "Anti-Healthcare"


#baseline marginal means
mm_mexico = cj(mexico, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof, id = ~respondentIndex, estimate = "mm")

plot(mm_mexico, vline = 0.5, xlab = "Marginal Means Estimate")

mm_mexico_all = cj(mexico, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + living_bin + party_bin, id = ~respondentIndex)

plot(mm_mexico_all, vline = 0, xlab = "Marginal Means Estimate")

#marginal means interaction (moderating variable: age)

cj_mexico_age = cj_anova(mexico, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + gender + income_binned + ideo_binned + living_bin + party_bin, by = ~age_binned)
cj_mexico_age
#significant (p=0.0046)

mm_mexico_age = cj(mexico, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + gender + income_binned + ideo_binned + living_bin, id = ~respondentIndex, by = ~age_binned, estimate = "mm_diff")

mm_mexico_age_plot = mm_mexico_age[mm_mexico_age$feature %in% c("judges", "anticor", "press", "health", "elect", "race_prof", "party_prof_bin", "gender_prof", "profession_prof"),]

plot(mm_mexico_age_plot, vline = 0, xlab = "Difference in Age") + ggplot2::facet_wrap(~BY, ncol = 4L)

#marginal means interaction (moderating variable: gender)
cj_mexico_gender = cj_anova(mexico, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + income_binned + ideo_binned + living_bin + party_bin, by = ~gender)
cj_mexico_gender
#not significant (p=0.5887)

mm_mexico_gender = cj(mexico, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + income_binned + ideo_binned + living_bin + party_bin, id = ~respondentIndex, by = ~gender, estimate = "mm_diff")

mm_mexico_gender_plot = mm_mexico_gender[mm_mexico_gender$feature %in% c("judges", "anticor", "press", "health", "elect", "race_prof", "party_prof_bin", "gender_prof", "profession_prof"),]

plot(mm_mexico_gender_plot, vline = 0, xlab = "Difference in Gender") + ggplot2::facet_wrap(~BY)

#marginal means interaction (moderating variable: income)
cj_mexico_income = cj_anova(mexico, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + ideo_binned + living_bin + party_bin, by = ~income_binned)
cj_mexico_income
#not significant (p=0.7782)

mm_mexico_income = cj(mexico, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + ideo_binned + living_bin + party_bin, by = ~income_binned, id = ~respondentIndex, estimate = "mm_diff")

mm_mexico_income_plot = mm_mexico_income[mm_mexico_income$feature %in% c("judges", "anticor", "press", "health", "elect", "race_prof", "party_prof_bin", "gender_prof", "profession_prof"),]

plot(mm_mexico_income_plot, vline = 0, xlab = "Difference in Income") + ggplot2::facet_wrap(~BY, ncol = 2L)

#marginal means interaction (moderating variable: ideology)
cj_mexico_ideo = cj_anova(mexico, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + living_bin + party_bin, by = ~ideo_binned)
cj_mexico_ideo
#significant (p=0.0002)

mm_mexico_ideo = cj(mexico, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + living_bin + party_bin, by = ~ideo_binned, id = ~respondentIndex, estimate = "mm_diff")

mm_mexico_ideo_plot = mm_mexico_ideo[mm_mexico_ideo$feature %in% c("judges", "anticor", "press", "health", "elect", "race_prof", "party_prof_bin", "gender_prof", "profession_prof"),]

plot(mm_mexico_ideo_plot, vline = 0, xlab = "Difference in Ideology") + ggplot2::facet_wrap(~BY, ncol = 2L)

#marginal means interactions (moderating variable: living)
cj_mexico_living = cj_anova(mexico, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~living_bin)
cj_mexico_living
#not significant (p=0.9998)

mm_mexico_living = cj(mexico, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~living_bin, id = ~respondentIndex, estimate = "mm_diff")

mm_mexico_living_plot = mm_mexico_living[mm_mexico_living$feature %in% c("judges", "anticor", "press", "health", "elect", "race_prof", "party_prof_bin", "gender_prof", "profession_prof"),]

plot(mm_mexico_living_plot, vline = 0, xlab = "Difference in Living") + ggplot2::facet_wrap(~BY)

#marginal means interactions (moderating variable: party)
cj_mexico_party = cj_anova(mexico, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~party_bin)
cj_mexico_party
#significant (p=0.0000)

mm_mexico_party = cj(mexico, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + living_bin, by = ~party_bin, id = ~respondentIndex, estimate = "mm_diff")

mm_mexico_party_plot = mm_mexico_party[mm_mexico_party$feature %in% c("judges", "anticor", "press", "health", "elect", "race_prof", "party_prof_bin", "gender_prof", "profession_prof"),]

plot(mm_mexico_party_plot, vline = 0, xlab = "Differences in Respondent Party") + ggplot2::facet_wrap(~BY, 1L)

#marginal means interactions (moderating variable: judges)
cj_mexico_judges = cj_anova(mexico, selected ~ anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~judges)
cj_mexico_judges
#significant (p=0.0000)

mm_mexico_judges = cj(mexico, selected ~ anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~judges, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_mexico_judges, vline = 0, xlab = "Differences in Judges") + ggplot2::facet_wrap(~BY)

#marginal means interactions (moderating variable: anticor)
cj_mexico_anticor = cj_anova(mexico, selected ~ judges + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~anticor)
cj_mexico_anticor
#significant (p=0.0000)

mm_mexico_anticor = cj(mexico, selected ~ judges + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~anticor, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_mexico_anticor, vline = 0, xlab = "Differences in Anticorruption") + ggplot2::facet_wrap(~BY)

#marginal means interactions (moderating variable: press)
cj_mexico_press = cj_anova(mexico, selected ~ judges + anticor + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~press)
cj_mexico_press
#significant (p=0.0000)

mm_mexico_press = cj(mexico, selected ~ judges + anticor + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~press, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_mexico_press, vline = 0, xlab = "Differences in Press") + ggplot2::facet_wrap(~BY)

#marginal means interactions (moderating variable: health)
cj_mexico_health = cj_anova(mexico, selected ~ judges + anticor + press + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~health)
cj_mexico_health
#significant (p=0.0000)

mm_mexico_health = cj(mexico, selected ~ judges + anticor + press + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~health, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_mexico_health, vline = 0, xlab = "Differences in Healthcare") + ggplot2::facet_wrap(~BY)

#marginal means interactions (moderating variable: elect)
cj_mexico_elect = cj_anova(mexico, selected ~ judges + anticor + press + health + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~elect)
cj_mexico_elect
#significant (p=0.0000)

mm_mexico_elect = cj(mexico, selected ~ judges + anticor + press + health + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~elect, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_mexico_elect, vline = 0, xlab = "Differences in Elections") + ggplot2::facet_wrap(~BY)

#marginal means interactions (moderating variable: race_prof)
cj_mexico_profrace = cj_anova(mexico, selected ~ judges + anticor + press + health + elect + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~race_prof)
cj_mexico_profrace
#not significant (p=0.126)

mm_mexico_profrace = cj(mexico, selected ~ judges + anticor + press + health + elect + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~race_prof, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_mexico_profrace, vline = 0, xlab = "Differences in Profile Race") + ggplot2::facet_wrap(~BY, ncol = 2L)

#marginal means interactions (moderating variable: party_prof_bin)
cj_mexico_profparty = cj_anova(mexico, selected ~ judges + anticor + press + health + elect + race_prof + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~party_prof_bin)
cj_mexico_profparty
#significant (p=0.0000)

mm_mexico_profparty = cj(mexico, selected ~ judges + anticor + press + health + elect + race_prof + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~party_prof_bin, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_mexico_profparty, vline = 0, xlab = "Differences in Profile Party") + ggplot2::facet_wrap(~BY, ncol = 3L)

#marginal means interactions (moderating variable: gender_prof)
cj_mexico_profgender = cj_anova(mexico, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~gender_prof)
cj_mexico_profgender
#significant (p=0.0146)

mm_mexico_profgender = cj(mexico, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~gender_prof, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_mexico_profgender, vline = 0, xlab = "Differences in Profile Gender") + ggplot2::facet_wrap(~BY)

#marginal means interactions (moderating variable: profession_prof)
cj_mexico_profprofession = cj_anova(mexico, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~profession_prof)
cj_mexico_profprofession
#not significant (p=0.1427)

mm_mexico_profprofession = cj(mexico, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~profession_prof, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_mexico_profprofession, vline = 0, xlab = "Differences in Profile Profession") + ggplot2::facet_wrap(~BY, ncol = 2L)


##### PERU EDITING #####

#manipulate data to make it easier to work with
#load in peru dataset
peru = read.qualtrics("peru_raw.csv", response = c("P1", "P3", "P5", "P7", "P9"), letter = "F", new.format = F, covariates = c("age", "gender", "living", "edu", "income", "ideo_1", "party", "P2_1", "P4_1", "P6_1", "P8_1", "P10_1"), respondentID = "ResponseId")

#create new conjoint variables according to attribute level
peru$judges[peru$Posicion.politica.1 == "Planea impedir que el presidente obtenga el poder de destituir a los jueces"] = "Positive Judges"
peru$judges[peru$Posicion.politica.1 == "Planea dar al presidente el poder de destituir a los jueces"] = "Negative Judges"
peru$anticor[peru$Posicion.politica.2 == "Planea fortalecer La Comision Alto-nivel de Anti-corrupcion"] = "Positive Corruption"
peru$anticor[peru$Posicion.politica.2 == "Planea debilitar La Comision Alto-nivel de Anti-corrupcion"] = "Negative Corruption"
peru$press[peru$Posicion.politica.3 == "Planea impedir que el presidente obtenga el poder para arrestar a la periodistas"] = "Positive Press"
peru$press[peru$Posicion.politica.3 == "Planea dar al presidente el poder para arrestar a la periodistas"] = "Negative Press"
peru$health[peru$Posicion.politica.4 == "Planea aumentar los fondos para EsSalud"] = "Positive Healthcare"
peru$health[peru$Posicion.politica.4 == "Planea reducir los fondos para EsSalud"] = "Negative Healthcare"
peru$elect[peru$Posicion.politica.5 == "Planea impedir que el presidente obtenga el poder de nombrar copartidarios para supervisar el conteo de votos"] = "Positive Elections"
peru$elect[peru$Posicion.politica.5 == "Planea dar al presidente el poder de nombrar copartidarios para supervisar el conteo de votos"] = "Negative Elections"

#rename other covariates/controls, including covariates from conjoint (spanish to english)

peru = peru %>%
  rename(race_prof = `Etnicidad/Raza`) %>%
  rename(party_prof = Partido) %>%
  rename(profession_prof = Profesion) %>%
  rename(gender_prof = Sexo)
  
#recode control variables
#living
peru$living_bin[peru$living == "Ciudad"] = "City"
peru$living_bin[peru$living %in% c("Barrios fuera del area/los suburbios", "Barrios fuera del area/los suburbios\n", "En un pueblo cerca de una area rural/zona rural", "En una area rural/zona rural", "No se", "Prefiero no responder")] = "Not City"
peru$living_bin = as.factor(peru$living_bin) %>%
  relevel(ref = "Not City")

#income
peru$income_binned[peru$income %in% c("Entre 0 y 350 soles", "No se", "Prefiero no responder", "Inaplicable")] = "Low"
peru$income_binned[peru$income %in% c("Entre 351 y 840 soles", "Entre 841 y 1200 soles")] = "Medium"
peru$income_binned[peru$income %in% c("Entre 1201 y 1850 soles", "Mas de 1850 soles")] = "High"
peru$income_binned = factor(peru$income_binned, levels = c("Low", "Medium", "High")) %>%
  relevel(ref = "Low")

#education
peru$edu_binned[peru$edu %in% c("Ningun", "Prefiero no responder")] = "None"
peru$edu_binned[peru$edu %in% c("Primaria (incompleta o completa)", "Secundaria (incompleta o completa)")] = "Some"
peru$edu_binned[peru$edu == "Superior, tecnica o universitaria (incompleta o completa)"] = "Lots"
peru$edu_binned = factor(peru$edu_binned, levels = c("None", "Some", "Lots")) %>%
  relevel(ref = "None")

#party
peru$party_bin[peru$party %in% c("Fuerza Popular", "Renovacion Popular", "Avanza Pais")] = "Incumbent"
peru$party_bin[peru$party %in% c("Accion Popular", "Alianza Para El Progreso", "Juntos Por El Peru", "No se", "Otro (Cual?)", "Peru Libre", "Prefiero no responder")] = "Opposition"
peru$party_bin = as.factor(peru$party_bin) %>%
  relevel(ref = "Opposition")

#party_prof
peru$party_prof_bin[peru$party_prof %in% c("Fuerza Popular", "Renovacion Popular", "Avanza Pais")] = "Incumbent Candidate"
peru$party_prof_bin[peru$party_prof %in% c("Accion Popular", "Alianza Para El Progreso", "Juntos Por El Peru", "No se", "Otro (Cual?)", "Peru Libre", "Prefiero no responder")] = "Opposition Candidate"
peru$party_prof_bin = as.factor(peru$party_prof_bin) %>%
  relevel(ref = "Opposition Candidate")

#age
peru$age_binned[peru$age %in% c(18, 19, 20, 21, 22, 23, 24, 25)] = "Ages 18-25"
peru$age_binned[peru$age %in% c(26, 27, 28, 29, 30, 31, 32, 33, 34, 35)] = "Ages 26-35"
peru$age_binned[peru$age %in% c(36, 37, 38, 39, 40, 41, 42, 43, 44, 45)] = "Ages 36-45"
peru$age_binned[peru$age %in% c(46, 47, 48, 49, 50, 51, 52, 53, 54, 55)] = "Ages 46-55"
peru$age_binned[peru$age >= 56] = "Ages 56+"
peru$age_binned = factor(peru$age_binned, levels = c("Ages 18-25", "Ages 26-35", "Ages 36-45", "Ages 46-55", "Ages 56+")) %>%
  relevel(ref = "Ages 18-25")

#ideology
peru$ideo_binned[peru$ideo_1 %in% c(0, 1, 2, 3)] = "Liberal"
peru$ideo_binned[peru$ideo_1 %in% c(4, 5, 6)] = "Independent"
peru$ideo_binned[peru$ideo_1 %in% c(7, 8, 9, 10)] = "Conservative"
peru$ideo_binned = factor(peru$ideo_binned, levels = c("Conservative", "Independent", "Liberal")) %>%
  relevel(ref = "Independent")

#make sure all variables are factors
peru$judges = as.factor(peru$judges)
peru$anticor = as.factor(peru$anticor)
peru$press = as.factor(peru$press)
peru$health = as.factor(peru$health)
peru$elect = as.factor(peru$elect)
peru = subset(peru, gender %in% c("Hombre/masculino", "Mujer/femenino"))
peru$gender = as.factor(peru$gender)

##### PERU ANALYSIS (MM) #####
#baseline marginal means
mm_peru = cj(peru, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof, id = ~respondentIndex, estimate = "mm")

plot(mm_peru, vline = 0.5, xlab = "Marginal Means Estimate")

mm_peru_all = cj(peru, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + living_bin + party_bin, id = ~respondentIndex, estimate = "mm")

plot(mm_peru_all, vline = 0.5, xlab = "Marginal Means Estimate")

#marginal means interaction (moderating variable: age)
cj_peru_age = cj_anova(peru, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + gender + income_binned + ideo_binned + living_bin + party_bin, by = ~age_binned)
cj_peru_age
#not significant (p=0.4237)

mm_peru_age = cj(peru, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + gender + income_binned + ideo_binned + living_bin + party_bin, by = ~age_binned, id = ~respondentIndex, estimate = "mm_diff")

mm_peru_age_plot = mm_peru_age[mm_peru_age$feature %in% c("judges", "anticor", "press", "health", "elect", "race_prof", "party_prof_bin", "gender_prof", "profession_prof"),]

plot(mm_peru_age_plot, vline = 0, xlab = "Differences in Age") + ggplot2::facet_wrap(~BY, ncol = 4L)

#marginal means interaction (moderating variable: gender)
cj_peru_gender = cj_anova(peru, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + income_binned + ideo_binned + living_bin + party_bin, by = ~gender)
cj_peru_gender
#not significant (p=0.9991)

mm_peru_gender = cj(peru, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + income_binned + ideo_binned + living_bin + party_bin, by = ~gender, id = ~respondentIndex, estimate = "mm_diff")

mm_peru_gender_plot = mm_peru_gender[mm_peru_gender$feature %in% c("judges", "anticor", "press", "health", "elect", "race_prof", "party_prof_bin", "gender_prof", "profession_prof"),]

plot(mm_peru_gender_plot, vline = 0, xlab = "Differences in Gender") + ggplot2::facet_wrap(~BY)

#marginal means interaction (moderating variable: income)
cj_peru_income = cj_anova(peru, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + ideo_binned + living_bin + party_bin, by = ~income_binned)
cj_peru_income
#not significant (p=0.0977)

mm_peru_income = cj(peru, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + ideo_binned + living_bin + party_bin, by = ~income_binned, id = ~respondentIndex, estimate = "mm_diff")

mm_peru_income_plot = mm_peru_income[mm_peru_income$feature %in% c("judges", "anticor", "press", "health", "elect", "race_prof", "party_prof_bin", "gender_prof", "profession_prof"),]

plot(mm_peru_income_plot, vline = 0, xlab = "Differences in Income") + ggplot2::facet_wrap(~BY, ncol = 2L)

#marginal means interaction (moderating variable: ideology)
cj_peru_ideology = cj_anova(peru, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + living_bin + party_bin, by = ~ideo_binned)
cj_peru_ideology
#significant (p=0.0007)

mm_peru_ideology = cj(peru, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + living_bin + party_bin, by = ~ideo_binned, id = ~respondentIndex, estimate = "mm_diff")

mm_peru_ideology_plot = mm_peru_ideology[mm_peru_ideology$feature %in% c("judges", "anticor", "press", "health", "elect", "race_prof", "party_prof_bin", "gender_prof", "profession_prof"),]

plot(mm_peru_ideology_plot, vline = 0, xlab = "Differences in Ideology") + ggplot2::facet_wrap(~BY, ncol = 2L)

#marginal means interaction (moderating variable: living)
cj_peru_living = cj_anova(peru, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~living_bin)
cj_peru_living
#not significant (p=0.9012)

mm_peru_living = cj(peru, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~living_bin, id = ~respondentIndex, estimate = "mm_diff")

mm_peru_living_plot = mm_peru_living[mm_peru_living$feature %in% c("judges", "anticor", "press", "health", "elect", "race_prof", "party_prof_bin", "gender_prof", "profession_prof"),]

plot(mm_peru_living_plot, vline = 0, xlab = "Differences in Living") + ggplot2::facet_wrap(~BY)

#marginal means interaction (moderating variable: party)
cj_peru_party = cj_anova(peru, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + living_bin, by = ~party_bin)
cj_peru_party
#significant (p=0.0010)

mm_peru_party = cj(peru, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + living_bin, by = ~party_bin, id = ~respondentIndex, estimate = "mm_diff")

mm_peru_party_plot = mm_peru_party[mm_peru_party$feature %in% c("judges", "anticor", "press", "health", "elect", "race_prof", "party_prof_bin", "gender_prof", "profession_prof"),]

plot(mm_peru_party_plot, vline = 0, xlab = "Differences in Party") + ggplot2::facet_wrap(~BY)

#marginal means interaction (moderating variable: judges)
cj_peru_judges = cj_anova(peru, selected ~ anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + living_bin + party_bin, by = ~judges)
cj_peru_judges
#significant (p=0.0000)

mm_peru_judges = cj(peru, selected ~ anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + living_bin + party_bin, by = ~judges, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_peru_judges, vline = 0, xlab = "Differences in Judges") + ggplot2::facet_wrap(~BY)

#marginal means interaction (moderating variable: anticor)
cj_peru_anticor = cj_anova(peru, selected ~ judges + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + living_bin + party_bin, by = ~anticor)
cj_peru_anticor
#significant (p=0.0000)

mm_peru_anticor = cj(peru, selected ~ judges + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + living_bin + party_bin, by = ~anticor, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_peru_anticor, vline = 0, xlab = "Differences in Anticorruption") + ggplot2::facet_wrap(~BY)

#marginal means interaction (moderating variable: press)
cj_peru_press = cj_anova(peru, selected ~ judges + anticor + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + living_bin + party_bin, by = ~press)
cj_peru_press
#significant (p=0.0000)

mm_peru_press = cj(peru, selected ~ judges + anticor + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + living_bin + party_bin, by = ~press, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_peru_press, vline = 0, xlab = "Differences in Press") + ggplot2::facet_wrap(~BY)

#marginal means interaction (moderating variable: health)
cj_peru_health = cj_anova(peru, selected ~ judges + anticor + press + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + living_bin + party_bin, by = ~health)
cj_peru_health
#significant (p=0.0000)

mm_peru_health = cj(peru, selected ~ judges + anticor + press + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + living_bin + party_bin, by = ~health, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_peru_health, vline = 0, xlab = "Differences in Healthcare") + ggplot2::facet_wrap(~BY)

#marginal means interaction (moderating variable: elect)
cj_peru_elect = cj_anova(peru, selected ~ judges + anticor + press + health + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + living_bin + party_bin, by = ~elect)
cj_peru_elect
#significant (p=0.0391)

mm_peru_elect = cj(peru, selected ~ judges + anticor + press + health + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + living_bin + party_bin, by = ~elect, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_peru_elect, vline = 0, xlab = "Differences in Elections") + ggplot2::facet_wrap(~BY)

#marginal means interaction (moderating variable: race_prof)
cj_peru_profrace = cj_anova(peru, selected ~ judges + anticor + press + health + elect + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + living_bin + party_bin, by = ~race_prof)
cj_peru_profrace
#significant (p=0.0076)

mm_peru_profrace = cj(peru, selected ~ judges + anticor + press + health + elect+ party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + living_bin + party_bin, by = ~race_prof, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_peru_profrace, vline = 0, xlab = "Differences in Profile Race") + ggplot2::facet_wrap(~BY, ncol = 2L)

#marginal means interaction (moderating variable: party_prof)
cj_peru_profparty = cj_anova(peru, selected ~ judges + anticor + press + health + elect + race_prof + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + living_bin + party_bin, by = ~party_prof_bin)
cj_peru_profparty
#significant (p=0.0000)

mm_peru_profparty = cj(peru, selected ~ judges + anticor + press + health + elect + race_prof + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + living_bin + party_bin, by = ~party_prof_bin, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_peru_profparty, vline = 0, xlab = "Differences in Profile Party") + ggplot2::facet_wrap(~BY)

#marginal means interaction (moderating variable: gender_prof)
cj_peru_profgender = cj_anova(peru, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + profession_prof + age_binned + gender + income_binned + ideo_binned + living_bin + party_bin, by = ~gender_prof)
cj_peru_profgender
#not significant (p=0.0505)

mm_peru_profgender = cj(peru, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + profession_prof + age_binned + gender + income_binned + ideo_binned + living_bin + party_bin, by = ~gender_prof, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_peru_profgender, vline = 0, xlab = "Differences in Profile Gender") + ggplot2::facet_wrap(~BY)

#marginal means interaction (moderating variable: profession_prof)
cj_peru_profprofession = cj_anova(peru, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + age_binned + gender + income_binned + ideo_binned + living_bin + party_bin, by = ~profession_prof)
cj_peru_profprofession
#significant (p=0.0000)

mm_peru_profprofession = cj(peru, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + age_binned + gender + income_binned + ideo_binned + living_bin + party_bin, by = ~profession_prof, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_peru_profprofession, vline = 0, xlab = "Differences in Profile Profession") + ggplot2::facet_wrap(~BY, ncol = 2L)

##### Mexico and Peru #####

#combine datasets
#rename peru variables so that they match so that I can use bind_rows
peru = peru %>%
  rename(ResponseId = Response.ID) %>%
  rename(ideo = ideo_1) %>%
  rename(Q47 = P2_1) %>%
  rename(Q49 = P4_1) %>%
  rename(Q51 = P6_1) %>%
  rename(Q53 = P8_1) %>%
  rename(Q55 = P10_1)

mp = bind_rows(mexico, peru)

#baseline marginal means

mm_mp_all = cj(mp, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin + living_bin, id = ~respondentIndex)

plot(mm_mp_all, vline = 0, xlab = "Marginal Means Estimate")
#not sure why that NA is showing up at the top; COME BACK AND FIGURE OUT

#marginal means interaction (moderating variable: age)
cj_mp_age = cj_anova(mp, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + gender + income_binned + ideo_binned + party_bin + living_bin, by = ~age_binned)
cj_mp_age
#significant (p=0.0002)

mm_mp_age = cj(mp, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + gender + income_binned + ideo_binned + party_bin + living_bin, by = ~age_binned, id = ~respondentIndex, estimate = "mm_diff")

mm_mp_age_plot = mm_mp_age[mm_mp_age$feature %in% c("judges", "anticor", "press", "health", "elect", "race_prof", "party_prof_bin", "gender_prof", "profession_prof"),]

plot(mm_mp_age_plot, vline = 0, xlab = "Differences in Age") + ggplot2::facet_wrap(~BY, ncol = 4L)

#marginal means interaction (moderating variable: gender)
cj_mp_gender = cj_anova(mp, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + income_binned + ideo_binned + party_bin + living_bin, by = ~gender)
cj_mp_gender
#not significant (p=0.9052)

mm_mp_gender = cj(mp, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + income_binned + ideo_binned + party_bin + living_bin, by = ~gender, id = ~respondentIndex, estimate = "mm_diff")

mm_mp_gender_plot = mm_mp_gender[mm_mp_gender$feature %in% c("judges", "anticor", "press", "health", "elect", "race_prof", "party_prof_bin", "gender_prof", "profession_prof"),]

plot(mm_mp_gender_plot, vline = 0, xlab = "Differences in Respondent Gender") + ggplot2::facet_wrap(~BY)

#marginal means interaction (moderating variable: income)
cj_mp_income = cj_anova(mp, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + ideo_binned + party_bin + living_bin, by = ~income_binned)
cj_mp_income
#not significant (p=0.0704)

mm_mp_income = cj(mp, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + ideo_binned + party_bin + living_bin, by = ~income_binned, id = ~respondentIndex, estimate = "mm_diff")

mm_mp_income_plot = mm_mp_income[mm_mp_income$feature %in% c("judges", "anticor", "press", "health", "elect", "race_prof", "party_prof_bin", "gender_prof", "profession_prof"),]

plot(mm_mp_income_plot, vline = 0, xlab = "Differences in Income") + ggplot2::facet_wrap(~BY, ncol = 2L)

#marginal means interactions (moderating variable: ideology)
cj_mp_ideology = cj_anova(mp, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + party_bin + living_bin, by = ~ideo_binned)
cj_mp_ideology
#significant (p=0.0000)

mm_mp_ideology = cj(mp, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + party_bin + living_bin, by = ~ideo_binned, id = ~respondentIndex, estimate = "mm_diff")

mm_mp_ideology_plot = mm_mp_ideology[mm_mp_ideology$feature %in% c("judges", "anticor", "press", "health", "elect", "race_prof", "party_prof_bin", "gender_prof", "profession_prof"),]

plot(mm_mp_ideology_plot, vline = 0, xlab = "Differences in Respondent Ideology") + ggplot2::facet_wrap(~BY, ncol = 2L)

#marginal means interaction (moderating variable: living)
cj_mp_living = cj_anova(mp, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~living_bin)
cj_mp_living
#not significant (p=0.994)

mm_mp_living = cj(mp, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin, by = ~living_bin, id = ~respondentIndex, estimate = "mm_diff")

mm_mp_living_plot = mm_mp_living[mm_mp_living$feature %in% c("judges", "anticor", "press", "health", "elect", "race_prof", "party_prof_bin", "gender_prof", "profession_prof"),]

plot(mm_mp_living_plot, vline = 0, xlab = "Differences in Living") + ggplot2::facet_wrap(~BY)

#marginal means interaction (moderating variable: judges)
cj_mp_judges = cj_anova(mp, selected ~ anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin + living_bin, by = ~judges)
cj_mp_judges
#significant (p=0.0000)

mm_mp_judges = cj(mp, selected ~ anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin + living_bin, by = ~judges, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_mp_judges, vline = 0, xlab = "Differences in Judges") + ggplot2::facet_wrap(~BY)

#marginal means interaction (moderating variable: anticor)
cj_mp_anticor = cj_anova(mp, selected ~ judges + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin + living_bin, by = ~anticor)
cj_mp_anticor
#significant (p=0.0000)

mm_mp_anticor = cj(mp, selected ~ judges + press + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin + living_bin, by = ~anticor, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_mp_anticor, vline = 0, xlab = "Differences in Corruption") + ggplot2::facet_wrap(~BY)

#marginal means interaction (moderating variable: press)
cj_mp_press = cj_anova(mp, selected ~ judges + anticor + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin + living_bin, by = ~press)
cj_mp_press
#significant (p=0.0000)

mm_mp_press = cj(mp, selected ~ judges + anticor + health + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin + living_bin, by = ~press, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_mp_press, vline = 0, xlab = "Differences in Press") + ggplot2::facet_wrap(~BY)

#marginal means interaction (moderating variable: health)
cj_mp_health = cj_anova(mp, selected ~ judges + anticor + press + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin + living_bin, by = ~health)
cj_mp_health
#significant (p=0.0000)

mm_mp_health = cj(mp, selected ~ judges + anticor + press + elect + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin + living_bin, by = ~health, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_mp_health, vline = 0, xlab = "Differences in Healthcare") + ggplot2::facet_wrap(~BY)

#marginal means interaction (moderating variable: elections)
cj_mp_elect = cj_anova(mp, selected ~ judges + anticor + press + health + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin + living_bin, by = ~elect)
cj_mp_elect
#significant (p=0.0000)

mm_mp_elect = cj(mp, selected ~ judges + anticor + press + health + race_prof + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin + living_bin, by = ~elect, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_mp_elect, vline = 0, xlab = "Differences in Elections") + ggplot2::facet_wrap(~BY)

#marginal means interaction (moderating variable: race_prof)
cj_mp_profrace = cj_anova(mp, selected ~ judges + anticor + press + health + elect + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin + living_bin, by = ~race_prof)
cj_mp_profrace
#significant (p=0.0000)

mm_mp_profrace = cj(mp, selected ~ judges + anticor + press + health + elect + party_prof_bin + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin + living_bin, by = ~race_prof, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_mp_profrace, vline = 0, xlab = "Differences in Profile Race") + ggplot2::facet_wrap(~BY, ncol = 3L)

#marginal means interaction (moderating variable: gender_prof)
cj_mp_profgender = cj_anova(mp, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin + living_bin, by = ~gender_prof)
cj_mp_profgender
#significant (p=0.0023)

mm_mp_profgender = cj(mp, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin + living_bin, by = ~gender_prof, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_mp_profgender, vline = 0, xlab = "Differences in Profile Gender") + ggplot2::facet_wrap(~BY)

#marginal means interaction (moderating variable: party_prof)
cj_mp_profparty = cj_anova(mp, selected ~ judges + anticor + press + health + elect + race_prof + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin + living_bin, by = ~party_prof_bin)
cj_mp_profparty
#significant (p=0.0000)

mm_mp_profparty = cj(mp, selected ~ judges + anticor + press + health + elect + race_prof + gender_prof + profession_prof + age_binned + gender + income_binned + ideo_binned + party_bin + living_bin, by = ~party_prof_bin, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_mp_profparty, vline = 0, xlab = "Differences in Profile Party") + ggplot2::facet_wrap(~BY)

#marginal means interaction (moderating variable: profession_prof)
cj_mp_profprofession = cj_anova(mp, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + age_binned + gender + income_binned + ideo_binned + party_bin + living_bin, by = ~profession_prof)
cj_mp_profprofession
#significant (p=0.0000)

mm_mp_profprofession = cj(mp, selected ~ judges + anticor + press + health + elect + race_prof + party_prof_bin + gender_prof + age_binned + gender + income_binned + ideo_binned + party_bin + living_bin, by = ~profession_prof, id = ~respondentIndex, estimate = "mm_diff")

plot(mm_mp_profprofession, vline = 0, xlab = "Differences in Profile Profession") + ggplot2::facet_wrap(~BY, ncol = 2L)
