###Pooled Analysis (Malaysia, Mexico, Peru)

library(stringr)
library(dplyr)
library(ggplot2)
library(ggtext)
library(cjoint)
library(tidyverse)
library(cregg)
library(tidyverse)

#Load data
malay <- read.csv("Malaysia/malay_cleaned.csv")
mex <- read.csv("Mexico_Peru/Data/mex_cleaned.csv")
peru <- read.csv("Mexico_Peru/Data/peru_cleaned.csv")

rename <- dplyr::rename

#Merge data
#ResponseID
malay <- malay %>%
  rename(ResponseID = Response.ID)
mex <- mex %>%
  rename(ResponseID = ResponseId)
peru <- peru %>%
  rename(ResponseID = Response.ID)

#respparty_bin
malay <- malay %>%
  rename(respparty_bin = respparty,
         respparty = elec_today)
mex <- mex %>%
  mutate(respparty_bin = case_when(
    respparty_bin == "respondent likes incumb." ~ "Supports Incumbent Party",
    respparty_bin == "respondent likes opp." ~ "Supports Opposition Party",
    TRUE ~ NA_character_
  ))
peru <- peru %>%
  mutate(respparty_bin = case_when(
    respparty_bin == "respondent likes incumb." ~ "Supports Incumbent Party",
    respparty_bin == "respondent likes opp." ~ "Supports Opposition Party",
    TRUE ~ NA_character_
  ))

#respideo_bin
respideo_bin <- function(data) {
  mutate(data, respideo_bin = case_when(
    respideof == "conservative" ~ "Conservative",
    respideof == "liberal" ~ "Liberal",
    respideof == "moderate" ~ "Moderate",
    TRUE ~ NA_character_
  ))
}
mex <- respideo_bin(mex)
peru <- respideo_bin(peru)

#candparty_bin
mex <- mex %>%
  mutate(candparty_bin = case_when(
    candparty_bin == "candidate is incumbent" ~ "Incumbent Party",
    candparty_bin == "candidate is opp." ~ "Opposition Party",
    TRUE ~ NA_character_
  ))
peru <- peru %>%
  mutate(candparty_bin = case_when(
    candparty_bin == "candidate is incumbent" ~ "Incumbent Party",
    candparty_bin == "candidate is opp." ~ "Opposition Party",
    TRUE ~ NA_character_
  ))

#respedu_bin
malay <- malay %>%
  rename(respedu_bin = respeduc_bin)
mex <- mex %>%
  mutate(respedu_bin = case_when(
    respedu_bin == "no edu" ~ "No Education",
    respedu_bin == "some edu" ~ "Some Education",
    respedu_bin == "lots edu" ~ "Lots of Education",
    TRUE ~ NA_character_
  ))
peru <- peru %>%
  mutate(respedu_bin = case_when(
    respedu_bin == "no edu" ~ "No Education",
    respedu_bin == "some edu" ~ "Some Education",
    respedu_bin == "lots edu" ~ "Lots of Education",
    TRUE ~ NA_character_
  ))

#respincome_bin
mex <- mex %>%
  mutate(respincome_bin = case_when(
    respincome_bin == "low inc" ~ "Low Income",
    respincome_bin == "medium inc" ~ "Medium Income",
    respincome_bin == "high inc" ~ "High Income",
    TRUE ~ NA_character_
  ))
peru <- peru %>%
  mutate(respincome_bin = case_when(
    respincome_bin == "low inc" ~ "Low Income",
    respincome_bin == "medium inc" ~ "Medium Income",
    respincome_bin == "high inc" ~ "High Income",
    TRUE ~ NA_character_
  ))

#respage_bin
mex <- mex %>%
  rename(respage_bin = respagef)
peru <- peru %>%
  rename(respage_bin = respagef)

#candprof
candprof <- function(data) {
  mutate(data, candprof = case_when(
    candprof == "Abogado/a" ~ "Lawyer",
    candprof == "Maestro/a" ~ "Teacher",
    candprof == "Medico/a" ~ "Doctor",
    TRUE ~ NA_character_
  ))
}
mex <- candprof(mex)
peru <- candprof(peru)

#candparty (should be fine as is)

#candgen
candgen <- function(data) {
  mutate(data, candgen = case_when(
    candgen == "Hombre" ~ "Male Candidate",
    candgen == "Mujer" ~ "Female Candidate",
    TRUE ~ NA_character_
  ))
}
mex <- candgen(mex)
peru <- candgen(peru)

malay <- malay %>%
  mutate(candgen = case_when(
    candgen == "Man" ~ "Male Candidate",
    candgen == "Woman" ~ "Female Candidate",
    TRUE ~ NA_character_
  ))

#candethnicity/candrace (majority ethnicity = malay and mixed); then rank minority ethnicities by size
candethnicity <- function(data) {
  if("candethnicity" %in% colnames(data)) {
    mutate(data, candethnicity_bin = case_when(
      candethnicity == "Malay Candidate" ~ "Majority Ethnicity",
      candethnicity == "Chinese Candidate" ~ "Minority Ethnicity 1",
      candethnicity == "Indian Candidate" ~ "Minority Ethnicity 2",
      TRUE ~ NA_character_
      ))
  } else if("candrace" %in% colnames(data)) {
    mutate(data, candethnicity_bin = case_when(
      candrace == "Mestiza" ~ "Majority Ethnicity",
      candrace == "Blanca" ~ "Minority Ethnicity 1",
      candrace %in% c("Indigena", "Quechua") ~ "Minority Ethnicity 2",
      TRUE ~ NA_character_
    ))
  }
}
malay <- candethnicity(malay)
mex <- candethnicity(mex)
peru <- candethnicity(peru)

#respethnicity (only exists for malaysia)
malay <- malay %>%
  mutate(respliving_bin = case_when(
    respliving == "Urban" ~ "City",
    respliving %in% c("Rural", "Semi-urban") ~ "Non-City",
    TRUE ~ NA_character_
  ))
respliving_bin <- function(data) {
  mutate(data, respliving_bin = case_when(
    respliving_bin == "city" ~ "City",
    respliving_bin == "not city" ~ "Non-City",
    TRUE ~ NA_character_
  ))
}
mex <- respliving_bin(mex)
peru <- respliving_bin(peru)

#respgen
respgen <- function(data) {
  mutate(data, respgen = case_when(
    respgen == "Hombre/masculino" ~ "Male",
    respgen == "Mujer/femenino" ~ "Female",
    TRUE ~ NA_character_
  ))
}
mex <- respgen(mex)
peru <- respgen(peru)

#funding/healthcare -> welfare
malay <- malay %>%
  mutate(welfare = case_when(
    funding == "Less Funding" ~ "Less Welfare",
    funding == "More Funding" ~ "More Welfare",
    TRUE ~ NA_character_
  ))
welfare <- function(data) {
  mutate(data, welfare = case_when(
    health == "Negative Healthcare" ~ "Less Welfare",
    health == "Positive Healthcare" ~ "More Welfare",
    TRUE ~ NA_character_
  ))
}
mex <- welfare(mex)
peru <- welfare(peru)

#anti-corruption
anticor <- function(data) {
  mutate(data, anticor = case_when(
    str_detect(anticor, "Negative") ~ "Pro-Corruption",
    str_detect(anticor, "Positive") ~ "Anti-Corruption",
    TRUE ~ NA_character_
  ))
}
mex <- anticor(mex)
peru <- anticor(peru)

#press
press <- function(data) {
  mutate(data, press = case_when(
    str_detect(press, "Negative") ~ "Restricted Press",
    str_detect(press, "Positive") ~ "Free Press",
    TRUE ~ NA_character_
  ))
}
mex <- press(mex)
peru <- press(peru)

#elect
elect <- function(data) {
  mutate(data, elect = case_when(
    str_detect(elect, "Negative") ~ "Unfair Elections",
    str_detect(elect, "Positive") ~ "Fair Elections",
    TRUE ~ NA_character_
  ))
}
mex <- elect(mex)
peru <- elect(peru)

#judges
judges <- function(data) {
  mutate(data, judges = case_when(
    str_detect(judges, "Negative") ~ "Politicized Judges",
    str_detect(judges, "Positive") ~ "Independent Judges",
    TRUE ~ NA_character_
  ))
}
mex <- judges(mex)
peru <- judges(peru)

#Ethnicity.rowpos
mex <- mex %>%
  rename(Ethnicity.rowpos = Etnicidad.Raza.rowpos)
peru <- peru %>%
  rename(Ethnicity.rowpos = Etnicidad.Raza.rowpos)

#Sex.rowpos
mex <- mex %>%
  rename(Sex.rowpos = Sexo.rowpos)
peru <- peru %>%
  rename(Sex.rowpos = Sexo.rowpos)

#Party.rowpos
mex <- mex %>%
  rename(Party.rowpos = Partido.rowpos)
peru <- peru %>%
  rename(Party.rowpos = Partido.rowpos)

#Profession.rowpos
mex <- mex %>%
  rename(Profession.rowpos = Profesion.rowpos)
peru <- peru %>%
  rename(Profession.rowpos = Profesion.rowpos)

#Position.1.rowpos
mex <- mex %>%
  rename(Position.1.rowpos = Posicion.politica.1.rowpos)
peru <- peru %>%
  rename(Position.1.rowpos = Posicion.politica.1.rowpos)

#Position.2.rowpos
mex <- mex %>%
  rename(Position.2.rowpos = Posicion.politica.2.rowpos)
peru <- peru %>%
  rename(Position.2.rowpos = Posicion.politica.2.rowpos)

#Position.3.rowpos
mex <- mex %>%
  rename(Position.3.rowpos = Posicion.politica.3.rowpos)
peru <- peru %>%
  rename(Position.3.rowpos = Posicion.politica.3.rowpos)

#Position.4.rowpos
mex <- mex %>%
  rename(Position.4.rowpos = Posicion.politica.4.rowpos)
peru <- peru %>%
  rename(Position.4.rowpos = Posicion.politica.4.rowpos)

#Position.5.rowpos
mex <- mex %>%
  rename(Position.5.rowpos = Posicion.politica.5.rowpos)
peru <- peru %>%
  rename(Position.5.rowpos = Posicion.politica.5.rowpos)

#Ethnicity
mex <- mex %>%
  rename(Ethnicity = Etnicidad.Raza)
peru <- peru %>%
  rename(Ethnicity = Etnicidad.Raza)

#Sex
mex <- mex %>%
  rename(Sex = Sexo)
peru <- peru %>%
  rename(Sex = Sexo)

#Party
mex <- mex %>%
  rename(Party = Partido)
peru <- peru %>%
  rename(Party = Partido)

#Profession
mex <- mex %>%
  rename(Profession = Profesion)
peru <- peru %>%
  rename(Profession = Profesion)

#Position.1
mex <- mex %>%
  rename(Position.1 = Posicion.politica.1)
peru <- peru %>%
  rename(Position.1 = Posicion.politica.1)

#Position.2
mex <- mex %>%
  rename(Position.2 = Posicion.politica.2)
peru <- peru %>%
  rename(Position.2 = Posicion.politica.2)

#Position.3
mex <- mex %>%
  rename(Position.3 = Posicion.politica.3)
peru <- peru %>%
  rename(Position.3 = Posicion.politica.3)

#Position.4
mex <- mex %>%
  rename(Position.4 = Posicion.politica.4)
peru <- peru %>%
  rename(Position.4 = Posicion.politica.4)

#Position.5
mex <- mex %>%
  rename(Position.5 = Posicion.politica.5)
peru <- peru %>%
  rename(Position.5 = Posicion.politica.5)


malay <- malay %>%
  rename(respedu = respeduc,
         edu = educ,
         living = urban)


malay_mex <- full_join(malay, mex, by = c("ResponseID", "respage", "respincome", "respedu", "respliving", "respparty",
                                      "respage_bin", "respincome_bin", "respedu_bin", "respgen", "respliving_bin", "respparty_bin",
                                      "judges", "elect", "press", "welfare", "anticor", "candparty", "candparty_bin", "candprof", "candgen", "candethnicity_bin",
                                      "gender", "age", "income", "edu", "living", "task", "profile", "selected",
                                      "Ethnicity", "Sex", "Party", "Profession",
                                      "Ethnicity.rowpos", "Sex.rowpos", "Party.rowpos", "Profession.rowpos",
                                      "Position.1.rowpos", "Position.2.rowpos", "Position.3.rowpos", "Position.4.rowpos", "Position.5.rowpos",
                                      "Position.1", "Position.2", "Position.3", "Position.4", "Position.5"),
                   suffix = c(".malay", ".mex"))

malay_mex <- malay_mex %>%
  select(-respondent.malay, -respondentIndex.malay, -respondent.mex, -respondentIndex.mex)


pooled <- full_join(malay_mex, peru, by = c("ResponseID", "respage", "respincome", "respedu", "respliving", "respparty", "respideo",
                                         "respage_bin", "respincome_bin", "respedu_bin", "respgen", "respliving_bin", "respparty_bin", "respideo_bin",
                                         "judges", "elect", "press", "welfare", "anticor", "health",
                                         "candparty", "candparty_bin", "candprof", "candgen", "candethnicity_bin", "candrace",
                                         "gender", "age", "income", "edu", "living", "task", "profile", "selected", "ideo_1", "party", 
                                         "Ethnicity", "Sex", "Party", "Profession",
                                         "Ethnicity.rowpos", "Sex.rowpos", "Party.rowpos", "Profession.rowpos",
                                         "Position.1.rowpos", "Position.2.rowpos", "Position.3.rowpos", "Position.4.rowpos", "Position.5.rowpos",
                                         "Position.1", "Position.2", "Position.3", "Position.4", "Position.5"),
                     suffix = c(".malaymex", ".peru"))

pooled <- pooled %>%
  select(-respgenf.malaymex, -respgenf.peru, -respideof.malaymex,
         -respideof.peru, -respondent, -respondentIndex, -ethnic_id, -party, -ideo_1)

write.csv(pooled, "Pooled Analysis/pooled.csv")

#Factor pooled variables
cols_factor <- c("respage_bin", "respincome_bin", "respedu_bin", "respgen", "respliving_bin", "respparty_bin",
                 "judges", "elect", "press", "welfare", "anticor", "health", "funding",
                 "candparty_bin", "candprof", "candgen", "candethnicity_bin")
pooled[cols_factor] <- lapply(pooled[cols_factor], as.factor)

pooled$respage_bin <- relevel(pooled$respage_bin, ref = "18-25")
pooled$respincome_bin <- relevel(pooled$respincome_bin, ref = "Low Income")
pooled$respedu_bin <- relevel(pooled$respedu_bin, ref = "No Education")
pooled$respliving_bin <- relevel(pooled$respliving_bin, ref = "Non-City")
pooled$respgen <- relevel(pooled$respgen, ref = "Female")
pooled$respparty_bin <- relevel(pooled$respparty_bin, ref = "Supports Opposition Party")
pooled$candethnicity_bin <- relevel(pooled$candethnicity_bin, ref = "Majority Ethnicity")
pooled$candgen <- relevel(pooled$candgen, ref = "Female Candidate")
pooled$candprof <- relevel(pooled$candprof, ref = "Doctor")
pooled$candparty_bin <- relevel(pooled$candparty_bin, ref = "Opposition Party")
pooled$judges <- relevel(pooled$judges, ref = "Politicized Judges")
pooled$elect <- relevel(pooled$elect, ref = "Unfair Elections")
pooled$press <- relevel(pooled$press, ref = "Restricted Press")
pooled$welfare <- relevel(pooled$welfare, ref = "Less Welfare")
pooled$anticor <- relevel(pooled$anticor, ref = "Pro-Corruption")
pooled$health <- relevel(pooled$health, ref = "Negative Healthcare")
pooled$funding <- relevel(pooled$funding, ref = "Less Funding")

#Factor mexico and peru
cols_factor <- c("respage_bin", "respincome_bin", "respedu_bin", "respgen", "respliving_bin", "respparty_bin",
                 "judges", "elect", "press", "health", "anticor",
                 "candparty_bin", "candprof", "candgen", "candrace")
mex[cols_factor] <- lapply(mex[cols_factor], as.factor)
peru[cols_factor] <- lapply(peru[cols_factor], as.factor)

mex$respage_bin <- relevel(mex$respage_bin, ref = "18-25")
mex$respincome_bin <- relevel(mex$respincome_bin, ref = "Low Income")
mex$respedu_bin <- relevel(mex$respedu_bin, ref = "No Education")
mex$respliving_bin <- relevel(mex$respliving_bin, ref = "Non-City")
mex$respgen <- relevel(mex$respgen, ref = "Female")
mex$respparty_bin <- relevel(mex$respparty_bin, ref = "Supports Opposition Party")
mex$candrace <- relevel(mex$candrace, ref = "Blanca")
mex$candgen <- relevel(mex$candgen, ref = "Female Candidate")
mex$candprof <- relevel(mex$candprof, ref = "Doctor")
mex$candparty_bin <- relevel(mex$candparty_bin, ref = "Opposition Party")
mex$judges <- relevel(mex$judges, ref = "Politicized Judges")
mex$elect <- relevel(mex$elect, ref = "Unfair Elections")
mex$press <- relevel(mex$press, ref = "Restricted Press")
mex$anticor <- relevel(mex$anticor, ref = "Pro-Corruption")
mex$health <- relevel(mex$health, ref = "Negative Healthcare")

peru$respage_bin <- relevel(peru$respage_bin, ref = "18-25")
peru$respincome_bin <- relevel(peru$respincome_bin, ref = "Low Income")
peru$respedu_bin <- relevel(peru$respedu_bin, ref = "No Education")
peru$respliving_bin <- relevel(peru$respliving_bin, ref = "Non-City")
peru$respgen <- relevel(peru$respgen, ref = "Female")
peru$respparty_bin <- relevel(peru$respparty_bin, ref = "Supports Opposition Party")
peru$candrace <- relevel(peru$candrace, ref = "Blanca")
peru$candgen <- relevel(peru$candgen, ref = "Female Candidate")
peru$candprof <- relevel(peru$candprof, ref = "Doctor")
peru$candparty_bin <- relevel(peru$candparty_bin, ref = "Opposition Party")
peru$judges <- relevel(peru$judges, ref = "Politicized Judges")
peru$elect <- relevel(peru$elect, ref = "Unfair Elections")
peru$press <- relevel(peru$press, ref = "Restricted Press")
peru$anticor <- relevel(peru$anticor, ref = "Pro-Corruption")
peru$health <- relevel(peru$health, ref = "Negative Healthcare")

#Factor malaysia
cols_factor <- c("respage_bin", "respincome_bin", "respedu_bin", "respgen", "respliving_bin", "respparty_bin",
                 "judges", "elect", "press", "funding", "anticor",
                 "candparty_bin", "candprof", "candgen", "candethnicity")
malay[cols_factor] <- lapply(malay[cols_factor], as.factor)

malay$respage_bin <- relevel(malay$respage_bin, ref = "18-25")
malay$respincome_bin <- relevel(malay$respincome_bin, ref = "Low Income")
malay$respedu_bin <- relevel(malay$respedu_bin, ref = "No Education")
malay$respliving_bin <- relevel(malay$respliving_bin, ref = "Non-City")
malay$respgen <- relevel(malay$respgen, ref = "Female")
malay$respparty_bin <- relevel(malay$respparty_bin, ref = "Supports Opposition Party")
malay$candethnicity <- relevel(malay$candethnicity, ref = "Chinese Candidate")
malay$candgen <- relevel(malay$candgen, ref = "Female Candidate")
malay$candprof <- relevel(malay$candprof, ref = "Doctor")
malay$candparty_bin <- relevel(malay$candparty_bin, ref = "Opposition Party")
malay$judges <- relevel(malay$judges, ref = "Politicized Judges")
malay$elect <- relevel(malay$elect, ref = "Unfair Elections")
malay$press <- relevel(malay$press, ref = "Restricted Press")
malay$anticor <- relevel(malay$anticor, ref = "Pro-Corruption")
malay$funding <- relevel(malay$funding, ref = "Less Funding")

#Pooled basic AMCE
amce_pooled <- cj(pooled, selected ~ judges + elect + press + welfare + anticor + candprof + candparty_bin + candgen + candethnicity_bin +
                    respage_bin + respgen + respliving_bin + respedu_bin + respincome_bin, estimate = "amce", id = ~ResponseID)
amce_pooled <-  amce_pooled[amce_pooled$feature %in% c("judges", "elect", "press", "welfare", "anticor", "candprof", "candparty_bin", "candgen", "candethnicity_bin"),]

amce_pooled <- add_row(amce_pooled,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "judges",
                       level = "(Judges)",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

amce_pooled <- add_row(amce_pooled,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "elect",
                       level = "(Elections)",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

amce_pooled <- add_row(amce_pooled,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "press",
                       level = "(Press)",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

amce_pooled <- add_row(amce_pooled,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "welfare",
                       level = "(Welfare)",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

amce_pooled <- add_row(amce_pooled,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "anticor",
                       level = "(Anti-Corruption)",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

amce_pooled <- add_row(amce_pooled,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candprof",
                       level = "(Candidate Profession)",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

amce_pooled <- add_row(amce_pooled,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candparty_bin",
                       level = "(Candidate Party)",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

amce_pooled <- add_row(amce_pooled,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candgen",
                       level = "(Candidate Gender)",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

amce_pooled <- add_row(amce_pooled,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candethnicity_bin",
                       level = "(Candidate Ethnicity)",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

amce_pooled$feature <- factor(amce_pooled$feature,
                              levels = c("candprof", "candparty_bin", "candgen", "candethnicity_bin", "elect", "judges", "press", "welfare", "anticor"))
amce_pooled$level <- factor(amce_pooled$level,
                            levels = c("Anti-Corruption", "Pro-Corruption", "(Anti-Corruption)",
                                       "More Welfare", "Less Welfare", "(Welfare)",
                                       "Free Press", "Restricted Press", "(Press)",
                                       "Independent Judges", "Politicized Judges", "(Judges)",
                                       "Fair Elections", "Unfair Elections", "(Elections)",
                                       "Minority Ethnicity 2", "Minority Ethnicity 1", "Majority Ethnicity", "(Candidate Ethnicity)",
                                       "Female Candidate", "Male Candidate", "(Candidate Gender)",
                                       "Opposition Party", "Incumbent Party", "(Candidate Party)",
                                       "Teacher", "Lawyer", "Doctor", "(Candidate Profession)"))


amce_pooled_plot <-
  ggplot(amce_pooled, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = feature)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        legend.position = "none",
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Conjoint Levels",
       x = "AMCE -- Malaysia",
       y = "") +
  scale_color_manual(values = c("#101010", "#202020", "#303030", "#404040", "#505050", "#606060", "#707070", "#808080", "#a0a0a0")) +
  scale_y_discrete(labels = c("Anti-Corruption", "Pro-Corruption", "<b>(Anti-Corruption)</b>",
                              "More Welfare", "Less Welfare", "<b>(Welfare)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>",
                              "Minority Ethnicity 2", "Minority Ethnicity 1", "Majority Ethnicity", "<b>(Candidate Ethnicity)</b>",
                              "Female", "Male", "<b>(Candidate Gender)</b>",
                              "Opposition", "Incumbent", "<b>(Candidate Party)</b>",
                              "Teacher", "Lawyer", "Doctor", "<b>(Candidate Profession)</b>"))

jpeg("Pooled Analysis/AMCE -- pooled.jpeg", width = 7, height = 7, units = "in", res = 600)
amce_pooled_plot
dev.off()

#####ACIE: corruption (judges, press, elect, welfare)#####
##Pooled
cj_anova(pooled, selected ~ judges + elect + press + welfare + candprof + candparty_bin + candgen + candethnicity_bin +
           respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin, by = ~anticor)
#significant (p<0.0000)

acie_anticor <- cj(pooled, selected ~ judges + elect + press + welfare + candprof + candparty_bin + candgen + candethnicity_bin +
                     respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin,
                   estimate = "amce", by = ~anticor, id = ~ResponseID)
acie_anticor <- acie_anticor[acie_anticor$feature %in% c("judges", "elect", "press", "welfare"),]

acie_anticor <- add_row(acie_anticor,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "judges",
                       level = "(Judges)",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA,
                       anticor = "Pro-Corruption")

acie_anticor <- add_row(acie_anticor,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "elect",
                       level = "(Elections)",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA,
                       anticor = "Pro-Corruption")

acie_anticor <- add_row(acie_anticor,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "press",
                       level = "(Press)",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA,
                       anticor = "Pro-Corruption")

acie_anticor <- add_row(acie_anticor,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "welfare",
                       level = "(Welfare)",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA,
                       anticor = "Pro-Corruption")

acie_anticor$feature <- factor(acie_anticor$feature,
                              levels = c("elect", "judges", "press", "welfare"))
acie_anticor$level <- factor(acie_anticor$level,
                            levels = c("More Welfare", "Less Welfare", "(Welfare)",
                                       "Free Press", "Restricted Press", "(Press)",
                                       "Independent Judges", "Politicized Judges", "(Judges)",
                                       "Fair Elections", "Unfair Elections", "(Elections)"))

acie_anticor <- acie_anticor %>%
  mutate(estimate = case_when(
    BY == "Pro-Corruption" & estimate == 0 ~ NA,
    TRUE ~ estimate
  ))

acie_anticor_plot <-
  ggplot(acie_anticor, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = anticor)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 0.7), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Anti-Corruption",
       x = "Corruption ACIE -- Pooled",
       y = "") +
  scale_color_manual(values = c("black", "gray")) +
  scale_y_discrete(labels = c("More Welfare", "Less Welfare", "<b>(Welfare)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>"))

jpeg("Pooled Analysis/Corruption ACIE -- pooled.jpeg", width = 7, height = 7, units = "in", res = 600)
acie_anticor_plot
dev.off()

##Mexico
cj_anova(mex, selected ~ judges + elect + press + health + candprof + candparty_bin + candgen + candethnicity_bin +
           respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin, by = ~anticor)
#significant (p<0.0000)

acie_anticor_mex <- cj(mex, selected ~ judges + elect + press + health + candprof + candparty_bin + candgen + candrace +
                     respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin,
                   estimate = "amce", by = ~anticor, id = ~ResponseID)
acie_anticor_mex <- acie_anticor_mex[acie_anticor_mex$feature %in% c("judges", "elect", "press", "health"),]

acie_anticor_mex <- add_row(acie_anticor_mex,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "judges",
                        level = "(Judges)",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Pro-Corruption")

acie_anticor_mex <- add_row(acie_anticor_mex,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "elect",
                        level = "(Elections)",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Pro-Corruption")

acie_anticor_mex <- add_row(acie_anticor_mex,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "press",
                        level = "(Press)",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Pro-Corruption")

acie_anticor_mex <- add_row(acie_anticor_mex,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "health",
                        level = "(Healthcare)",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Pro-Corruption")

acie_anticor_mex$feature <- factor(acie_anticor_mex$feature,
                               levels = c("elect", "judges", "press", "health"))
acie_anticor_mex$level <- factor(acie_anticor_mex$level,
                             levels = c("Positive Healthcare", "Negative Healthcare", "(Healthcare)",
                                        "Free Press", "Restricted Press", "(Press)",
                                        "Independent Judges", "Politicized Judges", "(Judges)",
                                        "Fair Elections", "Unfair Elections", "(Elections)"))

acie_anticor_mex <- acie_anticor_mex %>%
  mutate(estimate = case_when(
    BY == "Pro-Corruption" & estimate == 0 ~ NA,
    TRUE ~ estimate
  ))

acie_anticor_mex_plot <-
  ggplot(acie_anticor_mex, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = anticor)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 0.7), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Anti-Corruption",
       x = "Corruption ACIE -- Mexico",
       y = "") +
  scale_color_manual(values = c("black", "gray")) +
  scale_y_discrete(labels = c("More Healthcare", "Less Healthcare", "<b>(Healthcare)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>"))

jpeg("Pooled Analysis/Corruption ACIE -- mexico.jpeg", width = 7, height = 7, units = "in", res = 600)
acie_anticor_mex_plot
dev.off()

##Peru
cj_anova(peru, selected ~ judges + elect + press + health + candprof + candparty_bin + candgen + candethnicity_bin +
           respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin, by = ~anticor)
#significant (p<0.0000)

acie_anticor_peru <- cj(peru, selected ~ judges + elect + press + health + candprof + candparty_bin + candgen + candrace +
                         respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin,
                       estimate = "amce", by = ~anticor, id = ~ResponseID)
acie_anticor_peru <- acie_anticor_peru[acie_anticor_peru$feature %in% c("judges", "elect", "press", "health"),]

acie_anticor_peru <- add_row(acie_anticor_peru,
                            outcome = "selected",
                            statistic = "amce",
                            feature = "judges",
                            level = "(Judges)",
                            estimate = NA,
                            std.error = NA,
                            z = NA,
                            p = NA,
                            lower = NA,
                            upper = NA,
                            anticor = "Pro-Corruption")

acie_anticor_peru <- add_row(acie_anticor_peru,
                            outcome = "selected",
                            statistic = "amce",
                            feature = "elect",
                            level = "(Elections)",
                            estimate = NA,
                            std.error = NA,
                            z = NA,
                            p = NA,
                            lower = NA,
                            upper = NA,
                            anticor = "Pro-Corruption")

acie_anticor_peru <- add_row(acie_anticor_peru,
                            outcome = "selected",
                            statistic = "amce",
                            feature = "press",
                            level = "(Press)",
                            estimate = NA,
                            std.error = NA,
                            z = NA,
                            p = NA,
                            lower = NA,
                            upper = NA,
                            anticor = "Pro-Corruption")

acie_anticor_peru <- add_row(acie_anticor_peru,
                            outcome = "selected",
                            statistic = "amce",
                            feature = "health",
                            level = "(Healthcare)",
                            estimate = NA,
                            std.error = NA,
                            z = NA,
                            p = NA,
                            lower = NA,
                            upper = NA,
                            anticor = "Pro-Corruption")

acie_anticor_peru$feature <- factor(acie_anticor_peru$feature,
                                   levels = c("elect", "judges", "press", "health"))
acie_anticor_peru$level <- factor(acie_anticor_peru$level,
                                 levels = c("Positive Healthcare", "Negative Healthcare", "(Healthcare)",
                                            "Free Press", "Restricted Press", "(Press)",
                                            "Independent Judges", "Politicized Judges", "(Judges)",
                                            "Fair Elections", "Unfair Elections", "(Elections)"))

acie_anticor_peru <- acie_anticor_peru %>%
  mutate(estimate = case_when(
    BY == "Pro-Corruption" & estimate == 0 ~ NA,
    TRUE ~ estimate
  ))

acie_anticor_peru_plot <-
  ggplot(acie_anticor_peru, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = anticor)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 0.7), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Anti-Corruption",
       x = "Corruption ACIE -- Peru",
       y = "") +
  scale_color_manual(values = c("black", "gray")) +
  scale_y_discrete(labels = c("More Healthcare", "Less Healthcare", "<b>(Healthcare)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>"))

jpeg("Pooled Analysis/Corruption ACIE -- peru.jpeg", width = 7, height = 7, units = "in", res = 600)
acie_anticor_peru_plot
dev.off()

##Malaysia
cj_anova(malay, selected ~ judges + elect + press + funding + candprof + candparty_bin + candethnicity +
           respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin, by = ~anticor)
#significant (p<0.0000)

acie_anticor_malay <- cj(malay, selected ~ judges + elect + press + funding + candprof + candparty_bin + candgen + candethnicity +
                          respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin,
                        estimate = "amce", by = ~anticor, id = ~ResponseID)
acie_anticor_malay <- acie_anticor_malay[acie_anticor_malay$feature %in% c("judges", "elect", "press", "funding"),]

acie_anticor_malay <- add_row(acie_anticor_malay,
                             outcome = "selected",
                             statistic = "amce",
                             feature = "judges",
                             level = "(Judges)",
                             estimate = NA,
                             std.error = NA,
                             z = NA,
                             p = NA,
                             lower = NA,
                             upper = NA,
                             anticor = "Pro-Corruption")

acie_anticor_malay <- add_row(acie_anticor_malay,
                             outcome = "selected",
                             statistic = "amce",
                             feature = "elect",
                             level = "(Elections)",
                             estimate = NA,
                             std.error = NA,
                             z = NA,
                             p = NA,
                             lower = NA,
                             upper = NA,
                             anticor = "Pro-Corruption")

acie_anticor_malay <- add_row(acie_anticor_malay,
                             outcome = "selected",
                             statistic = "amce",
                             feature = "press",
                             level = "(Press)",
                             estimate = NA,
                             std.error = NA,
                             z = NA,
                             p = NA,
                             lower = NA,
                             upper = NA,
                             anticor = "Pro-Corruption")

acie_anticor_malay <- add_row(acie_anticor_malay,
                             outcome = "selected",
                             statistic = "amce",
                             feature = "funding",
                             level = "(Funding)",
                             estimate = NA,
                             std.error = NA,
                             z = NA,
                             p = NA,
                             lower = NA,
                             upper = NA,
                             anticor = "Pro-Corruption")

acie_anticor_malay$feature <- factor(acie_anticor_malay$feature,
                                    levels = c("elect", "judges", "press", "health"))
acie_anticor_malay$level <- factor(acie_anticor_malay$level,
                                  levels = c("More Funding", "Less Funding", "(Funding)",
                                             "Free Press", "Restricted Press", "(Press)",
                                             "Independent Judges", "Politicized Judges", "(Judges)",
                                             "Fair Elections", "Unfair Elections", "(Elections)"))

acie_anticor_malay <- acie_anticor_malay %>%
  mutate(estimate = case_when(
    BY == "Pro-Corruption" & estimate == 0 ~ NA,
    TRUE ~ estimate
  ))

acie_anticor_malay_plot <-
  ggplot(acie_anticor_malay, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = anticor)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 0.7), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Anti-Corruption",
       x = "Corruption ACIE -- Malaysia",
       y = "") +
  scale_color_manual(values = c("black", "gray")) +
  scale_y_discrete(labels = c("More Funding", "Less Funding", "<b>(Funding)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>"))

jpeg("Pooled Analysis/Corruption ACIE -- malaysia.jpeg", width = 7, height = 7, units = "in", res = 600)
acie_anticor_malay_plot
dev.off()

#####POOLED Incumbent vs. Opposition ACIE: corruption (judges, elect, press, welfare)#####
pooled_incumb <- subset(pooled, respparty_bin == "Supports Incumbent Party")
pooled_opp <- subset(pooled, respparty_bin == "Supports Opposition Party")

##Pooled Incumbent
cj_anova(pooled_incumb, selected ~ judges + elect + press + welfare + candprof + candparty_bin + candgen + candethnicity_bin +
           respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin, by = ~anticor)
#significant (p<0.0000)

anticor_pooled_incumb <- cj(pooled_incumb, selected ~ judges + elect + press + welfare + candprof + candparty_bin + candgen + candethnicity_bin +
                          respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin,
                        estimate = "amce", by = ~anticor, id = ~ResponseID)
anticor_pooled_incumb <- anticor_pooled_incumb[anticor_pooled_incumb$feature %in% c("judges", "elect", "press", "welfare"),]

##Pooled Opposition
cj_anova(pooled_opp, selected ~ judges + elect + press + welfare + candprof + candparty_bin + candgen + candethnicity_bin +
           respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin, by = ~anticor)
#significant (p<0.0000)

anticor_pooled_opp <- cj(pooled_opp, selected ~ judges + elect + press + welfare + candprof + candparty_bin + candgen + candethnicity_bin +
                              respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin,
                            estimate = "amce", by = ~anticor, id = ~ResponseID)
anticor_pooled_opp <- anticor_pooled_opp[anticor_pooled_opp$feature %in% c("judges", "elect", "press", "welfare"),]

##Average:
anticor_pooled <- cj(pooled, selected ~ judges + elect + press + welfare + candprof + candparty_bin + candgen + candethnicity_bin +
                              respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin,
                            estimate = "amce", by = ~anticor, id = ~ResponseID)
anticor_pooled <- anticor_pooled[anticor_pooled$feature %in% c("judges", "elect", "press", "welfare"),]

##Plot
anticor_coef <- anticor_pooled[anticor_pooled$level %in% c("Independent Judges", "Fair Elections", "Free Press", "More Welfare"),]
anticor_coef <- add_column(anticor_coef,
                           coefficient = "average")
anticor_pooled_incumb <- add_column(anticor_pooled_incumb,
                                    coefficient = "incumbent")
anticor_coef <- full_join(anticor_coef,
                      anticor_pooled_incumb[anticor_pooled_incumb$level %in% c("Independent Judges", "Fair Elections", "Free Press", "More Welfare"),],
                      by = c("BY", "outcome", "statistic", "feature", "level", "estimate", "std.error", "z", "p", "lower", "upper", "anticor", "coefficient"))

anticor_pooled_opp <- add_column(anticor_pooled_opp,
                                 coefficient = "opposition")
anticor_coef <- full_join(anticor_coef,
                          anticor_pooled_opp[anticor_pooled_opp$level %in% c("Independent Judges", "Fair Elections", "Free Press", "More Welfare"),],
                          by = c("BY", "outcome", "statistic", "feature", "level", "estimate", "std.error", "z", "p", "lower", "upper", "anticor", "coefficient"))

anticor_coef <- add_row(anticor_coef,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "judges",
                        level = "Politicized Judges",
                        estimate = 0,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Anti-Corruption",
                        coefficient = "average")

anticor_coef <- add_row(anticor_coef,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "elect",
                        level = "Unfair Elections",
                        estimate = 0,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Anti-Corruption",
                        coefficient = "average")

anticor_coef <- add_row(anticor_coef,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "press",
                        level = "Restricted Press",
                        estimate = 0,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Anti-Corruption",
                        coefficient = "average")

anticor_coef <- add_row(anticor_coef,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "welfare",
                        level = "Less Welfare",
                        estimate = 0,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Anti-Corruption",
                        coefficient = "average")

anticor_coef <- add_row(anticor_coef,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "elect",
                        level = "Unfair Elections",
                        estimate = 0,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Anti-Corruption",
                        coefficient = "average")

anticor_coef <- add_row(anticor_coef,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "judges",
                        level = "(Judges)",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Anti-Corruption",
                        coefficient = "average")

anticor_coef <- add_row(anticor_coef,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "elect",
                        level = "(Elections)",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Anti-Corruption",
                        coefficient = "average")

anticor_coef <- add_row(anticor_coef,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "press",
                        level = "(Press)",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Anti-Corruption",
                        coefficient = "average")

anticor_coef <- add_row(anticor_coef,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "welfare",
                        level = "(Welfare)",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Anti-Corruption",
                        coefficient = "average")

anticor_coef$feature <- factor(anticor_coef$feature,
                               levels = c("elect", "judges", "press", "welfare"))
anticor_coef$level <- factor(anticor_coef$level,
                             levels = c("More Welfare", "Less Welfare", "(Welfare)",
                                        "Free Press", "Restricted Press", "(Press)",
                                        "Independent Judges", "Politicized Judges", "(Judges)",
                                        "Fair Elections", "Unfair Elections", "(Elections)"))

anticor_coef$coefficient <- factor(anticor_coef$coefficient,
                                   levels = c("opposition", "incumbent", "average"))
#All coefficients
anticor_coef_plot <- 
  ggplot(anticor_coef, aes(y = level, x = estimate, xmin = lower, xmax = upper,
                         shape = coefficient, color = anticor)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 1.5), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Anti-Corruption",
       shape = "Coefficient",
       x = "Incumbent vs. Opposition Supporters ACIE -- Pooled",
       y = "") +
  scale_shape_manual(values = c(17, 15, 16),
                     labels = c("Opposition", "Incumbent", "Average"),
                     guide = guide_legend(reverse = TRUE)) +
  scale_color_manual(values = c("black", "#A0A0A0")) +
  scale_x_continuous(labels = scales::number_format(accuracy = 0.01),
                     n.breaks = 3) +
  scale_y_discrete(labels = c("More Welfare", "Less Welfare", "<b>(Welfare)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>"))

jpeg("Pooled Analysis/Incumpent vs. Opposition Supporters ACIE -- pooled.jpeg", width = 7, height = 7, units = "in", res = 600)
anticor_coef_plot
dev.off()

#Anti-Corruption
anticor_coef_anti <- anticor_coef[anticor_coef$anticor == "Anti-Corruption",]

anticor_coef_anti_plot <- 
  ggplot(anticor_coef_anti, aes(y = level, x = estimate, xmin = lower, xmax = upper, shape = coefficient)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 1), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(shape = "AMCE Coefficient",
       x = "Incumbent vs. Opposition Supporters ACIE -- Anti-Corruption Pooled",
       y = "") +
  scale_shape_manual(values = c(17, 15, 16),
                     labels = c("Opposition", "Incumbent", "Average"),
                     guide = guide_legend(reverse = TRUE)) +
  scale_x_continuous(labels = scales::number_format(accuracy = 0.01),
                     n.breaks = 3) +
  scale_y_discrete(labels = c("More Welfare", "Less Welfare", "<b>(Welfare)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>"))

jpeg("Pooled Analysis/Incumbent vs. Opposition Supporters ACIE -- pooled (Anti-Corruption).jpeg", width = 7, height = 7, units = "in", res = 600)
anticor_coef_anti_plot
dev.off()

###FINAL PLOT
anticor_coef_anti_plot <- 
  ggplot(anticor_coef_anti, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = coefficient)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 1), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "AMCE Coefficient",
       x = "Incumbent vs. Opposition Supporters ACIE -- Pooled (Anti-Corruption)",
       y = "") +
  scale_color_manual(values = c("gray", "#909090", "black"),
                     labels = c("Opposition", "Incumbent", "Average"),
                     guide = guide_legend(reverse = TRUE)) +
  scale_x_continuous(labels = scales::number_format(accuracy = 0.01),
                     n.breaks = 3) +
  scale_y_discrete(labels = c("More Welfare", "Less Welfare", "<b>(Welfare)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>"))

jpeg("Pooled Analysis/Incumbent vs. Opposition Supporters ACIE -- Pooled (Anti-Corruption).jpeg", width = 7, height = 7, units = "in", res = 600)
anticor_coef_anti_plot
dev.off()

#Pro-Corruption
anticor_coef_pro <- anticor_coef[anticor_coef$anticor == "Pro-Corruption",]

anticor_coef_pro <- add_row(anticor_coef_pro,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "judges",
                        level = "Politicized Judges",
                        estimate = 0,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Pro-Corruption",
                        coefficient = "average")

anticor_coef_pro <- add_row(anticor_coef_pro,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "elect",
                        level = "Unfair Elections",
                        estimate = 0,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Pro-Corruption",
                        coefficient = "average")

anticor_coef_pro <- add_row(anticor_coef_pro,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "press",
                        level = "Restricted Press",
                        estimate = 0,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Pro-Corruption",
                        coefficient = "average")

anticor_coef_pro <- add_row(anticor_coef_pro,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "welfare",
                        level = "Less Welfare",
                        estimate = 0,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Pro-Corruption",
                        coefficient = "average")

anticor_coef_pro <- add_row(anticor_coef_pro,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "elect",
                        level = "Unfair Elections",
                        estimate = 0,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Pro-Corruption",
                        coefficient = "average")

anticor_coef_pro <- add_row(anticor_coef_pro,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "judges",
                        level = "(Judges)",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Pro-Corruption",
                        coefficient = "average")

anticor_coef_pro <- add_row(anticor_coef_pro,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "elect",
                        level = "(Elections)",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Pro-Corruption",
                        coefficient = "average")

anticor_coef_pro <- add_row(anticor_coef_pro,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "press",
                        level = "(Press)",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Pro-Corruption",
                        coefficient = "average")

anticor_coef_pro <- add_row(anticor_coef_pro,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "welfare",
                        level = "(Welfare)",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Pro-Corruption",
                        coefficient = "average")

anticor_coef_pro$feature <- factor(anticor_coef_pro$feature,
                               levels = c("elect", "judges", "press", "welfare"))
anticor_coef_pro$level <- factor(anticor_coef_pro$level,
                             levels = c("More Welfare", "Less Welfare", "(Welfare)",
                                        "Free Press", "Restricted Press", "(Press)",
                                        "Independent Judges", "Politicized Judges", "(Judges)",
                                        "Fair Elections", "Unfair Elections", "(Elections)"))
anticor_coef_pro$coefficient <- factor(anticor_coef_pro$coefficient,
                                   levels = c("opposition", "incumbent", "average"))

anticor_coef_pro_plot <- 
  ggplot(anticor_coef_pro, aes(y = level, x = estimate, xmin = lower, xmax = upper, shape = coefficient)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 1), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(shape = "AMCE Coefficient",
       x = "Incumbent vs. Opposition Supporters ACIE -- Pro-Corruption, Pooled",
       y = "") +
  scale_shape_manual(values = c(17, 15, 16),
                     labels = c("Opposition", "Incumbent", "Average"),
                     guide = guide_legend(reverse = TRUE)) +
  scale_x_continuous(labels = scales::number_format(accuracy = 0.01),
                     n.breaks = 3) +
  scale_y_discrete(labels = c("More Welfare", "Less Welfare", "<b>(Welfare)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>"))

jpeg("Pooled Analysis/Incumbent vs. Opposition Supporters ACIE -- pooled (Pro-Corruption).jpeg", width = 7, height = 7, units = "in", res = 600)
anticor_coef_pro_plot
dev.off()

#####MALAYSIA Incumbent vs. Opposition ACIE: corruption (judges, elect, press, funding)#####
malay_incumb <- subset(malay, respparty_bin == "Supports Incumbent Party")
malay_opp <- subset(malay, respparty_bin == "Supports Opposition Party")

##Malaysia Incumbent
cj_anova(malay_incumb, selected ~ judges + elect + press + funding + candprof + candparty_bin + candgen + candethnicity +
           respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin, by = ~anticor)
#significant (p<0.0000)

anticor_malay_incumb <- cj(malay_incumb, selected ~ judges + elect + press + funding + candprof + candparty_bin + candgen + candethnicity +
                              respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin,
                            estimate = "amce", by = ~anticor, id = ~ResponseID)
anticor_malay_incumb <- anticor_malay_incumb[anticor_malay_incumb$feature %in% c("judges", "elect", "press", "funding"),]

##Malaysia Opposition
cj_anova(malay_opp, selected ~ judges + elect + press + funding + candprof + candparty_bin + candgen + candethnicity +
           respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin, by = ~anticor)
#significant (p<0.0000)

anticor_malay_opp <- cj(malay_opp, selected ~ judges + elect + press + funding + candprof + candparty_bin + candgen + candethnicity +
                           respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin,
                         estimate = "amce", by = ~anticor, id = ~ResponseID)
anticor_malay_opp <- anticor_malay_opp[anticor_malay_opp$feature %in% c("judges", "elect", "press", "funding"),]

##Malaysia Average:
anticor_malay <- cj(malay, selected ~ judges + elect + press + funding + candprof + candparty_bin + candgen + candethnicity +
                       respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin,
                     estimate = "amce", by = ~anticor, id = ~ResponseID)
anticor_malay <- anticor_malay[anticor_malay$feature %in% c("judges", "elect", "press", "funding"),]

##Plot
anticor_coef_malay <- anticor_malay[anticor_malay$level %in% c("Independent Judges", "Fair Elections", "Free Press", "More Funding"),]
anticor_coef_malay <- add_column(anticor_coef_malay,
                           coefficient = "average")
anticor_malay_incumb <- add_column(anticor_malay_incumb,
                                    coefficient = "incumbent")
anticor_coef_malay <- full_join(anticor_coef_malay,
                          anticor_malay_incumb[anticor_malay_incumb$level %in% c("Independent Judges", "Fair Elections", "Free Press", "More Funding"),],
                          by = c("BY", "outcome", "statistic", "feature", "level", "estimate", "std.error", "z", "p", "lower", "upper", "anticor", "coefficient"))

anticor_malay_opp <- add_column(anticor_malay_opp,
                                 coefficient = "opposition")
anticor_coef_malay <- full_join(anticor_coef_malay,
                          anticor_malay_opp[anticor_malay_opp$level %in% c("Independent Judges", "Fair Elections", "Free Press", "More Funding"),],
                          by = c("BY", "outcome", "statistic", "feature", "level", "estimate", "std.error", "z", "p", "lower", "upper", "anticor", "coefficient"))

anticor_coef_malay <- add_row(anticor_coef_malay,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "judges",
                        level = "Politicized Judges",
                        estimate = 0,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Anti-Corruption",
                        coefficient = "average")

anticor_coef_malay <- add_row(anticor_coef_malay,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "elect",
                        level = "Unfair Elections",
                        estimate = 0,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Anti-Corruption",
                        coefficient = "average")

anticor_coef_malay <- add_row(anticor_coef_malay,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "press",
                        level = "Restricted Press",
                        estimate = 0,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Anti-Corruption",
                        coefficient = "average")

anticor_coef_malay <- add_row(anticor_coef_malay,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "funding",
                        level = "Less Funding",
                        estimate = 0,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Anti-Corruption",
                        coefficient = "average")

anticor_coef_malay <- add_row(anticor_coef_malay,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "elect",
                        level = "Unfair Elections",
                        estimate = 0,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Anti-Corruption",
                        coefficient = "average")

anticor_coef_malay <- add_row(anticor_coef_malay,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "judges",
                        level = "(Judges)",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Anti-Corruption",
                        coefficient = "average")

anticor_coef_malay <- add_row(anticor_coef_malay,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "elect",
                        level = "(Elections)",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Anti-Corruption",
                        coefficient = "average")

anticor_coef_malay <- add_row(anticor_coef_malay,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "press",
                        level = "(Press)",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Anti-Corruption",
                        coefficient = "average")

anticor_coef_malay <- add_row(anticor_coef_malay,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "funding",
                        level = "(Funding)",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA,
                        anticor = "Anti-Corruption",
                        coefficient = "average")

anticor_coef_malay$feature <- factor(anticor_coef_malay$feature,
                               levels = c("elect", "judges", "press", "funding"))
anticor_coef_malay$level <- factor(anticor_coef_malay$level,
                             levels = c("More Funding", "Less Funding", "(Funding)",
                                        "Free Press", "Restricted Press", "(Press)",
                                        "Independent Judges", "Politicized Judges", "(Judges)",
                                        "Fair Elections", "Unfair Elections", "(Elections)"))

anticor_coef_malay$coefficient <- factor(anticor_coef_malay$coefficient,
                                   levels = c("opposition", "incumbent", "average"))
#All coefficients
anticor_coef_malay_plot <- 
  ggplot(anticor_coef_malay, aes(y = level, x = estimate, xmin = lower, xmax = upper, shape = coefficient, color = anticor)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 1.5), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Anti-Corruption",
       shape = "Coefficient",
       x = "Incumbent vs. Opposition Supporters ACIE -- Malaysia",
       y = "") +
  scale_shape_manual(values = c(17, 15, 16),
                     labels = c("Opposition", "Incumbent", "Average"),
                     guide = guide_legend(reverse = TRUE)) +
  scale_color_manual(values = c("black", "#A0A0A0")) +
  scale_x_continuous(labels = scales::number_format(accuracy = 0.01)) +
  scale_y_discrete(labels = c("More Funding", "Less Funding", "<b>(Funding)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>"))

jpeg("Pooled Analysis/Incumbent vs. Opposition Supporters ACIE -- Malaysia.jpeg", width = 7, height = 7, units = "in", res = 600)
anticor_coef_malay_plot
dev.off()

#Anti-Corruption
anticor_coef_malay_anti <- anticor_coef_malay[anticor_coef_malay$anticor == "Anti-Corruption",]

anticor_coef_malay_anti_plot <- 
  ggplot(anticor_coef_malay_anti, aes(y = level, x = estimate, xmin = lower, xmax = upper, shape = coefficient)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 1), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(shape = "AMCE Coefficient",
       x = "Incumbent vs. Opposition Supporters ACIE -- Anti-Corruption, Malaysia",
       y = "") +
  scale_shape_manual(values = c(17, 15, 16),
                     labels = c("Opposition", "Incumbent", "Average"),
                     guide = guide_legend(reverse = TRUE)) +
  scale_x_continuous(labels = scales::number_format(accuracy = 0.01),
                     n.breaks = 3) +
  scale_y_discrete(labels = c("More Funding", "Less Funding", "<b>(Funding)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>"))

jpeg("Pooled Analysis/Incumbent vs. Opposition Supporters ACIE -- Malaysia (Anti-Corruption).jpeg", width = 7, height = 7, units = "in", res = 600)
anticor_coef_malay_anti_plot
dev.off()

###FINAL PLOT
anticor_coef_malay_anti_plot <- 
  ggplot(anticor_coef_malay_anti, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = coefficient)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 1), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "AMCE Coefficient",
       x = "Incumbent vs. Opposition Supporters ACIE -- Malaysia (Anti-Corruption)",
       y = "") +
  scale_color_manual(values = c("gray", "#909090", "black"),
                     labels = c("Opposition", "Incumbent", "Average"),
                     guide = guide_legend(reverse = TRUE)) +
  scale_x_continuous(labels = scales::number_format(accuracy = 0.01),
                     n.breaks = 3) +
  scale_y_discrete(labels = c("More Funding", "Less Funding", "<b>(Funding)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>"))

jpeg("Pooled Analysis/Incumbent vs. Opposition Supporters ACIE -- Malaysia (Anti-Corruption).jpeg", width = 7, height = 7, units = "in", res = 600)
anticor_coef_malay_anti_plot
dev.off()

#Pro-Corruption
anticor_coef_malay_pro <- anticor_coef_malay[anticor_coef_malay$anticor == "Pro-Corruption",]

anticor_coef_malay_pro <- add_row(anticor_coef_malay_pro,
                            outcome = "selected",
                            statistic = "amce",
                            feature = "judges",
                            level = "Politicized Judges",
                            estimate = 0,
                            std.error = NA,
                            z = NA,
                            p = NA,
                            lower = NA,
                            upper = NA,
                            anticor = "Pro-Corruption",
                            coefficient = "average")

anticor_coef_malay_pro <- add_row(anticor_coef_malay_pro,
                            outcome = "selected",
                            statistic = "amce",
                            feature = "elect",
                            level = "Unfair Elections",
                            estimate = 0,
                            std.error = NA,
                            z = NA,
                            p = NA,
                            lower = NA,
                            upper = NA,
                            anticor = "Pro-Corruption",
                            coefficient = "average")

anticor_coef_malay_pro <- add_row(anticor_coef_malay_pro,
                            outcome = "selected",
                            statistic = "amce",
                            feature = "press",
                            level = "Restricted Press",
                            estimate = 0,
                            std.error = NA,
                            z = NA,
                            p = NA,
                            lower = NA,
                            upper = NA,
                            anticor = "Pro-Corruption",
                            coefficient = "average")

anticor_coef_malay_pro <- add_row(anticor_coef_malay_pro,
                            outcome = "selected",
                            statistic = "amce",
                            feature = "funding",
                            level = "Less Funding",
                            estimate = 0,
                            std.error = NA,
                            z = NA,
                            p = NA,
                            lower = NA,
                            upper = NA,
                            anticor = "Pro-Corruption",
                            coefficient = "average")

anticor_coef_malay_pro <- add_row(anticor_coef_malay_pro,
                            outcome = "selected",
                            statistic = "amce",
                            feature = "elect",
                            level = "Unfair Elections",
                            estimate = 0,
                            std.error = NA,
                            z = NA,
                            p = NA,
                            lower = NA,
                            upper = NA,
                            anticor = "Pro-Corruption",
                            coefficient = "average")

anticor_coef_malay_pro <- add_row(anticor_coef_malay_pro,
                            outcome = "selected",
                            statistic = "amce",
                            feature = "judges",
                            level = "(Judges)",
                            estimate = NA,
                            std.error = NA,
                            z = NA,
                            p = NA,
                            lower = NA,
                            upper = NA,
                            anticor = "Pro-Corruption",
                            coefficient = "average")

anticor_coef_malay_pro <- add_row(anticor_coef_malay_pro,
                            outcome = "selected",
                            statistic = "amce",
                            feature = "elect",
                            level = "(Elections)",
                            estimate = NA,
                            std.error = NA,
                            z = NA,
                            p = NA,
                            lower = NA,
                            upper = NA,
                            anticor = "Pro-Corruption",
                            coefficient = "average")

anticor_coef_malay_pro <- add_row(anticor_coef_malay_pro,
                            outcome = "selected",
                            statistic = "amce",
                            feature = "press",
                            level = "(Press)",
                            estimate = NA,
                            std.error = NA,
                            z = NA,
                            p = NA,
                            lower = NA,
                            upper = NA,
                            anticor = "Pro-Corruption",
                            coefficient = "average")

anticor_coef_malay_pro <- add_row(anticor_coef_malay_pro,
                            outcome = "selected",
                            statistic = "amce",
                            feature = "funding",
                            level = "(Funding)",
                            estimate = NA,
                            std.error = NA,
                            z = NA,
                            p = NA,
                            lower = NA,
                            upper = NA,
                            anticor = "Pro-Corruption",
                            coefficient = "average")

anticor_coef_malay_pro$feature <- factor(anticor_coef_malay_pro$feature,
                                   levels = c("elect", "judges", "press", "funding"))
anticor_coef_malay_pro$level <- factor(anticor_coef_malay_pro$level,
                                 levels = c("More Funding", "Less Funding", "(Funding)",
                                            "Free Press", "Restricted Press", "(Press)",
                                            "Independent Judges", "Politicized Judges", "(Judges)",
                                            "Fair Elections", "Unfair Elections", "(Elections)"))
anticor_coef_malay_pro$coefficient <- factor(anticor_coef_malay_pro$coefficient,
                                       levels = c("opposition", "incumbent", "average"))

anticor_coef_malay_pro_plot <- 
  ggplot(anticor_coef_malay_pro, aes(y = level, x = estimate, xmin = lower, xmax = upper, shape = coefficient)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 1), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(shape = "AMCE Coefficient",
       x = "Incumbent vs. Opposition Supporters ACIE -- Pro-Corruption",
       y = "") +
  scale_shape_manual(values = c(17, 15, 16),
                     labels = c("Opposition", "Incumbent", "Average"),
                     guide = guide_legend(reverse = TRUE)) +
  scale_x_continuous(labels = scales::number_format(accuracy = 0.01),
                     n.breaks = 3) +
  scale_y_discrete(labels = c("More Funding", "Less Funding", "<b>(Funding)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>"))

jpeg("Pooled Analysis/Incumbent vs. Opposition Supporters ACIE -- Malaysia (Pro-Corruption).jpeg", width = 7, height = 7, units = "in", res = 600)
anticor_coef_malay_pro_plot
dev.off()

#####MEXICO Incumbent vs. Opposition ACIE: corruption (judges, elect, press, health)#####
mex_incumb <- subset(mex, respparty_bin == "Supports Incumbent Party")
mex_opp <- subset(mex, respparty_bin == "Supports Opposition Party")

##Mexico Incumbent
cj_anova(mex_incumb, selected ~ judges + elect + press + health + candprof + candparty_bin + candgen + candrace +
           respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin, by = ~anticor)
#significant (p<0.0000)

anticor_mex_incumb <- cj(mex_incumb, selected ~ judges + elect + press + health + candprof + candparty_bin + candgen + candrace +
                             respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin,
                           estimate = "amce", by = ~anticor, id = ~ResponseID)
anticor_mex_incumb <- anticor_mex_incumb[anticor_mex_incumb$feature %in% c("judges", "elect", "press", "health"),]

##Mexico Opposition
cj_anova(mex_opp, selected ~ judges + elect + press + health + candprof + candparty_bin + candgen + candrace +
           respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin, by = ~anticor)
#significant (p<0.0000)

anticor_mex_opp <- cj(mex_opp, selected ~ judges + elect + press + health + candprof + candparty_bin + candgen + candrace +
                          respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin,
                        estimate = "amce", by = ~anticor, id = ~ResponseID)
anticor_mex_opp <- anticor_mex_opp[anticor_mex_opp$feature %in% c("judges", "elect", "press", "health"),]

##Mexico Average:
anticor_mex <- cj(mex, selected ~ judges + elect + press + health + candprof + candparty_bin + candgen + candrace +
                      respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin,
                    estimate = "amce", by = ~anticor, id = ~ResponseID)
anticor_mex <- anticor_mex[anticor_mex$feature %in% c("judges", "elect", "press", "health"),]

##Plot
anticor_coef_mex <- anticor_mex[anticor_mex$level %in% c("Independent Judges", "Fair Elections", "Free Press", "Positive Healthcare"),]
anticor_coef_mex <- add_column(anticor_coef_mex,
                                 coefficient = "average")
anticor_mex_incumb <- add_column(anticor_mex_incumb,
                                   coefficient = "incumbent")
anticor_coef_mex <- full_join(anticor_coef_mex,
                                anticor_mex_incumb[anticor_mex_incumb$level %in% c("Independent Judges", "Fair Elections", "Free Press", "Positive Healthcare"),],
                                by = c("BY", "outcome", "statistic", "feature", "level", "estimate", "std.error", "z", "p", "lower", "upper", "anticor", "coefficient"))

anticor_mex_opp <- add_column(anticor_mex_opp,
                                coefficient = "opposition")
anticor_coef_mex <- full_join(anticor_coef_mex,
                                anticor_mex_opp[anticor_mex_opp$level %in% c("Independent Judges", "Fair Elections", "Free Press", "Positive Healthcare"),],
                                by = c("BY", "outcome", "statistic", "feature", "level", "estimate", "std.error", "z", "p", "lower", "upper", "anticor", "coefficient"))

anticor_coef_mex <- add_row(anticor_coef_mex,
                              outcome = "selected",
                              statistic = "amce",
                              feature = "judges",
                              level = "Politicized Judges",
                              estimate = 0,
                              std.error = NA,
                              z = NA,
                              p = NA,
                              lower = NA,
                              upper = NA,
                              anticor = "Anti-Corruption",
                              coefficient = "average")

anticor_coef_mex <- add_row(anticor_coef_mex,
                              outcome = "selected",
                              statistic = "amce",
                              feature = "elect",
                              level = "Unfair Elections",
                              estimate = 0,
                              std.error = NA,
                              z = NA,
                              p = NA,
                              lower = NA,
                              upper = NA,
                              anticor = "Anti-Corruption",
                              coefficient = "average")

anticor_coef_mex <- add_row(anticor_coef_mex,
                              outcome = "selected",
                              statistic = "amce",
                              feature = "press",
                              level = "Restricted Press",
                              estimate = 0,
                              std.error = NA,
                              z = NA,
                              p = NA,
                              lower = NA,
                              upper = NA,
                              anticor = "Anti-Corruption",
                              coefficient = "average")

anticor_coef_mex <- add_row(anticor_coef_mex,
                              outcome = "selected",
                              statistic = "amce",
                              feature = "health",
                              level = "Negative Healthcare",
                              estimate = 0,
                              std.error = NA,
                              z = NA,
                              p = NA,
                              lower = NA,
                              upper = NA,
                              anticor = "Anti-Corruption",
                              coefficient = "average")

anticor_coef_mex <- add_row(anticor_coef_mex,
                              outcome = "selected",
                              statistic = "amce",
                              feature = "elect",
                              level = "Unfair Elections",
                              estimate = 0,
                              std.error = NA,
                              z = NA,
                              p = NA,
                              lower = NA,
                              upper = NA,
                              anticor = "Anti-Corruption",
                              coefficient = "average")

anticor_coef_mex <- add_row(anticor_coef_mex,
                              outcome = "selected",
                              statistic = "amce",
                              feature = "judges",
                              level = "(Judges)",
                              estimate = NA,
                              std.error = NA,
                              z = NA,
                              p = NA,
                              lower = NA,
                              upper = NA,
                              anticor = "Anti-Corruption",
                              coefficient = "average")

anticor_coef_mex <- add_row(anticor_coef_mex,
                              outcome = "selected",
                              statistic = "amce",
                              feature = "elect",
                              level = "(Elections)",
                              estimate = NA,
                              std.error = NA,
                              z = NA,
                              p = NA,
                              lower = NA,
                              upper = NA,
                              anticor = "Anti-Corruption",
                              coefficient = "average")

anticor_coef_mex <- add_row(anticor_coef_mex,
                              outcome = "selected",
                              statistic = "amce",
                              feature = "press",
                              level = "(Press)",
                              estimate = NA,
                              std.error = NA,
                              z = NA,
                              p = NA,
                              lower = NA,
                              upper = NA,
                              anticor = "Anti-Corruption",
                              coefficient = "average")

anticor_coef_mex <- add_row(anticor_coef_mex,
                              outcome = "selected",
                              statistic = "amce",
                              feature = "health",
                              level = "(Healthcare)",
                              estimate = NA,
                              std.error = NA,
                              z = NA,
                              p = NA,
                              lower = NA,
                              upper = NA,
                              anticor = "Anti-Corruption",
                              coefficient = "average")

anticor_coef_mex$feature <- factor(anticor_coef_mex$feature,
                                     levels = c("elect", "judges", "press", "heath"))
anticor_coef_mex$level <- factor(anticor_coef_mex$level,
                                   levels = c("Positive Healthcare", "Negative Healthcare", "(Healthcare)",
                                              "Free Press", "Restricted Press", "(Press)",
                                              "Independent Judges", "Politicized Judges", "(Judges)",
                                              "Fair Elections", "Unfair Elections", "(Elections)"))

anticor_coef_mex$coefficient <- factor(anticor_coef_mex$coefficient,
                                         levels = c("opposition", "incumbent", "average"))
#All coefficients
anticor_coef_mex_plot <- 
  ggplot(anticor_coef_mex, aes(y = level, x = estimate, xmin = lower, xmax = upper, shape = coefficient, color = anticor)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 1.5), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Anti-Corruption",
       shape = "Coefficient",
       x = "Incumbent vs. Opposition Supporters ACIE -- Mexico",
       y = "") +
  scale_shape_manual(values = c(17, 15, 16),
                     labels = c("Opposition", "Incumbent", "Average"),
                     guide = guide_legend(reverse = TRUE)) +
  scale_color_manual(values = c("black", "#A0A0A0")) +
  scale_x_continuous(labels = scales::number_format(accuracy = 0.01)) +
  scale_y_discrete(labels = c("More Healthcare", "Less Healthcare", "<b>(Healthcare)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>"))

jpeg("Pooled Analysis/Incumbent vs. Opposition Supporters ACIE -- Mexico.jpeg", width = 7, height = 7, units = "in", res = 600)
anticor_coef_mex_plot
dev.off()

#Anti-Corruption
anticor_coef_mex_anti <- anticor_coef_mex[anticor_coef_mex$anticor == "Anti-Corruption",]

anticor_coef_mex_anti_plot <- 
  ggplot(anticor_coef_mex_anti, aes(y = level, x = estimate, xmin = lower, xmax = upper, shape = coefficient)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 1), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(shape = "AMCE Coefficient",
       x = "Incumbent vs. Opposition Supporters ACIE -- Anti-Corruption, Mexico",
       y = "") +
  scale_shape_manual(values = c(17, 15, 16),
                     labels = c("Opposition", "Incumbent", "Average"),
                     guide = guide_legend(reverse = TRUE)) +
  scale_x_continuous(labels = scales::number_format(accuracy = 0.01),
                     n.breaks = 3) +
  scale_y_discrete(labels = c("More Healthcare", "Less Healthcare", "<b>(Healthcare)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>"))

jpeg("Pooled Analysis/Incumbent vs. Opposition Supporters ACIE -- Mexico (Anti-Corruption).jpeg", width = 7, height = 7, units = "in", res = 600)
anticor_coef_mex_anti_plot
dev.off()

###FINAL PLOT
anticor_coef_mex_anti_plot <- 
  ggplot(anticor_coef_mex_anti, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = coefficient)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 1), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "AMCE Coefficient",
       x = "Incumbent vs. Opposition Supporters ACIE -- Mexico (Anti-Corruption)",
       y = "") +
  scale_color_manual(values = c("gray", "#909090", "black"),
                     labels = c("Opposition", "Incumbent", "Average"),
                     guide = guide_legend(reverse = TRUE)) +
  scale_x_continuous(labels = scales::number_format(accuracy = 0.01),
                     n.breaks = 3) +
  scale_y_discrete(labels = c("More Healthcare", "Less Healthcare", "<b>(Healthcare)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>"))

jpeg("Pooled Analysis/Incumbent vs. Opposition Supporters ACIE -- Mexico (Anti-Corruption).jpeg", width = 7, height = 7, units = "in", res = 600)
anticor_coef_mex_anti_plot
dev.off()

#Pro-Corruption
anticor_coef_mex_pro <- anticor_coef_mex[anticor_coef_mex$anticor == "Pro-Corruption",]

anticor_coef_mex_pro <- add_row(anticor_coef_mex_pro,
                                  outcome = "selected",
                                  statistic = "amce",
                                  feature = "judges",
                                  level = "Politicized Judges",
                                  estimate = 0,
                                  std.error = NA,
                                  z = NA,
                                  p = NA,
                                  lower = NA,
                                  upper = NA,
                                  anticor = "Pro-Corruption",
                                  coefficient = "average")

anticor_coef_mex_pro <- add_row(anticor_coef_mex_pro,
                                  outcome = "selected",
                                  statistic = "amce",
                                  feature = "elect",
                                  level = "Unfair Elections",
                                  estimate = 0,
                                  std.error = NA,
                                  z = NA,
                                  p = NA,
                                  lower = NA,
                                  upper = NA,
                                  anticor = "Pro-Corruption",
                                  coefficient = "average")

anticor_coef_mex_pro <- add_row(anticor_coef_mex_pro,
                                  outcome = "selected",
                                  statistic = "amce",
                                  feature = "press",
                                  level = "Restricted Press",
                                  estimate = 0,
                                  std.error = NA,
                                  z = NA,
                                  p = NA,
                                  lower = NA,
                                  upper = NA,
                                  anticor = "Pro-Corruption",
                                  coefficient = "average")

anticor_coef_mex_pro <- add_row(anticor_coef_mex_pro,
                                  outcome = "selected",
                                  statistic = "amce",
                                  feature = "health",
                                  level = "Negative Healthcare",
                                  estimate = 0,
                                  std.error = NA,
                                  z = NA,
                                  p = NA,
                                  lower = NA,
                                  upper = NA,
                                  anticor = "Pro-Corruption",
                                  coefficient = "average")


anticor_coef_mex_pro <- add_row(anticor_coef_mex_pro,
                                  outcome = "selected",
                                  statistic = "amce",
                                  feature = "elect",
                                  level = "Unfair Elections",
                                  estimate = 0,
                                  std.error = NA,
                                  z = NA,
                                  p = NA,
                                  lower = NA,
                                  upper = NA,
                                  anticor = "Pro-Corruption",
                                  coefficient = "average")

anticor_coef_mex_pro <- add_row(anticor_coef_mex_pro,
                                  outcome = "selected",
                                  statistic = "amce",
                                  feature = "judges",
                                  level = "(Judges)",
                                  estimate = NA,
                                  std.error = NA,
                                  z = NA,
                                  p = NA,
                                  lower = NA,
                                  upper = NA,
                                  anticor = "Pro-Corruption",
                                  coefficient = "average")

anticor_coef_mex_pro <- add_row(anticor_coef_mex_pro,
                                  outcome = "selected",
                                  statistic = "amce",
                                  feature = "elect",
                                  level = "(Elections)",
                                  estimate = NA,
                                  std.error = NA,
                                  z = NA,
                                  p = NA,
                                  lower = NA,
                                  upper = NA,
                                  anticor = "Pro-Corruption",
                                  coefficient = "average")

anticor_coef_mex_pro <- add_row(anticor_coef_mex_pro,
                                  outcome = "selected",
                                  statistic = "amce",
                                  feature = "press",
                                  level = "(Press)",
                                  estimate = NA,
                                  std.error = NA,
                                  z = NA,
                                  p = NA,
                                  lower = NA,
                                  upper = NA,
                                  anticor = "Pro-Corruption",
                                  coefficient = "average")

anticor_coef_mex_pro <- add_row(anticor_coef_mex_pro,
                                  outcome = "selected",
                                  statistic = "amce",
                                  feature = "health",
                                  level = "(Healthcare)",
                                  estimate = NA,
                                  std.error = NA,
                                  z = NA,
                                  p = NA,
                                  lower = NA,
                                  upper = NA,
                                  anticor = "Pro-Corruption",
                                  coefficient = "average")

anticor_coef_mex_pro$feature <- factor(anticor_coef_mex_pro$feature,
                                         levels = c("elect", "judges", "press", "funding"))
anticor_coef_mex_pro$level <- factor(anticor_coef_mex_pro$level,
                                       levels = c("Positive Healthcare", "Negative Healthcare", "(Healthcare)",
                                                  "Free Press", "Restricted Press", "(Press)",
                                                  "Independent Judges", "Politicized Judges", "(Judges)",
                                                  "Fair Elections", "Unfair Elections", "(Elections)"))
anticor_coef_mex_pro$coefficient <- factor(anticor_coef_mex_pro$coefficient,
                                             levels = c("opposition", "incumbent", "average"))

anticor_coef_mex_pro_plot <- 
  ggplot(anticor_coef_mex_pro, aes(y = level, x = estimate, xmin = lower, xmax = upper, shape = coefficient)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 1), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(shape = "AMCE Coefficient",
       x = "Incumbent vs. Opposition Supporters ACIE -- Pro-Corruption, Mexico",
       y = "") +
  scale_shape_manual(values = c(17, 15, 16),
                     labels = c("Opposition", "Incumbent", "Average"),
                     guide = guide_legend(reverse = TRUE)) +
  scale_x_continuous(labels = scales::number_format(accuracy = 0.01),
                     n.breaks = 3) +
  scale_y_discrete(labels = c("More Healthcare", "Less Healthcare", "<b>(Healthcare)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>"))

jpeg("Pooled Analysis/Incumbent vs. Opposition Supporters ACIE -- Mexico (Pro-Corruption).jpeg", width = 7, height = 7, units = "in", res = 600)
anticor_coef_mex_pro_plot
dev.off()

#####PERU Incumbent vs. Opposition ACIE: corruption (judges, elect, press, health)#####
peru_incumb <- subset(peru, respparty_bin == "Supports Incumbent Party")
peru_opp <- subset(peru, respparty_bin == "Supports Opposition Party")

##Peru Incumbent
cj_anova(peru_incumb, selected ~ judges + elect + press + health + candprof + candparty_bin + candgen + candrace +
           respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin, by = ~anticor)
#significant (p<0.0000)

anticor_peru_incumb <- cj(peru_incumb, selected ~ judges + elect + press + health + candprof + candparty_bin + candgen + candrace +
                           respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin,
                         estimate = "amce", by = ~anticor, id = ~ResponseID)
anticor_peru_incumb <- anticor_peru_incumb[anticor_peru_incumb$feature %in% c("judges", "elect", "press", "health"),]

##Peru Opposition
cj_anova(peru_opp, selected ~ judges + elect + press + health + candprof + candparty_bin + candgen + candrace +
           respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin, by = ~anticor)
#significant (p<0.0000)

anticor_peru_opp <- cj(peru_opp, selected ~ judges + elect + press + health + candprof + candparty_bin + candgen + candrace +
                        respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin,
                      estimate = "amce", by = ~anticor, id = ~ResponseID)
anticor_peru_opp <- anticor_peru_opp[anticor_peru_opp$feature %in% c("judges", "elect", "press", "health"),]

##Peru Average:
anticor_peru <- cj(peru, selected ~ judges + elect + press + health + candprof + candparty_bin + candgen + candrace +
                    respage_bin + respedu_bin + respincome_bin + respgen + respliving_bin,
                  estimate = "amce", by = ~anticor, id = ~ResponseID)
anticor_peru <- anticor_peru[anticor_peru$feature %in% c("judges", "elect", "press", "health"),]

##Plot
anticor_coef_peru <- anticor_peru[anticor_peru$level %in% c("Independent Judges", "Fair Elections", "Free Press", "Positive Healthcare"),]
anticor_coef_peru <- add_column(anticor_coef_peru,
                               coefficient = "average")
anticor_peru_incumb <- add_column(anticor_peru_incumb,
                                 coefficient = "incumbent")
anticor_coef_peru <- full_join(anticor_coef_peru,
                              anticor_peru_incumb[anticor_peru_incumb$level %in% c("Independent Judges", "Fair Elections", "Free Press", "Positive Healthcare"),],
                              by = c("BY", "outcome", "statistic", "feature", "level", "estimate", "std.error", "z", "p", "lower", "upper", "anticor", "coefficient"))

anticor_peru_opp <- add_column(anticor_peru_opp,
                              coefficient = "opposition")
anticor_coef_peru <- full_join(anticor_coef_peru,
                              anticor_peru_opp[anticor_peru_opp$level %in% c("Independent Judges", "Fair Elections", "Free Press", "Positive Healthcare"),],
                              by = c("BY", "outcome", "statistic", "feature", "level", "estimate", "std.error", "z", "p", "lower", "upper", "anticor", "coefficient"))

anticor_coef_peru <- add_row(anticor_coef_peru,
                            outcome = "selected",
                            statistic = "amce",
                            feature = "judges",
                            level = "Politicized Judges",
                            estimate = 0,
                            std.error = NA,
                            z = NA,
                            p = NA,
                            lower = NA,
                            upper = NA,
                            anticor = "Anti-Corruption",
                            coefficient = "average")

anticor_coef_peru <- add_row(anticor_coef_peru,
                            outcome = "selected",
                            statistic = "amce",
                            feature = "elect",
                            level = "Unfair Elections",
                            estimate = 0,
                            std.error = NA,
                            z = NA,
                            p = NA,
                            lower = NA,
                            upper = NA,
                            anticor = "Anti-Corruption",
                            coefficient = "average")

anticor_coef_peru <- add_row(anticor_coef_peru,
                            outcome = "selected",
                            statistic = "amce",
                            feature = "press",
                            level = "Restricted Press",
                            estimate = 0,
                            std.error = NA,
                            z = NA,
                            p = NA,
                            lower = NA,
                            upper = NA,
                            anticor = "Anti-Corruption",
                            coefficient = "average")

anticor_coef_peru <- add_row(anticor_coef_peru,
                            outcome = "selected",
                            statistic = "amce",
                            feature = "health",
                            level = "Negative Healthcare",
                            estimate = 0,
                            std.error = NA,
                            z = NA,
                            p = NA,
                            lower = NA,
                            upper = NA,
                            anticor = "Anti-Corruption",
                            coefficient = "average")

anticor_coef_peru <- add_row(anticor_coef_peru,
                            outcome = "selected",
                            statistic = "amce",
                            feature = "elect",
                            level = "Unfair Elections",
                            estimate = 0,
                            std.error = NA,
                            z = NA,
                            p = NA,
                            lower = NA,
                            upper = NA,
                            anticor = "Anti-Corruption",
                            coefficient = "average")

anticor_coef_peru <- add_row(anticor_coef_peru,
                            outcome = "selected",
                            statistic = "amce",
                            feature = "judges",
                            level = "(Judges)",
                            estimate = NA,
                            std.error = NA,
                            z = NA,
                            p = NA,
                            lower = NA,
                            upper = NA,
                            anticor = "Anti-Corruption",
                            coefficient = "average")

anticor_coef_peru <- add_row(anticor_coef_peru,
                            outcome = "selected",
                            statistic = "amce",
                            feature = "elect",
                            level = "(Elections)",
                            estimate = NA,
                            std.error = NA,
                            z = NA,
                            p = NA,
                            lower = NA,
                            upper = NA,
                            anticor = "Anti-Corruption",
                            coefficient = "average")

anticor_coef_peru <- add_row(anticor_coef_peru,
                            outcome = "selected",
                            statistic = "amce",
                            feature = "press",
                            level = "(Press)",
                            estimate = NA,
                            std.error = NA,
                            z = NA,
                            p = NA,
                            lower = NA,
                            upper = NA,
                            anticor = "Anti-Corruption",
                            coefficient = "average")

anticor_coef_peru <- add_row(anticor_coef_peru,
                            outcome = "selected",
                            statistic = "amce",
                            feature = "health",
                            level = "(Healthcare)",
                            estimate = NA,
                            std.error = NA,
                            z = NA,
                            p = NA,
                            lower = NA,
                            upper = NA,
                            anticor = "Anti-Corruption",
                            coefficient = "average")

anticor_coef_peru$feature <- factor(anticor_coef_peru$feature,
                                   levels = c("elect", "judges", "press", "heath"))
anticor_coef_peru$level <- factor(anticor_coef_peru$level,
                                 levels = c("Positive Healthcare", "Negative Healthcare", "(Healthcare)",
                                            "Free Press", "Restricted Press", "(Press)",
                                            "Independent Judges", "Politicized Judges", "(Judges)",
                                            "Fair Elections", "Unfair Elections", "(Elections)"))

anticor_coef_peru$coefficient <- factor(anticor_coef_peru$coefficient,
                                       levels = c("opposition", "incumbent", "average"))
#All coefficients
anticor_coef_peru_plot <- 
  ggplot(anticor_coef_peru, aes(y = level, x = estimate, xmin = lower, xmax = upper, shape = coefficient, color = anticor)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 1.5), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Anti-Corruption",
       shape = "Coefficient",
       x = "Incumbent vs. Opposition Supporters ACIE -- Peru",
       y = "") +
  scale_shape_manual(values = c(17, 15, 16),
                     labels = c("Opposition", "Incumbent", "Average"),
                     guide = guide_legend(reverse = TRUE)) +
  scale_color_manual(values = c("black", "#A0A0A0")) +
  scale_x_continuous(labels = scales::number_format(accuracy = 0.01)) +
  scale_y_discrete(labels = c("More Healthcare", "Less Healthcare", "<b>(Healthcare)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>"))

jpeg("Pooled Analysis/Incumbent vs. Opposition Supporters ACIE -- Peru.jpeg", width = 7, height = 7, units = "in", res = 600)
anticor_coef_peru_plot
dev.off()

#Anti-Corruption
anticor_coef_peru_anti <- anticor_coef_peru[anticor_coef_peru$anticor == "Anti-Corruption",]

anticor_coef_peru_anti_plot <- 
  ggplot(anticor_coef_peru_anti, aes(y = level, x = estimate, xmin = lower, xmax = upper, shape = coefficient)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 1), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(shape = "AMCE Coefficient",
       x = "Incumbent vs. Opposition Supporters ACIE -- Anti-Corruption, Peru",
       y = "") +
  scale_shape_manual(values = c(17, 15, 16),
                     labels = c("Opposition", "Incumbent", "Average"),
                     guide = guide_legend(reverse = TRUE)) +
  scale_x_continuous(labels = scales::number_format(accuracy = 0.01),
                     n.breaks = 3) +
  scale_y_discrete(labels = c("More Healthcare", "Less Healthcare", "<b>(Healthcare)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>"))

jpeg("Pooled Analysis/Incumbent vs. Opposition Supporters ACIE -- Peru (Anti-Corruption).jpeg", width = 7, height = 7, units = "in", res = 600)
anticor_coef_peru_anti_plot
dev.off()

###FINAL PLOT
anticor_coef_peru_anti_plot <- 
  ggplot(anticor_coef_peru_anti, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = coefficient)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 1), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "AMCE Coefficient",
       x = "Incumbent vs. Opposition Supporters ACIE -- Anti-Corruption, Peru",
       y = "") +
  scale_color_manual(values = c("gray", "#909090", "black"),
                     labels = c("Opposition", "Incumbent", "Average"),
                     guide = guide_legend(reverse = TRUE)) +
  scale_x_continuous(labels = scales::number_format(accuracy = 0.01),
                     n.breaks = 3) +
  scale_y_discrete(labels = c("More Healthcare", "Less Healthcare", "<b>(Healthcare)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>"))

jpeg("Pooled Analysis/Incumbent vs. Opposition Supporters ACIE -- Peru (Anti-Corruption).jpeg", width = 7, height = 7, units = "in", res = 600)
anticor_coef_peru_anti_plot
dev.off()

#Pro-Corruption
anticor_coef_peru_pro <- anticor_coef_peru[anticor_coef_peru$anticor == "Pro-Corruption",]

anticor_coef_peru_pro <- add_row(anticor_coef_peru_pro,
                                outcome = "selected",
                                statistic = "amce",
                                feature = "judges",
                                level = "Politicized Judges",
                                estimate = 0,
                                std.error = NA,
                                z = NA,
                                p = NA,
                                lower = NA,
                                upper = NA,
                                anticor = "Pro-Corruption",
                                coefficient = "average")

anticor_coef_peru_pro <- add_row(anticor_coef_peru_pro,
                                outcome = "selected",
                                statistic = "amce",
                                feature = "elect",
                                level = "Unfair Elections",
                                estimate = 0,
                                std.error = NA,
                                z = NA,
                                p = NA,
                                lower = NA,
                                upper = NA,
                                anticor = "Pro-Corruption",
                                coefficient = "average")

anticor_coef_peru_pro <- add_row(anticor_coef_peru_pro,
                                outcome = "selected",
                                statistic = "amce",
                                feature = "press",
                                level = "Restricted Press",
                                estimate = 0,
                                std.error = NA,
                                z = NA,
                                p = NA,
                                lower = NA,
                                upper = NA,
                                anticor = "Pro-Corruption",
                                coefficient = "average")

anticor_coef_peru_pro <- add_row(anticor_coef_peru_pro,
                                outcome = "selected",
                                statistic = "amce",
                                feature = "health",
                                level = "Negative Healthcare",
                                estimate = 0,
                                std.error = NA,
                                z = NA,
                                p = NA,
                                lower = NA,
                                upper = NA,
                                anticor = "Pro-Corruption",
                                coefficient = "average")


anticor_coef_peru_pro <- add_row(anticor_coef_peru_pro,
                                outcome = "selected",
                                statistic = "amce",
                                feature = "elect",
                                level = "Unfair Elections",
                                estimate = 0,
                                std.error = NA,
                                z = NA,
                                p = NA,
                                lower = NA,
                                upper = NA,
                                anticor = "Pro-Corruption",
                                coefficient = "average")

anticor_coef_peru_pro <- add_row(anticor_coef_peru_pro,
                                outcome = "selected",
                                statistic = "amce",
                                feature = "judges",
                                level = "(Judges)",
                                estimate = NA,
                                std.error = NA,
                                z = NA,
                                p = NA,
                                lower = NA,
                                upper = NA,
                                anticor = "Pro-Corruption",
                                coefficient = "average")

anticor_coef_peru_pro <- add_row(anticor_coef_peru_pro,
                                outcome = "selected",
                                statistic = "amce",
                                feature = "elect",
                                level = "(Elections)",
                                estimate = NA,
                                std.error = NA,
                                z = NA,
                                p = NA,
                                lower = NA,
                                upper = NA,
                                anticor = "Pro-Corruption",
                                coefficient = "average")

anticor_coef_peru_pro <- add_row(anticor_coef_peru_pro,
                                outcome = "selected",
                                statistic = "amce",
                                feature = "press",
                                level = "(Press)",
                                estimate = NA,
                                std.error = NA,
                                z = NA,
                                p = NA,
                                lower = NA,
                                upper = NA,
                                anticor = "Pro-Corruption",
                                coefficient = "average")

anticor_coef_peru_pro <- add_row(anticor_coef_peru_pro,
                                outcome = "selected",
                                statistic = "amce",
                                feature = "health",
                                level = "(Healthcare)",
                                estimate = NA,
                                std.error = NA,
                                z = NA,
                                p = NA,
                                lower = NA,
                                upper = NA,
                                anticor = "Pro-Corruption",
                                coefficient = "average")

anticor_coef_peru_pro$feature <- factor(anticor_coef_peru_pro$feature,
                                       levels = c("elect", "judges", "press", "funding"))
anticor_coef_peru_pro$level <- factor(anticor_coef_peru_pro$level,
                                     levels = c("Positive Healthcare", "Negative Healthcare", "(Healthcare)",
                                                "Free Press", "Restricted Press", "(Press)",
                                                "Independent Judges", "Politicized Judges", "(Judges)",
                                                "Fair Elections", "Unfair Elections", "(Elections)"))
anticor_coef_peru_pro$coefficient <- factor(anticor_coef_peru_pro$coefficient,
                                           levels = c("opposition", "incumbent", "average"))

anticor_coef_peru_pro_plot <- 
  ggplot(anticor_coef_peru_pro, aes(y = level, x = estimate, xmin = lower, xmax = upper, shape = coefficient)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 1), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(shape = "AMCE Coefficient",
       x = "Incumbent vs. Opposition Supporters ACIE -- Pro-Corruption, Peru",
       y = "") +
  scale_shape_manual(values = c(17, 15, 16),
                     labels = c("Opposition", "Incumbent", "Average"),
                     guide = guide_legend(reverse = TRUE)) +
  scale_x_continuous(labels = scales::number_format(accuracy = 0.01),
                     n.breaks = 3) +
  scale_y_discrete(labels = c("More Healthcare", "Less Healthcare", "<b>(Healthcare)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>"))

jpeg("Pooled Analysis/Incumbent vs. Opposition Supporters ACIE -- Peru (Pro-Corruption).jpeg", width = 7, height = 7, units = "in", res = 600)
anticor_coef_peru_pro_plot
dev.off()

# - Oh, can you check the Svolik polarization papers and see how he calculates a measure of polarization and see if we can control for that?
