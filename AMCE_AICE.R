# Packages ----------------------------------------------------------------
library(cjoint)
library(cregg)
library(dplyr)
library(tidyverse)
library(car)
library(estimatr)
library(ggplot2)
library(ggeffects)


# Mexico Data --------------------------------------------------------------------
mex <- read.qualtrics("C:/Users/shari3f/Downloads/mexico.csv", response = c("Q46", "Q48", "Q50", "Q52", "Q54"), 
                      letter = "F", respondentID = "Q9", new.format = F, 
                      covariates = c("Q18", "Q27", "Q28", "Q25", "Q19", "Q47", "Q49", "Q51", "Q53", "Q55", "Q21", "Q22", "Q23", "Q24"))
mex$judges <- mex$Posicion.politica.1
mex$anticor <- mex$Posicion.politica.2
mex$press <- mex$Posicion.politica.3
mex$health <- mex$Posicion.politica.4
mex$elect <- mex$Posicion.politica.5
mex <- mex %>%
  mutate(health = case_when(health == "Planea reducir los fondos para INSABI" ~ "Negative Healthcare",
                            health == "Planea aumentar los fondos para INSABI" ~ "Positive Healthcare")) %>% 
  mutate(judges = as.factor(case_when(judges == "Planea dar al presidente el poder de destituir a los jueces" ~ "Negative Judges",
                                      judges == "Planea impedir que el presidente obtenga el poder de destituir a los jueces" ~ "Positive Judges"))) %>% 
  mutate(press = as.factor(case_when(press == "Planea dar al presidente el poder para arrestar a la periodistas" ~ "Negative Press",
                                     press == "Planea impedir que el presidente obtenga el poder para arrestar a la periodistas" ~ "Positive Press"))) %>% 
  mutate(anticor = as.factor(case_when(anticor == "Planea debilitar El Sistema Nacional Anticorrupcion" ~ "Negative Corruption",
                                       anticor == "Planea fortalecer El Sistema Nacional Anticorrupcion" ~ "Positive Corruption"))) %>% 
  mutate(elect = as.factor(case_when(elect == "Planea dar al presidente el poder de nombrar copartidarios para supervisar el conteo de votos" ~ "Negative Elections",
                                     elect == "Planea impedir que el presidente obtenga el poder de nombrar copartidarios para supervisar el conteo de votos" ~ "Positive Elections"))) %>% 
  mutate(health = fct_relevel(health, c("Negative Healthcare", "Positive Healthcare"))) 

mex$respparty <- mex$Q49
mex$respgen <- mex$Q27
mex$age <- mex$Q18
mex$living <- mex$Q28
mex$edu <- mex$Q25
mex$income <- mex$Q19
mex$ideo <- mex$Q47
mex$race <- mex$`Etnicidad/Raza`
mex$age <- mex$Q18
mex <- mex %>%
  mutate(
    party_bin = case_when(
      respparty == "MORENA" ~ "incumbent",
      respparty %in% c("PAN", "PRI", "No se", "PRD", "Otro (¿Cuál?)", "Prefiero no responder") ~ "opposition",
      TRUE ~ NA_character_
    )
  )
mex <- mex %>%
  mutate(
    living_bin = case_when(
      living == "Ciudad" ~ "city",
      living %in% c("Barrios fuera del area/los suburbios", "Barrios fuera del area/los suburbios\n", "En un pueblo cerca de una \xe1rea rural/zona rural", "En una \xe1rea rural/zona rural", "No se", "Prefiero no responder") ~ "not city",
      TRUE ~ NA_character_
    )
  )
mex <- mex %>%
  mutate(
    income_binned = case_when(
      income %in% c("Inaplicable", "No se", "Prefiero no responder", "Entre $0 y $2,900 pesos") ~ "low",
      income %in% c("Entre $2,901 y $3,600 pesos", "Entre $3,601 y $5,800 pesos") ~ "medium",
      income %in% c("Entre $5,801 y $8,700 pesos", "Más de $8,700 pesos") ~ "high",
      TRUE ~ NA_character_
    )
  )
mex <- mex %>%
  mutate(
    edu_binned = case_when(
      edu %in% c("Ningun", "Prefiero no responder") ~ "none",
      edu %in% c("Primaria (incompleta o completa)", "Secundaria (incompleta o completa)") ~ "some",
      edu =="Superior, tecnica o universitaria (incompleta o completa)" ~ "lots",
      TRUE ~ NA_character_
    )
  )
# AICE (Mexico) ----------------------------------------------------------------
mex$income_binned <- as.factor(mex$income_binned)
mex$party_bin <- as.factor(mex$party_bin)
mex$ideo <- as.factor(mex$ideo)
mex$living_bin <- as.factor(mex$living_bin)
mex$edu_binned <- as.factor(mex$edu_binned)
mex$respgen <- as.factor(mex$respgen)

#interaction with gender of candidate
amce_diffs(na.omit(mex), selected ~ judges + elect + press + health + anticor + income_binned + party_bin + ideo + living_bin + edu_binned, ~ respgen, id = ~ respondentIndex) %>%
  mutate(level = case_when(
    level == "Positive Corruption" ~ "Anti-corruption",
    level == "Positive Elections" ~ "Clean Elections",
    level == "Positive Judges" ~ "Judges",
    level == "Positive Healthcare" ~ "Healthcare",
    level == "Positive Press" ~ "Free Press"
  )) %>%
  mutate(level = fct_relevel(level, c("Healthcare", "Anti-corruption", "Judges", "Free Press", "Clean Elections"))) %>%
  ggplot(aes(y = level, x = estimate, xmin = lower, xmax = upper, color = respgen)) +
  geom_pointrange(position = position_jitterdodge(dodge.width = 0.75, jitter.width = 0.2), size = 0.5) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  scale_color_grey(name = "Gender") +
  theme_bw() +
  ylab(NULL) +
  xlab("ACIE") +
  xlim(-1, 1)

#interaction with incumbent support or not of respondent

#interaction with education of respondent

#interaction with living conditions of respondent

#interaction with income of respondent

#interaction with ideology of respondent

#interaction of judges with all other candidate levels
#anticor
#press
#health
#elect

#interaction of anticor with all other candidate levels
#press
#health
#elect

#interaction of press with all other candidate levels
#health
#elect

#interaction of health with all other candidate levels
#elect

# Analysis (Peru) ---------------------------------------------------------
#interaction with profession of candidate
amce_diffs(df2, selected ~ race + gender + party + judges + elect + press + health + anticor + treat, ~ prof, id = ~ respondentIndex) %>% 
  mutate(level = case_when(level == "Positive Corruption" ~ "Anti-corruption", level == "Positive Elections" ~ "Clean Elections",
                           level == "Positive Judges" ~ "Judges", level == "Positive Healthcare" ~ "Healthcare", level == "Positive Press" ~ "Free Press",
                           level == "MORENA" ~ "MORENA", level == "PAN" ~ "PAN", level == "PRI" ~ "PRI", level == "Maestro/a" ~ "Maestro/a",
                           level == "Medico/a" ~ "Medico/a", level == "Indigena" ~ "Indigena", level == "Mestiza" ~ "Mestiza", level == "Mujer" ~ "Mujer")) %>% 
  mutate(level = fct_relevel(level, c("Healthcare", "Anti-corruption", "Judges", "Free Press", "Clean Elections",
                                      "PRI", "PAN", "MORENA", "Medico/a", "Maestro/a", "Mestiza", "Indigena"))) %>% 
  ggplot(aes(y= level, x = estimate, xmin = lower, xmax = upper, color = prof)) +
  geom_pointrange(position = position_jitterdodge(dodge.width = 0.75, jitter.width = 0.2), size = 0.5) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  scale_color_grey(name = "Profession") +
  theme_bw() +
  ylab(element_blank()) +
  xlab("ACIE") +
  xlim(-0.15, 0.15) 
ggsave("figures/professionofcandidate.jpg", width = 7, height = 7, dpi = 300)

#interaction with gender of candidate
amce_diffs(df2, selected ~ race + party + prof + judges + elect + press + health + anticor + treat, ~ gender, id = ~ respondentIndex) %>% 
  mutate(level = case_when(level == "Positive Corruption" ~ "Anti-corruption", level == "Positive Elections" ~ "Clean Elections",
                           level == "Positive Judges" ~ "Judges", level == "Positive Healthcare" ~ "Healthcare", level == "Positive Press" ~ "Free Press",
                           level == "MORENA" ~ "MORENA", level == "PAN" ~ "PAN", level == "PRI" ~ "PRI", level == "Maestro/a" ~ "Maestro/a",
                           level == "Medico/a" ~ "Medico/a", level == "Indigena" ~ "Indigena", level == "Mestiza" ~ "Mestiza", level == "Mujer" ~ "Mujer")) %>% 
  mutate(level = fct_relevel(level, c("Healthcare", "Anti-corruption", "Judges", "Free Press", "Clean Elections",
                                      "PRI", "PAN", "MORENA", "Medico/a", "Maestro/a", "Mestiza", "Indigena"))) %>% 
  ggplot(aes(y= level, x = estimate, xmin = lower, xmax = upper, color = gender)) +
  geom_pointrange(position = position_jitterdodge(dodge.width = 0.75, jitter.width = 0.2), size = 0.5) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  scale_color_grey(name = "Gender of Candidate") +
  theme_bw() +
  ylab(element_blank()) +
  xlab("ACIE") +
  xlim(-0.15, 0.15) 
ggsave("figures/genderofcandidate.jpg", width = 7, height = 7, dpi = 300)

#interaction with race of candidate
amce_diffs(df2, selected ~ gender + party + prof + judges + elect + press + health + anticor + treat, ~ race, id = ~ respondentIndex) %>% 
  mutate(level = case_when(level == "Positive Corruption" ~ "Anti-corruption", level == "Positive Elections" ~ "Clean Elections",
                           level == "Positive Judges" ~ "Judges", level == "Positive Healthcare" ~ "Healthcare", level == "Positive Press" ~ "Free Press",
                           level == "MORENA" ~ "MORENA", level == "PAN" ~ "PAN", level == "PRI" ~ "PRI", level == "Maestro/a" ~ "Maestro/a",
                           level == "Medico/a" ~ "Medico/a", level == "Indigena" ~ "Indigena", level == "Mestiza" ~ "Mestiza", level == "Mujer" ~ "Mujer")) %>% 
  mutate(level = fct_relevel(level, c("Healthcare", "Anti-corruption", "Judges", "Free Press", "Clean Elections",
                                      "PRI", "PAN", "MORENA", "Medico/a", "Maestro/a", "Mestiza", "Indigena"))) %>% 
  ggplot(aes(y= level, x = estimate, xmin = lower, xmax = upper, color = race)) +
  geom_pointrange(position = position_jitterdodge(dodge.width = 0.75, jitter.width = 0.2), size = 0.5) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  scale_color_grey(name = "Race of Candidate") +
  theme_bw() +
  ylab(element_blank()) +
  xlab("ACIE") +
  xlim(-0.15, 0.15) 
ggsave("figures/raceofcandidate.jpg", width = 7, height = 7, dpi = 300)

##interaction between party of candidate (1 is ruling incumbent) and 0 is other
df2$party <- as.numeric(df2$party)
df2$partynum[df2$party == 2] <- 1
df2$partynum[df2$party == 1] <- 0
df2$partynum[df2$party == 3] <- 0
df2$partynum[df2$party == 4] <- 0

amce_diffs(df2, selected ~ race + gender + prof + judges + elect + press + health + anticor + treat, ~ partynum, id = ~ respondentIndex) %>% 
  mutate(level = case_when(level == "Positive Corruption" ~ "Anti-corruption", level == "Positive Elections" ~ "Clean Elections",
                           level == "Positive Judges" ~ "Judges", level == "Positive Healthcare" ~ "Healthcare", level == "Positive Press" ~ "Free Press",
                           level == "MORENA" ~ "MORENA", level == "PAN" ~ "PAN", level == "PRI" ~ "PRI", level == "Maestro/a" ~ "Maestro/a",
                           level == "Medico/a" ~ "Medico/a", level == "Indigena" ~ "Indigena", level == "Mestiza" ~ "Mestiza", level == "Mujer" ~ "Mujer")) %>% 
  mutate(level = fct_relevel(level, c("Healthcare", "Anti-corruption", "Judges", "Free Press", "Clean Elections",
                                      "PRI", "PAN", "MORENA", "Medico/a", "Maestro/a", "Mestiza", "Indigena"))) %>% 
  ggplot(aes(y= level, x = estimate, xmin = lower, xmax = upper, color = partynum)) +
  geom_pointrange(position = position_jitterdodge(dodge.width = 0.75, jitter.width = 0.2), size = 0.5) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  scale_color_grey(name = "Party") +
  theme_bw() +
  ylab(element_blank()) +
  xlab("ACIE") +
  xlim(-0.15, 0.15) 
ggsave("figures/partyofcandidate.jpg", width = 7, height = 7, dpi = 300)

##interaction with party support of respondent
df2$respparty1 <- as.numeric(df2$respparty)
df2$respparty1[df2$respparty == "MORENA"] <- 1
df2$respparty1[df2$respparty == "PAN"] <- 0
df2$respparty1[df2$respparty == "PRI"] <- 0
df2$respparty1[df2$respparty == "PRD"] <- 0
df2$respparty1[df2$respparty == "Otro (\xbfCu\xe1l?)"] <- 0
df2$respparty1[df2$respparty == "Prefiero no responder"] <- 0
df2$respparty1[df2$respparty == "No se"] <- 0

amce_diffs(df2, selected ~ race + gender + prof + judges + elect + press + health + anticor + treatment, ~ respparty1, id = ~ respondentIndex) %>% 
  mutate(level = case_when(level == "Positive Corruption" ~ "Anti-corruption", level == "Positive Elections" ~ "Clean Elections",
                           level == "Positive Judges" ~ "Judges", level == "Positive Healthcare" ~ "Healthcare", level == "Positive Press" ~ "Free Press",
                           level == "MORENA" ~ "MORENA", level == "PAN" ~ "PAN", level == "PRI" ~ "PRI", level == "Maestro/a" ~ "Maestro/a",
                           level == "Medico/a" ~ "Medico/a", level == "Indigena" ~ "Indigena", level == "Mestiza" ~ "Mestiza", level == "Mujer" ~ "Mujer")) %>% 
  mutate(level = fct_relevel(level, c("Healthcare", "Anti-corruption", "Judges", "Free Press", "Clean Elections",
                                      "PRI", "PAN", "MORENA", "Medico/a", "Maestro/a", "Mestiza", "Indigena"))) %>% 
  ggplot(aes(y= level, x = estimate, xmin = lower, xmax = upper, color = respparty1)) +
  geom_pointrange(position = position_jitterdodge(dodge.width = 0.75, jitter.width = 0.2), size = 0.5) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  scale_color_grey(name = "Party of Respondent") +
  theme_bw() +
  ylab(element_blank()) +
  xlab("ACIE") +
  xlim(-0.15, 0.15) 
ggsave("figures/partyaffiliationofrespondent.jpg", width = 7, height = 7, dpi = 300)

#interaction with gender of respondent
amce_diffs(df2, selected ~ race + gender + prof + judges + elect + press + health + anticor + treat + party, ~ respgen, id = ~ respondentIndex) %>% 
  mutate(level = case_when(level == "Positive Corruption" ~ "Anti-corruption", level == "Positive Elections" ~ "Clean Elections",
                           level == "Positive Judges" ~ "Judges", level == "Positive Healthcare" ~ "Healthcare", level == "Positive Press" ~ "Free Press",
                           level == "MORENA" ~ "MORENA", level == "PAN" ~ "PAN", level == "PRI" ~ "PRI", level == "Maestro/a" ~ "Maestro/a",
                           level == "Medico/a" ~ "Medico/a", level == "Indigena" ~ "Indigena", level == "Mestiza" ~ "Mestiza", level == "Mujer" ~ "Mujer")) %>% 
  mutate(level = fct_relevel(level, c("Healthcare", "Anti-corruption", "Judges", "Free Press", "Clean Elections",
                                      "PRI", "PAN", "MORENA", "Medico/a", "Maestro/a", "Mestiza", "Indigena"))) %>% 
  ggplot(aes(y= level, x = estimate, xmin = lower, xmax = upper, color = respgen)) +
  geom_pointrange(position = position_jitterdodge(dodge.width = 0.75, jitter.width = 0.2), size = 0.5) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  scale_color_grey(name = "Gender of Respondent") +
  theme_bw() +
  ylab(element_blank()) +
  xlab("ACIE") +
  xlim(-1, 1) 
ggsave("figures/genderofrespondent.jpg", width = 7, height = 7, dpi = 300)

