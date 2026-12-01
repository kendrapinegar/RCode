###Cleaning Script for Malaysia

library(cjoint)
library(cregg)
library(dplyr)
library(tidyverse)
library(car)
library(estimatr)
library(ggplot2)
library(ggeffects)

#elec_today ???????

malay <- read.qualtrics("Malaysia/Malaysia.csv", response = c("self_p1", "self_p3", "self_p5", "self_p7", "self_p9"),
                        letter = "G", respondentID = "ResponseId", new.format = TRUE,
                        covariates = c("ethnic_id", "elec_today", "gender", "age", "income", "urban", "educ"))
##Profession
malay <- malay %>%
  mutate(
    Profession = na_if(trimws(Profession), ""),
    Profesion = na_if(trimws(Profesion), ""),
    `职业` = na_if(trimws(`职业`), "")
  ) %>%
  mutate(Profession = case_when(
    is.na(Profession) ~ Profesion,
    is.na(Profesion) ~ Profession,
    is.na(Profession) & is.na(Profesion) ~ NA,
    TRUE ~ paste(Profession, Profesion, sep = " ")
  )) %>%
  mutate(Profession = case_when(
    is.na(Profession) ~ `职业`,
    is.na(职业) ~ Profession,
    is.na(Profession) & is.na(职业) ~ NA,
    TRUE ~ paste(Profession, 职业, sep = " ")
  ))

malay$Profesion = NULL
malay$`职业` = NULL

#Translation: Profession
malay <- malay %>%
  mutate(Profession = case_when(
    Profession %in% c("Doktor", "医生") ~ "Doctor",
    Profession %in% c("Guru", "教师") ~ "Teacher",
    Profession %in% c("Peguam", "律师") ~ "Lawyer",
    TRUE ~ Profession
  ))

#Profession.rowpos
malay$Profession.rowpos[malay$Profession.rowpos == ""] = 3

malay$Profesion.rowpos = NULL
malay$`职业.rowpos` = NULL

##Sex
malay <- malay %>%
  mutate(
    Sex = na_if(trimws(Sex), ""),
    Jantina = na_if(trimws(Jantina), ""),
    `性别` = na_if(trimws(`性别`), "")
    ) %>%
  mutate(Sex = case_when(
    is.na(Sex) ~ Jantina,
    is.na(Jantina) ~ Sex,
    is.na(Sex) & is.na(Jantina) ~ NA,
    TRUE ~ paste(Sex, Jantina, sep = " ")
  )) %>%
  mutate(Sex = case_when(
    is.na(Sex) ~ `性别`,
    is.na(`性别`) ~ Sex,
    is.na(Sex) & is.na(性别) ~ NA,
    TRUE ~ paste(Sex, 性别, sep = " ")
  ))

malay$Jantina = NULL
malay$`性别` = NULL

#Translation: Sex
malay <- malay %>%
  mutate(Sex = case_when(
    Sex %in% c("Lelaki", "男性") ~ "Man",
    Sex %in% c("Wanita", "女性") ~ "Woman",
    TRUE ~ Sex
  ))

#Sex.rowpos
malay$Sex.rowpos[malay$Sex.rowpos == ""] = 1

malay$Jantina.rowpos = NULL
malay$`性别.rowpos` = NULL

##Ethnicity
malay <- malay %>%
  mutate(
    Ethnicity = na_if(trimws(Ethnicity), ""),
    Etnik = na_if(trimws(Etnik), ""),
    `种族` = na_if(trimws(`种族`), "")
    ) %>%
  mutate(Ethnicity = case_when(
    is.na(Ethnicity) ~ Etnik,
    is.na(Etnik) ~ Ethnicity,
    is.na(Ethnicity) & is.na(Etnik) ~ NA,
    TRUE ~ paste(Ethnicity, Etnik, sep = " ")
  )) %>%
  mutate(Ethnicity = case_when(
    is.na(Ethnicity) ~ `种族`,
    is.na(种族) ~ Ethnicity,
    is.na(Ethnicity) & is.na(`种族`) ~ NA,
    TRUE ~ paste(Ethnicity, 种族, sep = " ")
  ))

malay$Etnik = NULL
malay$`种族` = NULL

#Translation: Ethnicity
malay <- malay %>%
  mutate(Ethnicity = case_when(
    Ethnicity %in% c("Cina", "华裔") ~ "Chinese",
    Ethnicity %in% c("India", "印度裔") ~ "Indian",
    Ethnicity %in% c("Melayu", "马来裔") ~ "Malay",
    TRUE ~ Ethnicity 
  ))

#Ethnicity.rowpos
malay$Ethnicity.rowpos[malay$Ethnicity.rowpos == ""] = 2

malay$Etnik.rowpos = NULL
malay$`种族.rowpos` = NULL


##Religion
malay <- malay %>%
  mutate(
    Religion = na_if(trimws(Religion), ""),
    Agama = na_if(trimws(Agama), ""),
    `宗教` = na_if(trimws(`宗教`), "")
    ) %>%
  mutate(Religion = case_when(
    is.na(Religion) ~ Agama,
    is.na(Agama) ~ Religion,
    is.na(Religion) & is.na(Agama) ~ NA,
    TRUE ~ paste(Religion, Agama, sep = " ")
  )) %>%
  mutate(Religion = case_when(
    is.na(Religion) ~ `宗教`,
    is.na(`宗教`) ~ Religion,
    is.na(Religion) & is.na(`宗教`) ~ NA,
    TRUE ~ paste(Religion, `宗教`, sep = " ")
  ))

malay$Agama = NULL
malay$`宗教` = NULL

#Translation: Religion
malay <- malay %>%
  mutate(Religion = case_when(
    Religion %in% c("Buddha", "佛教徒") ~ "Buddhist",
    Religion %in% c("Kristian", "基督教徒") ~ "Christian",
    Religion %in% c("印度教教徒") ~ "Hindu",
    Religion %in% c("Islam", "穆斯林") ~ "Muslim",
    TRUE ~ Religion
  ))

#Religion.rowpos
malay$Religion.rowpos[malay$Religion.rowpos == ""] = 4

malay$Agama.rowpos = NULL
malay$`宗教.rowpos` = NULL

#Translation: 
##Party
malay <- malay %>%
  mutate(
    Party = na_if(trimws(Party), ""),
    Parti = na_if(trimws(Parti), ""),
    `政党` = na_if(trimws(`政党`), "")
    ) %>%
  mutate(Party = case_when(
    is.na(Party) ~ Parti,
    is.na(Parti) ~ Party,
    is.na(Party) & is.na(Parti) ~ NA,
    TRUE ~ paste(Party, Parti, sep = " ")
  )) %>%
  mutate(Party = case_when(
    is.na(Party) ~ `政党`,
    is.na(`政党`) ~ Party,
    is.na(Party) & is.na(`政党`) ~ NA,
    TRUE ~ paste(Party, `政党`, sep = " ")
  ))

malay$Parti = NULL
malay$`政党` = NULL

#Religion-ethnicity profile combinations
malay <- malay %>%
  mutate(candethnrelig = case_when(
    candethnicity == "Chinese Candidate" & candreligion == "Buddhist" ~ "Chinese Buddhist",
    candethnicity == "Chinese Candidate" & candreligion == "Christian" ~ "Chinese Christian",
    candethnicity == "Indian Candidate" & candreligion == "Hindu" ~ "Indian Hindu",
    candethnicity == "Indian Candidate" & candreligion == "Christian" ~ "Indian Christian",
    candethnicity == "Malay Candidate" & candreligion == "Christian" ~ "Malay Christian",
    candethnicity == "Malay Candidate" & candreligion == "Muslim" ~ "Malay Muslim",
    TRUE ~ NA_character_
  ))

#Translation: Party
malay <- malay %>%
  mutate(Party = case_when(
    Party %in% c("Parti Tindakan Demokratik (DAP)", "民主行动党(DAP)") ~ "Democratic Action Party (DAP)",
    Party %in% c("Persatuan Cina Malaysia (MCA)", "马来西亚华人公会(MCA)") ~ "Malaysian Chinese Association (MCA)",
    Party %in% c("Kongres India Malaysia (MIC)", "马来西亚印度国民大会党(MIC)") ~ "Malaysian Indian Congress (MIC)",
    Party %in% c("Parti Islam Se-Malaysia (PAS)", "马来西亚伊斯兰教党(PAS)") ~ "Malaysian Islamic Party (PAS)",
    Party %in% c("Parti Pribumi Bersatu Malaysia (BERSATU)", "马来西亚土著团结党(BERSATU)") ~ "Malaysian United Indigenous Party (BERSATU)",
    Party %in% c("Parti Keadilan Rakyat (PKR)", "人民公正党(PKR)") ~ "People's Justice Party (PKR)",
    Party %in% c("Pertubuhan Kebangsaan Melayu Bersatu (UMNO)", "马来民族统一机构(UMNO)") ~ "United Malays National Organisation (UMNO)",
    TRUE ~ Party
  ))

#Party.rowpos
malay$Party.rowpos[malay$Party.rowpos == ""] = 5

malay$Parti.rowpos = NULL
malay$`政党.rowpos` = NULL

##Position.1
malay <- malay %>%
  mutate(
    Position.1 = na_if(trimws(Position.1), ""),
    `Jawatan.#1` = na_if(trimws(`Jawatan.#1`), ""),
    `曾任职位#1` = na_if(trimws(`曾任职位#1`), "")
    ) %>%
  mutate(Position.1 = case_when(
    is.na(Position.1) ~ `Jawatan.#1`,
    is.na(`Jawatan.#1`) ~ Position.1,
    is.na(Position.1) & is.na(`Jawatan.#1`) ~ NA,
    TRUE ~ paste(Position.1, `Jawatan.#1`, sep = " ")
  )) %>%
  mutate(Position.1 = case_when(
    is.na(Position.1) ~ `曾任职位#1`,
    is.na(`曾任职位#1`) ~ Position.1,
    is.na(Position.1) & is.na(`曾任职位#1`) ~ NA,
    TRUE ~ paste(Position.1, `曾任职位#1`, sep = " ")
  ))

malay$`Jawatan.#1` = NULL
malay$`曾任职位#1` = NULL

#Translation: Position.1
malay <- malay %>%
  mutate(Position.1 = case_when(
    Position.1 %in% c("Merancang untuk memberikan kuasa kepada kerajaan untuk memecat hakim.", "计划赋予政府罢免法官的权力。") ~ "Plans to give the government powers to remove judges.",
    Position.1 %in% c("Merancang untuk menghalang kerajaan daripada mendapatkan kuasa untuk memecat hakim.", "计划阻止政府获得罢免法官的权力。") ~ "Plans to prevent the government from getting the power to remove judges.",
    TRUE ~ Position.1
  ))

#Position.1.rowpos
malay <- malay %>%
  mutate(
    Position.1.rowpos = na_if(trimws(Position.1.rowpos), ""),
    `Jawatan.#1.rowpos` = na_if(trimws(`Jawatan.#1.rowpos`), ""),
    `曾任职位#1.rowpos` = na_if(trimws(`曾任职位#1.rowpos`), "")
    ) %>%
  mutate(Position.1.rowpos = case_when(
    is.na(Position.1.rowpos) ~ `Jawatan.#1.rowpos`,
    is.na(`Jawatan.#1.rowpos`) ~ Position.1.rowpos,
    is.na(Position.1.rowpos) & is.na(`Jawatan.#1.rowpos`) ~ NA,
    TRUE ~ paste(Position.1.rowpos, `Jawatan.#1.rowpos`, sep = " ")
  )) %>%
  mutate(Position.1.rowpos = case_when(
    is.na(Position.1.rowpos) ~ `曾任职位#1.rowpos`,
    is.na(`曾任职位#1.rowpos`) ~ Position.1.rowpos,
    is.na(Position.1.rowpos) & is.na(`曾任职位#1.rowpos`) ~ NA,
    TRUE ~ paste(Position.1.rowpos, `曾任职位#1.rowpos`, sep = " ")
  ))

malay$`Jawatan.#1.rowpos` = NULL
malay$`曾任职位#1.rowpos` = NULL

##Position.2
malay <- malay %>%
  mutate(
    Position.2 = na_if(trimws(Position.2), ""),
    `Jawatan.#2` = na_if(trimws(`Jawatan.#2`), ""),
    `曾任职位#2` = na_if(trimws(`曾任职位#2`), "")
    ) %>%
  mutate(Position.2 = case_when(
    is.na(Position.2) ~ `Jawatan.#2`,
    is.na(`Jawatan.#2`) ~ Position.2,
    is.na(Position.2) & is.na(`Jawatan.#2`) ~ NA,
    TRUE ~ paste(Position.2, `Jawatan.#2`, sep = " ")
  )) %>%
  mutate(Position.2 = case_when(
    is.na(Position.2) ~ `曾任职位#2`,
    is.na(`曾任职位#2`) ~ Position.2,
    is.na(Position.2) & is.na(`曾任职位#2`) ~ NA,
    TRUE ~ paste(Position.2, `曾任职位#2`, sep = " ")
  ))

malay$`Jawatan.#2` = NULL
malay$`曾任职位#2` = NULL

#Translation: Position.2
malay <- malay %>%
  mutate(Position.2 = case_when(
    Position.2 %in% c("Merancang untuk memberikan kuasa kepada kerajaan untuk menangkap wartawan.", "计划赋予政府逮捕记者的权力。") ~ "Plans to give the government powers to arrest journalists.",
    Position.2 %in% c("Merancang untuk menghalang kerajaan daripada mendapatkan kuasa untuk menangkap wartawan.", "计划阻止政府获得逮捕记者的权力。") ~ "Plans to prevent the government from getting the power to arrest journalists.",
    TRUE ~ Position.2
  ))

#Position.2.rowpos
malay <- malay %>%
  mutate(
    Position.2.rowpos = na_if(trimws(Position.2.rowpos), ""),
    `Jawatan.#2.rowpos` = na_if(trimws(`Jawatan.#2.rowpos`), ""),
    `曾任职位#2.rowpos` = na_if(trimws(`曾任职位#2.rowpos`), "")
  ) %>%
  mutate(Position.2.rowpos = case_when(
    is.na(Position.2.rowpos) ~ `Jawatan.#2.rowpos`,
    is.na(`Jawatan.#2.rowpos`) ~ Position.2.rowpos,
    is.na(Position.2.rowpos) & is.na(`Jawatan.#2.rowpos`) ~ NA,
    TRUE ~ paste(Position.2.rowpos, `Jawatan.#2.rowpos`, sep = " ")
  )) %>%
  mutate(Position.2.rowpos = case_when(
    is.na(Position.2.rowpos) ~ `曾任职位#2.rowpos`,
    is.na(`曾任职位#2.rowpos`) ~ Position.2.rowpos,
    is.na(Position.2.rowpos) & is.na(`曾任职位#2.rowpos`) ~ NA,
    TRUE ~ paste(Position.2.rowpos, `曾任职位#2.rowpos`, sep = " ")
  ))

malay$`Jawatan.#2.rowpos` = NULL
malay$`曾任职位#2.rowpos` = NULL

##Position.3
malay <- malay %>%
  mutate(
    Position.3 = na_if(trimws(Position.3), ""),
    `Jawatan.#3` = na_if(trimws(`Jawatan.#3`), ""),
    `曾任职位#3` = na_if(trimws(`曾任职位#3`), "")
  ) %>%
  mutate(Position.3 = case_when(
    is.na(Position.3) ~ `Jawatan.#3`,
    is.na(`Jawatan.#3`) ~ Position.3,
    is.na(Position.3) & is.na(`Jawatan.#3`) ~ NA,
    TRUE ~ paste(Position.3, `Jawatan.#3`, sep = " ")
  )) %>%
  mutate(Position.3 = case_when(
    is.na(Position.3) ~ `曾任职位#3`,
    is.na(`曾任职位#3`) ~ Position.3,
    is.na(Position.3) & is.na(`曾任职位#3`) ~ NA,
    TRUE ~ paste(Position.3, `曾任职位#3`, sep = " ")
  ))

malay$`Jawatan.#3` = NULL
malay$`曾任职位#3` = NULL

#Translation: Position.3
malay <- malay %>%
  mutate(Position.3 = case_when(
    Position.3 %in% c("Merancang untuk memberikan kuasa kepada kerajaan untuk melantik partisan bersama bagi menyelia pengiraan undi.", "计划赋予政府任命联合党派监督计票的权力。") ~ "Plans to give the government power to appoint co-partisans to supervise vote counting.",
    Position.3 %in% c("Merancang untuk menghalang kerajaan daripada mendapatkan kuasa untuk melantik partisan bersama bagi menyelia pengiraan undi.", "计划阻止政府获得任命联合党派监督计票的权力。") ~ "Plans to prevent the government from getting the power to appoint co-partisans to supervise vote counting.",
    TRUE ~ Position.3
  ))

#Position.3.rowpos
malay <- malay %>%
  mutate(
    Position.3.rowpos = na_if(trimws(Position.3.rowpos), ""),
    `Jawatan.#3.rowpos` = na_if(trimws(`Jawatan.#3.rowpos`), ""),
    `曾任职位#3.rowpos` = na_if(trimws(`曾任职位#3.rowpos`), "")
  ) %>%
  mutate(Position.3.rowpos = case_when(
    is.na(Position.3.rowpos) ~ `Jawatan.#3.rowpos`,
    is.na(`Jawatan.#3.rowpos`) ~ Position.3.rowpos,
    is.na(Position.3.rowpos) & is.na(`Jawatan.#3.rowpos`) ~ NA,
    TRUE ~ paste(Position.3.rowpos, `Jawatan.#3.rowpos`, sep = " ")
  )) %>%
  mutate(Position.3.rowpos = case_when(
    is.na(Position.3.rowpos) ~ `曾任职位#3.rowpos`,
    is.na(`曾任职位#3.rowpos`) ~ Position.3.rowpos,
    is.na(Position.3.rowpos) & is.na(`曾任职位#3.rowpos`) ~ NA,
    TRUE ~ paste(Position.3.rowpos, `曾任职位#3.rowpos`, sep = " ")
  ))

malay$`Jawatan.#3.rowpos` = NULL
malay$`曾任职位#3.rowpos` = NULL

##Position.4
malay <- malay %>%
  mutate(
    Position.4 = na_if(trimws(Position.4), ""),
    `Jawatan.#4` = na_if(trimws(`Jawatan.#4`), ""),
    `曾任职位#4` = na_if(trimws(`曾任职位#4`), "")
  ) %>%
  mutate(Position.4 = case_when(
    is.na(Position.4) ~ `Jawatan.#4`,
    is.na(`Jawatan.#4`) ~ Position.4,
    is.na(Position.4) & is.na(`Jawatan.#4`) ~ NA,
    TRUE ~ paste(Position.4, `Jawatan.#4`, sep = " ")
  )) %>%
  mutate(Position.4 = case_when(
    is.na(Position.4) ~ `曾任职位#4`,
    is.na(`曾任职位#4`) ~ Position.4,
    is.na(Position.4) & is.na(`曾任职位#4`) ~ NA,
    TRUE ~ paste(Position.4, `曾任职位#4`, sep = " ")
  ))

malay$`Jawatan.#4` = NULL
malay$`曾任职位#4` = NULL

#Translation: Position.4
malay <- malay %>%
  mutate(Position.4 = case_when(
    Position.4 %in% c("Merancang untuk melemahkan Suruhanjaya Pencegahan Rasuah Malaysia.", "计划削弱马来西亚反腐败委员会。") ~ "Plans to weaken the Malaysian Anti-corruption commission.",
    Position.4 %in% c("Merancang untuk memperkukuh Suruhanjaya Pencegahan Rasuah Malaysia.", "计划加强马来西亚反腐败委员会。") ~ "Plans to strengthen the Malaysian Anti-corruption commission.",
    TRUE ~ Position.4
  ))

#Position.4.rowpos
malay <- malay %>%
  mutate(
    Position.4.rowpos = na_if(trimws(Position.4.rowpos), ""),
    `Jawatan.#4.rowpos` = na_if(trimws(`Jawatan.#4.rowpos`), ""),
    `曾任职位#4.rowpos` = na_if(trimws(`曾任职位#4.rowpos`), "")
  ) %>%
  mutate(Position.4.rowpos = case_when(
    is.na(Position.4.rowpos) ~ `Jawatan.#4.rowpos`,
    is.na(`Jawatan.#4.rowpos`) ~ Position.4.rowpos,
    is.na(Position.4.rowpos) & is.na(`Jawatan.#4.rowpos`) ~ NA,
    TRUE ~ paste(Position.4.rowpos, `Jawatan.#4.rowpos`, sep = " ")
  )) %>%
  mutate(Position.4.rowpos = case_when(
    is.na(Position.4.rowpos) ~ `曾任职位#4.rowpos`,
    is.na(`曾任职位#4.rowpos`) ~ Position.4.rowpos,
    is.na(Position.4.rowpos) & is.na(`曾任职位#4.rowpos`) ~ NA,
    TRUE ~ paste(Position.4.rowpos, `曾任职位#4.rowpos`, sep = " ")
  ))

malay$`Jawatan.#4.rowpos` = NULL
malay$`曾任职位#4.rowpos` = NULL

##Position.5
malay <- malay %>%
  mutate(
    Position.5 = na_if(trimws(Position.5), ""),
    `Jawatan.#5` = na_if(trimws(`Jawatan.#5`), ""),
    `曾任职位#5` = na_if(trimws(`曾任职位#5`), "")
  ) %>%
  mutate(Position.5 = case_when(
    is.na(Position.5) ~ `Jawatan.#5`,
    is.na(`Jawatan.#5`) ~ Position.5,
    is.na(Position.5) & is.na(`Jawatan.#5`) ~ NA,
    TRUE ~ paste(Position.5, `Jawatan.#5`, sep = " ")
  )) %>%
  mutate(Position.5 = case_when(
    is.na(Position.5) ~ `曾任职位#5`,
    is.na(`曾任职位#5`) ~ Position.5,
    is.na(Position.5) & is.na(`曾任职位#5`) ~ NA,
    TRUE ~ paste(Position.5, `曾任职位#5`, sep = " ")
  ))

malay$`Jawatan.#5` = NULL
malay$`曾任职位#5` = NULL

#Translation: Position.5
malay <- malay %>%
  mutate(Position.5 = case_when(
    Position.5 %in% c("Merancang untuk menambah dana kerajaan untuk program yang memberikan manfaat kepada etnik Melayu.", "计划增加政府对可造福马来族方案的资助。") ~ "Plans to increase government funding for programs that benefit ethnic Malays.",
    Position.5 %in% c("Merancang untuk mengurangkan dana kerajaan untuk program yang memberikan manfaat kepada etnik Melayu.", "计划减少政府对可造福马来族方案的资助。") ~ "Plans to decrease government funding for programs that benefit ethnic Malays.",
    TRUE ~ Position.5
  ))

#Position.5.rowpos
malay <- malay %>%
  mutate(
    Position.5.rowpos = na_if(trimws(Position.5.rowpos), ""),
    `Jawatan.#5.rowpos` = na_if(trimws(`Jawatan.#5.rowpos`), ""),
    `曾任职位#5.rowpos` = na_if(trimws(`曾任职位#5.rowpos`), "")
  ) %>%
  mutate(Position.5.rowpos = case_when(
    is.na(Position.5.rowpos) ~ `Jawatan.#5.rowpos`,
    is.na(`Jawatan.#5.rowpos`) ~ Position.5.rowpos,
    is.na(Position.5.rowpos) & is.na(`Jawatan.#5.rowpos`) ~ NA_character_,
    TRUE ~ paste(Position.5.rowpos, `Jawatan.#5.rowpos`, sep = " ")
  )) %>%
  mutate(Position.5.rowpos = case_when(
    is.na(Position.5.rowpos) ~ `曾任职位#5.rowpos`,
    is.na(`曾任职位#5.rowpos`) ~ Position.5.rowpos,
    is.na(Position.5.rowpos) & is.na(`曾任职位#5.rowpos`) ~ NA_character_,
    TRUE ~ paste(Position.5.rowpos, `曾任职位#5.rowpos`, sep = " ")
  ))

malay$`Jawatan.#5.rowpos` = NULL
malay$`曾任职位#5.rowpos` = NULL

#idk what is next
malay <- malay %>%
  mutate(judges = Position.1,
         press = Position.2,
         elect = Position.3,
         anticor = Position.4,
         funding = Position.5) #calling this one health for consistency with mexico/peru, but it isn't really about health 

malay <- malay %>%
  mutate(funding = case_when(funding == "Plans to decrease government funding for programs that benefit ethnic Malays." ~ "Less Funding",
                            funding == "Plans to increase government funding for programs that benefit ethnic Malays." ~ "More Funding")) %>% 
  mutate(judges = as.factor(case_when(judges == "Plans to give the government powers to remove judges." ~ "Politicized Judges",
                                      judges == "Plans to prevent the government from getting the power to remove judges." ~ "Independent Judges"))) %>% 
  mutate(press = as.factor(case_when(press == "Plans to give the government powers to arrest journalists." ~ "Restricted Press",
                                     press == "Plans to prevent the government from getting the power to arrest journalists." ~ "Free Press"))) %>% 
  mutate(anticor = as.factor(case_when(anticor == "Plans to weaken the Malaysian Anti-corruption commission." ~ "Pro-Corruption",
                                       anticor == "Plans to strengthen the Malaysian Anti-corruption commission." ~ "Anti-Corruption"))) %>% 
  mutate(elect = as.factor(case_when(elect == "Plans to give the government power to appoint co-partisans to supervise vote counting." ~ "Unfair Elections",
                                     elect == "Plans to prevent the government from getting the power to appoint co-partisans to supervise vote counting." ~ "Fair Elections"))) %>% 
  mutate(funding = fct_relevel(funding, c("Less Funding", "More Funding")),
         judges = fct_relevel(judges, c("Politicized Judges", "Independent Judges")),
         press = fct_relevel(press, c("Restricted Press", "Free Press")),
         anticor = fct_relevel(anticor, c("Pro-Corruption", "Anti-Corruption")),
         elect = fct_relevel(elect, c("Unfair Elections", "Fair Elections")))

#turn year age into age
malay$age <- as.numeric(malay$age)
malay <- malay %>%
  mutate(age = 2024 - age)

malay <- malay %>%
  mutate(respgen = gender,
         respage = age,
         respliving = urban,
         respeduc = educ,
         respincome = income,
         respethnicity = ethnic_id,
         candethnicity = Ethnicity,
         candgen = Sex,
         candparty = Party,
         candprof = Profession)

#We need incumbent party in Malaysia

malay <- malay %>%
  mutate(
    respage_bin = case_when(
      age %in% c(18, 19, 20, 21, 22, 23, 24, 25) ~ "18-25",
      age %in% c(26, 27, 28, 29, 30, 31, 32, 33, 34, 35) ~ "26-35",
      age %in% c(36, 37, 38, 39, 40, 41, 42, 43, 44, 45) ~ "36-45",
      age %in% c(46, 47, 48, 49, 50, 51, 52, 53, 54, 55) ~ "46-55",
      age >= 56 ~ "56+",
      TRUE ~ NA_character_),
    respincome_bin = case_when(
      income %in% c("Less than RM 999 per month  ",
                    "Between RM 1,000 – RM 1,999 per month  ",
                    "Between RM 2,000 – RM 2,999 per month  ",
                    "Between RM 3,000 – RM 3,999 per month  ",
                    "Between RM 4,000 – RM 4,999 per month  ") ~ "Low Income",
      income %in% c("Between RM 5,000 – RM 5,999 per month  ",
                    "Between RM 6,000 – RM 6,999 per month  ",
                    "Between RM 7,000 – RM 7,999 per month  ",
                    "Between RM 8,000 – RM 9,999 per month  ") ~ "Medium Income",
      income %in% c("Between RM10,000 – RM11,999 per month  ",
                    "Between RM12,000 – RM13,999 per month  ",
                    "Between RM14,000 – RM15,999 per month  ",
                    "Between RM16,000 – RM17,999 per month  ",
                    "Between RM18,000 – RM19,999 per month  ",
                    "Above RM 20,000 per month  ") ~ "High Income",
      TRUE ~ NA_character_),
    respeduc_bin = case_when(
      educ == "No formal education" ~ "No Education",
      educ %in% c("Primary school", "Secondary school") ~ "Some Education",
      educ %in% c("University Degree & above", "Diploma / Polytechnics / Teacher’s College / Vocational Institutes") ~ "Lots of Education",
      TRUE ~ NA_character_),
    candparty_bin = case_when(
      candparty %in% c("Democratic Action Party (DAP)", "People's Justice Party (PKR)", "United Malays National Organisation (UMNO)") ~ "Incumbent Party",
      candparty %in% c("Malaysian Chinese Association (MCA)", "Malaysian Indian Congress (MIC)", "Malaysian Islamic Party (PAS)", "Malaysian United Indigenous Party (BERSATU)") ~ "Opposition Party",
      TRUE ~ NA_character_),
    respparty = case_when(
      elec_today == "Pakatan Harapan (PH, Alliance of Hope)" ~ "Supports Incumbent Party",
      elec_today %in% c("Barisan Nasional (BN, National Front)", "Perikatan Nasional (PN, National Alliance)", "Other coalition or political party") ~ "Supports Opposition Party",
      TRUE ~ NA_character_),
    candethnicity = case_when(
      candethnicity == "Chinese" ~ "Chinese Candidate",
      candethnicity == "Indian" ~ "Indian Candidate",
      candethnicity == "Malay" ~ "Malay Candidate",
      TRUE ~ NA_character_),
    candreligion = Religion
  )

malay <- subset(malay, malay$respgen %in% c("Female", "Male"))
malay <- subset(malay, malay$respliving %in% c("Rural", "Semi-urban", "Urban"))
cols_factor <- c("respage_bin", "respincome_bin", "respeduc_bin", "respethnicity", "respliving", "respgen", "respparty",
                 "candethnicity", "candgen", "candparty", "candprof", "candparty_bin")
malay[cols_factor] <- lapply(malay[cols_factor], as.factor)

malay$respage_bin <- relevel(malay$respage_bin, ref = "18-25")
malay$respincome_bin <- relevel(malay$respincome_bin, ref = "Low Income")
malay$respeduc_bin <- relevel(malay$respeduc_bin, ref = "No Education")
malay$respethnicity ###I don't know what this should be
malay$respliving <- relevel(malay$respliving, ref = "Rural")
malay$respgen <- relevel(malay$respgen, ref = "Male")
malay$respparty <- relevel(malay$respparty, ref = "Supports Opposition Party")
malay$candethnicity ###I don't know what this should be
malay$candgen <- relevel(malay$candgen, ref = "Man")
malay$candprof <- relevel(malay$candprof, ref = "Doctor")
malay$candparty_bin <- relevel(malay$candparty_bin, ref = "Opposition Party")

write.csv(malay, "Malaysia/malay_cleaned.csv", row.names = FALSE)

