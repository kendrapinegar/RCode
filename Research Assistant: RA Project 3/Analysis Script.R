###Analysis Script
library(ggplot2)
library(ggtext)
library(cjoint)

malay <- read.csv("Malaysia/malay_cleaned.csv")

#convert to factors
cols_factor <- c("judges", "elect", "press", "funding", "anticor", "candprof", "candparty_bin", "candgen", "candethnrelig", "candparty", "candreligion",
                 "respage_bin", "respgen", "respethnicity", "respliving", "respeduc_bin", "respincome_bin", "respparty")
malay[cols_factor] <- lapply(malay[cols_factor], as.factor)

malay$respage_bin <- relevel(malay$respage_bin, ref = "18-25")
malay$respincome_bin <- relevel(malay$respincome_bin, ref = "Low Income")
malay$respeduc_bin <- relevel(malay$respeduc_bin, ref = "No Education")
malay$respethnicity <- relevel(malay$respethnicity, ref = "Chinese")
malay$respliving <- relevel(malay$respliving, ref = "Rural")
malay$respgen <- relevel(malay$respgen, ref = "Female")
malay$respparty <- relevel(malay$respparty, ref = "Supports Opposition Party")
malay$candethnrelig <- relevel(malay$candethnrelig, ref = "Chinese Buddhist")
malay$candgen <- relevel(malay$candgen, ref = "Woman")
malay$candprof <- relevel(malay$candprof, ref = "Doctor")
malay$candparty_bin <- relevel(malay$candparty_bin, ref = "Opposition Party")
malay$judges <- relevel(malay$judges, ref = "Politicized Judges")
malay$elect <- relevel(malay$elect, ref = "Unfair Elections")
malay$press <- relevel(malay$press, ref = "Restricted Press")
malay$funding <- relevel(malay$funding, ref = "Less Funding")
malay$anticor <- relevel(malay$anticor, ref = "Pro-Corruption")

# AMCE --------------------------------------------------------------------

amce_simple <- cj(malay, selected ~ judges + elect + press + funding + anticor + candprof + candparty_bin + candgen + candethnrelig +
                    respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin, estimate = "amce")
amce_simple <-  amce_simple[amce_simple$feature %in% c("judges", "elect", "press", "funding", "anticor", "candprof", "candparty_bin", "candgen", "candethnrelig"),]

amce_simple <- add_row(amce_simple,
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

amce_simple <- add_row(amce_simple,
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

amce_simple <- add_row(amce_simple,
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

amce_simple <- add_row(amce_simple,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "funding",
                       level = "(Funding)",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

amce_simple <- add_row(amce_simple,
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

amce_simple <- add_row(amce_simple,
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

amce_simple <- add_row(amce_simple,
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

amce_simple <- add_row(amce_simple,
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

amce_simple <- add_row(amce_simple,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candethnrelig",
                       level = "(Candidate Ethnicity-Religion)",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

amce_simple$feature <- factor(amce_simple$feature,
                              levels = c("candprof", "candparty_bin", "candgen", "candethnrelig", "elect", "judges", "press", "funding", "anticor"))
amce_simple$level <- factor(amce_simple$level,
                            levels = c("Anti-Corruption", "Pro-Corruption", "(Anti-Corruption)",
                                       "More Funding", "Less Funding", "(Funding)",
                                       "Free Press", "Restricted Press", "(Press)",
                                       "Independent Judges", "Politicized Judges", "(Judges)",
                                       "Fair Elections", "Unfair Elections", "(Elections)",
                                       "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "(Candidate Ethnicity-Religion)",
                                       "Man", "Woman", "(Candidate Gender)",
                                       "Incumbent Party", "Opposition Party", "(Candidate Party)",
                                       "Teacher", "Lawyer", "Doctor", "(Candidate Profession)"))


amce_simple_plot <-
  ggplot(amce_simple, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = feature)) +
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
  scale_color_manual(values = c("#101010", "#202020", "#303030", "#404040", "#505050", "#606060", "#707070", "#808080", "#a0a0a0", "#c0c0c0")) +
  scale_y_discrete(labels = c("Anti-Corruption", "Pro-Corruption", "<b>(Anti-Corruption)</b>",
                              "More Funding", "Less Funding", "<b>(Funding)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>",
                              "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "<b>(Candidate Ethnicity-Religion)</b>",
                              "Male", "Female", "<b>(Candidate Gender)</b>",
                              "Incumbent", "Opposition", "<b>(Candidate Party)</b>",
                              "Teacher", "Lawyer", "Doctor", "<b>(Candidate Profession)</b>"))

jpeg("Malaysia/AMCE -- Malaysia.jpeg", width = 7, height = 6, units = "in", res = 600)
amce_simple_plot
dev.off()

#Respondent Party
cj_anova(malay, selected ~ judges + elect + press + funding + anticor + candprof + candparty_bin + candgen + candethnrelig + candreligion +
           respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin, by = ~respparty)
#significant (p<0.0000)

acie_party <- cj(malay, selected ~ judges + elect + press + funding + anticor + candprof + candparty_bin + candgen + candethnrelig +
                   respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin,
                 estimate = "amce", by = ~respparty, id = ~respondentIndex)
acie_party <- acie_party[acie_party$feature %in% c("judges", "elect", "press", "funding", "anticor", "candprof", "candparty_bin", "candgen", "candethnrelig"),]

acie_party <- add_row(acie_party,
                      outcome = "selected",
                      statistic = "amce",
                      feature = "judges",
                      level = "(Judges)",
                      respparty = "Supports Opposition Party",
                      estimate = NA,
                      std.error = NA,
                      z = NA,
                      p = NA,
                      lower = NA,
                      upper = NA)

acie_party <- add_row(acie_party,
                      outcome = "selected",
                      statistic = "amce",
                      feature = "elect",
                      level = "(Elections)",
                      respparty = "Supports Opposition Party",
                      estimate = NA,
                      std.error = NA,
                      z = NA,
                      p = NA,
                      lower = NA,
                      upper = NA)

acie_party <- add_row(acie_party,
                      outcome = "selected",
                      statistic = "amce",
                      feature = "press",
                      level = "(Press)",
                      respparty = "Supports Opposition Party",
                      estimate = NA,
                      std.error = NA,
                      z = NA,
                      p = NA,
                      lower = NA,
                      upper = NA)

acie_party <- add_row(acie_party,
                      outcome = "selected",
                      statistic = "amce",
                      feature = "funding",
                      level = "(Funding)",
                      respparty = "Supports Opposition Party",
                      estimate = NA,
                      std.error = NA,
                      z = NA,
                      p = NA,
                      lower = NA,
                      upper = NA)

acie_party <- add_row(acie_party,
                      outcome = "selected",
                      statistic = "amce",
                      feature = "anticor",
                      level = "(Anti-Corruption)",
                      respparty = "Supports Opposition Party",
                      estimate = NA,
                      std.error = NA,
                      z = NA,
                      p = NA,
                      lower = NA,
                      upper = NA)

acie_party <- add_row(acie_party,
                      outcome = "selected",
                      statistic = "amce",
                      feature = "candprof",
                      level = "(Candidate Profession)",
                      respparty = "Supports Opposition Party",
                      estimate = NA,
                      std.error = NA,
                      z = NA,
                      p = NA,
                      lower = NA,
                      upper = NA)

acie_party <- add_row(acie_party,
                      outcome = "selected",
                      statistic = "amce",
                      feature = "candparty_bin",
                      level = "(Candidate Party)",
                      respparty = "Supports Opposition Party",
                      estimate = NA,
                      std.error = NA,
                      z = NA,
                      p = NA,
                      lower = NA,
                      upper = NA)

acie_party <- add_row(acie_party,
                      outcome = "selected",
                      statistic = "amce",
                      feature = "candgen",
                      level = "(Candidate Gender)",
                      respparty = "Supports Opposition Party",
                      estimate = NA,
                      std.error = NA,
                      z = NA,
                      p = NA,
                      lower = NA,
                      upper = NA)

acie_party <- add_row(acie_party,
                      outcome = "selected",
                      statistic = "amce",
                      feature = "candethnrelig",
                      level = "(Candidate Ethnicity-Religion)",
                      respparty = "Supports Opposition Party",
                      estimate = NA,
                      std.error = NA,
                      z = NA,
                      p = NA,
                      lower = NA,
                      upper = NA)


acie_party$feature <- factor(acie_party$feature,
                             levels = c("candprof", "candparty_bin", "candgen", "candethnrelig", "elect", "judges", "press", "funding", "anticor"))
acie_party$level <- factor(acie_party$level,
                           levels = c("Anti-Corruption", "Pro-Corruption", "(Anti-Corruption)",
                                      "More Funding", "Less Funding", "(Funding)",
                                      "Free Press", "Restricted Press", "(Press)",
                                      "Independent Judges", "Politicized Judges", "(Judges)",
                                      "Fair Elections", "Unfair Elections", "(Elections)",
                                      "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "(Candidate Ethnicity-Religion)",
                                      "Man", "Woman", "(Candidate Gender)",
                                      "Incumbent Party", "Opposition Party", "(Candidate Party)",
                                      "Teacher", "Lawyer", "Doctor", "(Candidate Profession)"))


acie_party_plot <-
  ggplot(acie_party, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = respparty)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 0.7), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        legend.position = "bottom",
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Respondent Partisanship",
       x = "ACIE -- Malaysia",
       y = "") +
  scale_color_manual(values = c("black", "darkgrey"),
                     labels = c("Supports Opposition Party" = "Opposition",
                                "Supports Incumbent Party" = "Incumbent")) +
  scale_y_discrete(labels = c("Anti-Corruption", "Pro-Corruption", "<b>(Anti-Corruption)</b>",
                              "More Funding", "Less Funding", "<b>(Funding)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>",
                              "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "<b>(Candidate Ethnicity-Religion)</b>",
                              "Male", "Female", "<b>(Candidate Gender)</b>",
                              "Incumbent", "Opposition", "<b>(Candidate Party)</b>",
                              "Teacher", "Lawyer", "Doctor", "<b>(Candidate Profession)</b>"))

###PLOT
acie_party_paper <- acie_party[acie_party$feature %in% c("candparty_bin", "elect", "judges", "press", "funding", "anticor"),]

acie_party_paper$feature <- factor(acie_party_paper$feature,
                             levels = c("candparty_bin", "elect", "judges", "press", "funding", "anticor"))
acie_party_paper$level <- factor(acie_party_paper$level,
                           levels = c("Anti-Corruption", "Pro-Corruption", "(Anti-Corruption)",
                                      "More Funding", "Less Funding", "(Funding)",
                                      "Free Press", "Restricted Press", "(Press)",
                                      "Independent Judges", "Politicized Judges", "(Judges)",
                                      "Fair Elections", "Unfair Elections", "(Elections)",
                                      "Incumbent Party", "Opposition Party", "(Candidate Party)"))

acie_party_paper_plot <-
  ggplot(acie_party_paper, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = respparty)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 0.7), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        legend.position = "bottom",
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Respondent Partisanship",
       x = "ACIE -- Malaysia",
       y = "") +
  scale_color_manual(values = c("black", "darkgrey"),
                     labels = c("Supports Opposition Party" = "Opposition",
                                "Supports Incumbent Party" = "Incumbent")) +
  scale_y_discrete(labels = c("Anti-Corruption", "Pro-Corruption", "<b>(Anti-Corruption)</b>",
                              "More Funding", "Less Funding", "<b>(Funding)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>",
                              "Incumbent", "Opposition", "<b>(Candidate Party)</b>"))


#candidate party
mm_candparty <- cj(malay, selected ~ judges + elect + press + funding + anticor + candprof + candgen + candethnrelig +
                     respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin,
                   estimate = "mm", by = ~candparty_bin, id = ~respondentIndex)
mm_candparty <- mm_candparty[mm_candparty$feature %in% c("judges", "elect", "press", "funding", "anticor", "candprof", "candgen", "candethnrelig"),]

mm_candparty <- add_row(mm_candparty,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "judges",
                        level = "(Judges)",
                        candparty_bin = "Opposition Party",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA)

mm_candparty <- add_row(mm_candparty,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "elect",
                        level = "(Elections)",
                        candparty_bin = "Opposition Party",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA)

mm_candparty <- add_row(mm_candparty,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "press",
                        level = "(Press)",
                        candparty_bin = "Opposition Party",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA)

mm_candparty <- add_row(mm_candparty,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "funding",
                        level = "(Funding)",
                        candparty_bin = "Opposition Party",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA)

mm_candparty <- add_row(mm_candparty,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "anticor",
                        level = "(Anti-Corruption)",
                        candparty_bin = "Opposition Party",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA)

mm_candparty <- add_row(mm_candparty,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "candprof",
                        level = "(Candidate Profession)",
                        candparty_bin = "Opposition Party",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA)

mm_candparty <- add_row(mm_candparty,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "candgen",
                        level = "(Candidate Gender)",
                        candparty_bin = "Opposition Party",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA)

mm_candparty <- add_row(mm_candparty,
                        outcome = "selected",
                        statistic = "amce",
                        feature = "candethnrelig",
                        level = "(Candidate Ethnicity-Religion)",
                        candparty_bin = "Opposition Party",
                        estimate = NA,
                        std.error = NA,
                        z = NA,
                        p = NA,
                        lower = NA,
                        upper = NA)


mm_candparty$feature <- factor(mm_candparty$feature,
                               levels = c("candprof", "candgen", "candethnrelig", "elect", "judges", "press", "funding", "anticor"))
mm_candparty$level <- factor(mm_candparty$level,
                             levels = c("Anti-Corruption", "Pro-Corruption", "(Anti-Corruption)",
                                        "More Funding", "Less Funding", "(Funding)",
                                        "Free Press", "Restricted Press", "(Press)",
                                        "Independent Judges", "Politicized Judges", "(Judges)",
                                        "Fair Elections", "Unfair Elections", "(Elections)",
                                        "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "(Candidate Ethnicity-Religion)",
                                        "Man", "Woman", "(Candidate Gender)",
                                        "Teacher", "Lawyer", "Doctor", "(Candidate Profession)")) 


mm_candparty_plot <-
  ggplot(mm_candparty, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = candparty_bin)) +
  geom_vline(aes(xintercept = 0.5), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 0.7), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Candidate Party",
       x = "ACIE -- Malaysia",
       y = "") +
  scale_color_manual(values = c("black", "darkgrey")) +
  scale_y_discrete(labels = c("Anti-Corruption", "Pro-Corruption", "<b>(Anti-Corruption)</b>",
                              "More Funding", "Less Funding", "<b>(Funding)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>",
                              "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "<b>(Candidate Ethnicity-Religion)</b>",
                              "Male", "Female", "<b>(Candidate Gender)</b>",
                              "Teacher", "Lawyer", "Doctor", "<b>(Candidate Profession)</b>"))

jpeg("MM (Candidate Party) -- Malaysia.jpeg", width = 7, height = 6, units = "in", res = 600)
mm_candparty_plot
dev.off()

#respondent party
mm_party <- cj(malay, selected ~ judges + elect + press + funding + anticor + candprof + candgen + candparty_bin + candethnrelig +
                 respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin,
               estimate = "mm", by = ~respparty, id = ~respondentIndex)
mm_party <- mm_party[mm_party$feature %in% c("judges", "elect", "press", "funding", "anticor", "candprof", "candparty_bin", "candgen", "candethnrelig"),]

mm_party <- add_row(mm_party,
                    outcome = "selected",
                    statistic = "amce",
                    feature = "judges",
                    level = "(Judges)",
                    respparty = "Supports Opposition Party",
                    estimate = NA,
                    std.error = NA,
                    z = NA,
                    p = NA,
                    lower = NA,
                    upper = NA)

mm_party <- add_row(mm_party,
                    outcome = "selected",
                    statistic = "amce",
                    feature = "elect",
                    level = "(Elections)",
                    respparty = "Supports Opposition Party",
                    estimate = NA,
                    std.error = NA,
                    z = NA,
                    p = NA,
                    lower = NA,
                    upper = NA)

mm_party <- add_row(mm_party,
                    outcome = "selected",
                    statistic = "amce",
                    feature = "press",
                    level = "(Press)",
                    respparty = "Supports Opposition Party",
                    estimate = NA,
                    std.error = NA,
                    z = NA,
                    p = NA,
                    lower = NA,
                    upper = NA)

mm_party <- add_row(mm_party,
                    outcome = "selected",
                    statistic = "amce",
                    feature = "funding",
                    level = "(Funding)",
                    respparty = "Supports Opposition Party",
                    estimate = NA,
                    std.error = NA,
                    z = NA,
                    p = NA,
                    lower = NA,
                    upper = NA)

mm_party <- add_row(mm_party,
                    outcome = "selected",
                    statistic = "amce",
                    feature = "anticor",
                    level = "(Anti-Corruption)",
                    respparty = "Supports Opposition Party",
                    estimate = NA,
                    std.error = NA,
                    z = NA,
                    p = NA,
                    lower = NA,
                    upper = NA)

mm_party <- add_row(mm_party,
                    outcome = "selected",
                    statistic = "amce",
                    feature = "candprof",
                    level = "(Candidate Profession)",
                    respparty = "Supports Opposition Party",
                    estimate = NA,
                    std.error = NA,
                    z = NA,
                    p = NA,
                    lower = NA,
                    upper = NA)

mm_party <- add_row(mm_party,
                    outcome = "selected",
                    statistic = "amce",
                    feature = "candparty_bin",
                    level = "(Candidate Party)",
                    respparty = "Supports Opposition Party",
                    estimate = NA,
                    std.error = NA,
                    z = NA,
                    p = NA,
                    lower = NA,
                    upper = NA)

mm_party <- add_row(mm_party,
                    outcome = "selected",
                    statistic = "amce",
                    feature = "candgen",
                    level = "(Candidate Gender)",
                    respparty = "Supports Opposition Party",
                    estimate = NA,
                    std.error = NA,
                    z = NA,
                    p = NA,
                    lower = NA,
                    upper = NA)

mm_party <- add_row(mm_party,
                    outcome = "selected",
                    statistic = "amce",
                    feature = "candethnrelig",
                    level = "(Candidate Ethnicity-Religion)",
                    respparty = "Supports Opposition Party",
                    estimate = NA,
                    std.error = NA,
                    z = NA,
                    p = NA,
                    lower = NA,
                    upper = NA)


mm_party$feature <- factor(mm_party$feature,
                           levels = c("candprof", "candparty_bin", "candgen", "candethnrelig", "elect", "judges", "press", "funding", "anticor"))
mm_party$level <- factor(mm_party$level,
                         levels = c("Anti-Corruption", "Pro-Corruption", "(Anti-Corruption)",
                                    "More Funding", "Less Funding", "(Funding)",
                                    "Free Press", "Restricted Press", "(Press)",
                                    "Independent Judges", "Politicized Judges", "(Judges)",
                                    "Fair Elections", "Unfair Elections", "(Elections)",
                                    "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "(Candidate Ethnicity-Religion)",
                                    "Man", "Woman", "(Candidate Gender)",
                                    "Incumbent Party", "Opposition Party", "(Candidate Party)",
                                    "Teacher", "Lawyer", "Doctor", "(Candidate Profession)"))

mm_party_plot <-
  ggplot(mm_party, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = respparty)) +
  geom_vline(aes(xintercept = 0.5), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 0.7), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        legend.position = "bottom",
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Respondent Support",
       x = "Marginal Means -- Malaysia",
       y = "") +
  scale_color_manual(values = c("black", "darkgrey"),
                     labels = c("Incumbent", "Opposition")) +
  scale_y_discrete(labels = c("Anti-Corruption", "Pro-Corruption", "<b>(Anti-Corruption)</b>",
                              "More Funding", "Less Funding", "<b>(Funding)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>",
                              "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "<b>(Candidate Ethnicity-Religion)</b>",
                              "Male", "Female", "<b>(Candidate Gender)</b>",
                              "Incumbent", "Opposition", "<b>(Candidate Party)</b>",
                              "Teacher", "Lawyer", "Doctor", "<b>(Candidate Profession)</b>"))

jpeg("MM (Respondent Party) -- Malaysia.jpeg", width = 7, height = 7, units = "in", res = 600)
mm_party_plot
dev.off()

#Candidate Party
mm_candparty <- cj(malay, selected ~ judges + elect + press + funding + anticor + candprof + candgen + candethnrelig +
                 respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin,
               estimate = "mm", by = ~candparty_bin, id = ~respondentIndex)
mm_candparty <- mm_candparty[mm_candparty$feature %in% c("judges", "elect", "press", "funding", "anticor", "candprof", "candgen", "candethnrelig"),]

mm_candparty <- add_row(mm_candparty,
                    outcome = "selected",
                    statistic = "amce",
                    feature = "judges",
                    level = "(Judges)",
                    candparty_bin = "Opposition Party",
                    estimate = NA,
                    std.error = NA,
                    z = NA,
                    p = NA,
                    lower = NA,
                    upper = NA)

mm_candparty <- add_row(mm_candparty,
                    outcome = "selected",
                    statistic = "amce",
                    feature = "elect",
                    level = "(Elections)",
                    candparty_bin = "Opposition Party",
                    estimate = NA,
                    std.error = NA,
                    z = NA,
                    p = NA,
                    lower = NA,
                    upper = NA)

mm_candparty <- add_row(mm_candparty,
                    outcome = "selected",
                    statistic = "amce",
                    feature = "press",
                    level = "(Press)",
                    candparty_bin = "Opposition Party",
                    estimate = NA,
                    std.error = NA,
                    z = NA,
                    p = NA,
                    lower = NA,
                    upper = NA)

mm_candparty <- add_row(mm_candparty,
                    outcome = "selected",
                    statistic = "amce",
                    feature = "funding",
                    level = "(Funding)",
                    candparty_bin = "Opposition Party",
                    estimate = NA,
                    std.error = NA,
                    z = NA,
                    p = NA,
                    lower = NA,
                    upper = NA)

mm_candparty <- add_row(mm_candparty,
                    outcome = "selected",
                    statistic = "amce",
                    feature = "anticor",
                    level = "(Anti-Corruption)",
                    candparty_bin = "Opposition Party",
                    estimate = NA,
                    std.error = NA,
                    z = NA,
                    p = NA,
                    lower = NA,
                    upper = NA)

mm_candparty <- add_row(mm_candparty,
                    outcome = "selected",
                    statistic = "amce",
                    feature = "candprof",
                    level = "(Candidate Profession)",
                    candparty_bin = "Opposition Party",
                    estimate = NA,
                    std.error = NA,
                    z = NA,
                    p = NA,
                    lower = NA,
                    upper = NA)

mm_candparty <- add_row(mm_candparty,
                    outcome = "selected",
                    statistic = "amce",
                    feature = "candgen",
                    level = "(Candidate Gender)",
                    candparty_bin = "Opposition Party",
                    estimate = NA,
                    std.error = NA,
                    z = NA,
                    p = NA,
                    lower = NA,
                    upper = NA)

mm_candparty <- add_row(mm_candparty,
                    outcome = "selected",
                    statistic = "amce",
                    feature = "candethnrelig",
                    level = "(Candidate Ethnicity-Religion)",
                    candparty_bin = "Opposition Party",
                    estimate = NA,
                    std.error = NA,
                    z = NA,
                    p = NA,
                    lower = NA,
                    upper = NA)


mm_candparty$feature <- factor(mm_candparty$feature,
                           levels = c("candprof", "candgen", "candethnrelig", "elect", "judges", "press", "funding", "anticor"))
mm_candparty$level <- factor(mm_candparty$level,
                         levels = c("Anti-Corruption", "Pro-Corruption", "(Anti-Corruption)",
                                    "More Funding", "Less Funding", "(Funding)",
                                    "Free Press", "Restricted Press", "(Press)",
                                    "Independent Judges", "Politicized Judges", "(Judges)",
                                    "Fair Elections", "Unfair Elections", "(Elections)",
                                    "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "(Candidate Ethnicity-Religion)",
                                    "Man", "Woman", "(Candidate Gender)",
                                    "Teacher", "Lawyer", "Doctor", "(Candidate Profession)"))

mm_candparty_plot <-
  ggplot(mm_candparty, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = candparty_bin)) +
  geom_vline(aes(xintercept = 0.5), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 0.7), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        legend.position = "bottom",
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Candidate Party",
       x = "Marginal Means -- Malaysia",
       y = "") +
  scale_color_manual(values = c("black", "darkgrey", "darkblue"),
                     labels = c("Incumbent", "Opposition")) +
  scale_y_discrete(labels = c("Anti-Corruption", "Pro-Corruption", "<b>(Anti-Corruption)</b>",
                              "More Funding", "Less Funding", "<b>(Funding)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>",
                              "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "<b>(Candidate Ethnicity-Religion)</b>",
                              "Male", "Female", "<b>(Candidate Gender)</b>",
                              "Teacher", "Lawyer", "Doctor", "<b>(Candidate Profession)</b>"))

jpeg("MM (Candidate Party) -- Malaysia.jpeg", width = 7, height = 7, units = "in", res = 600)
mm_candparty_plot
dev.off()

#EVERYTHING BELOW THIS, MOVE TO A MISCELLANEOUS ANALYSIS RSCRIPT########################################
#respondent gender
cj_anova(malay, selected ~ judges + elect + press + funding + anticor + candprof + candparty_bin + candgen + candethnrelig +
           respage_bin + respethnicity + respliving + respeduc_bin + respincome_bin, by = ~respgen)
#not significant (p=0.5384)

acie_gender <- cj(malay, selected ~ judges + elect + press + funding + anticor + candprof + candparty_bin + candgen + candethnrelig +
                    respage_bin + respethnicity + respliving + respeduc_bin + respincome_bin,
                  estimate = "amce", by = ~respgen, id = ~respondentIndex)
acie_gender <- acie_gender[acie_gender$feature %in% c("judges", "elect", "press", "funding", "anticor", "candprof", "candparty_bin", "candgen", "candethnrelig"),]

acie_gender <- add_row(acie_gender,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "judges",
                       level = "(Judges)",
                       respgen = "Female",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_gender <- add_row(acie_gender,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "elect",
                       level = "(Elections)",
                       respgen = "Female",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_gender <- add_row(acie_gender,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "press",
                       level = "(Press)",
                       respgen = "Female",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_gender <- add_row(acie_gender,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "funding",
                       level = "(Funding)",
                       respgen = "Female",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_gender <- add_row(acie_gender,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "anticor",
                       level = "(Anti-Corruption)",
                       respgen = "Female",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_gender <- add_row(acie_gender,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candprof",
                       level = "(Candidate Profession)",
                       respgen = "Female",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_gender <- add_row(acie_gender,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candparty_bin",
                       level = "(Candidate Party)",
                       respgen = "Female",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_gender <- add_row(acie_gender,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candgen",
                       level = "(Candidate Gender)",
                       respgen = "Female",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_gender <- add_row(acie_gender,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candethnrelig",
                       level = "(Candidate Ethnicity-Religion)",
                       respgen = "Female",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)


acie_gender$feature <- factor(acie_gender$feature,
                              levels = c("candprof", "candparty_bin", "candgen", "candethnrelig", "elect", "judges", "press", "funding", "anticor"))
acie_gender$level <- factor(acie_gender$level,
                            levels = c("Anti-Corruption", "Pro-Corruption", "(Anti-Corruption)",
                                       "More Funding", "Less Funding", "(Funding)",
                                       "Free Press", "Restricted Press", "(Press)",
                                       "Independent Judges", "Politicized Judges", "(Judges)",
                                       "Fair Elections", "Unfair Elections", "(Elections)",
                                       "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "(Candidate Ethnicity-Religion)",
                                       "Man", "Woman", "(Candidate Gender)",
                                       "Incumbent Party", "Opposition Party", "(Candidate Party)",
                                       "Teacher", "Lawyer", "Doctor", "(Candidate Profession)")) 


acie_gender_plot <-
  ggplot(acie_gender, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = respgen)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 0.7), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Respondent Gender",
       x = "ACIE -- Malaysia",
       y = "") +
  scale_color_manual(values = c("black", "darkgrey")) +
  scale_y_discrete(labels = c("Anti-Corruption", "Pro-Corruption", "<b>(Anti-Corruption)</b>",
                              "More Funding", "Less Funding", "<b>(Funding)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>",
                              "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "<b>(Candidate Ethnicity-Religion)</b>",
                              "Male", "Female", "<b>(Candidate Gender)</b>",
                              "Incumbent", "Opposition", "<b>(Candidate Party)</b>",
                              "Teacher", "Lawyer", "Doctor", "<b>(Candidate Profession)</b>"))

#there's no malay christians who saw a candidate of the opposition party; can't do candidate ethnicity-religion profile
#candidate ethnicity
cj_anova(malay, selected ~ judges + elect + press + funding + anticor + candprof + candparty_bin + candgen +
           respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin, by = ~candethnicity)
#significant (p<0.0000)

malay$candethnicity <- factor(malay$candethnicity,
                              levels = c("Chinese Candidate", "Indian Candidate", "Malay Candidate"))
malay$candreligion <- factor(malay$candreligion,
                             levels = c("Muslim", "Hindu", "Christian", "Buddhist"))

acie_candethnicity <- cj(malay, selected ~ judges + elect + press + funding + anticor + candprof + candparty_bin + candgen +
                           respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin,
                         estimate = "amce", by = ~candethnicity, id = ~respondentIndex)

acie_candethnicity <- acie_candethnicity[acie_candethnicity$feature %in% c("judges", "elect", "press", "funding", "anticor", "candprof", "candparty_bin", "candgen"),]

acie_candethnicity <- add_row(acie_candethnicity,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "judges",
                       level = "(Judges)",
                       candethnicity = "Chinese Candidate",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candethnicity <- add_row(acie_candethnicity,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "elect",
                       level = "(Elections)",
                       candethnicity = "Chinese Candidate",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candethnicity <- add_row(acie_candethnicity,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "press",
                       level = "(Press)",
                       candethnicity = "Chinese Candidate",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candethnicity <- add_row(acie_candethnicity,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "funding",
                       level = "(Funding)",
                       candethnicity = "Chinese Candidate",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candethnicity <- add_row(acie_candethnicity,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "anticor",
                       level = "(Anti-Corruption)",
                       candethnicity = "Chinese Candidate",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candethnicity <- add_row(acie_candethnicity,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candprof",
                       level = "(Candidate Profession)",
                       candethnicity = "Chinese Candidate",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candethnicity <- add_row(acie_candethnicity,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candparty_bin",
                       level = "(Candidate Party)",
                       candethnicity = "Chinese Candidate",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candethnicity <- add_row(acie_candethnicity,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candgen",
                       level = "(Candidate Gender)",
                       candethnicity = "Chinese Candidate",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candethnicity$feature <- factor(acie_candethnicity$feature,
                              levels = c("candprof", "candparty_bin", "candgen", "elect", "judges", "press", "funding", "anticor"))
acie_candethnicity$level <- factor(acie_candethnicity$level,
                            levels = c("Anti-Corruption", "Pro-Corruption", "(Anti-Corruption)",
                                       "More Funding", "Less Funding", "(Funding)",
                                       "Free Press", "Restricted Press", "(Press)",
                                       "Independent Judges", "Politicized Judges", "(Judges)",
                                       "Fair Elections", "Unfair Elections", "(Elections)",
                                       "Man", "Woman", "(Candidate Gender)",
                                       "Incumbent Party", "Opposition Party", "(Candidate Party)",
                                       "Teacher", "Lawyer", "Doctor", "(Candidate Profession)")) 


acie_candethnicity_plot <-
  ggplot(acie_candethnicity, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = candethnicity)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 0.7), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Candidate Ethnicity",
       x = "ACIE -- Malaysia",
       y = "") +
  scale_color_manual(values = c("black", "darkgrey", "darkblue")) +
  scale_y_discrete(labels = c("Anti-Corruption", "Pro-Corruption", "<b>(Anti-Corruption)</b>",
                              "More Funding", "Less Funding", "<b>(Funding)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>",
                              "Male", "Female", "<b>(Candidate Gender)</b>",
                              "Incumbent", "Opposition", "<b>(Candidate Party)</b>",
                              "Teacher", "Lawyer", "Doctor", "<b>(Candidate Profession)</b>"))

#candidate religion
cj_anova(malay, selected ~ judges + elect + press + funding + anticor + candprof + candparty_bin + candgen +
           respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin, by = ~candreligion)
#significant (p<0.0000)

acie_candreligion <- cj(malay, selected ~ judges + elect + press + funding + anticor + candprof + candparty_bin + candgen +
                           respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin,
                         estimate = "amce", by = ~candreligion, id = ~respondentIndex)

acie_candreligion <- acie_candreligion[acie_candreligion$feature %in% c("judges", "elect", "press", "funding", "anticor", "candprof", "candparty_bin", "candgen"),]

acie_candreligion <- add_row(acie_candreligion,
                              outcome = "selected",
                              statistic = "amce",
                              feature = "judges",
                              level = "(Judges)",
                              candethnicity = "Chinese Candidate",
                              estimate = NA,
                              std.error = NA,
                              z = NA,
                              p = NA,
                              lower = NA,
                              upper = NA)

acie_candreligion <- add_row(acie_candreligion,
                              outcome = "selected",
                              statistic = "amce",
                              feature = "elect",
                              level = "(Elections)",
                              candethnicity = "Chinese Candidate",
                              estimate = NA,
                              std.error = NA,
                              z = NA,
                              p = NA,
                              lower = NA,
                              upper = NA)

acie_candreligion <- add_row(acie_candreligion,
                              outcome = "selected",
                              statistic = "amce",
                              feature = "press",
                              level = "(Press)",
                              candethnicity = "Chinese Candidate",
                              estimate = NA,
                              std.error = NA,
                              z = NA,
                              p = NA,
                              lower = NA,
                              upper = NA)

acie_candreligion <- add_row(acie_candreligion,
                              outcome = "selected",
                              statistic = "amce",
                              feature = "funding",
                              level = "(Funding)",
                              candethnicity = "Chinese Candidate",
                              estimate = NA,
                              std.error = NA,
                              z = NA,
                              p = NA,
                              lower = NA,
                              upper = NA)

acie_candreligion <- add_row(acie_candreligion,
                              outcome = "selected",
                              statistic = "amce",
                              feature = "anticor",
                              level = "(Anti-Corruption)",
                              candethnicity = "Chinese Candidate",
                              estimate = NA,
                              std.error = NA,
                              z = NA,
                              p = NA,
                              lower = NA,
                              upper = NA)

acie_candreligion <- add_row(acie_candreligion,
                              outcome = "selected",
                              statistic = "amce",
                              feature = "candprof",
                              level = "(Candidate Profession)",
                              candethnicity = "Chinese Candidate",
                              estimate = NA,
                              std.error = NA,
                              z = NA,
                              p = NA,
                              lower = NA,
                              upper = NA)

acie_candreligion <- add_row(acie_candreligion,
                              outcome = "selected",
                              statistic = "amce",
                              feature = "candparty_bin",
                              level = "(Candidate Party)",
                              candethnicity = "Chinese Candidate",
                              estimate = NA,
                              std.error = NA,
                              z = NA,
                              p = NA,
                              lower = NA,
                              upper = NA)

acie_candreligion <- add_row(acie_candreligion,
                              outcome = "selected",
                              statistic = "amce",
                              feature = "candgen",
                              level = "(Candidate Gender)",
                              candethnicity = "Chinese Candidate",
                              estimate = NA,
                              std.error = NA,
                              z = NA,
                              p = NA,
                              lower = NA,
                              upper = NA)

acie_candreligion$feature <- factor(acie_candreligion$feature,
                                     levels = c("candprof", "candparty_bin", "candgen", "elect", "judges", "press", "funding", "anticor"))
acie_candreligion$level <- factor(acie_candreligion$level,
                                   levels = c("Anti-Corruption", "Pro-Corruption", "(Anti-Corruption)",
                                              "More Funding", "Less Funding", "(Funding)",
                                              "Free Press", "Restricted Press", "(Press)",
                                              "Independent Judges", "Politicized Judges", "(Judges)",
                                              "Fair Elections", "Unfair Elections", "(Elections)",
                                              "Man", "Woman", "(Candidate Gender)",
                                              "Incumbent Party", "Opposition Party", "(Candidate Party)",
                                              "Teacher", "Lawyer", "Doctor", "(Candidate Profession)")) 


acie_candreligion_plot <-
  ggplot(acie_candreligion, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = candreligion)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 0.7), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Candidate Ethnicity",
       x = "ACIE -- Malaysia",
       y = "") +
  scale_color_manual(values = c("black", "darkgrey", "darkblue", "darkgreen")) +
  scale_y_discrete(labels = c("Anti-Corruption", "Pro-Corruption", "<b>(Anti-Corruption)</b>",
                              "More Funding", "Less Funding", "<b>(Funding)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>",
                              "Male", "Female", "<b>(Candidate Gender)</b>",
                              "Incumbent", "Opposition", "<b>(Candidate Party)</b>",
                              "Teacher", "Lawyer", "Doctor", "<b>(Candidate Profession)</b>"))


#candidate gender
cj_anova(malay, selected ~ judges + elect + press + funding + anticor + candprof + candparty_bin + candethnrelig +
           respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin, by = ~candgen)
#significant (p=0.02638)

acie_candgen <- cj(malay, selected ~ judges + elect + press + funding + anticor + candprof + candparty_bin + candethnrelig +
                    respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin,
                  estimate = "amce", by = ~candgen, id = ~respondentIndex)
acie_candgen <- acie_candgen[acie_candgen$feature %in% c("judges", "elect", "press", "funding", "anticor", "candprof", "candparty_bin", "candethnrelig"),]

acie_candgen <- add_row(acie_candgen,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "judges",
                       level = "(Judges)",
                       candgen = "Woman",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candgen <- add_row(acie_candgen,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "elect",
                       level = "(Elections)",
                       candgen = "Woman",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candgen <- add_row(acie_candgen,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "press",
                       level = "(Press)",
                       candgen = "Woman",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candgen <- add_row(acie_candgen,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "funding",
                       level = "(Funding)",
                       candgen = "Woman",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candgen <- add_row(acie_candgen,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "anticor",
                       level = "(Anti-Corruption)",
                       candgen = "Woman",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candgen <- add_row(acie_candgen,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candprof",
                       level = "(Candidate Profession)",
                       candgen = "Woman",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candgen <- add_row(acie_candgen,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candparty_bin",
                       level = "(Candidate Party)",
                       candgen = "Woman",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candgen <- add_row(acie_candgen,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candgen",
                       level = "(Candidate Gender)",
                       candgen = "Woman",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candgen <- add_row(acie_candgen,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candethnrelig",
                       level = "(Candidate Ethnicity-Religion)",
                       candgen = "Woman",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)


acie_candgen$feature <- factor(acie_candgen$feature,
                              levels = c("candprof", "candparty_bin", "candethnrelig", "elect", "judges", "press", "funding", "anticor"))
acie_candgen$level <- factor(acie_candgen$level,
                            levels = c("Anti-Corruption", "Pro-Corruption", "(Anti-Corruption)",
                                       "More Funding", "Less Funding", "(Funding)",
                                       "Free Press", "Restricted Press", "(Press)",
                                       "Independent Judges", "Politicized Judges", "(Judges)",
                                       "Fair Elections", "Unfair Elections", "(Elections)",
                                       "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "(Candidate Ethnicity-Religion)",
                                       "Incumbent Party", "Opposition Party", "(Candidate Party)",
                                       "Teacher", "Lawyer", "Doctor", "(Candidate Profession)")) 


acie_candgen_plot <-
  ggplot(acie_gender, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = respgen)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 0.7), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Candidate Gender",
       x = "ACIE -- Malaysia",
       y = "") +
  scale_color_manual(values = c("black", "darkgrey")) +
  scale_y_discrete(labels = c("Anti-Corruption", "Pro-Corruption", "<b>(Anti-Corruption)</b>",
                              "More Funding", "Less Funding", "<b>(Funding)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>",
                              "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "<b>(Candidate Ethnicity-Religion)</b>",
                              "Male", "Female", "<b>(Candidate Gender)</b>",
                              "Incumbent", "Opposition", "<b>(Candidate Party)</b>",
                              "Teacher", "Lawyer", "Doctor", "<b>(Candidate Profession)</b>"))

#candidate profession
cj_anova(malay, selected ~ judges + elect + press + funding + anticor + candparty_bin + candgen + candethnrelig +
           respage_bin + respethnicity + respliving + respeduc_bin + respincome_bin, by = ~candprof)
#not significant (p=0.3993)

acie_candprof <- cj(malay, selected ~ judges + elect + press + funding + anticor + candparty_bin + candgen + candethnrelig +
                    respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin,
                  estimate = "amce", by = ~candprof, id = ~respondentIndex)
acie_candprof <- acie_candprof[acie_candprof$feature %in% c("judges", "elect", "press", "funding", "anticor", "candparty_bin", "candgen", "candethnrelig"),]

acie_candprof <- add_row(acie_candprof,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "judges",
                       level = "(Judges)",
                       candprof = "Doctor",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candprof <- add_row(acie_candprof,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "elect",
                       level = "(Elections)",
                       candprof = "Doctor",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candprof <- add_row(acie_candprof,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "press",
                       level = "(Press)",
                       candprof = "Doctor",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candprof <- add_row(acie_candprof,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "funding",
                       level = "(Funding)",
                       candprof = "Doctor",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candprof <- add_row(acie_candprof,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "anticor",
                       level = "(Anti-Corruption)",
                       candprof = "Doctor",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candprof <- add_row(acie_candprof,
                         outcome = "selected",
                         statistic = "amce",
                         feature = "candparty_bin",
                         level = "(Candidate Ethnicity-Religion)",
                         candprof = "Doctor",
                         estimate = NA,
                         std.error = NA,
                         z = NA,
                         p = NA,
                         lower = NA,
                         upper = NA)

acie_candprof <- add_row(acie_candprof,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candparty_bin",
                       level = "(Candidate Party)",
                       candprof = "Doctor",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candprof <- add_row(acie_candprof,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candgen",
                       level = "(Candidate Gender)",
                       candprof = "Doctor",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)



acie_candprof$feature <- factor(acie_candprof$feature,
                              levels = c("candparty_bin", "candgen", "candethnrelig", "elect", "judges", "press", "funding", "anticor"))
acie_candprof$level <- factor(acie_candprof$level,
                            levels = c("Anti-Corruption", "Pro-Corruption", "(Anti-Corruption)",
                                       "More Funding", "Less Funding", "(Funding)",
                                       "Free Press", "Restricted Press", "(Press)",
                                       "Independent Judges", "Politicized Judges", "(Judges)",
                                       "Fair Elections", "Unfair Elections", "(Elections)",
                                       "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "(Candidate Ethnicity-Religion)",
                                       "Man", "Woman", "(Candidate Gender)",
                                       "Incumbent Party", "Opposition Party", "(Candidate Party)"))
                                       

acie_candprof_plot <-
  ggplot(acie_candprof, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = candprof)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 0.7), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Candidate Profession",
       x = "ACIE -- Malaysia",
       y = "") +
  scale_color_manual(values = c("black", "darkgrey", "darkblue")) +
  scale_y_discrete(labels = c("Anti-Corruption", "Pro-Corruption", "<b>(Anti-Corruption)</b>",
                              "More Funding", "Less Funding", "<b>(Funding)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>",
                              "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "<b>(Candidate Ethnicity-Religion)</b>",
                              "Male", "Female", "<b>(Candidate Gender)</b>",
                              "Incumbent", "Opposition", "<b>(Candidate Party)</b>"))
                              
#incumbent party alliance: Democratic Action Party (DAP), People's Justice Party (PKR), United Malays National Organization (UMNO) ?
#might include Malaysian Chinese Associaiton (MCA) and Malaysian Indian Congress (MIC)

#candidate party
cj_anova(malay, selected ~ judges + elect + press + funding + anticor + candprof + candgen + candethnrelig +
           respage_bin + respethnicity + respliving + respeduc_bin + respincome_bin, by = ~candparty_bin)
#significant (p<0.0000)

acie_candparty <- cj(malay, selected ~ judges + elect + press + funding + anticor + candprof + candgen + candethnrelig +
                    respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin,
                  estimate = "amce", by = ~candparty_bin, id = ~respondentIndex)
acie_candparty <- acie_candparty[acie_candparty$feature %in% c("judges", "elect", "press", "funding", "anticor", "candprof", "candgen", "candethnrelig"),]

acie_candparty <- add_row(acie_candparty,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "judges",
                       level = "(Judges)",
                       candparty_bin = "Opposition Party",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candparty <- add_row(acie_candparty,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "elect",
                       level = "(Elections)",
                       candparty_bin = "Opposition Party",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candparty <- add_row(acie_candparty,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "press",
                       level = "(Press)",
                       candparty_bin = "Opposition Party",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candparty <- add_row(acie_candparty,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "funding",
                       level = "(Funding)",
                       candparty_bin = "Opposition Party",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candparty <- add_row(acie_candparty,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "anticor",
                       level = "(Anti-Corruption)",
                       candparty_bin = "Opposition Party",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candparty <- add_row(acie_candparty,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candprof",
                       level = "(Candidate Profession)",
                       candparty_bin = "Opposition Party",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candparty <- add_row(acie_candparty,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candgen",
                       level = "(Candidate Gender)",
                       candparty_bin = "Opposition Party",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_candparty <- add_row(acie_candparty,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candethnrelig",
                       level = "(Candidate Ethnicity-Religion)",
                       candparty_bin = "Opposition Party",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)


acie_candparty$feature <- factor(acie_candparty$feature,
                              levels = c("candprof", "candgen", "candethnrelig", "elect", "judges", "press", "funding", "anticor"))
acie_candparty$level <- factor(acie_candparty$level,
                            levels = c("Anti-Corruption", "Pro-Corruption", "(Anti-Corruption)",
                                       "More Funding", "Less Funding", "(Funding)",
                                       "Free Press", "Restricted Press", "(Press)",
                                       "Independent Judges", "Politicized Judges", "(Judges)",
                                       "Fair Elections", "Unfair Elections", "(Elections)",
                                       "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "(Candidate Ethnicity-Religion)",
                                       "Man", "Woman", "(Candidate Gender)",
                                       "Teacher", "Lawyer", "Doctor", "(Candidate Profession)")) 


acie_candparty_plot <-
  ggplot(acie_candparty, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = candparty_bin)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 0.7), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Candidate Party",
       x = "ACIE -- Malaysia",
       y = "") +
  scale_color_manual(values = c("black", "darkgrey")) +
  scale_y_discrete(labels = c("Anti-Corruption", "Pro-Corruption", "<b>(Anti-Corruption)</b>",
                              "More Funding", "Less Funding", "<b>(Funding)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>",
                              "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "<b>(Candidate Ethnicity-Religion)</b>",
                              "Male", "Female", "<b>(Candidate Gender)</b>",
                              "Teacher", "Lawyer", "Doctor", "<b>(Candidate Profession)</b>"))

#judges
cj_anova(malay, selected ~ elect + press + funding + anticor + candprof + candparty_bin + candgen + candethnrelig +
           respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin, by = ~judges)
#significant (p<0.0000)

acie_judges <- cj(malay, selected ~ elect + press + funding + anticor + candprof + candparty_bin + candgen + candethnrelig +
                    respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin,
                  estimate = "amce", by = ~judges, id = ~respondentIndex)
acie_judges <- acie_judges[acie_judges$feature %in% c("elect", "press", "funding", "anticor", "candprof", "candparty_bin", "candgen", "candethnrelig"),]

acie_judges <- add_row(acie_judges,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "elect",
                       level = "(Elections)",
                       judges = "Independent Judges",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_judges <- add_row(acie_judges,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "press",
                       level = "(Press)",
                       judges = "Independent Judges",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_judges <- add_row(acie_judges,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "funding",
                       level = "(Funding)",
                       judges = "Independent Judges",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_judges <- add_row(acie_judges,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "anticor",
                       level = "(Anti-Corruption)",
                       judges = "Independent Judges",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_judges <- add_row(acie_judges,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candprof",
                       level = "(Candidate Profession)",
                       judges = "Independent Judges",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_judges <- add_row(acie_judges,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candparty_bin",
                       level = "(Candidate Party)",
                       judges = "Independent Judges",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_judges <- add_row(acie_judges,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candgen",
                       level = "(Candidate Gender)",
                       judges = "Independent Judges",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_judges <- add_row(acie_judges,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candethnrelig",
                       level = "(Candidate Ethnicity-Religion)",
                       judges = "Independent Judges",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)


acie_judges$feature <- factor(acie_judges$feature,
                              levels = c("candprof", "candparty_bin", "candgen", "candethnrelig", "elect", "judges", "press", "funding", "anticor"))
acie_judges$level <- factor(acie_judges$level,
                            levels = c("Anti-Corruption", "Pro-Corruption", "(Anti-Corruption)",
                                       "More Funding", "Less Funding", "(Funding)",
                                       "Free Press", "Restricted Press", "(Press)",
                                       "Fair Elections", "Unfair Elections", "(Elections)",
                                       "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "(Candidate Ethnicity-Religion)",
                                       "Man", "Woman", "(Candidate Gender)",
                                       "Incumbent Party", "Opposition Party", "(Candidate Party)",
                                       "Teacher", "Lawyer", "Doctor", "(Candidate Profession)")) 


acie_judges_plot <-
  ggplot(acie_judges, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = judges)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 0.7), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Judges Position",
       x = "ACIE -- Malaysia",
       y = "") +
  scale_color_manual(values = c("black", "darkgrey")) +
  scale_y_discrete(labels = c("Anti-Corruption", "Pro-Corruption", "<b>(Anti-Corruption)</b>",
                              "More Funding", "Less Funding", "<b>(Funding)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>",
                              "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "<b>(Candidate Ethnicity-Religion)</b>",
                              "Male", "Female", "<b>(Candidate Gender)</b>",
                              "Incumbent", "Opposition", "<b>(Candidate Party)</b>",
                              "Teacher", "Lawyer", "Doctor", "<b>(Candidate Profession)</b>"))

#Election
cj_anova(malay, selected ~ judges + press + funding + anticor + candprof + candparty_bin + candgen + candethnrelig +
           respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin, by = ~elect)
#not significant (p=0.5698)

acie_elect <- cj(malay, selected ~ judges + press + funding + anticor + candprof + candparty_bin + candgen + candethnrelig +
                    respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin,
                  estimate = "amce", by = ~elect, id = ~respondentIndex)
acie_elect <- acie_elect[acie_elect$feature %in% c("judges", "press", "funding", "anticor", "candprof", "candparty_bin", "candgen", "candethnrelig"),]

acie_elect <- add_row(acie_elect,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "judges",
                       level = "(Judges)",
                       elect = "Fair Elections",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_elect <- add_row(acie_elect,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "press",
                       level = "(Press)",
                       elect = "Fair Elections",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_elect <- add_row(acie_elect,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "funding",
                       level = "(Funding)",
                       elect = "Fair Elections",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_elect <- add_row(acie_elect,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "anticor",
                       level = "(Anti-Corruption)",
                       elect = "Fair Elections",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_elect <- add_row(acie_elect,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candprof",
                       level = "(Candidate Profession)",
                       elect = "Fair Elections",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_elect <- add_row(acie_elect,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candparty_bin",
                       level = "(Candidate Party)",
                       elect = "Fair Elections",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_elect <- add_row(acie_elect,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candgen",
                       level = "(Candidate Gender)",
                       elect = "Fair Elections",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_elect <- add_row(acie_elect,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candethnrelig",
                       level = "(Candidate Ethnicity-Religion)",
                       elect = "Fair Elections",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)


acie_elect$feature <- factor(acie_elect$feature,
                              levels = c("candprof", "candparty_bin", "candgen", "candethnrelig", "judges", "press", "funding", "anticor"))
acie_elect$level <- factor(acie_elect$level,
                            levels = c("Anti-Corruption", "Pro-Corruption", "(Anti-Corruption)",
                                       "More Funding", "Less Funding", "(Funding)",
                                       "Free Press", "Restricted Press", "(Press)",
                                       "Independent Judges", "Politicized Judges", "(Judges)",
                                       "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "(Candidate Ethnicity-Religion)",
                                       "Man", "Woman", "(Candidate Gender)",
                                       "Incumbent Party", "Opposition Party", "(Candidate Party)",
                                       "Teacher", "Lawyer", "Doctor", "(Candidate Profession)")) 


acie_elect_plot <-
  ggplot(acie_elect, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = elect)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 0.7), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Elections Position",
       x = "ACIE -- Malaysia",
       y = "") +
  scale_color_manual(values = c("black", "darkgrey")) +
  scale_y_discrete(labels = c("Anti-Corruption", "Pro-Corruption", "<b>(Anti-Corruption)</b>",
                              "More Funding", "Less Funding", "<b>(Funding)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "(Candidate Ethnicity-Religion)",
                              "Male", "Female", "<b>(Candidate Gender)</b>",
                              "Incumbent", "Opposition", "<b>(Candidate Party)</b>",
                              "Teacher", "Lawyer", "Doctor", "<b>(Candidate Profession)</b>"))

#Press
cj_anova(malay, selected ~ judges + elect + funding + anticor + candprof + candparty_bin + candgen + candethnrelig +
           respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin, by = ~press)
#significant (p=0.02479)

acie_press <- cj(malay, selected ~ judges + elect + funding + anticor + candprof + candparty_bin + candgen + candethnrelig +
                    respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin,
                  estimate = "amce", by = ~press, id = ~respondentIndex)
acie_press <- acie_press[acie_press$feature %in% c("judges", "elect", "funding", "anticor", "candprof", "candparty_bin", "candgen", "candethnrelig"),]

acie_press <- add_row(acie_press,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "judges",
                       level = "(Judges)",
                       press = "Free Press",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_press <- add_row(acie_press,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "elect",
                       level = "(Elections)",
                       press = "Free Press",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_press <- add_row(acie_press,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "funding",
                       level = "(Funding)",
                       press = "Free Press",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_press <- add_row(acie_press,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "anticor",
                       level = "(Anti-Corruption)",
                       press = "Free Press",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_press <- add_row(acie_press,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candprof",
                       level = "(Candidate Profession)",
                       press = "Free Press",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_press <- add_row(acie_press,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candparty_bin",
                       level = "(Candidate Party)",
                       press = "Free Press",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_press <- add_row(acie_press,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candgen",
                       level = "(Candidate Gender)",
                       press = "Free Press",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_press <- add_row(acie_press,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candethnrelig",
                       level = "(Candidate Ethnicity-Religion)",
                       press = "Free Press",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)


acie_press$feature <- factor(acie_press$feature,
                              levels = c("candprof", "candparty_bin", "candgen", "candethnrelig", "elect", "judges", "funding", "anticor"))
acie_press$level <- factor(acie_press$level,
                            levels = c("Anti-Corruption", "Pro-Corruption", "(Anti-Corruption)",
                                       "More Funding", "Less Funding", "(Funding)",
                                       "Independent Judges", "Politicized Judges", "(Judges)",
                                       "Fair Elections", "Unfair Elections", "(Elections)",
                                       "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "(Candidate Ethnicity-Religion)",
                                       "Man", "Woman", "(Candidate Gender)",
                                       "Incumbent Party", "Opposition Party", "(Candidate Party)",
                                       "Teacher", "Lawyer", "Doctor", "(Candidate Profession)")) 


acie_press_plot <-
  ggplot(acie_press, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = press)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 0.7), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Press Position",
       x = "ACIE -- Malaysia",
       y = "") +
  scale_color_manual(values = c("black", "darkgrey")) +
  scale_y_discrete(labels = c("Anti-Corruption", "Pro-Corruption", "<b>(Anti-Corruption)</b>",
                              "More Funding", "Less Funding", "<b>(Funding)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>",
                              "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "<b>(Candidate Ethnicity-Religion)</b>",
                              "Male", "Female", "<b>(Candidate Gender)</b>",
                              "Incumbent", "Opposition", "<b>(Candidate Party)</b>",
                              "Teacher", "Lawyer", "Doctor", "<b>(Candidate Profession)</b>"))

#Funding
cj_anova(malay, selected ~ judges + elect + press + anticor + candprof + candparty_bin + candgen + candethnrelig +
           respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin, by = ~funding)
#significant (p<0.0000)

acie_funding <- cj(malay, selected ~ judges + elect + press + anticor + candprof + candparty_bin + candgen + candethnrelig +
                    respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin,
                  estimate = "amce", by = ~funding, id = ~respondentIndex)
acie_funding <- acie_funding[acie_funding$feature %in% c("judges", "elect", "press", "anticor", "candprof", "candparty_bin", "candgen", "candethnrelig"),]

acie_funding <- add_row(acie_funding,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "judges",
                       level = "(Judges)",
                       funding = "More Funding",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_funding <- add_row(acie_funding,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "elect",
                       level = "(Elections)",
                       funding = "More Funding",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_funding <- add_row(acie_funding,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "press",
                       level = "(Press)",
                       funding = "More Funding",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_funding <- add_row(acie_funding,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "anticor",
                       level = "(Anti-Corruption)",
                       funding = "More Funding",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_funding <- add_row(acie_funding,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candprof",
                       level = "(Candidate Profession)",
                       funding = "More Funding",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_funding <- add_row(acie_funding,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candparty_bin",
                       level = "(Candidate Party)",
                       funding = "More Funding",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_funding <- add_row(acie_funding,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candgen",
                       level = "(Candidate Gender)",
                       funding = "More Funding",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_funding <- add_row(acie_funding,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candethnrelig",
                       level = "(Candidate Ethnicity-Religion)",
                       funding = "More Funding",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)


acie_funding$feature <- factor(acie_funding$feature,
                              levels = c("candprof", "candparty_bin", "candgen", "candethnrelig", "elect", "judges", "press", "anticor"))
acie_funding$level <- factor(acie_funding$level,
                            levels = c("Anti-Corruption", "Pro-Corruption", "(Anti-Corruption)",
                                       "Free Press", "Restricted Press", "(Press)",
                                       "Independent Judges", "Politicized Judges", "(Judges)",
                                       "Fair Elections", "Unfair Elections", "(Elections)",
                                       "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "(Candidate Ethnicity-Religion)",
                                       "Man", "Woman", "(Candidate Gender)",
                                       "Incumbent Party", "Opposition Party", "(Candidate Party)",
                                       "Teacher", "Lawyer", "Doctor", "(Candidate Profession)")) 


acie_funding_plot <-
  ggplot(acie_funding, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = funding)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 0.7), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Funding Position",
       x = "ACIE -- Malaysia",
       y = "") +
  scale_color_manual(values = c("black", "darkgrey")) +
  scale_y_discrete(labels = c("Anti-Corruption", "Pro-Corruption", "<b>(Anti-Corruption)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>",
                              "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "(Candidate Ethnicity-Religion)",
                              "Male", "Female", "<b>(Candidate Gender)</b>",
                              "Incumbent", "Opposition", "<b>(Candidate Party)</b>",
                              "Teacher", "Lawyer", "Doctor", "<b>(Candidate Profession)</b>"))

#Anti-corruption
cj_anova(malay, selected ~ judges + elect + press + funding + candprof + candparty_bin + candgen + candethnrelig +
           respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin, by = ~anticor)
#significant (p<0.0000)

acie_anticor <- cj(malay, selected ~ judges + elect + press + funding + candprof + candparty_bin + candgen + candethnrelig +
                    respage_bin + respgen + respethnicity + respliving + respeduc_bin + respincome_bin,
                  estimate = "amce", by = ~anticor, id = ~respondentIndex)
acie_anticor <- acie_anticor[acie_anticor$feature %in% c("judges", "elect", "press", "funding", "candprof", "candparty_bin", "candgen", "candethnrelig"),]

acie_anticor <- add_row(acie_anticor,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "judges",
                       level = "(Judges)",
                       anticor = "Anti-Corruption",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_anticor <- add_row(acie_anticor,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "elect",
                       level = "(Elections)",
                       anticor = "Anti-Corruption",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_anticor <- add_row(acie_anticor,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "press",
                       level = "(Press)",
                       anticor = "Anti-Corruption",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_anticor <- add_row(acie_anticor,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "funding",
                       level = "(Funding)",
                       anticor = "Anti-Corruption",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_anticor <- add_row(acie_anticor,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candprof",
                       level = "(Candidate Profession)",
                       anticor = "Anti-Corruption",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_anticor <- add_row(acie_anticor,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candparty_bin",
                       level = "(Candidate Party)",
                       anticor = "Anti-Corruption",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_anticor <- add_row(acie_anticor,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candgen",
                       level = "(Candidate Gender)",
                       anticor = "Anti-Corruption",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_anticor <- add_row(acie_anticor,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candethnrelig",
                       level = "(Candidate Ethnicity-Religion)",
                       anticor = "Anti-Corruption",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)


acie_anticor$feature <- factor(acie_anticor$feature,
                              levels = c("candprof", "candparty_bin", "candgen", "candethnrelig", "elect", "judges", "press", "funding"))
acie_anticor$level <- factor(acie_anticor$level,
                            levels = c("More Funding", "Less Funding", "(Funding)",
                                       "Free Press", "Restricted Press", "(Press)",
                                       "Independent Judges", "Politicized Judges", "(Judges)",
                                       "Fair Elections", "Unfair Elections", "(Elections)",
                                       "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "(Candidate Ethnicity-Religion)",
                                       "Man", "Woman", "(Candidate Gender)",
                                       "Incumbent Party", "Opposition Party", "(Candidate Party)",
                                       "Teacher", "Lawyer", "Doctor", "(Candidate Profession)")) 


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
  labs(color = "Corruption Position",
       x = "ACIE -- Malaysia",
       y = "") +
  scale_color_manual(values = c("black", "darkgrey")) +
  scale_y_discrete(labels = c("More Funding", "Less Funding", "<b>(Funding)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>",
                              "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "(Candidate Ethnicity-Religion)",
                              "Male", "Female", "<b>(Candidate Gender)</b>",
                              "Incumbent", "Opposition", "<b>(Candidate Party)</b>",
                              "Teacher", "Lawyer", "Doctor", "<b>(Candidate Profession)</b>"))

#Respondent Ethnicity
cj_anova(malay, selected ~ judges + elect + press + funding + anticor + candprof + candparty_bin + candgen + candethnrelig +
           respage_bin + respgen + respliving + respeduc_bin + respincome_bin, by = ~respethnicity)
#significant (p<0.0000)

acie_ethnicity <- cj(malay, selected ~ judges + elect + press + funding + anticor + candprof + candparty_bin + candgen + candethnrelig +
                    respage_bin + respgen + respliving + respeduc_bin + respincome_bin,
                  estimate = "amce", by = ~respethnicity, id = ~respondentIndex)
acie_ethnicity <- acie_ethnicity[acie_ethnicity$feature %in% c("judges", "elect", "press", "funding", "anticor", "candprof", "candparty_bin", "candgen", "candethnrelig"),]

acie_ethnicity <- add_row(acie_ethnicity,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "judges",
                       level = "(Judges)",
                       respethnicity = "Chinese",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_ethnicity <- add_row(acie_ethnicity,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "elect",
                       level = "(Elections)",
                       respethnicity = "Chinese",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_ethnicity <- add_row(acie_ethnicity,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "press",
                       level = "(Press)",
                       respethnicity = "Chinese",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_ethnicity <- add_row(acie_ethnicity,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "funding",
                       level = "(Funding)",
                       respethnicity = "Chinese",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_ethnicity <- add_row(acie_ethnicity,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "anticor",
                       level = "(Anti-Corruption)",
                       respethnicity = "Chinese",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_ethnicity <- add_row(acie_ethnicity,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candprof",
                       level = "(Candidate Profession)",
                       respethnicity = "Chinese",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_ethnicity <- add_row(acie_ethnicity,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candparty_bin",
                       level = "(Candidate Party)",
                       respethnicity = "Chinese",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_ethnicity <- add_row(acie_ethnicity,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candgen",
                       level = "(Candidate Gender)",
                       respethnicity = "Chinese",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)

acie_ethnicity <- add_row(acie_ethnicity,
                       outcome = "selected",
                       statistic = "amce",
                       feature = "candethnrelig",
                       level = "(Candidate Ethnicity-Religion)",
                       respethnicity = "Chinese",
                       estimate = NA,
                       std.error = NA,
                       z = NA,
                       p = NA,
                       lower = NA,
                       upper = NA)


acie_ethnicity$feature <- factor(acie_ethnicity$feature,
                              levels = c("candprof", "candparty_bin", "candgen", "candethnrelig", "elect", "judges", "press", "funding", "anticor"))
acie_ethnicity$level <- factor(acie_ethnicity$level,
                            levels = c("Anti-Corruption", "Pro-Corruption", "(Anti-Corruption)",
                                       "More Funding", "Less Funding", "(Funding)",
                                       "Free Press", "Restricted Press", "(Press)",
                                       "Independent Judges", "Politicized Judges", "(Judges)",
                                       "Fair Elections", "Unfair Elections", "(Elections)",
                                       "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "(Candidate Ethnicity-Religion)",
                                       "Man", "Woman", "(Candidate Gender)",
                                       "Incumbent Party", "Opposition Party", "(Candidate Party)",
                                       "Teacher", "Lawyer", "Doctor", "(Candidate Profession)")) 


acie_ethnicity_plot <-
  ggplot(acie_ethnicity, aes(y = level, x = estimate, xmin = lower, xmax = upper, color = respethnicity)) +
  geom_vline(aes(xintercept = 0), linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 0.7), size = 0.4) +
  theme_bw() +
  theme(axis.text = element_text(color = "black"),
        axis.title = element_text(color = "black"),
        plot.title = element_text(size = 9, hjust = 0.5),
        panel.grid = element_line(color = "#f1f1f1"),
        axis.text.y = ggtext::element_markdown()) +
  labs(color = "Respondent Ethnicity",
       x = "ACIE -- Malaysia",
       y = "") +
  scale_color_manual(values = c("black", "darkgrey", "darkblue")) +
  scale_y_discrete(labels = c("Anti-Corruption", "Pro-Corruption", "<b>(Anti-Corruption)</b>",
                              "More Funding", "Less Funding", "<b>(Funding)</b>",
                              "Free Press", "Restricted Press", "<b>(Press)</b>",
                              "Independent Judges", "Politicized Judges", "<b>(Judges)</b>",
                              "Fair Elections", "Unfair Elections", "<b>(Elections)</b>",
                              "Malay Christian", "Malay Muslim", "Indian Christian", "Indian Hindu", "Chinese Christian", "Chinese Buddhist", "(Candidate Ethnicity-Religion)",
                              "Male", "Female", "<b>(Candidate Gender)</b>",
                              "Incumbent", "Opposition", "<b>(Candidate Party)</b>",
                              "Teacher", "Lawyer", "Doctor", "<b>(Candidate Profession)</b>"))

