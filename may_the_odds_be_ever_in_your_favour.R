---
title: "May The Odds Be Ever In Your Favour"
date: "2026-12-11"
output: html_document
---
# Packages
library(stringr)
library(tidyverse)
library(car)
library(emmeans)
library(lme4)
library(lmerTest) #linear mixed effect model (within subjects)

data=read.csv("participant_data.csv")
data$subject = paste0("Subject_", seq_len(nrow(data))) 

#Age information
age=as.integer(data$Q1)
  mean(age)
  range(age)
  IQR(age)
  summary(age)

#Cleaning Country data
country=data$Q2
toupper(country)
country=toupper(country)
str_trim(country)
country=str_trim(country)
str_replace_all(country,"ENGLAND|UK","UNITED KINGDOM")
country=str_replace_all(country,"ENGLAND|UK","UNITED KINGDOM")
table(country) #Country output

data = data %>%
  mutate(Q2 = str_replace_all(str_trim(toupper(Q2)), "ENGLAND|UK","UNITED KINGDOM"),
         continent = ifelse(Q2 %in% c("SINGAPORE", "MALAYSIA", "INDIA", "INDONESIA", "QATAR"), "Asia", "Non-Asia"))

#Education information
education=data$Q3
table(education)

#Language information
language=data%>%
  select(c("Q4_1_TEXT","Q4_2_TEXT","Q4_3_TEXT","Q4_4_TEXT","Q4_5_TEXT","Q4_6_TEXT"))
language=data.frame(sapply(language,function(x) toupper(str_trim(x))))
language[language == ""] = NA
language[language=="CHINESE"]="MANDARIN CHINESE"
language[language=="MANDARIN"]="MANDARIN CHINESE"
language[language=="TAGALOG/FILIPINO"]="TAGALOG"
language[language=="DOES CANTONESE COUNT"]="CANTONESE"
language[language=="FRANCE"]="FRENCH"
language[language=="BAHASA MELAYU"]="MALAY"
language[language=="HOKKIEN CHINESE"]="HOKKIEN"
language[language=="SINGAPORE HOKKIEN"]="HOKKIEN"
unique(unlist(language)) #to see every entry once


language_rank=data%>% #to see language rank of participants
  select(Q5_1,Q5_2,Q5_3,Q5_4,Q5_5,Q5_6) 
language_rank = language_rank%>%
  mutate(across(everything(), ~ as.numeric(na_if(as.character(.x), ""))))
language$ranked_language = language %>%
  mutate(row = row_number()) %>%
  pivot_longer(cols = Q4_1_TEXT:Q4_6_TEXT, values_to = "language") %>%
  left_join(language_rank %>%
      mutate(row = row_number()) %>%
      pivot_longer(cols = Q5_1:Q5_6, values_to = "rank"),
  by = c("row", "name")
) %>%
  filter(!is.na(language)) %>%
  arrange(row, rank) %>%
  summarise(
    ranking = paste(language, collapse = ", "), .by = row) %>%
  pull(ranking)


#t-test:
no_context = data[, 17:24] #saving data no context
colnames(data)

problikely = data %>% 
  select(grep("no_(likely|probable)", colnames(data))) %>%
  mutate(no_likely_1 = as.numeric(no_likely_1), 
         no_probable_1 = as.numeric(no_probable_1))
t.test(problikely$no_likely_1, problikely$no_probable_1, paired = TRUE) #probable and likely pair

likelyreal = data %>%
  select(grep("no_(likely|realistic)", colnames(data))) %>%
  mutate(no_likely_1 = as.numeric(no_likely_1), 
         no_realistic_1 = as.numeric(no_realistic_1))
t.test(likelyreal$no_likely_1, likelyreal$no_realistic_1, paired = TRUE) #likely and realistic possibility pair
 
highunlikelyremote = data %>%
  select(grep("no_(remote|highlyunlikely)", colnames(data))) %>%
  mutate(no_remote_1 = as.numeric(no_remote_1), 
         no_highlyunlikely_1 = as.numeric(no_highlyunlikely_1))
t.test(highunlikelyremote$no_remote_1, highunlikelyremote$no_highlyunlikely_1, paired = TRUE) #highly unlikley and remote chance pair


#ancova
data_ancova = data %>%
  select(Q1, grep("(.*)_1", colnames(data), value = TRUE), subject, continent, Q3)
data_ancova = data_ancova[, c(1, 4:ncol(data_ancova))] %>%
  pivot_longer(
    cols = -c(Q1, continent, Q3, subject),
    names_to = c("context", "word"),
    names_pattern = "(.*)_(.*)_1",
    values_to = "probability") %>%
  rename(age = Q1, education = Q3) %>%
  mutate(word = ifelse(word == "remotee", "remote",
                       ifelse(word == "remotechance", "remote", word))) %>%
  mutate(age = as.numeric(age),
         age_centered = age - mean(age),
         probability = as.numeric(probability),
         context = factor(context, levels = c("no", "low", "mod", "high")), 
         word = factor(word, levels = c("remote", "highlyunlikely", "unlikely", "realistic", 
                                        "likely", "probable", "highlylikely", "almost")),
         continent = factor(continent, levels = c("Asia", "Non-Asia")),
         education = factor(education, levels = c("Bachelor's Degree", "Master's Degree", "Doctorate", "High school graduate or equivalent")))

ancova_model = lm(probability ~ context + word + age_centered + continent + education, data = data_ancova) 
ancova_result = anova(ancova_model)
ancova_result_summary = summary(ancova_model)
show(ancova_result)


#emmeans
emmeans(ancova_model, pairwise ~ word)
emm = emmeans(ancova_model, ~ context * word)
plot(emm)
emmeans_df = data.frame(emm)

emmean_plot = ggplot(emmeans_df, aes(x = emmean, y = interaction(context, word, sep = " - "), shape = context)) +
  geom_rect(aes(
    xmin = lower.CL, xmax = upper.CL,
    ymin = as.numeric(interaction(context, word)) - 0.25, ymax = as.numeric(interaction(context, word)) + 0.25,
    fill = word
  ), alpha = 0.5, inherit.aes = FALSE) +
  geom_point(size = 2) +
  xlab("Numerical Probability") + ylab("Context × Probability Word") + 
  labs(
    shape = "Context",
    fill = "Probability Word"
  ) +
  scale_x_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 10)
  ) + 
  scale_shape_manual(
    values = c("no" = 1, "low" = 16, "mod" = 17, "high" = 15),
    breaks = c("high", "mod", "low", "no"),
    labels = c("High-stakes", "Moderate-stakes", "Low-stakes", "No context")
  ) + 
  scale_fill_discrete(
    name = "Probability Word",
    labels = c(
      "Almost certain",
      "Highly likely",
      "Probable",
      "Likely",
      "Realistic possibility",
      "Unlikely",
      "Highly unlikely",
      "Remote chance"
    ),
    breaks = c("almost", "highlylikely", "probable",
               "likely", "realistic", "unlikely",
               "highlyunlikely", "remote"
    )
  )

# ggsave("emmeans plot graph.png", emmean_plot)

#multiple logistic regression
yes_no_colnames = names(data)[!grepl("(_1$|\\.1$)", names(data))]
yes_no_colnames = yes_no_colnames[16:length(yes_no_colnames)]

decision_data = data %>%
  select(Q1, Q3, yes_no_colnames) %>%
  pivot_longer(
    cols = -c(Q1, Q3, continent, subject),
    names_to = c("context", "word"),
    names_pattern = "(.*)_(.*)",
    values_to = "decision") %>%
  rename(age = Q1, education = Q3) %>%
  mutate(word = ifelse(word == "remotee", "remote",
                       ifelse(word == "remotechance", "remote", word))) %>%
  mutate(age = as.numeric(age),
         age_centered = age - mean(age),
         context = factor(context, levels = c("no", "low", "mod", "high")), 
         word = factor(word, levels = c("remote", "highlyunlikely", "unlikely", "realistic", 
                                        "likely", "probable", "highlylikely", "almost")),
         continent = factor(continent, levels = c("Asia", "Non-Asia")),
         education = factor(education, levels = c("High school graduate or equivalent", 
                                                  "Bachelor's Degree", "Master's Degree",
                                                  "Doctorate")),
         decision = factor(decision, levels = c("No", "Yes")))

logreg_data = left_join(
  data_ancova,
  decision_data,
  by = c("subject" = "subject", "age" = "age", "continent" = "continent", "education" = "education",  "context", "word", "age_centered" = "age_centered")
) %>%
  na.omit()

logreg_model = glm(
  decision ~ probability + word + context + age_centered + education + continent,
  data = logreg_data,
  family = binomial(link = "logit")
)

null_model = glm(
  decision ~ 1,
  family = binomial,
  data = logreg_data
)

anova(null_model, logreg_model, test = "Chisq")
summary(logreg_model)
exp(coef(logreg_model))
exp(confint(logreg_model))
drop1(logreg_model, test = "Chisq")

#end
