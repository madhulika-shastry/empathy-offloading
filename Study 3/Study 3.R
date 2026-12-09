library(car)
library(tidyr)
library(tidyverse)
library(dplyr)
library(psych)
library(lavaan)
library(effectsize)
library(emmeans)

# setwd("~/Documents/Gray/Empathetic AI chapter/Study 3")  # original local path; run from this folder instead
data <- read.csv("CLEAN.csv")
#Data cleaning done on CSV due to complexities with question writing and RMET columns 

#Demographics
describe(data$age)
round(prop.table(table(data$Gender)) * 100, 2)
round(prop.table(table(data$race)) * 100, 2)
table(data$condition)

#Reverse coding IRI items and averaging items
data <- data %>%
  mutate(across(c(pain1, pain2, resp1, resp2, resp3, cap1, cap2, cap3, 
                  iri_1, iri_2, iri_3, iri_4, iri_5, iri_6, iri_7), as.numeric)) %>%
  mutate(
    painavg = rowMeans(select(., pain1, pain2), na.rm = TRUE),
    respavg = rowMeans(select(., resp1, resp2, resp3), na.rm = TRUE),
    capavg = rowMeans(select(., cap1, cap2, cap3), na.rm = TRUE),
    iri_2r = 6 - iri_2,
    iri_4r = 6 - iri_4,
    iri_5r = 6 - iri_5
  ) %>%
  mutate(across(c(iri_2r, iri_4r, iri_5r), as.numeric)) %>%  
  mutate(
    iriavg = rowMeans(select(., iri_1, iri_2r, iri_3, iri_4r, iri_5r, iri_6, iri_7), na.rm = TRUE)
  )

data$condition <- factor(data$condition,
                         levels = c("1", "2", "3"),
                         labels = c("control", "gpt", "otherperson"),
                         ordered = FALSE)

#Question writing time
prompttime.aov <- aov(prompttime ~ condition, data = data) 
summary(prompttime.aov)
TukeyHSD(prompttime.aov)
eta_squared(prompttime.aov)
describeBy(data$prompttime, group = data$condition)

#Questions about JS
js_items <- data[, c("njs", "djs", "sjs")]
psych::alpha(js_items) 
js.aov <- aov(alljs ~ condition, data = data) 
summary(js.aov) 
TukeyHSD(js.aov) 
eta_squared(js.aov)
describeBy(data$alljs, group = data$condition)

#Questions about self helping JS
self_items <- data[, c("nself", "dself", "sself")]
psych::alpha(self_items)
self.aov <- aov(allself ~ condition, data = data) 
summary(self.aov) 
TukeyHSD(self.aov)
eta_squared(self.aov)
describeBy(data$allself, group = data$condition)

#Time spent on completing RMET
time_columns <- c("X1time", "X2time", "X3time", "X4time", "X5time", "X6time", 
                  "X7time", "X8time", "X9time", "X10time", "X11time", "X12time")
data$totalrmettime <- rowSums(data[time_columns], na.rm = TRUE)
rmettime.aov <- aov(totalrmettime ~ condition, data = data) 
summary(rmettime.aov) 
eta_squared(rmettime.aov)
describeBy(data$totalrmettime, group = data$condition)

#Tallying up RMET points
data$points <- 0
correct_answers <- c(3, 1, 2, 1, 1, 4, 4, 2, 1, 2, 1, 4)  
eye_columns <- paste0("eyes", 1:12)
for (i in seq_along(eye_columns)) {
  column_name <- eye_columns[i]
  correct_answer <- correct_answers[i]
  data$points <- data$points + ifelse(data[[column_name]] == correct_answer, 1, 0)
}
points.aov <- aov(points ~ condition, data = data) 
summary(points.aov) 
TukeyHSD(points.aov)
eta_squared(points.aov)
describeBy(data$points, group = data$condition)

#Emotional Pain
pain_items <- data[, c("pain1", "pain2")]
alpha(pain_items) 
painavg.aov <- aov(painavg ~ condition, data = data) 
summary(painavg.aov) 
eta_squared(painavg.aov)
describeBy(data$painavg, group = data$condition)

#Personal Responsibility
resp_items <- data[, c("resp1", "resp2", "resp3")]
psych::alpha(resp_items)  
respavg.aov <- aov(respavg ~ condition, data = data) 
summary(respavg.aov) 
eta_squared(respavg.aov)
describeBy(data$respavg, group = data$condition)

#Capacity
cap_items <- data[, c("cap1", "cap2", "cap3")]
psych::alpha(cap_items) 
capavg.aov <- aov(capavg ~ condition, data = data) 
summary(capavg.aov) 
eta_squared(capavg.aov)
describeBy(data$capavg, group = data$condition)

#Offloading
offload.aov <- aov(off ~ condition, data = data) 
summary(offload.aov) 
TukeyHSD(offload.aov)
eta_squared(offload.aov)
describeBy(data$off, group = data$condition)

#Trait Empathy
iri_items <- data[, c("iri_1", "iri_2r", "iri_3", "iri_4r", "iri_5r", "iri_6", "iri_7")]
psych::alpha(iri_items)  
iri_avg.aov <- aov(iriavg ~ condition, data = data) 
summary(iri_avg.aov) 
eta_squared(iri_avg.aov)
describeBy(data$iriavg, group = data$condition)

#Correlations
psych::corr.test(data[, c("alljs", "allself", "points", "painavg", "respavg", 
                          "capavg", "off", "iriavg")], method = "pearson")

#Mediation Model
data$gpt <- ifelse(data$condition == "gpt", 1, 0)
data$otherperson <- ifelse(data$condition == "otherperson", 1, 0)

model <- '
  capacity =~ cap1 + cap2 + cap3

  capacity ~ a1*gpt + a2*otherperson

  off ~ b*capacity + c1*gpt + c2*otherperson

  ind_gpt := a1*b
  ind_other := a2*b

  total_gpt := c1 + (a1*b)
  total_other := c2 + (a2*b)
'

fit <- sem(model, data = data, se = "bootstrap", bootstrap = 5000)
summary(fit, fit.measures = TRUE, standardized = TRUE, ci = TRUE)

#LIWC
liwc <- read.csv("LIWC.csv")

liwc$Condition <- factor(liwc$Condition,
                         levels = c(1, 2, 3),
                         labels = c("Control",
                                    "GPT",
                                    "Other Person"))

liwc$Target_Pronouns <- rowMeans(
  liwc[, c("you", "they")],
  na.rm = TRUE
)

analysis_vars <- c(
  "i",
  "we",
  "Target_Pronouns",
  "tone_pos",
  "tone_neg",
  "emotion",
  "emo_pos",
  "emo_neg",
  "emo_sad",
  "socbehav",
  "prosocial"
)

#Descriptive Stats
liwc %>%
  dplyr::select(Condition, all_of(analysis_vars)) %>%
  pivot_longer(
    cols = -Condition,
    names_to = "Variable",
    values_to = "Value"
  ) %>%
  group_by(Condition, Variable) %>%
  summarise(
    Mean = mean(Value, na.rm = TRUE),
    SD   = sd(Value, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(Variable, Condition) %>%
  print(n = Inf)

#ANOVAs
for (v in analysis_vars) {
  model <- aov(as.formula(paste(v, "~ Condition")), data = liwc)
  print(summary(model))
  
  emm <- emmeans(model, ~ Condition)
  
  cat("\nPlanned contrasts:\n")
  print(
    contrast(
      emm,
      method = list(
        "GPT vs No"     = c(-1, 1, 0),
        "GPT vs Human" = c(0, 1, -1),
        "No vs Human"     = c(-1, 0, 1)
      ),
      adjust = "none"
    )
  )
  
  cat("\nEffect size (eta squared):\n")
  print(eta_squared(model))
}

#Word Count
for (v in analysis_vars) {
  model_wc <- lm(
    as.formula(paste(v, "~ Condition + WC")),
    data = liwc
  )
  
  print(summary(model_wc))
}