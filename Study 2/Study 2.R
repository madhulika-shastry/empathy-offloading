library(car)
library(tidyr)
library(tidyverse)
library(dplyr)
library(psych)
library(lavaan)
library(effsize)

# setwd("~/Documents/Gray/Empathetic AI chapter/Study 2")  # original local path; run from this folder instead
data <- read.csv("CLEAN.csv")

#Data Cleaning
initial_rows <- nrow(data)
data <- data %>%
  filter(Finished != 0) %>% 
  {cat("Filtered out", initial_rows - nrow(.), "rows for Finished column\n"); .} %>%
  filter(consent != 2) %>% 
  {cat("Filtered out", initial_rows - nrow(.), "rows for Consent column\n"); .} %>%
  filter(Exclusion != 2) %>% 
  {cat("Filtered out", initial_rows - nrow(.), "rows for Exclusion column\n"); .} %>%
  filter(age != 1992) %>% 
  {cat("Filtered out", initial_rows - nrow(.), "rows for Age (Outlier) column\n"); .} %>%
  filter(age >= 18) %>%
  {cat("Filtered out", initial_rows - nrow(.), "rows for Age column\n"); .}

cat("Final number of rows:", nrow(data), "\n") 

#Demographics
describe(data$age)
round(prop.table(table(data$Gender)) * 100, 2)
round(prop.table(table(data$race)) * 100, 2)
table(data$condition)

#Reverse coding IRI items and averaging items
data <- data %>%
  mutate(across(c(cap1, cap2, cap3, off, 
                  iri_1, iri_2, iri_3, iri_4, iri_5, iri_6, iri_7, condition, timesum, timeavg), as.numeric)) %>%
  mutate(
    capavg = rowMeans(select(., cap1, cap2, cap3), na.rm = TRUE),
    iri_2r = 6 - iri_2,
    iri_4r = 6 - iri_4,
    iri_5r = 6 - iri_5
  ) %>%
  mutate(across(c(iri_2r, iri_4r, iri_5r), as.numeric)) %>% 
  mutate(
    iriavg = rowMeans(select(., iri_1, iri_2r, iri_3, iri_4r, iri_5r, iri_6, iri_7), na.rm = TRUE),
  )

data$condition <- factor(data$condition,
                         levels = c(1, 2),
                         labels = c("Image Generation", "AI and Empathy"))

#Capacity (manipulation check)
cap_items <- data[, c("cap1", "cap2", "cap3")]
alpha(cap_items) 
leveneTest(data$capavg, data$condition) 
t.test(capavg ~ condition, data = data, var.equal = TRUE) 
cohen.d(data$capavg ~ data$condition)
describeBy(data$capavg, group = data$condition)

#Offloading
leveneTest(data$off, data$condition)
t.test(off ~ condition, data = data, var.equal = FALSE) 
cohen.d(data$off ~ data$condition)
describeBy(data$off, group = data$condition)

#Trait Empathy
iri_items <- data[, c("iri_1", "iri_2r", "iri_3", "iri_4r", "iri_5r", "iri_6", "iri_7")]
alpha(iri_items) 
leveneTest(data$iriavg, data$condition) 
t.test(iriavg ~ condition, data = data, var.equal = TRUE)
cohen.d(data$iriavg ~ data$condition)
describeBy(data$iriavg, group = data$condition)

#Correlations
psych::corr.test(data[, c("capavg", "off", "iriavg")], method = "pearson")

#Regressions
model1 <- lm(off ~ capavg + iriavg, data = data)
summary(model1)
confint(model1)

#Mediation Model
model <- '
  capacity =~ cap1 + cap2 + cap3

  capacity ~ a*condition
  off ~ b*capacity + c_prime*condition

  ind := a*b
  total := c_prime + (a*b)
'

fit <- sem(model, data = data, meanstructure = TRUE, se = "bootstrap",bootstrap = 5000)
summary(fit, fit.measures = TRUE, standardized = TRUE, ci = TRUE)
