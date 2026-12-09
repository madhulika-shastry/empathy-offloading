library(car)
library(tidyr)
library(tidyverse)
library(dplyr)
library(psych)
library(ggplot2)

# setwd("~/Documents/Gray/Empathetic AI chapter/Study 1")  # original local path; run from this folder instead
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
  filter(age >= 18) %>%
  {cat("Filtered out", initial_rows - nrow(.), "rows for Age column\n"); .}

cat("Final number of rows:", nrow(data), "\n")

#Demographics
describe(data$age)
round(prop.table(table(data$Gender)) * 100, 2)
round(prop.table(table(data$race)) * 100, 2)

#Reverse coding IRI items and averaging items
data <- data %>%
  mutate(across(c(cap1, cap2, cap3, off1, off2, off3, off4, iri_1, iri_2, iri_3, iri_4, iri_5, iri_6, iri_7), as.numeric)) %>%
  mutate(
    capavg = rowMeans(select(., cap1, cap2, cap3), na.rm = TRUE),
    offavg = rowMeans(select(., off1, off2, off3, off4), na.rm = TRUE),
    iri_2r = 6 - iri_2,
    iri_4r = 6 - iri_4,
    iri_5r = 6 - iri_5
  ) %>%
  mutate(across(c(iri_2r, iri_4r, iri_5r), as.numeric)) %>% 
  mutate(
    iriavg = rowMeans(select(., iri_1, iri_2r, iri_3, iri_4r, iri_5r, iri_6, iri_7), na.rm = TRUE)
  )

#Capacity
cap_items <- data[, c("cap1", "cap2", "cap3")]
alpha(cap_items) 
describe(data$capavg)

#Offloading
off_items <- data[, c("off1", "off2", "off3", "off4")]
alpha(off_items) 
describe(data$offavg)

#Trait Empathy
iri_items <- data[, c("iri_1", "iri_2r", "iri_3", "iri_4r", "iri_5r", "iri_6", "iri_7")]
alpha(iri_items)
describe(data$iriavg)

#AI Use
describe(data$usage)

#Correlations
psych::corr.test(data[, c("capavg", "offavg", "iriavg", "usage")], method = "pearson")

#Regressions
model1 <- lm(offavg ~ capavg, data = data)
summary(model1)
confint(model1)

#Mean Centering
data$capavg_c <- data$capavg - mean(data$capavg, na.rm = TRUE)
data$offavg_c <- data$offavg - mean(data$offavg, na.rm = TRUE)
data$iriavg_c <- data$iriavg - mean(data$iriavg, na.rm = TRUE)
data$usage_c <- data$usage - mean(data$usage, na.rm = TRUE)

model2 <- lm(offavg_c ~ capavg_c + iriavg_c + usage_c, data = data)
summary(model2)
confint(model2)