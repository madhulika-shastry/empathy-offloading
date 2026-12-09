library(car)
library(tidyr)
library(tidyverse)
library(dplyr)
library(psych)
library(lavaan)
library(wordcloud)
library(stringr)
library(tibble)
library(emmeans)
library(ggplot2)
library(effectsize)

# setwd("~/Documents/Gray/Empathetic AI chapter/Study 4")  # original local path; run from this folder instead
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
filter(Duration >= median(Duration, na.rm = TRUE) / 3) %>%
  {cat("Filtered out", initial_rows - nrow(.), "rows for Duration threshold\n"); .} %>%
filter(
  abs(age - mean(age, na.rm = TRUE)) <= 3.29 * sd(age, na.rm = TRUE)
) %>%
  {cat("Filtered out", initial_rows - nrow(.), "rows for Age outliers\n"); .} %>%
filter(attn1 == 3) %>%
  {cat("Filtered out", initial_rows - nrow(.), "rows for attn1\n"); .} %>%
  filter(attentioncheck == 2) %>%
  {cat("Filtered out", initial_rows - nrow(.), "rows for attentioncheck\n"); .} %>%
  filter(botcatch_2 == 1) %>%
  {cat("Filtered out", initial_rows - nrow(.), "rows for botcatch_2\n"); .}

cat("Final sample size:", nrow(data), "\n")

#Demographics
describe(data$age)
round(prop.table(table(data$Gender)) * 100, 2)
round(prop.table(table(data$race)) * 100, 2)
table(data$condition)

#Reverse coding IRI items and averaging items
data <- data %>%
  mutate(across(c(duty1, duty2, duty3, duty4, connect1, connect2, meaning1, 
                  meaning2, meaning3, cap1, cap2, cap3, off1, off2, off3, off4,
                  duty5, duty6, duty7, duty8, better1, better2, interest1, interest2,
                  quality1, quality2,
                  iri_1, iri_2, iri_3, iri_4, iri_5, iri_6, iri_7), as.numeric)) %>%
  mutate(
    dutyavg = rowMeans(select(., duty1, duty2, duty3, duty4), na.rm = TRUE),
    connectavg = rowMeans(select(., connect1, connect2), na.rm = TRUE),
    meaningavg = rowMeans(select(., meaning1, meaning2, meaning3), na.rm = TRUE),
    capavg = rowMeans(select(., cap1, cap2, cap3), na.rm = TRUE),
    offavg = rowMeans(select(., off1, off2, off3, off4), na.rm = TRUE),
    postdutyavg = rowMeans(select(., duty5, duty6, duty7, duty8), na.rm = TRUE),
    betteravg = rowMeans(select(., better1, better2), na.rm = TRUE),
    interestavg = rowMeans(select(., interest1, interest2), na.rm = TRUE),
    qualityavg = rowMeans(select(., quality1, quality2), na.rm = TRUE),
    
    iri_2r = 6 - iri_2,
    iri_4r = 6 - iri_4,
    iri_5r = 6 - iri_5
  ) %>%
  mutate(across(c(iri_2r, iri_4r, iri_5r), as.numeric)) %>%  
  mutate(
    iriavg = rowMeans(select(., iri_1, iri_2r, iri_3, iri_4r, iri_5r, iri_6, iri_7), na.rm = TRUE)
  )

data$condition <- factor(data$condition,
                         levels = c("1", "2", "3", "4"),
                         labels = c("Friends", "Therapist", "AI Chat", "Control"),
                         ordered = FALSE)

#Word Cloud
positive_regions <- c( "Supportive", "Accepting", "Validating", "Sympathetic", 
                       "Kind", "Considerate", "Comforting", "Empathic", "Sensitive", 
                       "Caring", "Respectful", "Compassionate", "Attentive", 
                       "Understanding", "Responsive", "Warm", "Thoughtful", 
                       "Concerned" ) 

negative_regions <- c( "Apathetic", "Unresponsive", "Dispassionate", "Withholding", 
                       "Unconcerned", "Disapproving", "Unaffected", "Noncommital", 
                       "Inattentive", "Unfeeling", "Reserved", "Passive", "Cold", 
                       "Annoyed", "Indifferent", "Detached", "Disinterested", 
                       "Uninvested", "Distant", "Uninvolved", "Nonreactive", 
                       "Hands-off", "Unengaged", "Aloof", "Removed" )

#Word weights 
positive_scores <- c(
  Supportive = 4,
  Accepting = 4,
  Validating = 3,
  Sympathetic = 3,
  Kind = 2,
  Considerate = 4,
  Comforting = 5,
  Empathic = 1,
  Sensitive = 2,
  Caring = 3,
  Respectful = 3,
  Compassionate = 4,
  Attentive = 5,
  Understanding = 3,
  Responsive = 5,
  Warm = 2,
  Thoughtful = 3,
  Concerned = 4
)

negative_scores <- c(
  Apathetic = 5,
  Unresponsive = 4,
  Dispassionate = 3,
  Withholding = 3,
  Unconcerned = 3,
  Disapproving = 2,
  Unaffected = 3,
  Noncommital = 2,
  Inattentive = 2,
  Unfeeling = 5,
  Reserved = 3,
  Passive = 4,
  Cold = 5,
  Annoyed = 2,
  Indifferent = 1,
  Detached = 1,
  Disinterested = 4,
  Uninvested = 2,
  Distant = 2,
  Uninvolved = 2,
  Nonreactive = 4,
  `Hands-off` = 5,
  Unengaged = 3,
  Aloof = 4,
  Removed = 5
)

data <- data %>%
  mutate(tracing = str_split(tracing, ",")) %>%
  rowwise() %>%
  mutate(
    positive_points = sum(positive_scores[str_trim(tracing)], na.rm = TRUE),
    negative_points = sum(negative_scores[str_trim(tracing)], na.rm = TRUE)
  ) %>%
  ungroup()

pois_pos <- glm(positive_points ~ condition, 
                family = poisson(link = "log"), 
                data = data)
summary(pois_pos)

full <- glm(positive_points ~ condition, family = poisson(link = "log"), data = data)
null <- glm(positive_points ~ 1, family = poisson(link = "log"), data = data)
anova(null, full, test = "Chisq")

pois_neg <- glm(negative_points ~ condition, 
                family = poisson(link = "log"), 
                data = data)
summary(pois_neg)

full <- glm(negative_points ~ condition, family = poisson(link = "log"), data = data)
null <- glm(negative_points ~ 1, family = poisson(link = "log"), data = data)
anova(null, full, test = "Chisq")

emmeans(pois_pos, pairwise ~ condition, type = "response")
emm <- emmeans(pois_pos, pairwise ~ condition, type = "response")
summary(emm$emmeans) |> 
  transform(rate = round(rate, 2),
            SE = round(SE, 2),
            asymp.LCL = round(asymp.LCL, 2),
            asymp.UCL = round(asymp.UCL, 2))

emmeans(pois_neg, pairwise ~ condition, type = "response")
emm2 <- emmeans(pois_neg, pairwise ~ condition, type = "response")
summary(emm2$emmeans) |> 
  transform(rate = round(rate, 2),
            SE = round(SE, 2),
            asymp.LCL = round(asymp.LCL, 2),
            asymp.UCL = round(asymp.UCL, 2))

#Monte Carlo
if (!is.list(data$tracing)) {
  data <- data %>%
    mutate(tracing_list = str_split(tracing, ",") %>% map(str_trim))
} else {
  data <- data %>%
    mutate(tracing_list = map(tracing, str_trim))
}

pos_matrix <- matrix(0, nrow = nrow(data), ncol = length(positive_regions))
neg_matrix <- matrix(0, nrow = nrow(data), ncol = length(negative_regions))
colnames(pos_matrix) <- positive_regions
colnames(neg_matrix) <- negative_regions

for (i in seq_len(nrow(data))) {
  words <- data$tracing_list[[i]]
  pos_matrix[i, ] <- as.numeric(positive_regions %in% words)
  neg_matrix[i, ] <- as.numeric(negative_regions %in% words)
}

data$pos_equal <- rowSums(pos_matrix)
data$neg_equal <- rowSums(neg_matrix)

equal_summary <- data %>%
  group_by(condition) %>%
  summarise(
    empathy_mean = mean(pos_equal, na.rm = TRUE),
    indifference_mean = mean(neg_equal, na.rm = TRUE),
    .groups = "drop"
  )
print(equal_summary)

kw_pos_equal <- kruskal.test(pos_equal ~ condition, data = data)
kw_neg_equal <- kruskal.test(neg_equal ~ condition, data = data)
cat("\nEqual weights - Empathy Kruskal-Wallis p =", kw_pos_equal$p.value, "\n")
cat("Equal weights - Indifference Kruskal-Wallis p =", kw_neg_equal$p.value, "\n")

set.seed(42)
n_sims <- 5000

pos_sig <- 0
neg_sig <- 0
ai_lowest_pos <- 0
ai_highest_neg <- 0

cond_vec <- data$condition

for (s in seq_len(n_sims)) {
  rand_pos_weights <- sample(1:5, length(positive_regions), replace = TRUE)
  rand_neg_weights <- sample(1:5, length(negative_regions), replace = TRUE)
  
  pos_scores_sim <- as.vector(pos_matrix %*% rand_pos_weights)
  neg_scores_sim <- as.vector(neg_matrix %*% rand_neg_weights)
  
  kw_pos <- kruskal.test(pos_scores_sim ~ cond_vec)
  kw_neg <- kruskal.test(neg_scores_sim ~ cond_vec)
  
  if (kw_pos$p.value < .05) pos_sig <- pos_sig + 1
  if (kw_neg$p.value < .05) neg_sig <- neg_sig + 1
  
  means_pos <- tapply(pos_scores_sim, cond_vec, mean)
  means_neg <- tapply(neg_scores_sim, cond_vec, mean)
  
  if (which.min(means_pos) == 3) ai_lowest_pos <- ai_lowest_pos + 1
  if (which.max(means_neg) == 3) ai_highest_neg <- ai_highest_neg + 1
}
cat("\n=== Monte Carlo Results (", n_sims, " simulations) ===\n")
cat("Empathy index: significant condition effect in", pos_sig, "/", n_sims, 
    "(", round(pos_sig / n_sims * 100, 1), "%) simulations\n")
cat("Indifference index: significant condition effect in", neg_sig, "/", n_sims, 
    "(", round(neg_sig / n_sims * 100, 1), "%) simulations\n")
cat("AI Chat had lowest empathy score in", ai_lowest_pos, "/", n_sims, 
    "(", round(ai_lowest_pos / n_sims * 100, 1), "%) simulations\n")
cat("AI Chat had highest indifference score in", ai_highest_neg, "/", n_sims, 
    "(", round(ai_highest_neg / n_sims * 100, 1), "%) simulations\n")


#Moral Duty 
duty_items <- data[, c("duty1", "duty2", "duty3", "duty4")]
psych::alpha(duty_items) 
dutyavg.aov <- aov(dutyavg ~ condition, data = data) 
summary(dutyavg.aov) 
TukeyHSD(dutyavg.aov) 
eta_squared(dutyavg.aov)
describeBy(data$dutyavg, group = data$condition)

#Social Connection 
connect_items <- data[, c("connect1", "connect2")]
psych::alpha(connect_items) 
connectavg.aov <- aov(connectavg ~ condition, data = data) 
summary(connectavg.aov) 
TukeyHSD(connectavg.aov) 
eta_squared(connectavg.aov)
describeBy(data$connectavg, group = data$condition)

#Meaningful Support
meaning_items <- data[, c("meaning1", "meaning2", "meaning3")]
psych::alpha(meaning_items)
meaningavg.aov <- aov(meaningavg ~ condition, data = data) 
summary(meaningavg.aov) 
TukeyHSD(meaningavg.aov)
describeBy(data$meaningavg, group = data$condition)

#Capacity
cap_items <- data[, c("cap1", "cap2", "cap3")]
psych::alpha(cap_items) 
capavg.aov <- aov(capavg ~ condition, data = data) 
summary(capavg.aov)
TukeyHSD(capavg.aov)
eta_squared(capavg.aov)
describeBy(data$capavg, group = data$condition)

#Offloading
off_items <- data[, c("off1", "off2", "off3", "off4")]
psych::alpha(off_items) 
offload.aov <- aov(offavg ~ condition, data = data) 
summary(offload.aov) 
TukeyHSD(offload.aov) 
describeBy(data$offavg, group = data$condition)

#Post Help Moral Duty
postduty_items <- data[, c("duty5", "duty6", "duty7", "duty8")]
psych::alpha(postduty_items)
postduty_items.aov <- aov(postdutyavg ~ condition, data = data) 
summary(postduty_items.aov) 
TukeyHSD(postduty_items.aov) 
eta_squared(postduty_items.aov)
describeBy(data$postdutyavg, group = data$condition)

#Trait Empathy
iri_items <- data[, c("iri_1", "iri_2r", "iri_3", "iri_4r", "iri_5r", "iri_6", "iri_7")]
psych::alpha(iri_items)  
iri_avg.aov <- aov(iriavg ~ condition, data = data) 
summary(iri_avg.aov) 
eta_squared(iri_avg.aov)
describeBy(data$iriavg, group = data$condition)

#Descriptive Stats
better_items <- data[, c("better1", "better2")]
psych::alpha(better_items) 
int_items <- data[, c("interest1", "interest2")]
psych::alpha(int_items) 
qual_items <- data[, c("quality1", "quality2")]
psych::alpha(qual_items) 
describeBy(data$betteravg, group = data$condition)
describeBy(data$interestavg, group = data$condition)
describeBy(data$qualityavg, group = data$condition)
describeBy(data$effort1, group = data$condition)
describeBy(data$effort2, group = data$condition)
describeBy(data$gpt_familiar, group = data$condition)
describeBy(data$usage, group = data$condition)
describeBy(data$self_value, group = data$condition)
describeBy(data$friend_usage, group = data$condition)
describeBy(data$friend_value, group = data$condition)
describeBy(data$prof_usage, group = data$condition)
describeBy(data$prof_value, group = data$condition)

#Offloading Reasons for AI Chat
ai_data <- data %>% filter(condition == "AI Chat")
full_model <- lm(offavg ~ qualityavg + interestavg + betteravg + effort1 + effort2, 
                 data = ai_data)
summary(full_model)

ai_data <- data %>% filter(condition == "Control")
full_model <- lm(offavg ~ qualityavg + interestavg + betteravg + effort1 + effort2, 
                 data = ai_data)
summary(full_model)

ai_data <- data %>% filter(condition == "Friends")
full_model <- lm(offavg ~ qualityavg + interestavg + betteravg + effort1 + effort2, 
                 data = ai_data)
summary(full_model)

ai_data <- data %>% filter(condition == "Therapist")
full_model <- lm(offavg ~ qualityavg + interestavg + betteravg + effort1 + effort2, 
                 data = ai_data)
summary(full_model)

#Correlations
psych::corr.test(data[, c("dutyavg", "capavg", "offavg", "connectavg", "postdutyavg", "gpt_familiar",
                          "usage", "self_value", "friend_usage", "friend_value", "prof_usage", "prof_value", "meaningavg", 
                          "iriavg")], method = "pearson")

#Regressions
model1 <- lm(offavg ~ capavg * condition, data = data)
summary(model1)
confint(model1)
slopes <- emtrends(model1, ~ condition, var = "capavg")
slopes
pairs(slopes)

#Character Traits
efa1 <- data %>%
  dplyr::select(
    warm         = perceptions_1,
    goodnatured  = perceptions_2,
    sincere      = perceptions_3,
    trustworthy  = perceptions_4,
    immoral      = perceptions_5,
    competent    = perceptions_6,
    capable      = perceptions_7,
    intelligent  = perceptions_8,
    sociable     = perceptions_9,
    likeable     = perceptions_10,
    friendly     = perceptions_11,
    antisocial   = perceptions_12,
    desperate    = perceptions_13,
    sad          = perceptions_14,
    loser        = perceptions_15,
    weird        = perceptions_16,
    acceptable   = perceptions_17,
    normal       = perceptions_18
  ) %>%
  mutate(across(everything(), as.numeric))

cor_matrix <- round(cor(efa1, use = "pairwise.complete.obs"), 2)
print(cor_matrix)

summary(efa1)
colSums(is.na(efa1))
boxplot(efa1)

eigenvalues <- eigen(cor(efa1, use = "pairwise.complete.obs"))$values
print(eigenvalues)

scree_plot <- data.frame(
  eigenvalues = eigenvalues,
  component = seq_along(eigenvalues)
)

plot(scree_plot$component, scree_plot$eigenvalues, type = "b",
     xlab = "Component Number", ylab = "Eigenvalue",
     main = "Scree Plot")
abline(h = 1, col = "red", lty = 2)

Nfacs <- 2

fit <- factanal(efa1, Nfacs, rotation = "promax")
print(fit, digits = 2, cutoff = 0.3, sort = TRUE)

efa_result <- fa(efa1, nfactors = 2, rotate = "promax", fm = "ml", scores = "regression")
fa.diagram(efa_result)

efa1 <- efa1 %>%
  mutate(
    positive = rowMeans(dplyr::select(., warm, goodnatured, sincere, trustworthy,
                                    competent, capable, intelligent, sociable,
                                    likeable, friendly, acceptable, normal),
                      na.rm = TRUE),
    
    negative = rowMeans(dplyr::select(., antisocial, desperate, sad, immoral, loser, weird),
                        na.rm = TRUE),

  )

efa_combined <- data %>%
  dplyr::select(condition) %>%
  bind_cols(efa1 %>% dplyr::select(positive, negative))

manova_fit <- manova(cbind(positive, negative) ~ condition, data = efa_combined)
summary(manova_fit, test = "Pillai")
summary.aov(manova_fit)
eta_squared(aov(positive ~ condition, data = efa_combined), partial = TRUE)
eta_squared(aov(negative ~ condition, data = efa_combined), partial = TRUE)

emm_pos <- emmeans(aov(positive ~ condition, data = efa_combined),
                   pairwise ~ condition)

emm_neg <- emmeans(aov(negative ~ condition, data = efa_combined),
                   pairwise ~ condition)
emm_pos$emmeans
emm_neg$emmeans
emm_pos$contrasts
emm_neg$contrasts