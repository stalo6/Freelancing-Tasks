# LOADING THE REQUIRED PACKAGES
library(dplyr)
library(ggplot2)

# LOADING THE REQUIRED DATASET
raw_data <- ggplot2::msleep

# INSPECTING THE DATASET

raw_data
View(raw_data)

# the msleep dataset contains updated mammal sleep times and weights

# inspecting the dimensions of the dataset
dim(raw_data)

# the dataset 83 rows and 11 columns

# inspecting the variable types of the dataset
str(raw_data)

# the dataset has 11 variables: name which represents the common name of the mammal, 
# genus, vore (carnivore, omnivore or herbivore) and conservation which represents 
# the conservation status of the animal and are characters
# sleep_total represents the total amount of sleep in hours, sleep_rem which 
# represents rem sleep (hours), sleep_cycle which represents length of sleep cycle (hours), 
# awake which represents amount of time spent awake (hours), brainwt which represents
# brain weight (kilograms) and bodywt which represents body weight (kilograms) and
# are all double

# looking for missing values
colSums(is.na(raw_data))

# looking for duplicate rows
sum(duplicated(raw_data))

# there are no duplicate rows

# diet categories
table(raw_data$vore, useNA = "ifany")


# plausible ranges
summary(raw_data[, c("sleep_total", "bodywt")])

# stated choices for analyses
#    Two diet categories = herbivore (n = 32) and omnivore (n = 20), the two
#    largest groups 
#    Carnivores (19) are added only for the 3-group ANOVA
#    Insectivores (n = 5) are too few; unknown diet (n = 7) cannot be classified

# Long sleeper = total sleep of 10 hours or more
LONG_SLEEP_HOURS <- 10

# CREATING clean_data

clean_data <- raw_data %>%
  
  distinct() %>%  
  
  rename(total_sleep = sleep_total, body_wt = bodywt) %>% 
  
  mutate(log_body_wt = log10(body_wt), 
         
         diet3 = case_when(vore == "herbi" ~ "Herbivore",
                           vore == "omni"  ~ "Omnivore",
                           vore == "carni" ~ "Carnivore"),  
         
         diet2 = if_else(diet3 %in% c("Herbivore", "Omnivore"), diet3, NA_character_),
         
         
         diet_omni = case_when(diet2 == "Omnivore" ~ 1L,    
                               diet2 == "Herbivore" ~ 0L),
         
         long_sleep = factor(if_else(total_sleep >= LONG_SLEEP_HOURS,
                                     "Long (>=10 h)", "Short (<10 h)"))) %>%
  
  select(name, order, vore, diet3, diet2, diet_omni,
         total_sleep, long_sleep, body_wt, log_body_wt)

# MISSING VALUES
# no row is deleted from clean_data
# Species with an unknown diet (7) or an insectivore diet (5) have NA in diet3 and diet2, 
# so they are left out of the diet analyses only
# Every analysis uses only the rows that have all the variables it needs

# SAVING THE CLEANED DATA FOR SUBMISSION AS A CSV
write.csv(clean_data, "msleep_clean.csv", row.names = FALSE)

# VISUALISZATIONS AND SUMMARIES BEFORE ANALYSES

# descriptive summaries
clean_data %>%
  filter(!is.na(diet3)) %>%
  group_by(diet3) %>%
  summarise(n = n(), mean_sleep = mean(total_sleep), sd_sleep = sd(total_sleep),
            median_bodywt_kg = median(body_wt)) %>%
  as.data.frame() %>% print(digits = 3)

# boxplot of sleep by diet
clean_data %>% filter(!is.na(diet3)) %>%
  ggplot(aes(diet3, total_sleep, fill = diet3)) +
  geom_boxplot(show.legend = FALSE) +
  theme_minimal() +
  labs(x = "Diet", y = "Total sleep", title = "Sleep by diet")

# All three diets sit at about 10 hours (medians)
# Diet does not shift sleep time

# Herbivores sleep times range from about 2 to 17 hours 
# carnivores sleep times also vary widely
# Omnivores sleep times range from about 9 and 11 hours
# Omnivores have four outliers (about 15 to 18 hours)
# These are real species, so they stay in
# They also explain why the omnivore mean is about 1.4 hours 
# above the herbivore mean even though the medians match

# Mammals of different diets slept for similar amounts of 
# time (medians about 10 hours)
# sleep varied far more within each diet than between diets

# scatter plot and line plot of sleep against log10 body weight
ggplot(clean_data, aes(log_body_wt, total_sleep)) +
  geom_point(na.rm = TRUE) +
  geom_smooth(method = "lm", formula = y ~ x, na.rm = TRUE, se =  FALSE) +
  theme_minimal() +
  labs(x = "log10 body weight", y = "Total sleep",
       title = "Sleep vs body size")

# Larger mammals tend to sleep less
# Small species often sleep 12 to 20 hours
# the largest sleep 2 to 5 hours

# There is a lot of scatter
# At the same body size, species differ by sleep times of 10 hours 
# or more so body size matters, but other factors matter too

# ANALYSES

# CHI-SQUARE: diet category x long-sleep category
# Research question: Is being a long sleeper (10 hours or more) associated with 
# being a herbivore vs an omnivore?

# Variables
# Outcome: long_sleep is a categorical variable 
# Predictor: diet2 is a categorical variable 

# H0: the share of long sleepers is the same in herbivores and omnivores

tab <- table(clean_data$diet2, clean_data$long_sleep) 
print(tab); cat("n =", sum(tab), "\n")
# sample size: n = 52

# conducting the chi-square test
chi <- chisq.test(tab)

# Checks
print(round(chi$expected, 1))            
if (any(chi$expected < 5)) {
  chi <- chisq.test(tab, simulate.p.value = TRUE, B = 10000)
}
print(chi)

# X-squared = 0, df = 1; p-value = 1 hence we fail to reject the null hypothesis
# there is no difference at all between what was observed and what 
# the null hypothesis predicts 

# Effect size: Cramer's V (about 0.1 small, 0.3 medium, 0.5 large)
cat("Cramer's V =", round(sqrt(unname(chi$statistic) / (sum(tab) * (min(dim(tab)) - 1))), 3), "\n")
# Cramer's V = 0 implying there is no association between long sleepers
# in herbivores and omnivores

# Long sleep was not associated with diet
# half of the herbivores and half of the omnivores slept 10 hours or more

# T-TEST: total sleep, herbivores vs omnivores 
# Research question: Do herbivores and omnivores differ in mean total sleep?

# variables 
# Outcome: total_sleep
# Predictor: diet2

# H0: mean total sleep of herbivores is equal to mean total sleep of omnivores

two <- clean_data %>% filter(!is.na(diet2), !is.na(total_sleep))
print(two %>% group_by(diet2) %>%
        summarise(n = n(), mean = mean(total_sleep), sd = sd(total_sleep)))
# sample size: n = 52

# carrying out the t-test
tt <- t.test(total_sleep ~ diet2, data = two)           
print(tt)
# p-value = 0.1982 > 0.05 hence we fail to reject the null hypothesis
# this suggests that mean total sleep of herbivores is equal to mean 
# total sleep of omnivores

# 95 percent confidence interval (-3.5962614  0.7650114) 
# the interval includes 0, which agrees with the p-value
# The true difference could be anything from omnivores sleeping 3.6 hours more 
# to herbivores sleeping 0.8 hours more

# Effect size: mean difference in hours with 95% CI, and Cohen's d (0.2 small, 0.5 medium, 0.8 large)
sp <- sqrt(mean(tapply(two$total_sleep, two$diet2, var)))
cat("Mean difference (Herbivore - Omnivore):", round(diff(rev(tt$estimate)), 2), "hours\n")
cat("Cohen's d:", round(abs(diff(tt$estimate)) / sp, 2), "\n")
# cohen's d = 035
# a small to medium effect; the data is too variable to be sure it is real

# CORRELATION: total sleep and log10 body weight
# Research question: Do larger mammals sleep less?

# variables
# Predictors: total_sleep and log_body_wt

cc <- clean_data %>% filter(!is.na(total_sleep), !is.na(log_body_wt))
cat("n =", nrow(cc), "\n")
#sample size: n =  83

print(cor.test(cc$total_sleep, cc$log_body_wt))

# r = −0.569
# It is medium negative 
# Heavier species tend to sleep fewer hours

# p-value = 2.046e-08 < 0.01 hence we reject the null hypothesis
# this suggests that larger mammals sleep less

# 95 percent confidence interval:(-0.6986395 -0.4022888)
# the true correlation lies in this range
# the range is below 0, implying a negative relationship

# SIMPLE LINEAR REGRESSION: total sleep ~ log10 body weight

# Research question: How much does total sleep change for increase in body weight?

# Variables
# Outcome: total_sleep
# Predictor: log_body_wt

m1 <- lm(total_sleep ~ log_body_wt, data = clean_data)
cat("n used =", nobs(m1), "\n")
# sample size: n = 83

print(summary(m1)); print(confint(m1))
par(mfrow = c(2, 2)); plot(m1); par(mfrow = c(1, 1))

# slope = -1.79 hours
# each time body weight is multiplied by 10 a species sleeps about 
# 1.8 hours less on average

# p = 2.05e-08 < 0.001 hence we reject the null hypothesis

# Larger mammals slept less: each increase in body weight was associated
# with 1.8 fewer hours of sleep per day 
# Body size explained about 32% of the variation in sleep (R-squared = 0.323)


# ONE-WAY ANOVA: total sleep across three diet
# Research question: Does mean total sleep differ among herbivores, omnivores and carnivores?

# Variables
# Outcome: total_sleep
# Predictor: diet3 

# Null hypothesis: all three diets have the same mean total sleep

an <- clean_data %>% filter(!is.na(diet3), !is.na(total_sleep))
print(table(an$diet3))                    # group sizes (all >= 19)
m_aov <- aov(total_sleep ~ diet3, data = an)
print(summary(m_aov))

# p = 0.507 > 0.05 hence we fail to reject the null hypothesis
# this suggests that all three diets have the same mean total sleep
# Total sleep did not differ significantly among carnivores, herbivores and omnivores


# Effect size: eta squared = share of sleep variation explained by diet
# Tukey gives differences in hours with CIs

ss <- summary(m_aov)[[1]]$`Sum Sq`
cat("Eta squared =", round(ss[1] / sum(ss), 3), "\n")
print(TukeyHSD(m_aov))

# Tukey tests show no significant pairwise differences, 
# and diet explained only about 2% of the variation in sleep
# Every interval includes 0 and every p is > 0.05, 
# so no pair of diets differs

# MULTIPLE LINEAR MODEL: total sleep ~ log body weight + diet
# Research question: Does diet explain differences in sleep once body size is accounted for?

# variables
# Outcome: total_sleep
# Predictors: log_body_wt, diet2

# Fitting the Multiple linear model
m2 <- lm(total_sleep ~ log_body_wt + diet2, data = clean_data)  
cat("n used =", nobs(m2), "\n")
# sample size: n = 52

print(summary(m2)); print(confint(m2))

# Body size remained a strong predictor of sleep after accounting for diet
# each 10-fold increase in body weight was linked to 2.0 fewer hours of sleep 
# (95% CI −2.66 to −1.41, p < 0.001, n = 52)
# Diet had no clear effect (omnivores +0.55 hours, 95% CI −1.26 to 2.37, p = 0.544) 
# The model explained 46% of the variation in sleep (adjusted R-squared = 0.4605)

# LOGISTIC GLM: omnivore (vs herbivore) ~ total sleep + log body weight 
# Research question: Can total sleep and body size predict whether a species is an omnivore or a herbivore?

# Variables
# Outcome: diet_omni
# Predictors: total_sleep, log_body_wt


# Null hypothesis: each predictor has no effect on the odds of being an omnivore (coefficient = 0)

# fitting the LOGISTIC GLM
m3 <- glm(diet_omni ~ total_sleep + log_body_wt, data = clean_data, family = binomial)
cat("n used =", nobs(m3), "\n")
# sample size: n = 52

print(table(m3$model$diet_omni))          
print(summary(m3))

# total sleep
# p = 0.529; Confidence Interval (0.882 1.282)
# log10 body weight
# p = 0.717; Confidence Interval (0.509 1.585)

# both p values > 0.05 so we fail to reject the null hypothesis
# this suggests that each predictor has no effect on the odds of being an omnivore (coefficient = 0)

# Both Confidence Intervals include 1 
# and both p-values are > 0.05 
# So neither sleep nor body size predicts diet

# Total sleep and body size did not predict whether a mammal was an omnivore or a herbivore 
# (sleep OR = 1.06, 95% CI 0.88 to 1.28, p = 0.529; 
# body weight OR = 0.90, 95% CI 0.51 to 1.59, p = 0.717; n = 52) 

# The model's accuracy is 63.5% and it identified only 1 of 20 omnivores

# Effect size
print(round(exp(cbind(OR = coef(m3), confint(m3)))[-1, ], 3))   
pred <- as.integer(fitted(m3) > 0.5)
conf <- table(Observed = m3$model$diet_omni, Predicted = pred)
print(conf); cat("Accuracy =", round(sum(diag(conf)) / sum(conf), 3), "\n")

