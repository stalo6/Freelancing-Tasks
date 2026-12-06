# LOADING THE REQUIRED LIBRARIES
library(palmerpenguins)
library(dplyr)
library(ggplot2)

# LOADING THE REQUIRED DATASET
raw_data <- palmerpenguins::penguins

# INSPECTING THE DATASET

raw_data
View(raw_data)

# The penguins dataset includes size measurements for penguin species near Palmer
# Station, Antarctica, penguin sex,and year of study and the island in Palmer

# A penguin bill is the penguin's beak
# A penguin flipper is the penguin's wing

# inspecting the dimensions of the dataset
dim(raw_data)

# the dataset has 344 rows and 8 columns

# inspecting the variable types in the dataset
str(raw_data)
glimpse(raw_data)

# the dataset has 8 variables:
# species is a factor denoting penguin species
# island is a factor denoting island in Palmer Archipelago
# bill_length_mm is a number denoting bill length (millimeters)
# bill_depth_mm is a number denoting bill depth (millimeters)
# flipper_length_mm is an integer denoting flipper length (millimeters)
# body_mass_g is an integer denoting body mass (grams)
# sex is a factor denoting penguin sex (female, male)
# year is an integer denoting the study year (2007, 2008, 2009)

# looking for missing values in the dataset
colSums(is.na(raw_data))

# the dataset has 2 missing values each on bill_length_mm, bill_depth_mm,
# flipper_lenghth_mm, body_mass_g variables
# sex variable has 11 missing values


# looking for duplicate rows in the dataset
sum(duplicated(raw_data))

# the dataset does not have duplicate rows

# inspecting the categories
table(raw_data$species, useNA = "ifany")
table(raw_data$island,  useNA = "ifany")
table(raw_data$sex,     useNA = "ifany")
table(raw_data$year,    useNA = "ifany")

# plausible ranges
summary(raw_data %>% select(where(is.numeric)))

# all sizes are within real penguin sizes
# naturally, penguin bill length ranges from 32 mm to 62 mm
# naturally, penguin bill depth ranges from 13 mm to 30 mm
# naturally, penguin flipper length ranges from 172 mm to 231 mm
# naturally, penguin body mass ranges from 1000 g to 45000 g

# PRODUCING clean_data
clean_data <- raw_data %>%
  
  distinct() %>%
  
  rename(
    bill_length = bill_length_mm,
    bill_depth = bill_depth_mm,
    flipper_len = flipper_length_mm,
    body_mass = body_mass_g
  ) %>%
  
  mutate(
    # add a 0 or 1 outcome for logistic regression
    is_male = if_else(sex == "male", 1L, 0L)
  ) %>%
  
  select(
    species, island, year, sex, is_male, bill_length, bill_depth, flipper_len,
    body_mass
  )

# MISSING VALUES: no row is deleted just because one variable is missing
# 2 birds have no measurements and 11 have no recorded sex
# Each analysis below automatically uses only the birds that have 
# every variable that analysis needs

# CREATING THE CLEANED DATA FOR SUBMISSION AS A CSV
write.csv(clean_data, "penguins_clean.csv", row.names = FALSE)

# STATING WHICH OBSERVATIONS ARE AVAILABLE FOR EACH ANALYSIS
cat("\n Observations available for each analysis\n")
cat("Chi-square, multiple model, GLM (need sex):", sum(!is.na(clean_data$sex)), "\n")

cat("Correlation, simple regression, ANOVA (need mass):",
    sum(!is.na(clean_data$body_mass)), "\n")

# DESCRIPTIVE SUMMARIES AND VISUALISATIONS

# summary
clean_data %>%
  group_by(species) %>%
  summarise(n = n(), mean_mass = mean(body_mass, na.rm = TRUE),
            sd_mass = sd(body_mass, na.rm = TRUE),
            mean_flipper = mean(flipper_len, na.rm = TRUE)) %>%
  as.data.frame()

# boxplot of body mass by species
ggplot(clean_data, aes(species, body_mass, fill = species)) +
  geom_boxplot(show.legend = FALSE, na.rm = TRUE) +
  theme_minimal() +
  labs(x = NULL, 
       y = "Body mass", 
       title = "Body mass by species")

# Gentoo are the heaviest. Their median is about 5000 grams
# Adelie ans Chinstrap have a median of about 3700 grams
# Adelie and Chinstrap are almost identical
# two Chinstrap penguins are outliers
# one weighs bout 4800 grams and one at about 2700 grams but are within a 
# realistic range for penguins

# scatter and line plot of body mass versus flipper length
ggplot(clean_data, aes(flipper_len, body_mass)) +
  geom_point(aes(colour = species), na.rm = TRUE) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "black", na.rm = TRUE, se = FALSE) +
  theme_minimal() +
  labs(x = "Flipper length", 
       y = "Body mass", 
       title = "Body mass vs flipper length")

# From the line plot and scatter plot, here is a strong positive relationship
# This implies that penguins with longer flippers are heavier

# ANALYSES

# CHI-SQUARE TEST
# Research question: Is the sex ratio independent of species?

# Variables:
# species is the predictor variable and is categorical
# sex is the outcome variable and is categorical

# Null hypothesis
# sex and species are independent

# drop NA values of sex
table_chisq <- table(clean_data$species, clean_data$sex)

# looking at the sample size
cat("n =", sum(table_chisq), "\n")

# Sample size: n = 333 (11 penguins with unknown sex are dropped)

# Excecuting chi-square test
chi <- chisq.test(table_chisq)
print(chi)

# p-value = 0.976 > 0.05 so we fail to reject the null hypothesis
# There was no evidence that the sex ratio differs among species
# Males and females were sampled in almost equal numbers in all three species

# Checks: expected counts should all be 5 or more
print(round(chi$expected, 1))

# The sexes are almost perfectly balanced in every species
# Assumption check: all expected counts are above 5
# so the chi-square approximation is valid

# Effect size: Cramer's V (about 0.1 small, 0.3 medium, 0.5 large)
cat("Cramer's V =", round(sqrt(unname(chi$statistic) / 
                                 (sum(table_chisq) * (min(dim(table_chisq)) - 1))), 3), "\n")

# V = 0.012 which is negligible agreeing with the p-value; there is no association

# T-TEST: body mass by sex within one species (Adelie)
# Research question: Do male and female Adelie penguins differ in mean body mass?

# Variables: 
# the outcome variable is body_mass and is numeric
# the predictor variable is sex and is categorical

# Null hypothesis
# mean body mass of Adelie female penguins is equal to mean 
# body mass of Adelie male penguins

adelie <- clean_data %>%
  filter(species == "Adelie", !is.na(sex), !is.na(body_mass))

print(adelie %>% group_by(sex) %>% summarise(n = n(), mean =
                                               mean(body_mass), sd = sd(body_mass)))
# sample size: n = 146; birds missing sex or mass are excluded

# Excecuting the t test
tt <- t.test(body_mass ~ sex, data = adelie)
print(tt)

# p-value < 2.2e-16 < 0.01 so we reject the null hypothesis
# This suggests that there is a difference in mean body mass between
# male and female penguins

# Effect size: mean difference in grams with its 95% CI, and Cohen's d
# (about 0.2 small, 0.5 medium, 0.8 large)

sp <- sqrt(mean(tapply(adelie$body_mass, adelie$sex, var)))
cat("Mean difference (male - female):", round(diff(tt$estimate), 1), "g\n")
cat("Cohen's d:", round(abs(diff(tt$estimate)) / sp, 2), "\n")

# Cohen's d = 2.17
# Values of 0.2, 0.5 and 0.8 are usually called small, medium and large
# so this is a very large effect 
# The two sexes differ by more than two pooled standard deviations
# so there is only a little overlap between them

# boxplot of Adelie body mass by sex
ggplot(adelie, aes(sex, body_mass, fill = sex)) +
  geom_boxplot(show.legend = FALSE, outlier.shape = NA) +
  geom_jitter(width = 0.1, alpha = 0.4, show.legend = FALSE) +
  theme_minimal() +
  labs(title = "Adelie body mass by sex", 
       x = NULL, 
       y = "Body mass (g)")

# Male penguins are heavier
# The male median is about 4000 grams and the female median about 
# 3400 grams 
# This matches the means from the t-test (4,043 grams for males and 
# 3,369 grams for females)

# CORRELATION: body mass and flipper length
# Research question: How strongly are body mass and flipper length related?

# variables:
# there is no outcome variable because correlation treats both variables 
# symmetrically
# predictor variables: body_mass and flipper_len which are both numeric

cc <- clean_data %>% filter(!is.na(body_mass), !is.na(flipper_len))
cat("n =", nrow(cc), "\n")

# Sample size: n = 342 (the 2 birds with no measurements are excluded)

cor.test(cc$body_mass, cc$flipper_len)
# r = 0.871
# this suggests that penguins with longer flippers tend to be heavier

# SIMPLE LINEAR REGRESSION: body mass and flipper length
# Research question: How much does body mass change per mm of flipper length?

# variables
# body_mass is the outcome variable and is numeric
# flipper_len is the predictor variable and is numeric

simple_reg <- lm(body_mass ~ flipper_len, data = clean_data)
simple_reg

# slope = 49.69 grams per mm
# This implies tahtor each extra millimetre of flipper length, 
# body mass is on average about 50 g higher
# The 95% CI is 46.7 to 52.7 g, so the slope is estimated precisely

# R-squared = 0.759 (adjusted 0.758)
# This implies that flipper length explains about 76% of 
# the variation in body mass
# The remaining 24% is due to other factors, such as species, sex and overall size

cat("n used =", nobs(simple_reg), "\n")
summary(simple_reg)
confint(simple_reg)

# Residual diagnostics: residual vs fitted, QQ, scale-location, leverage
par(mfrow = c(2, 2)); plot(simple_reg); par(mfrow = c(1, 1)); dev.off()

# ONE-WAY ANOVA: body mass by species
# Research question: Does mean body mass differ among Adelie, Chinstrap and Gentoo?

# body_mass is the outcome variable and is numeric
# species id the predictor variable and is categorical

# Null Hypothesis
# All three species have the same mean body mass

anov <- clean_data %>% filter(!is.na(body_mass))
cat("n =", nrow(anov), "\n"); print(table(anov$species))

# sample size: n = 342

m_aov <- aov(body_mass ~ species, data = anov)
summary(m_aov)

# p < 2e-16 < 0.01 hence we reject the null hypothesis
# this suggests that mean body mass is not the same in all the three 
# species

# sum of squares: 146,864,214 is the variation in mass between species
# 72,443,483 is the variation within species

# mean squares: these are the sums of squares divided 
# by their df (73,432,107 between and 213,698 within)
# The within species figure is the noise level
# Its square root, about 462 g, is the typical spread of mass inside a species

# F = 343.6
# This implies that the variation between species is about 344 times 
# larger than expected from within species variation alone

# MULTIPLE LINEAR MODEL: mass by flipper_len, species, sex
# Research question: Does flipper length predict body mass
# after accounting for species and sex?

# Outcome variable: body_mass
# Predictor variables: flipper_len, species, sex

mm <- clean_data %>% filter(complete.cases(body_mass, flipper_len, species, sex))
cat("n =", nrow(mm), "\n")

# sample size: n = 333

mult_mod <- lm(body_mass ~ flipper_len + species + sex, data = mm)
summary(mult_mod)
confint(mult_mod)

# Flipper length: with species and sex held constant, 
# each extra millimetre of flipper goes with about 20 g more body mass
# This is a real effect, but it is much smaller than the 49.7 g in the simple regression

# Gentoo: a Gentoo penguin is about 836 g heavier than an Adelie of the same sex 
# and flipper length

# Chinstrap: about 88 g lighter than an Adelie

# Sex: a male is about 530 g heavier than a female of the same species and flipper length
# This agrees with the Adelie t-test (675 g), but the t-test did not control for flipper length

# R-squared = 0.867
# this implies that the model explains about 87% of the variation in body mass, 
# compared with about 76% for flipper length alone

# key finding
# the flipper slope dropped from 49.7 to 20.0 g per mm
# In the simple model, flipper length was partly standing in for species and sex
# Gentoo and males have both longer flippers and higher mass,so the simple 
# slope credited flipper length with differences that belong to species and sex
# Once those are in the model, flipper length keeps a smaller effect of its own

# LOGISTIC GLM: sex by bill length, bill depth, flipper length
# Research Question: Can bill and flipper measurements predict whether a penguin is male?

# Outcome variable: is_male (1 = male, 0 = female)
# predictor variables: bill_length, bill_depth, flipper_len

m3 <- glm(is_male ~ bill_length + bill_depth + flipper_len, data = clean_data,
          family = binomial)

cat("n used =", nobs(m3), "\n")

# sample size: n = 333

print(table(m3$model$is_male))  
print(summary(m3))
print(round(exp(cbind(OR = coef(m3), confint(m3)))[-1, ], 3))
pred <- as.integer(fitted(m3) > 0.5)
conf <- table(Observed = m3$model$is_male, Predicted = pred)
print(conf); cat("Accuracy =", round(sum(diag(conf)) / sum(conf), 3), "\n")


# Bill depth: Each extra millimetre of bill depth multiplies the chance of 
# being male by about 4.3 holding the other measurements constant

# Flipper length: each extra millimetre of flipper length multiplies the chance
# of being male by 1.18

# Bill length: each extra millimetre multiplies the odds by 1.10
# It is significant (p = 0.0157) but its CI (1.019 to 1.197) comes close to 1, 
# so the evidence is weaker

# All Odds Ratios are above 1 and no Confidence Interval includes 1, 
# so larger measurements go with male birds

# Model fit
# Null deviance = 461.61 to residual deviance = 250.97
# the drop of about 210.6 on 3 df is highly significant (p < 0.001)
# this implies that the model predicts sex far better

# Accuracy = 81.1%
# The model classified 81.1% of penguins correctly, 
# so these measurements carry useful but incomplete information about sex

# Sensitivity (males correctly identified) = 136/168 = 81.0%.
# Specificity (females correctly identified) = 134/165 = 81.2%