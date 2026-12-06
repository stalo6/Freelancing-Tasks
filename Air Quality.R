# LOADING THE REQUIRED PACKAGES
library(dplyr)
library(ggplot2)

# LOADING THE REQUIRED DATASET
raw_data <- datasets::airquality

# The airquality dataset consists of daily New York Air Quality Measurements
# from May to September 1973

# INSPECTING THE DATASET

raw_data
View(raw_data)
glimpse(raw_data)

# inspecting the dimensions of the dataset
dim(raw_data)

# The dataset has 153 rows and 6 columns

# inspecting the variable types of the dataset
str(raw_data)

# the data set has 6 variables
# Ozone which represents Mean ozone in parts per billion, Solar.R which represents
# Solar radiation, Wind which represents Average wind speed in miles per hour, 
# Temp which represents Maximum daily temperature in degrees, 
# Month and Day	which are all numeric

# looking for missing values
colSums(is.na(raw_data))

# looking for duplicate rows
sum(duplicated(raw_data))

# there are no duplicate rows in the dataset

# inspecting the categories
table(raw_data$Month)

# plausible ranges
summary(raw_data %>% select(where(is.numeric)))

# creating threshold: "high ozone" = 60 or more
THRESHOLD <- 60

# CREATING clean_data

clean_data <- raw_data %>%
  
  distinct() %>%
  
  rename(ozone = Ozone, solar = Solar.R,
         wind = Wind, temp = Temp,
         month = Month, day = Day) %>%
  
  mutate(month_name = factor(month, levels = 5:9,
                             labels= c("May", "June", "July",
                                       "August", "September")),
         high_ozone = if_else(ozone >= THRESHOLD, 1L, 0L)) %>%
  
  select(month, month_name, day, ozone, high_ozone, temp, wind, solar)

# MISSING VALUES
# no row is deleted just because one variable is missing
# Ozone is missing on 37 days and solar radiation on 7
# Each analysis uses only the days that have every variable that 
# analysis needs

# CREATING THE CLEANED DATA FOR SUBMISSION AS A CSV
write.csv(clean_data, "airquality_clean.csv", row.names = FALSE)

# DESCRIPTIVE SUMMARIES AND VISUALISATIONS

# summary statistics
clean_data %>%
  group_by(month_name) %>%
  summarise(days = n(), ozone_n = sum(!is.na(ozone)),
            mean_ozone = mean(ozone, na.rm = TRUE),
            sd_ozone = sd(ozone, na.rm = TRUE),
            mean_temp = mean(temp), mean_wind = mean(wind)) %>%
  as.data.frame()

# boxplot of ozone by month
ggplot(clean_data, aes(month_name, ozone)) +
  geom_boxplot(fill = "steelblue", na.rm = TRUE) +
  theme_minimal() +
  labs(x = "Month", y = "Ozone", title = "Ozone by month")

# Ozone was highest in July and August (medians about 52 to 60 ppb) and 
# much lower in May, June and September (about 18 to 23 ppb), 
# with a few very high-ozone days

# There are high outliers
# For example, one day in August is near 168 ppb and one in May is near 115 ppb
# These show that ozone is skewed, with a few very high days

# scatter and line plots of ozone by temperature
ggplot(clean_data, aes(temp, ozone)) +
  geom_point(na.rm = TRUE) +
  geom_smooth(method = "lm", formula = y ~ x, na.rm = TRUE, se = FALSE) +
  theme_minimal() +
  labs(x = "Temperature", y = "Ozone ", title = "Ozone versus temperature")

# Ozone rose with temperature; there is an upward trend
# This suggests that hotter days have more ozone
# day to day variation grew on hot days so temperature alone does not 
# predict ozone precisely

# ANALYSES

# CHI-SQUARE: month by high ozone
#  Research question: Is the share of high-ozone days different across months?

# variables
# Outcome: high_ozone which is categorical (1 = ozone >= 60 ppb, 0 = below 60ppb)
# predictor: month_name which is categorical

# Null hypothesis
# the proportion of high-ozone days is the same in every month

tab <- table(clean_data$month_name, clean_data$high_ozone)

print(tab); cat("n =", sum(tab), "\n")
# sample size: n = 116

# carrying out the chi-square test
chisqu <- chisq.test(tab)

# Checks
# expected counts should be 5 or more; if not, the code switches to 
# a simulated p-value
print(chisqu$expected, 1)
if (any(chisqu$expected < 5)) {             
  chisqu <- chisq.test(tab, simulate.p.value = TRUE, B = 10000)
}

print(chisqu)
# p-value = 9.999e-0.5 < 0.05 hence we reject the null hypothesis
# this suggests that the proportion of high-ozone days is not the same 
# in every month

# Effect size
# Cramer's V (about 0.1 small, 0.3 medium, 0.5 large)
cat("Cramer's V =", round(sqrt(unname(chisqu$statistic) / (sum(tab) * 
(min(dim(tab)) - 1))), 3), "\n")

# Cramér's V = 0.44 is a large effect
# This implies that month is strongly linked to whether a day 
# is a high-ozone day

# T-TEST: ozone in July vs September
# Research question: Is mean ozone different between July and September?

# variables
# Outcome: ozone
# predictor: month_name

# Null hypothesis
# mean ozone in July is equal to mean ozone in September

tt <- clean_data %>% filter(month_name %in% c("July", "September"), !is.na(ozone)) %>%
  mutate(month_name = droplevels(month_name))

# Checks
print(tt %>% group_by(month_name) %>%
        summarise(n = n(), mean = mean(ozone), sd = sd(ozone)))
# sample size: n = 55

# carrying out the t test
t_test <- t.test(ozone ~ month_name, data = tt)      
print(t_test)

# p-value = 0.0007361 < hence we reject the null hypothesis
# this suggests that mean ozone in July is not equal to mean ozone in 
# September

# 95 percent confidence interval (12.26467 43.06955)
# the true difference is anywhere in this range 
# It is far from 0, so July is clearly higher, 
# but the interval is wide, so the exact size is uncertain

# Effect size: mean difference in ppb with 95% CI, and Cohen's d 
# (0.2 small, 0.5 medium, 0.8 large)
sp <- sqrt(mean(tapply(tt$ozone, tt$month_name, var)))
cat("Mean difference:", round(diff(rev(t_test$estimate)), 1), "ppb (July - September)\n")
cat("Cohen's d:", round(abs(diff(t_test$estimate)) / sp, 2), "\n")

# Cohen's d = 0.98 is a large effect
# This implies the two months differ by about one standard deviation

# Ozone was significantly higher in July than in September (59.1 vs 31.4 ppb)
# The difference was 27.7 ppb 


# CORRELATION: ozone and temperature
# Research question: How strongly are ozone and daily maximum temperature 
# related?

# variables
# predictors : ozone and temp which are both numeric

corre <- clean_data %>% filter(!is.na(ozone))
cat("n =", nrow(corre), "\n")
# sample size: n = 116

print(cor.test(corre$ozone, corre$temp))

# correlation coefficient: r = 0.698
# It inicates a strong positive correlation implying that hotter days have higher ozone

# 95% Confidence Interval : (0.5913340  0.7812111)
# the true correlation is plausibly anywhere in this range
# It is well above 0, so the positive relationship is reliable

# SIMPLE LINEAR REGRESSION: ozone ~ temperature
# Research question: By how many parts per billion does ozone change 
# for each extra degree Fahrenheit?

# variables
# Outcome: ozone
# Predictor: temp

# fitting the simple linear regression model
m1 <- lm(ozone ~ temp, data = clean_data)
cat("n used =", nobs(m1), "\n")
# sample size: n = 116

# Checks and Effect size
print(summary(m1)); print(confint(m1))

# From the slope = 2.4287, Ozone increased with temperature by about 
# 2.4 ppb for every extra degree Fahrenheit

# From the Adjusted R-Squared = 0.4832, 
# Temperature explained 49% of the variation in ozone

# Residual standard error = 23.7 ppb
# this indicates that a typical prediction misses the true ozone by about 24 ppb 
# That is large compared with the average ozone of about 42 ppb 
# so temperature alone is a rough predictor

# ONE-WAY ANOVA: ozone by month
# Research question: Does mean ozone differ among the five months?

# variables
# Outcome: ozone
# Predictor: month_name

# Null hypothesis: all five months have the same mean ozone

an <- clean_data %>% filter(!is.na(ozone))
print(table(an$month_name)) 
# sample size: n = 116

# carrying out the ANOVA test
m_aov <- aov(ozone ~ month_name, data = an)
print(summary(m_aov))

# F = 8.536
# this indicates that the variation between months is about 8.5 times
#larger than the variation within months

# P = 4.83e-06 < 0.001 so we reject the null hypothesis
# this suggests that mean ozone is not the same in all months

# Mean ozone differed significantly among months 
# Ozone was about 35 ppb higher in July and August than in May, and about 28 ppb higher than in September, while May, June and September did not differ from each other

# Effect size
ss <- summary(m_aov)[[1]]$`Sum Sq`
cat("Eta squared =", round(ss[1] / sum(ss), 3), "\n")
print(TukeyHSD(m_aov))  

# Ozone was about 35 ppb higher in July and August than in May 
# and about 28 ppb higher than in September
# May, June and September did not differ from each other


par(mfrow = c(1, 2)); plot(m_aov, which = 1:2); par(mfrow = c(1, 1))

# Residuals vs fitted
# The points form vertical stripes, one for each month
# The spread is not equal
# The July and August stripes run from about −50 to +110
# May and September stay within about 25 with a few higher points
# So variances are unequal: ozone varies far more in the hot months.
# Days 25, 36 and 82 are the biggest outliers 

# Q-Q plot
# The points follow the line in the middle but lift well above it 
# in the upper tail (days 82, 25 and 36)
# This means the residuals are right-skewed
# there are a few very high ozone days

# MULTIPLE LINEAR MODEL: ozone ~ temp + wind + solar
# Research question: Which weather variables predict ozone when considered together?

# Variables 
# Outcome: ozone
# Predictors: temp, wind and solar which are all numeric

# fitting the multiple linear model
m2 <- lm(ozone ~ temp + wind + solar, data = clean_data)
cat("n used =", nobs(m2), "\n")
# sample size: n = 111

print(summary(m2)); print(confint(m2))

# Multiple R-squared:  0.6059
# this indicates that the three variables together explain about 60% 
# of the variation in ozone

# Ozone was higher on hotter days (1.65209) and sunnier days (0.05982)
# Ozone was lower on windier days (−3.33359)

# Temperature: with wind and sunlight held constant, each extra degree
# goes with about 1.7 ppb more ozone

# Wind: each extra mph goes with about 3.3 ppb less ozone
# Windy days have lower ozone

# Solar radiation: more sunlight goes with more ozone

# Residual standard error = 21.18 ppb 
# this indicates that a typical prediction misses by about 21 ppb


# LOGISTIC GLM: high ozone ~ temp + wind
# Research question: Do temperature and wind predict whether a day has high ozone?

# Variables
# Outcome: high_ozone
# Predictors: temp, wind

# Null hypothesis: each predictor has no effect on the odds of a high-ozone day

# fitting the logistic GLM 
m3 <- glm(high_ozone ~ temp + wind, data = clean_data, family = binomial)
cat("n used =", nobs(m3), "\n")
# sample size: n = 116

# Checks
print(table(m3$model$high_ozone))
print(summary(m3))

# Effect size
print(round(exp(cbind(OR = coef(m3), suppressWarnings(confint(m3))))[-1, ], 3))
pred <- as.integer(fitted(m3) > 0.5)
conf <- table(Observed = m3$model$high_ozone, Predicted = pred)
print(conf); cat("Accuracy =", round(sum(diag(conf)) / sum(conf), 3), "\n")

# Temperature:
# with wind held constant, each extra degree multiplies the 
# odds of a high-ozone day by about 1.672

# Wind: each extra mph multiplies the odds of a high ozone day  by 0.567

# Deviance fell from 134.675 (Null deviance) to 40.502 (Residual deviance)
# this is highly significant indicating temperature and wind predict
# high ozone sufficiently

# Model Accuracy = 0.931
# The model classified 93.1% of days correctly
