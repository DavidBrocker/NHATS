# Read in data

library(tidyverse)
library(haven)
library(lmerTest)

nhats <- read.csv("mock_nhats_long.csv")

nhats |> head()

lm(data = nhats, score ~ wave) |> 
  summary()

# Score and Time
m1 <- lmer(data = nhats, score ~ wave + (1 | id)) 


# SD of Intercept = 3.07, SD of Residual = 2.055. 
# F(1,1665.78077) = 521.87, p <.001. Significant effect of wave(time) on score.
# t(1665.8) = -22.84, p <.001, SE = .034. Each subsequent wave reduces the score by
# around .77 points.
# 9.437(between)/(within) (4.223) + 9.437(between) = ICC = .69
# Groups (id) are the largest source of variation
# lm SE has a larger standard error because it hasn't taken into account the 
# subsetting by participant and groups everyone together with the exception of the
# wave differences

# Possible Plot
nhats |> 
  ggplot(aes(id, score)) + 
  geom_line() + 
  facet_wrap(~wave,nrow = 5) + 
  theme_minimal()


# Different take is that the mixed model has each person establish a baseline.

# Model 2: with random slope
m2 <- lmer(data = nhats, score ~ wave + (wave | id))
# F(1,421.57) = 404.65, p < .001, SE = .038
# Wave and ID negatively correlated (-.21) where higher scores go
# with steeper decline
# Same decrease of score each subsequent wave by .77
# ICC skipped for slope models as a time element determines measurement
# Creates a person-based rate of decline

# b = -.77 +/- .42 
# Can you explain the liklihood ratio test?

anova(m1,m2,refit = FALSE)

# X2(2) = 20.78, p < .001
# Df = 2 because another parameter was added (variance of slopes) AND correlation
# between intercepts and slopes

# Model 3: Adding age_c and college
# Prediction: Adding in age and college will move the standard error to be lower
# as more comparisons will be present

m3 <- lmer(data = nhats, score ~ wave + age_c + college + (wave | id))

m3 |> anova()
m3 |> summary()
# F(1,421.92) = 406.436, p <.001, SE = .038| wave effect
# F(1,500.41) = 30.97, p < .001, SE =  .021| age effect
# F(1,500.35) = 50.667, p <.001, SE = .027 | college effect

# Person-based decline is still present in random effects
# Waves are still the strongest predictor of score decline, followed by college,
# and age.
# Fixed Effect correlations are nearly all negative save for age_c and wave (.003)
# higher scores go with lower age, and college = present participants



mod <- 
  lmer(
  data = nhats, 
  score ~ college + age_c +(wave | id)
  )






