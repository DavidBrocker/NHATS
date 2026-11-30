# Mock NHATS-style data for learning lmer()
# Structure: persons (level 2) measured across waves (level 1), i.e. long format.
# Outcome: a cognition-like score that declines with time, differently for each person.

library(lme4)
library(lmerTest)   # adds p-values to summary(); install.packages("lmerTest") if needed

set.seed(2026)

# ---- 1. TRUE parameters (what we hope lmer recovers) -----------------------
n_persons <- 500
n_waves   <- 5            # like NHATS rounds, 1 year apart

b0_true      <- 20        # mean score at baseline for a "reference" person
b_time_true  <- -0.8      # average yearly change
b_age_true   <- -0.15     # per year of baseline age above 75
b_educ_true  <- 2.0       # college vs. no college
sd_int_true  <- 3.0       # between-person SD of intercepts
sd_slope_true <- 0.4      # between-person SD of slopes
cor_int_slope <- -0.3     # people starting higher decline faster
sd_resid_true <- 2.0      # within-person noise

# ---- 2. Person-level data (one row per person) ------------------------------
persons <- data.frame(
  id      = 1:n_persons,
  age0    = round(rnorm(n_persons, 78, 6)),
  college = rbinom(n_persons, 1, 0.4)
)
persons$age_c <- persons$age0 - 75   # centered so intercept is meaningful

# Correlated random intercepts and slopes
Sigma <- matrix(c(sd_int_true^2,
                  cor_int_slope * sd_int_true * sd_slope_true,
                  cor_int_slope * sd_int_true * sd_slope_true,
                  sd_slope_true^2), 2, 2)
re <- MASS::mvrnorm(n_persons, mu = c(0, 0), Sigma = Sigma)
persons$u_int   <- re[, 1]
persons$u_slope <- re[, 2]

# ---- 3. Expand to long format (one row per person-wave) --------------------
dat <- merge(persons, data.frame(wave = 0:(n_waves - 1)), by = NULL)
dat <- dat[order(dat$id, dat$wave), ]

dat$score <- with(dat,
  (b0_true + u_int) +
  (b_time_true + u_slope) * wave +
  b_age_true  * age_c +
  b_educ_true * college +
  rnorm(nrow(dat), 0, sd_resid_true)
)

# ---- 4. Add NHATS-like missingness (dropout: people leave and don't return) -
# dropout_wave = number of waves a person contributes (1 = baseline only, 5 = all)
dropout_wave <- sample(1:n_waves, n_persons, replace = TRUE,
                       prob = c(.05, .08, .10, .12, .65))
dat <- dat[dat$wave < dropout_wave[dat$id], ]

dat <- dat[, c("id", "wave", "score", "age0", "age_c", "college")]
write.csv(dat, "mock_nhats_long.csv", row.names = FALSE)

cat("Rows:", nrow(dat), " Persons:", length(unique(dat$id)), "\n")
head(dat, 12)

# ---- 5. Fit models, building up in complexity ------------------------------

# (a) Null / unconditional means model: how much variance is BETWEEN people?
m0 <- lmer(score ~ 1 + (1 | id), data = dat)
summary(m0)
# ICC = var(intercept) / (var(intercept) + var(residual))
vc <- as.data.frame(VarCorr(m0))
vc$vcov[1] / sum(vc$vcov)

# (b) Add time as fixed effect, random intercept only
m1 <- lmer(score ~ wave + (1 | id), data = dat)

# (c) Random intercept AND random slope for time (the usual growth model)
#     (wave | id) = each person gets their own intercept and own slope,
#     and the two are allowed to correlate.
m2 <- lmer(score ~ wave + (wave | id), data = dat)

# (d) Add person-level predictors (baseline age, education)
m3 <- lmer(score ~ wave + age_c + college + (wave | id), data = dat)
summary(m3)

# (e) Do predictors change the RATE of decline? (cross-level interaction)
m4 <- lmer(score ~ wave * college + age_c + (wave | id), data = dat)
summary(m4)

# ---- 6. Compare models and check against truth ------------------------------
anova(m0, m1, m2, m3)   # likelihood-ratio tests (refits with ML)

fixef(m3)               # compare to b0=20, time=-0.8, age=-0.15, college=2.0
VarCorr(m3)             # compare to SDs 3.0 (int), 0.4 (slope), corr -0.3, resid 2.0

# Person-specific estimates (BLUPs) for the first few people
head(ranef(m3)$id)
head(coef(m3)$id)       # fixed + random = each person's own intercept/slope

# ---- 7. Quick diagnostics ---------------------------------------------------
plot(m3)                          # residuals vs fitted
qqnorm(resid(m3)); qqline(resid(m3))
