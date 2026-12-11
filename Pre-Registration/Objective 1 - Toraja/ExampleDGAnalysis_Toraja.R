### Example code for Sevgi's Toraja paper - Ordinal DG models
### Created 27/02/2026 by Dan Major-Smith
### R version 4.4.1


## Install and load packages
rm(list=ls())
Sys.setenv(LANG = "en")

# For BRMS, make sure that Stan is installed
#install.packages("brms")
library(brms)

#install.packages("mice")
library(mice)


### Simulate data based on DAG in pre-reg document
set.seed(567)
n <- 100

## Confounders (for simplicity, will assume all confounders are independent of one another)

# Age (standardised)
AGE <- rnorm(n = n, mean = 0, sd = 1)
summary(AGE); sd(AGE)

# Sex (1 = male)
SEX <- rbinom(n = n, size = 1, prob = 0.5)
table(SEX)

# Number of years of education
FORMALED <- rpois(n = n, lambda = 8)
table(FORMALED)
summary(FORMALED); sd(FORMALED)
hist(FORMALED)

# Material insecurity
MAT <- runif(n = n, min = 0, max = 1)
hist(MAT)

# Number of children
CHILDREN <- rpois(n = n, lambda = 1)
table(CHILDREN)
summary(CHILDREN); sd(CHILDREN)


## Features of the game

# Order of games
ORDER <- rbinom(n = n, size = 1, prob = 0.5)
table(ORDER)


### Exposure variables - As described in the pre-reg doc, we're interested in the joint effect of two supernatural belief factors (punishment [2 vars] and omniscience [2 vars]) for 'ancestor spirit' local gods - All individual variables are binary, and will simulate them as generating from an unmeasured latent religiosity factor
LG_U <- rnorm(n = n, mean = 0, sd = 1)
summary(LG_U); sd(LG_U)

### Next simulate the individual variables, including causation from confounders. For ease, will simulate on natural probability scale

## Punishment variables

# Ever punishes for behaviour
LGPUNISH <- rbinom(n = n, size = 1, prob = 0.6 + (0.15 * LG_U) + (0.05 * AGE) + (-0.15 * SEX) + 
                     (-0.01 * FORMALED) + (0.05 * MAT) + (0.02 * CHILDREN))
table(LGPUNISH)

# Influences in afterlife
LGDIE <- rbinom(n = n, size = 1, prob = 0.6 + (0.15 * LG_U) + (0.05 * AGE) + (-0.15 * SEX) + 
                  (-0.01 * FORMALED) + (0.05 * MAT) + (0.02 * CHILDREN))
table(LGDIE)

# Average these variables together
LGPUN_AVE <- (LGPUNISH + LGDIE) / 2
table(LGPUN_AVE)


## Omniscience variables

# Can know thoughts/feelings
LGFEEL <- rbinom(n = n, size = 1, prob = 0.6 + (0.15 * LG_U) + (0.05 * AGE) + (-0.15 * SEX) + 
                     (-0.01 * FORMALED) + (0.05 * MAT) + (0.02 * CHILDREN))
table(LGFEEL)

# Knows what people are doing far away
LGSEE <- rbinom(n = n, size = 1, prob = 0.6 + (0.15 * LG_U) + (0.05 * AGE) + (-0.15 * SEX) + 
                  (-0.01 * FORMALED) + (0.05 * MAT) + (0.02 * CHILDREN))
table(LGSEE)

# Average these variables together
LGOMNI_AVE <- (LGFEEL + LGSEE) / 2
table(LGOMNI_AVE)



### Outcome model for DG decisions (number of coins donated to distant, out of 10) - For simplicity here, will assume additive relationship for religious belief variables

# Set the intercept parameters (want 11 responses, so 10 parameters)
b01 <- 1
b12 <- 0.5
b23 <- 0
b34 <- -0.5
b45 <- -1
b56 <- -1.5
b67 <- -2
b78 <- -2.5
b89 <- -3
b910 <- -3.5

# Cumulative probabilities
prob01 <- plogis(b01 + (log(2) * LGPUN_AVE) + (log(1.5) * LGOMNI_AVE) + 
                   (log(1.1) * AGE) + (log(0.5) * SEX) + (log(1.1) * FORMALED) + (log(0.8) * MAT) + 
                   (log(0.95) * CHILDREN) + (log(1.2) * ORDER))
prob12 <- plogis(b12 + (log(2) * LGPUN_AVE) + (log(1.5) * LGOMNI_AVE) + 
                   (log(1.1) * AGE) + (log(0.5) * SEX) + (log(1.1) * FORMALED) + (log(0.8) * MAT) + 
                   (log(0.95) * CHILDREN) + (log(1.2) * ORDER))
prob23 <- plogis(b23 + (log(2) * LGPUN_AVE) + (log(1.5) * LGOMNI_AVE) + 
                   (log(1.1) * AGE) + (log(0.5) * SEX) + (log(1.1) * FORMALED) + (log(0.8) * MAT) + 
                   (log(0.95) * CHILDREN) + (log(1.2) * ORDER))
prob34 <- plogis(b34 + (log(2) * LGPUN_AVE) + (log(1.5) * LGOMNI_AVE) + 
                   (log(1.1) * AGE) + (log(0.5) * SEX) + (log(1.1) * FORMALED) + (log(0.8) * MAT) + 
                   (log(0.95) * CHILDREN) + (log(1.2) * ORDER))
prob45 <- plogis(b45 + (log(2) * LGPUN_AVE) + (log(1.5) * LGOMNI_AVE) + 
                   (log(1.1) * AGE) + (log(0.5) * SEX) + (log(1.1) * FORMALED) + (log(0.8) * MAT) + 
                   (log(0.95) * CHILDREN) + (log(1.2) * ORDER))
prob56 <- plogis(b56 + (log(2) * LGPUN_AVE) + (log(1.5) * LGOMNI_AVE) + 
                   (log(1.1) * AGE) + (log(0.5) * SEX) + (log(1.1) * FORMALED) + (log(0.8) * MAT) + 
                   (log(0.95) * CHILDREN) + (log(1.2) * ORDER))
prob67 <- plogis(b67 + (log(2) * LGPUN_AVE) + (log(1.5) * LGOMNI_AVE) + 
                   (log(1.1) * AGE) + (log(0.5) * SEX) + (log(1.1) * FORMALED) + (log(0.8) * MAT) + 
                   (log(0.95) * CHILDREN) + (log(1.2) * ORDER))
prob78 <- plogis(b78 + (log(2) * LGPUN_AVE) + (log(1.5) * LGOMNI_AVE) + 
                   (log(1.1) * AGE) + (log(0.5) * SEX) + (log(1.1) * FORMALED) + (log(0.8) * MAT) + 
                   (log(0.95) * CHILDREN) + (log(1.2) * ORDER))
prob89 <- plogis(b89 + (log(2) * LGPUN_AVE) + (log(1.5) * LGOMNI_AVE) + 
                   (log(1.1) * AGE) + (log(0.5) * SEX) + (log(1.1) * FORMALED) + (log(0.8) * MAT) + 
                   (log(0.95) * CHILDREN) + (log(1.2) * ORDER))
prob910 <- plogis(b910 + (log(2) * LGPUN_AVE) + (log(1.5) * LGOMNI_AVE) + 
                    (log(1.1) * AGE) + (log(0.5) * SEX) + (log(1.1) * FORMALED) + (log(0.8) * MAT) + 
                    (log(0.95) * CHILDREN) + (log(1.2) * ORDER))

# Use subtraction to get probability of each category
prob0 <- 1 - prob01
prob1 <- prob01 - prob12
prob2 <- prob12 - prob23
prob3 <- prob23 - prob34
prob4 <- prob34 - prob45
prob5 <- prob45 - prob56
prob6 <- prob56 - prob67
prob7 <- prob67 - prob78
prob8 <- prob78 - prob89
prob9 <- prob89 - prob910
prob10 <- prob910

# Randomly sample from these predicted probabilities to get actual number of gifts shared
DG <- c()
for (i in 1:n) {
  DG[i] <- sample(
    x = c(0:10), 
    size = 1, 
    prob = c(prob0[i], prob1[i], prob2[i], prob3[i], prob4[i], prob5[i],
             prob6[i], prob7[i], prob8[i], prob9[i], prob10[i])
  )
}
table(DG)

# Make this an ordered factor
DG <- factor(DG, ordered = TRUE)



##################################################################################
#### Run model in BRMS

## Put data into list (Note: this treats categorical variables as indicator variables, rather than index variables)
dat <- list(
  DG = DG,
  LGPUN_AVE = LGPUN_AVE,
  LGOMNI_AVE = LGOMNI_AVE,
  AGE = AGE,
  SEX = SEX,
  FORMALED = FORMALED,
  MAT = MAT,
  CHILDREN = CHILDREN,
  ORDER = ORDER,
  N = as.integer(n)
)

str(dat)
summary(as.data.frame(dat))


### BRMS model
mod <- brm(DG ~ LGPUN_AVE + LGOMNI_AVE +
             AGE + SEX + FORMALED + MAT + CHILDREN +
             ORDER,
           family = cumulative("logit"),
           data = dat,
           prior = c(prior(normal(0, 1), class = b),
                     prior(normal(0, 2), class = Intercept)),
           iter = 2000, warmup = 1000, chains = 4, cores = 4, seed = 87654)

## Model fit statistics all look good (r-hat = 1, high ESS, and well-mixed trace-plots).
summary(mod)
#plot(mod)

## Model fit values
mod <- add_criterion(mod, "loo")
loo_add <- loo(mod)
loo_add


## Model with interaction between exposures
mod_int <- brm(DG ~ LGPUN_AVE + LGOMNI_AVE + LGPUN_AVE:LGOMNI_AVE + 
                 AGE + SEX + FORMALED + MAT + CHILDREN +
                 ORDER,
               family = cumulative("logit"),
               data = dat,
               prior = c(prior(normal(0, 1), class = b),
                         prior(normal(0, 2), class = Intercept)),
               iter = 2000, warmup = 1000, chains = 4, cores = 4, seed = 456)

## Model fit statistics all look good (r-hat = 1, high ESS, and well-mixed trace-plots)
summary(mod_int)
#plot(mod_int)

## Model fit values
mod_int <- add_criterion(mod_int, "loo")
loo_int <- loo(mod_int)
loo_int


## Compare additive and interaction models - No real improvement with inclusion of interaction terms (as expected, given data were simulated as additive)
loo_compare(loo_add, loo_int)



### G-computation (based on additive model)

## Predict outcome where all supernatural belief variables are '0'
df_sup0 <- as.data.frame(cbind(LGPUN_AVE = 0, LGOMNI_AVE = 0, 
                         AGE = AGE, SEX = SEX, FORMALED = FORMALED, MAT = MAT, CHILDREN = CHILDREN,
                         ORDER = ORDER))
head(df_sup0)

sup0 <- predict(mod, newdata = df_sup0, summary = FALSE)
head(sup0)

# Convert these back from factors to numbers of tokens
sup0_temp <- sup0
for(j in 1:length(attr(sup0, "levels"))) {
  sup0_temp[sup0 == j] <- as.numeric(attr(sup0, "levels")[j])
}
sup0 <- sup0_temp


## Predict outcome where all supernatural belief variables are '1'
df_sup1 <- as.data.frame(cbind(LGPUN_AVE = 1, LGOMNI_AVE = 1, 
                               AGE = AGE, SEX = SEX, FORMALED = FORMALED, MAT = MAT, CHILDREN = CHILDREN,
                               ORDER = ORDER))
head(df_sup1)

sup1 <- predict(mod, newdata = df_sup1, summary = FALSE)
head(sup1)

# Convert these back from factors to numbers of tokens
sup1_temp <- sup1
for(j in 1:length(attr(sup1, "levels"))) {
  sup1_temp[sup1 == j] <- as.numeric(attr(sup1, "levels")[j])
}
sup1 <- sup1_temp


## Difference between counter-factual states from each of the posterior samples
sup_diff <- rep(NA, nrow(sup0))
for (i in 1:nrow(sup0)) {
  sup_diff[i] <- mean(sup1[i, ]) - mean(sup0[i, ])
}

hist(sup_diff)
summary(sup_diff)
quantile(sup_diff, c(0.025, 0.5, 0.975))



### And on log-odds and probability scales, to make sure that results match the simulation

## If belief = 0

# Extract results on log_odds scale
log0 <- fitted(mod, newdata = df_sup0, scale = "linear", summary = FALSE)
log0

# Convert to probabilities
prob0 <- plogis(log0)
prob0


## If belief = 1

# Extract results on log_odds scale
log1 <- fitted(mod, newdata = df_sup1, scale = "linear", summary = FALSE)
log1

# Convert to probabilities
prob1 <- plogis(log1)
prob1


## Difference between counter-factual state from each of the posterior samples

# For log-odds
sup_diff_logodds <- rep(NA, nrow(log0))
for (i in 1:nrow(log0)) {
  sup_diff_logodds[i] <- mean(log1[i, ]) - mean(log0[i, ])
}

hist(sup_diff_logodds)
summary(sup_diff_logodds)
quantile(sup_diff_logodds, c(0.025, 0.5, 0.975))


# For probabilities
sup_diff_prob <- rep(NA, nrow(prob0))
for (i in 1:nrow(prob0)) {
  sup_diff_prob[i] <- mean(prob1[i, ]) - mean(prob0[i, ])
}

hist(sup_diff_prob)
summary(sup_diff_prob)
quantile(sup_diff_prob, c(0.025, 0.5, 0.975))


###################################################################################################
##### Sensitivity analyses

### Sensitivity analysis 1: Inclusion of supernatural beliefs regarding moralistic god (Puang Matua/Christian God). For simplicity here, will just assume these are correlated with local ancestor spirit beliefs, but do not cause the outcome (cooperation towards distant co-religionists)
set.seed(18241)

## Punishment variables

# Ever punishes for behaviour
MGPUNISH <- rbinom(n = n, size = 1, prob = 0.2 + (0.6 * LGPUNISH))
table(MGPUNISH)
table(LGPUNISH, MGPUNISH)

# Influences in afterlife
MGDIE <- rbinom(n = n, size = 1, prob = 0.2 + (0.6 * LGDIE))
table(MGDIE)
table(LGDIE, MGDIE)

# Average these variables together
MGPUN_AVE <- (MGPUNISH + MGDIE) / 2
table(MGPUN_AVE)
table(LGPUN_AVE, MGPUN_AVE)


## Omniscience variables

# Can know thoughts/feelings
MGFEEL <- rbinom(n = n, size = 1, prob = 0.2 + (0.6 * LGFEEL))
table(MGFEEL)
table(LGFEEL, MGFEEL)

# Knows what people are doing far away
MGSEE <- rbinom(n = n, size = 1, prob = 0.2 + (0.6 * LGSEE))
table(MGSEE)
table(LGSEE, MGSEE)

# Average these variables together
MGOMNI_AVE <- (MGFEEL + MGSEE) / 2
table(MGOMNI_AVE)
table(LGOMNI_AVE, MGOMNI_AVE)


### Run model in BRMS, now also including the moralistic supernatural belief variables

## Put data into list
dat_sens1 <- list(
  DG = DG,
  LGPUN_AVE = LGPUN_AVE,
  LGOMNI_AVE = LGOMNI_AVE,
  MGPUN_AVE = MGPUN_AVE,
  MGOMNI_AVE = MGOMNI_AVE,
  AGE = AGE,
  SEX = SEX,
  FORMALED = FORMALED,
  MAT = MAT,
  CHILDREN = CHILDREN,
  ORDER = ORDER,
  N = as.integer(n)
)

str(dat_sens1)
summary(as.data.frame(dat_sens1))


## Additive BRMS model
mod_sens1 <- brm(DG ~ LGPUN_AVE + LGOMNI_AVE +
                   MGPUN_AVE + MGOMNI_AVE +
                   AGE + SEX + FORMALED + MAT + CHILDREN +
                   ORDER,
                 family = cumulative("logit"),
                 data = dat_sens1,
                 prior = c(prior(normal(0, 1), class = b),
                           prior(normal(0, 2), class = Intercept)),
                 iter = 2000, warmup = 1000, chains = 4, cores = 4, seed = 76567)

## Model fit statistics all look good (r-hat = 1, high ESS, and well-mixed trace-plots)
summary(mod_sens1)
#plot(mod_sens1)


### G-computation

## Predict outcome where all supernatural belief variables are '0'
df_sup0 <- as.data.frame(cbind(LGPUN_AVE = 0, LGOMNI_AVE = 0, 
                               MGPUN_AVE = MGPUN_AVE, MGOMNI_AVE = MGOMNI_AVE, 
                               AGE = AGE, SEX = SEX, FORMALED = FORMALED, MAT = MAT, CHILDREN = CHILDREN,
                               ORDER = ORDER))
head(df_sup0)

sup0 <- predict(mod_sens1, newdata = df_sup0, summary = FALSE)
head(sup0)

# Convert these back from factors to numbers of tokens
sup0_temp <- sup0
for(j in 1:length(attr(sup0, "levels"))) {
  sup0_temp[sup0 == j] <- as.numeric(attr(sup0, "levels")[j])
}
sup0 <- sup0_temp


## Predict outcome where all supernatural belief variables are '1'
df_sup1 <- as.data.frame(cbind(LGPUN_AVE = 1, LGOMNI_AVE = 1, 
                               MGPUN_AVE = MGPUN_AVE, MGOMNI_AVE = MGOMNI_AVE, 
                               AGE = AGE, SEX = SEX, FORMALED = FORMALED, MAT = MAT, CHILDREN = CHILDREN,
                               ORDER = ORDER))
head(df_sup1)

sup1 <- predict(mod_sens1, newdata = df_sup1, summary = FALSE)
head(sup1)

# Convert these back from factors to numbers of tokens
sup1_temp <- sup1
for(j in 1:length(attr(sup1, "levels"))) {
  sup1_temp[sup1 == j] <- as.numeric(attr(sup1, "levels")[j])
}
sup1 <- sup1_temp


## Difference between counter-factual states from each of the posterior samples
sup_diff <- rep(NA, nrow(sup0))
for (i in 1:nrow(sup0)) {
  sup_diff[i] <- mean(sup1[i, ]) - mean(sup0[i, ])
}

hist(sup_diff)
summary(sup_diff)
quantile(sup_diff, c(0.025, 0.5, 0.975))



### And on log-odds and probability scales, to make sure that results match the simulation

## If belief = 0

# Extract results on log_odds scale
log0 <- fitted(mod_sens1, newdata = df_sup0, scale = "linear", summary = FALSE)
log0

# Convert to probabilities
prob0 <- plogis(log0)
prob0


## If belief = 1

# Extract results on log_odds scale
log1 <- fitted(mod_sens1, newdata = df_sup1, scale = "linear", summary = FALSE)
log1

# Convert to probabilities
prob1 <- plogis(log1)
prob1


## Difference between counter-factual state from each of the posterior samples

# For log-odds
sup_diff_logodds <- rep(NA, nrow(log0))
for (i in 1:nrow(log0)) {
  sup_diff_logodds[i] <- mean(log1[i, ]) - mean(log0[i, ])
}

hist(sup_diff_logodds)
summary(sup_diff_logodds)
quantile(sup_diff_logodds, c(0.025, 0.5, 0.975))


# For probabilities
sup_diff_prob <- rep(NA, nrow(prob0))
for (i in 1:nrow(prob0)) {
  sup_diff_prob[i] <- mean(prob1[i, ]) - mean(prob0[i, ])
}

hist(sup_diff_prob)
summary(sup_diff_prob)
quantile(sup_diff_prob, c(0.025, 0.5, 0.975))


##############################################################################################
#### Next to extend this to include missing data and multiple imputation

### Is relatively easy - Just run the model in each imputed dataset, store the posterior probabilities for each level of the marginal contrast in each, then combine all posterior probabilities together and sample the difference/contrasts from these.


### Add some missing data to some of the religious belief variables
set.seed(1232123)

LGPUNISH_M <- ifelse(rbinom(n = n, size = 1, prob = 0.05) == 1,
                     NA, LGPUNISH)
table(LGPUNISH_M, useNA = "ifany")

LGDIE_M <- ifelse(rbinom(n = n, size = 1, prob = 0.05) == 1,
                  NA, LGDIE)
table(LGPUNISH_M, useNA = "ifany")

LGFEEL_M <- ifelse(rbinom(n = n, size = 1, prob = 0.05) == 1,
                   NA, LGFEEL)
table(LGFEEL_M, useNA = "ifany")

LGSEE_M <- ifelse(rbinom(n = n, size = 1, prob = 0.05) == 1,
                  NA, LGSEE)
table(LGSEE_M, useNA = "ifany")

LGPUN_AVE_M <- rowMeans(matrix(c(LGPUNISH_M, LGDIE_M), ncol = 2), na.rm = FALSE)
table(LGPUN_AVE_M, useNA = "ifany")

LGOMNI_AVE_M <- rowMeans(matrix(c(LGFEEL_M, LGSEE_M), ncol = 2), na.rm = FALSE)
table(LGOMNI_AVE_M, useNA = "ifany")


## Combine data into a dataframe
dat <- as.data.frame(cbind(DG = DG,
                           LGPUNISH_M = LGPUNISH_M,
                           LGDIE_M = LGDIE_M,
                           LGFEEL_M = LGFEEL_M,
                           LGSEE_M = LGSEE_M,
                           LGPUN_AVE_M = LGPUN_AVE_M,
                           LGOMNI_AVE_M = LGOMNI_AVE_M,
                           MGPUN_AVE = MGPUN_AVE,
                           MGOMNI_AVE = MGOMNI_AVE,
                           AGE = AGE,
                           SEX = SEX,
                           FORMALED = FORMALED,
                           MAT = MAT,
                           CHILDREN = CHILDREN,
                           ORDER = ORDER))

# And code binary variables as factors (for MICE to work with logistic regression)
dat$DG <- factor(dat$DG, ordered = TRUE)
dat$LGPUNISH_M <- as.factor(dat$LGPUNISH_M)
dat$LGDIE_M <- as.factor(dat$LGDIE_M)
dat$LGFEEL_M <- as.factor(dat$LGFEEL_M)
dat$LGSEE_M <- as.factor(dat$LGSEE_M)
dat$SEX <- as.factor(dat$SEX)
dat$ORDER <- as.factor(dat$ORDER)

head(dat)
summary(dat)
str(dat)


## Set up imputations - Change 'LGPUN_AVE_M' and 'LGOMNI_AVE_M' from PMM to passively impute (as is just based on mean of two prior variables)
meth <- make.method(dat)
meth["LGPUN_AVE_M"] <- "~ I(((as.numeric(LGPUNISH_M) - 1) + (as.numeric(LGDIE_M) - 1)) / 2)"
meth["LGOMNI_AVE_M"] <- "~ I(((as.numeric(LGFEEL_M) - 1) + (as.numeric(LGSEE_M) - 1)) / 2)"
meth

## Specify formulae for imputing each variable - Will include interaction between Punishment and Omniscience mini-scales for focal deity to make sure is compatible with all substantive analysis models
form <- make.formulas(dat)
form$LGPUNISH_M <- as.formula(LGPUNISH_M ~ SEX + AGE + FORMALED + CHILDREN + MAT + 
                                LGDIE_M + LGOMNI_AVE_M +
                                MGPUN_AVE + MGOMNI_AVE + ORDER +
                                DG + DG:LGOMNI_AVE_M)
form$LGDIE_M <- as.formula(LGDIE_M ~ SEX + AGE + FORMALED + CHILDREN + MAT + 
                             LGPUNISH_M + LGOMNI_AVE_M +
                             MGPUN_AVE + MGOMNI_AVE + ORDER +
                             DG + DG:LGOMNI_AVE_M)
form$LGFEEL_M <- as.formula(LGFEEL_M ~ SEX + AGE + FORMALED + CHILDREN + MAT + 
                              LGPUN_AVE_M + LGSEE_M +
                              MGPUN_AVE + MGOMNI_AVE + ORDER +
                              DG + DG:LGPUN_AVE_M)
form$LGSEE_M <- as.formula(LGSEE_M ~ SEX + AGE + FORMALED + CHILDREN + MAT + 
                             LGPUN_AVE_M + LGFEEL_M +
                             MGPUN_AVE + MGOMNI_AVE + ORDER +
                             DG + DG:LGPUN_AVE_M)
form

# Visit sequence - Make sure passively-imputed 'punishment' and 'omniscience' scales are after the individual variables (they are)
visit <- make.visitSequence(dat)
visit

# Test imputation to check formulas and that no obvious errors
test <- mice(dat, m = 5, maxit = 0, method = meth, formulas = form, visitSequence = visit)
test$loggedEvents


## Run imputations - 20 imputations as approx. 20% cases with missing data
imp <- mice(dat, m = 20, maxit = 10, 
            method = meth, formulas = form, visitSequence = visit,
            seed = 13232, print = TRUE)


## Check imputations worked correctly
imp1 <- complete(imp, 1)

head(dat, n = 10L)
head(imp1, n = 10L)


### Main analysis

## Additive model
mod_mi <- brm_multiple(DG ~ LGPUN_AVE_M + LGOMNI_AVE_M +
                         AGE + SEX + FORMALED + MAT + CHILDREN +
                         ORDER,
                       family = cumulative("logit"),
                       data = imp,
                       prior = c(prior(normal(0, 1), class = b),
                                 prior(normal(0, 2), class = Intercept)),
                       iter = 2000, warmup = 1000, chains = 4, cores = 4, seed = 234323,
                       combine = FALSE)

# Combine results across imputed datasets
combine_models(mlist = mod_mi, check_data = FALSE)

## To note: r-hat and effective sample size values may indicate poor fitting and convergence issues, but this is because different imputed datasets have different values, so may not give exactly the same results - This is completely normal (and to be expected with MI!), so is likely a false positive. Still, worth checking that each individual chain converged, just to make sure
summary(mod_mi[[1]])
summary(mod_mi[[2]])


## Model with interaction between exposures
mod_mi_int <- brm_multiple(DG ~ LGPUN_AVE_M + LGOMNI_AVE_M +
                             LGPUN_AVE_M:LGOMNI_AVE_M +
                             AGE + SEX + FORMALED + MAT + CHILDREN +
                             ORDER,
                           family = cumulative("logit"),
                           data = imp,
                           prior = c(prior(normal(0, 1), class = b),
                                     prior(normal(0, 2), class = Intercept)),
                           iter = 2000, warmup = 1000, chains = 4, cores = 4, seed = 12323212,
                           combine = FALSE)

# Combine results across imputed datasets
combine_models(mlist = mod_mi_int, check_data = FALSE)


### Compare average model fit across all imputed datasets to see whether improves with interaction term

# Extract imputed datasets
imp_all <- complete(imp, action = "all")
str(imp_all)

LOO_base <- rep(NA, length(imp_all))
LOO_int <- rep(NA, length(imp_all))
LOO_worseMod <- rep(NA, length(imp_all))
LOO_diff <- rep(NA, length(imp_all))
LOO_SE_diff <- rep(NA, length(imp_all))

for (i in 1:length(imp_all)) {
  print(paste0("On imputed dataset: ", i))
  
  # Extract ith dataset
  temp <- imp_all[[i]]
  
  # LOO for additive model
  mod_mi[[i]] <- add_criterion(mod_mi[[i]], "loo")
  loo_imp <- loo(mod_mi[[i]])
  LOO_base[i] <- loo_imp$estimates["elpd_loo", "Estimate"]
  
  # LOO for interaction model
  mod_mi_int[[i]] <- add_criterion(mod_mi_int[[i]], "loo")
  loo_imp_int <- loo(mod_mi_int[[i]])
  LOO_int[i] <- loo_imp_int$estimates["elpd_loo", "Estimate"]
  
  # LOO diff and SE
  loo_comp <- loo_compare(loo_imp, loo_imp_int)
  LOO_worseMod[i] <- ifelse(LOO_base[i] < LOO_int[i], "Base", "Int")
  LOO_diff[i] <- loo_comp[2, 1]
  LOO_SE_diff[i] <- loo_comp[2, 2]
}  

# Mean of LOO statistics - For difference, make sure have the same base category of the worse-fitting model (on average)
mean(LOO_base)
mean(LOO_int)
table(LOO_worseMod)
worseMod <- ifelse(mean(LOO_base) < mean(LOO_int), "Base", "Int")
LOO_diff <- ifelse(LOO_worseMod == worseMod, LOO_diff, abs(LOO_diff))
mean(LOO_diff)
mean(LOO_SE_diff)


## G-computation (based on additive model)
set.seed(21232)

### Will have to loop over each imputed dataset and store contrasts, then combine together afterwards

# Set up lists to store results in
sup0 <- list()
sup1 <- list()

# Predict outcome where all supernatural belief variables are '0' and '1' for each imputed dataset
for (i in 1:length(imp_all)) {
  print(paste0("On imputed dataset: ", i))
  
  # Extract ith dataset
  temp <- imp_all[[i]]
  
  ## Exposures at 0
  temp$LGPUN_AVE_M <- 0
  temp$LGOMNI_AVE_M <- 0
  sup0_temp <- predict(mod_mi_int[[i]], newdata = temp, summary = FALSE)
  
  # Convert these back from factors to numbers of tokens
  sup0_temp2 <- sup0_temp
  for(j in 1:length(attr(sup0_temp, "levels"))) {
    sup0_temp2[sup0_temp == j] <- as.numeric(attr(sup0_temp, "levels")[j])
  }
  sup0_temp <- sup0_temp2
  
  sup0[[i]] <- sup0_temp
  
  
  ## Exposures at 1
  temp$LGPUN_AVE_M <- 1
  temp$LGOMNI_AVE_M <- 1
  sup1_temp <- predict(mod_mi_int[[i]], newdata = temp, summary = FALSE)
  
  # Convert these back from factors to numbers of tokens
  sup1_temp2 <- sup1_temp
  for(j in 1:length(attr(sup1_temp, "levels"))) {
    sup1_temp2[sup1_temp == j] <- as.numeric(attr(sup1_temp, "levels")[j])
  }
  sup1_temp <- sup1_temp2
  
  sup1[[i]] <- sup1_temp
}


## Combine posterior samples together
sup0_all <- do.call(rbind, sup0)
sup1_all <- do.call(rbind, sup1)

# Difference between counter-factual states from each of the posterior samples
DG.L_0 <- rep(NA, nrow(sup0_all))
DG.L_1 <- rep(NA, nrow(sup0_all))
diff_DG.L <- rep(NA, nrow(sup0_all))
for (i in 1:nrow(sup0_all)) {
  DG.L_0[i] <- mean(sup0_all[i, ])
  DG.L_1[i] <- mean(sup1_all[i, ])
  diff_DG.L[i] <- DG.L_1[i] - DG.L_0[i]
}

plot(density(diff_DG.L), main = "DG (additive model)", xlab = "Marginal difference in cooperation to DISTANT")
summary(diff_DG.L)
quantile(diff_DG.L, c(0.025, 0.5, 0.975))

quantile(DG.L_0, c(0.025, 0.5, 0.975))
quantile(DG.L_1, c(0.025, 0.5, 0.975))


### And repeat for sensitivity analysis 1 (with MG beliefs as additional covariate)
mod_mi_sens1 <- brm_multiple(DG ~ LGPUN_AVE_M + LGOMNI_AVE_M +
                               MGPUN_AVE + MGOMNI_AVE +
                               AGE + SEX + FORMALED + MAT + CHILDREN +
                               ORDER,
                             family = cumulative("logit"),
                             data = imp,
                             prior = c(prior(normal(0, 1), class = b),
                                       prior(normal(0, 2), class = Intercept)),
                             iter = 2000, warmup = 1000, chains = 4, cores = 4, seed = 1454,
                             combine = FALSE)

# Combine results across imputed datasets
combine_models(mlist = mod_mi_sens1, check_data = FALSE)


## G-computation (based on additive model)
set.seed(356575)

### Will have to loop over each imputed dataset and store contrasts, then combine together afterwards

# Set up lists to store results in
sup0 <- list()
sup1 <- list()

# Predict outcome where all supernatural belief variables are '0' and '1' for each imputed dataset
for (i in 1:length(imp_all)) {
  print(paste0("On imputed dataset: ", i))
  
  # Extract ith dataset
  temp <- imp_all[[i]]
  
  ## Exposures at 0
  temp$LGPUN_AVE_M <- 0
  temp$LGOMNI_AVE_M <- 0
  sup0_temp <- predict(mod_mi_sens1[[i]], newdata = temp, summary = FALSE)
  
  # Convert these back from factors to numbers of tokens
  sup0_temp2 <- sup0_temp
  for(j in 1:length(attr(sup0_temp, "levels"))) {
    sup0_temp2[sup0_temp == j] <- as.numeric(attr(sup0_temp, "levels")[j])
  }
  sup0_temp <- sup0_temp2
  
  sup0[[i]] <- sup0_temp
  
  
  ## Exposures at 1
  temp$LGPUN_AVE_M <- 1
  temp$LGOMNI_AVE_M <- 1
  sup1_temp <- predict(mod_mi_sens1[[i]], newdata = temp, summary = FALSE)
  
  # Convert these back from factors to numbers of tokens
  sup1_temp2 <- sup1_temp
  for(j in 1:length(attr(sup1_temp, "levels"))) {
    sup1_temp2[sup1_temp == j] <- as.numeric(attr(sup1_temp, "levels")[j])
  }
  sup1_temp <- sup1_temp2
  
  sup1[[i]] <- sup1_temp
}


## Combine posterior samples together
sup0_all <- do.call(rbind, sup0)
sup1_all <- do.call(rbind, sup1)

# Difference between counter-factual states from each of the posterior samples
DG.L_0 <- rep(NA, nrow(sup0_all))
DG.L_1 <- rep(NA, nrow(sup0_all))
diff_DG.L <- rep(NA, nrow(sup0_all))
for (i in 1:nrow(sup0_all)) {
  DG.L_0[i] <- mean(sup0_all[i, ])
  DG.L_1[i] <- mean(sup1_all[i, ])
  diff_DG.L[i] <- DG.L_1[i] - DG.L_0[i]
}

plot(density(diff_DG.L), main = "DG (additive model - Sens 1)", xlab = "Marginal difference in cooperation to DISTANT")
summary(diff_DG.L)
quantile(diff_DG.L, c(0.025, 0.5, 0.975))

quantile(DG.L_0, c(0.025, 0.5, 0.975))
quantile(DG.L_1, c(0.025, 0.5, 0.975))

