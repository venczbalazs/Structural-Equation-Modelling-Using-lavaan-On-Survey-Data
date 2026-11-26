# SEM3_ESS11_datacleaning+CFA.R
# 1. Data cleaning ----
# Prepare European Social Survey (ESS) Round 11 data for the CFA and SEM scripts.

# 1.1 Load packages
packages <- c(
  "lavaan",        # CFA and SEM
  "semTools",      # Measurement invariance, reliability, and SEM utilities
  "semPlot",       # SEM diagrams
  
  "tidyverse",     # Data manipulation
  
  "sjmisc",        # Frequency tables, recoding, and descriptive statistics
  "sjlabelled",    # Labelled survey data
  "sjPlot",        # Tables and model summaries
  
  "psych",         # Descriptive statistics and reliability
  "skimr",         # Data summaries
  "janitor",       # Table and variable-name cleaning
  "naniar",        # Missing-data checks
  "visdat",        # Missing-data visualization
  
  "survey",        # Survey design and weights
  "srvyr",         # Survey analysis with tidyverse syntax
  
  "writexl"        # Excel export
)

invisible(
  lapply(packages, library, character.only = TRUE)
)

# 1.2 Read the ESS data and assign the analysis weight
# The CSV path retains the original Windows folder names so it points to the same file.
sem_dat <- read.csv("ESS11e04_1.csv")

# ESS anweight combines design weights, post-stratification, and population-size
# adjustment. See Kaminska (2023), Guide to Using Weights and Sample Design, p. 4.
sem_dat$weight <- sem_dat$anweight

# 1.3 Select Germany, Poland, and Hungary
# The country variable (cntry) also defines the groups in the multigroup SEMs.
sem3 <- sem_dat %>%
  filter(cntry %in% c("DE", "PL", "HU")) %>%
  droplevels()

# Check sample size and country counts.
dim(sem3)
table(sem3$cntry)

# Inspect unweighted and weighted country frequencies.
sjmisc::frq(sem3$cntry)
sjmisc::frq(sem3$cntry, weights = sem3$weight)

# 1.4 Group the indicators by construct

# Institutional trust
inst_vars  <- c("trstprl", "trstlgl", "trstplc", "trstplt", "trstprt")

# Social connectedness
soc_vars   <- c("sclmeet", "inprdsc", "sclact")

# Generalized social trust
trust_vars <- c("ppltrst", "pplfair", "pplhlp")

# Subjective health and well-being
subj_vars  <- c("health", "happy", "hlthhmp")

# Religiosity
rel_vars   <- c("rlgdgr", "rlgatnd", "pray")

# 1.5 Recode missing responses and reverse selected scales
# ESS refusal, don't know, and no answer codes become NA. These codes vary by item.

# Institutional trust in parliament, the legal system, police, politicians, and parties
sem3 <- sem3 %>%
  mutate(
    across(
      all_of(inst_vars),
      ~ ifelse(.x %in% c(77, 88, 99), NA, .x)
    )
  )

# Social connectedness through social meetings, confidants, and relative social activity
sem3 <- sem3 %>%
  mutate(
    sclmeet = ifelse(sclmeet %in% c(77, 88, 99), NA, sclmeet),
    inprdsc = ifelse(inprdsc %in% c(77, 88, 99), NA, inprdsc),
    sclact  = ifelse(sclact %in% c(7, 8, 9), NA, sclact)
  )

# Generalized social trust, perceived fairness, and perceived helpfulness
# Higher values on the 0–10 scales indicate more trust, fairness, or helpfulness.
sem3 <- sem3 %>%
  mutate(
    across(
      all_of(trust_vars),
      ~ ifelse(.x %in% c(77, 88, 99), NA, .x)
    )
  )

# Self-rated general health, happiness, and limits on daily activities
sem3 <- sem3 %>%
  mutate(
    health  = ifelse(health %in% c(7, 8, 9), NA, health),
    happy   = ifelse(happy %in% c(77, 88, 99), NA, happy),
    hlthhmp = ifelse(hlthhmp %in% c(7, 8, 9), NA, hlthhmp)
  )

# Reverse self-rated health so that 5 means very good health and 1 means very bad health.
sem3 <- sem3 %>%
  mutate(
    health_rec = case_when(
      health == 1 ~ 5,
      health == 2 ~ 4,
      health == 3 ~ 3,
      health == 4 ~ 2,
      health == 5 ~ 1,
      is.na(health) ~ NA_real_
    )
  )

# Religiosity includes self-rated religiosity, service attendance, and prayer.
sem3 <- sem3 %>%
  mutate(
    across(
      all_of(rel_vars),
      ~ ifelse(.x %in% c(77, 88, 99), NA, .x)
    )
  )

# Reverse attendance and prayer so higher scores indicate more frequent practice.
sem3 <- sem3 %>%
  mutate(
    rlgatnd_rec = case_when(
      rlgatnd == 1 ~ 7,
      rlgatnd == 2 ~ 6,
      rlgatnd == 3 ~ 5,
      rlgatnd == 4 ~ 4,
      rlgatnd == 5 ~ 3,
      rlgatnd == 6 ~ 2,
      rlgatnd == 7 ~ 1,
      is.na(rlgatnd) ~ NA_real_
    ),
    
    pray_rec = case_when(
      pray == 1 ~ 7,
      pray == 2 ~ 6,
      pray == 3 ~ 5,
      pray == 4 ~ 4,
      pray == 5 ~ 3,
      pray == 6 ~ 2,
      pray == 7 ~ 1,
      is.na(pray) ~ NA_real_
    )
  )

subj_vars_rec <- c("health_rec", "happy", "hlthhmp")
rel_vars_rec  <- c("rlgdgr", "rlgatnd_rec", "pray_rec")

# 1.6 Prepare control variables
# Recode special responses for age, gender, and country-specific education.
# Reverse political interest so higher values indicate greater interest.
sem3 <- sem3 %>%
  mutate(
    agea_rec = ifelse(agea == 999, NA, agea),
    
    gndr_rec = ifelse(gndr == 9, NA, gndr),
    
    edlvdahu_rec = ifelse(
      edlvdahu %in% c(5555, 7777, 8888, 9999),
      NA,
      edlvdahu
    ),
    
    edlvipl_rec = ifelse(
      edlvipl %in% c(5555, 7777, 8888, 9999),
      NA,
      edlvipl
    ),
    
    educde2_rec = ifelse(
      educde2 %in% c(7777, 8888, 9999),
      NA,
      educde2
    ),
    
    polintr_clean = ifelse(polintr %in% c(7, 8, 9), NA, polintr),
    
    polintr_rec = case_when(
      polintr_clean == 1 ~ 4,
      polintr_clean == 2 ~ 3,
      polintr_clean == 3 ~ 2,
      polintr_clean == 4 ~ 1,
      is.na(polintr_clean) ~ NA_real_
    )
  )

control_vars_rec <- c(
  "agea_rec",
  "gndr_rec",
  "edlvdahu_rec",
  "edlvipl_rec",
  "educde2_rec",
  "polintr_rec"
)

all_model_vars <- c(
  inst_vars,
  soc_vars,
  trust_vars,
  subj_vars_rec,
  rel_vars_rec,
  control_vars_rec
)

all_model_vars

# Inspect weighted frequencies for the indicators and controls.
for (v in all_model_vars) {
  cat("Weighted variable:", v, "\n")
  print(sjmisc::frq(sem3[[v]], weights = sem3$weight))
}

# 2. Confirmatory factor analyses (CFAs) ----
# 2.1 Fit the baseline institutional trust model in each country
# The CFAs use robust maximum likelihood (MLR), full information maximum
# likelihood (FIML) for missing data, and the ESS analysis weight.
library(lavaan)
library(dplyr)

cfa_trust <- "InstitutionalTrust =~ trstprl + trstlgl + trstplc + trstplt + trstprt"

# Germany
dat_de <- sem3 %>% filter(cntry == "DE") %>% droplevels()

fit_cfa_de <- cfa(
  model = cfa_trust,
  data = dat_de,
  estimator = "MLR",
  missing = "fiml",
  sampling.weights = "weight",
  std.lv = TRUE,
  meanstructure = TRUE
)

summary(
  fit_cfa_de,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE
)

# Hungary
dat_hu <- sem3 %>% filter(cntry == "HU") %>% droplevels()

fit_cfa_hu <- cfa(
  model = cfa_trust,
  data = dat_hu,
  estimator = "MLR",
  missing = "fiml",
  sampling.weights = "weight",
  std.lv = TRUE,
  meanstructure = TRUE
)

summary(
  fit_cfa_hu,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE
)

# Poland
dat_pl <- sem3 %>% filter(cntry == "PL") %>% droplevels()

fit_cfa_pl <- cfa(
  model = cfa_trust,
  data = dat_pl,
  estimator = "MLR",
  missing = "fiml",
  sampling.weights = "weight",
  std.lv = TRUE,
  meanstructure = TRUE
)

summary(
  fit_cfa_pl,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE
)

# 2.2 Fit the institutional trust model with two residual covariances
# Allow residual associations between trust in the legal system and police,
# and between trust in politicians and political parties.
library(lavaan)

cfa_trust_cov2 <- '
  InstitutionalTrust =~ trstprl + trstlgl + trstplc + trstplt + trstprt

  trstlgl ~~ trstplc
  trstplt ~~ trstprt
'

# Germany
dat_de <- sem3 %>% filter(cntry == "DE") %>% droplevels()

fit_cfa_de_cov2 <- cfa(
  model = cfa_trust_cov2,
  data = dat_de,
  estimator = "MLR",
  missing = "fiml",
  sampling.weights = "weight",
  std.lv = TRUE,
  meanstructure = TRUE
)

summary(
  fit_cfa_de_cov2,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE
)

# Hungary
dat_hu <- sem3 %>% filter(cntry == "HU") %>% droplevels()

fit_cfa_hu_cov2 <- cfa(
  model = cfa_trust_cov2,
  data = dat_hu,
  estimator = "MLR",
  missing = "fiml",
  sampling.weights = "weight",
  std.lv = TRUE,
  meanstructure = TRUE
)

summary(
  fit_cfa_hu_cov2,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE
)

library(lavaan)

# Print convergence and the fit summary for Hungary.
print(lavInspect(fit_cfa_hu_cov2, "converged"))
print(lavaan::lavInspect(fit_cfa_hu_cov2, "converged"))

print(summary(
  fit_cfa_hu_cov2,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE
))

# Poland
dat_pl <- sem3 %>% filter(cntry == "PL") %>% droplevels()

fit_cfa_pl_cov2 <- cfa(
  model = cfa_trust_cov2,
  data = dat_pl,
  estimator = "MLR",
  missing = "fiml",
  sampling.weights = "weight",
  std.lv = TRUE,
  meanstructure = TRUE
)

summary(
  fit_cfa_pl_cov2,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE
)

# 2.3 Check convergence and fit for the revised CFAs
# Refit the Hungarian model using expected information and inspect robust fit.
lavInspect(fit_cfa_hu_cov2, "converged")
fit_cfa_hu_cov2_e <- update(fit_cfa_hu_cov2, information = "expected")
fitMeasures(fit_cfa_hu_cov2_e, c("cfi.robust", "tli.robust", "rmsea.robust", "srmr"))

# Report convergence, post-estimation checks, and fit measures.
check_cfa_cov2 <- function(fit, country) {
  cat("\n========== ", country, " ==========\n", sep = "")
  
  converged <- lavaan::lavInspect(fit, "converged")
  cat("Converged:", converged, "\n")
  
  if (isTRUE(converged)) {
    cat(
      "Post-estimation check:",
      lavaan::lavInspect(fit, "post.check"),
      "\n"
    )
  }
  
  # Report any error when retrieving fit measures.
  tryCatch(
    {
      print(
        lavaan::fitMeasures(
          fit,
          fit.measures = c(
            "df",
            "cfi", "tli", "rmsea",
            "cfi.robust", "tli.robust", "rmsea.robust",
            "srmr", "aic", "bic"
          )
        )
      )
    },
    error = function(e) {
      cat("Error retrieving fit measures:", conditionMessage(e), "\n")
    }
  )
}

check_cfa_cov2(fit_cfa_hu_cov2, "Hungary")
check_cfa_cov2(fit_cfa_pl_cov2, "Poland")

# Inspect optimizer output for Hungary and Poland.
cat("\nHUNGARY\n")
print(
  lavaan::lavInspect(fit_cfa_hu_cov2, "optim")
)

cat("\nPOLAND\n")
print(
  lavaan::lavInspect(fit_cfa_pl_cov2, "optim")
)

# Refit the Hungarian and Polish models with the BFGS optimizer.
fit_cfa_hu_cov2_bfgs <- update(
  fit_cfa_hu_cov2,
  optim.method = "BFGS",
  control = list(
    maxit = 10000,
    reltol = 1e-10
  ),
  check.gradient = TRUE
)

fit_cfa_pl_cov2_bfgs <- update(
  fit_cfa_pl_cov2,
  optim.method = "BFGS",
  control = list(
    maxit = 10000,
    reltol = 1e-10
  ),
  check.gradient = TRUE
)

# Apply the same diagnostics to the BFGS fits.
check_cfa_cov2(
  fit_cfa_hu_cov2_bfgs,
  "Hungary – BFGS"
)

check_cfa_cov2(
  fit_cfa_pl_cov2_bfgs,
  "Poland – BFGS"
)

print(packageVersion("lavaan"))

lavInspect(fit_cfa_hu_cov2, "converged")
fit_cfa_hu_cov2_e <- update(fit_cfa_hu_cov2, information = "expected")
fitMeasures(fit_cfa_hu_cov2_e, c("cfi.robust", "tli.robust", "rmsea.robust", "srmr"))

# Refit the Hungarian model using the equivalent one-line lavaan specification.
cfa_trust_cov2 <- "InstitutionalTrust =~ trstprl + trstlgl + trstplc + trstplt + trstprt; trstlgl ~~ trstplc; trstplt ~~ trstprt"

dat_hu <- droplevels(dplyr::filter(sem3, cntry == "HU"))

fit_cfa_hu_cov2 <- lavaan::cfa(
  model = cfa_trust_cov2,
  data = dat_hu,
  estimator = "MLR",
  missing = "fiml",
  sampling.weights = "weight",
  std.lv = TRUE,
  meanstructure = TRUE
)

print(lavaan::lavInspect(fit_cfa_hu_cov2, "converged"))

print(summary(
  fit_cfa_hu_cov2,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE
))

lavInspect(fit_cfa_hu_cov2, "converged")
fit_cfa_hu_cov2_e <- update(fit_cfa_hu_cov2, information = "expected")
fitMeasures(fit_cfa_hu_cov2_e, c("cfi.robust", "tli.robust", "rmsea.robust", "srmr"))