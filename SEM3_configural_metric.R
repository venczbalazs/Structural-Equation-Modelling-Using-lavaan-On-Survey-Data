# sem3_configural_metric.R
# 3. Multigroup SEM without control variables ----

library(lavaan)
library(dplyr)
library(writexl)

# Run the data cleaning and CFA script to prepare sem3.
source("SEM3_ESS11_datacleaning+CFA.R", encoding = "UTF-8")

# 3.1 Check the country groups and required variables
table(sem3$cntry)

sem3 <- sem3 %>%
  filter(cntry %in% c("DE", "HU", "PL")) %>%
  droplevels()

table(sem3$cntry)

model_vars_mg <- c(
  "cntry",
  "anweight",
  
  # Institutional trust
  "trstprl", "trstlgl", "trstplc", "trstplt", "trstprt",
  
  # Social connectedness
  "sclmeet", "inprdsc", "sclact",
  
  # Social trust
  "ppltrst", "pplfair", "pplhlp",
  
  # Subjective health and well-being
  "health_rec", "happy", "hlthhmp",
  
  # Religiosity
  "rlgdgr", "rlgatnd_rec", "pray_rec"
)

# List any required variables missing from sem3.
setdiff(model_vars_mg, names(sem3))

# 3.2 Fit the original configural SEM
# Use the same factor structure in each country and allow the loadings to vary.
# Regress institutional trust on the other four latent factors.
model_sem_mg <- '
  institutional_trust =~ trstprl + trstlgl + trstplc + trstplt + trstprt

  social_connectedness =~ sclmeet + inprdsc + sclact

  social_trust =~ ppltrst + pplfair + pplhlp

  subj_health =~ health_rec + happy + hlthhmp

  religiosity =~ rlgdgr + rlgatnd_rec + pray_rec

  institutional_trust ~ social_connectedness + social_trust + subj_health + religiosity
'

fit_sem_mg_configural <- sem(
  model_sem_mg,
  data = sem3,
  group = "cntry",
  estimator = "MLR",
  missing = "fiml",
  sampling.weights = "anweight",
  std.lv = TRUE,
  meanstructure = TRUE
)

summary(
  fit_sem_mg_configural,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE
)

# Inspect modification indices as a diagnostic.
# The source notes identify fit_sem_mg_configural as the intended fit object.
# A modification index estimates how much the model’s chi-square statistic would decrease 
#if a currently fixed or constrained parameter were freely estimated, helping identify potential improvements in model fit.
modindices(
  fit_mg_configural,
  sort = TRUE,
  maximum.number = 20
)

# 3.3 Fit the original metric measurement model
model_mg_measurement <- '

  # Measurement model

  institutional_trust =~
    trstprl + trstlgl + trstplc + trstplt + trstprt

  social_connectedness =~
    sclmeet + inprdsc + sclact

  social_trust =~
    ppltrst + pplfair + pplhlp

  subj_health =~
    health_rec + happy + hlthhmp

  religiosity =~
    rlgdgr + rlgatnd_rec + pray_rec

'

# Constrain factor loadings to equality across Germany, Hungary, and Poland.
fit_mg_measurement <- sem(
  model_mg_measurement,
  data = sem3,
  group = "cntry",
  group.equal = c("loadings"),
  estimator = "MLR",
  missing = "fiml",
  sampling.weights = "anweight",
  std.lv = TRUE,
  meanstructure = TRUE
)

summary(
  fit_mg_measurement,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE
)

# Inspect modification indices for the measurement model.
# The source notes identify maximum.number as the intended argument name.
modindices(
  fit_mg_measurement,
  sort = TRUE,
  maximusm.number = 20
)

# Run the original scaled likelihood-ratio comparison.
# The Satorra & Bentler chi-square test allows you to measure if one model's goodness of fit is significantly different from another one
# in this case fit_mg_measurement is significantly worse then fit_sem_mg_configural
lavTestLRT(
  fit_sem_mg_configural,
  fit_mg_measurement,
  method = "satorra.bentler.2001"
)

# 3.4 Fit configural and metric SEMs with two residual covariances

# Repeat the data checks for the revised specification.
table(sem3$cntry)

sem3 <- sem3 %>%
  filter(cntry %in% c("DE", "HU", "PL")) %>%
  droplevels()

table(sem3$cntry)

model_vars_mg <- c(
  "cntry",
  "anweight",
  
  # Institutional trust
  "trstprl", "trstlgl", "trstplc", "trstplt", "trstprt",
  
  # Social connectedness
  "sclmeet", "inprdsc", "sclact",
  
  # Social trust
  "ppltrst", "pplfair", "pplhlp",
  
  # Subjective health and well-being
  "health_rec", "happy", "hlthhmp",
  
  # Religiosity
  "rlgdgr", "rlgatnd_rec", "pray_rec"
)

setdiff(model_vars_mg, names(sem3))

model_sem_mg <- '
  institutional_trust =~ trstprl + trstlgl + trstplc + trstplt + trstprt

  social_connectedness =~ sclmeet + inprdsc + sclact

  social_trust =~ ppltrst + pplfair + pplhlp

  subj_health =~ health_rec + happy + hlthhmp

  religiosity =~ rlgdgr + rlgatnd_rec + pray_rec

  institutional_trust ~ social_connectedness + social_trust + subj_health + religiosity
'

# Add residual covariances for legal-system and police trust,
# and for politician and political-party trust.
model_sem_mg_cov2 <- paste(
  model_sem_mg,
  "trstlgl ~~ trstplc",
  "trstplt ~~ trstprt",
  sep = "\n"
)

# Fit the revised configural SEM with country-specific loadings.
fit_sem_mg_configural_cov2 <- sem(
  model_sem_mg_cov2,
  data = sem3,
  group = "cntry",
  group.label = c("DE", "HU", "PL"),
  estimator = "MLR",
  missing = "fiml",
  sampling.weights = "anweight",
  std.lv = TRUE,
  meanstructure = TRUE
)

summary(
  fit_sem_mg_configural_cov2,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE
)

# Fit the revised metric SEM with equal loadings across countries.
fit_sem_mg_metric_cov2 <- sem(
  model_sem_mg_cov2,
  data = sem3,
  group = "cntry",
  group.label = c("DE", "HU", "PL"),
  group.equal = "loadings",
  estimator = "MLR",
  missing = "fiml",
  sampling.weights = "anweight",
  std.lv = TRUE,
  meanstructure = TRUE
)

summary(
  fit_sem_mg_metric_cov2,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE
)

# Compare fit measures and run a scaled likelihood-ratio test.
lavaan::fitMeasures(fit_sem_mg_configural_cov2, c("df", "cfi.robust", "tli.robust", "rmsea.robust", "srmr", "aic", "bic"))
lavaan::fitMeasures(fit_sem_mg_metric_cov2, c("df", "cfi.robust", "tli.robust", "rmsea.robust", "srmr", "aic", "bic"))

lavTestLRT(
  fit_sem_mg_configural_cov2,
  fit_sem_mg_metric_cov2,
  method = "satorra.bentler.2001"
)
