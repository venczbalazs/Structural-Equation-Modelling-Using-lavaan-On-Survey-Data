# sem3_configural_metric_controls.R
# 4. Multigroup SEM with control variables ----

library(lavaan)
library(dplyr)
library(writexl)


# The supplied cleaning and CFA script is named SEM3_ESS11_datacleaning+CFA.R.
source("SEM3_ESS11_datacleaning+CFA.R", encoding = "UTF-8")

# 4.1 Check the three-country analysis sample
table(sem3$cntry)

sem3 <- sem3 %>%
  filter(cntry %in% c("DE", "HU", "PL")) %>%
  droplevels()

table(sem3$cntry)

# 4.2 Prepare and check the control variables
# Combine country-specific education variables and code female as 1 and male as 0.
# Standardize age, education, and political interest within each country.
sem3 <- sem3 %>%
  mutate(
    educ_rec = case_when(
      cntry == "DE" ~ educde2_rec,
      cntry == "PL" ~ edlvipl_rec,
      cntry == "HU" ~ edlvdahu_rec,
      TRUE ~ NA_real_
    ),
    
    female = case_when(
      gndr_rec == 1 ~ 0,
      gndr_rec == 2 ~ 1,
      TRUE ~ NA_real_
    )
  ) %>%
  group_by(cntry) %>%
  mutate(
    age_z = as.numeric(scale(agea_rec)),
    educ_z = as.numeric(scale(educ_rec)),
    polintr_z = as.numeric(scale(polintr_rec))
  ) %>%
  ungroup()

model_vars_controls <- c(
  "cntry", "anweight",
  
  # Institutional trust
  "trstprl", "trstlgl", "trstplc", "trstplt", "trstprt",
  
  # Social connectedness
  "sclmeet", "inprdsc", "sclact",
  
  # Social trust
  "ppltrst", "pplfair", "pplhlp",
  
  # Subjective health and well-being
  "health_rec", "happy", "hlthhmp",
  
  # Religiosity
  "rlgdgr", "rlgatnd_rec", "pray_rec",
  
  # Control variables
  "age_z", "female", "educ_z", "polintr_z"
)

# An empty result means all required variables are present.
setdiff(model_vars_controls, names(sem3))

# Count missing values across the model variables.
missing_table_controls <- sem3 %>%
  select(all_of(model_vars_controls)) %>%
  summarise(across(everything(), ~ sum(is.na(.))))

missing_table_controls

# Summarize missing controls and check centering within each country.
sem3 %>%
  group_by(cntry) %>%
  summarise(
    n = n(),
    age_missing = sum(is.na(age_z)),
    female_missing = sum(is.na(female)),
    educ_missing = sum(is.na(educ_z)),
    polintr_missing = sum(is.na(polintr_z)),
    age_mean = mean(age_z, na.rm = TRUE),
    educ_mean = mean(educ_z, na.rm = TRUE),
    polintr_mean = mean(polintr_z, na.rm = TRUE)
  )

# 4.3 Specify and fit the configural SEM
model_sem_mg_controls <- '
  institutional_trust =~ trstprl + trstlgl + trstplc + trstplt + trstprt

  social_connectedness =~ sclmeet + inprdsc + sclact

  social_trust =~ ppltrst + pplfair + pplhlp

  subj_health =~ health_rec + happy + hlthhmp

  religiosity =~ rlgdgr + rlgatnd_rec + pray_rec

  institutional_trust ~ social_connectedness + social_trust + subj_health + religiosity +
    age_z + female + educ_z + polintr_z
'

# Use the same factor structure in all three countries and estimate loadings by country.
fit_sem_mg_controls_configural <- sem(
  model_sem_mg_controls,
  data = sem3,
  group = "cntry",
  estimator = "MLR",
  missing = "fiml",
  sampling.weights = "anweight",
  std.lv = TRUE,
  meanstructure = TRUE,
  fixed.x = FALSE
)

summary(
  fit_sem_mg_controls_configural,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE
)

# Inspect modification indices for the configural model.
modindices(
  fit_sem_mg_controls_configural,
  sort = TRUE,
  maximum.number = 20
)

# 4.4 Fit the metric SEM
model_sem_mg_controls <- '
  institutional_trust =~ trstprl + trstlgl + trstplc + trstplt + trstprt

  social_connectedness =~ sclmeet + inprdsc + sclact

  social_trust =~ ppltrst + pplfair + pplhlp

  subj_health =~ health_rec + happy + hlthhmp

  religiosity =~ rlgdgr + rlgatnd_rec + pray_rec

  institutional_trust ~ social_connectedness + social_trust + subj_health + religiosity +
    age_z + female + educ_z + polintr_z
'

# Constrain the factor loadings to equality across countries.
# Regression paths remain freely estimated by country.
fit_sem_mg_controls_metric <- sem(
  model_sem_mg_controls,
  data = sem3,
  group = "cntry",
  group.equal = c("loadings"),
  estimator = "MLR",
  missing = "fiml",
  sampling.weights = "anweight",
  std.lv = TRUE,
  meanstructure = TRUE,
  fixed.x = FALSE
)

summary(
  fit_sem_mg_controls_metric,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE
)

# Revisit the configural model modification indices before adding residual covariances.
modindices(
  fit_sem_mg_controls_configural,
  sort = TRUE,
  maximum.number = 20
)

# 4.5 Refit the metric model with residual covariances

# Add the residual covariance between trust in the legal system and police.
model_sem_mg_controls_cov1 <- paste(
  model_sem_mg_controls,
  "trstlgl ~~ trstplc",
  sep = "\n"
)

fit_sem_mg_controls_metric_cov1 <- sem(
  model_sem_mg_controls_cov1,
  data = sem3,
  group = "cntry",
  group.equal = c("loadings"),
  estimator = "MLR",
  missing = "fiml",
  sampling.weights = "anweight",
  std.lv = TRUE,
  meanstructure = TRUE,
  fixed.x = FALSE
)

summary(
  fit_sem_mg_controls_metric_cov1,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE
)

# Inspect modification indices after adding the first residual covariance.
modindices(
  fit_sem_mg_controls_metric_cov1,
  sort = TRUE,
  maximum.number = 20
)

# Add the residual covariance between trust in politicians and political parties.
model_sem_mg_controls_cov2 <- paste(
  model_sem_mg_controls_cov1,
  "trstplt ~~ trstprt",
  sep = "\n"
)

fit_sem_mg_controls_metric_cov2 <- sem(
  model_sem_mg_controls_cov2,
  data = sem3,
  group = "cntry",
  group.equal = c("loadings"),
  estimator = "MLR",
  missing = "fiml",
  sampling.weights = "anweight",
  std.lv = TRUE,
  meanstructure = TRUE,
  fixed.x = FALSE
)

summary(
  fit_sem_mg_controls_metric_cov2,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE
)

# 4.6 Plot standardized regression coefficients by country
fit_final <- fit_sem_mg_controls_metric_cov2

library(lavaan)
library(dplyr)
library(ggplot2)

# Read the group order from the fitted model.
group_countries <- lavInspect(fit_final, "group.label")

# The original plot label says female = 0, while the variable is coded female = 1.
predictor_labels <- c(
  social_connectedness = "Social connectedness",
  social_trust         = "Social trust",
  subj_health          = "Subjective health",
  religiosity          = "Religiosity",
  age_z                = "Age",
  female               = "Gender (Female = 0)",
  educ_z               = "Educational attainment",
  polintr_z            = "Political interest"
)

# Extract standardized coefficients and 95% confidence intervals.
standardized_coefficients <- standardizedSolution(
  fit_final,
  type = "std.all",
  se = TRUE,
  ci = TRUE,
  level = 0.95
) %>%
  filter(
    op == "~",
    lhs == "institutional_trust",
    rhs %in% names(predictor_labels)
  ) %>%
  mutate(
    country = factor(
      group_countries[group],
      levels = c("DE", "HU", "PL"),
      labels = c("Germany", "Hungary", "Poland")
    ),
    predictor_label = factor(
      rhs,
      levels = rev(names(predictor_labels)),
      labels = rev(unname(predictor_labels))
    )
  )

# Offset the country estimates so their intervals are easier to compare.
country_dodge <- position_dodge(width = 0.65)

standardized_coefficient_plot <- ggplot(
  standardized_coefficients,
  aes(
    x = predictor_label,
    y = est.std,
    colour = country,
    shape = country,
    group = country
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    colour = "grey50"
  ) +
  geom_errorbar(
    aes(ymin = ci.lower, ymax = ci.upper),
    position = country_dodge,
    width = 0.18,
    linewidth = 0.7
  ) +
  geom_point(
    position = country_dodge,
    size = 2.8
  ) +
  coord_flip() +
  scale_colour_manual(
    values = c(
      "Germany" = "#0072B2",
      "Hungary" = "#FF0000",
      "Poland" = "#009E73"
    )
  ) +
  labs(
    title = "Predictors of institutional trust",
    subtitle = "Metric SEM with controls and two residual covariances",
    x = NULL,
    y = "Standardized regression coefficient (β), 95% CI",
    colour = NULL,
    shape = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

print(standardized_coefficient_plot)

# Save the plot to the working directory.
ggsave(
  filename = "sem_coefficients_by_country.png",
  plot = standardized_coefficient_plot,
  width = 11,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white"
)

# 4.7 Prepare the data for models with explicit predictor covariances
library(ggplot2)

# Check that the control variables from section 4.2 are available.
stopifnot(
  all(
    c("age_z", "female", "educ_z", "polintr_z") %in% names(sem3)
  )
)

sem3_controls_revised <- sem3

# List any required control variables missing from the dataset.
setdiff(
  c("age_z", "female", "educ_z", "polintr_z"),
  names(sem3)
)

# Recreate the controls from the recoded ESS variables.
sem3 <- sem3 %>%
  ungroup() %>%
  mutate(
    educ_rec = case_when(
      cntry == "DE" ~ educde2_rec,
      cntry == "PL" ~ edlvipl_rec,
      cntry == "HU" ~ edlvdahu_rec,
      TRUE ~ NA_real_
    ),
    
    female = case_when(
      gndr_rec == 1 ~ 0,
      gndr_rec == 2 ~ 1,
      TRUE ~ NA_real_
    )
  ) %>%
  group_by(cntry) %>%
  mutate(
    age_z = as.numeric(scale(agea_rec)),
    educ_z = as.numeric(scale(educ_rec)),
    polintr_z = as.numeric(scale(polintr_rec))
  ) %>%
  ungroup()

setdiff(
  c("age_z", "female", "educ_z", "polintr_z"),
  names(sem3)
)

# Copy the prepared data for the revised models.
sem3_controls_revised <- sem3

stopifnot(
  all(
    c("age_z", "female", "educ_z", "polintr_z") %in% names(sem3)
  )
)

sem3_controls_revised <- sem3

# 4.8 Specify and fit the revised configural and metric models
# Start with the specification that includes both residual covariances.
# Add 16 covariances between controls and latent predictors, plus
# covariances among the latent predictors and among the controls.
model_sem_mg_controls_cov2_revised <- paste(
  model_sem_mg_controls_cov2,
  '
  # Sixteen covariances between control variables and latent predictors
  social_connectedness ~~ age_z + female + educ_z + polintr_z
  social_trust ~~ age_z + female + educ_z + polintr_z
  subj_health ~~ age_z + female + educ_z + polintr_z
  religiosity ~~ age_z + female + educ_z + polintr_z

  # Covariances among latent predictors
  social_connectedness ~~ social_trust + subj_health + religiosity
  social_trust ~~ subj_health + religiosity
  subj_health ~~ religiosity

  # Covariances among control variables
  age_z ~~ female + educ_z + polintr_z
  female ~~ educ_z + polintr_z
  educ_z ~~ polintr_z
  ',
  sep = "\n"
)

# Fit the revised configural model with separate loadings by country.
fit_sem_mg_controls_configural_cov2_revised <- sem(
  model_sem_mg_controls_cov2_revised,
  data = sem3_controls_revised,
  group = "cntry",
  group.label = c("DE", "HU", "PL"),
  estimator = "MLR",
  missing = "fiml",
  sampling.weights = "anweight",
  std.lv = TRUE,
  meanstructure = TRUE,
  fixed.x = FALSE,
  
  # Use the covariances supplied in the model syntax.
  auto.cov.lv.x = FALSE,
  auto.cov.y = FALSE
)

summary(
  fit_sem_mg_controls_configural_cov2_revised,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE
)

# Fit the same specification with equal factor loadings across countries.
fit_sem_mg_controls_metric_cov2_revised <- lavaan::sem(
  model = model_sem_mg_controls_cov2_revised,
  data = sem3_controls_revised,
  group = "cntry",
  group.label = c("DE", "HU", "PL"),
  group.equal = "loadings",
  estimator = "MLR",
  missing = "fiml",
  sampling.weights = "anweight",
  std.lv = TRUE,
  meanstructure = TRUE,
  fixed.x = FALSE,
  auto.cov.lv.x = FALSE,
  auto.cov.y = FALSE
)

summary(
  fit_sem_mg_controls_metric_cov2_revised,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE
)

# Check convergence and model admissibility before comparing fits.
for (fit_to_check in list(
  fit_sem_mg_controls_configural_cov2_revised,
  fit_sem_mg_controls_metric_cov2_revised
)) {
  stopifnot(
    lavInspect(fit_to_check, "converged"),
    lavInspect(fit_to_check, "post.check")
  )
}

# Compare the two fits with a scaled likelihood-ratio test.
lavTestLRT(
  fit_sem_mg_controls_configural_cov2_revised,
  fit_sem_mg_controls_metric_cov2_revised,
  method = "satorra.bentler.2001"
)

# 4.9 Plot unstandardized regression coefficients by country
library(dplyr)
library(ggplot2)

library(lavaan)
library(dplyr)
library(ggplot2)

# Use the revised metric model and read its country order.
fit_final_revised <- fit_sem_mg_controls_metric_cov2_revised

group_countries_revised <- lavaan::lavInspect(
  fit_final_revised,
  "group.label"
)

# Define plot labels for latent predictors and controls.
predictor_labels_revised <- c(
  social_connectedness = "Social connectedness",
  social_trust         = "Social trust",
  subj_health          = "Subjective health",
  religiosity          = "Religiosity",
  age_z                = "Age (within-country z score)",
  female               = "Gender (1 = female, 0 = male)",
  educ_z               = "Educational attainment (within-country z score)",
  polintr_z            = "Political interest (within-country z score)"
)

# Extract unstandardized coefficients and their 95% confidence intervals.
unstandardized_coefficients <- lavaan::parameterEstimates(
  fit_final_revised,
  standardized = FALSE,
  se = TRUE,
  ci = TRUE,
  level = 0.95
)

unstandardized_coefficients <- as.data.frame(unstandardized_coefficients) %>%
  dplyr::filter(
    op == "~",
    lhs == "institutional_trust",
    rhs %in% names(predictor_labels_revised)
  )

if (nrow(unstandardized_coefficients) == 0L) {
  stop("The specified regression paths were not found in the model.")
}

# Map model group numbers to country names.
unstandardized_coefficients$country <- factor(
  group_countries_revised[unstandardized_coefficients$group],
  levels = c("DE", "HU", "PL"),
  labels = c("Germany", "Hungary", "Poland")
)

# Apply the variable labels and set their display order.
unstandardized_coefficients$predictor_label <- factor(
  unstandardized_coefficients$rhs,
  levels = rev(names(predictor_labels_revised)),
  labels = rev(unname(predictor_labels_revised))
)

# Offset estimates and intervals by country.
country_dodge_revised <- position_dodge(width = 0.65)

unstandardized_coefficient_plot <- ggplot(
  unstandardized_coefficients,
  aes(
    x = predictor_label,
    y = est,
    colour = country,
    shape = country,
    group = country
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    colour = "grey50"
  ) +
  geom_errorbar(
    aes(ymin = ci.lower, ymax = ci.upper),
    position = country_dodge_revised,
    width = 0.18,
    linewidth = 0.7
  ) +
  geom_point(
    position = country_dodge_revised,
    size = 2.8
  ) +
  coord_flip() +
  scale_colour_manual(
    values = c(
      "Germany" = "#0072B2",
      "Hungary" = "#FF0000",
      "Poland" = "#009E73"
    )
  ) +
  scale_shape_manual(
    values = c(
      "Germany" = 16,
      "Hungary" = 17,
      "Poland" = 15
    )
  ) +
  labs(
    title = "Predictors of institutional trust",
    subtitle = "Revised metric SEM with controls and two residual covariances",
    x = NULL,
    y = "Unstandardized regression coefficient (B), 95% CI",
    colour = NULL,
    shape = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

print(unstandardized_coefficient_plot)

# Save the plot to the working directory.
ggsave(
  filename = "sem_unstandardized_coefficients_by_country_revised.png",
  plot = unstandardized_coefficient_plot,
  width = 11,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white"
)

# 4.10 Test country differences in unstandardized coefficients
library(lavaan)

fit_wald_revised <- fit_sem_mg_controls_metric_cov2_revised

# Check convergence, model admissibility, and the fitted country groups.
if (!isTRUE(lavaan::lavInspect(fit_wald_revised, "converged"))) {
  stop("The model did not converge. Resolve the estimation error first.")
}

if (!isTRUE(lavaan::lavInspect(fit_wald_revised, "post.check"))) {
  stop("The model failed its post-estimation checks. Review the lavaan warnings.")
}

wald_group_countries <- lavaan::lavInspect(
  fit_wald_revised,
  "group.label"
)

wald_country_order <- c("DE", "HU", "PL")

if (
  length(wald_group_countries) != 3L ||
  !setequal(wald_group_countries, wald_country_order)
) {
  stop("The model must include DE, HU, and PL as groups.")
}

# Select the four latent predictors of institutional trust.
wald_predictors <- c(
  social_connectedness = "Social connectedness",
  social_trust         = "Social trust",
  subj_health          = "Subjective health",
  religiosity          = "Religiosity"
)

# The est column contains unstandardized coefficients.
# The plabel column contains lavaan parameter identifiers for the Wald constraints.
wald_parameter_table <- as.data.frame(
  lavaan::parTable(fit_wald_revised)
)

wald_regression_paths <- wald_parameter_table[
  wald_parameter_table$op == "~" &
    wald_parameter_table$lhs == "institutional_trust" &
    wald_parameter_table$rhs %in% names(wald_predictors),
]

# Match the parameters to countries using the fitted group order.
wald_regression_paths$country <- wald_group_countries[
  wald_regression_paths$group
]

# Test equality across all three countries and for each country pair.
wald_results <- lapply(
  names(wald_predictors),
  function(predictor) {
    predictor_paths <- wald_regression_paths[
      wald_regression_paths$rhs == predictor,
    ]
    
    if (
      nrow(predictor_paths) != 3L ||
      !setequal(predictor_paths$country, wald_country_order)
    ) {
      stop(paste("Missing or duplicate regression path:", predictor))
    }
    
    predictor_paths <- predictor_paths[
      match(wald_country_order, predictor_paths$country),
    ]
    
    if (any(predictor_paths$free == 0L)) {
      stop(paste("Fixed regression coefficient:", predictor))
    }
    
    B <- setNames(predictor_paths$est, predictor_paths$country)
    parameter_ids <- setNames(predictor_paths$plabel, predictor_paths$country)
    
    # The joint null hypothesis B_DE = B_HU = B_PL
    # requires two independent equality constraints.
    joint_constraints <- paste(
      paste(parameter_ids["DE"], "==", parameter_ids["HU"]),
      paste(parameter_ids["DE"], "==", parameter_ids["PL"]),
      sep = "\n"
    )
    
    joint_test <- lavaan::lavTestWald(
      fit_wald_revised,
      constraints = joint_constraints
    )
    
    joint_result <- data.frame(
      predictor = unname(wald_predictors[predictor]),
      B_DE = unname(B["DE"]),
      B_HU = unname(B["HU"]),
      B_PL = unname(B["PL"]),
      Wald_chi2 = as.numeric(joint_test$stat),
      df = as.numeric(joint_test$df),
      p = as.numeric(joint_test$p.value)
    )
    
    # Test the DE–HU, DE–PL, and HU–PL country pairs.
    country_pairs <- combn(
      wald_country_order,
      2,
      simplify = FALSE
    )
    
    pairwise_results <- lapply(
      country_pairs,
      function(pair) {
        pairwise_test <- lavaan::lavTestWald(
          fit_wald_revised,
          constraints = paste(
            parameter_ids[pair[1]],
            "==",
            parameter_ids[pair[2]]
          )
        )
        
        data.frame(
          predictor = unname(wald_predictors[predictor]),
          country_1 = pair[1],
          country_2 = pair[2],
          B_1 = unname(B[pair[1]]),
          B_2 = unname(B[pair[2]]),
          B_difference = unname(B[pair[1]] - B[pair[2]]),
          Wald_chi2 = as.numeric(pairwise_test$stat),
          df = as.numeric(pairwise_test$df),
          p = as.numeric(pairwise_test$p.value)
        )
      }
    )
    
    list(
      joint = joint_result,
      pairwise = do.call(rbind, pairwise_results)
    )
  }
)

# Combine the results and adjust p-values using the Holm method.
wald_joint_revised <- do.call(
  rbind,
  lapply(wald_results, function(x) x$joint)
)

wald_pairwise_revised <- do.call(
  rbind,
  lapply(wald_results, function(x) x$pairwise)
)

# Adjust across the four joint tests.
wald_joint_revised$p_Holm_4 <- stats::p.adjust(
  wald_joint_revised$p,
  method = "holm"
)

# Adjust across the 12 pairwise tests for four predictors and three country pairs.
wald_pairwise_revised$p_Holm_12 <- stats::p.adjust(
  wald_pairwise_revised$p,
  method = "holm"
)

# Display four joint tests with 2 degrees of freedom each.
print(
  wald_joint_revised,
  digits = 4,
  row.names = FALSE
)

# Display twelve pairwise tests with 1 degree of freedom each.
print(
  wald_pairwise_revised,
  digits = 4,
  row.names = FALSE
)

# 4.11 Fit and compare the revised scalar model
# Constrain loadings and intercepts across groups and free the control intercepts.
fit_sem_mg_controls_scalar_cov2_revised <- update(
  fit_sem_mg_controls_metric_cov2_revised,
  group.equal = c("loadings", "intercepts"),
  group.partial = c(
    "age_z~1",
    "female~1",
    "educ_z~1",
    "polintr_z~1"
  )
)

summary(
  fit_sem_mg_controls_scalar_cov2_revised,
  fit.measures = TRUE,
  standardized = TRUE,
  rsquare = TRUE
)

# Compare the revised metric and scalar models.
lavTestLRT(
  fit_sem_mg_controls_metric_cov2_revised,
  fit_sem_mg_controls_scalar_cov2_revised,
  method = "satorra.bentler.2001"
)

# Tabulate fit measures for the revised configural, metric, and scalar models.
revised_fit_measures <- t(sapply(
  list(
    Configural = fit_sem_mg_controls_configural_cov2_revised,
    Metric = fit_sem_mg_controls_metric_cov2_revised,
    Scalar = fit_sem_mg_controls_scalar_cov2_revised
  ),
  function(fit) {
    fitMeasures(
      fit,
      c(
        "df", "cfi.robust", "tli.robust",
        "rmsea.robust", "srmr", "aic", "bic"
      )
    )
  }
))

round(revised_fit_measures, 3)