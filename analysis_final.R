# BRFSS 2025 | Final analysis: broader diagnosed diabetes definition
# Primary outcome: DIABETE4 1 vs 2/3/4; restricted 1 vs 3 is sensitivity.
# From the folder containing LLCP2025.XPT, source this script in a fresh R
# session for a full independent reproduction. It fits seven final models.
# On the existing verified session ONLY, set options(brfss.reuse_existing=TRUE)
# before sourcing to export without refitting. This option is reset immediately.
# results_final/ and figures_final/ are separate from verified original outputs.
# Aggregate outputs only; original data and prior scripts not modified.
# Verified in a fresh R 4.6.1 session on December 26, 2026.
# All 29 CSV results matched the original results (tolerance = 1e-8).
# Formatting and comments revised without changing the analysis.
# Run the entire script with source("analysis_final.R"); steps are reading guides.

local({

  # 1. Setup and data import
  # ------------------------------------------------------------------

  # Step 1: Choose the run mode

  reuse_existing <- isTRUE(getOption("brfss.reuse_existing", FALSE))

  options(brfss.reuse_existing = NULL)

  # Step 2: Check required R packages

  packages <- c("haven", "survey", "ggplot2", "tidyselect")

  missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]

  if (length(missing_packages)) {
    stop("Install missing R packages first: ", paste(missing_packages, collapse = ", "))
  }

  # Step 3: Load packages and set survey options

  library(haven)

  library(survey)

  library(ggplot2)

  options(survey.lonely.psu = "adjust", survey.adjust.domain.lonely = FALSE,
          contrasts = c("contr.treatment", "contr.poly"))

  # Step 4: Start the fresh analysis

  if (!reuse_existing) {

    # Step 5: Select the data file and variables

    input_file <- "LLCP2025.XPT"

    if (!file.exists(input_file)) stop("LLCP2025.XPT not found in: ", getwd())
    raw_vars <- c("DIABETE4", "INCOME3", "EDUCA", "_AGEG5YR", "SEXVAR",
                  "_RACEGR3", "_LLCPWT", "_STSTR", "_PSU", "_STATE", "IYEAR", "DISPCODE")

    # Step 6: Import the BRFSS data

    message("1/7 Importing BRFSS data...")

    brfss_analysis <- haven::read_xpt(input_file, col_select = tidyselect::all_of(raw_vars))

    stopifnot(nrow(brfss_analysis) > 0, all(raw_vars %in% names(brfss_analysis)))

    # Step 7: Record the input file information

    input_summary <- data.frame(file = input_file, bytes = file.info(input_file)$size,
                                md5 = unname(tools::md5sum(input_file)),
                                records = nrow(brfss_analysis),
                                  imported_columns = ncol(brfss_analysis))
    # Stop rather than silently change domains if an unexpected code is present.

    # Step 8: Create a function to check valid codes

    check_codes <- function(x, allowed, name, no_missing = FALSE) {
      if (any(!is.na(x) & !x %in% allowed) || (no_missing && anyNA(x)))
        stop("Unexpected or missing code in ", name, "; inspect the released codebook.")
    }

    # Step 9: Check the original response codes

    check_codes(brfss_analysis$DIABETE4, c(1:4, 7, 9), "DIABETE4")

    check_codes(brfss_analysis$INCOME3, c(1:11, 77, 99), "INCOME3")

    check_codes(brfss_analysis$EDUCA, c(1:6, 9), "EDUCA")

    check_codes(brfss_analysis$`_AGEG5YR`, 1:14, "_AGEG5YR")

    check_codes(brfss_analysis$SEXVAR, 1:2, "SEXVAR")

    check_codes(brfss_analysis$`_RACEGR3`, c(1:5, 9), "_RACEGR3")

    check_codes(brfss_analysis$IYEAR, c("2025", "2026"), "IYEAR", TRUE)

    check_codes(brfss_analysis$DISPCODE, c(1100, 1200), "DISPCODE")

    # Step 10: Check the survey design variables

    stopifnot(!anyNA(brfss_analysis$`_STATE`),
              all(is.finite(brfss_analysis$`_LLCPWT`)),
              all(brfss_analysis$`_LLCPWT` > 0),
              all(is.finite(brfss_analysis$`_STSTR`)),
              all(is.finite(brfss_analysis$`_PSU`)))

    # Step 11: Count the original responses

    raw_variable_counts <- do.call(rbind, lapply(setdiff(raw_vars, c("_LLCPWT", "_STSTR", "_PSU")),
      function(v) {
      t <- table(brfss_analysis[[v]], useNA = "ifany")

      data.frame(variable = v, code = names(t), count = as.integer(t))
    }))

    # Step 12: Check missing income by interview status

    income_table <- table(brfss_analysis$DISPCODE,
                          brfss_analysis$INCOME3 %in% c(77, 99) | is.na(brfss_analysis$INCOME3))

    income_nonresponse_by_disposition <- as.data.frame(income_table)

    names(income_nonresponse_by_disposition) <- c("disposition", "income_nonresponse", "count")

    income_nonresponse_by_disposition$percent_within_disposition <- as.vector(prop.table(income_table,
      1) * 100)

    # 2. Data cleaning and eligibility
    # ------------------------------------------------------------------

    # Step 13: Define geographic and interview year eligibility

    message("2/7 Cleaning and validating variables...")

    brfss_analysis$geo_eligible <- !brfss_analysis$`_STATE` %in% c(66, 72)

    brfss_analysis$year_2025 <- brfss_analysis$IYEAR == "2025"

    # Step 14: Recode the two diabetes outcomes

    # diabetes is the restricted outcome (1 vs 3).
    # diabetes_alt is the primary outcome (1 vs 2, 3 or 4).
    # The original variable names are kept for reproducibility.

    brfss_analysis$diabetes <- ifelse(brfss_analysis$DIABETE4 == 1, 1,
                                     ifelse(brfss_analysis$DIABETE4 == 3, 0, NA))

    brfss_analysis$diabetes_alt <- ifelse(brfss_analysis$DIABETE4 == 1, 1,
                                         ifelse(brfss_analysis$DIABETE4 %in% c(2, 3, 4), 0, NA))

    # Step 15: Recode income, education, age, sex and race

    brfss_analysis$income <- ifelse(brfss_analysis$INCOME3 %in% c(77, 99), NA,
      brfss_analysis$INCOME3)

    brfss_analysis$education <- ifelse(brfss_analysis$EDUCA == 9, NA, brfss_analysis$EDUCA)

    brfss_analysis$age <- ifelse(brfss_analysis$`_AGEG5YR` == 14, NA, brfss_analysis$`_AGEG5YR`)

    brfss_analysis$sex <- factor(brfss_analysis$SEXVAR, levels = 1:2, labels = c("Male", "Female"))

    brfss_analysis$race <- ifelse(brfss_analysis$`_RACEGR3` == 9, NA, brfss_analysis$`_RACEGR3`)

    # Step 16: Create categorical variables and reference groups

    brfss_analysis$income_cat <- relevel(factor(brfss_analysis$income, levels = 1:11), ref = "11")

    brfss_analysis$education_cat <- relevel(factor(brfss_analysis$education, levels = 1:6),
      ref = "6")

    brfss_analysis$age_cat <- factor(brfss_analysis$age, levels = 1:13)

    brfss_analysis$race_cat <- factor(brfss_analysis$race, levels = 1:5)

    predictors <- c("income_cat", "education_cat", "age_cat", "sex", "race_cat")

    # Step 17: Check complete cases and diabetes coding

    brfss_analysis$complete_data <- complete.cases(brfss_analysis[, c("diabetes", "income",
      "education", "age", "sex", "race")])

    stopifnot(identical(brfss_analysis$complete_data,
                        complete.cases(brfss_analysis[, c("diabetes", predictors)])),
              identical(is.na(brfss_analysis$diabetes), !brfss_analysis$DIABETE4 %in% c(1, 3)),
              identical(is.na(brfss_analysis$diabetes_alt), !brfss_analysis$DIABETE4 %in% 1:4),
              all(brfss_analysis$diabetes[!is.na(brfss_analysis$diabetes)] ==
                    brfss_analysis$diabetes_alt[!is.na(brfss_analysis$diabetes)]))

    # Step 18: Define eligible regression samples

    # The broader regression sample is stored in alt_eligible.

    brfss_analysis$primary_eligible <- brfss_analysis$geo_eligible & brfss_analysis$complete_data

    brfss_analysis$alt_eligible <- brfss_analysis$geo_eligible &
      complete.cases(brfss_analysis[, c("diabetes_alt", predictors)])

    stopifnot(all(!brfss_analysis$primary_eligible | brfss_analysis$alt_eligible))

    # Step 19: Audit the recoded variables

    recodes <- c(diabetes = "DIABETE4", diabetes_alt = "DIABETE4", income_cat = "INCOME3",
                 education_cat = "EDUCA", age_cat = "_AGEG5YR", sex = "SEXVAR",
                   race_cat = "_RACEGR3")

    recoding_audit <- do.call(rbind, lapply(names(recodes), function(v) {
      t <- as.data.frame(table(brfss_analysis[[recodes[[v]]]], brfss_analysis[[v]],
        useNA = "ifany"))

      names(t) <- c("raw_code", "clean_value", "count")

      data.frame(variable = v, raw_variable = recodes[[v]], t[t$count > 0, ])
    }))

    # Step 20: Summarize missing values for the restricted outcome

    analysis_vars <- c("diabetes", "income", "education", "age", "sex", "race")

    missing_summary <- data.frame(variable = analysis_vars,
                                  missing_count = colSums(is.na(brfss_analysis[, analysis_vars])))

    missing_summary$missing_percent <- round(missing_summary$missing_count / nrow(brfss_analysis) * 100,
      2)
    # Restricted diabetes NA includes deliberate exclusions, not only nonresponse.

    # Step 21: Count diabetes response exclusions

    diabetes_exclusions <- data.frame(
      code = c("2", "4", "7", "9", "NA"),
      reason = c("Pregnancy-only", "Prediabetes/borderline", "Don't know", "Refused", "Actual NA"),
      count_full_release = c(vapply(c(2, 4, 7, 9), function(k) sum(brfss_analysis$DIABETE4 == k,
        na.rm = TRUE), integer(1)),
                             sum(is.na(brfss_analysis$DIABETE4))),
      count_geo_eligible = c(vapply(c(2, 4, 7, 9),
        function(k) sum(brfss_analysis$geo_eligible & brfss_analysis$DIABETE4 == k, na.rm = TRUE),
        integer(1)),
                             sum(brfss_analysis$geo_eligible & is.na(brfss_analysis$DIABETE4))))

    # Step 22: Compare complete and incomplete records for the restricted outcome

    unweighted_completeness_comparison <- do.call(rbind, lapply(c("diabetes", "age", "sex", "race"),
      function(v) {
      d <- brfss_analysis[brfss_analysis$geo_eligible, ]

      t <- table(d$complete_data, d[[v]])

      out <- as.data.frame(t)

      names(out) <- c("complete_data", "category", "count")

      data.frame(variable = v, out, percent_within_group = as.vector(prop.table(t, 1) * 100))
    }))

    # Step 23: Check the initial sample sizes

    sample_flow <- data.frame(
      population = c("Full release", "Geographically eligible", "Restricted descriptive",
                     "Restricted regression", "Restricted regression including territories",
                     "Restricted regression 2025 interviews", "Broader descriptive",
                       "Broader regression"),
      sample_size = c(nrow(brfss_analysis), sum(brfss_analysis$geo_eligible),
        sum(brfss_analysis$geo_eligible & !is.na(brfss_analysis$diabetes)),
        sum(brfss_analysis$primary_eligible), sum(brfss_analysis$complete_data),
        sum(brfss_analysis$primary_eligible & brfss_analysis$year_2025),
        sum(brfss_analysis$geo_eligible & !is.na(brfss_analysis$diabetes_alt)),
        sum(brfss_analysis$alt_eligible)),
      checkpoint_sample_size = c(356158, 350386, 337184, 263545, 267676, 248362, NA, 273287))

    sample_flow$matches_checkpoint <- with(sample_flow, sample_size == checkpoint_sample_size)

    if (any(!sample_flow$matches_checkpoint, na.rm = TRUE))
      warning("Sample counts differ from the handover; inspect sample_flow.csv before reporting.")

    # 3. Survey design and preliminary descriptive analysis
    # ------------------------------------------------------------------

    # Step 24: Check the strata and primary sampling units

    message("3/7 Building complex survey design and estimating prevalence...")

    stratum_psu <- unique(brfss_analysis[, c("_STSTR", "_PSU")])

    psus_per_stratum <- table(stratum_psu$`_STSTR`)

    survey_design_checks <- data.frame(records = nrow(brfss_analysis),
      strata = length(psus_per_stratum), nested_psus = nrow(stratum_psu),
      lonely_strata = sum(psus_per_stratum == 1),
      lonely_strata_percent = mean(psus_per_stratum == 1) * 100,
      min_weight = min(brfss_analysis$`_LLCPWT`), max_weight = max(brfss_analysis$`_LLCPWT`),
      lonely_psu_method = "adjust", adjust_domain_lonely = FALSE)

    # Step 25: Create the complex survey design

    brfss_design <- svydesign(ids = ~`_PSU`, strata = ~`_STSTR`, weights = ~`_LLCPWT`,
                              data = brfss_analysis, nest = TRUE)

    # Step 26: Define the survey subpopulations

    # brfss_alt_primary and brfss_alt_descriptive are the primary populations.

    brfss_primary <- subset(brfss_design, primary_eligible)

    brfss_descriptive <- subset(brfss_design, geo_eligible & !is.na(diabetes))

    brfss_sensitivity_year <- subset(brfss_primary, year_2025)

    brfss_sensitivity_geo <- subset(brfss_design, complete_data)

    brfss_alt_descriptive <- subset(brfss_design, geo_eligible & !is.na(diabetes_alt))

    brfss_alt_primary <- subset(brfss_design, alt_eligible)

    # Step 27: Validate survey sample sizes

    pop_n <- function(d) nrow(d$variables)

    stopifnot(pop_n(brfss_design) == nrow(brfss_analysis),
              identical(as.numeric(sapply(list(brfss_descriptive, brfss_primary,
                brfss_sensitivity_geo,
                                             brfss_sensitivity_year, brfss_alt_descriptive,
                                               brfss_alt_primary), pop_n)),
                        as.numeric(sample_flow$sample_size[3:8])))

    # Step 28: Create a function for prevalence and confidence intervals

    overall_result <- function(design, outcome, estimate) {
      ci <- confint(estimate, level = 0.95)

      data.frame(sample_size = pop_n(design),
        unweighted_prevalence = mean(design$variables[[outcome]]) * 100,
        weighted_prevalence = unname(coef(estimate)) * 100,
        standard_error = unname(SE(estimate)) * 100,
        lower_CI = ci[1, 1] * 100, upper_CI = ci[1, 2] * 100)
    }

    # Step 29: Estimate overall prevalence for both outcomes

    weighted_prevalence <- svymean(~diabetes, brfss_descriptive)

    weighted_prevalence_alt <- svymean(~diabetes_alt, brfss_alt_descriptive)

    prevalence_results <- overall_result(brfss_descriptive, "diabetes", weighted_prevalence)

    prevalence_alt_results <- overall_result(brfss_alt_descriptive, "diabetes_alt",
      weighted_prevalence_alt)

    outcome_definition_prevalence <- rbind(
      data.frame(definition = "Restricted (1 vs 3)", prevalence_results),
      data.frame(definition = "Broader (1 vs 2/3/4)", prevalence_alt_results))

    # Step 30: Create a function for restricted group prevalence

    group_prevalence <- function(group, category_name) {
      s <- svyby(~diabetes, reformulate(group), design = brfss_descriptive,
                 FUN = svymean, na.rm = TRUE, na.rm.by = TRUE)

      ci <- confint(s, level = 0.95)

      out <- data.frame(category = s[[group]], prevalence = unname(coef(s))*100,
                       standard_error = unname(SE(s))*100, lower_CI = ci[, 1]*100, upper_CI = ci[,
                         2]*100)

      names(out)[1] <- category_name

      out[order(as.numeric(as.character(out[[category_name]]))), ]
    }

    # Step 31: Calculate restricted prevalence by income and education

    income_results <- group_prevalence("income_cat", "income_category")

    education_results <- group_prevalence("education_cat", "education_category")

    income_results$income_label <- factor(income_results$income_category, levels = 1:11,
      labels = c("<10k", "10-<15k", "15-<20k", "20-<25k", "25-<35k", "35-<50k",
                 "50-<75k", "75-<100k", "100-<150k", "150-<200k", "200k+"))

    education_results$education_label <- factor(education_results$education_category, levels = 1:6,
      labels = c("No school/Kindergarten", "Grades 1-8", "Grades 9-11", "High school/GED",
                 "College 1-3 years", "College 4+ years"))

    stopifnot(nrow(income_results) == 11, nrow(education_results) == 6)

    # Step 32: Compare restricted prevalence by completeness

    missingness_prevalence <- svyby(~diabetes, ~complete_data, brfss_descriptive, FUN = svymean)
    # Preserve the original proportion columns and add explicit percentage units.
    missingness_results <- as.data.frame(missingness_prevalence)

    missingness_results$prevalence_percent <- unname(coef(missingness_prevalence))*100

    missingness_results$lower_CI_percent <- confint(missingness_prevalence)[, 1]*100

    missingness_results$upper_CI_percent <- confint(missingness_prevalence)[, 2]*100

    # 4. Regression and sensitivity models
    # ------------------------------------------------------------------

    # Step 33: Fit the crude income model

    # Both crude models use the same complete-case sample as the adjusted model.

    message("Fitting final model 1/7: crude income")

    model_broader_income <- svyglm(diabetes_alt ~ income_cat, design = brfss_alt_primary,
      family = quasibinomial())

    # Step 34: Fit the crude education model

    message("Fitting final model 2/7: crude education")

    model_broader_education <- svyglm(diabetes_alt ~ education_cat, design = brfss_alt_primary,
      family = quasibinomial())

    # Step 35: Fit the primary adjusted model

    # Income and education are included together with age, sex and race/ethnicity.

    message("Fitting final model 3/7: primary adjusted")

    broader_formula <- diabetes_alt ~ income_cat + education_cat + age_cat + sex + race_cat

    model_sensitivity_alt <- svyglm(broader_formula, design = brfss_alt_primary,
      family = quasibinomial())

    # Step 36: Fit the interview year sensitivity model

    message("Fitting final model 4/7: interview year")

    model_broader_year <- svyglm(broader_formula, design = subset(brfss_alt_primary, year_2025),
      family = quasibinomial())

    # Step 37: Fit the geographic sensitivity model

    # Include Guam and Puerto Rico in this sensitivity analysis.

    message("Fitting final model 5/7: geographic eligibility")

    brfss_broader_geo <- subset(brfss_design, complete.cases(diabetes_alt, income_cat,
      education_cat, age_cat, sex, race_cat))

    model_broader_geo <- svyglm(broader_formula, design = brfss_broader_geo,
      family = quasibinomial())

    # Step 38: Fit the restricted outcome sensitivity model

    message("Fitting final model 6/7: restricted outcome")

    model_adjusted <- svyglm(diabetes ~ income_cat + education_cat + age_cat + sex + race_cat,
                             design = brfss_primary, family = quasibinomial())

    # Step 39: Fit the single-PSU sensitivity model

    # Compare the average method with the primary adjust method.

    message("Fitting final model 7/7: lonely PSU")

    options(survey.lonely.psu = "average")

    model_broader_psu <- tryCatch(
      svyglm(broader_formula, design = brfss_alt_primary, family = quasibinomial()),
      finally = options(survey.lonely.psu = "adjust"))
  } else {

    # Step 40: Check the existing session if reuse is requested

    message("Using existing verified session; no regression refitting.")

    required <- c("brfss_analysis", "brfss_design", "brfss_alt_primary", "brfss_alt_descriptive",
      "brfss_primary", "brfss_broader_geo", "model_broader_income", "model_broader_education",
      "model_sensitivity_alt", "model_broader_year", "model_broader_geo", "model_adjusted",
        "model_broader_psu",
      "input_summary", "raw_variable_counts", "recoding_audit", "diabetes_exclusions",
      "income_nonresponse_by_disposition", "survey_design_checks", "outcome_definition_prevalence",
      "prevalence_alt_results", "weighted_prevalence_alt")

    unavailable <- required[!vapply(required, exists, logical(1), envir = .GlobalEnv,
      inherits = FALSE)]

    if(length(unavailable)) stop("Missing existing objects: ", paste(unavailable, collapse = ", "),
       ". Use the fresh-session mode for independent reproduction.")

    if(!file.exists("LLCP2025.XPT") ||
       !identical(unname(tools::md5sum("LLCP2025.XPT")), as.character(input_summary$md5)))

      stop("Input file does not match the verified session.")
  }

  # 5. Model validation and comparisons
  # ------------------------------------------------------------------

  # Step 41: Collect the seven final models

  message("Validating final populations and models...")

  broader_models <- list("Crude income" = model_broader_income,
   "Crude education" = model_broader_education, "Primary adjusted" = model_sensitivity_alt,
   "Interview year sensitivity" = model_broader_year, "Geographic sensitivity" = model_broader_geo,
   "Restricted outcome sensitivity" = model_adjusted, "Lonely PSU sensitivity" = model_broader_psu)

  # Step 42: Check model convergence and sample sizes

  n <- function(d) nrow(d$variables)

  expected <- c(rep(n(brfss_alt_primary), 3),
   sum(brfss_alt_primary$variables$year_2025), n(brfss_broader_geo),
   n(brfss_primary), n(brfss_alt_primary))

  final_model_checks <- data.frame(model = names(broader_models),
   converged = vapply(broader_models, function(m)isTRUE(m$converged), logical(1)),
   sample_size = vapply(broader_models, nobs, numeric(1)),
   finite_coefficients = vapply(broader_models, function(m)all(is.finite(coef(m))), logical(1)),
   expected_sample_size = expected, row.names = NULL)

  stopifnot(all(final_model_checks$converged), all(final_model_checks$finite_coefficients),
   all(final_model_checks$sample_size==expected))

  # Step 43: Create the final sample flow table

  sample_flow <- data.frame(population = c("Full release", "Geographically eligible",
   "Broader descriptive", "Broader regression", "Broader regression including territories",
   "Broader regression 2025 interviews", "Restricted descriptive", "Restricted regression"),
   sample_size = c(nrow(brfss_analysis), sum(brfss_analysis$geo_eligible), n(brfss_alt_descriptive),
   n(brfss_alt_primary), n(brfss_broader_geo), sum(brfss_alt_primary$variables$year_2025),
   sum(brfss_analysis$geo_eligible & !is.na(brfss_analysis$diabetes)), n(brfss_primary)),
   checkpoint_sample_size = c(356158, 350386, 349623, 273287, 277732, 257489, 337184, 263545))

  sample_flow$matches_checkpoint <- with(sample_flow, sample_size==checkpoint_sample_size)

  stopifnot(all(sample_flow$matches_checkpoint))

  # Step 44: Create a function to extract odds ratios and confidence intervals

  extract_or <- function(model, column = "AOR") {
    b <- coef(model)

    ci <- confint(model, level = 0.95)

    p <- summary(model)$coefficients[names(b), 4]

    out <- data.frame(variable = names(b), estimate = unname(exp(b)),
                      lower_CI = unname(exp(ci[names(b), 1])), upper_CI = unname(exp(ci[names(b),
                        2])),
                      p_value = unname(p))

    stopifnot(all(is.finite(as.matrix(out[-1]))), all(out$lower_CI > 0),
              all(out$lower_CI <= out$estimate & out$estimate <= out$upper_CI),
              all(out$p_value >= 0 & out$p_value <= 1))

    names(out)[2] <- column
    out
  }

  # Step 45: Extract the seven sets of model results

  broader_model_results <- Map(extract_or, broader_models, c("OR", "OR", rep("AOR", 5)))
  # A saved aggregate checkpoint is an extra check in existing-session mode.
  if (reuse_existing && file.exists("results/broader_checkpoint.rds")) {
    checkpoint <- readRDS("results/broader_checkpoint.rds")

    stopifnot(isTRUE(all.equal(checkpoint, broader_model_results, tolerance = 1e-8)))
  }

  # Step 46: Compare crude and adjusted odds ratios

  crude_OR_results <- subset(rbind(broader_model_results[[1]], broader_model_results[[2]]),
                              variable!="(Intercept)")

  adjusted_OR_results <- broader_model_results[[3]]

  comparison_results <- merge(crude_OR_results, adjusted_OR_results, by = "variable",
                               suffixes = c("_crude", "_adjusted"))

  ses_terms <- c(paste0("income_cat", 1:10), paste0("education_cat", 1:5))

  stopifnot(nrow(comparison_results)==15, setequal(comparison_results$variable, ses_terms))

  # Step 47: Create a function to compare sensitivity estimates

  ci_class <- function(lo, hi) ifelse(lo>1, "Above 1", ifelse(hi<1, "Below 1", "Includes 1"))

  compare <- function(other) {
    out <- merge(adjusted_OR_results, other, by = "variable", suffixes = c("_primary",
      "_sensitivity"))

    out <- out[out$variable %in% ses_terms, ]

    stopifnot(nrow(out)==15, setequal(out$variable, ses_terms))

    out$percent_change <- with(out, (AOR_sensitivity-AOR_primary)/AOR_primary*100)

    out$CI_class_primary <- ci_class(out$lower_CI_primary, out$upper_CI_primary)

    out$CI_class_sensitivity <- ci_class(out$lower_CI_sensitivity, out$upper_CI_sensitivity)

    out$CI_class_changed <- out$CI_class_primary!=out$CI_class_sensitivity
    out
  }

  # Step 48: Summarize the three sensitivity comparisons

  comparisons <- lapply(broader_model_results[4:6], compare)

  sensitivity_summary <- data.frame(analysis = names(comparisons),
   max_absolute_change = vapply(comparisons, function(x)max(abs(x$percent_change)), numeric(1)),
   mean_absolute_change = vapply(comparisons, function(x)mean(abs(x$percent_change)), numeric(1)),
   CI_class_changes = vapply(comparisons, function(x)sum(x$CI_class_changed), numeric(1)),
     row.names = NULL)

  # Step 49: Compare regression results for single-PSU methods

  psu_regression <- merge(adjusted_OR_results, broader_model_results[[7]], by = "variable",
   suffixes = c("_adjust", "_average"))

  se_adjust <- SE(model_sensitivity_alt)

  se_average <- SE(model_broader_psu)

  psu_regression$SE_log_OR_adjust <- unname(se_adjust[psu_regression$variable])

  psu_regression$SE_log_OR_average <- unname(se_average[psu_regression$variable])

  psu_regression$absolute_SE_difference <- with(psu_regression,
    abs(SE_log_OR_adjust-SE_log_OR_average))

  psu_regression$relative_SE_change_percent <- with(psu_regression,
   absolute_SE_difference/SE_log_OR_adjust*100)

  psu_regression$significance_changed <- with(psu_regression,
    (p_value_adjust<.05)!=(p_value_average<.05))

  stopifnot(isTRUE(all.equal(coef(model_sensitivity_alt), coef(model_broader_psu),
    tolerance = 1e-7)),
            all(is.finite(psu_regression$relative_SE_change_percent)))

  psu_summary <- data.frame(max_relative_SE_change_percent = max(psu_regression$relative_SE_change_percent),
   significance_class_changes = sum(psu_regression$significance_changed))

  # 6. Final descriptive results and data dictionary
  # ------------------------------------------------------------------

  # Step 50: Create a function for primary group prevalence

  message("Preparing broader prevalence tables and figures...")

  group_prevalence_final <- function(group, category_name) {
    s <- svyby(~diabetes_alt, reformulate(group), design = brfss_alt_descriptive,
               FUN = svymean, na.rm = TRUE, na.rm.by = TRUE)

    ci <- confint(s)

    out <- data.frame(category = s[[group]], prevalence = unname(coef(s))*100,
      standard_error = unname(SE(s))*100, lower_CI = ci[, 1]*100, upper_CI = ci[, 2]*100)

    names(out)[1] <- category_name

    v <- brfss_alt_descriptive$variables[[group]]

    out$sample_size <- as.integer(table(v)[as.character(out[[category_name]])])

    out[order(as.numeric(as.character(out[[category_name]]))), ]
  }

  # Step 51: Calculate primary prevalence by income and education

  # These primary estimates replace the earlier restricted group results for export.

  income_results <- group_prevalence_final("income_cat", "income_category")

  education_results <- group_prevalence_final("education_cat", "education_category")

  income_results$income_label <- factor(income_results$income_category, levels = 1:11,
   labels = c("<10k", "10-<15k", "15-<20k", "20-<25k", "25-<35k", "35-<50k", "50-<75k", "75-<100k",
     "100-<150k", "150-<200k", "200k+"))

  education_results$education_label <- factor(education_results$education_category, levels = 1:6,
   labels = c("No school/Kindergarten", "Grades 1-8", "Grades 9-11", "High school/GED",
     "College 1-3 years", "College 4+ years"))

  # Step 52: Validate the group prevalence estimates

  stopifnot(nrow(income_results)==11, nrow(education_results)==6,
   all(income_results$sample_size>0), all(education_results$sample_size>0))

  for(t in list(income_results, education_results)) {
   stopifnot(all(is.finite(t$prevalence)), all(t$lower_CI<=t$prevalence),
             all(t$prevalence<=t$upper_CI))
  }

  # Step 53: Compare primary prevalence by data completeness

  broader_missingness <- svyby(~diabetes_alt, ~alt_eligible, brfss_alt_descriptive, FUN = svymean)

  missingness_results <- as.data.frame(broader_missingness)

  missingness_results$prevalence_percent <- unname(coef(broader_missingness))*100

  missingness_results$lower_CI_percent <- confint(broader_missingness)[, 1]*100

  missingness_results$upper_CI_percent <- confint(broader_missingness)[, 2]*100

  missingness_results$sample_size <- as.integer(table(brfss_alt_descriptive$variables$alt_eligible)[as.character(missingness_results$alt_eligible)])

  # Step 54: Check prevalence under both single-PSU methods

  options(survey.lonely.psu = "average")

  broader_psu_prevalence <- tryCatch(svymean(~diabetes_alt, brfss_alt_descriptive),
   finally = options(survey.lonely.psu = "adjust"))

  stopifnot(isTRUE(all.equal(coef(weighted_prevalence_alt), coef(broader_psu_prevalence),
    tolerance = 1e-7)))

  ci <- confint(broader_psu_prevalence)

  avg <- prevalence_alt_results

  avg$weighted_prevalence <- unname(coef(broader_psu_prevalence))*100

  avg$standard_error <- unname(SE(broader_psu_prevalence))*100

  avg$lower_CI <- ci[1, 1]*100

  avg$upper_CI <- ci[1, 2]*100

  psu_prevalence <- rbind(data.frame(method = "adjust", prevalence_alt_results),
   data.frame(method = "average", avg))

  # Step 55: Summarize missing data for the primary analysis

  # The final missingness summary uses the broader outcome.

  analysis_vars <- c("diabetes_alt", "income", "education", "age", "sex", "race")

  missing_summary <- data.frame(variable = c("diabetes", "income", "education", "age", "sex",
    "race"),
   missing_count = colSums(is.na(brfss_analysis[, analysis_vars])), row.names = NULL)

  missing_summary$missing_percent <- round(missing_summary$missing_count/nrow(brfss_analysis)*100,
    2)

  # Step 56: Compare characteristics by data completeness

  unweighted_completeness_comparison <- do.call(rbind, lapply(c("diabetes_alt", "age", "sex",
    "race"), function(v) {
   d <- brfss_analysis[brfss_analysis$geo_eligible, ]

   t <- table(d$alt_eligible, d[[v]])

   out <- as.data.frame(t)

   names(out) <- c("complete_data", "category", "count")

   data.frame(variable = v, out, percent_within_group = as.vector(prop.table(t, 1)*100))
  }))

  # Step 57: Create the data dictionary

  # Codebook mapping from the original project; confirm against the release
  # codebook before publication. Codes are labels, not continuous predictors.
  data_dictionary <- data.frame(
   raw_variable = c("DIABETE4", "INCOME3", "EDUCA", "_AGEG5YR", "SEXVAR", "_RACEGR3", "_LLCPWT",
     "_STSTR", "_PSU", "_STATE", "IYEAR", "DISPCODE"),
   analysis_variable = c("diabetes_alt; diabetes", "income_cat", "education_cat", "age_cat", "sex",
     "race_cat",
   "_LLCPWT", "_STSTR", "_PSU", "geo_eligible", "year_2025", "DISPCODE"),
   role = c("Primary and restricted outcome", "Exposure", "Exposure", "Covariate", "Covariate",
     "Covariate",
   "Final weight", "Stratum", "PSU", "Geographic domain", "Year sensitivity", "Nonresponse audit"),
   coding = c("Primary: 1=case; 2,3,4=noncase; 7,9,NA=missing. Restricted: 1 vs 3; others excluded.",
   "1 <10k; 2 10-<15k; 3 15-<20k; 4 20-<25k; 5 25-<35k; 6 35-<50k; 7 50-<75k; 8 75-<100k; 9 100-<150k; 10 150-<200k; 11 200k+ USD; 77/99 missing",
   "1 none/K; 2 grades 1-8; 3 grades 9-11; 4 high school/GED; 5 college 1-3 years; 6 college 4+ years; 9 missing",
   "1 18-24; 2 25-29; 3 30-34; 4 35-39; 5 40-44; 6 45-49; 7 50-54; 8 55-59; 9 60-64; 10 65-69; 11 70-74; 12 75-79; 13 80+; 14 missing",
   "1 Male; 2 Female",
   "1 White non-Hispanic; 2 Black non-Hispanic; 3 other non-Hispanic; 4 multiracial non-Hispanic; 5 Hispanic; 9 missing",
   "Positive final survey weight", "Sampling stratum identifier",
     "Primary sampling unit identifier",
   "Exclude 66 Guam and 72 Puerto Rico from primary domain",
   "2025 or 2026 interviews; full release primary; 2025 only sensitivity",
   "1100 complete; 1200 partial-complete; retain both if eligible"),
   reference = c("Noncase", "11 ($200k+)", "6 (college 4+ years)", "1 (18-24)", "Male", "1",
     rep(NA_character_, 6)))

  # 7. Figures
  # ------------------------------------------------------------------

  # Step 58: Plot missing data

  missing_plot <- ggplot(missing_summary,
         aes(x = reorder(variable, -missing_percent),
             y = missing_percent)) +
    geom_col(fill = "steelblue") +
    geom_text(aes(label = missing_percent),
              vjust = -0.5) +
    labs(
      title = "Missing or excluded analytical responses",
      subtitle = "Broader diagnosed diabetes outcome | Full release",
      x = "Variable",
      y = "Missing Data (%)"
    ) +
    theme_minimal()

  # Step 59: Plot the income distribution

  income_distribution_plot <- ggplot(subset(brfss_analysis, !is.na(income_cat)),
         aes(x = income_cat)) +
    geom_bar(fill = "steelblue") +
    scale_x_discrete(
      limits = as.character(1:11),
      labels = c("<10k", "10-<15k", "15-<20k",
                 "20-<25k", "25-<35k", "35-<50k",
                 "50-<75k", "75-<100k", "100-<150k",
                 "150-<200k", "200k+")
    ) +
    labs(
      title = "Distribution of Household Income",
      subtitle = "BRFSS 2025 | Unweighted full-release sample",
      x = "Annual Household Income (USD)",
      y = "Number of Participants"
    ) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

  # Step 60: Plot the education distribution

  education_distribution_plot <- ggplot(subset(brfss_analysis, !is.na(education_cat)),
         aes(x = education_cat)) +
    geom_bar(fill = "steelblue") +
    scale_x_discrete(
      limits = as.character(1:6),
      labels = c("No school/Kindergarten",
                 "Grades 1-8",
                 "Grades 9-11",
                 "Grade 12/GED",
                 "College 1-3 years",
                 "College 4+ years")
    ) +
    labs(
      title = "Distribution of Education Level",
      subtitle = "BRFSS 2025 | Unweighted full-release sample",
      x = "Education Level",
      y = "Number of Participants"
    ) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

  # Step 61: Plot the age distribution

  age_distribution_plot <- ggplot(subset(brfss_analysis, !is.na(age_cat)),
         aes(x = age_cat)) +
    geom_bar(fill = "steelblue") +
    scale_x_discrete(
      limits = as.character(1:13),
      labels = c("18-24", "25-29", "30-34",
                 "35-39", "40-44", "45-49",
                 "50-54", "55-59", "60-64",
                 "65-69", "70-74", "75-79",
                 "80+")
    ) +
    labs(
      title = "Distribution of Participant Age",
      subtitle = "BRFSS 2025 | Unweighted full-release sample",
      x = "Age Group (Years)",
      y = "Number of Participants"
    ) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

  # Step 62: Plot weighted diabetes prevalence by income

  income_plot <- ggplot(income_results,
                        aes(x = income_label, y = prevalence)) +
    geom_col(fill = "steelblue") +
    geom_errorbar(
      aes(ymin = lower_CI, ymax = upper_CI),
      width = 0.2
    ) +
    geom_text(
      aes(y = upper_CI, label = round(prevalence, 1)),
      vjust = -0.5,
      size = 3
    ) +
    labs(
      title = "Weighted Diabetes Prevalence by Household Income",
      subtitle = "BRFSS 2025 | Broader diagnosed diabetes outcome | 95% CIs",
      x = "Annual Household Income (USD)",
      y = "Weighted Diabetes Prevalence (%)"
    ) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

  # Step 63: Plot weighted diabetes prevalence by education

  education_plot <- ggplot(education_results,
                           aes(x = education_label, y = prevalence)) +
    geom_col(fill = "steelblue") +
    geom_errorbar(
      aes(ymin = lower_CI, ymax = upper_CI),
      width = 0.2
    ) +
    geom_text(
      aes(y = upper_CI, label = round(prevalence, 1)),
      vjust = -0.5,
      size = 3
    ) +
    labs(
      title = "Weighted Diabetes Prevalence by Education Level",
      subtitle = "BRFSS 2025 | Broader diagnosed diabetes outcome | 95% CIs",
      x = "Education Level",
      y = "Weighted Diabetes Prevalence (%)"
    ) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

  # Step 64: Prepare data for the adjusted odds ratio plot

  forest_data <- subset(
    adjusted_OR_results,
    grepl("^income_cat|^education_cat", variable)
  )

  forest_data$group <- ifelse(
    grepl("^income_cat", forest_data$variable),
    "Household Income",
    "Education Level"
  )

  forest_data$group <- factor(
    forest_data$group,
    levels = c("Household Income", "Education Level")
  )

  # Step 65: Create the adjusted odds ratio forest plot

  forest_plot <- ggplot(
    forest_data,
    aes(x = AOR, y = variable)
  ) +
    geom_point(color = "steelblue", size = 3) +
    geom_errorbar(
      aes(xmin = lower_CI, xmax = upper_CI),
      width = 0.2,
      orientation = "y"
    ) +
    geom_vline(
      xintercept = 1,
      linetype = "dashed",
      color = "gray40"
    ) +
    scale_x_log10() +
    scale_y_discrete(
      limits = function(x) rev(c(
        intersect(paste0("income_cat", 1:10), x),
        intersect(paste0("education_cat", 1:5), x)
      )),
      labels = c(
        "income_cat1" = "<$10,000",
        "income_cat2" = "$10,000-14,999",
        "income_cat3" = "$15,000-19,999",
        "income_cat4" = "$20,000-24,999",
        "income_cat5" = "$25,000-34,999",
        "income_cat6" = "$35,000-49,999",
        "income_cat7" = "$50,000-74,999",
        "income_cat8" = "$75,000-99,999",
        "income_cat9" = "$100,000-149,999",
        "income_cat10" = "$150,000-199,999",
        "education_cat1" = "No school/Kindergarten",
        "education_cat2" = "Grades 1-8",
        "education_cat3" = "Grades 9-11",
        "education_cat4" = "High school/GED",
        "education_cat5" = "College 1-3 years"
      )
    ) +
    facet_grid(
      group ~ .,
      scales = "free_y",
      space = "free_y"
    ) +
    labs(
      title = "Socioeconomic Factors and Diabetes",
      subtitle = "BRFSS 2025 | Broader diagnosed diabetes outcome",
      x = "Adjusted Odds Ratio (95% CI)",
      y = NULL,
      caption = paste(
        "Reference groups: Income $200,000+;",
        "College 4+ years.\n",
        "Model includes income, education, age, sex and race/ethnicity."
      )
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold"),
      strip.text = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      plot.caption = element_text(hjust = 0)
    )

  # 8. Export and final checks
  # ------------------------------------------------------------------

  # Step 66: Back up existing output folders

  output_dirs <- c("results_final", "figures_final")

  existing_dirs <- output_dirs[dir.exists(output_dirs)]

  if (length(existing_dirs)) {
    nonempty <- existing_dirs[vapply(existing_dirs,
      function(d) length(list.files(d, all.files = TRUE, no.. = TRUE)) > 0, logical(1))]

    if (length(nonempty)) {
      backup_dir <- tempfile(pattern = paste0("BRFSS_final_backup_", format(Sys.time(),
        "%Y%m%d_%H%M%S"), "_"),
                             tmpdir = ".")

      if (!dir.create(backup_dir)) stop("Could not create an output backup.")
      if (!all(file.copy(nonempty, backup_dir, recursive = TRUE)))
        stop("Output backup failed; existing exports have not been overwritten.")

      message("Previous output folders backed up to: ", backup_dir)
    }
  }

  # Step 67: Create output folders

  for (d in output_dirs) {
    if (!dir.exists(d) && !dir.create(d)) stop("Could not create ", d)
  }

  # Step 68: Organize and export the final result tables

  tables <- list(
    input_summary = input_summary,
    raw_variable_counts = raw_variable_counts,
    recoding_audit = recoding_audit,
    data_dictionary = data_dictionary,
    sample_flow = sample_flow,
    missing_data_summary = missing_summary,
    diabetes_exclusions = diabetes_exclusions,
    income_nonresponse_by_disposition = income_nonresponse_by_disposition,
    unweighted_completeness_comparison = unweighted_completeness_comparison,
    survey_design_checks = survey_design_checks,
    overall_diabetes_prevalence = prevalence_alt_results,
    outcome_definition_prevalence = outcome_definition_prevalence,
    income_diabetes_prevalence = income_results,
    education_diabetes_prevalence = education_results,
    crude_regression_results = crude_OR_results,
    adjusted_regression_results = adjusted_OR_results,
    crude_adjusted_comparison = comparison_results,
    restricted_outcome_regression_results = broader_model_results[[6]],
    sensitivity_year_regression_results = broader_model_results[[4]],
    sensitivity_geo_regression_results = broader_model_results[[5]],
    sensitivity_year_comparison = comparisons[[1]],
    sensitivity_geo_comparison = comparisons[[2]],
    sensitivity_restricted_comparison = comparisons[[3]],
    sensitivity_summary = sensitivity_summary,
    missingness_prevalence = missingness_results,
    lonely_PSU_prevalence_comparison = psu_prevalence,
    lonely_PSU_regression_comparison = psu_regression,
    lonely_PSU_summary = psu_summary,
    final_model_checks = final_model_checks
  )

  for (name in names(tables)) write.csv(
    tables[[name]],
    file.path("results_final", paste0(name, ".csv")),
    row.names = FALSE)

  # Step 69: Save R session information and model summaries

  capture.output(sessionInfo(), file = file.path("results_final", "session_info.txt"))

  capture.output({
   for(name in names(broader_models)) {
    cat("\n", name, "\n")

    print(summary(broader_models[[name]]))
   }
  }, file = file.path("results_final", "model_summaries.txt"))

  # Step 70: Save the analysis notes

  writeLines(c("PRIMARY: broader diagnosed diabetes (DIABETE4 1 vs 2/3/4).",
   "SENSITIVITY: restricted 1 vs 3; other responses excluded.",
   "Geography: exclude Guam and Puerto Rico in primary analysis; full released interview years.",
   "Descriptive population: geographic eligibility and valid outcome; group estimates also require valid group.",
   "Regression: complete cases for diabetes, income, education, age, sex, race/ethnicity.",
   "ORs are not prevalence ratios; associations are cross-sectional, not causal.",
   "Results in percentages unless explicitly marked proportions; SE in percentage points for prevalence.",
   "Missingness and distribution plots are unweighted full-release summaries.",
   "Data dictionary is based on project coding; verify against the official release codebook before publication.",
   paste("Run mode:",
     if(reuse_existing)"existing verified session (no refitting)" else "fresh independent run"),
   "Previously verified restricted outputs are not overwritten."),
   file.path("results_final", "analysis_notes.txt"))

  # Step 71: Specify the seven figure files

  plot_specs <- list(
    missing_data_plot = list(plot = missing_plot, width = 8, height = 5),
    income_distribution = list(plot = income_distribution_plot, width = 10, height = 5),
    education_distribution = list(plot = education_distribution_plot, width = 8, height = 6),
    age_distribution = list(plot = age_distribution_plot, width = 10, height = 5),
    income_diabetes_prevalence = list(plot = income_plot, width = 10, height = 6),
    education_diabetes_prevalence = list(plot = education_plot, width = 10, height = 6),
    adjusted_diabetes_forest_plot = list(plot = forest_plot, width = 10, height = 7)
  )

  # Step 72: Export the seven figures

  for (name in names(plot_specs)) {
    spec <- plot_specs[[name]]

    ggsave(filename = file.path("figures_final", paste0(name, ".png")), plot = spec$plot,
           width = spec$width, height = spec$height, units = "in", dpi = 300, bg = "white")
  }

  # Step 73: Check that all expected output files exist

  expected_files <- c(file.path("results_final", paste0(names(tables), ".csv")),
                      file.path("results_final", c("session_info.txt", "model_summaries.txt",
                        "analysis_notes.txt")),
                      file.path("figures_final", paste0(names(plot_specs), ".png")))

  stopifnot(all(file.exists(expected_files)), all(file.info(expected_files)$size > 0))

  # Step 74: Print the final validation results

  print(final_model_checks, row.names = FALSE)

  print(sensitivity_summary, row.names = FALSE)

  print(psu_summary, row.names = FALSE)

  message("FINAL EXPORT COMPLETE: results_final/ and figures_final/")
})
