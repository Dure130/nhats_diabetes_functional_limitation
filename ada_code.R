# Install packages
install.packages("haven")
# Load required packages
library(haven)
# Import dataset
nhats <- read_dta(file.choose())
# Examine study variables
# Diabetes status
table(nhats$hc14disescn6, useNA = "ifany")
# Recode diabetes status
nhats$diabetes <- ifelse(nhats$hc14disescn6 %in% c(1, 7), 1,
                         ifelse(nhats$hc14disescn6 == 2, 0, NA))
#Vigorous physical activity
table(nhats$pa14vigoractv, useNA = "ifany")
# Recode vigorous physical activity
nhats$vigorous_activity <- ifelse(nhats$pa14vigoractv == 1, 1,
                                  ifelse(nhats$pa14vigoractv == 2, 0, NA))
# Examine walking ability
table(nhats$pc14walk6blks,
      nhats$pc14walk3blks,
      useNA = "ifany")
# Construct walking capacity score
nhats$walking_score <- ifelse(
  nhats$pc14walk6blks == 1, 2,
  ifelse(nhats$pc14walk6blks %in% c(2, -7, -8) &
           nhats$pc14walk3blks == 1, 1,
         ifelse(nhats$pc14walk6blks %in% c(2, -7, -8) &
                  nhats$pc14walk3blks == 2, 0, NA)))
table(nhats$walking_score, useNA = "ifany")
# Examine stair-climbing ability
table(nhats$pc14up20stair,
      nhats$pc14up10stair,
      useNA = "ifany")
# Construct stair-climbing score
nhats$stairs_score <- ifelse(
  nhats$pc14up20stair == 1, 2,
  ifelse(nhats$pc14up20stair %in% c(2, -7, -8) &
           nhats$pc14up10stair == 1, 1,
         ifelse(nhats$pc14up20stair %in% c(2, -7, -8) &
                  nhats$pc14up10stair == 2, 0, NA)))
# Check the new variable
table(nhats$stairs_score, useNA = "ifany")
# Examine carrying ability
table(nhats$pc14car20pnds,
      nhats$pc14car10pnds,
      useNA = "ifany")
# Construct carrying capacity score
nhats$carrying_score <- ifelse(
  nhats$pc14car20pnds == 1, 2,
  ifelse(nhats$pc14car20pnds %in% c(2, -7, -8) &
           nhats$pc14car10pnds == 1, 1,
         ifelse(nhats$pc14car20pnds %in% c(2, -7, -8) &
                  nhats$pc14car10pnds == 2, 0, NA)))
# Check the new variable
table(nhats$carrying_score, useNA = "ifany")
# Examine kneeling and bending ability
table(nhats$pc14geonknees,
      nhats$pc14bendover,
      useNA = "ifany")
# Construct bending capacity score
nhats$bending_score <- ifelse(
  nhats$pc14geonknees == 1, 2,
  ifelse(nhats$pc14geonknees %in% c(2, -7, -8) &
           nhats$pc14bendover == 1, 1,
         ifelse(nhats$pc14geonknees %in% c(2, -7, -8) &
                  nhats$pc14bendover == 2, 0, NA)))
# Check the new variable
table(nhats$bending_score, useNA = "ifany")
# Examine overhead reaching ability
table(nhats$pc14hvobovrhd,
      nhats$pc14rechovrhd,
      useNA = "ifany")
# Construct reaching capacity score
nhats$reaching_score <- ifelse(
  nhats$pc14hvobovrhd == 1, 2,
  ifelse(nhats$pc14hvobovrhd %in% c(2, -7, -8) &
           nhats$pc14rechovrhd == 1, 1,
         ifelse(nhats$pc14hvobovrhd %in% c(2, -7, -8) &
                  nhats$pc14rechovrhd == 2, 0, NA)))
# Check the new variable
table(nhats$reaching_score, useNA = "ifany")
# Examine hand function
table(nhats$pc14opnjarwhd,
      nhats$pc14grspsmobj,
      useNA = "ifany")
# Construct hand function score
nhats$hand_score <- ifelse(
  nhats$pc14opnjarwhd == 1, 2,
  ifelse(nhats$pc14opnjarwhd %in% c(2, -7, -8) &
           nhats$pc14grspsmobj == 1, 1,
         ifelse(nhats$pc14opnjarwhd %in% c(2, -7, -8) &
                  nhats$pc14grspsmobj == 2, 0, NA)))
# Check the new variable
table(nhats$hand_score, useNA = "ifany")
# Construct composite physical capacity score
nhats$physical_capacity <- nhats$walking_score +
  nhats$stairs_score +
  nhats$carrying_score +
  nhats$bending_score +
  nhats$reaching_score +
  nhats$hand_score
# Frequency distribution
table(nhats$physical_capacity, useNA = "ifany")
# Summary statistics
summary(nhats$physical_capacity)
# Standard deviation
sd(nhats$physical_capacity, na.rm = TRUE)
# Construct binary functional limitation outcome
nhats$functional_limitation <- ifelse(
  nhats$physical_capacity == 12, 0, 1)
table(nhats$functional_limitation, useNA = "ifany")
#Confounding variables
#Age
table(nhats$r14d2intvrage, useNA = "ifany")
nhats$age <- factor(
  nhats$r14d2intvrage,
  levels = c(1, 2, 3, 4, 5, 6),
  labels = c("65-69", "70-74", "75-79",
             "80-84", "85-89", "90+"))
table(nhats$age, useNA = "ifany")
table(nhats$r14d2intvrage,
      nhats$age,
      useNA = "ifany")
#Gender
table(nhats$r13dgender, useNA = "ifany")
nhats$gender <- factor(
  nhats$r13dgender,
  levels = c(1, 2),
  labels = c("Male", "Female"))
table(nhats$gender, useNA = "ifany")
table(nhats$r13dgender,
      nhats$gender,
      useNA = "ifany")
#Race and ethnicity
table(nhats$rl13dracehisp, useNA = "ifany")
nhats$race_ethnicity <- factor(
  nhats$rl13dracehisp,
  levels = c(1, 2, 3, 4, 5),
  labels = c("Non-Hispanic White",
             "Non-Hispanic Black",
             "Other or multiracial",
             "Hispanic",
             "Other or multiracial"))
table(nhats$race_ethnicity, useNA = "ifany")
#Marital status
table(nhats$hh14dmarstat, useNA = "ifany")
nhats$marital_status <- factor(
  nhats$hh14dmarstat,
  levels = c(1, 2, 3, 4, 5, 6),
  labels = c("Married or partnered",
             "Married or partnered",
             "Separated or divorced",
             "Separated or divorced",
             "Widowed",
             "Never married"))
table(nhats$marital_status, useNA = "ifany")
table(nhats$hh14dmarstat,
      nhats$marital_status,
      useNA = "ifany")
#Education
table(nhats$el13dhigstschl, useNA = "ifany")
# Recode education
nhats$education <- factor(
  nhats$el13dhigstschl,
  levels = c(1, 2, 3, 4, 5, 6, 7, 8, 9),
  labels = c("Less than high school",
             "Less than high school",
             "Less than high school",
             "High school graduate",
             "Some postsecondary education",
             "Some postsecondary education",
             "Some postsecondary education",
             "Bachelor's degree or higher",
             "Bachelor's degree or higher"))
table(nhats$education, useNA = "ifany")
#Income
summary(nhats$ia14totinc)
table(nhats$ia14totinc < 0, useNA = "ifany")
# Recode income
nhats$income <- ifelse(nhats$ia14totinc >= 0,
                       nhats$ia14totinc, NA)
# Determine the number of complete cases excluding income
sum(complete.cases(nhats[, c(
  "functional_limitation",
  "diabetes",
  "vigorous_activity",
  "age",
  "gender",
  "race_ethnicity",
  "marital_status",
  "education")]))
# Calculate complete cases including income
sum(complete.cases(nhats[, c(
  "functional_limitation",
  "diabetes",
  "vigorous_activity",
  "age",
  "gender",
  "race_ethnicity",
  "marital_status",
  "education",
  "income")]))
# Install and load survey package
install.packages("survey")
library(survey)
# Define study variables
study_variables <- c(
  "functional_limitation",
  "diabetes",
  "vigorous_activity",
  "age",
  "gender",
  "race_ethnicity",
  "marital_status",
  "education",
  "income"
)
# Identify participants with complete data
nhats$complete_case <- complete.cases(
  nhats[, study_variables])
# Confirm complete-case sample size
table(nhats$complete_case)
# Examine survey weights
summary(nhats$w14anfinwgt0)
# Examine sampling strata
table(nhats$w14varstrat, useNA = "ifany")
# Examine sampling clusters
table(nhats$w14varunit, useNA = "ifany")
# Check survey weight eligibility among complete cases
table(nhats$complete_case,
      nhats$w14anfinwgt0 > 0,
      useNA = "ifany")
# Specify the NHATS complex survey design
nhats_design <- svydesign(
  id = ~w14varunit,
  strata = ~w14varstrat,
  weights = ~w14anfinwgt0,
  data = nhats,
  nest = TRUE
)
# Restrict the survey design to complete cases
# with positive survey weights
nhats_complete_design <- subset(
  nhats_design,
  complete_case == TRUE & w14anfinwgt0 > 0
)
# Confirm final analytical sample size
nrow(nhats_complete_design$variables)
# Rescale income into units of $10,000
nhats_complete_design <- update(
  nhats_complete_design,
  income_10000 = income / 10000
)
# Examine rescaled income
summary(nhats_complete_design$variables$income_10000)
# Unweighted frequency of diabetes
table(nhats_complete_design$variables$diabetes)
# Survey-weighted percentage of diabetes
round(prop.table(
  svytable(~diabetes, nhats_complete_design)
) * 100, 2)
# Unweighted frequency of functional limitation
table(nhats_complete_design$variables$functional_limitation)
# Survey-weighted percentage of functional limitation
round(prop.table(
  svytable(~functional_limitation, nhats_complete_design)
) * 100, 2)
# Unweighted frequency of vigorous physical activity
table(nhats_complete_design$variables$vigorous_activity)
# Survey-weighted percentage of vigorous physical activity
round(prop.table(
  svytable(~vigorous_activity, nhats_complete_design)
) * 100, 2)
# Survey-weighted median and quartiles of income
svyquantile(
  ~income,
  design = nhats_complete_design,
  quantiles = c(0.25, 0.50, 0.75),
  ci = FALSE
)
# Calculate survey-weighted mean income
svymean(~income, nhats_complete_design)
# Calculate survey-weighted standard deviation
sqrt(svyvar(~income, nhats_complete_design))
# Unweighted frequency of age categories
table(nhats_complete_design$variables$age)
# Survey-weighted percentage of age categories
round(prop.table(
  svytable(~age, nhats_complete_design)
) * 100, 2)
# Unweighted frequency of gender
table(nhats_complete_design$variables$gender)
# Survey-weighted percentage of gender
round(prop.table(
  svytable(~gender, nhats_complete_design)
) * 100, 2)
# Unweighted frequency of race and ethnicity
table(nhats_complete_design$variables$race_ethnicity)
# Survey-weighted percentage of race and ethnicity
round(prop.table(
  svytable(~race_ethnicity, nhats_complete_design)
) * 100, 2)
# Unweighted frequency of marital status
table(nhats_complete_design$variables$marital_status)
# Survey-weighted percentage of marital status
round(prop.table(
  svytable(~marital_status, nhats_complete_design)
) * 100, 2)
# Unweighted frequency of education
table(nhats_complete_design$variables$education)
# Survey-weighted percentage of education
round(prop.table(
  svytable(~education, nhats_complete_design)
) * 100, 2)
# Descriptive statistics stratified by diabetes status
# Participants without diabetes
no_diabetes_design <- subset(
  nhats_complete_design,
  diabetes == 0
)
# Participants with diabetes
diabetes_design <- subset(
  nhats_complete_design,
  diabetes == 1
)
# Confirm sample sizes
nrow(no_diabetes_design$variables)
nrow(diabetes_design$variables)
# Identify categorical variables for stratified analysis
categorical_variables <- c(
  "age",
  "gender",
  "race_ethnicity",
  "marital_status",
  "education",
  "vigorous_activity",
  "functional_limitation"
)
# Calculate unweighted frequencies by diabetes status
for (var in categorical_variables) {
  print(var)
  
  print(table(
    nhats_complete_design$variables[[var]],
    nhats_complete_design$variables$diabetes
  ))
}
# Calculate survey-weighted column percentages
# within each diabetes group
for (var in categorical_variables) {
  print(var)
  
  print(round(prop.table(
    svytable(
      reformulate(c(var, "diabetes")),
      nhats_complete_design
    ),
    margin = 2
  ) * 100, 2))
}
# Survey-weighted mean income
svymean(~income, no_diabetes_design)
# Survey-weighted standard deviation
sqrt(svyvar(~income, no_diabetes_design))
# Survey-weighted median and quartiles
svyquantile(
  ~income,
  design = no_diabetes_design,
  quantiles = c(0.25, 0.50, 0.75),
  ci = FALSE
)
# Survey-weighted mean income
svymean(~income, diabetes_design)
# Survey-weighted standard deviation
sqrt(svyvar(~income, diabetes_design))
# Survey-weighted median and quartiles
svyquantile(
  ~income,
  design = diabetes_design,
  quantiles = c(0.25, 0.50, 0.75),
  ci = FALSE
)
# Survey-weighted mean income among participants with diabetes
svymean(~income, diabetes_design)
# Survey-weighted standard deviation
sqrt(svyvar(~income, diabetes_design))
# Install and load required packages
if (!requireNamespace("officer", quietly = TRUE)) {
  install.packages("officer")
}

library(officer)
library(survey)

# Define survey design groups
designs <- list(
  "Overall (N = 5,036)" = nhats_complete_design,
  "No diabetes (n = 3,403)" = no_diabetes_design,
  "Diabetes (n = 1,633)" = diabetes_design
)

# Function to summarize categorical variables
categorical_summary <- function(variable, heading, labels = NULL) {
  
  categories <- names(table(
    nhats_complete_design$variables[[variable]]
  ))
  
  if (is.null(labels)) {
    labels <- categories
  }
  
  result <- data.frame(
    Characteristics = c(heading, labels)
  )
  
  for (group in names(designs)) {
    
    design <- designs[[group]]
    
    # Unweighted frequencies
    counts <- table(design$variables[[variable]])
    
    # Survey-weighted percentages
    percentages <- prop.table(
      svytable(reformulate(variable), design)
    ) * 100
    
    result[[group]] <- c(
      "",
      sprintf("%d (%.2f)",
              as.integer(counts[categories]),
              as.numeric(percentages[categories]))
    )
  }
  
  return(result)
}

# Summarize income
income_summary <- data.frame(
  Characteristics = c(
    "Annual income ($)",
    "Mean (SD)",
    "Median (Q1-Q3)"
  )
)

for (group in names(designs)) {
  
  design <- designs[[group]]
  
  mean_income <- as.numeric(svymean(~income, design))
  
  sd_income <- sqrt(as.numeric(svyvar(~income, design)))
  
  quartiles <- as.numeric(
    svyquantile(
      ~income, design,
      quantiles = c(0.25, 0.50, 0.75),
      ci = FALSE
    )[[1]]
  )
  
  income_summary[[group]] <- c(
    "",
    sprintf("%.0f (%.0f)", mean_income, sd_income),
    sprintf("%.0f (%.0f-%.0f)",
            quartiles[2], quartiles[1], quartiles[3])
  )
}

# Combine all descriptive statistics
table1 <- rbind(
  categorical_summary("age", "Age, years"),
  categorical_summary("gender", "Gender"),
  categorical_summary("race_ethnicity", "Race and ethnicity"),
  categorical_summary("marital_status", "Marital status"),
  categorical_summary("education", "Education"),
  income_summary,
  categorical_summary(
    "vigorous_activity",
    "Vigorous physical activity",
    c("No", "Yes")
  ),
  categorical_summary(
    "functional_limitation",
    "Functional limitation",
    c("No", "Yes")
  )
)

# View completed descriptive table
View(table1)

# Create Word document
doc <- read_docx()

# Add table title
doc <- body_add_par(
  doc,
  "Table 1. Descriptive characteristics of older adults by diabetes status, NHATS 2024",
  style = "heading 1"
)

# Insert descriptive table
doc <- body_add_table(doc, value = table1)

# Add table footnote
doc <- body_add_par(
  doc,
  paste(
    "Frequencies are unweighted.",
    "Percentages and income statistics are survey-weighted.",
    "SD = standard deviation.",
    "Q1 = 25th percentile; Q3 = 75th percentile."
  )
)
# Select a folder to save the document
output_folder <- choose.dir()
if (is.na(output_folder)) {
  stop("No folder selected.")
}
# Save Word document
print(
  doc,
  target = file.path(
    output_folder,
    "Table1_NHATS_2024.docx"
  )
)
# LOGISTIC REGRESSION ANALYSIS
# Check for sparse cell counts
# Diabetes and functional limitation
table(
  nhats_complete_design$variables$functional_limitation,
  nhats_complete_design$variables$diabetes
)
# Age and functional limitation
table(
  nhats_complete_design$variables$functional_limitation,
  nhats_complete_design$variables$age
)
# Gender and functional limitation
table(
  nhats_complete_design$variables$functional_limitation,
  nhats_complete_design$variables$gender
)
# Race and ethnicity and functional limitation
table(
  nhats_complete_design$variables$functional_limitation,
  nhats_complete_design$variables$race_ethnicity
)
# Marital status and functional limitation
table(
  nhats_complete_design$variables$functional_limitation,
  nhats_complete_design$variables$marital_status
)
# Education and functional limitation
table(
  nhats_complete_design$variables$functional_limitation,
  nhats_complete_design$variables$education
)
# Check sparse cell counts for the effect modifier
table(
  nhats_complete_design$variables$functional_limitation,
  nhats_complete_design$variables$vigorous_activity
)
# Check sparse cell counts for effect modification
table(
  nhats_complete_design$variables$functional_limitation,
  nhats_complete_design$variables$diabetes,
  nhats_complete_design$variables$vigorous_activity
)
# Association between diabetes
# and functional limitation
# Unadjusted survey-weighted binary logistic regression
model1 <- svyglm(
  functional_limitation ~ diabetes,
  design = nhats_complete_design,
  family = quasibinomial()
)
# Obtain regression coefficients on the log odds scale
summary(model1)
# Obtain odds ratios and 95% confidence intervals
exp(cbind(
  OR = coef(model1),
  confint(model1)
))
# Adjusted survey-weighted binary logistic regression
model2 <- svyglm(
  functional_limitation ~ diabetes +
    age +
    gender +
    race_ethnicity +
    marital_status +
    education +
    income_10000,
  design = nhats_complete_design,
  family = quasibinomial()
)
# Examine regression coefficients
summary(model2)
# Obtain adjusted odds ratios and 95% confidence intervals
exp(cbind(
  OR = coef(model2),
  confint(model2)
))
# ASSUMPTION TESTING
# Assess linearity in the logit for income
# Create Box-Tidwell transformation term
nhats_complete_design <- update(
  nhats_complete_design,
  income_times_logincome = ifelse(
    income_10000 == 0,
    0,
    income_10000 * log(income_10000)
  ))
  # The Box-Tidwell-type test indicated a violation
  # of linearity in the logit for income (p = 0.004).
  # Therefore, income is categorized using the thresholds
  nhats_complete_design <- update(
    nhats_complete_design,
    income_cat = cut(
      income,
      breaks = c(-Inf, 25000, 50000, Inf),
      labels = c(
        "Less than $25,000",
        "$25,000 to less than $50,000",
        "$50,000 or more"
      ),
      right = FALSE
    )
  )
  
 # Set the reference category
  nhats_complete_design <- update(
    nhats_complete_design,
    income_cat = relevel(
      income_cat,
      ref = "$50,000 or more"
    )
  )
  
  # Examine the new categorical variable
  table(
    nhats_complete_design$variables$income_cat,
    useNA = "ifany"
  )
  
  # Survey-weighted percentages
  round(prop.table(
    svytable(~income_cat, nhats_complete_design)
  ) * 100, 2)
  
  # Check for sparse cell counts
  table(
    nhats_complete_design$variables$functional_limitation,
    nhats_complete_design$variables$income_cat
  )
# Fit survey-weighted Box-Tidwell-type model
model_linearity <- svyglm(
  functional_limitation ~ diabetes +
    age +
    gender +
    race_ethnicity +
    marital_status +
    education +
    income_10000 +
    income_times_logincome,
  design = nhats_complete_design,
  family = quasibinomial()
)
summary(model_linearity)
# Revised adjusted logistic regression model
# Income is included as a categorical variable
# because the linearity assumption was violated.
model3 <- svyglm(
  functional_limitation ~ diabetes +
    age +
    gender +
    race_ethnicity +
    marital_status +
    education +
    income_cat,
  design = nhats_complete_design,
  family = quasibinomial()
)
# Examine regression coefficients
summary(model3)
# Obtain adjusted odds ratios and 95% confidence intervals
exp(cbind(
  OR = coef(model3),
  confint(model3)
))
# ASSESSMENT OF MULTICOLLINEARITY
# Load the car package
library(car)
# Calculate generalized variance inflation factors
vif(model3)
# ASSESSMENT OF INFLUENTIAL OBSERVATIONS
# Calculate Cook's distance
cooks_d <- cooks.distance(model3)
# Calculate the screening cutoff used in class
cutoff <- 4 / nobs(model3)
cutoff
# Plot Cook's distance
plot(
  cooks_d,
  type = "h",
  main = "Cook's Distance",
  xlab = "Observation",
  ylab = "Cook's distance"
)
abline(h = cutoff, col = "red", lty = 2)
# SENSITIVITY ANALYSIS
# Create a separate survey design excluding
# potentially influential observations
nhats_sensitivity_design <- subset(
  nhats_complete_design,
  cooks_d < cutoff
)
# Check cell counts after excluding
# potentially influential observations
table(
  nhats_sensitivity_design$variables$functional_limitation,
  nhats_sensitivity_design$variables$diabetes
)
table(
  nhats_sensitivity_design$variables$functional_limitation,
  nhats_sensitivity_design$variables$age
)
# Calculate the proportion of observations retained
nrow(nhats_sensitivity_design$variables) /
  nrow(nhats_complete_design$variables)
# Adjusted model excluding potentially
# influential observations
model4 <- svyglm(
  functional_limitation ~ diabetes +
    age +
    gender +
    race_ethnicity +
    marital_status +
    education +
    income_cat,
  design = nhats_sensitivity_design,
  family = quasibinomial()
)
summary(model4)

exp(cbind(
  OR = coef(model4),
  confint(model4)
))
# Excluding 286 potentially influential observations (5.68%)
# substantially changed the regression estimates and introduced a sparse cell among participants aged 90 years and older.
# Therefore, all observations were retained in the primary adjusted logistic regression model (model3).
# Compare regression coefficients
# before and after exclusion
compareCoefs(model3, model4)
# GOODNESS-OF-FIT ASSESSMENT
# Obtain residuals and fitted probabilities
r <- residuals(model3, type = "response")
f <- fitted(model3)
# Group fitted probabilities into deciles
g <- cut(
  f,
  breaks = unique(c(-Inf, quantile(f, (1:9)/10), Inf))
)
# Update survey design for goodness-of-fit test
gof_design <- update(
  nhats_complete_design,
  gof_residuals = r,
  gof_groups = g
)
# Archer-Lemeshow goodness-of-fit test
gof_model <- svyglm(
  gof_residuals ~ gof_groups,
  design = gof_design
)
regTermTest(gof_model, ~gof_groups)
# Adjusted model without interaction
model5 <- svyglm(
  functional_limitation ~ diabetes +
    vigorous_activity +
    age +
    gender +
    race_ethnicity +
    marital_status +
    education +
    income_cat,
  design = nhats_complete_design,
  family = quasibinomial()
)
summary(model5)
# Adjusted model with interaction
model6 <- svyglm(
  functional_limitation ~ diabetes * vigorous_activity +
    age +
    gender +
    race_ethnicity +
    marital_status +
    education +
    income_cat,
  design = nhats_complete_design,
  family = quasibinomial()
)
summary(model6)
# Survey-adjusted test for effect modification
regTermTest(
  model6,
  ~diabetes:vigorous_activity
)