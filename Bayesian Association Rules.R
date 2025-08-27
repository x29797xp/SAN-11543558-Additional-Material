install.packages("haven")
install.packages("writexl")
install.packages("readr")
install.packages("dplyr")
library(haven)   # to read .dta
library(writexl) # to write .xlsx
library(readr)   # fast CSV reader
library(dplyr)   # handy data manipulation
library(purrr)
library(ggplot2)   # plotting
library(gridExtra) # arrange multiple plots
library(tidyr)      # pivot_longer
library(arules)      
library(arulesViz)   
library(brms)
#####Extract required variables from the SCF file and perform initial cleaning

# Read the Stata file
data <- read_dta("p13i6.dta")

# Extract the three variables: industry, job title, and wage
occupation_jobtitle <- data[, c("x7402", "x7401", "x5702")] |>
  setNames(c("industry_name", "job_title_name", "wage")) |>
  subset(!(industry_name == 0 | job_title_name == 0 | wage == 0))

# Write the cleaned data to an Excel file
write_xlsx(
  list("Sheet1" = occupation_jobtitle),
  path = "occupation and job title.xlsx"
)

#####Extract required variables from the faps file
faps <- read_csv("faps_household_puf.csv", show_col_types = FALSE)

faps_subset<- faps |> 
  select(
    hhnum,pctpovguidehh_r, exprentmrtg_r, hhsize, numguests, liqassets,
    foodstorenum, ndinnersouthh, region, nonmetro, healthycost,
    housingown, eathealthyhh,inchhavg_r
  )

# Recode -998, -997, -996 as NA
faps_subset[] <- lapply(faps_subset, function(col) {
  ifelse(col %in% c(-998, -997, -996), NA, col)
})

# Drop any row containing NA
faps_subset <- na.omit(faps_subset)

write_xlsx(
  list("Sheet1" = faps_subset),
  path = "faps_subset.xlsx"
)

#####Combine FAPS household survey data with SCF occupation-income distributions.
# Remove extreme tails (bottom 5 % / top 5 %) from SCF wages by industry-job.
occ_trimmed <- occupation_jobtitle %>%
  group_by(industry_name, job_title_name) %>%
  mutate(
    q_low  = quantile(wage, 0.05, na.rm = TRUE),
    q_high = quantile(wage, 0.95, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  filter(wage >= q_low, wage <= q_high)
# Build kernel density estimates for each industry-job pair
safe_density <- function(x) {
  if (length(unique(x)) < 2) return(NULL)
  density(x, na.rm = TRUE)
}
# For every FAPS record, draw an industry-job label whose wage density 
#most closely matches the household’s reported annual income.
get_density_value <- function(val, dens) {
  if (is.null(dens)) return(0)
  approx(dens$x, dens$y, xout = val, rule = 2)$y
}
#Build density table (industry × job title)
occ_density_list <- occ_trimmed %>%
  group_by(industry_name, job_title_name) %>%
  summarise(
    dens = list(safe_density(wage)),
    n    = n(),
    .groups = "drop"
  )
#Safe weighted sampler
safe_sample <- function(weights) {
  weights <- as.numeric(weights)
  if (any(is.na(weights)) || sum(weights, na.rm = TRUE) <= 0 || all(weights <= 0)) {
    sample(seq_along(weights), 1)
  } else {
    sample(seq_along(weights), 1, prob = weights)
  }
}
# Match industry-job to every FAPS row
faps_labeled <- faps_subset %>%
  rowwise() %>%
  mutate(
    weights = list({
      w <- map_dbl(occ_density_list$dens, ~ get_density_value(inchhavg_r, .x)) * occ_density_list$n
      if (all(is.na(w)) || sum(w, na.rm = TRUE) == 0) rep(1, length(w)) else w
    }),
    chosen_idx = safe_sample(weights),
    industry_name  = occ_density_list$industry_name[chosen_idx],
    job_title_name = occ_density_list$job_title_name[chosen_idx]
  ) %>%
  ungroup()

write_xlsx(
  list("Sheet1" = faps_labeled),
  path = "faps_labeled.xlsx"
)

####EDA
numeric_vars <- c("pctpovguidehh_r", "exprentmrtg_r")
categorical_vars <- c("hhsize", "numguests", "liqassets", "foodstorenum", "ndinnersouthh",
                      "region", "nonmetro", "healthycost", "housingown", "eathealthyhh",
                      "industry_name", "job_title_name")
# Subset extraction
faps_subset <- faps_labeled %>% 
  select(any_of(c("hhnum", numeric_vars, categorical_vars)))

# Check counts of missing data and invalid values (-998/-997/-996) 
check_missing_counts <- function(column) {
  sapply(c("-998", "-997", "-996", "NA"), function(code) {
    if (code == "NA") {
      sum(is.na(column))
    } else {
      sum(column == as.numeric(code), na.rm = TRUE)
    }
  })
}

missing_data_summary <- sapply(faps_subset, check_missing_counts) %>%
  t() %>%
  as.data.frame() %>%
  setNames(c("Count_-998", "Count_-997", "Count_-996", "Count_NA")) %>%
  mutate(Variable = rownames(.)) %>%
  select(Variable, everything())

print(missing_data_summary)

## Purpose: Visualise the distribution of key continuous variables
## histograms with Q1, median and Q3 lines
# ----- 1. variables to plot -----
vars <- c("pctpovguidehh_r", "exprentmrtg_r", "hhsize",
          "foodstorenum", "ndinnersouthh")

# ----- 2. container for plots -----
plots <- list()

# ----- 3. loop over variables -----
for (var in vars) {
  data_var <- faps_subset[[var]]
  quants   <- quantile(data_var, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)
  
  # manual y-position for text annotation
  y_position <- switch(var,
                       "pctpovguidehh_r" = 400,
                       "exprentmrtg_r"   = 400,
                       "hhsize"          = 800,
                       "foodstorenum"    = 800,
                       "ndinnersouthh"   = 800)
  
  p_hist <- ggplot(faps_subset, aes(x = .data[[var]])) +
    geom_histogram(bins = 40, fill = "skyblue", color = "black") +
    geom_vline(xintercept = quants, linetype = "dashed", color = "red") +
    labs(x = var, y = "Count") +
    theme_minimal() +
    annotate("text",
             x = max(data_var, na.rm = TRUE) + 0.5,
             y = y_position,
             label = paste("Q1 = ", round(quants[1], 2), "\n",
                           "Median = ", round(quants[2], 2), "\n",
                           "Q3 = ", round(quants[3], 2)),
             hjust = 1, vjust = 1, color = "black", size = 3)
  
  plots[[var]] <- p_hist
}

# ----- 4. combine into 2×3 grid -----
grid.arrange(grobs = plots, nrow = 2, ncol = 3)

# ------------------------------------------------------------------
# Discretisation (binning) of continuous variables
# Each numeric variable is converted into an ordered categorical
# factor with 2–3 levels for easier interpretation in later analyses.
# ------------------------------------------------------------------
# 1. Poverty ratio --------------------------------------------------
pctpovguidehh_breaks <- c(-Inf, 113.1, 337.5, Inf)
pctpovguidehh_labels <- c("Low", "Medium", "High")
faps_subset$pctpovguidehh_r <- cut(
  faps_subset$pctpovguidehh_r,
  breaks = pctpovguidehh_breaks,
  labels = pctpovguidehh_labels,
  include.lowest = TRUE
)

# 2. Housing-cost-to-income ratio -----------------------------------
exprentmrtg_breaks <- c(-Inf, 358, 1000, Inf)
exprentmrtg_labels <- c("Low", "Medium", "High")
faps_subset$exprentmrtg_r <- cut(
  faps_subset$exprentmrtg_r,
  breaks = exprentmrtg_breaks,
  labels = exprentmrtg_labels,
  include.lowest = TRUE
)

# 3. Number of food stores nearby -----------------------------------
foodstorenum_breaks <- c(1, 3, 4, 20)
foodstorenum_labels <- c("Low", "Medium", "High")
faps_subset$foodstorenum <- cut(
  faps_subset$foodstorenum,
  breaks = foodstorenum_breaks,
  labels = foodstorenum_labels,
  include.lowest = TRUE,
  right = FALSE
)

# 4. Out-of-home dinner frequency -----------------------------------
ndinnersouthh_breaks <- c(0, 0.5, 1.5, 7)
ndinnersouthh_labels <- c("Never", "Medium", "High")
faps_subset$ndinnersouthh <- cut(
  faps_subset$ndinnersouthh,
  breaks = ndinnersouthh_breaks,
  labels = ndinnersouthh_labels,
  include.lowest = TRUE,
  right = FALSE
)

# 5. Household size -------------------------------------------------
hhsize_breaks <- c(-Inf, 2, 4, Inf)
hhsize_labels <- c("Low", "Medium", "High")
faps_subset$hhsize <- cut(
  faps_subset$hhsize,
  breaks = hhsize_breaks,
  labels = hhsize_labels,
  include.lowest = TRUE
)

# 6. Guest presence (any guest) -------------------------------------
numguests_breaks <- c(-Inf, 0, 2)
numguests_labels <- c("No", "Yes")
faps_subset$numguests <- cut(
  faps_subset$numguests,
  breaks = numguests_breaks,
  labels = numguests_labels,
  include.lowest = TRUE
)
# ------------------------------------------------------------------
# Visualise all discrete variables from faps_subset
# Each categorical/discretised variable is plotted as a bar chart
# to show its frequency distribution.
# ------------------------------------------------------------------
# ---- 1. variables to plot -----------------------------------------
target_vars <- c(
  "pctpovguidehh_r", "exprentmrtg_r",  "numguests",
  "liqassets", "foodstorenum", "ndinnersouthh", "region",
  "nonmetro", "healthycost", "housingown", "eathealthyhh",
  "industry_name", "job_title_name"
)

# ---- 2. long-format frequency table --------------------------------
long_counts <- faps_subset %>%               # use the cleaned dataset
  select(all_of(target_vars)) %>%            # keep only target vars
  pivot_longer(
    cols = everything(),
    names_to  = "variable",
    values_to = "value",
    values_transform = list(value = as.character)  # treat as categorical
  ) %>%
  group_by(variable, value) %>%
  summarise(count = n(), .groups = "drop")

# ---- 3. faceted bar plot (5×3 layout) ------------------------------
ggplot(long_counts, aes(x = value, y = count)) +
  geom_col(fill = "steelblue", color = "black", width = 0.7) +
  facet_wrap(~ variable, scales = "free_x", ncol = 5) +
  labs(x = "Value", y = "Frequency") +
  theme_minimal() +
  theme(
    axis.text.x  = element_text(angle = 45, hjust = 1, size = 8),
    strip.text   = element_text(face = "bold", size = 9),
    axis.title   = element_text(size = 10)
  )

# ---------------------------------------------------------
# Convert numeric codes to descriptive labels
# ---------------------------------------------------------
industry_map <- c(
  "Agriculture & Natural Resources" = 1,
  "Finance & Business Services" = 2,
  "Infrastructure & Professional Services" = 3,
  "Manufacturing & Publishing" = 4,
  "Mining & Construction" = 5,
  "Public Administration & Military" = 6,
  "Trade & Food Services" = 7
)

job_title_map <- c(
  "Agriculture & Resource Labor" = 1,
  "Management & Professions" = 2,
  "Technical & Administrative Support" = 3,
  "Production & Processing" = 4,
  "Construction & Equipment Maintenance" = 5,
  "Service & Protective Roles" = 6
)
# Reverse the mapping vectors (code → label)
industry_text  <- setNames(names(industry_map), industry_map)
job_title_text <- setNames(names(job_title_map), job_title_map)

# Replace numeric codes with their corresponding labels
faps_subset_ass <- faps_subset %>%
  mutate(
    industry_name  = industry_text[as.character(industry_name)],
    job_title_name = job_title_text[as.character(job_title_name)]
  )

# ------------------------------------------------------------------
# Extract variables for association-rule mining (Apriori)
# Dataset: faps_subset_ass
# Target:   ndinnersouthh (dinner-out frequency)
# ------------------------------------------------------------------
# 1. Select required columns
job <- faps_subset_ass[, c("ndinnersouthh", "industry_name", "job_title_name")]
colnames(job) <- c("ndinnersouthh", "industry", "job_title")

# 2. Preview
head(job)

# 3. Convert to factors
job$industry   <- as.factor(job$industry)
job$job_title  <- as.factor(job$job_title)

# 4. Transform to transactions (arules package)
library(arules)
job_trans <- as(job, "transactions")

summary(job_trans)
inspect(head(job_trans))

# 5. Generate association rules with ndinnersouthh as RHS
job_ndinner <- apriori(
  job_trans,
  parameter = list(supp = 0.01, conf = 0.1, minlen = 3, maxlen = 15),
  appearance = list(
    rhs = c("ndinnersouthh=High",
            "ndinnersouthh=Medium",
            "ndinnersouthh=Never"),
    default = "lhs"
  )
)

# 6. Inspect rules (top by lift)
inspect(head(job_ndinner, 10))

sorted_rules <- sort(job_ndinner, by = "lift", decreasing = TRUE)
inspect(head(sorted_rules, 20))

#####################################################################################################
# Bayesian Association Rules
#NOTE  Bayesian Lift must be computed ONE RULE AT A TIME.
# ------------------------------------------------------------------
# 1.  Each rule is defined by:
#     lhs  – one or more industry–job-title combinations
#     rhs  – target dining-out level (ndinnersouthh = ...)
#
# 2.  For every rule we compute the Bayesian Lift:
#        Lift = P(RHS | LHS) / P(RHS)
#     using brms and posterior samples.
#
# 3.  Rules with insufficient LHS cases (< 15) are skipped.
#####################################################################################################

# ------------------------------------------------------------------
# Helper: parse "column=value" strings into named lists
# ------------------------------------------------------------------
parse_condition <- function(cond_str) {
  parts <- strsplit(cond_str, "=")[[1]]
  list(column = parts[1], value = parts[2])
}

# ------------------------------------------------------------------
# Rule1
lhs <- c("industry=Manufacturing & Publishing", "job_title=Management & Professions")
rhs <- "ndinnersouthh=Medium"

# Rule2
lhs <- c("industry=Finance & Business Services", "job_title=Technical & Administrative Support")
rhs <- "ndinnersouthh=Never"

# Rule3
lhs <- c("industry=Infrastructure & Professional Services", "job_title=Service & Protective Roles")
rhs <- "ndinnersouthh=High"

# Rule4
lhs <- c("industry=Trade & Food Services", "job_title=Technical & Administrative Support")
rhs <- "ndinnersouthh=Never"

# Rule5
lhs <- c("industry=Infrastructure & Professional Services", "job_title=Production & Processing")
rhs <- "ndinnersouthh=Never"

# Rule6
lhs <- c("industry=Infrastructure & Professional Services", "job_title=Management & Professions")
rhs <- "ndinnersouthh=High"

# Rule7
lhs <- c("industry=Mining & Construction", "job_title=Construction & Equipment Maintenance")
rhs <- "ndinnersouthh=Never"

# Rule8
lhs <- c("industry=Finance & Business Services", "job_title=Management & Professions")
rhs <- "ndinnersouthh=High"

# Rule9
lhs <- c("industry=Trade & Food Services", "job_title=Service & Protective Roles")
rhs <- "ndinnersouthh=Medium"

# Rule10
lhs <- c("industry=Finance & Business Services", "job_title=Management & Professions")
rhs <- "ndinnersouthh=Never"

# Rule11
lhs <- c("industry=Mining & Construction", "job_title=Construction & Equipment Maintenance")
rhs <- "ndinnersouthh=High"

# Rule12
lhs <- c("industry=Trade & Food Services", "job_title=Management & Professions")
rhs <- "ndinnersouthh=Medium"

# Rule13
lhs <- c("industry=Trade & Food Services", "job_title=Technical & Administrative Support")
rhs <- "ndinnersouthh=Medium"

# Rule14
lhs <- c("industry=Finance & Business Services", "job_title=Technical & Administrative Support")
rhs <- "ndinnersouthh=Medium"

# Rule15
lhs <- c("industry=Trade & Food Services", "job_title=Service & Protective Roles")
rhs <- "ndinnersouthh=Never"

# Rule16
lhs <- c("industry=Infrastructure & Professional Services", "job_title=Service & Protective Roles")
rhs <- "ndinnersouthh=Medium"

# Rule17
lhs <- c("industry=Infrastructure & Professional Services", "job_title=Management & Professions")
rhs <- "ndinnersouthh=Never"

# Rule18
lhs <- c("industry=Infrastructure & Professional Services", "job_title=Management & Professions")
rhs <- "ndinnersouthh=Medium"

# Rule19
lhs <- c("industry=Trade & Food Services", "job_title=Service & Protective Roles")
rhs <- "ndinnersouthh=High"

# Rule20
lhs <- c("industry=Infrastructure & Professional Services", "job_title=Service & Protective Roles")
rhs <- "ndinnersouthh=Never"

# ------------------------------------------------------------------
# Prepare RHS indicator (1 = TRUE, 0 = FALSE)
# ------------------------------------------------------------------
rhs_condition   <- parse_condition(rhs)
lhs_conditions  <- lapply(lhs, parse_condition)

rhs_vec <- as.integer(
  data_matrix_job[[rhs_condition$column]] == rhs_condition$value
)

# ------------------------------------------------------------------
# Prepare LHS indicator (1 = all conditions TRUE)
# ------------------------------------------------------------------
lhs_cols  <- sapply(lhs_conditions, function(cond) cond$column)
lhs_vals  <- sapply(lhs_conditions, function(cond) cond$value)

lhs_match <- apply(
  data_matrix_job[, lhs_cols, drop = FALSE],
  1,
  function(x) all(x == lhs_vals)
)

# ------------------------------------------------------------------
# Build datasets for brms
# ------------------------------------------------------------------
df_B          <- data.frame(B = rhs_vec)
df_B_given_A  <- data.frame(B = rhs_vec[lhs_match])

# Skip if sample is too small or no RHS cases
if (nrow(df_B_given_A) < 15 || sum(df_B_given_A$B) == 0) {
  stop("Insufficient LHS sample or no RHS events.")
}

# ------------------------------------------------------------------
# Fit Bayesian Bernoulli models
# ------------------------------------------------------------------

fit_B         <- brm(B ~ 1, data = df_B,          family = bernoulli(),
                     iter = 2000, chains = 2, silent = TRUE)

fit_B_given_A <- brm(B ~ 1, data = df_B_given_A,  family = bernoulli(),
                     iter = 2000, chains = 2, silent = TRUE)

# ------------------------------------------------------------------
# Posterior probabilities
# ------------------------------------------------------------------
post_B    <- posterior_samples(fit_B, "b_Intercept")
post_BA   <- posterior_samples(fit_B_given_A, "b_Intercept")

p_B         <- plogis(post_B$b_Intercept)
p_B_given_A <- plogis(post_BA$b_Intercept)

# ------------------------------------------------------------------
# Bayesian Lift
# ------------------------------------------------------------------
lift_samples <- p_B_given_A / p_B

bayesian_lift_result <- list(
  mean = mean(lift_samples),
  ci   = quantile(lift_samples, probs = c(0.025, 0.975)),
  samples = lift_samples
)

# ------------------------------------------------------------------
# Output
# ------------------------------------------------------------------
print(bayesian_lift_result$mean)  # posterior mean of Lift
print(bayesian_lift_result$ci)    # 95 % credible interval
mean(p_B_given_A)                 # posterior mean P(RHS | LHS)
mean(p_B)                         # posterior mean P(RHS)

# ------------------------------------------------------------------
# Prepare a tidy dataset for association-rule mining between
# household characteristics and dining-out behaviour (ndinnersouthh).
# Dataset: faps_subset_ass
# Variables are all converted to factors for categorical modelling.
# ------------------------------------------------------------------

# --- 1.  Select variables ------------------------------------------
selected_vars <- c(
  "liqassets", "foodstorenum", "ndinnersouthh", "region",
  "nonmetro", "healthycost", "housingown", "eathealthyhh",
  "pctpovguidehh_r", "exprentmrtg_r",
  "hhsize", "numguests"
)

# --- 2.  Convert numeric / binary variables to factors -------------
faps_subset_ass$liqassets     <- factor(faps_subset_ass$liqassets)
faps_subset_ass$region        <- factor(faps_subset_ass$region)
faps_subset_ass$nonmetro      <- factor(faps_subset_ass$nonmetro,  levels = c(0, 1))
faps_subset_ass$healthycost   <- factor(faps_subset_ass$healthycost, levels = c(0, 1))
faps_subset_ass$housingown    <- factor(faps_subset_ass$housingown,  levels = c(1, 2))
faps_subset_ass$eathealthyhh  <- factor(faps_subset_ass$eathealthyhh, levels = c(0, 1))

# --- 3.  Verify the structure --------------------------------------
str(faps_subset_ass[, c("region", "nonmetro", "healthycost",
                        "housingown", "eathealthyhh", "liqassets")])

# --- 4.  Build the final dataset -----------------------------------
association_data <- faps_subset_ass %>%
  select(any_of(selected_vars))

# --- 5.  Quick preview ---------------------------------------------
str(association_data)
head(association_data, 5)

# ------------------------------------------------------------------
# Convert the cleaned dataset into a transactions object
# and mine association rules whose right-hand side (RHS) is
# dining-out frequency (ndinnersouthh = High / Medium / Never).
# ------------------------------------------------------------------

# 1. Coerce factors to character so each level becomes an item
association_data_factor <- association_data %>%
  mutate(across(where(is.factor), as.character))

# 2. Create a transactions object
transactions_data <- as(association_data_factor, "transactions")

# 3. Quick summary of the transaction matrix
summary(transactions_data)

# 4. Inspect item labels to ensure ndinnersouthh levels are present
item_labels <- labels(transactions_data)
print(item_labels[1:10])

# 5. Mine rules with RHS fixed to ndinnersouthh levels
rules_ndinner <- apriori(
  transactions_data,
  parameter = list(supp = 0.1, conf = 0.3, minlen = 3, maxlen = 15),
  appearance = list(
    rhs = c("ndinnersouthh=High",
            "ndinnersouthh=Medium",
            "ndinnersouthh=Never"),
    default = "lhs"
  )
)

# 6. Sort rules by lift and inspect the top 20
sorted_rules <- sort(rules_ndinner, by = "lift", decreasing = TRUE)
inspect(head(sorted_rules, 20))

#####################################################################################################
# Bayesian Association Rules
#NOTE  Bayesian Lift must be computed ONE RULE AT A TIME.
# ------------------------------------------------------------------
# 1.  Each rule is defined by:
#     lhs  – one or more industry–job-title combinations
#     rhs  – target dining-out level (ndinnersouthh = ...)
#
# 2.  For every rule we compute the Bayesian Lift:
#        Lift = P(RHS | LHS) / P(RHS)
#     using brms and posterior samples.
#
# 3.  Rules with insufficient LHS cases (< 15) are skipped.
#####################################################################################################

# ------------------------------------------------------------------
# Helper: parse "column=value" strings into named lists
# ------------------------------------------------------------------
data_matrix <- as(association_data, "data.frame")  

parse_condition <- function(cond_str) {
  parts <- strsplit(cond_str, "=")[[1]]
  list(column = parts[1], value = parts[2])
}

# ------------------------------------------------------------------
#1
lhs <- c("nonmetro=0","hhsize=Low")
rhs <- "ndinnersouthh=High"
#2
lhs <- c("hhsize=Low","numguests=No")
rhs <- "ndinnersouthh=High"
#3
lhs <- c("liqassets=1","pctpovguidehh_r=Low")
rhs <- "ndinnersouthh=Never"
#4
lhs <- c("pctpovguidehh_r=Low","numguests=No")
rhs <- "ndinnersouthh=Never"
#5
lhs <- c("liqassets=1","nonmetro=0", "pctpovguidehh_r=Low")
rhs <- "ndinnersouthh=Never"
#6
lhs <- c("liqassets=1","numguests=No", "pctpovguidehh_r=Low")
rhs <- "ndinnersouthh=Never"
#7
lhs <- c("liqassets=1","numguests=No", "pctpovguidehh_r=Low")
rhs <- "ndinnersouthh=Never"
#8
lhs <- c("nonmetro=0","numguests=No", "pctpovguidehh_r=Low")
rhs <- "ndinnersouthh=Never"
#9
lhs <- c("liqassets=1","nonmetro=0","numguests=No", "pctpovguidehh_r=Low")
rhs <- "ndinnersouthh=Never"
#10
lhs <- c("liqassets=1","housingown=2")
rhs <- "ndinnersouthh=Never"
#11
lhs <- c("nonmetro=0","hhsize=High","numguests=No")
rhs <- "ndinnersouthh=Never"
#12
lhs <- c("hhsize=High","numguests=No")
rhs <- "ndinnersouthh=Never"
#13
lhs <- c("hhsize=High","nonmetro=0")
rhs <- "ndinnersouthh=Never"
#14
lhs <- c("liqassets=1","housingown=2","numguests=No")
rhs <- "ndinnersouthh=Never"
#15
lhs <- c("liqassets=1","housingown=2","nonmetro=0")
rhs <- "ndinnersouthh=Medium"
#16
lhs <- c("healthycost=0","hhsize=Medium")
rhs <- "ndinnersouthh=Medium"
#17
lhs <- c("healthycost=0","hhsize=Medium", "numguests=No")
rhs <- "ndinnersouthh=Never"
#18
lhs <- c("healthycost=1","liqassets=1")
rhs <- "ndinnersouthh=Never"
#19
lhs <- c("healthycost=1","liqassets=1","numguests=No")
rhs <- "ndinnersouthh=Medium"
#20
lhs <- c("nonmetro=0","healthycost=0","eathealthyhh=0","numguests=No")
rhs <- "ndinnersouthh=Medium"

# ------------------------------------------------------------------
# Prepare RHS indicator (1 = TRUE, 0 = FALSE)
# ------------------------------------------------------------------


rhs_condition   <- parse_condition(rhs)
lhs_conditions  <- lapply(lhs, parse_condition)

rhs_vec <- as.integer(
  data_matrix_job[[rhs_condition$column]] == rhs_condition$value
)

# ------------------------------------------------------------------
# Prepare LHS indicator (1 = all conditions TRUE)
# ------------------------------------------------------------------
lhs_cols  <- sapply(lhs_conditions, function(cond) cond$column)
lhs_vals  <- sapply(lhs_conditions, function(cond) cond$value)

lhs_match <- apply(
  data_matrix_job[, lhs_cols, drop = FALSE],
  1,
  function(x) all(x == lhs_vals)
)

# ------------------------------------------------------------------
# Build datasets for brms
# ------------------------------------------------------------------
df_B          <- data.frame(B = rhs_vec)
df_B_given_A  <- data.frame(B = rhs_vec[lhs_match])

# Skip if sample is too small or no RHS cases
if (nrow(df_B_given_A) < 15 || sum(df_B_given_A$B) == 0) {
  stop("Insufficient LHS sample or no RHS events.")
}

# ------------------------------------------------------------------
# Fit Bayesian Bernoulli models
# ------------------------------------------------------------------

fit_B         <- brm(B ~ 1, data = df_B,          family = bernoulli(),
                     iter = 2000, chains = 2, silent = TRUE)

fit_B_given_A <- brm(B ~ 1, data = df_B_given_A,  family = bernoulli(),
                     iter = 2000, chains = 2, silent = TRUE)

# ------------------------------------------------------------------
# Posterior probabilities
# ------------------------------------------------------------------
post_B    <- posterior_samples(fit_B, "b_Intercept")
post_BA   <- posterior_samples(fit_B_given_A, "b_Intercept")

p_B         <- plogis(post_B$b_Intercept)
p_B_given_A <- plogis(post_BA$b_Intercept)

# ------------------------------------------------------------------
# Bayesian Lift
# ------------------------------------------------------------------
lift_samples <- p_B_given_A / p_B

bayesian_lift_result <- list(
  mean = mean(lift_samples),
  ci   = quantile(lift_samples, probs = c(0.025, 0.975)),
  samples = lift_samples
)

# ------------------------------------------------------------------
# Output
# ------------------------------------------------------------------
print(bayesian_lift_result$mean)  # posterior mean of Lift
print(bayesian_lift_result$ci)    # 95 % credible interval
mean(p_B_given_A)                 # posterior mean P(RHS | LHS)
mean(p_B)                         # posterior mean P(RHS)
