
library(tidyverse)
library(broom)
library(ggcorrplot)

english_education <- read_csv("data/english_education.csv") |>
  filter(!is.na(town11cd)) |>
  filter(size_flag != "City")

model <- lm(education_score ~ income_flag + size_flag + job_density_flag + university_flag + level4qual_residents35_64_2011 + ttwa_classification, data = english_education)
summary(model)

model_coefficients <- tidy(model, conf.int = TRUE) |>
  filter(term != "(Intercept)") |>
  mutate(
    term = term |>
      str_replace("^income_flag", "Income - ") |>
      str_replace("^size_flag", "Population size - ") |>
      str_replace("^job_density_flag", "Job density - ") |>
      str_replace("^university_flag", "University access - ") |>
      str_replace("^level4qual_residents35_64_2011", "Level 4+ qualifications (ages 35–64) - ") |>
      str_replace("^ttwa_classification", "TTWA classification - "),
    significance = case_when(
      p.value < 0.05 ~ "Significant",
      TRUE ~ "Not Significant"
    )
  )

regression_plot <- ggplot(model_coefficients,
       aes(x = estimate, y = reorder(term, estimate))) +
  geom_pointrange(
    aes(xmin = conf.low, xmax = conf.high, color = significance)
  ) +
  scale_color_manual(values = c(
    "Significant" = "#0072B2",
    "Not Significant" = "#E69F00"
  )) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red") +
  labs(
    x = "Regression coefficient",
    y = NULL,
    color = "Significance"
  ) +
  theme_minimal()

regression_plot
model_coefficients

ggsave(
  "figures/q2_regression_coefficients.png",
  plot = regression_plot,
  width = 8,
  height = 6,
  dpi = 300
)

model_coefficients

#Income
ggplot(english_education,
       aes(x = factor(income_flag, levels = c("Lower deprivation towns",
                                              "Mid deprivation towns",
                                              "Higher deprivation towns"
                                              )), y = education_score)) +
  geom_boxplot() +
  geom_jitter(
    data = english_education |>
      group_by(income_flag) |>
      filter(
        education_score >= quantile(education_score, 0.25, na.rm = TRUE) -
          1.5 * IQR(education_score, na.rm = TRUE),
        education_score <= quantile(education_score, 0.75, na.rm = TRUE) +
          1.5 * IQR(education_score, na.rm = TRUE)
      ),
    size = 0.3,
  ) +
  theme_minimal() +
  labs(
    x = "Income classification",
    y = "Education score"
  )

#TTWA Classification
ggplot(english_education,
       aes(x = factor(ttwa_classification,
                      levels = c("Majority conurbation",
                                 "Majority town and city (Large Towns)",
                                 "Majority town and city (small)",
                                 "Majority rural")),
           y = education_score)) +
  geom_boxplot() +
  geom_jitter(
    data = english_education |>
      group_by(ttwa_classification) |>
      filter(
        education_score >= quantile(education_score, 0.25, na.rm = TRUE) -
          1.5 * IQR(education_score, na.rm = TRUE),
        education_score <= quantile(education_score, 0.75, na.rm = TRUE) +
          1.5 * IQR(education_score, na.rm = TRUE)
      ),
    size = 0.3
  ) +
  theme_minimal() +
  labs(
    x = "Travel to Work classification",
    y = "Education score"
  )

ggplot(english_education,
       aes(x = factor(level4qual_residents35_64_2011,
                      levels = c("High", "Medium", "Low")),
           y = education_score)) +
  geom_boxplot() +
  geom_jitter(
    data = english_education |>
      group_by(level4qual_residents35_64_2011) |>
      filter(
        education_score >= quantile(education_score, 0.25, na.rm = TRUE) -
          1.5 * IQR(education_score, na.rm = TRUE),
        education_score <= quantile(education_score, 0.75, na.rm = TRUE) +
          1.5 * IQR(education_score, na.rm = TRUE)
      ),
    size = 0.3,
  ) +
  theme_minimal() +
  labs(
    x = "Proportion of the residents aged 35-64 with a Level 4 qualification or above",
    y = "Education score"
  )

cramerV <- function(x, y) {
  #Receives two categorical columns 
  
  # Creates contingency table (Shows the permutation from the original df)
  tab <- table(x, y)
  
  # Calculates chi-squared statistic
  chi <- chisq.test(tab, correct = FALSE)
  
  # Calculates number of observations
  n <- sum(tab)
  
  # Calculates Cramér's V
  v <- sqrt(chi$statistic / (n * min(nrow(tab) - 1, ncol(tab) - 1)))
  
  return(as.numeric(v))
}

cramer_mat <- function(data) {
  
  # Initializes matrix
  vars <- colnames(data)
  n <- length(vars)
  
  mat <- matrix(NA, nrow = n, ncol = n,
                dimnames = list(vars, vars))
  
  # Calculates pairwise Cramér's V
  for (i in seq_len(n)) {
    for (j in seq_len(n)) {
      
      if (i == j) {
        mat[i, j] <- 1
      } else {
        mat[i, j] <- cramerV(data[[i]], data[[j]])
      }
    }
  }
  
  return(mat)
}

categorical_vars <- english_education |>
  select(
    income_flag,
    size_flag,
    job_density_flag,
    university_flag,
    level4qual_residents35_64_2011,
    ttwa_classification
  )

cramer_matrix <- cramer_mat(categorical_vars)

# Define descriptive labels
variable_labels <- c(
  income_flag = "Income",
  size_flag = "Town size",
  job_density_flag = "Job density",
  university_flag = "University in Town?",
  level4qual_residents35_64_2011 = "Level 4+ qualifications (ages 35–64)",
  ttwa_classification = "TTWA classification"
)

# Rename matrix dimensions
colnames(cramer_matrix) <- variable_labels[colnames(cramer_matrix)]
rownames(cramer_matrix) <- variable_labels[rownames(cramer_matrix)]

# Plot
cramer_plot <- ggcorrplot(
  cramer_matrix,
  type = "lower",
  lab = TRUE,
  title = "Cramér's V Association Matrix"
) +
  scale_fill_gradient(
    low = "white",
    high = "#08519C",
    limits = c(0, 1),
    name = "Cramér's V"
  )

cramer_plot

ggsave(
  "figures/q2_cramers_matrix.png",
  plot = cramer_plot,
  width = 8,
  height = 6,
  dpi = 300
)
